/* gc.c — the allocator and collector of the native runtime
 *
 * A mark-sweep collector that does not move objects (a reference given to C
 * code stays valid; an object's address is its identity hash).  The heap
 * is one reserved region of blocks of 64 KB: a small block holds cells of
 * one size class, a large object a run of blocks.  The roots are the
 * reference globals, the exception in flight, the runtime's own, and the
 * stacks, scanned conservatively (a word that points into an allocated
 * cell keeps it); the fields of objects are traced precisely, from the
 * description of their type (rt_types).  The header word of a cell is its
 * type id, 0 when the cell is free.
 *
 * Generations by sticky mark bits: the mark bits (a bitmap beside the
 * heap, a bit for each 16 octets) stay set after a collection, so a marked
 * object is old.  A minor collection marks from the roots and from the old
 * objects on the cards written since the last collection (the write
 * barrier RT_WB of clysm-rt.h: struct.set, array.set, array.fill,
 * array.copy), and does not trace old objects again; it frees the cells
 * not marked.  A major collection clears the bits first.  Minor ones come
 * after the nursery allocation budget is spent, a major one when the old
 * objects have grown by max(CLYSM_GC_MB (64), the live size of the last
 * major collection). */
#include "clysm-rt.h"
#include <stdio.h>
#include <stdlib.h>
#include <sys/mman.h>
#include <time.h>

#define BLOCK_SHIFT 16
#define BLOCK_SIZE ((u64)1 << BLOCK_SHIFT)
#define MAX_SMALL 32768

enum { B_FREE = 0, B_SMALL, B_LARGE, B_TAIL };
/* live: the marked cells of a small block */
/* unswept: a small block whose cells not marked are free but not yet on the
 * free list (their headers not yet 0): swept when its class needs cells */
typedef struct { u8 kind; u8 cls; u8 unswept; u32 span; u32 head; u32 next_free; u32 live; u32 next_sweep; } Block;

static char *heap;              /* the reserved region */
R rt_heap_base;
/* the cards (512 octets) written since the last collection, and the mark
 * bits (a u64 for each 1024 octets) */
u8 *rt_cards;
u8 *rt_mature;
static u64 mature_bytes;
static unsigned middle_count;
u64 rt_ncards;
u64 *rt_markbits;
#define markbits rt_markbits
static u64 heap_blocks_max;
static u32 nblocks;             /* blocks used so far (high water) */
static Block *blocks;
static u32 free_blocks = UINT32_MAX;   /* a list of free blocks, through next_free */

const u32 rt_cls_size[] = {16, 24, 32, 40, 48, 56, 64, 72, 80, 88, 96, 104, 112, 120, 128,
                               160, 192, 224, 256,
                               320, 384, 448, 512, 640, 768, 1024, 1280, 1536, 2048, 2560, 3072,
                               4096, 5120, 6144, 8192, 10240, 12288, 16384, 21840, 32768};
#define cls_size rt_cls_size
#define NCLS (sizeof rt_cls_size / sizeof rt_cls_size[0])
u8 rt_cls_of[MAX_SMALL / 8 + 1];
#define cls_of rt_cls_of
/* Allocation in a size class bumps a pointer through a run of free cells
 * (cells not marked) of its current block (cur_block); then the next run
 * of the block from cursor on, then the next block of the class not swept
 * (sweep_list), then a free block.  The cells are not zeroed: a free cell's
 * header may be that of a dead object.  So in a block not swept (unswept),
 * an object is a cell marked, or in the current block a cell before the
 * bump pointer; in a block swept (every free cell handed out since the
 * collection), a cell whose header is not 0.  The inline fast path
 * (clysm-rt.h) bumps rt_bump. */
char *rt_bump[NCLS], *rt_bump_end[NCLS];
#define bump rt_bump
#define bump_end rt_bump_end
static u32 cur_block[NCLS];
static char *cursor[NCLS];
/* Unreserved nursery bytes. Each active bump range is charged in advance. */
static i64 rt_alloc_left = 64 << 20;

static u64 nursery = 64u << 20;      /* allocation between minor collections */
static int fixed_nursery;
static u64 major_min = 64u << 20;    /* growth of the old objects for a major one */
static u64 major_threshold = 64u << 20;
static u64 live_bytes;               /* marked after the last collection */
static u64 old_at_major;             /* live after the last major collection */
static u64 promoted;                 /* octets marked by this collection */
static u64 rt_minor_count;
static u64 allocated_before_gc;
static u32 sweep_list[64];             /* the unswept blocks of each class */
static int verbose;
u64 rt_gc_count;

/* the stack of the thread being run: [sp, rt_stack_base) is scanned */
_Thread_local void *rt_stack_base;
/* more roots: ranges of words the runtime registers */
#define MAX_ROOT_RANGES 64
static struct { R *start; u64 n; } root_ranges[MAX_ROOT_RANGES];
static int nroot_ranges;
void rt_add_roots(R *start, u64 n) {
  if (nroot_ranges == MAX_ROOT_RANGES) rt_trap("too many root ranges");
  root_ranges[nroot_ranges].start = start;
  root_ranges[nroot_ranges].n = n;
  nroot_ranges++;
}
/* other stacks (green threads): set by the thread code */
void (*rt_scan_other_stacks)(void (*scan)(void *lo, void *hi));

void rt_gc_init(void) {
  const char *v = getenv("CLYSM_GC_VERBOSE");
  verbose = v && *v;
  const char *mb = getenv("CLYSM_HEAP_GB");
  u64 gb = mb ? strtoull(mb, NULL, 10) : 64;
  u64 size = gb << 30;
  heap = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (heap == MAP_FAILED) { perror("clysm: reserving the heap"); exit(3); }
#ifdef MADV_HUGEPAGE
  madvise(heap, size, MADV_HUGEPAGE);
#endif
  heap_blocks_max = size >> BLOCK_SHIFT;
  blocks = mmap(NULL, heap_blocks_max * sizeof(Block), PROT_READ | PROT_WRITE,
                MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (blocks == MAP_FAILED) { perror("clysm: reserving the heap"); exit(3); }
  rt_mature = mmap(NULL, heap_blocks_max, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (rt_mature == MAP_FAILED) { perror("clysm: reserving generation map"); exit(3); }
  rt_heap_base = (R)heap;
  rt_ncards = size >> 9;
  rt_cards = mmap(NULL, rt_ncards, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  rt_markbits = mmap(NULL, size >> 7, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (rt_cards == MAP_FAILED || rt_markbits == MAP_FAILED) { perror("clysm: reserving the heap"); exit(3); }
  u32 c = 0;
  for (u32 s = 0; s <= MAX_SMALL / 8; s++) {
    while (cls_size[c] < s * 8) c++;
    cls_of[s] = (u8)c;
  }
  const char *t = getenv("CLYSM_GC_MB");
  if (t) major_min = strtoull(t, NULL, 10) << 20;
  major_threshold = major_min;
  const char *ny = getenv("CLYSM_NURSERY_MB");
  if (ny) {
    nursery = strtoull(ny, NULL, 10) << 20;
    fixed_nursery = 1;
  }
  if (nursery == 0) nursery = 1 << 20;
  rt_alloc_left = (i64)nursery;
  for (u32 k = 0; k < NCLS; k++) sweep_list[k] = cur_block[k] = UINT32_MAX;
}

static u32 new_block(void) {
  if (free_blocks != UINT32_MAX) {
    u32 b = free_blocks;
    free_blocks = blocks[b].next_free;
    return b;
  }
  if (nblocks >= heap_blocks_max) return UINT32_MAX;
  return nblocks++;
}

static char *block_addr(u32 b) { return heap + ((u64)b << BLOCK_SHIFT); }

static void collect(int force_major);

static inline int marked(R o);

/* the next run of free cells of class C in bump[c]..bump_end[c] */
static int next_run(u32 c) {
  u32 size = cls_size[c];
  for (;;) {
    u32 b = cur_block[c];
    if (b != UINT32_MAX) {
      char *start = block_addr(b), *end = start + (BLOCK_SIZE / size) * size;
      char *p = cursor[c];
      while (p < end && marked((R)p)) p += size;
      if (p < end) {
        char *q = p + size;
        while (q < end && !marked((R)q)) q += size;
        bump[c] = p; bump_end[c] = q; cursor[c] = q;
        return 1;
      }
      /* the block used up: each free cell of it handed out */
      blocks[b].unswept = 0;
      cur_block[c] = UINT32_MAX;
      bump[c] = bump_end[c] = NULL;
    }
    if (sweep_list[c] != UINT32_MAX) {
      b = sweep_list[c];
      sweep_list[c] = blocks[b].next_sweep;
    } else {
      b = new_block();
      if (b == UINT32_MAX) return 0;
      blocks[b].kind = B_SMALL;
      blocks[b].cls = (u8)c;
      blocks[b].unswept = 1;
      /* A free block has no marked cells. Hand out the whole run, but
       * keep it unswept: unused cells may still have stale headers. */
      cur_block[c] = b;
      bump[c] = block_addr(b);
      bump_end[c] = cursor[c] = bump[c] + (BLOCK_SIZE / size) * size;
      return 1;
    }
    cur_block[c] = b;
    cursor[c] = block_addr(b);
  }
}

/* The cursor is the end of the physical free run. The published bump
 * limit can be shorter when other size classes hold nursery credit. */
static int reserve_run(u32 c) {
  if ((!bump[c] || bump[c] == cursor[c]) && !next_run(c)) return 0;
  u32 size = cls_size[c];
  i64 bytes = cursor[c] - bump[c];
  if (bytes > rt_alloc_left) {
    /* One allocation can exceed a caller-supplied nursery size. */
    bytes = rt_alloc_left >= size ? rt_alloc_left / size * size : size;
  }
  bump_end[c] = bump[c] + bytes;
  rt_alloc_left -= bytes;
  return 1;
}

static i64 unused_credit(void) {
  i64 bytes = 0;
  for (u32 c = 0; c < NCLS; c++) {
    if (bump[c]) bytes += bump_end[c] - bump[c];
  }
  return bytes;
}

static void return_credit(void) {
  rt_alloc_left += unused_credit();
  for (u32 c = 0; c < NCLS; c++) bump_end[c] = bump[c];
}

static R alloc_large(u64 size, int zero) {
  u32 n = (u32)((size + BLOCK_SIZE - 1) >> BLOCK_SHIFT);
  /* Sweep links free blocks in ascending order. Look only at that
   * list and unlink the first contiguous run that fits. */
  u32 b0;
  for (u32 *link = &free_blocks; *link != UINT32_MAX;) {
    b0 = *link;
    u32 last = b0;
    while (last - b0 + 1 < n && blocks[last].next_free == last + 1) last++;
    if (last + 1 == nblocks && (u64)b0 + n <= heap_blocks_max) {
      *link = UINT32_MAX;
      nblocks = b0 + n;
      goto take;
    }
    if (last - b0 + 1 == n) {
      *link = blocks[last].next_free;
      goto take;
    }
    link = &blocks[last].next_free;
  }
  if ((u64)nblocks + n > heap_blocks_max) return 0;
  b0 = nblocks;
  nblocks += n;
take:
  blocks[b0].kind = B_LARGE;
  blocks[b0].span = n;
  for (u32 i = 1; i < n; i++) { blocks[b0 + i].kind = B_TAIL; blocks[b0 + i].head = b0; }
  char *p = block_addr(b0);
  if (zero) memset(p, 0, size);
  return (R)p;
}

/* a cell of SIZE bytes, zeroed if ZERO */
static inline char *try_alloc_cell(u64 size, int zero) {
  char *p;
  if (RT_LIKELY(size <= MAX_SMALL)) {
    u32 c = cls_of[(size + 7) >> 3];
    if (bump[c] >= bump_end[c] && !reserve_run(c)) return NULL;
    p = bump[c];
    bump[c] += cls_size[c];
    if (zero) memset(p, 0, cls_size[c]);
  } else {
    p = (char *)alloc_large(size, zero);
    if (p) rt_alloc_left -= (i64)size;
  }
  return p;
}

static char *alloc_cell(u64 size, int zero) {
  if (size < 16) size = 16;
  i64 charge = size <= MAX_SMALL ? cls_size[cls_of[(size + 7) >> 3]] : (i64)size;
  /* A slow-path allocator may still have a prepaid cell of its class. */
  if (rt_alloc_left < charge &&
      (size > MAX_SMALL || bump[cls_of[(size + 7) >> 3]] == bump_end[cls_of[(size + 7) >> 3]])) {
    return_credit();
    if (rt_alloc_left < charge && (u64)rt_alloc_left != nursery) collect(0);
  }
  char *p = try_alloc_cell(size, zero);
  if (!p) {
    /* Old objects can die before the growth trigger requests a major
     * collection. Reclaim them before failing a bounded heap. */
    collect(1);
    p = try_alloc_cell(size, zero);
    if (!p) rt_trap("heap exhausted");
  }
  return p;
}

R rt_alloc(u32 tid, u64 size) {
  int locked = rt_parallel;
  if (locked) rt_heap_lock();
  char *p = alloc_cell(size, 1);
  *(u32 *)p = tid;
  if (locked) rt_heap_unlock();
  return (R)p;
}

/* the slow path of rt_alloc_nz (clysm-rt.h): a collection, a new block or
 * a large object */
R rt_alloc_slow(u32 tid, u64 size) {
  int locked = rt_parallel;
  if (locked) rt_heap_lock();
  char *p = alloc_cell(size, 0);
  *(u32 *)p = tid;
  if (locked) rt_heap_unlock();
  return (R)p;
}

R rt_alloc_array(u32 tid, u32 n, u32 esize) {
  u64 size = 8 + (u64)n * esize;
  R a = rt_alloc(tid, (size + 7) & ~(u64)7);
  RT_ALEN(a) = n;
  return a;
}

/* ------------------------------------------------------------------
 * Marking
 * ------------------------------------------------------------------ */

static R *mstack;
static u64 msp, mcap;

#define MWORD(off) (&markbits[(off) >> 10])
#define MBIT(off) ((u64)1 << (((off) >> 4) & 63))

static inline int marked(R o) {
  u64 off = o - (R)heap;
  return (*MWORD(off) & MBIT(off)) != 0;
}

static void mpush(R obj) {
  u64 off = obj - (R)heap;
  if (off >= ((u64)nblocks << BLOCK_SHIFT)) return;
  u64 *w = MWORD(off), bit = MBIT(off);
  if (*w & bit) return;
  *w |= bit;
  Block *bl = &blocks[off >> BLOCK_SHIFT];
  bl->live++;
  promoted += bl->kind == B_SMALL ? cls_size[bl->cls] : (u64)bl->span << BLOCK_SHIFT;
  if (msp == mcap) {
    mcap = mcap ? mcap * 2 : 65536;
    mstack = realloc(mstack, mcap * sizeof(R));
    if (!mstack) rt_trap("out of memory marking");
  }
  mstack[msp++] = obj;
}

/* the object a word points into, or 0 */
static R find_object(R w) {
  if (w < (R)heap || w >= (R)(heap + ((u64)nblocks << BLOCK_SHIFT))) return 0;
  u32 b = (u32)((w - (R)heap) >> BLOCK_SHIFT);
  Block *bl = &blocks[b];
  switch (bl->kind) {
  case B_SMALL: {
    char *start = block_addr(b);
    u32 c = bl->cls, size = cls_size[c];
    u64 i = (u64)((char *)w - start) / size;
    if ((i + 1) * size > BLOCK_SIZE) return 0;
    char *cell = start + i * size;
    if (*(u32 *)cell == 0) return 0;
    if (bl->unswept && !marked((R)cell) && !(b == cur_block[c] && cell < bump[c])) return 0;
    return (R)cell;
  }
  case B_TAIL: b = bl->head; /* fall through */
  case B_LARGE: {
    char *cell = block_addr(b);
    if (*(u32 *)cell == 0) return 0;
    return (R)cell;
  }
  default: return 0;
  }
}

static void mark_conservative(R w) {
  R o = find_object(w);
  if (o) mpush(o);
}

static void scan_range(void *lo, void *hi) {
  R *p = (R *)(((R)lo + 7) & ~(R)7);
  for (; (void *)p < hi; p++) mark_conservative(*p);
}

#define TID_EXN (rt_ntids)
#define TID_HOST (rt_ntids + 1)

/* the references of O (from element LO to HI of an array) marked */
static void trace(R o, u32 lo, u32 hi) {
  u32 tid = *(u32 *)o;
  if (tid < rt_ntids) {
    const RtTypeDesc *d = &rt_types[tid];
    if (d->kind == 1) {
      const u16 *off = &rt_field_offsets[d->a];
      for (u32 k = 0; k < d->b; k++) {
        R v = *(R *)((char *)o + off[k]);
        if (RT_HEAP_REF(v)) mpush(v);
      }
    } else if (d->kind == 2 && d->a) {
      u32 n = RT_ALEN(o);
      if (hi > n) hi = n;
      R *e = (R *)((char *)o + 8);
      for (u32 k = lo; k < hi; k++) { R v = e[k]; if (RT_HEAP_REF(v)) mpush(v); }
    }
  } else if (tid == TID_EXN) {
    u32 n = RT_ALEN(o);
    for (u32 k = 0; k < n; k++) mark_conservative(RT_EXN_GET(o, k, R));
  }
}

static void drain(void) {
  /* Overlap cache misses on unrelated objects. Copy before tracing:
   * newly discovered references can grow or relocate the mark stack. */
  R batch[32];
  while (msp) {
    u32 n = msp < 32 ? (u32)msp : 32;
    msp -= n;
    for (u32 i = 0; i < n; i++) {
      batch[i] = mstack[msp + i];
      __builtin_prefetch((void *)batch[i], 0, 1);
    }
    for (u32 i = 0; i < n; i++) trace(batch[i], 0, UINT32_MAX);
  }
}

/* For an array, only the elements on the dirty card can have changed.
 * Structs and exceptions are traced in full by trace. */
static void trace_card(R o, char *cs, char *ce) {
  char *data = (char *)o + 8;
  u64 lo = cs > data ? (u64)(cs - data) / 8 : 0;
  u64 hi = (u64)(ce - data + 7) / 8;
  if (lo < UINT32_MAX) trace(o, (u32)lo, hi < UINT32_MAX ? (u32)hi : UINT32_MAX);
}

/* minor collections: the old objects on the cards written trace their
 * references */
static void scan_cards(int middle) {
  u64 ncards = (u64)nblocks << (BLOCK_SHIFT - 9);
  u64 *cw = (u64 *)rt_cards;
  for (u64 wi = 0; wi < ncards / 8; wi++) {
    u64 wanted = middle ? UINT64_C(0x0202020202020202) : UINT64_C(0x0101010101010101);
    if (!(cw[wi] & wanted)) continue;
    for (u64 ci = wi * 8; ci < wi * 8 + 8; ci++) {
      u8 flags = rt_cards[ci];
      if (!(flags & (middle ? 2 : 1))) continue;
      rt_cards[ci] = flags & 2;
      u32 b = (u32)(ci >> (BLOCK_SHIFT - 9));
      Block *bl = &blocks[b];
      char *cs = heap + (ci << 9), *ce = cs + 512;
      if (bl->kind == B_SMALL) {
        char *start = block_addr(b);
        u32 size = cls_size[bl->cls];
        char *end = start + (BLOCK_SIZE / size) * size;
        char *p = start + (u64)(cs - start) / size * size;
        /* the cell that starts before the card, then those that start on
         * it, if a mark bit of the card is set (young objects: none) */
        if (p < cs) {
          if (p < end && *(u32 *)p && marked((R)p)) trace_card((R)p, cs, ce);
          p += size;
        }
        u64 coff = (u64)(cs - heap);
        if (!((markbits[coff >> 10] >> ((coff >> 4) & 63)) & 0xFFFFFFFFu)) continue;
        for (; p < ce && p < end; p += size)
          if (*(u32 *)p && marked((R)p)) trace_card((R)p, cs, ce);
      } else if (bl->kind == B_LARGE || bl->kind == B_TAIL) {
        R o = (R)block_addr(bl->kind == B_TAIL ? bl->head : b);
        if (!*(u32 *)o || !marked(o)) continue;
        trace_card(o, cs, ce);
      }
    }
  }
}

extern _Thread_local R rt_exn;

__attribute__((noinline)) static void mark_roots(void) {
  for (u32 i = 0; i < rt_nref_globals; i++) mark_conservative(rt_gr[i]);
  mark_conservative(rt_exn);
  for (int i = 0; i < nroot_ranges; i++)
    for (u64 k = 0; k < root_ranges[i].n; k++) mark_conservative(root_ranges[i].start[k]);
  drain();
  /* the registers, then this stack */
  RtJmpBuf jb __attribute__((aligned(16)));
  __builtin_unwind_init();
  RT_SETJMP(jb);
  scan_range(rt_stack_pointer(), rt_stack_base);
  scan_range((void *)&jb, (void *)((char *)&jb + sizeof jb));
  rt_scan_threads(scan_range);
  if (rt_scan_other_stacks) rt_scan_other_stacks(scan_range);
  drain();
}

/* ------------------------------------------------------------------
 * Sweeping: every cell not marked is free (its header 0, on the free list
 * of its class); a small block with no cell marked is free as a whole,
 * and one with every cell marked is not looked at.
 * ------------------------------------------------------------------ */

static void sweep(int keep_mature) {
  for (u32 c = 0; c < NCLS; c++) sweep_list[c] = cur_block[c] = UINT32_MAX;
  free_blocks = UINT32_MAX;
  live_bytes = keep_mature ? mature_bytes : 0;
  for (u32 b = nblocks; b-- > 0;) {
    if (keep_mature && rt_mature[b]) continue;
    Block *bl = &blocks[b];
    char *start = block_addr(b);
    switch (bl->kind) {
    case B_SMALL: {
      u32 size = cls_size[bl->cls];
      u32 ncells = BLOCK_SIZE / size;
      if (bl->live == 0) {
        /* no cell is marked: the block is free, its cells not looked at
         * (their headers stay: find_object does not look into a free block,
         * and refill hands its cells out from the start) */
        bl->kind = B_FREE;
        bl->unswept = 0;
        bl->next_free = free_blocks;
        free_blocks = b;
        break;
      }
      live_bytes += (u64)bl->live * size;
      if (bl->live == ncells) { bl->unswept = 0; break; }
      /* its free cells handed out when its class needs cells */
      bl->unswept = 1;
      if (!rt_mature[b]) {
        bl->next_sweep = sweep_list[bl->cls];
        sweep_list[bl->cls] = b;
      }
      break;
    }
    case B_TAIL: break;
    case B_LARGE: {
      u32 *h = (u32 *)start;
      u32 n = bl->span;
      if (*h && marked((R)start)) { live_bytes += (u64)n << BLOCK_SHIFT; break; }
      *h = 0;
      markbits[(u64)b << (BLOCK_SHIFT - 10)] = 0;
      bl->live = 0;
      /* Discard large runs. Allocation or its caller initializes every
       * live field before a reused run can be traced. */
      if (n >= 64) {
        size_t bytes = (u64)n << BLOCK_SHIFT;
#if defined(__linux__) && defined(MADV_FREE)
        /* Let the kernel reclaim the pages under pressure. If this run
         * is reused sooner, the allocator can initialize it in place. */
        if (madvise(start, bytes, MADV_FREE) != 0)
#endif
          madvise(start, bytes, MADV_DONTNEED);
      }
      for (u32 i = n; i-- > 0;) {
        blocks[b + i].kind = B_FREE;
        blocks[b + i].next_free = free_blocks;
        free_blocks = b + i;
      }
      break;
    }
    case B_FREE:
      bl->next_free = free_blocks;
      free_blocks = b;
      break;
    default: break;
    }
  }
  for (u32 c = 0; c < NCLS; c++) bump[c] = bump_end[c] = NULL;
}

/* before a major collection clears the marks: the free cells of the
 * blocks not swept given the header 0 (they would look live to find_object) */
static void finish_sweeping(int keep_mature) {
  for (u32 b = 0; b < nblocks; b++) {
    if (keep_mature && rt_mature[b]) continue;
    Block *bl = &blocks[b];
    if (bl->kind != B_SMALL || !bl->unswept) continue;
    u32 c = bl->cls, size = cls_size[c];
    char *start = block_addr(b), *end = start + (BLOCK_SIZE / size) * size;
    char *from = b == cur_block[c] ? bump[c] : start;   /* (before it: handed out) */
    for (char *p = from; p < end; p += size)
      if (!marked((R)p)) *(u32 *)p = 0;
    bl->unswept = 0;
  }
}

void rt_flush_output(void);

static u64 automatic_nursery(void) {
  u64 bytes = live_bytes / 4;
  if (bytes < (64u << 20)) bytes = 64u << 20;
  if (bytes > (512u << 20)) bytes = 512u << 20;
  return bytes;
}

static void collect_(int major, int force_full, int checkpoint) {
  struct timespec t0, t1;
  allocated_before_gc += nursery - (rt_alloc_left + unused_credit());
  if (verbose) clock_gettime(CLOCK_MONOTONIC, &t0);
  promoted = 0;
  /* A middle collection retains blocks sealed at the last full mark.
   * Their outgoing references are covered by persistent cards. */
  int middle = major && mature_bytes && !force_full && (checkpoint || (middle_count < 4
               && live_bytes - mature_bytes < mature_bytes));
  if (major) {
    finish_sweeping(middle);
    if (middle) {
      for (u32 b = 0; b < nblocks; b++) {
        if (rt_mature[b]) continue;
        memset(&markbits[(u64)b << (BLOCK_SHIFT - 10)], 0, BLOCK_SIZE >> 7);
        blocks[b].live = 0;
      }
      scan_cards(1);
    } else {
      memset(rt_mature, 0, nblocks);
      memset(markbits, 0, (u64)nblocks << (BLOCK_SHIFT - 7));
      memset(rt_cards, 0, (u64)nblocks << (BLOCK_SHIFT - 9));
      for (u32 b = 0; b < nblocks; b++) blocks[b].live = 0;
    }
  } else {
    scan_cards(0);
  }
  struct timespec ta, tb, tc;
  if (verbose) clock_gettime(CLOCK_MONOTONIC, &ta);
  mark_roots();
  if (verbose) clock_gettime(CLOCK_MONOTONIC, &tb);
  if (major && !middle) {
    mature_bytes = checkpoint ? promoted : 0;
    middle_count = 0;
    if (mature_bytes) {
      for (u32 b = 0; b < nblocks; b++)
        rt_mature[b] = blocks[b].kind == B_TAIL ? blocks[blocks[b].head].live != 0
                       : blocks[b].kind != B_FREE && blocks[b].live != 0;
    }
  }
  if (middle) middle_count++;
  sweep(!major || middle);
  if (verbose) {
    clock_gettime(CLOCK_MONOTONIC, &tc);
    fprintf(stderr, ";; phases: cards %.2f roots %.2f sweep %.2f ms (%u ref globals)\n",
            (ta.tv_sec - t0.tv_sec) * 1e3 + (ta.tv_nsec - t0.tv_nsec) / 1e6,
            (tb.tv_sec - ta.tv_sec) * 1e3 + (tb.tv_nsec - ta.tv_nsec) / 1e6,
            (tc.tv_sec - tb.tv_sec) * 1e3 + (tc.tv_nsec - tb.tv_nsec) / 1e6, rt_nref_globals);
  }
  if (major) {
    rt_gc_count++;
    old_at_major = live_bytes;
    u64 growth = live_bytes - mature_bytes;
    if (mature_bytes && growth < (512u << 20)) growth = 512u << 20;
    major_threshold = growth > major_min ? growth : major_min;
  } else {
    rt_minor_count++;
  }
  /* Amortize scanning roots and dirty cards on a large retained heap.
   * Limit the extra headroom and preserve an explicit latency budget. */
  if (!fixed_nursery) nursery = automatic_nursery();
  rt_alloc_left = (i64)nursery;
  if (verbose) {
    clock_gettime(CLOCK_MONOTONIC, &t1);
    fprintf(stderr, ";; gc %s %llu: %llu MB live, %llu KB marked, %u blocks, %.2f ms\n",
            middle ? "middle" : major ? "major" : "minor", (unsigned long long)(major ? rt_gc_count : rt_minor_count),
            (unsigned long long)(live_bytes >> 20), (unsigned long long)(promoted >> 10), nblocks,
            (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) / 1e6);
  }
}

static void collect(int force_major) {
  /* a major collection when the old objects have grown enough */
  rt_stop_world();
  collect_(force_major || live_bytes > old_at_major + major_threshold, force_major, 0);
  rt_start_world();
}

/* a collection now, minor or major as allocation would start it, when
 * ALLOCATED octets or more were allocated since the last one: for a
 * program that collects while it waits (a window between its frames), so
 * that the collections come there rather than in the middle of its work.
 * 1 when it collected. */
int rt_gc_idle(i64 allocated) {
  int locked = rt_parallel;
  if (locked) rt_heap_lock();
  int due = (i64)nursery - (rt_alloc_left + unused_credit()) >= allocated;
  if (due) collect(0);
  if (locked) rt_heap_unlock();
  return due;
}

/* Preserve outstanding allocation charges while changing the interval.
 * Zero restores automatic sizing; return the previous explicit interval. */
i64 rt_gc_set_nursery(i64 bytes) {
  if (bytes < 0) rt_trap("negative nursery size");
  int locked = rt_parallel;
  if (locked) rt_heap_lock();
  i64 previous = fixed_nursery ? (i64)nursery : 0;
  return_credit();
  i64 spent = (i64)nursery - rt_alloc_left;
  fixed_nursery = bytes != 0;
  nursery = fixed_nursery ? (u64)bytes : automatic_nursery();
  rt_alloc_left = (i64)nursery - spent;
  if (locked) rt_heap_unlock();
  return previous;
}

/* Trace the unsealed heap and references from sealed objects at a
 * lifetime boundary. Every escaping object keeps its existing address. */
static void checkpoint(int replace_snapshot) {
  int locked = rt_parallel;
  if (locked) rt_heap_lock();
  rt_stop_world();
  collect_(1, replace_snapshot, 1);
  rt_start_world();
  if (locked) rt_heap_unlock();
}

void rt_gc_snapshot(void) { checkpoint(1); }
void rt_gc_checkpoint(void) { checkpoint(0); }

/* Total bytes charged to the heap allocator, including reclaimed cells. */
u64 rt_bytes_allocated(void) {
  int locked = rt_parallel;
  if (locked) rt_heap_lock();
  u64 total = allocated_before_gc + (nursery - (rt_alloc_left + unused_credit()));
  if (locked) rt_heap_unlock();
  return total;
}

void rt_gc(void) {
  int locked = rt_parallel;
  if (locked) rt_heap_lock();
  collect(1);
  if (locked) rt_heap_unlock();
}
