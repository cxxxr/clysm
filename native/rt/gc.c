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
 * after each CLYSM_NURSERY_MB (64) of allocation, a major one when the old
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
u64 rt_ncards;
u64 *rt_markbits;
#define markbits rt_markbits
static u64 heap_blocks_max;
static u32 nblocks;             /* blocks used so far (high water) */
static Block *blocks;
static u32 free_blocks = UINT32_MAX;   /* a list of free blocks, through next_free */

const u32 rt_cls_size[] = {16, 24, 32, 40, 48, 56, 64, 80, 96, 112, 128, 160, 192, 224, 256,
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
/* bytes that may still be allocated before the next collection */
i64 rt_alloc_left = 64 << 20;

static u64 nursery = 64u << 20;      /* allocation between minor collections */
static u64 major_min = 64u << 20;    /* growth of the old objects for a major one */
static u64 major_threshold = 64u << 20;
static u64 live_bytes;               /* marked after the last collection */
static u64 old_at_major;             /* live after the last major collection */
static u64 promoted;                 /* octets marked by this collection */
static u64 rt_minor_count;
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
  heap_blocks_max = size >> BLOCK_SHIFT;
  blocks = mmap(NULL, heap_blocks_max * sizeof(Block), PROT_READ | PROT_WRITE,
                MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (blocks == MAP_FAILED) { perror("clysm: reserving the heap"); exit(3); }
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
  if (ny) nursery = strtoull(ny, NULL, 10) << 20;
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
  if (nblocks >= heap_blocks_max) rt_trap("heap exhausted");
  return nblocks++;
}

static char *block_addr(u32 b) { return heap + ((u64)b << BLOCK_SHIFT); }

static void collect(void);

static inline int marked(R o);

/* the next run of free cells of class C in bump[c]..bump_end[c] */
static void next_run(u32 c) {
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
        return;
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
      blocks[b].kind = B_SMALL;
      blocks[b].cls = (u8)c;
      blocks[b].unswept = 1;
    }
    cur_block[c] = b;
    cursor[c] = block_addr(b);
  }
}

static R alloc_large(u64 size) {
  u32 n = (u32)((size + BLOCK_SIZE - 1) >> BLOCK_SHIFT);
  /* a run of N free blocks below the high water, else above it */
  u32 run = 0, b0 = 0;
  for (u32 b = 0; b < nblocks; b++) {
    if (blocks[b].kind == B_FREE) {
      if (run == 0) b0 = b;
      if (++run == n) goto found;
    } else run = 0;
  }
  if (nblocks + n > heap_blocks_max) rt_trap("heap exhausted");
  b0 = nblocks;
  nblocks += n;
  goto take;
found:
  /* unlink the run's blocks from the list of free blocks */
  {
    u32 *prev = &free_blocks;
    while (*prev != UINT32_MAX) {
      u32 b = *prev;
      if (b >= b0 && b < b0 + n) *prev = blocks[b].next_free; else prev = &blocks[b].next_free;
    }
  }
take:
  blocks[b0].kind = B_LARGE;
  blocks[b0].span = n;
  for (u32 i = 1; i < n; i++) { blocks[b0 + i].kind = B_TAIL; blocks[b0 + i].head = b0; }
  char *p = block_addr(b0);
  memset(p, 0, size);
  return (R)p;
}

/* a cell of SIZE bytes, zeroed if ZERO */
static inline char *alloc_cell(u64 size, int zero) {
  if (RT_UNLIKELY(size < 16)) size = 16;
  if (RT_UNLIKELY(rt_alloc_left < 0)) collect();
  char *p;
  if (RT_LIKELY(size <= MAX_SMALL)) {
    u32 c = cls_of[(size + 7) >> 3];
    rt_alloc_left -= cls_size[c];
    if (bump[c] >= bump_end[c]) next_run(c);
    p = bump[c];
    bump[c] += cls_size[c];
    if (zero) memset(p, 0, cls_size[c]);
  } else {
    rt_alloc_left -= (i64)size;
    p = (char *)alloc_large(size);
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
        if (v && !(v & 1)) mpush(v);
      }
    } else if (d->kind == 2 && d->a) {
      u32 n = RT_ALEN(o);
      if (hi > n) hi = n;
      R *e = (R *)((char *)o + 8);
      for (u32 k = lo; k < hi; k++) { R v = e[k]; if (v && !(v & 1)) mpush(v); }
    }
  } else if (tid == TID_EXN) {
    u32 n = RT_ALEN(o);
    for (u32 k = 0; k < n; k++) mark_conservative(RT_EXN_GET(o, k, R));
  }
}

static void drain(void) {
  while (msp) trace(mstack[--msp], 0, UINT32_MAX);
}

/* minor collections: the old objects on the cards written trace their
 * references */
static void scan_cards(void) {
  u64 ncards = (u64)nblocks << (BLOCK_SHIFT - 9);
  u64 *cw = (u64 *)rt_cards;
  for (u64 wi = 0; wi < ncards / 8; wi++) {
    if (!cw[wi]) continue;
    for (u64 ci = wi * 8; ci < wi * 8 + 8; ci++) {
      if (!rt_cards[ci]) continue;
      rt_cards[ci] = 0;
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
          if (p < end && *(u32 *)p && marked((R)p)) trace((R)p, 0, UINT32_MAX);
          p += size;
        }
        u64 coff = (u64)(cs - heap);
        if (!((markbits[coff >> 10] >> ((coff >> 4) & 63)) & 0xFFFFFFFFu)) continue;
        for (; p < ce && p < end; p += size)
          if (*(u32 *)p && marked((R)p)) trace((R)p, 0, UINT32_MAX);
      } else if (bl->kind == B_LARGE || bl->kind == B_TAIL) {
        R o = (R)block_addr(bl->kind == B_TAIL ? bl->head : b);
        if (!*(u32 *)o || !marked(o)) continue;
        /* (an array: the elements on the card) */
        i64 lo = ((i64)(cs - (char *)o) - 8) / 8, hi = ((i64)(ce - (char *)o) - 8 + 7) / 8;
        trace(o, lo < 0 ? 0 : (u32)lo, hi < 0 ? 0 : (u32)hi);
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

static void sweep(void) {
  for (u32 c = 0; c < NCLS; c++) sweep_list[c] = cur_block[c] = UINT32_MAX;
  free_blocks = UINT32_MAX;
  live_bytes = 0;
  for (u32 b = nblocks; b-- > 0;) {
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
      bl->next_sweep = sweep_list[bl->cls];
      sweep_list[bl->cls] = b;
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
      /* (the pages given back to the system only for a large run: a run
       * reused is zeroed by alloc_large anyway) */
      if (n >= 64) madvise(start, (u64)n << BLOCK_SHIFT, MADV_DONTNEED);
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
static void finish_sweeping(void) {
  for (u32 b = 0; b < nblocks; b++) {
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

static void collect_(int major) {
  struct timespec t0, t1;
  if (verbose) clock_gettime(CLOCK_MONOTONIC, &t0);
  promoted = 0;
  if (major) {
    finish_sweeping();
    memset(markbits, 0, (u64)nblocks << (BLOCK_SHIFT - 7));
    memset(rt_cards, 0, (u64)nblocks << (BLOCK_SHIFT - 9));
    for (u32 b = 0; b < nblocks; b++) blocks[b].live = 0;
  } else {
    scan_cards();
  }
  struct timespec ta, tb, tc;
  if (verbose) clock_gettime(CLOCK_MONOTONIC, &ta);
  mark_roots();
  if (verbose) clock_gettime(CLOCK_MONOTONIC, &tb);
  sweep();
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
    major_threshold = live_bytes > major_min ? live_bytes : major_min;
  } else {
    rt_minor_count++;
  }
  rt_alloc_left = (i64)nursery;
  if (verbose) {
    clock_gettime(CLOCK_MONOTONIC, &t1);
    fprintf(stderr, ";; gc %s %llu: %llu MB live, %llu KB marked, %u blocks, %.2f ms\n",
            major ? "major" : "minor", (unsigned long long)(major ? rt_gc_count : rt_minor_count),
            (unsigned long long)(live_bytes >> 20), (unsigned long long)(promoted >> 10), nblocks,
            (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) / 1e6);
  }
}

static void collect(void) {
  /* a major collection when the old objects have grown enough */
  rt_stop_world();
  collect_(live_bytes > old_at_major + major_threshold);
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
  int due = (i64)nursery - rt_alloc_left >= allocated;
  if (due) collect();
  if (locked) rt_heap_unlock();
  return due;
}

void rt_gc(void) {
  int locked = rt_parallel;
  if (locked) rt_heap_lock();
  rt_stop_world();
  collect_(1);
  rt_start_world();
  if (locked) rt_heap_unlock();
}
