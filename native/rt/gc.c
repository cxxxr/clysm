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
 * type id, 0 when the cell is free, and has the mark bit (bit 31) during a
 * collection. */
#include "clysm-rt.h"
#include <stdio.h>
#include <stdlib.h>
#include <sys/mman.h>
#include <time.h>

#define BLOCK_SHIFT 16
#define BLOCK_SIZE ((u64)1 << BLOCK_SHIFT)
#define MARK 0x80000000u
#define MAX_SMALL 32768

enum { B_FREE = 0, B_SMALL, B_LARGE, B_TAIL };
typedef struct { u8 kind; u8 cls; u32 span; u32 head; u32 next_free; u32 live; } Block;

static char *heap;              /* the reserved region */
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
/* the free cells of each class (linked through the word at offset 8; the
 * rest of a free cell is not zeroed), and the part of a fresh block not
 * handed out yet (zeroed).  The inline fast path (clysm-rt.h) uses them. */
R rt_freelist[NCLS];
char *rt_bump[NCLS], *rt_bump_end[NCLS];
#define freelist rt_freelist
#define bump rt_bump
#define bump_end rt_bump_end
/* bytes that may still be allocated before the next collection */
i64 rt_alloc_left = 64 << 20;

static u64 threshold = 64u << 20, live_bytes;
static int verbose;
u64 rt_gc_count;

/* the stack of the thread being run: [sp, rt_stack_base) is scanned */
void *rt_stack_base;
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
  u32 c = 0;
  for (u32 s = 0; s <= MAX_SMALL / 8; s++) {
    while (cls_size[c] < s * 8) c++;
    cls_of[s] = (u8)c;
  }
  const char *t = getenv("CLYSM_GC_MB");
  if (t) threshold = strtoull(t, NULL, 10) << 20;
  rt_alloc_left = (i64)threshold;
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

static char *refill(u32 c) {
  u32 b = new_block();
  blocks[b].kind = B_SMALL;
  blocks[b].cls = (u8)c;
  char *start = block_addr(b);
  /* not zeroed: a cell is when it is handed out (rt_alloc) or written whole
   * (rt_alloc_nz); until then the cells from bump[c] on are not objects
   * (find_object, sweep) */
  u32 size = cls_size[c];
  bump[c] = start + size;
  bump_end[c] = start + (BLOCK_SIZE / size) * size;
  return start;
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

/* a cell of SIZE bytes, zeroed if ZERO (else only the word at offset 8 may
 * hold the link of the free list) */
static inline char *alloc_cell(u64 size, int zero) {
  if (RT_UNLIKELY(size < 16)) size = 16;
  if (RT_UNLIKELY(rt_alloc_left < 0)) collect();
  char *p;
  if (RT_LIKELY(size <= MAX_SMALL)) {
    u32 c = cls_of[(size + 7) >> 3];
    rt_alloc_left -= cls_size[c];
    p = (char *)freelist[c];
    if (p) freelist[c] = *(R *)(p + 8);
    else if (bump[c] < bump_end[c]) { p = bump[c]; bump[c] += cls_size[c]; }
    else p = refill(c);
    if (zero) memset(p, 0, cls_size[c]);
  } else {
    rt_alloc_left -= (i64)size;
    p = (char *)alloc_large(size);
  }
  return p;
}

R rt_alloc(u32 tid, u64 size) {
  char *p = alloc_cell(size, 1);
  *(u32 *)p = tid;
  return (R)p;
}

/* the slow path of rt_alloc_nz (clysm-rt.h): a collection, a new block or
 * a large object */
R rt_alloc_slow(u32 tid, u64 size) {
  char *p = alloc_cell(size, 0);
  *(u32 *)p = tid;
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

static void mpush(R obj) {
  u32 *h = (u32 *)obj;
  if (*h & MARK) return;
  *h |= MARK;
  u64 bi = (u64)(obj - (R)heap) >> BLOCK_SHIFT;
  if (bi < nblocks) blocks[bi].live++;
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
    u32 size = cls_size[bl->cls];
    u64 i = (u64)((char *)w - start) / size;
    if ((i + 1) * size > BLOCK_SIZE) return 0;
    char *cell = start + i * size;
    /* the cells of the block being filled not handed out yet */
    if (start == (char *)(((R)bump_end[bl->cls] - 1) & ~(R)(BLOCK_SIZE - 1)) && bump_end[bl->cls]
        && cell >= bump[bl->cls]) return 0;
    if ((*(u32 *)cell & ~MARK) == 0) return 0;
    return (R)cell;
  }
  case B_TAIL: b = bl->head; /* fall through */
  case B_LARGE: {
    char *cell = block_addr(b);
    if ((*(u32 *)cell & ~MARK) == 0) return 0;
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

static void drain(void) {
  while (msp) {
    R o = mstack[--msp];
    u32 tid = *(u32 *)o & ~MARK;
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
        R *e = (R *)((char *)o + 8);
        for (u32 k = 0; k < n; k++) { R v = e[k]; if (v && !(v & 1)) mpush(v); }
      }
    } else if (tid == TID_EXN) {
      u32 n = RT_ALEN(o);
      for (u32 k = 0; k < n; k++) mark_conservative(RT_EXN_GET(o, k, R));
    }
  }
}

extern R rt_exn;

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
  volatile R anchor = 0;
  scan_range((void *)&anchor, rt_stack_base);
  scan_range((void *)&jb, (void *)((char *)&jb + sizeof jb));
  if (rt_scan_other_stacks) rt_scan_other_stacks(scan_range);
  drain();
}

/* ------------------------------------------------------------------
 * Sweeping
 * ------------------------------------------------------------------ */

static void sweep(void) {
  /* the cells not handed out of the blocks being filled */
  char *fill_from[NCLS], *fill_block[NCLS];
  for (u32 c = 0; c < NCLS; c++) {
    fill_from[c] = bump[c];
    fill_block[c] = bump_end[c] ? (char *)(((R)bump_end[c] - 1) & ~(R)(BLOCK_SIZE - 1)) : NULL;
    freelist[c] = 0;
  }
  free_blocks = UINT32_MAX;
  live_bytes = 0;
  for (u32 b = 0; b < nblocks; b++) {
    Block *bl = &blocks[b];
    char *start = block_addr(b);
    switch (bl->kind) {
    case B_SMALL: {
      u32 size = cls_size[bl->cls];
      char *end = start + (BLOCK_SIZE / size) * size;
      if (bl->live == 0) {
        /* no cell is marked: the block is free, its cells not looked at
         * (their headers stay: find_object does not look into a free block,
         * and refill hands its cells out from the start) */
        bl->kind = B_FREE;
        bl->next_free = free_blocks;
        free_blocks = b;
        break;
      }
      bl->live = 0;
      if (fill_block[bl->cls] == start)
        for (char *p = fill_from[bl->cls]; p < end; p += size) *(u32 *)p = 0;
      R first = 0, *last = &first;
      u64 live = 0;
      for (char *p = start; p < end; p += size) {
        u32 *h = (u32 *)p;
        if (*h & MARK) { *h &= ~MARK; live++; continue; }
        *h = 0;
        *last = (R)p;
        last = (R *)(p + 8);
      }
      if (live == 0) {
        bl->kind = B_FREE;
        bl->next_free = free_blocks;
        free_blocks = b;
      } else {
        *last = freelist[bl->cls];
        freelist[bl->cls] = first;
        live_bytes += live * size;
      }
      break;
    }
    case B_LARGE: {
      u32 *h = (u32 *)start;
      u32 n = bl->span;
      bl->live = 0;
      if (*h & MARK) { *h &= ~MARK; live_bytes += (u64)n << BLOCK_SHIFT; b += n - 1; break; }
      *h = 0;
      madvise(start, (u64)n << BLOCK_SHIFT, MADV_DONTNEED);
      for (u32 i = 0; i < n; i++) {
        blocks[b + i].kind = B_FREE;
        blocks[b + i].next_free = free_blocks;
        free_blocks = b + i;
      }
      b += n - 1;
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

void rt_flush_output(void);

static void collect(void) {
  struct timespec t0, t1;
  if (verbose) clock_gettime(CLOCK_MONOTONIC, &t0);
  mark_roots();
  sweep();
  rt_gc_count++;
  u64 min = 64u << 20;
  const char *t = getenv("CLYSM_GC_MB");
  if (t) min = strtoull(t, NULL, 10) << 20;
  threshold = live_bytes > min ? live_bytes : min;
  rt_alloc_left = (i64)threshold;
  if (verbose) {
    clock_gettime(CLOCK_MONOTONIC, &t1);
    fprintf(stderr, ";; gc %llu: %llu MB live, %u blocks, %.1f ms\n", (unsigned long long)rt_gc_count,
            (unsigned long long)(live_bytes >> 20), nblocks,
            (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) / 1e6);
  }
}

void rt_gc(void) { collect(); }
