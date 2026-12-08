/* Exercise the real collector with a reference vector and a single scalar
 * structure. The runtime hooks below are for a single mutator. */
#include "clysm-rt.h"
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

_Atomic int rt_parallel, rt_stopping;
_Thread_local R rt_exn;
const u32 rt_ntids = 3, rt_nref_globals = 1;
const RtTypeDesc rt_types[] = {{0}, {1, 16, 0, 0}, {2, 8, 1, 0}};
const u16 rt_field_offsets[] = {0};
R rt_gr[1];

void rt_heap_lock(void) {}
void rt_heap_unlock(void) {}
void rt_stop_world(void) {}
void rt_start_world(void) {}
void rt_scan_threads(void (*scan)(void *, void *)) { (void)scan; }
void rt_trap(const char *message) { fprintf(stderr, "%s\n", message); abort(); }
void rt_gc_init(void);
void rt_gc(void);
i64 rt_gc_set_nursery(i64 bytes);

enum { vectors = 6, length = (5u << 20) / sizeof(R) };
static R complemented_addresses[vectors];

__attribute__((noinline)) static void dirty_large_arrays(void) {
  for (unsigned j = 0; j < vectors; j++) {
    R array = rt_alloc_array_nz(2, length, sizeof(R), 0);
    for (unsigned i = 0; i < length; i++)
      RT_AELT(R, array, i) = RT_I31(j + 1);
    complemented_addresses[j] = ~array;
  }
}

__attribute__((noinline)) static void reuse_large_arrays(void) {
  unsigned reused = 0;
  for (unsigned j = 0; j < vectors; j++) {
    R array = j % 2 ? rt_alloc_array(2, length, sizeof(R))
                    : rt_alloc_array_nz(2, length, sizeof(R), 1);
    assert(RT_ALEN(array) == length && RT_TID(array) == 2);
    for (unsigned k = 0; k < vectors; k++)
      reused += complemented_addresses[k] == ~array;
    for (unsigned i = 0; i < length; i++)
      assert(RT_AELT(R, array, i) == 0);
    if (j == 0) {
      rt_gr[0] = array;
      R child = rt_alloc(1, 16);
      RT_FLD(u64, child, 8) = 0x12345678;
      RT_AELT(R, array, length - 1) = child;
      rt_wb(array, &RT_AELT(R, array, length - 1), child);
    }
  }
  assert(reused > 0);
}

int main(void) {
  rt_stack_base = __builtin_frame_address(0);
  rt_gc_init();
  rt_gc_set_nursery(512ll << 20);
  dirty_large_arrays();
  rt_gc();
  reuse_large_arrays();
  rt_gc();
  assert(RT_FLD(u64, RT_AELT(R, rt_gr[0], length - 1), 8) == 0x12345678);
  return 0;
}
