/* clysm-rt.h — the runtime of Clysm's native back end (native/wasm-c.lisp)
 *
 * A reference (R) is 0 (null), a tagged immediate integer, the address of a
 * C function (a function reference), or the address of an object of the
 * heap: a header word (u32 type id, u32 the length of an array) and the
 * fields or elements.  See docs/NATIVE.md. */
#ifndef CLYSM_RT_H
#define CLYSM_RT_H

#include <stdint.h>
#include <string.h>
#include <stddef.h>

typedef uint8_t u8;
typedef uint16_t u16;
typedef uint32_t u32;
typedef uint64_t u64;
typedef int32_t i32;
typedef int64_t i64;
typedef float f32;
typedef double f64;
typedef uintptr_t R;
typedef uint64_t v128 __attribute__((vector_size(16)));
typedef int64_t i64x2 __attribute__((vector_size(16)));
typedef uint32_t u32x4 __attribute__((vector_size(16)));
typedef int32_t i32x4 __attribute__((vector_size(16)));

#define RT_NORETURN __attribute__((noreturn))
#define RT_LIKELY(x) __builtin_expect(!!(x), 1)
#define RT_UNLIKELY(x) __builtin_expect(!!(x), 0)

/* a tail call: guaranteed by GCC whatever the signatures (no argument is
 * on the stack: those registers would not take are in rt_xargs); clang
 * guarantees it only between identical signatures, and makes the others
 * sibling calls when it optimizes */
#if !defined(__clang__) && !defined(RT_NO_MUSTTAIL) && defined(__has_attribute)
#if __has_attribute(musttail)
#define RT_MUSTTAIL __attribute__((musttail))
#endif
#endif
#ifndef RT_MUSTTAIL
#define RT_MUSTTAIL   /* (GCC before 15, clang: a sibling call when optimized) */
#endif

/* the jumps of non-local exits: GCC's builtins (they save three words and
 * no signal mask) where there are, _setjmp elsewhere (clang on arm64) */
#if !defined(RT_PORTABLE_SETJMP) && (defined(__GNUC__) && !defined(__clang__) || defined(__x86_64__))
typedef void *RtJmpBuf[5];
#define RT_SETJMP(b) __builtin_setjmp(b)
#define RT_LONGJMP(b) __builtin_longjmp(b, 1)
#else
#include <setjmp.h>
typedef jmp_buf RtJmpBuf;
#define RT_SETJMP(b) _setjmp(b)
#define RT_LONGJMP(b) _longjmp(b, 1)
#endif
extern _Thread_local u64 rt_xargs[256];

/* Native mutators and published foreign frames (downward-growing stacks). */
#include <setjmp.h>
#include <stdatomic.h>
extern _Atomic int rt_parallel, rt_stopping;
#ifdef CLYSM_SINGLE_THREAD
#define RT_WORKERS_ENABLED 0
#else
#define RT_WORKERS_ENABLED 1
#endif
extern _Thread_local void *rt_stack_base;
extern _Thread_local R rt_local_roots[3]; /* dynstate, multiple values, hash cache */
void rt_attach_main(void);
void rt_worker_globals(void);
/* Capture the live stack boundary as well as the registers. Local spill
 * slots and the compiler's saved registers can lie below a C local. */
static inline __attribute__((always_inline)) void *rt_stack_pointer(void) {
  void *sp;
#if defined(__x86_64__)
  __asm__ volatile("mov %%rsp, %0" : "=r"(sp) :: "memory");
#elif defined(__aarch64__)
  __asm__ volatile("mov %0, sp" : "=r"(sp) :: "memory");
#endif
  return sp;
}
void rt_park(void *low);
#define RT_FOREIGN_ENTER(saved) do { __builtin_unwind_init(); (void)setjmp(saved); rt_park(rt_stack_pointer()); } while (0)
void rt_resume(void);
#ifdef CLYSM_SINGLE_THREAD
void rt_start_main_stack(size_t size, void (*entry)(void));
#endif
void rt_safepoint_slow(void);
/* (always_inline: every function entry and loop polls, and GCC does not
 * inline a plain static inline function at -O1) */
static inline __attribute__((always_inline)) void rt_safepoint(void) {
  if (RT_WORKERS_ENABLED && RT_UNLIKELY(atomic_load_explicit(&rt_stopping, memory_order_relaxed))) rt_safepoint_slow();
}
void *rt_callback_enter(void);
void rt_heap_lock(void);
void rt_heap_unlock(void);
void rt_stop_world(void);
void rt_start_world(void);
void rt_scan_threads(void (*scan)(void *, void *));
/* Dynamic bindings (docs/OS-THREADS.md).  Until the first OS worker starts,
 * bindings are shallow: the value field of a symbol (at RT_SYM_VALUE) is
 * its value, and the binding stack has pairs of symbol and old value.  The
 * first worker makes them deep for good (rt_deep, os.c): the field is the
 * global value, and a thread's stack has pairs of symbol and current value,
 * found without a search: rt_bslot gives, for each bucket of symbols (by
 * address: the collector does not move objects), the value slot of the
 * innermost entry of the bucket (null: none), and rt_bprev that of the
 * entry before it of the same bucket.  A stack put aside by a green thread
 * has pairs of symbol and current value in both. */
#define RT_SYM_VALUE 24   /* (native/wasm-c.lisp checks it) */
#define RT_BOUND_BUCKETS 4096
#define RT_BOUND_BUCKET(sym) ((u32)(((sym) >> 4) ^ ((sym) >> 16)) & (RT_BOUND_BUCKETS - 1))
extern int rt_deep;
extern _Thread_local R *rt_bslot[RT_BOUND_BUCKETS];
extern _Thread_local R **rt_bprev;
extern _Thread_local u32 rt_bprev_cap;
/* the binding stack STACK of DEPTH entries made the thread's (green threads) */
void rt_install_bindings(R stack, u32 depth);

/* traps */
RT_NORETURN void rt_trap(const char *what);
RT_NORETURN void rt_cast_fail(R v);
void rt_missing_import(const char *name);
void rt_host_error(u32 import);        /* made by the translation */
const char *rt_import_name(u32 import);
void rt_lisp_callback(u64 f, u64 frame);  /* made by the translation */

/* objects */
#define RT_TID(v) (*(u32 *)(v))
#define RT_HEAP_REF(v) ((v) != 0 && !((v) & 3))
#define RT_IS_TID(v, t) (RT_HEAP_REF(v) && RT_TID(v) == (t))
#define RT_IN_TIDS(v, lo, span) (RT_HEAP_REF(v) && (u32)(RT_TID(v) - (lo)) <= (u32)(span))
#define RT_FLD(ct, p, off) (*(ct *)((char *)(p) + (off)))
#define RT_ALEN(a) (*(u32 *)((char *)(a) + 4))
#define RT_AELT(ct, a, i) (((ct *)((char *)(a) + 8))[i])
#define RT_ACHECK(a, i) do { if (RT_UNLIKELY((u32)(i) >= RT_ALEN(a))) rt_trap("array index out of bounds"); } while (0)
#define RT_ARANGE(a, i, n) do { if (RT_UNLIKELY((u64)(u32)(i) + (u32)(n) > RT_ALEN(a))) rt_trap("array range out of bounds"); } while (0)

#define RT_I31(x) ((R)(((u64)(x) & 0x7FFFFFFFu) << 2) | 2)
#define RT_I31_S(v) ((u32)((i32)(u32)((v) >> 1) >> 1))
#define RT_I31_U(v) ((u32)((v) >> 2))

R rt_alloc(u32 tid, u64 size);           /* zeroed */
R rt_alloc_array(u32 tid, u32 n, u32 esize);

/* The allocation fast path (native/rt/gc.c has the rest): a bump pointer
 * through a run of free cells of the size class.  RT_ALLOC_NZ is an object
 * whose fields the caller then all writes before it allocates again
 * (struct.new, array.new, array.new_fixed): its cell is not zeroed. */
#define RT_MAX_SMALL 32768
extern char *rt_bump[], *rt_bump_end[];
extern u8 rt_cls_of[];
extern const u32 rt_cls_size[];
R rt_alloc_slow(u32 tid, u64 size);
static inline R rt_alloc_nz(u32 tid, u64 size) {
  if (RT_WORKERS_ENABLED && RT_UNLIKELY(rt_parallel)) return rt_alloc_slow(tid, size);
  if (RT_LIKELY(size <= RT_MAX_SMALL)) {
    /* Small structs have a constant size at the call site. The first
     * fifteen classes are 16, 24, ..., 128 bytes. */
    u32 c;
    u32 cs;
    if (__builtin_constant_p(size) && size <= 128) {
      cs = size < 16 ? 16 : (size + 7) & ~(u64)7;
      c = (u32)(cs - 16) / 8;
    } else {
      c = rt_cls_of[(size + 7) >> 3];
      cs = rt_cls_size[c];
    }
    char *p = rt_bump[c];
    if (RT_LIKELY(p < rt_bump_end[c])) {
      rt_bump[c] = p + cs;
      *(u32 *)p = tid;
      return (R)p;
    }
  }
  return rt_alloc_slow(tid, size);
}
/* Heap references are aligned. A 10 tag holds an i31. The entire odd
 * half of the word space holds signed 63-bit immutable Lisp integers. */
#define RT_WIDE_P(v) ((v) & 1)
#define RT_IS_I31(v) (((v) & 3) == 2)

static inline R rt_wide_integer(u32 tid, u64 x) {
  if (x + (UINT64_C(1) << 62) < (UINT64_C(1) << 63))
    return (x << 1) | 1;
  R p = rt_alloc_nz(tid, 16);
  RT_FLD(u64, p, 8) = x;
  return p;
}
static inline u64 rt_wide_value(R v) {
  return RT_WIDE_P(v) ? (u64)((i64)v >> 1) : RT_FLD(u64, v, 8);
}

/* The write barrier: a reference stored into an old object O (one marked
 * by the last collection) marks the card of the place P (native/rt/gc.c:
 * an old object's references to young ones). */
extern u8 *rt_cards, *rt_mature;
#define RT_MATURE_P(o) (rt_mature[((o) - rt_heap_base) >> 16])
extern u64 rt_ncards;
extern R rt_heap_base;
extern u64 *rt_markbits;
/* (O is an object of the heap: every object is) */
static inline int rt_old_p(R o) {
  u64 off = o - rt_heap_base;
  return (rt_markbits[off >> 10] >> ((off >> 4) & 63)) & 1;
}
/* (V: the reference stored; an i31 or null needs no card) */
static inline void rt_wb(R o, const void *p, R v) {
  if (RT_HEAP_REF(v) && RT_UNLIKELY(rt_old_p(o))) {
    /* Function references outside the heap and already marked objects
     * will never need to be discovered by a minor collection. */
    if (((v - rt_heap_base) >> 9) < rt_ncards) {
      u8 flags = RT_MATURE_P(o) ? 3 : 1;
      if (!rt_old_p(v) || (flags == 3 && !RT_MATURE_P(v)))
        __atomic_store_n(&rt_cards[((R)p - rt_heap_base) >> 9], flags, __ATOMIC_RELAXED);
    }
  }
}
static inline void rt_wb_range(R o, const void *p, u64 n) {
  if (!n || !rt_old_p(o)) return;
  u64 c0 = ((R)p - rt_heap_base) >> 9, c1 = ((R)p + n - 1 - rt_heap_base) >> 9;
  u8 flags = RT_MATURE_P(o) ? 3 : 1;
  for (; c0 <= c1; c0++) __atomic_store_n(&rt_cards[c0], flags, __ATOMIC_RELAXED);
}
/* (GLOBAL: the value field of the symbol SYM) */
#define RT_BSTACK() RT_FLD(R, rt_local_roots[0], 16)
R rt_special_get_slow(R sym, R *global, R *p);
static inline __attribute__((always_inline)) R rt_special_get(R sym, R *global) {
  if (!RT_WORKERS_ENABLED || RT_LIKELY(!rt_deep)) return *global;
  R *p = rt_bslot[RT_BOUND_BUCKET(sym)];
  if (RT_LIKELY(p == 0)) return *global;
  if (RT_LIKELY(p[-1] == sym)) return *p;
  return rt_special_get_slow(sym, global, p);
}
/* (compiled code binds and unbinds by these, not by calls: native/wasm-c.lisp) */
R rt_bind_room(R dyn, u32 n);
static inline __attribute__((always_inline)) void rt_bind(R sym, R value) {
  R dyn = rt_local_roots[0], stack = RT_FLD(R, dyn, 16);
  u32 n = RT_FLD(u32, dyn, 8);
  /* (no write barrier for the entries: the collector scans them, rt_scan_threads) */
  if (!RT_WORKERS_ENABLED || RT_LIKELY(!rt_deep)) {
    if (RT_UNLIKELY(n == RT_ALEN(stack))) stack = rt_bind_room(dyn, n);
    R *e = &RT_AELT(R, stack, n), *field = &RT_FLD(R, sym, RT_SYM_VALUE);
    e[0] = sym;
    e[1] = *field;
    *field = value;
    rt_wb(sym, field, value);
  } else {
    if (RT_UNLIKELY(n == RT_ALEN(stack) || n / 2 >= rt_bprev_cap)) stack = rt_bind_room(dyn, n);
    R *e = &RT_AELT(R, stack, n);
    e[0] = sym;
    e[1] = value;
    R **b = &rt_bslot[RT_BOUND_BUCKET(sym)];
    rt_bprev[n / 2] = *b;
    *b = e + 1;
  }
  RT_FLD(u32, dyn, 8) = n + 2;
}
static inline __attribute__((always_inline)) void rt_unbind(u32 depth) {
  R dyn = rt_local_roots[0], stack = RT_FLD(R, dyn, 16);
  u32 top = RT_FLD(u32, dyn, 8);
  if (RT_UNLIKELY(depth > top || depth % 2)) rt_trap("invalid binding depth");
  if (!RT_WORKERS_ENABLED || RT_LIKELY(!rt_deep)) {
    for (u32 i = top; i > depth; ) {
      i -= 2;
      R *e = &RT_AELT(R, stack, i), *field = &RT_FLD(R, e[0], RT_SYM_VALUE);
      *field = e[1];
      rt_wb(e[0], field, e[1]);
      e[0] = 0;
      e[1] = 0;
    }
  } else {
    for (u32 i = top; i > depth; ) {
      i -= 2;
      R *e = &RT_AELT(R, stack, i);
      rt_bslot[RT_BOUND_BUCKET(e[0])] = rt_bprev[i / 2];
      e[0] = 0;
      e[1] = 0;
    }
  }
  RT_FLD(u32, dyn, 8) = depth;
}
void rt_special_set_slow(R sym, R *global, R value);
static inline __attribute__((always_inline)) void rt_special_set(R sym, R *global, R value) {
  if (RT_WORKERS_ENABLED && RT_UNLIKELY(rt_deep && rt_bslot[RT_BOUND_BUCKET(sym)] != 0)) { rt_special_set_slow(sym, global, value); return; }
  *global = value;
  rt_wb(sym, global, value);
}
/* zeroed, SIZE a constant mostly */
static inline R rt_alloc_z(u32 tid, u64 size) {
  R p = rt_alloc_nz(tid, size);
  if (size > 8) memset((char *)p + 8, 0, size - 8);
  return p;
}
/* an array whose elements the caller writes all (ZERO: zeroed) */
static inline R rt_alloc_array_nz(u32 tid, u32 n, u32 esize, int zero) {
  u64 bytes = (u64)n * esize;
  R a = rt_alloc_nz(tid, (8 + bytes + 7) & ~(u64)7);
  RT_ALEN(a) = n;
  if (zero) memset((char *)a + 8, 0, bytes);
  else if (bytes & 7) *(u64 *)((char *)a + 8 + (bytes & ~(u64)7)) = 0;   /* the padding */
  return a;
}
R rt_array_new_data(u32 tid, u32 esize, u32 seg, u32 off, u32 n);
void rt_array_init_data(R a, u32 esize, u32 seg, u32 i, u32 off, u32 n);

/* the collector's description of the types (made by the translation) */
typedef struct { u32 kind, size, a, b; } RtTypeDesc;  /* struct: 1 size first-offset count; array: 2 esize traced 0 */
extern const u32 rt_ntids;
extern const RtTypeDesc rt_types[];
extern const u16 rt_field_offsets[];
extern R rt_gr[];
extern const u32 rt_nref_globals;

/* non-local exits */
typedef struct RtHandler { RtJmpBuf jb; struct RtHandler *prev; } RtHandler;
extern _Thread_local RtHandler *rt_handler;
extern _Thread_local R rt_exn;
R rt_make_exn(u32 tag, u32 n);
RT_NORETURN void rt_throw(R exn);
#define RT_EXN_TAG(e) (*(u64 *)((char *)(e) + 8))
#define RT_EXN_SET(e, i, ct, v) (*(ct *)((char *)(e) + 16 + 8 * (i)) = (v))
#define RT_EXN_GET(e, i, ct) (*(ct *)((char *)(e) + 16 + 8 * (i)))

/* linear memory, data, the table */
extern u8 *rt_mem;
extern u32 rt_mem_pages;
extern const u32 rt_mem_initial_pages;
u32 rt_mem_grow(u32 pages);
extern const u8 *const rt_data[];
extern u32 rt_data_len[];
void rt_memory_init(u32 seg, u32 dst, u32 src, u32 n);
extern R rt_table[];
extern const u32 rt_table_size;
static inline R rt_table_get(u32 i) {
  if (RT_UNLIKELY(i >= rt_table_size)) rt_trap("table index out of bounds");
  return rt_table[i];
}

/* made by the translation */
void rt_init_globals(void);
void rt_run_start(void);

/* numbers */
static inline f32 rt_f32_bits(u32 b) { f32 f; memcpy(&f, &b, 4); return f; }
static inline f64 rt_f64_bits(u64 b) { f64 f; memcpy(&f, &b, 8); return f; }
static inline u32 rt_bits_f32(f32 f) { u32 b; memcpy(&b, &f, 4); return b; }
static inline u64 rt_bits_f64(f64 f) { u64 b; memcpy(&b, &f, 8); return b; }
static inline u32 rt_rotl32(u32 a, u32 b) { b &= 31; return b ? (a << b) | (a >> (32 - b)) : a; }
static inline u32 rt_rotr32(u32 a, u32 b) { b &= 31; return b ? (a >> b) | (a << (32 - b)) : a; }
static inline u64 rt_rotl64(u64 a, u64 b) { b &= 63; return b ? (a << b) | (a >> (64 - b)) : a; }
static inline u64 rt_rotr64(u64 a, u64 b) { b &= 63; return b ? (a >> b) | (a << (64 - b)) : a; }
static inline u32 rt_clz32(u32 a) { return a ? (u32)__builtin_clz(a) : 32; }
static inline u32 rt_ctz32(u32 a) { return a ? (u32)__builtin_ctz(a) : 32; }
static inline u64 rt_clz64(u64 a) { return a ? (u64)__builtin_clzll(a) : 64; }
static inline u64 rt_ctz64(u64 a) { return a ? (u64)__builtin_ctzll(a) : 64; }
static inline u32 rt_div_s32(u32 a, u32 b) {
  if (RT_UNLIKELY(b == 0)) rt_trap("integer divide by zero");
  if (RT_UNLIKELY(a == 0x80000000u && b == 0xFFFFFFFFu)) rt_trap("integer overflow");
  return (u32)((i32)a / (i32)b);
}
static inline u32 rt_div_u32(u32 a, u32 b) { if (RT_UNLIKELY(b == 0)) rt_trap("integer divide by zero"); return a / b; }
static inline u32 rt_rem_s32(u32 a, u32 b) {
  if (RT_UNLIKELY(b == 0)) rt_trap("integer divide by zero");
  if (RT_UNLIKELY(b == 0xFFFFFFFFu)) return 0;
  return (u32)((i32)a % (i32)b);
}
static inline u32 rt_rem_u32(u32 a, u32 b) { if (RT_UNLIKELY(b == 0)) rt_trap("integer divide by zero"); return a % b; }
static inline u64 rt_div_s64(u64 a, u64 b) {
  if (RT_UNLIKELY(b == 0)) rt_trap("integer divide by zero");
  if (RT_UNLIKELY(a == 0x8000000000000000ull && b == ~0ull)) rt_trap("integer overflow");
  return (u64)((i64)a / (i64)b);
}
static inline u64 rt_div_u64(u64 a, u64 b) { if (RT_UNLIKELY(b == 0)) rt_trap("integer divide by zero"); return a / b; }
static inline u64 rt_rem_s64(u64 a, u64 b) {
  if (RT_UNLIKELY(b == 0)) rt_trap("integer divide by zero");
  if (RT_UNLIKELY(b == ~0ull)) return 0;
  return (u64)((i64)a % (i64)b);
}
static inline u64 rt_rem_u64(u64 a, u64 b) { if (RT_UNLIKELY(b == 0)) rt_trap("integer divide by zero"); return a % b; }

static inline f32 rt_fminf(f32 a, f32 b) {
  if (a != a || b != b) return __builtin_nanf("");
  if (a == b) return rt_bits_f32(a) & 0x80000000u ? a : b;
  return a < b ? a : b;
}
static inline f32 rt_fmaxf(f32 a, f32 b) {
  if (a != a || b != b) return __builtin_nanf("");
  if (a == b) return rt_bits_f32(a) & 0x80000000u ? b : a;
  return a > b ? a : b;
}
static inline f64 rt_fmin(f64 a, f64 b) {
  if (a != a || b != b) return __builtin_nan("");
  if (a == b) return rt_bits_f64(a) >> 63 ? a : b;
  return a < b ? a : b;
}
static inline f64 rt_fmax(f64 a, f64 b) {
  if (a != a || b != b) return __builtin_nan("");
  if (a == b) return rt_bits_f64(a) >> 63 ? b : a;
  return a > b ? a : b;
}

/* float -> integer: trapping, and saturating */
#define RT_TRUNC(name, rt, ft, lo, hi, cast)                                   \
  static inline rt name(ft x) {                                                \
    if (RT_UNLIKELY(x != x)) rt_trap("invalid conversion to integer");         \
    if (RT_UNLIKELY(!(x > (ft)(lo) && x < (ft)(hi)))) rt_trap("integer overflow"); \
    return (rt)(cast)x;                                                        \
  }
RT_TRUNC(rt_i32_trunc_f32_s, u32, f32, -2147483904.0, 2147483648.0, i32)
RT_TRUNC(rt_i32_trunc_f32_u, u32, f32, -1.0, 4294967296.0, u32)
RT_TRUNC(rt_i32_trunc_f64_s, u32, f64, -2147483649.0, 2147483648.0, i32)
RT_TRUNC(rt_i32_trunc_f64_u, u32, f64, -1.0, 4294967296.0, u32)
RT_TRUNC(rt_i64_trunc_f32_s, u64, f32, -9223373136366403584.0, 9223372036854775808.0, i64)
RT_TRUNC(rt_i64_trunc_f32_u, u64, f32, -1.0, 18446744073709551616.0, u64)
RT_TRUNC(rt_i64_trunc_f64_s, u64, f64, -9223372036854777856.0, 9223372036854775808.0, i64)
RT_TRUNC(rt_i64_trunc_f64_u, u64, f64, -1.0, 18446744073709551616.0, u64)
#define RT_TRUNC_SAT(name, rt, ft, st, minv, maxv, lo, hi)                     \
  static inline rt name(ft x) {                                                \
    if (x != x) return 0;                                                      \
    if (x <= (ft)(lo)) return (rt)(st)(minv);                                  \
    if (x >= (ft)(hi)) return (rt)(st)(maxv);                                  \
    return (rt)(st)x;                                                          \
  }
RT_TRUNC_SAT(rt_i32_trunc_sat_f32_s, u32, f32, i32, INT32_MIN, INT32_MAX, -2147483648.0, 2147483648.0)
RT_TRUNC_SAT(rt_i32_trunc_sat_f32_u, u32, f32, u32, 0, UINT32_MAX, -1.0, 4294967296.0)
RT_TRUNC_SAT(rt_i32_trunc_sat_f64_s, u32, f64, i32, INT32_MIN, INT32_MAX, -2147483649.0, 2147483648.0)
RT_TRUNC_SAT(rt_i32_trunc_sat_f64_u, u32, f64, u32, 0, UINT32_MAX, -1.0, 4294967296.0)
RT_TRUNC_SAT(rt_i64_trunc_sat_f32_s, u64, f32, i64, INT64_MIN, INT64_MAX, -9223372036854775808.0, 9223372036854775808.0)
RT_TRUNC_SAT(rt_i64_trunc_sat_f32_u, u64, f32, u64, 0, UINT64_MAX, -1.0, 18446744073709551616.0)
RT_TRUNC_SAT(rt_i64_trunc_sat_f64_s, u64, f64, i64, INT64_MIN, INT64_MAX, -9223372036854775808.0, 9223372036854775808.0)
RT_TRUNC_SAT(rt_i64_trunc_sat_f64_u, u64, f64, u64, 0, UINT64_MAX, -1.0, 18446744073709551616.0)

/* SIMD */
static inline v128 rt_i64x2_splat(u64 x) { return (v128){x, x}; }
static inline v128 rt_i32x4_splat(u32 x) { return (v128)(u32x4){x, x, x, x}; }
static inline v128 rt_extmul_low_u(v128 a, v128 b) {
  u32x4 x = (u32x4)a, y = (u32x4)b; return (v128){(u64)x[0] * y[0], (u64)x[1] * y[1]};
}
static inline v128 rt_extmul_high_u(v128 a, v128 b) {
  u32x4 x = (u32x4)a, y = (u32x4)b; return (v128){(u64)x[2] * y[2], (u64)x[3] * y[3]};
}
static inline v128 rt_extmul_low_s(v128 a, v128 b) {
  i32x4 x = (i32x4)a, y = (i32x4)b; return (v128){(u64)((i64)x[0] * y[0]), (u64)((i64)x[1] * y[1])};
}
static inline v128 rt_extmul_high_s(v128 a, v128 b) {
  i32x4 x = (i32x4)a, y = (i32x4)b; return (v128){(u64)((i64)x[2] * y[2]), (u64)((i64)x[3] * y[3])};
}

#endif
