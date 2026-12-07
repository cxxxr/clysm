/* Native mutators share the allocator lock. A collector waiting for a poll
 * drops it in pthread_cond_wait, so a competing allocator can acknowledge. */
#include "clysm-rt.h"
#include <pthread.h>
#include <stdlib.h>
#include <unistd.h>
#include <errno.h>
#include <fcntl.h>

typedef struct Mutator {
  struct Mutator *next;
  pthread_t tid;
  u64 id;
  int joining;
  R entry;
  void *low, *base;
  R *locals, *exception;
  u64 *args;
} Mutator;

static pthread_mutex_t world = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t changed = PTHREAD_COND_INITIALIZER;
static u64 last_id;
static Mutator main_thread, *threads;
static _Thread_local Mutator *self;
_Thread_local R rt_local_roots[3];
/* (bindings deep, and the entries of the binding stack by bucket: rt_bind) */
int rt_deep;
_Thread_local R *rt_bslot[RT_BOUND_BUCKETS];
_Thread_local R **rt_bprev;
_Thread_local u32 rt_bprev_cap;
_Atomic int rt_parallel, rt_stopping;
static void make_bindings_deep(void);

static void attach(Mutator *m) {
  self = m;
  m->locals = rt_local_roots;
  m->exception = &rt_exn;
  m->args = rt_xargs;
}

void rt_attach_main(void) {
  threads = &main_thread;
  attach(threads);
}

static void publish(void *low) {
  self->base = rt_stack_base;
  self->low = low;
  pthread_cond_broadcast(&changed);
}

static void resume_locked(void) {
  while (rt_stopping) pthread_cond_wait(&changed, &world);
  self->low = NULL;
}

void rt_park(void *low) {
  pthread_mutex_lock(&world);
  publish(low);
  pthread_mutex_unlock(&world);
}

void rt_resume(void) {
  pthread_mutex_lock(&world);
  resume_locked();
  pthread_mutex_unlock(&world);
}

/* Callbacks on a Lisp mutator re-enter from a published foreign frame. */
void *rt_callback_enter(void) {
  if (!self) rt_trap("callback on an unattached OS thread");
  void *low = self->low;
  if (low) rt_resume();
  return low;
}

static __attribute__((noinline)) void acknowledge(void) {
  jmp_buf saved;
  __builtin_unwind_init();
  (void)setjmp(saved);
  publish(rt_stack_pointer());
  resume_locked();
}

void rt_heap_lock(void) {
  pthread_mutex_lock(&world);
  if (rt_stopping) acknowledge();
}

void rt_heap_unlock(void) { pthread_mutex_unlock(&world); }
void rt_safepoint_slow(void) { rt_heap_lock(); rt_heap_unlock(); }

void rt_stop_world(void) {
  if (!rt_parallel) return;
  rt_stopping = 1;
  for (;;) {
    Mutator *m = threads;
    while (m && (m == self || m->low || !m->locals)) m = m->next;
    if (!m) break;
    pthread_cond_wait(&changed, &world);
  }
}

void rt_start_world(void) {
  if (!rt_parallel) return;
  rt_stopping = 0;
  pthread_cond_broadcast(&changed);
}

void rt_scan_threads(void (*scan)(void *, void *)) {
  for (Mutator *m = threads; m; m = m->next) {
    scan(&m->entry, &m->entry + 1);
    if (!m->locals) continue;
    scan(m->locals, m->locals + 3);
    /* the entries of the binding stack (rt_bind writes them without the
     * write barrier) */
    R dyn = m->locals[0];
    if (dyn) {
      R stack = RT_FLD(R, dyn, 16);
      if (stack) scan(&RT_AELT(R, stack, 0), &RT_AELT(R, stack, RT_FLD(u32, dyn, 8)));
    }
    scan(m->exception, m->exception + 1);
    scan(m->args, m->args + 256);
    if (m != self) scan(m->low, m->base);
  }
}

void rt_release_file_buffers(void);
void imp_env_flush(void);

static void *run_worker(void *arg) {
  Mutator *m = arg;
  rt_stack_base = __builtin_frame_address(0);
  pthread_mutex_lock(&world);
  while (rt_stopping) pthread_cond_wait(&changed, &world);
  attach(m);
  pthread_mutex_unlock(&world);
  rt_worker_globals();
  rt_lisp_callback(0, m->entry);
  imp_env_flush();
  rt_release_file_buffers();
  free(rt_bprev); rt_bprev = NULL; rt_bprev_cap = 0;
  rt_heap_lock();
  m->entry = 0;
  m->locals = NULL;
  pthread_cond_broadcast(&changed);
  rt_heap_unlock();
  return NULL;
}

u64 clysm_os_start(R entry) {
  if (!RT_WORKERS_ENABLED) {
    errno = ENOTSUP;
    return 0;
  }
  Mutator *m = calloc(1, sizeof *m);
  if (!m) return 0;
  rt_heap_lock();
  make_bindings_deep();
  rt_parallel = 1;
  m->id = ++last_id;
  m->entry = entry;
  m->next = threads;
  threads = m;
  if (pthread_create(&m->tid, NULL, run_worker, m)) {
    threads = m->next;
    free(m);
    m = NULL;
  }
  rt_heap_unlock();
  return m ? m->id : 0;
}

/* Single owner, one join. The generated foreign wrapper publishes the
 * caller before pthread_join. The finished entry has no Lisp roots. */
int clysm_os_join(u64 handle) {
  pthread_mutex_lock(&world);
  Mutator *m = threads;
  while (m && m->id != handle) m = m->next;
  if (!handle || !m || m->joining || m == self) {
    pthread_mutex_unlock(&world);
    return EINVAL;
  }
  m->joining = 1;
  pthread_mutex_unlock(&world);
  int err = pthread_join(m->tid, NULL);
  pthread_mutex_lock(&world);
  if (err) {
    m->joining = 0;
    pthread_mutex_unlock(&world);
    return err;
  }
  Mutator **p = &threads;
  while (*p != m) p = &(*p)->next;
  *p = m->next;
  pthread_mutex_unlock(&world);
  free(m);
  return 0;
}

/* The entries of the binding stack by bucket (RT_BOUND_BUCKET, clysm-rt.h):
 * rt_bslot[B] is the value slot of the innermost entry of a symbol of bucket
 * B (null: none), and rt_bprev[K] that of the entry of the same bucket
 * before entry K (the pair at 2K).  A read of a special finds its entry in
 * rt_bslot, or by following rt_bprev past the other symbols of its bucket:
 * no search of the stack.  Each OS thread has its own; a green thread's
 * stack is entered by rt_install_bindings, and a larger vector by
 * rt_bind_room, which move the slots. */

static void bprev_reserve(u32 entries) {
  if (entries <= rt_bprev_cap) return;
  u32 cap = rt_bprev_cap ? rt_bprev_cap : 256;
  while (cap < entries) cap *= 2;
  R **p = realloc(rt_bprev, cap * sizeof *p);
  if (!p) rt_trap("out of memory (binding stack)");
  rt_bprev = p; rt_bprev_cap = cap;
}

/* (P: the value slot of an entry of SYM's bucket other than SYM's) */
static R *binding(R sym, R *p) {
  R *base = &RT_AELT(R, RT_BSTACK(), 0);
  while (p) {
    if (p[-1] == sym) return p;
    p = rt_bprev[(p - 1 - base) / 2];
  }
  return NULL;
}

R rt_special_get_slow(R sym, R *global, R *p) {
  R *slot = binding(sym, p);
  return slot ? *slot : *global;
}

void rt_special_set_slow(R sym, R *global, R value) {
  R *slot = binding(sym, rt_bslot[RT_BOUND_BUCKET(sym)]);
  R owner = sym;
  if (slot) owner = RT_BSTACK();
  else slot = global;
  *slot = value;
  rt_wb(owner, slot, value);
}

/* (the slots of the entries of the stack STACK of DEPTH entries, from its
 * first) */
static void index_bindings(R stack, u32 depth) {
  bprev_reserve(depth / 2 + 1);
  for (u32 i = 0; i < depth; i += 2) {
    R **b = &rt_bslot[RT_BOUND_BUCKET(RT_AELT(R, stack, i))];
    rt_bprev[i / 2] = *b;
    *b = &RT_AELT(R, stack, i + 1);
  }
}
static void unindex_bindings(R stack, u32 depth) {
  for (u32 i = 0; i < depth; i += 2) rt_bslot[RT_BOUND_BUCKET(RT_AELT(R, stack, i))] = NULL;
}

/* room for one more entry on the binding stack of DYN, of N entries: its
 * vector (rt_bind) */
R rt_bind_room(R dyn, u32 n) {
  R stack = RT_FLD(R, dyn, 16);
  if (rt_deep) bprev_reserve(n / 2 + 1);
  if (n == RT_ALEN(stack)) {
    R next = rt_alloc_array(RT_TID(stack), n * 2, sizeof(R));
    stack = RT_FLD(R, dyn, 16);   /* (the same: the collector does not move it) */
    memcpy((void *)(next + 8), (void *)(stack + 8), n * sizeof(R));
    if (rt_deep) unindex_bindings(stack, n);
    RT_FLD(R, dyn, 16) = next;
    rt_wb(dyn, &RT_FLD(R, dyn, 16), next);
    if (rt_deep) index_bindings(next, n);
    stack = next;
  }
  return stack;
}

/* Shallow bindings: the values of the entries of STACK (DEPTH entries)
 * exchanged with those of the symbols, from the last entry (OUT: the
 * symbols get their old values back, the entries their current ones) or
 * from the first (the inverse) */
static void swap_bindings(R stack, u32 depth, int out) {
  for (u32 k = 0; k < depth; k += 2) {
    u32 i = out ? depth - 2 - k : k;
    R *e = &RT_AELT(R, stack, i), *field = &RT_FLD(R, e[0], RT_SYM_VALUE);
    R v = *field;
    *field = e[1];
    rt_wb(e[0], field, e[1]);
    e[1] = v;
  }
}

/* Make bindings deep (the first OS worker, before it starts): the calling
 * thread's entries get the current values, the symbols the global ones */
static void make_bindings_deep(void) {
  R dyn = rt_local_roots[0];
  if (rt_deep || !dyn) return;
  R stack = RT_FLD(R, dyn, 16);
  u32 top = RT_FLD(u32, dyn, 8);
  swap_bindings(stack, top, 1);
  rt_deep = 1;
  index_bindings(stack, top);
}

/* Install the binding stack STACK of DEPTH entries (another green thread's)
 * in place of the current one, which stays as it is. */
void rt_install_bindings(R stack, u32 depth) {
  R dyn = rt_local_roots[0], old = RT_FLD(R, dyn, 16);
  u32 top = RT_FLD(u32, dyn, 8);
  if (rt_deep) unindex_bindings(old, top);
  else swap_bindings(old, top, 1);
  /* (the entries of the stack put aside, no longer scanned as roots:
   * rt_scan_threads) */
  rt_wb_range(old, &RT_AELT(R, old, 0), top * sizeof(R));
  RT_FLD(R, dyn, 16) = stack;
  rt_wb(dyn, &RT_FLD(R, dyn, 16), stack);
  RT_FLD(u32, dyn, 8) = depth;
  if (rt_deep) index_bindings(stack, depth);
  else swap_bindings(stack, depth, 0);
}

void *clysm_mutex_new(void) {
  pthread_mutex_t *m = malloc(sizeof *m);
  if (m && pthread_mutex_init(m, NULL)) { free(m); return NULL; }
  return m;
}

void *clysm_condition_new(void) {
  pthread_cond_t *c = malloc(sizeof *c);
  if (c && pthread_cond_init(c, NULL)) { free(c); return NULL; }
  return c;
}

/* A mailbox holds one byte for the entire nonempty interval. Only its
 * mutex owner changes that byte. FD_CLOEXEC also applies to the writer. */
int clysm_mail_pipe(int *fds) {
  if (pipe(fds)) return -1;
  for (int i = 0; i < 2; i++)
    if (fcntl(fds[i], F_SETFD, FD_CLOEXEC) < 0 ||
        fcntl(fds[i], F_SETFL, O_NONBLOCK) < 0) {
      close(fds[0]); close(fds[1]); return -1;
    }
  return 0;
}
int clysm_mail_byte(int fd, int send) {
  char byte = 1;
  ssize_t n;
  do { n = send ? write(fd, &byte, 1) : read(fd, &byte, 1); } while (n < 0 && errno == EINTR);
  return n == 1 ? 0 : -1;
}
