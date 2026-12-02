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
_Atomic int rt_parallel, rt_stopping;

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
  rt_heap_lock();
  m->entry = 0;
  m->locals = NULL;
  pthread_cond_broadcast(&changed);
  rt_heap_unlock();
  return NULL;
}

u64 clysm_os_start(R entry) {
  Mutator *m = calloc(1, sizeof *m);
  if (!m) return 0;
  rt_heap_lock();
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

/* How many live entries of all binding stacks hash to each bucket
 * (RT_BOUND_BUCKET). A thread's own entries keep their bucket nonzero, so a
 * zero bucket proves that the calling thread has not bound the symbol and
 * its value is the global one: reads of unbound specials do not search the
 * stack. Entries of a stack dropped without unbinding only leave the count
 * too high, which costs a search. */
_Atomic u32 rt_bound_count[RT_BOUND_BUCKETS];

/* (until a worker starts, this thread is the only one that counts) */
static inline void count_binding(R sym, int delta) {
  _Atomic u32 *c = &rt_bound_count[RT_BOUND_BUCKET(sym)];
  if (rt_parallel) atomic_fetch_add_explicit(c, (u32)delta, memory_order_relaxed);
  else atomic_store_explicit(c, atomic_load_explicit(c, memory_order_relaxed) + (u32)delta, memory_order_relaxed);
}

/* dynstate has a 32-bit top at +8 and a vector of pairs at +16. */
static R *binding(R sym) {
  R dyn = rt_local_roots[0];
  if (dyn) {
    u32 n = RT_FLD(u32, dyn, 8);
    R stack = RT_FLD(R, dyn, 16);
    while (n) {
      n -= 2;
      if (RT_AELT(R, stack, n) == sym) return &RT_AELT(R, stack, n + 1);
    }
  }
  return NULL;
}

R rt_special_get_slow(R sym, R *global) {
  R *slot = binding(sym);
  return slot ? *slot : *global;
}

void rt_special_set_slow(R sym, R *global, R value) {
  R *slot = binding(sym);
  R owner = sym;
  if (slot) owner = RT_FLD(R, rt_local_roots[0], 16);
  else slot = global;
  *slot = value;
  rt_wb(owner, slot, value);
}

void rt_bind(R sym, R value) {
  R dyn = rt_local_roots[0], stack = RT_FLD(R, dyn, 16);
  u32 n = RT_FLD(u32, dyn, 8);
  if (n == RT_ALEN(stack)) {
    R next = rt_alloc_array(RT_TID(stack), n * 2, sizeof(R));
    memcpy((void *)(next + 8), (void *)(stack + 8), n * sizeof(R));
    RT_FLD(R, dyn, 16) = stack = next;
    rt_wb(dyn, &RT_FLD(R, dyn, 16), next);
  }
  RT_AELT(R, stack, n) = sym;
  RT_AELT(R, stack, n + 1) = value;
  rt_wb_range(stack, &RT_AELT(R, stack, n), 2 * sizeof(R));
  count_binding(sym, 1);
  RT_FLD(u32, dyn, 8) = n + 2;
}

void rt_unbind(u32 depth) {
  R dyn = rt_local_roots[0], stack = RT_FLD(R, dyn, 16);
  u32 top = RT_FLD(u32, dyn, 8);
  if (depth > top || depth % 2) rt_trap("invalid binding depth");
  for (u32 i = depth; i < top; i += 2) count_binding(RT_AELT(R, stack, i), -1);
  memset(&RT_AELT(R, stack, depth), 0, (top - depth) * sizeof(R));
  RT_FLD(u32, dyn, 8) = depth;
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
