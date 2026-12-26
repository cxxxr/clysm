/* rt.c — traps, non-local exits, the linear memory and the entry point of
 * the native runtime */
#include "clysm-rt.h"
#include <stdio.h>
#include <stdlib.h>
#include <signal.h>
#include <pthread.h>
#include <sys/mman.h>
#include <unistd.h>
#include <string.h>
#include <sys/stat.h>

void rt_gc_init(void);
void rt_flush_output(void);
void rt_host_init(int argc, char **argv);
extern _Thread_local void *rt_stack_base;

/* ------------------------------------------------------------------
 * Traps
 * ------------------------------------------------------------------ */

RT_NORETURN void rt_trap(const char *what) {
  rt_flush_output();
  fprintf(stderr, ";; runtime trap: %s\n", what);
  if (getenv("CLYSM_DEBUG_TRAP")) abort();
  _exit(2);
}

RT_NORETURN void rt_cast_fail(R v) {
  if (getenv("CLYSM_DEBUG_TRAP"))
    fprintf(stderr, ";; cast of %#lx (tid %u)\n", (unsigned long)v, v && !(v & 1) ? RT_TID(v) : 0);
  rt_trap("illegal cast");
}

void rt_missing_import(const char *name) {
  rt_flush_output();
  fprintf(stderr, ";; runtime trap: the host function %s is not available in a native program\n", name);
  if (getenv("CLYSM_DEBUG_TRAP")) abort();
  _exit(2);
}

/* ------------------------------------------------------------------
 * Non-local exits: a try_table is a handler on a chain, which rt_throw
 * longjmps to (__builtin_setjmp / __builtin_longjmp: no signal mask)
 * ------------------------------------------------------------------ */

_Thread_local u64 rt_xargs[256];
_Thread_local RtHandler *rt_handler;
_Thread_local R rt_exn;

R rt_make_exn(u32 tag, u32 n) {
  R e = rt_alloc(rt_ntids, 16 + 8 * (u64)n);
  RT_ALEN(e) = n;
  RT_EXN_TAG(e) = tag;
  return e;
}

RT_NORETURN void rt_throw(R exn) {
  if (!exn) rt_trap("null exception reference");
  RtHandler *h = rt_handler;
  if (!h) {
    rt_flush_output();
    fprintf(stderr, ";; uncaught Lisp non-local exit (throw/return-from to an exited extent)\n");
    _exit(2);
  }
  rt_exn = exn;
  rt_handler = h->prev;
  RT_LONGJMP(h->jb);
}

/* ------------------------------------------------------------------
 * Linear memory: reserved at its largest (4 GB and the largest offset),
 * so that it never moves and an access needs no bounds check
 * ------------------------------------------------------------------ */

u8 *rt_mem;
u32 rt_mem_pages;

static void mem_init(void) {
  u64 size = ((u64)8 << 30);
  rt_mem = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (rt_mem == MAP_FAILED) { perror("clysm: reserving the linear memory"); exit(3); }
  rt_mem_pages = rt_mem_initial_pages;
}

u32 rt_mem_grow(u32 pages) {
  u32 old = rt_mem_pages;
  if ((u64)old + pages > 65536) return 0xFFFFFFFFu;
  rt_mem_pages = old + pages;
  return old;
}

void rt_memory_init(u32 seg, u32 dst, u32 src, u32 n) {
  if ((u64)src + n > rt_data_len[seg] || (u64)dst + n > (u64)rt_mem_pages << 16)
    rt_trap("memory.init out of bounds");
  memcpy(rt_mem + dst, rt_data[seg] + src, n);
}

R rt_array_new_data(u32 tid, u32 esize, u32 seg, u32 off, u32 n) {
  u64 bytes = (u64)n * esize;
  if ((u64)off + bytes > rt_data_len[seg]) rt_trap("array.new_data out of bounds");
  R a = rt_alloc_array(tid, n, esize);
  memcpy((char *)a + 8, rt_data[seg] + off, bytes);
  return a;
}

void rt_array_init_data(R a, u32 esize, u32 seg, u32 i, u32 off, u32 n) {
  u64 bytes = (u64)n * esize;
  if ((u64)i + n > RT_ALEN(a) || (u64)off + bytes > rt_data_len[seg]) rt_trap("array.init_data out of bounds");
  memcpy((char *)a + 8 + (u64)i * esize, rt_data[seg] + off, bytes);
}

/* ------------------------------------------------------------------
 * Signals
 * ------------------------------------------------------------------ */

static void on_fault(int sig, siginfo_t *info, void *ctx) {
  (void)ctx;
  rt_flush_output();
  char buf[160];
  int n = snprintf(buf, sizeof buf, ";; runtime trap: %s at %p\n",
                   sig == SIGSEGV || sig == SIGBUS ? "memory fault (a null reference, or the stack exhausted)"
                   : sig == SIGFPE ? "arithmetic fault" : "illegal instruction",
                   info->si_addr);
  if (n > 0) { ssize_t r = write(2, buf, (size_t)n); (void)r; }
  if (getenv("CLYSM_DEBUG_TRAP")) { signal(SIGABRT, SIG_DFL); abort(); }
  _exit(2);
}

static void install_signals(void) {
  static char altstack[1 << 16];
  stack_t ss = { .ss_sp = altstack, .ss_size = sizeof altstack, .ss_flags = 0 };
  sigaltstack(&ss, NULL);
  struct sigaction sa;
  memset(&sa, 0, sizeof sa);
  sa.sa_sigaction = on_fault;
  sa.sa_flags = SA_SIGINFO | SA_ONSTACK;
  sigaction(SIGSEGV, &sa, NULL);
  sigaction(SIGBUS, &sa, NULL);
  sigaction(SIGFPE, &sa, NULL);
  sigaction(SIGILL, &sa, NULL);
}

/* ------------------------------------------------------------------
 * The entry point: the program runs in a thread of a large stack
 * ------------------------------------------------------------------ */

static void *run(void *arg) {
  (void)arg;
  rt_stack_base = __builtin_frame_address(0);
  rt_attach_main();
  install_signals();
  rt_init_globals();
  rt_run_start();
  rt_flush_output();
  exit(0);
  return NULL;
}

/* ------------------------------------------------------------------
 * Shared libraries shipped with the program
 *
 * A program that is given with the shared libraries it opens (dlopen,
 * through CFFI) keeps them in DIR/../lib/NAME/, where DIR/NAME is the
 * program's file (/proc/self/exe).  The dynamic loader reads
 * LD_LIBRARY_PATH when the process starts only, so the program runs itself
 * again with that directory first in LD_LIBRARY_PATH: the libraries, the
 * libraries they need, and those they open later are found there before
 * the system's.  In the second run CLYSM_BUNDLED_LIBS (what LD_LIBRARY_PATH
 * was: "-" when unset, else "=" and its value) gives the environment back
 * as it was, so the processes the program starts do not see the directory.
 * ------------------------------------------------------------------ */

static void use_bundled_libraries(char **argv) {
#ifdef __linux__
  const char *mark = getenv("CLYSM_BUNDLED_LIBS");
  if (mark) {
    if (mark[0] == '=') setenv("LD_LIBRARY_PATH", mark + 1, 1);
    else unsetenv("LD_LIBRARY_PATH");
    unsetenv("CLYSM_BUNDLED_LIBS");
    return;
  }
  char exe[4096];
  ssize_t n = readlink("/proc/self/exe", exe, sizeof exe - 1);
  if (n <= 0) return;
  exe[n] = 0;
  char *slash = strrchr(exe, '/');
  if (!slash) return;
  *slash = 0;
  char lib[4200];
  if (snprintf(lib, sizeof lib, "%s/../lib/%s", exe, slash + 1) >= (int)sizeof lib) return;
  struct stat st;
  if (stat(lib, &st) != 0 || !S_ISDIR(st.st_mode)) return;
  char dir[4096];
  if (!realpath(lib, dir)) return;
  const char *old = getenv("LD_LIBRARY_PATH");
  size_t size = strlen(dir) + (old ? strlen(old) : 0) + 3;
  char *path = malloc(size), *saved = malloc(size);
  if (!path || !saved) return;
  snprintf(path, size, old && *old ? "%s:%s" : "%s", dir, old ? old : "");
  snprintf(saved, size, old ? "=%s" : "-", old ? old : "");
  setenv("LD_LIBRARY_PATH", path, 1);
  setenv("CLYSM_BUNDLED_LIBS", saved, 1);
  execv("/proc/self/exe", argv);
  /* (it did not run: on without the libraries' directory) */
  if (old) setenv("LD_LIBRARY_PATH", old, 1); else unsetenv("LD_LIBRARY_PATH");
  unsetenv("CLYSM_BUNDLED_LIBS");
  free(path);
  free(saved);
#else
  (void)argv;
#endif
}

int main(int argc, char **argv) {
  use_bundled_libraries(argv);
  signal(SIGPIPE, SIG_IGN);   /* (a write to a closed pipe fails, as on Node.js) */
  rt_host_init(argc, argv);
  rt_gc_init();
  mem_init();
  const char *mb = getenv("CLYSM_STACK_MB");
  size_t stack = (size_t)(mb ? strtoull(mb, NULL, 10) : 1024) << 20;
  /* (reserved here: pthread_create's own stack counts as memory in use, which
   * a machine with less than that refuses) */
  size_t guard = 65536;
  char *low = mmap(NULL, stack + guard, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (low == MAP_FAILED) { perror("clysm: reserving the program's stack"); return 3; }
  mprotect(low, guard, PROT_NONE);
  pthread_attr_t attr;
  pthread_attr_init(&attr);
  pthread_t th;
  int failed = pthread_attr_setstack(&attr, low + guard, stack);
  if (!failed) failed = pthread_create(&th, &attr, run, NULL);
  if (failed) { fprintf(stderr, "clysm: starting the program's thread: %s\n", strerror(failed)); return 3; }
  pthread_join(th, NULL);
  return 0;
}
