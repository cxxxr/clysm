/* coro.c — the stacks of the green threads of a native program
 * (runtime/native.lisp, docs/NATIVE.md "Threads").  A thread runs on a C
 * stack of its own; the scheduler, in Lisp, switches between them where a
 * thread waits (clysm_coro_switch).  What a switch saves besides the
 * registers: the chain of handlers of non-local exits (rt_handler) and the
 * base of the stack that the collector scans. */
#include "clysm-rt.h"
#include <stdio.h>
#include <stdlib.h>
#include <sys/mman.h>

typedef struct Coro {
  void *sp;                 /* the saved stack pointer, while it does not run */
  char *stack;              /* its stack (NULL: the program's own) */
  size_t size;
  void *base;               /* the top of its stack (where scanning ends) */
  RtHandler *handler;       /* rt_handler while it does not run */
  struct Coro *next, *prev; /* all of them */
} Coro;

static Coro main_coro;
static Coro *current;
extern _Thread_local void *rt_stack_base;
extern void (*rt_scan_other_stacks)(void (*scan)(void *lo, void *hi));

/* the switch: saves the callee-saved registers on this stack, *FROM = its
 * stack pointer, then takes TO's and returns where it switched last */
void rt_ctx_switch(void **from, void *to);
#if defined(__APPLE__)
#define SYM(x) "_" #x
#else
#define SYM(x) #x
#endif
#if defined(__x86_64__)
__asm__(".text\n.globl " SYM(rt_ctx_switch) "\n" SYM(rt_ctx_switch) ":\n"
        "  pushq %rbp\n  pushq %rbx\n  pushq %r12\n  pushq %r13\n  pushq %r14\n  pushq %r15\n"
        "  movq %rsp, (%rdi)\n  movq %rsi, %rsp\n"
        "  popq %r15\n  popq %r14\n  popq %r13\n  popq %r12\n  popq %rbx\n  popq %rbp\n"
        "  ret\n");
#define SAVED_WORDS 6
#elif defined(__aarch64__)
__asm__(".text\n.globl " SYM(rt_ctx_switch) "\n.p2align 2\n" SYM(rt_ctx_switch) ":\n"
        "  sub sp, sp, #160\n"
        "  stp x19, x20, [sp, #0]\n  stp x21, x22, [sp, #16]\n  stp x23, x24, [sp, #32]\n"
        "  stp x25, x26, [sp, #48]\n  stp x27, x28, [sp, #64]\n  stp x29, x30, [sp, #80]\n"
        "  stp d8, d9, [sp, #96]\n  stp d10, d11, [sp, #112]\n  stp d12, d13, [sp, #128]\n"
        "  stp d14, d15, [sp, #144]\n"
        "  mov x9, sp\n  str x9, [x0]\n  mov sp, x1\n"
        "  ldp x19, x20, [sp, #0]\n  ldp x21, x22, [sp, #16]\n  ldp x23, x24, [sp, #32]\n"
        "  ldp x25, x26, [sp, #48]\n  ldp x27, x28, [sp, #64]\n  ldp x29, x30, [sp, #80]\n"
        "  ldp d8, d9, [sp, #96]\n  ldp d10, d11, [sp, #112]\n  ldp d12, d13, [sp, #128]\n"
        "  ldp d14, d15, [sp, #144]\n"
        "  add sp, sp, #160\n  ret\n");
#else
#error "green threads: no context switch for this processor"
#endif

/* where a new thread starts: it calls Lisp (the callback registered for its
 * address, runtime/native.lisp), which never returns here */
static void coro_start(void) {
  rt_lisp_callback((u64)(uintptr_t)current, 0);
  fprintf(stderr, ";; a thread returned to its start\n");
  abort();
}

static void init_main(void) {
  if (current) return;
  main_coro.base = rt_stack_base;
  main_coro.next = main_coro.prev = &main_coro;
  current = &main_coro;
}

/* the stacks that do not run, for the collector */
static void scan_others(void (*scan)(void *lo, void *hi)) {
  for (Coro *c = main_coro.next; c != &main_coro; c = c->next)
    if (c != current && c->sp) scan(c->sp, c->base);
  if (current != &main_coro && main_coro.sp) scan(main_coro.sp, main_coro.base);
}

static int init_stack(Coro *c, size_t size, void (*entry)(void)) {
  size_t page = 16384;
  if (!size || size > SIZE_MAX - 2 * page) return 0;
  size = (size + page - 1) & ~(size_t)(page - 1);
  char *s = mmap(NULL, size + page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (s == MAP_FAILED) return 0;
  if (mprotect(s, page, PROT_NONE)) { munmap(s, size + page); return 0; }
  c->stack = s;
  c->size = size + page;
  c->base = s + size + page;
  /* the first switch to it "returns" into entry */
  uintptr_t top = ((uintptr_t)c->base - 64) & ~(uintptr_t)15;
  void **sp = (void **)top;
#if defined(__x86_64__)
  *--sp = 0;                              /* (alignment: rsp+8 is 16-aligned at entry) */
  *--sp = (void *)entry;             /* the return address of the switch */
  for (int i = 0; i < SAVED_WORDS; i++) *--sp = 0;
#else
  sp -= 20;                               /* 160 octets of saved registers */
  for (int i = 0; i < 20; i++) sp[i] = 0;
  sp[11] = (void *)entry;            /* x30 */
#endif
  c->sp = sp;
  return 1;
}

#ifdef CLYSM_SINGLE_THREAD
/* The process's initial thread runs Lisp on its reserved stack. The
 * bootstrap stack contains no Lisp roots and is never resumed. */
void rt_start_main_stack(size_t size, void (*entry)(void)) {
  Coro stack = {0};
  if (!init_stack(&stack, size, entry)) rt_trap("cannot reserve the program stack");
  void *bootstrap_sp;
  rt_ctx_switch(&bootstrap_sp, stack.sp);
  abort();
}
#endif

/* Reserve a guarded stack for a new green thread. */
u64 clysm_coro_new(u64 size) {
  init_main();
  rt_scan_other_stacks = scan_others;
  Coro *c = calloc(1, sizeof *c);
  if (!c) return 0;
  if (!init_stack(c, size, coro_start)) { free(c); return 0; }
  c->next = main_coro.next; c->prev = &main_coro;
  main_coro.next->prev = c; main_coro.next = c;
  return (u64)(uintptr_t)c;
}

/* the current thread's handle (that of the program itself: its own) */
u64 clysm_coro_current(void) { init_main(); return (u64)(uintptr_t)current; }

/* switch to the thread TO */
void clysm_coro_switch(u64 to) {
  init_main();
  Coro *t = (Coro *)(uintptr_t)to;
  if (t == current) return;
  Coro *from = current;
  from->handler = rt_handler;
  current = t;
  rt_handler = t->handler;
  rt_stack_base = t->base;
  rt_ctx_switch(&from->sp, t->sp);
  /* (back in FROM) */
  from->sp = NULL;
}

/* Install vector and depth together. A special lookup between two Lisp
 * calls could otherwise search the new vector using the old depth. */
void clysm_coro_switch_bindings(u64 handle, R stack, u32 depth) {
  rt_install_bindings(stack, depth);
  clysm_coro_switch(handle);
}

/* free the stack of the thread C, which has ended (not the current one) */
void clysm_coro_free(u64 handle) {
  Coro *c = (Coro *)(uintptr_t)handle;
  if (c == current || c == &main_coro || !c) return;
  c->prev->next = c->next; c->next->prev = c->prev;
  munmap(c->stack, c->size);
  free(c);
}
