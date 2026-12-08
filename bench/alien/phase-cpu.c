/* Linux x86-64 SIGPROF sampler. GDB changes the phase at snapshot boundaries. */
#define _GNU_SOURCE
#include <elf.h>
#include <fcntl.h>
#include <link.h>
#include <signal.h>
#include <stdint.h>
#include <stdlib.h>
#include <sys/mman.h>
#include <sys/time.h>
#include <ucontext.h>
#include <unistd.h>

static uintptr_t load_base, text_end;
static size_t bins;
static uint32_t *counts;
volatile sig_atomic_t clysm_sample_phase;

static int find_executable(struct dl_phdr_info *info, size_t size, void *unused) {
  (void)size;
  (void)unused;
  if (*info->dlpi_name) return 0;
  load_base = info->dlpi_addr;
  for (int i = 0; i < info->dlpi_phnum; i++) {
    const ElfW(Phdr) *segment = &info->dlpi_phdr[i];
    uintptr_t end = segment->p_vaddr + segment->p_memsz;
    if ((segment->p_flags & PF_X) && end > text_end) text_end = end;
  }
  return 1;
}

static void sample(int signal, siginfo_t *info, void *context) {
  (void)signal;
  (void)info;
  const ucontext_t *cpu = context;
  uintptr_t offset = cpu->uc_mcontext.gregs[REG_RIP] - load_base;
  size_t slot = offset < text_end ? offset >> 4 : bins - 1;
  counts[(size_t)clysm_sample_phase * bins + slot]++;
}

__attribute__((constructor)) static void start(void) {
  const char *path = getenv("PHASE_FILE");
  if (!path || !dl_iterate_phdr(find_executable, NULL) || !text_end) _exit(87);
  bins = (text_end >> 4) + 2;
  size_t bytes = 3 * bins * sizeof(*counts);
  int fd = open(path, O_RDWR | O_CREAT | O_TRUNC, 0600);
  if (fd < 0 || ftruncate(fd, bytes)) _exit(88);
  counts = mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
  close(fd);
  if (counts == MAP_FAILED) _exit(89);

  struct sigaction handler = {.sa_sigaction = sample, .sa_flags = SA_SIGINFO | SA_RESTART};
  sigemptyset(&handler.sa_mask);
  struct itimerval timer = {{0, 1000}, {0, 1000}};
  if (sigaction(SIGPROF, &handler, NULL) || setitimer(ITIMER_PROF, &timer, NULL)) _exit(90);
}
