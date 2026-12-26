/* process.c — subprocesses of a native program (runtime/native.lisp):
 * started with fork and exec, their standard streams pipes, files or this
 * process's own */
#include "clysm-rt.h"
#include <stdio.h>
#include <stdlib.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <unistd.h>
#include <sys/wait.h>

extern char **environ;

/* the modes of a standard stream of the child */
enum { IO_IGNORE = 0, IO_INHERIT = 1, IO_PIPE = 2, IO_FD = 3, IO_STDOUT = 4 };

/* Starts ARGV[0] (looked up in PATH) with the arguments ARGV (NULL at the
 * end), the environment ENVP (or this process's when NULL) in the
 * directory CWD (or this one).  MODES[i] and FDS[i] say what the child's
 * stream i (0, 1, 2) is; FDS[i] is set to this process's end of the pipe
 * of a stream of IO_PIPE.  Returns the process id, or -errno. */
int64_t clysm_spawn(char **argv, char **envp, const char *cwd, const int32_t *modes, int32_t *fds) {
  int pipes[3][2] = {{-1, -1}, {-1, -1}, {-1, -1}};
  int report[2];
  for (int i = 0; i < 3; i++)
    if (modes[i] == IO_PIPE && pipe(pipes[i]) != 0) return -errno;
  if (pipe(report) != 0) return -errno;
  fcntl(report[1], F_SETFD, FD_CLOEXEC);
  pid_t pid = fork();
  if (pid < 0) return -errno;
  if (pid == 0) {
    for (int i = 0; i < 3; i++) {
      int fd = -1;
      switch (modes[i]) {
      case IO_IGNORE: fd = open("/dev/null", i == 0 ? O_RDONLY : O_WRONLY); break;
      case IO_INHERIT: continue;
      case IO_PIPE: fd = i == 0 ? pipes[i][0] : pipes[i][1]; break;
      case IO_FD: fd = fds[i]; break;
      case IO_STDOUT: fd = 1; break;
      }
      if (fd >= 0 && fd != i) dup2(fd, i);
    }
    for (int i = 0; i < 3; i++) {
      if (pipes[i][0] > 2) close(pipes[i][0]);
      if (pipes[i][1] > 2) close(pipes[i][1]);
    }
    if (cwd && chdir(cwd) != 0) goto fail;
    if (envp) environ = envp;
    execvp(argv[0], argv);
  fail:;
    int e = errno;
    ssize_t w = write(report[1], &e, sizeof e);
    (void)w;
    _exit(127);
  }
  close(report[1]);
  int e = 0;
  ssize_t r;
  while ((r = read(report[0], &e, sizeof e)) < 0 && errno == EINTR) {}
  close(report[0]);
  for (int i = 0; i < 3; i++) {
    if (modes[i] == IO_PIPE) {
      if (i == 0) { close(pipes[i][0]); fds[i] = pipes[i][1]; }
      else { close(pipes[i][1]); fds[i] = pipes[i][0]; }
    }
  }
  if (r == (ssize_t)sizeof e) {
    waitpid(pid, NULL, 0);
    for (int i = 0; i < 3; i++) if (modes[i] == IO_PIPE) close(fds[i]);
    return -e;
  }
  return pid;
}

/* Waits for the process PID (BLOCK: until it exits).  Returns -1 while it
 * runs; else its exit code, or 128 plus the number of the signal that ended
 * it (and *SIGNAL that number). */
int32_t clysm_wait(int64_t pid, int32_t block, int32_t *signal_out) {
  int status;
  pid_t r;
  while ((r = waitpid((pid_t)pid, &status, block ? 0 : WNOHANG)) < 0 && errno == EINTR) {}
  if (r == 0) return -1;
  if (r < 0) return 255;
  *signal_out = 0;
  if (WIFEXITED(status)) return WEXITSTATUS(status);
  if (WIFSIGNALED(status)) { *signal_out = WTERMSIG(status); return 128 + WTERMSIG(status); }
  return 255;
}

/* whether a read of FD would not wait */
int32_t clysm_readable(int32_t fd) {
  struct pollfd p = { .fd = fd, .events = POLLIN };
  return poll(&p, 1, 0) > 0;
}

/* read(2), again when it was interrupted */
int64_t clysm_read(int32_t fd, void *buf, int64_t n) {
  ssize_t r;
  while ((r = read(fd, buf, (size_t)n)) < 0 && errno == EINTR) {}
  return r;
}

/* all of N octets to FD: 0, or -1 */
int32_t clysm_write_all(int32_t fd, const void *buf, int64_t n) {
  int64_t done = 0;
  while (done < n) {
    ssize_t w = write(fd, (const char *)buf + done, (size_t)(n - done));
    if (w < 0) { if (errno == EINTR) continue; return -1; }
    done += w;
  }
  return 0;
}

/* open(2) of PATH for reading (0), writing (1) or appending (2) */
int32_t clysm_open_for(const char *path, int32_t how) {
  int flags = how == 0 ? O_RDONLY : how == 1 ? (O_WRONLY | O_CREAT | O_TRUNC) : (O_WRONLY | O_CREAT | O_APPEND);
  int fd = open(path, flags | O_CLOEXEC, 0666);
  return fd;
}

void clysm_ignore_sigpipe(void) { signal(SIGPIPE, SIG_IGN); }

/* The signals a program catches (SYS:CATCH-SIGNALS): the handler, which may
 * run in any thread at any point, only writes the signal's number into a
 * pipe, and Lisp reads it there.  When the pipe is full the octet is lost,
 * with enough of them in it to wake the reader. */
static int signal_pipe[2] = { -1, -1 };

static void on_caught_signal(int number) {
  int saved = errno;
  unsigned char octet = (unsigned char)number;
  ssize_t w = write(signal_pipe[1], &octet, 1);
  (void)w;
  errno = saved;
}

/* catches the signal NUMBER: the descriptor to read, or -1 */
int32_t clysm_catch_signal(int32_t number) {
  if (signal_pipe[0] < 0) {
    int fds[2];
    if (pipe(fds) != 0) return -1;
    for (int i = 0; i < 2; i++)
      if (fcntl(fds[i], F_SETFD, FD_CLOEXEC) < 0 || fcntl(fds[i], F_SETFL, O_NONBLOCK) < 0) {
        int failed = errno;
        close(fds[0]); close(fds[1]);
        errno = failed;
        return -1;
      }
    signal_pipe[0] = fds[0];
    signal_pipe[1] = fds[1];
  }
  struct sigaction sa;
  memset(&sa, 0, sizeof sa);
  sa.sa_handler = on_caught_signal;
  sa.sa_flags = SA_RESTART;
  sigemptyset(&sa.sa_mask);
  return sigaction(number, &sa, NULL) == 0 ? signal_pipe[0] : -1;
}

/* the next signal that came, or 0 */
int32_t clysm_take_signal(void) {
  unsigned char octet;
  ssize_t r;
  while ((r = read(signal_pipe[0], &octet, 1)) < 0 && errno == EINTR) {}
  return r == 1 ? octet : 0;
}

/* what a thread waits for (runtime/native.lisp): a file descriptor FD >= 0
 * to read, or -1-FD to write */
static void wait_code(int32_t code, struct pollfd *p) {
  p->fd = code >= 0 ? code : -1 - code;
  p->events = code >= 0 ? POLLIN : POLLOUT;
  p->revents = 0;
}

/* 1 if what CODE waits for is there (or the descriptor is closed or failed) */
int32_t clysm_fd_ready(int32_t code) {
  struct pollfd p;
  wait_code(code, &p);
  return poll(&p, 1, 0) > 0;
}

/* waits until one of the N CODES is ready, at most TIMEOUT milliseconds
 * (-1: no limit) */
void clysm_poll_fds(const int32_t *codes, int32_t n, int32_t timeout) {
  struct pollfd local[64];
  struct pollfd *p = n > 64 ? malloc((size_t)n * sizeof *p) : local;
  if (!p || n < 0) rt_trap("invalid poll set");
  for (int i = 0; i < n; i++) wait_code(codes[i], &p[i]);
  while (poll(p, n, timeout) < 0 && errno == EINTR) {}
  if (p != local) free(p);
}
