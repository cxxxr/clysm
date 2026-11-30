#define _GNU_SOURCE   /* (RTLD_DEFAULT) */
/* posix.c — the functions of the operating system that runtime/native.lisp
 * calls (with SYS::%C-CALL), where a call of libc itself would need the
 * layout of a structure of the system (stat, dirent) or several calls */
#include "clysm-rt.h"
#include <stdio.h>
#include <stdlib.h>
#include <errno.h>
#include <limits.h>
#include <dirent.h>
#include <fcntl.h>
#include <unistd.h>
#include <sys/stat.h>
#include <time.h>

/* 0: nothing there, 1: a file, 2: a directory, 3: something else */
int32_t clysm_file_kind(const char *path) {
  struct stat st;
  if (stat(path, &st) != 0) return 0;
  if (S_ISREG(st.st_mode)) return 1;
  if (S_ISDIR(st.st_mode)) return 2;
  return 3;
}

/* the time the file was written, in seconds since 1970, or -1 */
double clysm_file_mtime(const char *path) {
  struct stat st;
  if (stat(path, &st) != 0) return -1;
#if defined(__APPLE__)
  return (double)st.st_mtimespec.tv_sec + st.st_mtimespec.tv_nsec / 1e9;
#else
  return (double)st.st_mtim.tv_sec + st.st_mtim.tv_nsec / 1e9;
#endif
}

int64_t clysm_file_size(const char *path) {
  struct stat st;
  if (stat(path, &st) != 0) return -1;
  return (int64_t)st.st_size;
}

/* the true name of PATH (malloc'd), or NULL */
char *clysm_realpath(const char *path) { return realpath(path, NULL); }

/* reads up to N octets of the file PATH into BUF: how many, or -1 */
int64_t clysm_read_file(const char *path, void *buf, int64_t n) {
  int fd = open(path, O_RDONLY);
  if (fd < 0) return -1;
  int64_t done = 0;
  while (done < n) {
    ssize_t r = read(fd, (char *)buf + done, (size_t)(n - done));
    if (r < 0) { if (errno == EINTR) continue; close(fd); return -1; }
    if (r == 0) break;
    done += r;
  }
  close(fd);
  return done;
}

/* writes N octets of BUF to the file PATH (made, or emptied): 0, or -1 */
int32_t clysm_write_file(const char *path, const void *buf, int64_t n) {
  int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0666);
  if (fd < 0) return -1;
  int64_t done = 0;
  while (done < n) {
    ssize_t w = write(fd, (const char *)buf + done, (size_t)(n - done));
    if (w < 0) { if (errno == EINTR) continue; close(fd); return -1; }
    done += w;
  }
  return close(fd) == 0 ? 0 : -1;
}

/* makes the directory PATH and those above it: 0, or -1 */
int32_t clysm_mkdirs(const char *path) {
  char buf[PATH_MAX];
  size_t n = strlen(path);
  if (n >= sizeof buf) return -1;
  memcpy(buf, path, n + 1);
  for (size_t i = 1; i <= n; i++) {
    if (buf[i] == '/' || buf[i] == 0) {
      char c = buf[i];
      buf[i] = 0;
      if (mkdir(buf, 0777) != 0 && errno != EEXIST) return -1;
      buf[i] = c;
    }
  }
  return 0;
}

/* the next name of the directory DIR (not . or ..), or NULL */
const char *clysm_readdir(void *dir) {
  struct dirent *e;
  while ((e = readdir((DIR *)dir)) != NULL) {
    if (strcmp(e->d_name, ".") != 0 && strcmp(e->d_name, "..") != 0) return e->d_name;
  }
  return NULL;
}

/* "linux", "darwin"... */
const char *clysm_platform(void) {
#if defined(__APPLE__)
  return "darwin";
#elif defined(__linux__)
  return "linux";
#elif defined(__FreeBSD__)
  return "freebsd";
#else
  return "unix";
#endif
}

/* the working directory (malloc'd), or NULL */
char *clysm_getcwd(void) { return getcwd(NULL, 0); }

/* a random 28-bit seed */
int32_t clysm_random_seed(void) {
  struct timespec t;
  clock_gettime(CLOCK_REALTIME, &t);
  u64 x = (u64)t.tv_nsec ^ ((u64)t.tv_sec << 20) ^ ((u64)getpid() << 7);
  x ^= x >> 33; x *= 0xff51afd7ed558ccdull; x ^= x >> 33;
  return (int32_t)(x & 0x0FFFFFFF);
}

int32_t clysm_errno(void) { return errno; }

/* foreign libraries (CFFI: contrib/cffi/cffi-clysm.lisp) */
#include <dlfcn.h>
void *clysm_dlopen(const char *path) { return dlopen(path, RTLD_NOW | RTLD_GLOBAL); }
int32_t clysm_dlclose(void *handle) { return dlclose(handle); }
void *clysm_dlsym(const char *name) { return dlsym(RTLD_DEFAULT, name); }
const char *clysm_dlerror(void) { const char *e = dlerror(); return e ? e : ""; }

/* the processor, as trivial-features names it */
const char *clysm_processor(void) {
#if defined(__x86_64__)
  return "x86-64";
#elif defined(__aarch64__)
  return "arm64";
#else
  return "unknown";
#endif
}
