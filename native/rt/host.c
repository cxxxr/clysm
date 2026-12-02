/* host.c — the host's functions (the imports "env" and "math" of a Clysm
 * module) for a native program: what host/run.mjs and host/common.mjs do
 * on Node.js, with POSIX */
#include "clysm-rt.h"
#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include <time.h>
#include <unistd.h>
#include <errno.h>
#include <fcntl.h>
#include <sys/stat.h>

static int nargs;
static char **args;
static struct timespec start_time;

void rt_host_init(int argc, char **argv) {
  nargs = argc - 1;
  args = argv + 1;
  clock_gettime(CLOCK_MONOTONIC, &start_time);
}

/* ------------------------------------------------------------------
 * Output: one buffer, written out when the descriptor changes (so that
 * what goes to 1 and to 2 stays in order), when it is full, before a read
 * and at exit
 * ------------------------------------------------------------------ */

static _Thread_local char obuf[1 << 16];
static _Thread_local size_t olen;
static _Thread_local int ofd = 1;

static void write_all(int fd, const char *p, size_t n) {
  while (n) {
    ssize_t w = write(fd, p, n);
    if (w < 0) { if (errno == EINTR || errno == EAGAIN) continue; return; }
    p += w; n -= (size_t)w;
  }
}

void rt_flush_output(void) {
  if (olen) { write_all(ofd, obuf, olen); olen = 0; }
}

void imp_env_flush(void);

static void put_octet(int fd, u8 c) {
  if (fd != ofd) { imp_env_flush(); ofd = fd; }
  if (olen == sizeof obuf) imp_env_flush();
  obuf[olen++] = (char)c;
}

static size_t utf8_encode(u32 c, u8 *o) {
  if (c < 0x80) { o[0] = (u8)c; return 1; }
  if (c < 0x800) { o[0] = (u8)(0xC0 | (c >> 6)); o[1] = (u8)(0x80 | (c & 0x3F)); return 2; }
  if (c < 0x10000) {
    o[0] = (u8)(0xE0 | (c >> 12)); o[1] = (u8)(0x80 | ((c >> 6) & 0x3F)); o[2] = (u8)(0x80 | (c & 0x3F));
    return 3;
  }
  o[0] = (u8)(0xF0 | (c >> 18)); o[1] = (u8)(0x80 | ((c >> 12) & 0x3F));
  o[2] = (u8)(0x80 | ((c >> 6) & 0x3F)); o[3] = (u8)(0x80 | (c & 0x3F));
  return 4;
}

static int interactive;

void imp_env_write_char(u32 fd, u32 code) {
  u8 o[4];
  size_t n = utf8_encode(code, o);
  int f = fd == 2 ? 2 : 1;
  for (size_t i = 0; i < n; i++) put_octet(f, o[i]);
  if (f == 2 || (interactive && code == '\n')) imp_env_flush();
}

void imp_env_flush(void) {
  jmp_buf saved;
  RT_FOREIGN_ENTER(saved);
  rt_flush_output();
  rt_resume();
}

/* ------------------------------------------------------------------
 * Input
 * ------------------------------------------------------------------ */

static u8 ibuf[1 << 16];
static size_t ipos, ilen;
static int ieof;

static int read_octet(void) {
  if (ipos < ilen) return ibuf[ipos++];
  if (ieof) return -1;
  for (;;) {
    jmp_buf saved;
    RT_FOREIGN_ENTER(saved);
    ssize_t n = read(0, ibuf, sizeof ibuf);
    rt_resume();
    if (n < 0 && (errno == EINTR || errno == EAGAIN)) continue;
    if (n <= 0) { ieof = 1; return -1; }
    ilen = (size_t)n; ipos = 0;
    return ibuf[ipos++];
  }
}

u32 imp_env_read_char(void) {
  imp_env_flush();
  int b = read_octet();
  if (b < 0) return (u32)-1;
  if (b < 0x80) return (u32)b;
  int n = b >= 0xF0 ? 3 : b >= 0xE0 ? 2 : 1;
  u32 cp = (u32)b & (0x3F >> n);
  for (int i = 0; i < n; i++) cp = (cp << 6) | ((u32)read_octet() & 0x3F);
  return cp;
}

void imp_env_exit(u32 code) {
  rt_flush_output();
  exit((int)code);
}

/* ------------------------------------------------------------------
 * Files: the name and the contents to write are accumulated with
 * put_char_buf; a file read is in the character buffer, read with get_char
 * ------------------------------------------------------------------ */

static _Thread_local u32 *name_buf, *write_buf, *char_buf;
static _Thread_local size_t name_len, name_cap, write_len, char_len;

void imp_env_put_char_buf(u32 c) {
  if ((i32)c < 0) {
    free(write_buf);
    write_buf = name_buf; write_len = name_len;
    name_buf = NULL; name_len = name_cap = 0;
    return;
  }
  if (name_len == name_cap) {
    name_cap = name_cap ? name_cap * 2 : 256;
    name_buf = realloc(name_buf, name_cap * sizeof(u32));
  }
  name_buf[name_len++] = c;
}

u32 imp_env_get_char(u32 i) { return i < char_len ? char_buf[i] : 0; }

static char *utf8_of(const u32 *s, size_t n) {
  char *o = malloc(n * 4 + 1);
  size_t k = 0;
  for (size_t i = 0; i < n; i++) k += utf8_encode(s[i], (u8 *)o + k);
  o[k] = 0;
  return o;
}

static u32 file_open(u32 mode) {
  char *name = utf8_of(name_buf, name_len);
  name_len = 0;
  u32 result = (u32)-1;
  if (mode == 0 || mode == 3) {
    FILE *f = fopen(name, "rb");
    if (f) {
      struct stat st;
      size_t size = 0;
      u8 *data = NULL;
      if (fstat(fileno(f), &st) == 0 && S_ISREG(st.st_mode)) {
        size = (size_t)st.st_size;
        data = malloc(size + 1);
        size = fread(data, 1, size, f);
      }
      fclose(f);
      if (data) {
        free(char_buf);
        char_buf = malloc((size + 1) * sizeof(u32));
        size_t n = 0;
        if (mode == 3) {
          for (size_t i = 0; i < size; i++) char_buf[n++] = data[i];
        } else {
          for (size_t i = 0; i < size;) {
            u32 b = data[i++];
            if (b < 0x80) { char_buf[n++] = b; continue; }
            int k = b >= 0xF0 ? 3 : b >= 0xE0 ? 2 : b >= 0xC0 ? 1 : 0;
            if (k == 0) { char_buf[n++] = 0xFFFD; continue; }
            u32 cp = b & (0x3F >> k);
            for (int j = 0; j < k && i < size; j++) cp = (cp << 6) | (data[i++] & 0x3F);
            char_buf[n++] = cp;
          }
        }
        free(data);
        char_len = n;
        result = (u32)n;
      }
    }
  } else {
    FILE *f = fopen(name, "wb");
    if (f) {
      if (mode == 2) {
        for (size_t i = 0; i < write_len; i++) fputc((int)(write_buf[i] & 0xFF), f);
      } else {
        char *s = utf8_of(write_buf, write_len);
        fputs(s, f);
        free(s);
      }
      fclose(f);
      result = 0;
    }
    write_len = 0;
  }
  free(name);
  return result;
}

u32 imp_env_file_open(u32 mode) {
  jmp_buf saved;
  RT_FOREIGN_ENTER(saved);
  u32 result = file_open(mode);
  rt_resume();
  return result;
}

void rt_release_file_buffers(void) {
  free(name_buf);
  free(write_buf);
  free(char_buf);
}

/* ------------------------------------------------------------------
 * The command line, the environment, time
 * ------------------------------------------------------------------ */

u32 imp_env_argc(void) { return (u32)nargs; }

/* (the arguments as code points: decoded from UTF-8 each time) */
static u32 arg_cp(const char *s, u32 j, u32 *len) {
  u32 i = 0, k = 0, cp = 0;
  const u8 *p = (const u8 *)s;
  while (p[i]) {
    u32 b = p[i++];
    int n = b >= 0xF0 ? 3 : b >= 0xE0 ? 2 : b >= 0xC0 ? 1 : 0;
    cp = n ? b & (0x3F >> n) : b;
    for (int t = 0; t < n && p[i]; t++) cp = (cp << 6) | (p[i++] & 0x3F);
    if (k == j && !len) return cp;
    k++;
  }
  if (len) *len = k;
  return 0;
}

u32 imp_env_arg_len(u32 i) { u32 n = 0; if ((int)i < nargs) arg_cp(args[i], 0, &n); return n; }
u32 imp_env_arg_char(u32 i, u32 j) { return (int)i < nargs ? arg_cp(args[i], j, NULL) : 0; }

u32 imp_env_debug_mode(void) { const char *d = getenv("CLYSM_DEBUG"); return d && *d ? 1 : 0; }
u32 imp_env_is_tty(void) {
  const char *d = getenv("CLYSM_INTERACTIVE");
  interactive = d && *d;
  return interactive ? 1 : 0;
}

f64 imp_env_time(u32 kind) {
  struct timespec t;
  if (kind == 0) {
    clock_gettime(CLOCK_REALTIME, &t);
    return (f64)t.tv_sec * 1e3 + (f64)(t.tv_nsec / 1000000);
  }
  if (kind == 1) {
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (f64)(t.tv_sec - start_time.tv_sec) * 1e3 + (f64)(t.tv_nsec - start_time.tv_nsec) / 1e6;
  }
  return 0;
}

void imp_env_backtrace(u32 fd) {
  (void)fd;
  const char *text = "Backtrace: (not available in a native program)\n";
  for (const char *p = text; *p; p++) put_octet(fd == 2 ? 2 : 1, (u8)*p);
  imp_env_flush();
}

/* (an object's address is its identity: objects do not move) */
u32 imp_env_identity_hash(R x) {
  if (!x) return 0;
  u64 h = (u64)x >> 3;
  h ^= h >> 29; h *= 0x9E3779B97F4A7C15ull; h ^= h >> 32;
  u32 id = (u32)h & 0x1FFFFFFF;
  return id ? id : 1;
}

/* heap images and modules compiled at run time are not native */
u32 imp_env_code_index(R f) { (void)f; return (u32)-1; }
u32 imp_env_module_count(void) { return (u32)-1; }

/* ------------------------------------------------------------------
 * Math
 * ------------------------------------------------------------------ */

f64 imp_env_math1(f64 x, u32 op) {
  switch (op) {
  case 0: return sin(x); case 1: return cos(x); case 2: return tan(x);
  case 3: return asin(x); case 4: return acos(x); case 5: return atan(x);
  case 6: return exp(x); case 7: return log(x); case 8: return sqrt(x);
  case 9: return sinh(x); case 10: return cosh(x); case 11: return tanh(x);
  case 12: return asinh(x); case 13: return acosh(x); case 14: return atanh(x);
  case 15: return floor(x); case 16: return ceil(x); case 17: return trunc(x);
  case 18: return floor(x + 0.5);   /* Math.round */
  case 19: return log10(x); case 20: return log2(x);
  default: return NAN;
  }
}

f64 imp_env_math2(f64 x, f64 y, u32 op) {
  switch (op) {
  case 0: return pow(x, y);
  case 1: return atan2(x, y);
  case 2: return fmod(x, y);
  default: return NAN;
  }
}

f64 imp_math_sin(f64 x) { return sin(x); }
f64 imp_math_cos(f64 x) { return cos(x); }
f64 imp_math_tan(f64 x) { return tan(x); }
f64 imp_math_asin(f64 x) { return asin(x); }
f64 imp_math_acos(f64 x) { return acos(x); }
f64 imp_math_atan(f64 x) { return atan(x); }
f64 imp_math_exp(f64 x) { return exp(x); }
f64 imp_math_log(f64 x) { return log(x); }
f64 imp_math_sinh(f64 x) { return sinh(x); }
f64 imp_math_cosh(f64 x) { return cosh(x); }
f64 imp_math_tanh(f64 x) { return tanh(x); }
f64 imp_math_asinh(f64 x) { return asinh(x); }
f64 imp_math_acosh(f64 x) { return acosh(x); }
f64 imp_math_atanh(f64 x) { return atanh(x); }
f64 imp_math_pow(f64 x, f64 y) { return pow(x, y); }
f64 imp_math_atan2(f64 x, f64 y) { return atan2(x, y); }
