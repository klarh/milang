/* libc-backed pieces of the milang primitive semantics, used by the
 * compiler's evaluator (Core.Prim) so it formats and parses floats exactly
 * as the C runtime does. */
#include <stdio.h>
#include <stdlib.h>

/* %g with the fewest significant digits (at least 6) that read back as the
 * same value, as mi_fmt_float in the runtime formats finite values.
 * is32: round-trip through float (a Float32 value). */
int milang_fmt_g(double d, char *out, int n, int is32) {
  int maxp = is32 ? 9 : 17, len = 0;
  for (int p = 6; p <= maxp; p++) {
    len = snprintf(out, n, "%.*g", p, d);
    double back = strtod(out, NULL);
    if (is32 ? ((float)back == (float)d) : (back == d)) break;
  }
  return len;
}

/* %p, as the runtime prints pointers */
int milang_fmt_ptr(void *p, char *out, int n) { return snprintf(out, n, "%p", p); }

/* strtod on a NUL-terminated copy; returns the number of bytes consumed */
int milang_strtod(const char *s, double *out) {
  char *end;
  *out = strtod(s, &end);
  return (int)(end - s);
}

#ifdef __wasi__
/* The interpreter built for WebAssembly (a page's REPL): WASI has no
 * processes or signals, and a page no files, so those report that they
 * are not available; time, randomness and std/math are as elsewhere. */
#include <stdint.h>
#include <string.h>
#include <math.h>
#include <time.h>
#include <errno.h>
#include <unistd.h>

#define MILANG_WASI_UNAVAILABLE "not available in WebAssembly"
double milang_time_now(void) {
  struct timespec t; clock_gettime(CLOCK_REALTIME, &t);
  return (double)t.tv_sec + t.tv_nsec / 1e9;
}
double milang_time_monotonic(void) {
  struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t);
  return (double)t.tv_sec + t.tv_nsec / 1e9;
}
int milang_cpu_count(void) { return 1; }
void milang_sleep(double secs) {
  double end = milang_time_monotonic() + secs;
  while (milang_time_monotonic() < end) {}
}
int milang_random_bytes(unsigned char *buf, int n) {
  for (int i = 0; i < n; i += 256) {
    if (getentropy(buf + i, n - i < 256 ? n - i : 256) != 0) return -1;
  }
  return 0;
}
int milang_stat(const char *path, int64_t *size, int *kind, double *mtime) {
  (void)path; (void)size; (void)kind; (void)mtime; return ENOSYS;
}
int milang_stat2(const char *path, int follow, int64_t *out, double *mtime) {
  (void)path; (void)follow; (void)out; (void)mtime; return ENOSYS;
}
void milang_reason(int code, char *buf, int cap) {
  snprintf(buf, cap, "%s", code == ENOSYS ? MILANG_WASI_UNAVAILABLE : strerror(code));
}
int milang_mkdirs(const char *path) { (void)path; return ENOSYS; }
int milang_run(char *const *argv, const char *cwd, char *const *env,
               const char *in, size_t inlen,
               char **out, size_t *outlen, char **err, size_t *errlen,
               int *status, const char **msg) {
  (void)argv; (void)cwd; (void)env; (void)in; (void)inlen; (void)out; (void)outlen;
  (void)err; (void)errlen; (void)status;
  *msg = "processes are " MILANG_WASI_UNAVAILABLE; return -1;
}
int milang_spawn(char *const *argv, const char *cwd, char *const *env, size_t shared,
                 int *id, long long *pid, const char **msg) {
  (void)argv; (void)cwd; (void)env; (void)shared; (void)id; (void)pid;
  *msg = "processes are " MILANG_WASI_UNAVAILABLE; return -1;
}
int milang_proc_shared(int id, char **ptr, size_t *len) { (void)id; (void)ptr; (void)len; return -1; }
int milang_proc_write(int id, const char *data, size_t len, double timeout, size_t *written, const char **msg) {
  (void)id; (void)data; (void)len; (void)timeout; (void)written;
  *msg = "processes are " MILANG_WASI_UNAVAILABLE; return -1;
}
int milang_proc_read(int id, int line, size_t max, double timeout, char **out, size_t *outlen) {
  (void)id; (void)line; (void)max; (void)timeout; (void)out; (void)outlen; return -1;
}
int milang_proc_close_input(int id) { (void)id; return -1; }
int milang_proc_wait(int id, double timeout, int *status) { (void)id; (void)timeout; (void)status; return -1; }
int milang_proc_kill(int id) { (void)id; return -1; }
int milang_readlink(const char *path, char *buf, int cap) { (void)path; (void)buf; (void)cap; return -ENOSYS; }
char *milang_list_dir(const char *path, int *len, int *err) { (void)path; (void)len; *err = ENOSYS; return NULL; }

/* The same op codes as milang_sys_fmath1/2 in runtime/milang_sys.c (the
 * source of truth; std/math's ops) */
double milang_fmath1(int op, double x, int *ok) {
  *ok = 1;
  switch (op) {
  case 0: return sqrt(x);   case 1: return exp(x);    case 2: return log(x);
  case 3: return log10(x);  case 4: return log2(x);   case 5: return sin(x);
  case 6: return cos(x);    case 7: return tan(x);    case 8: return asin(x);
  case 9: return acos(x);   case 10: return atan(x);  case 11: return sinh(x);
  case 12: return cosh(x);  case 13: return tanh(x);  case 14: return cbrt(x);
  case 15: return expm1(x); case 16: return log1p(x); case 17: return trunc(x);
  case 18: return asinh(x); case 19: return acosh(x); case 20: return atanh(x);
  default: *ok = 0; return 0;
  }
}
double milang_fmath2(int op, double x, double y, int *ok) {
  *ok = 1;
  switch (op) {
  case 0: return atan2(x, y); case 1: return hypot(x, y);
  case 2: return fmod(x, y);  case 3: return pow(x, y);
  default: *ok = 0; return 0;
  }
}
#else
/* The world's time/random/directory capabilities for the interpreter: the
 * same platform code the C runtime splices in (runtime/milang_sys.c). */
#include "../runtime/milang_sys.c"

double milang_time_now(void) { return milang_sys_time_now(); }
int milang_cpu_count(void) { return milang_sys_cpu_count(); }
double milang_time_monotonic(void) { return milang_sys_time_monotonic(); }
void milang_sleep(double secs) { milang_sys_sleep(secs); }
int milang_random_bytes(unsigned char *buf, int n) { return milang_sys_random_bytes(buf, (size_t)n); }
int milang_stat(const char *path, int64_t *size, int *kind, double *mtime) {
  return milang_sys_stat(path, size, kind, mtime);
}
/* stat (follow) or lstat: 0, with out = size, kind, link, inode, nlink,
 * dev, blocks, mode, uid, gid; else an error code (milang_reason) */
int milang_stat2(const char *path, int follow, int64_t *out, double *mtime) {
  milang_sys_statbuf st;
  int e = milang_sys_stat2(path, follow, &st);
  if (e) return e;
  out[0] = st.size; out[1] = st.kind; out[2] = st.link; out[3] = st.inode; out[4] = st.nlink;
  out[5] = st.dev; out[6] = st.blocks; out[7] = st.mode; out[8] = st.uid; out[9] = st.gid;
  *mtime = st.mtime;
  return 0;
}
void milang_reason(int code, char *buf, int cap) { milang_sys_reason(code, buf, cap); }
int milang_mkdirs(const char *path) { return milang_sys_mkdirs(path); }
/* process.run for the interpreter: see milang_sys_run. */
int milang_run(char *const *argv, const char *cwd, char *const *env,
               const char *in, size_t inlen,
               char **out, size_t *outlen, char **err, size_t *errlen,
               int *status, const char **msg) {
  return milang_sys_run(argv, cwd, env, in, inlen, out, outlen, err, errlen, status, msg);
}
/* process.spawn and the rest for the interpreter: see milang_sys_spawn. */
int milang_spawn(char *const *argv, const char *cwd, char *const *env, size_t shared,
                 int *id, long long *pid, const char **msg) {
  return milang_sys_spawn(argv, cwd, env, shared, id, pid, msg);
}
int milang_proc_shared(int id, char **ptr, size_t *len) {
  return milang_sys_proc_shared(id, ptr, len);
}
int milang_proc_write(int id, const char *data, size_t len, double timeout, size_t *written, const char **msg) {
  return milang_sys_proc_write(id, data, len, timeout, written, msg);
}
int milang_proc_read(int id, int line, size_t max, double timeout, char **out, size_t *outlen) {
  return milang_sys_proc_read(id, line, max, timeout, out, outlen);
}
int milang_proc_close_input(int id) { return milang_sys_proc_close_input(id); }
int milang_proc_wait(int id, double timeout, int *status) { return milang_sys_proc_wait(id, timeout, status); }
int milang_proc_kill(int id) { return milang_sys_proc_kill(id); }
/* Directory listing: names joined with NUL bytes, total length in *len.
 * Returns NULL on error; the caller frees with free(). */
int milang_readlink(const char *path, char *buf, int cap) {
  return milang_sys_readlink(path, buf, cap);
}

char *milang_list_dir(const char *path, int *len, int *err) {
  int n = 0;
  char **names = milang_sys_list_dir(path, &n, err);
  if (!names) return NULL;
  size_t total = 0;
  for (int i = 0; i < n; i++) total += strlen(names[i]) + 1;
  char *out = (char *)malloc(total + 1);
  size_t off = 0;
  for (int i = 0; i < n; i++) {
    size_t l = strlen(names[i]);
    memcpy(out + off, names[i], l + 1);
    off += l + 1;
  }
  milang_sys_free_names(names, n);
  *len = (int)total;
  return out;
}

/* std/math's primitives for the compiler (folding and the interpreter);
 * NaN-boxed failure: *ok = 0 for an unknown op. */
double milang_fmath1(int op, double x, int *ok) {
  double r = 0; *ok = milang_sys_fmath1(op, x, &r) == 0; return r;
}
double milang_fmath2(int op, double x, double y, int *ok) {
  double r = 0; *ok = milang_sys_fmath2(op, x, y, &r) == 0; return r;
}
#endif
