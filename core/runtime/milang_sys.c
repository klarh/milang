/* Platform layer for the time, random and directory capabilities of `world`.
 *
 * Shared verbatim by both backends: CFFI.hs splices this file into
 * milang_runtime.c (at the MILANG_SYS marker) for compiled programs, and
 * cbits/milang_prim.c includes it for the compiler's interpreter, so both
 * modes behave identically.  Plain C types only; no MiVal. */
#include <stdint.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <stdio.h>
#include <sys/types.h>
#include <sys/stat.h>
#ifdef _WIN32
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#include <direct.h>
/* RtlGenRandom; advapi32 is linked by default with MinGW */
BOOLEAN NTAPI SystemFunction036(PVOID buffer, ULONG len);
#else
#include <time.h>
#include <errno.h>
#include <unistd.h>
#include <dirent.h>
#include <stdio.h>
#include <fcntl.h>
#include <limits.h>
#include <poll.h>
#include <signal.h>
#include <sys/wait.h>
#include <pthread.h>
#include <sys/mman.h>
#if defined(__linux__)
#include <sys/syscall.h>
#endif
extern char **environ;
#endif

#ifndef MI_SHARED
// State lives once. The C is one file, or the program's functions split
// into several compiled at once (MI_SPLIT): the runtime's state is then
// defined in the file with main (MI_SPLIT_MAIN) and declared in the others,
// which have the runtime's functions too (each compiles those it uses).
#  if !defined(MI_SPLIT)
#define MI_SHARED static
#define MI_INIT(...) = __VA_ARGS__
#  elif defined(MI_SPLIT_MAIN)
#define MI_SHARED
#define MI_INIT(...) = __VA_ARGS__
#  else
#define MI_SHARED extern
#define MI_INIT(...)
#  endif
#endif

/* Processors online (at least 1). */
static int milang_sys_cpu_count(void) {
  long n;
#ifdef _WIN32
  SYSTEM_INFO si; GetSystemInfo(&si); n = (long)si.dwNumberOfProcessors;
#else
  n = sysconf(_SC_NPROCESSORS_ONLN);
#endif
  return n < 1 ? 1 : (int)n;
}

/* Seconds since the Unix epoch (wall clock). */
static double milang_sys_time_now(void) {
#ifdef _WIN32
  FILETIME ft; GetSystemTimeAsFileTime(&ft);
  uint64_t t = ((uint64_t)ft.dwHighDateTime << 32) | ft.dwLowDateTime;
  return (double)(t - 116444736000000000ULL) / 1e7;
#else
  struct timespec ts; clock_gettime(CLOCK_REALTIME, &ts);
  return (double)ts.tv_sec + (double)ts.tv_nsec / 1e9;
#endif
}

/* Seconds from an arbitrary fixed point; never goes backwards. */
static double milang_sys_time_monotonic(void) {
#ifdef _WIN32
  LARGE_INTEGER c, f; QueryPerformanceCounter(&c); QueryPerformanceFrequency(&f);
  return (double)c.QuadPart / (double)f.QuadPart;
#else
  struct timespec ts; clock_gettime(CLOCK_MONOTONIC, &ts);
  return (double)ts.tv_sec + (double)ts.tv_nsec / 1e9;
#endif
}

static void milang_sys_sleep(double secs) {
  if (!(secs > 0)) return;
#ifdef _WIN32
  Sleep((DWORD)(secs * 1000.0));
#else
  struct timespec req, rem;
  req.tv_sec = (time_t)secs;
  req.tv_nsec = (long)((secs - (double)req.tv_sec) * 1e9);
  while (nanosleep(&req, &rem) != 0 && errno == EINTR) req = rem;
#endif
}

/* Fill buf with n bytes from the OS's entropy source. 0 on success. */
static int milang_sys_random_bytes(unsigned char *buf, size_t n) {
#ifdef _WIN32
  return SystemFunction036(buf, (ULONG)n) ? 0 : -1;
#else
  FILE *f = fopen("/dev/urandom", "rb");
  if (!f) return -1;
  size_t got = fread(buf, 1, n, f);
  fclose(f);
  return got == n ? 0 : -1;
#endif
}

/* Why something failed: a nonzero code, errno's or (with this bit) a
 * Windows error's, which milang_sys_reason describes. */
#define MILANG_SYS_WINERR 0x20000000
static int milang_sys_errno(void) { return errno ? errno : EIO; }
#ifdef _WIN32
static int milang_sys_winerr(void) { return MILANG_SYS_WINERR | (int)(GetLastError() & 0xFFFF); }
#endif

/* The text of an error code, into buf */
static void milang_sys_reason(int code, char *buf, int cap) {
#ifdef _WIN32
  if (code & MILANG_SYS_WINERR) {
    DWORD n = FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, NULL,
                             (DWORD)(code & ~MILANG_SYS_WINERR), 0, buf, (DWORD)cap, NULL);
    while (n > 0 && (buf[n - 1] == '\n' || buf[n - 1] == '\r' || buf[n - 1] == '.' || buf[n - 1] == ' ')) buf[--n] = 0;
    if (n == 0) snprintf(buf, (size_t)cap, "Windows error %d", code & ~MILANG_SYS_WINERR);
    return;
  }
#endif
  snprintf(buf, (size_t)cap, "%s", strerror(code));
}

#ifndef _WIN32
/* A path too long for one system call (ENAMETOOLONG: Linux takes at most
 * 4,096 bytes) is still reached the way find and du reach it: the folders
 * on the way are opened a few at a time, each relative to the one before,
 * and the last part is given relative to the last of them. Each step is
 * resolved as the whole path would be (links followed, .. by the kernel).
 * On success: 0, *dirfd is a folder to close (or AT_FDCWD), and *rest (in
 * *buf, to free) is relative to it. Otherwise an errno code. */
/* (half of what one call takes: 2,048 bytes on Linux, 512 on macOS) */
#ifdef PATH_MAX
#define MILANG_SYS_AT_STEP (PATH_MAX / 2)
#else
#define MILANG_SYS_AT_STEP 512
#endif
static int milang_sys_at(const char *path, int *dirfd, const char **rest, char **buf) {
  size_t n = strlen(path);
  char *p = (char *)malloc(n + 1);
  if (!p) return ENOMEM;
  memcpy(p, path, n + 1);
  int fd = AT_FDCWD;
  char *r = p;
  if (*r == '/') {
    fd = open("/", O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    if (fd < 0) { int e = errno; free(p); return e; }
    while (*r == '/') r++;
  }
  while (strlen(r) >= MILANG_SYS_AT_STEP) {
    /* the last separator in the first step's worth of the path */
    char *cut = NULL;
    for (char *q = r; q < r + MILANG_SYS_AT_STEP; q++) if (*q == '/') cut = q;
    if (!cut) { if (fd != AT_FDCWD) close(fd); free(p); return ENAMETOOLONG; }
    *cut = 0;
    int next = openat(fd, r, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    int e = errno;
    if (fd != AT_FDCWD) close(fd);
    if (next < 0) { free(p); return e; }
    fd = next;
    r = cut + 1;
    while (*r == '/') r++;
  }
  *dirfd = fd;
  *rest = *r ? r : ".";
  *buf = p;
  return 0;
}
static void milang_sys_at_done(int dirfd, char *buf) {
  if (dirfd != AT_FDCWD) close(dirfd);
  free(buf);
}

/* stat (follow) or lstat (not), of a path of any length. 0, or -1 with errno */
static int milang_sys_lstat_any(const char *path, int follow, struct stat *s) {
  if ((follow ? stat(path, s) : lstat(path, s)) == 0) return 0;
  if (errno != ENAMETOOLONG) return -1;
  int fd; const char *rest; char *buf;
  int e = milang_sys_at(path, &fd, &rest, &buf);
  if (e) { errno = e; return -1; }
  int r = fstatat(fd, rest, s, follow ? 0 : AT_SYMLINK_NOFOLLOW);
  e = errno;
  milang_sys_at_done(fd, buf);
  errno = e;
  return r;
}
#endif

/* What stat and lstat tell of a path */
typedef struct {
  int64_t size, inode, nlink, dev, blocks, mode, uid, gid;
  int kind;      /* 1 regular file, 2 directory, 3 other, 4 symbolic link (not followed) */
  int link;      /* the path itself is a symbolic link */
  double mtime;  /* seconds since the Unix epoch */
} milang_sys_statbuf;

/* stat (follow = 1: what a link points to) or lstat (follow = 0: the link
 * itself). 0 on success, else an error code. blocks are 512 bytes (on
 * Windows, the space the file takes, rounded up); mode is the permission
 * bits (on Windows, made from the read-only attribute); uid and gid are 0
 * on Windows. */
static int milang_sys_stat2(const char *path, int follow, milang_sys_statbuf *st) {
  memset(st, 0, sizeof *st);
#ifdef _WIN32
  DWORD attrs = GetFileAttributesA(path);
  if (attrs == INVALID_FILE_ATTRIBUTES) return milang_sys_winerr();
  int islink = 0;
  if (attrs & FILE_ATTRIBUTE_REPARSE_POINT) {
    WIN32_FIND_DATAA fd;
    HANDLE fh = FindFirstFileA(path, &fd);
    if (fh != INVALID_HANDLE_VALUE) { islink = fd.dwReserved0 == 0xA000000CUL; FindClose(fh); }
  }
  HANDLE h = CreateFileA(path, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL, OPEN_EXISTING,
                         FILE_FLAG_BACKUP_SEMANTICS | (follow ? 0 : FILE_FLAG_OPEN_REPARSE_POINT), NULL);
  if (h == INVALID_HANDLE_VALUE) return milang_sys_winerr();
  BY_HANDLE_FILE_INFORMATION fi;
  if (!GetFileInformationByHandle(h, &fi)) { int e = milang_sys_winerr(); CloseHandle(h); return e; }
  CloseHandle(h);
  st->link = islink;
  st->kind = (islink && !follow) ? 4 : (fi.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) ? 2 : 1;
  st->size = (int64_t)(((uint64_t)fi.nFileSizeHigh << 32) | fi.nFileSizeLow);
  st->inode = (int64_t)(((uint64_t)fi.nFileIndexHigh << 32) | fi.nFileIndexLow);
  st->nlink = (int64_t)fi.nNumberOfLinks;
  st->dev = (int64_t)fi.dwVolumeSerialNumber;
  uint64_t used = (uint64_t)st->size;
  if (st->kind == 1) {
    DWORD hi = 0, lo = GetCompressedFileSizeA(path, &hi);
    if (lo != INVALID_FILE_SIZE || GetLastError() == NO_ERROR) used = ((uint64_t)hi << 32) | lo;
  }
  st->blocks = (int64_t)((used + 511) / 512);
  st->mode = st->kind == 4 ? 0777 : (fi.dwFileAttributes & FILE_ATTRIBUTE_READONLY) ? 0555 : st->kind == 2 ? 0755 : 0644;
  uint64_t t = ((uint64_t)fi.ftLastWriteTime.dwHighDateTime << 32) | fi.ftLastWriteTime.dwLowDateTime;
  st->mtime = (double)((t - 116444736000000000ULL) / 10000000ULL);
  return 0;
#else
  struct stat s;
  if (milang_sys_lstat_any(path, 0, &s) != 0) return milang_sys_errno();
  st->link = S_ISLNK(s.st_mode);
  if (follow && st->link && milang_sys_lstat_any(path, 1, &s) != 0) return milang_sys_errno();
  st->kind = S_ISDIR(s.st_mode) ? 2 : S_ISREG(s.st_mode) ? 1 : S_ISLNK(s.st_mode) ? 4 : 3;
  st->size = (int64_t)s.st_size;
  st->inode = (int64_t)s.st_ino;
  st->nlink = (int64_t)s.st_nlink;
  st->dev = (int64_t)s.st_dev;
  st->blocks = (int64_t)s.st_blocks;
  st->mode = (int64_t)(s.st_mode & 07777);
  st->uid = (int64_t)s.st_uid;
  st->gid = (int64_t)s.st_gid;
  st->mtime = (double)s.st_mtime;
  return 0;
#endif
}

/* kind: 1 = regular file, 2 = directory, 3 = other. 0 on success. */
static int milang_sys_stat(const char *path, int64_t *size, int *kind, double *mtime) {
  milang_sys_statbuf st;
  int e = milang_sys_stat2(path, 1, &st);
  if (e) return e;
  *size = st.size; *kind = st.kind; *mtime = st.mtime;
  return 0;
}

/* The target of a symbolic link, into buf (NUL-terminated): its length,
 * or -1 if path is not a link (or cannot be read, or does not fit). */
#ifdef _WIN32
/* The symbolic-link part of the reparse data (REPARSE_DATA_BUFFER is in the
 * driver headers only) */
typedef struct {
  ULONG ReparseTag; USHORT ReparseDataLength, Reserved;
  USHORT SubstituteNameOffset, SubstituteNameLength, PrintNameOffset, PrintNameLength;
  ULONG Flags;   /* (symbolic links only; mount points have no Flags) */
  WCHAR PathBuffer[1];
} milang_sys_reparse;
#endif
static int milang_sys_readlink(const char *path, char *buf, int cap) {
#ifdef _WIN32
  HANDLE h = CreateFileA(path, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                         OPEN_EXISTING, FILE_FLAG_OPEN_REPARSE_POINT | FILE_FLAG_BACKUP_SEMANTICS, NULL);
  if (h == INVALID_HANDLE_VALUE) return -1;
  DWORD rcap = 16 * 1024 + 8, got = 0;   /* MAXIMUM_REPARSE_DATA_BUFFER_SIZE */
  milang_sys_reparse *rd = (milang_sys_reparse *)malloc(rcap);
  BOOL ok = rd && DeviceIoControl(h, 0x000900A8 /* FSCTL_GET_REPARSE_POINT */,
                                  NULL, 0, rd, rcap, &got, NULL);
  CloseHandle(h);
  if (!ok || rd->ReparseTag != 0xA000000CUL /* IO_REPARSE_TAG_SYMLINK */) { free(rd); return -1; }
  const WCHAR *name; USHORT nlen;
  if (rd->PrintNameLength) {
    name = rd->PathBuffer + rd->PrintNameOffset / sizeof(WCHAR); nlen = rd->PrintNameLength;
  } else {
    name = rd->PathBuffer + rd->SubstituteNameOffset / sizeof(WCHAR); nlen = rd->SubstituteNameLength;
  }
  int n = WideCharToMultiByte(CP_UTF8, 0, name, (int)(nlen / sizeof(WCHAR)), buf, cap - 1, NULL, NULL);
  free(rd);
  if (n <= 0) return -1;
  buf[n] = 0;
  return n;
#else
  ssize_t n = readlink(path, buf, (size_t)cap - 1);
  if (n < 0 && errno == ENAMETOOLONG) {
    int fd; const char *rest; char *pbuf;
    if (milang_sys_at(path, &fd, &rest, &pbuf) != 0) return -1;
    n = readlinkat(fd, rest, buf, (size_t)cap - 1);
    milang_sys_at_done(fd, pbuf);
  }
  if (n < 0 || n >= cap - 1) return -1;
  buf[n] = 0;
  return (int)n;
#endif
}

static int milang_sys_mkdir1(const char *path) {
#ifdef _WIN32
  return _mkdir(path);
#else
  if (mkdir(path, 0777) == 0) return 0;
  if (errno != ENAMETOOLONG) return -1;
  int fd; const char *rest; char *buf;
  int e = milang_sys_at(path, &fd, &rest, &buf);
  if (e) { errno = e; return -1; }
  int r = mkdirat(fd, rest, 0777);
  e = errno;
  milang_sys_at_done(fd, buf);
  errno = e;
  return r;
#endif
}

/* Create a directory and any missing parents (mkdir -p). 0 on success,
 * including when it already exists as a directory. */
static int milang_sys_mkdirs(const char *path) {
  size_t n = strlen(path);
  if (n == 0) return -1;
  char *p = (char *)malloc(n + 1);
  if (!p) return -1;
  memcpy(p, path, n + 1);
  for (size_t i = 1; i <= n; i++) {
    if (i == n || p[i] == '/' || p[i] == '\\') {
      char c = p[i]; p[i] = '\0';
      int64_t sz; int kind; double mt;
      if (milang_sys_stat(p, &sz, &kind, &mt) != 0) {
        if (milang_sys_mkdir1(p) != 0 && milang_sys_stat(p, &sz, &kind, &mt) != 0) {
          free(p); return -1;
        }
      } else if (kind != 2) { free(p); return -1; }
      p[i] = c;
    }
  }
  free(p);
  return 0;
}

static int milang_sys_cmp_names(const void *a, const void *b) {
  return strcmp(*(char *const *)a, *(char *const *)b);
}

/* The entries of a directory (without . and ..), sorted bytewise.
 * Returns a malloc'd array of malloc'd names and sets *count, or NULL on
 * error.  Free with milang_sys_free_names. */
static char **milang_sys_list_dir(const char *path, int *count, int *err) {
  int n = 0, cap = 16;
  char **names = (char **)malloc(cap * sizeof(char *));
  *err = 0;
  if (!names) { *err = ENOMEM; return NULL; }
#ifdef _WIN32
  size_t plen = strlen(path);
  char *pat = (char *)malloc(plen + 3);
  memcpy(pat, path, plen);
  memcpy(pat + plen, "\\*", 3);
  WIN32_FIND_DATAA fd;
  HANDLE h = FindFirstFileA(pat, &fd);
  free(pat);
  if (h == INVALID_HANDLE_VALUE) { *err = milang_sys_winerr(); free(names); return NULL; }
  do {
    const char *nm = fd.cFileName;
#else
  DIR *d = opendir(path);
  if (!d && errno == ENAMETOOLONG) {
    int fd, e; const char *rest; char *pbuf;
    if ((e = milang_sys_at(path, &fd, &rest, &pbuf)) != 0) errno = e;
    else {
      int dfd = openat(fd, rest, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
      e = errno;
      milang_sys_at_done(fd, pbuf);
      if (dfd < 0) errno = e;
      else if (!(d = fdopendir(dfd))) { e = errno; close(dfd); errno = e; }
    }
  }
  if (!d) { *err = milang_sys_errno(); free(names); return NULL; }
  struct dirent *ent;
  while ((ent = readdir(d)) != NULL) {
    const char *nm = ent->d_name;
#endif
    if (strcmp(nm, ".") == 0 || strcmp(nm, "..") == 0) continue;
    if (n == cap) { cap *= 2; names = (char **)realloc(names, cap * sizeof(char *)); }
    size_t l = strlen(nm);
    names[n] = (char *)malloc(l + 1);
    memcpy(names[n], nm, l + 1);
    n++;
#ifdef _WIN32
  } while (FindNextFileA(h, &fd));
  FindClose(h);
#else
  }
  closedir(d);
#endif
  qsort(names, n, sizeof(char *), milang_sys_cmp_names);
  *count = n;
  return names;
}

static void milang_sys_free_names(char **names, int count) {
  for (int i = 0; i < count; i++) free(names[i]);
  free(names);
}

/* libm functions behind std/math's _fmath1 / _fmath2 primitives. The op
 * codes are part of std/math (core/std/math.mi); -1 marks an unknown op. */
static int milang_sys_fmath1(int op, double x, double *out) {
  switch (op) {
  case 0: *out = sqrt(x); break;   case 1: *out = exp(x); break;
  case 2: *out = log(x); break;    case 3: *out = log10(x); break;
  case 4: *out = log2(x); break;   case 5: *out = sin(x); break;
  case 6: *out = cos(x); break;    case 7: *out = tan(x); break;
  case 8: *out = asin(x); break;   case 9: *out = acos(x); break;
  case 10: *out = atan(x); break;  case 11: *out = sinh(x); break;
  case 12: *out = cosh(x); break;  case 13: *out = tanh(x); break;
  case 14: *out = cbrt(x); break;  case 15: *out = expm1(x); break;
  case 16: *out = log1p(x); break; case 17: *out = trunc(x); break;
  case 18: *out = asinh(x); break; case 19: *out = acosh(x); break;
  case 20: *out = atanh(x); break;
  default: return -1;
  }
  return 0;
}
static int milang_sys_fmath2(int op, double x, double y, double *out) {
  switch (op) {
  case 0: *out = atan2(x, y); break;
  case 1: *out = hypot(x, y); break;
  case 2: *out = fmod(x, y); break;
  case 3: *out = pow(x, y); break;
  default: return -1;
  }
  return 0;
}

/* Run a program directly (no shell): argv[0] is looked up on PATH and the
 * arguments reach it exactly as given. in/inlen is written to its standard
 * input; its standard output and error are collected into malloc'd buffers
 * (*out, *err, caller frees). cwd (or NULL) is its working directory and env
 * (NULL-terminated "NAME=value" strings, or NULL) is added to the inherited
 * environment, replacing variables of the same names. Returns 0 with
 * *status set to the exit code (128 + n when killed by signal n), or -1
 * with a static message in *msg when the program could not be started. */
typedef struct { char *buf; size_t len, cap; } milang_sys_buf;
static void milang_sys_buf_add(milang_sys_buf *b, const char *s, size_t n) {
  if (b->len + n + 1 > b->cap) {
    while (b->len + n + 1 > b->cap) b->cap = b->cap ? b->cap * 2 : 4096;
    b->buf = (char *)realloc(b->buf, b->cap);
  }
  memcpy(b->buf + b->len, s, n); b->len += n; b->buf[b->len] = 0;
}
#ifdef _WIN32
/* The command line for argv, each argument quoted as the C runtime parses it */
static void milang_sys_win_cmdline(char *const *argv, milang_sys_buf *clp) {
  for (char *const *a = argv; *a; a++) {
    const char *p = *a;
    if (a != argv) milang_sys_buf_add(clp, " ", 1);
    /* (quoted too: wildcards, which MSYS programs would expand) */
    if (*p && !strpbrk(p, " \t\n\v\"*?[]{}'")) { milang_sys_buf_add(clp, p, strlen(p)); continue; }
    milang_sys_buf_add(clp, "\"", 1);
    for (;;) {
      size_t bs = 0;
      while (*p == '\\') { p++; bs++; }
      if (!*p) { for (size_t i = 0; i < bs * 2; i++) milang_sys_buf_add(clp, "\\", 1); break; }
      if (*p == '"') { for (size_t i = 0; i < bs * 2 + 1; i++) milang_sys_buf_add(clp, "\\", 1); }
      else { for (size_t i = 0; i < bs; i++) milang_sys_buf_add(clp, "\\", 1); }
      milang_sys_buf_add(clp, p, 1); p++;
    }
    milang_sys_buf_add(clp, "\"", 1);
  }
}
/* The environment block: the inherited one with env's names replaced */
static void milang_sys_win_envblock(char *const *env, milang_sys_buf *eblkp) {
  size_t nx = 0;
  while (env[nx]) nx++;
  char *cur = GetEnvironmentStringsA();
  for (char *e = cur; e && *e; e += strlen(e) + 1) {
    const char *eq = strchr(e + 1, '=');   /* (names like "=C:" start with '=') */
    size_t nl = eq ? (size_t)(eq - e) : strlen(e);
    int replaced = 0;
    for (size_t j = 0; j < nx && !replaced; j++)
      replaced = _strnicmp(env[j], e, nl) == 0 && env[j][nl] == '=';
    if (!replaced) milang_sys_buf_add(eblkp, e, strlen(e) + 1);
  }
  if (cur) FreeEnvironmentStringsA(cur);
  for (size_t j = 0; j < nx; j++) milang_sys_buf_add(eblkp, env[j], strlen(env[j]) + 1);
  milang_sys_buf_add(eblkp, "", 1);   /* (the block ends with an empty string) */
}
typedef struct { HANDLE h; char *data; size_t len; milang_sys_buf buf; } milang_sys_pipe_job;
static DWORD WINAPI milang_sys_pipe_writer(LPVOID arg) {
  milang_sys_pipe_job *j = (milang_sys_pipe_job *)arg;
  size_t done = 0; DWORD w;
  while (done < j->len) {
    DWORD chunk = j->len - done > 65536 ? 65536 : (DWORD)(j->len - done);
    if (!WriteFile(j->h, j->data + done, chunk, &w, NULL)) break;   /* (it exited) */
    done += w;
  }
  CloseHandle(j->h);
  return 0;
}
static DWORD WINAPI milang_sys_pipe_reader(LPVOID arg) {
  milang_sys_pipe_job *j = (milang_sys_pipe_job *)arg;
  char tmp[65536]; DWORD r;
  while (ReadFile(j->h, tmp, sizeof tmp, &r, NULL) && r > 0) milang_sys_buf_add(&j->buf, tmp, r);
  CloseHandle(j->h);
  return 0;
}
#endif
#ifndef _WIN32
/* The environment for a child: the inherited one with env's names replaced
 * (NULL when env is NULL: the child inherits ours). The caller frees the
 * array (not its strings). */
static char **milang_sys_child_env(char *const *env) {
  if (!env) return NULL;
  size_t ne = 0, nx = 0;
  while (environ[ne]) ne++;
  while (env[nx]) nx++;
  char **cenv = (char **)malloc((ne + nx + 1) * sizeof(char *));
  size_t k = 0;
  for (size_t i = 0; i < ne; i++) {
    const char *eq = strchr(environ[i], '=');
    size_t nl = eq ? (size_t)(eq - environ[i]) : strlen(environ[i]);
    int replaced = 0;
    for (size_t j = 0; j < nx && !replaced; j++)
      replaced = strncmp(env[j], environ[i], nl) == 0 && env[j][nl] == '=';
    if (!replaced) cenv[k++] = environ[i];
  }
  for (size_t j = 0; j < nx; j++) cenv[k++] = env[j];
  cenv[k] = NULL;
  return cenv;
}
#endif
static int milang_sys_run(char *const *argv, const char *cwd, char *const *env,
                          const char *in, size_t inlen,
                          char **out, size_t *outlen, char **err, size_t *errlen,
                          int *status, const char **msg) {
  *out = NULL; *err = NULL; *outlen = 0; *errlen = 0; *status = -1;
#ifdef _WIN32
  milang_sys_buf cl = {0}, eblk = {0};
  milang_sys_win_cmdline(argv, &cl);
  if (env) milang_sys_win_envblock(env, &eblk);
  SECURITY_ATTRIBUTES sa; sa.nLength = sizeof sa; sa.lpSecurityDescriptor = NULL; sa.bInheritHandle = TRUE;
  HANDLE inR = NULL, inW = NULL, outR = NULL, outW = NULL, errR = NULL, errW = NULL;
  if (!CreatePipe(&inR, &inW, &sa, 0) || !CreatePipe(&outR, &outW, &sa, 0) || !CreatePipe(&errR, &errW, &sa, 0)) {
    HANDLE hs[6] = { inR, inW, outR, outW, errR, errW };
    for (int i = 0; i < 6; i++) if (hs[i]) CloseHandle(hs[i]);
    free(cl.buf); free(eblk.buf);
    *msg = "cannot create pipe"; return -1;
  }
  /* (only the child's ends are inherited) */
  SetHandleInformation(inW, HANDLE_FLAG_INHERIT, 0);
  SetHandleInformation(outR, HANDLE_FLAG_INHERIT, 0);
  SetHandleInformation(errR, HANDLE_FLAG_INHERIT, 0);
  STARTUPINFOA si; memset(&si, 0, sizeof si); si.cb = sizeof si;
  si.dwFlags = STARTF_USESTDHANDLES; si.hStdInput = inR; si.hStdOutput = outW; si.hStdError = errW;
  PROCESS_INFORMATION pi; memset(&pi, 0, sizeof pi);
  fflush(stdout); fflush(stderr);
  BOOL started = CreateProcessA(NULL, cl.buf, NULL, NULL, TRUE, 0, eblk.buf, cwd, &si, &pi);
  DWORD lasterr = started ? 0 : GetLastError();
  CloseHandle(inR); CloseHandle(outW); CloseHandle(errW);
  free(cl.buf); free(eblk.buf);
  if (!started) {
    CloseHandle(inW); CloseHandle(outR); CloseHandle(errR);
    *msg = lasterr == ERROR_DIRECTORY ? "cannot change to the working directory"
         : "cannot run the program (not found?)";
    return -1;
  }
  CloseHandle(pi.hThread);
  /* stdin and stderr in threads of their own, stdout here, so a program
   * that fills one pipe while we wait on another cannot stall */
  milang_sys_pipe_job wj = { inW, (char *)in, inlen, {0} };
  milang_sys_pipe_job ej = { errR, NULL, 0, {0} };
  HANDLE wt = inlen ? CreateThread(NULL, 0, milang_sys_pipe_writer, &wj, 0, NULL) : NULL;
  if (!wt) { CloseHandle(inW); wj.h = NULL; }
  HANDLE et = CreateThread(NULL, 0, milang_sys_pipe_reader, &ej, 0, NULL);
  milang_sys_buf ob = {0};
  char tmp[65536]; DWORD r;
  while (ReadFile(outR, tmp, sizeof tmp, &r, NULL) && r > 0) milang_sys_buf_add(&ob, tmp, r);
  CloseHandle(outR);
  if (et) { WaitForSingleObject(et, INFINITE); CloseHandle(et); }
  else { while (ReadFile(errR, tmp, sizeof tmp, &r, NULL) && r > 0) milang_sys_buf_add(&ej.buf, tmp, r); CloseHandle(errR); }
  if (wt) { WaitForSingleObject(wt, INFINITE); CloseHandle(wt); }
  WaitForSingleObject(pi.hProcess, INFINITE);
  DWORD code = 0;
  GetExitCodeProcess(pi.hProcess, &code);
  CloseHandle(pi.hProcess);
  *status = (int)code;
  if (!ob.buf) milang_sys_buf_add(&ob, "", 0);
  if (!ej.buf.buf) milang_sys_buf_add(&ej.buf, "", 0);
  *out = ob.buf; *outlen = ob.len; *err = ej.buf.buf; *errlen = ej.buf.len;
  return 0;
#else
  int pin[2], pout[2], perr[2], pfail[2];
  if (pipe(pin) != 0) { *msg = "cannot create pipe"; return -1; }
  if (pipe(pout) != 0) { close(pin[0]); close(pin[1]); *msg = "cannot create pipe"; return -1; }
  if (pipe(perr) != 0) {
    close(pin[0]); close(pin[1]); close(pout[0]); close(pout[1]);
    *msg = "cannot create pipe"; return -1;
  }
  if (pipe(pfail) != 0) {
    close(pin[0]); close(pin[1]); close(pout[0]); close(pout[1]); close(perr[0]); close(perr[1]);
    *msg = "cannot create pipe"; return -1;
  }
  fcntl(pfail[1], F_SETFD, FD_CLOEXEC);
  /* the child's environment, built here: between fork and exec the child
   * may only make async-signal-safe calls (the parent can have threads) */
  char **cenv = milang_sys_child_env(env);
  fflush(stdout); fflush(stderr);
  pid_t pid = fork();
  if (pid < 0) {
    close(pin[0]); close(pin[1]); close(pout[0]); close(pout[1]);
    close(perr[0]); close(perr[1]); close(pfail[0]); close(pfail[1]);
    free(cenv);
    *msg = "cannot fork"; return -1;
  }
  if (pid == 0) {
    dup2(pin[0], 0); dup2(pout[1], 1); dup2(perr[1], 2);
    close(pin[0]); close(pin[1]); close(pout[0]); close(pout[1]);
    close(perr[0]); close(perr[1]); close(pfail[0]);
    int code = 0;
    if (cwd && chdir(cwd) != 0) code = 1;
    if (!code && cenv) environ = cenv;
    if (!code) { execvp(argv[0], argv); code = 2; }
    (void)!write(pfail[1], &code, sizeof code);
    _exit(127);
  }
  close(pin[0]); close(pout[1]); close(perr[1]); close(pfail[1]);
  free(cenv);
  /* writing to a program that exited must not kill us with SIGPIPE */
  struct sigaction ign, old;
  memset(&ign, 0, sizeof ign); ign.sa_handler = SIG_IGN; sigemptyset(&ign.sa_mask);
  sigaction(SIGPIPE, &ign, &old);
  milang_sys_buf ob = {0}, eb = {0};
  size_t written = 0;
  int fin = pin[1], fo = pout[0], fe = perr[0];
  if (inlen == 0) { close(fin); fin = -1; }
  while (fin >= 0 || fo >= 0 || fe >= 0) {
    struct pollfd fds[3]; int n = 0;
    if (fin >= 0) { fds[n].fd = fin; fds[n].events = POLLOUT; n++; }
    if (fo >= 0) { fds[n].fd = fo; fds[n].events = POLLIN; n++; }
    if (fe >= 0) { fds[n].fd = fe; fds[n].events = POLLIN; n++; }
    if (poll(fds, (nfds_t)n, -1) < 0) { if (errno == EINTR) continue; break; }
    for (int i = 0; i < n; i++) {
      if (!fds[i].revents) continue;
      if (fds[i].fd == fin) {
        ssize_t w = write(fin, in + written, inlen - written);
        if (w > 0) written += (size_t)w;
        if (w < 0 && errno != EINTR && errno != EAGAIN) written = inlen;
        if (written >= inlen) { close(fin); fin = -1; }
      } else {
        char tmp[65536];
        ssize_t r = read(fds[i].fd, tmp, sizeof tmp);
        if (r > 0) milang_sys_buf_add(fds[i].fd == fo ? &ob : &eb, tmp, (size_t)r);
        else if (r == 0 || (errno != EINTR && errno != EAGAIN)) {
          close(fds[i].fd);
          if (fds[i].fd == fo) fo = -1; else fe = -1;
        }
      }
    }
  }
  if (fin >= 0) close(fin);
  sigaction(SIGPIPE, &old, NULL);
  int failcode = 0;
  ssize_t fr = read(pfail[0], &failcode, sizeof failcode);
  close(pfail[0]);
  int ws = 0;
  while (waitpid(pid, &ws, 0) < 0 && errno == EINTR) {}
  if (fr == (ssize_t)sizeof failcode) {
    free(ob.buf); free(eb.buf);
    *msg = failcode == 1 ? "cannot change to the working directory" : "cannot run the program (not found?)";
    return -1;
  }
  *status = WIFEXITED(ws) ? WEXITSTATUS(ws) : WIFSIGNALED(ws) ? 128 + WTERMSIG(ws) : -1;
  if (!ob.buf) milang_sys_buf_add(&ob, "", 0);
  if (!eb.buf) milang_sys_buf_add(&eb, "", 0);
  *out = ob.buf; *outlen = ob.len; *err = eb.buf; *errlen = eb.len;
  return 0;
#endif
}

/* ── Programs that keep running (process.spawn) ──────────────────────────
 *
 * A table of the programs started, by id (from 1). Each has a pipe to its
 * standard input and one from its standard output (its standard error is
 * ours), and a buffer of output read but not yet taken. Reads take a
 * timeout (seconds; < 0: none). What is still running when the program
 * exits is stopped (atexit): its input closed, asked to stop, and killed if
 * it has not after a second. */
typedef struct {
#ifdef _WIN32
  HANDLE in, out, proc;
  SRWLOCK inmu, outmu;   /* (writing and reading, separately: a task can
                            write while another waits for output) */
#else
  int in, out;
  pid_t pid;
  pthread_mutex_t inmu, outmu;
#endif
  char *buf; size_t start, len, cap;   /* output read, from buf + start */
  int eof, exited, status;
  char *shm; size_t shmlen;            /* memory shared with it (spawn's
                                          shared), mapped here, or NULL */
} milang_sys_proc;

MI_SHARED milang_sys_proc **milang_sys_procs MI_INIT(NULL);
MI_SHARED int milang_sys_nprocs MI_INIT(0);
#ifdef _WIN32
MI_SHARED SRWLOCK milang_sys_procs_mu MI_INIT(SRWLOCK_INIT);
#define MILANG_SYS_TABLE_LOCK() AcquireSRWLockExclusive(&milang_sys_procs_mu)
#define MILANG_SYS_TABLE_UNLOCK() ReleaseSRWLockExclusive(&milang_sys_procs_mu)
#define MILANG_SYS_PROC_LOCK(p, m) AcquireSRWLockExclusive(&(p)->m)
#define MILANG_SYS_PROC_UNLOCK(p, m) ReleaseSRWLockExclusive(&(p)->m)
#else
MI_SHARED pthread_mutex_t milang_sys_procs_mu MI_INIT(PTHREAD_MUTEX_INITIALIZER);
#define MILANG_SYS_TABLE_LOCK() pthread_mutex_lock(&milang_sys_procs_mu)
#define MILANG_SYS_TABLE_UNLOCK() pthread_mutex_unlock(&milang_sys_procs_mu)
#define MILANG_SYS_PROC_LOCK(p, m) pthread_mutex_lock(&(p)->m)
#define MILANG_SYS_PROC_UNLOCK(p, m) pthread_mutex_unlock(&(p)->m)
#endif

static milang_sys_proc *milang_sys_proc_get(int id) {
  milang_sys_proc *p = NULL;
  MILANG_SYS_TABLE_LOCK();
  if (id >= 1 && id <= milang_sys_nprocs) p = milang_sys_procs[id - 1];
  MILANG_SYS_TABLE_UNLOCK();
  return p;
}

/* Whether the program has exited (recording its status); does not wait */
static int milang_sys_proc_poll_exit(milang_sys_proc *p) {
  if (p->exited) return 1;
#ifdef _WIN32
  if (WaitForSingleObject(p->proc, 0) != WAIT_OBJECT_0) return 0;
  DWORD code = 0; GetExitCodeProcess(p->proc, &code);
  p->status = (int)code;
#else
  int ws = 0;
  pid_t r = waitpid(p->pid, &ws, WNOHANG);
  if (r == 0 || (r < 0 && errno == EINTR)) return 0;
  p->status = r < 0 ? -1 : WIFEXITED(ws) ? WEXITSTATUS(ws) : WIFSIGNALED(ws) ? 128 + WTERMSIG(ws) : -1;
#endif
  p->exited = 1;
  return 1;
}

static void milang_sys_proc_cleanup(void);

/* Memory to share with a program started next (spawn's shared): size bytes,
 * zeroed, mapped at *ptr; its descriptor (POSIX) or handle (Windows) in *h,
 * for the program to inherit. 0, or -1 with *msg. (Linux: a memfd; other
 * POSIX systems: a POSIX shared memory object, unlinked at once; Windows: a
 * file mapping backed by the paging file.) */
static int milang_sys_region_new(size_t size, long long *h, char **ptr, const char **msg) {
#if defined(__EMSCRIPTEN__)
  (void)size; (void)h; (void)ptr; *msg = "no shared memory on this target"; return -1;
#elif defined(_WIN32)
  HANDLE m = CreateFileMappingA(INVALID_HANDLE_VALUE, NULL, PAGE_READWRITE,
                                (DWORD)((unsigned long long)size >> 32), (DWORD)(size & 0xffffffffu), NULL);
  if (!m) { *msg = "cannot create shared memory"; return -1; }
  void *v = MapViewOfFile(m, FILE_MAP_ALL_ACCESS, 0, 0, size);
  if (!v) { CloseHandle(m); *msg = "cannot map shared memory"; return -1; }
  *h = (long long)(intptr_t)m; *ptr = (char *)v; return 0;
#else
  int fd = -1;
#if defined(__linux__) && defined(SYS_memfd_create)
  fd = (int)syscall(SYS_memfd_create, "milang-shared", 1u /* MFD_CLOEXEC */);
#endif
  if (fd < 0) {
    static int counter = 0;
    char name[64];
    for (int tries = 0; fd < 0 && tries < 100; tries++) {
      snprintf(name, sizeof name, "/milang.%ld.%d", (long)getpid(), __sync_fetch_and_add(&counter, 1));
      fd = shm_open(name, O_RDWR | O_CREAT | O_EXCL, 0600);
    }
    if (fd < 0) { *msg = "cannot create shared memory"; return -1; }
    shm_unlink(name);
    fcntl(fd, F_SETFD, FD_CLOEXEC);
  }
  if (ftruncate(fd, (off_t)size) != 0) { close(fd); *msg = "cannot size shared memory"; return -1; }
  void *v = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
  if (v == MAP_FAILED) { close(fd); *msg = "cannot map shared memory"; return -1; }
  *h = fd; *ptr = (char *)v; return 0;
#endif
}
static void milang_sys_region_close_handle(long long h) {
#if defined(_WIN32)
  CloseHandle((HANDLE)(intptr_t)h);
#elif !defined(__EMSCRIPTEN__)
  close((int)h);
#else
  (void)h;
#endif
}

/* Start argv[0] with arguments argv[1..], in cwd (or ours) with env added
 * to our environment (see milang_sys_run). 0 with *id set, or -1 with a
 * static message in *msg. */
static int milang_sys_spawn(char *const *argv, const char *cwd, char *const *env0,
                            size_t shared, int *id, long long *pidout, const char **msg) {
  milang_sys_proc *p = (milang_sys_proc *)calloc(1, sizeof *p);
  /* (memory shared with it: the program finds it in MILANG_SHARED,
   * "HANDLE:SIZE", its descriptor or handle and size in bytes) */
  long long rh = -1; char *rptr = NULL;
  char **envx = NULL; char rvar[80];
  char *const *env = env0;
  if (shared > 0) {
    if (milang_sys_region_new(shared, &rh, &rptr, msg) != 0) { free(p); return -1; }
    snprintf(rvar, sizeof rvar, "MILANG_SHARED=%lld:%llu", rh, (unsigned long long)shared);
    size_t n = 0;
    if (env0) while (env0[n]) n++;
    envx = (char **)calloc(n + 2, sizeof *envx);
    for (size_t i = 0; i < n; i++) envx[i] = env0[i];
    envx[n] = rvar;
    env = envx;
    p->shm = rptr; p->shmlen = shared;
  }
#ifdef _WIN32
  milang_sys_buf cl = {0}, eblk = {0};
  milang_sys_win_cmdline(argv, &cl);
  if (env) milang_sys_win_envblock(env, &eblk);
  SECURITY_ATTRIBUTES sa; sa.nLength = sizeof sa; sa.lpSecurityDescriptor = NULL; sa.bInheritHandle = TRUE;
  HANDLE inR = NULL, inW = NULL, outR = NULL, outW = NULL;
  if (!CreatePipe(&inR, &inW, &sa, 0) || !CreatePipe(&outR, &outW, &sa, 0)) {
    HANDLE hs[4] = { inR, inW, outR, outW };
    for (int i = 0; i < 4; i++) if (hs[i]) CloseHandle(hs[i]);
    free(cl.buf); free(eblk.buf);
    if (rptr) { UnmapViewOfFile(rptr); milang_sys_region_close_handle(rh); }
    free(envx); free(p);
    *msg = "cannot create pipe"; return -1;
  }
  SetHandleInformation(inW, HANDLE_FLAG_INHERIT, 0);
  SetHandleInformation(outR, HANDLE_FLAG_INHERIT, 0);
  STARTUPINFOA si; memset(&si, 0, sizeof si); si.cb = sizeof si;
  si.dwFlags = STARTF_USESTDHANDLES; si.hStdInput = inR; si.hStdOutput = outW;
  si.hStdError = GetStdHandle(STD_ERROR_HANDLE);
  PROCESS_INFORMATION pi; memset(&pi, 0, sizeof pi);
  fflush(stdout); fflush(stderr);
  if (rh != -1) SetHandleInformation((HANDLE)(intptr_t)rh, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT);
  BOOL started = CreateProcessA(NULL, cl.buf, NULL, NULL, TRUE, 0, eblk.buf, cwd, &si, &pi);
  DWORD lasterr = started ? 0 : GetLastError();
  if (rh != -1) milang_sys_region_close_handle(rh);
  CloseHandle(inR); CloseHandle(outW);
  free(cl.buf); free(eblk.buf);
  if (!started) {
    CloseHandle(inW); CloseHandle(outR);
    if (rptr) UnmapViewOfFile(rptr);
    free(envx); free(p);
    *msg = lasterr == ERROR_DIRECTORY ? "cannot change to the working directory"
         : "cannot run the program (not found?)";
    return -1;
  }
  CloseHandle(pi.hThread);
  p->in = inW; p->out = outR; p->proc = pi.hProcess;
  InitializeSRWLock(&p->inmu); InitializeSRWLock(&p->outmu);
  *pidout = (long long)pi.dwProcessId;
#else
  int pin[2], pout[2], pfail[2];
  if (pipe(pin) != 0) { free(p); *msg = "cannot create pipe"; return -1; }
  if (pipe(pout) != 0) { close(pin[0]); close(pin[1]); free(p); *msg = "cannot create pipe"; return -1; }
  if (pipe(pfail) != 0) {
    close(pin[0]); close(pin[1]); close(pout[0]); close(pout[1]); free(p);
    *msg = "cannot create pipe"; return -1;
  }
  /* (our ends are not inherited by this program or any started later: a
   * later one holding this one's input open would keep it from ending) */
  fcntl(pin[1], F_SETFD, FD_CLOEXEC);
  fcntl(pout[0], F_SETFD, FD_CLOEXEC);
  fcntl(pfail[1], F_SETFD, FD_CLOEXEC);
  fcntl(pin[1], F_SETFL, fcntl(pin[1], F_GETFL) | O_NONBLOCK);
  char **cenv = milang_sys_child_env(env);
  fflush(stdout); fflush(stderr);
  pid_t pid = fork();
  if (pid < 0) {
    close(pin[0]); close(pin[1]); close(pout[0]); close(pout[1]);
    close(pfail[0]); close(pfail[1]); free(cenv);
    if (rptr) { munmap(rptr, shared); milang_sys_region_close_handle(rh); }
    free(envx); free(p);
    *msg = "cannot fork"; return -1;
  }
  if (pid == 0) {
    if (rh >= 0) fcntl((int)rh, F_SETFD, 0);
    dup2(pin[0], 0); dup2(pout[1], 1);
    close(pin[0]); close(pin[1]); close(pout[0]); close(pout[1]); close(pfail[0]);
    int code = 0;
    if (cwd && chdir(cwd) != 0) code = 1;
    if (!code && cenv) environ = cenv;
    if (!code) { execvp(argv[0], argv); code = 2; }
    (void)!write(pfail[1], &code, sizeof code);
    _exit(127);
  }
  close(pin[0]); close(pout[1]); close(pfail[1]);
  free(cenv);
  if (rh >= 0) milang_sys_region_close_handle(rh);  /* (the mapping stays) */
  int failcode = 0;
  ssize_t fr;
  while ((fr = read(pfail[0], &failcode, sizeof failcode)) < 0 && errno == EINTR) {}
  close(pfail[0]);
  if (fr == (ssize_t)sizeof failcode) {
    int ws;
    while (waitpid(pid, &ws, 0) < 0 && errno == EINTR) {}
    close(pin[1]); close(pout[0]);
    if (rptr) munmap(rptr, shared);
    free(envx); free(p);
    *msg = failcode == 1 ? "cannot change to the working directory" : "cannot run the program (not found?)";
    return -1;
  }
  p->in = pin[1]; p->out = pout[0]; p->pid = pid;
  pthread_mutex_init(&p->inmu, NULL); pthread_mutex_init(&p->outmu, NULL);
  *pidout = (long long)pid;
#endif
  free(envx);
  MILANG_SYS_TABLE_LOCK();
  if (milang_sys_nprocs == 0) atexit(milang_sys_proc_cleanup);
  milang_sys_procs = (milang_sys_proc **)realloc(milang_sys_procs, (size_t)(milang_sys_nprocs + 1) * sizeof *milang_sys_procs);
  milang_sys_procs[milang_sys_nprocs++] = p;
  *id = milang_sys_nprocs;
  MILANG_SYS_TABLE_UNLOCK();
  return 0;
}

/* The memory shared with a program (spawn's shared): 0 with *ptr and *len
 * set, 1 when it was started without, -1 when there is no such program.
 * (Mapped until our program exits: what it wrote can be read after it ends.) */
static int milang_sys_proc_shared(int id, char **ptr, size_t *len) {
  milang_sys_proc *p = milang_sys_proc_get(id);
  if (!p) return -1;
  if (!p->shm) return 1;
  *ptr = p->shm; *len = p->shmlen; return 0;
}

/* Write data to the program's input, waiting up to timeout seconds (< 0:
 * no limit; 0: only what fits at once). 0 once all is written, 2 on
 * timeout with *written set to what was, -1 with *msg. (Unix: the pipe is
 * non-blocking, so the interpreter's tasks can take turns; on Windows a
 * write waits until it fits.) */
static int milang_sys_proc_write(int id, const char *data, size_t len, double timeout,
                                 size_t *written, const char **msg) {
  milang_sys_proc *p = milang_sys_proc_get(id);
  *written = 0;
  if (!p) { *msg = "no such process"; return -1; }
  int rc = 0;
  MILANG_SYS_PROC_LOCK(p, inmu);
#ifdef _WIN32
  (void)timeout;
  if (!p->in) { *msg = "its input is closed"; rc = -1; }
  size_t done = 0;
  while (rc == 0 && done < len) {
    DWORD w = 0, chunk = len - done > 65536 ? 65536 : (DWORD)(len - done);
    if (!WriteFile(p->in, data + done, chunk, &w, NULL)) { *msg = "it is no longer reading its input"; rc = -1; }
    done += w;
  }
#else
  if (p->in < 0) { *msg = "its input is closed"; rc = -1; }
  double deadline = timeout < 0 ? -1 : milang_sys_time_monotonic() + timeout;
  /* writing to a program that exited must not kill us with SIGPIPE */
  struct sigaction ign, old;
  memset(&ign, 0, sizeof ign); ign.sa_handler = SIG_IGN; sigemptyset(&ign.sa_mask);
  sigaction(SIGPIPE, &ign, &old);
  size_t done = 0;
  while (rc == 0 && done < len) {
    ssize_t w = write(p->in, data + done, len - done);
    if (w > 0) { done += (size_t)w; continue; }
    if (w < 0 && errno == EINTR) continue;
    if (w < 0 && errno != EAGAIN && errno != EWOULDBLOCK) { *msg = "it is no longer reading its input"; rc = -1; break; }
    /* (full: wait for room, up to the deadline) */
    int ms = -1;
    if (deadline >= 0) {
      double left = deadline - milang_sys_time_monotonic();
      if (left <= 0) { rc = 2; break; }
      ms = (int)(left * 1000.0) + 1;
    }
    struct pollfd fd; fd.fd = p->in; fd.events = POLLOUT; fd.revents = 0;
    if (poll(&fd, 1, ms) == 0) { rc = 2; break; }
  }
  sigaction(SIGPIPE, &old, NULL);
#endif
  *written = done;
  MILANG_SYS_PROC_UNLOCK(p, inmu);
  return rc;
}

static void milang_sys_proc_close_input_locked(milang_sys_proc *p) {
#ifdef _WIN32
  if (p->in) { CloseHandle(p->in); p->in = NULL; }
#else
  if (p->in >= 0) { close(p->in); p->in = -1; }
#endif
}

/* Read more output into the buffer, waiting until the deadline (a
 * monotonic time; < 0: none). 1: read some, 0: end of output, 2: timeout */
static int milang_sys_proc_fill(milang_sys_proc *p, double deadline) {
  if (p->eof) return 0;
  char tmp[65536];
#ifdef _WIN32
  for (;;) {
    DWORD avail = 0;
    if (!PeekNamedPipe(p->out, NULL, 0, NULL, &avail, NULL)) { p->eof = 1; return 0; }
    if (avail > 0 || deadline < 0) {
      DWORD r = 0, want = avail > 0 && avail < sizeof tmp ? avail : (DWORD)sizeof tmp;
      if (!ReadFile(p->out, tmp, want, &r, NULL) || r == 0) { p->eof = 1; return 0; }
      milang_sys_buf b = { p->buf, p->len + p->start, p->cap };
      milang_sys_buf_add(&b, tmp, r);
      p->buf = b.buf; p->cap = b.cap; p->len = b.len - p->start;
      return 1;
    }
    if (milang_sys_time_monotonic() >= deadline) return 2;
    Sleep(2);
  }
#else
  for (;;) {
    int ms = -1;
    if (deadline >= 0) {
      double left = deadline - milang_sys_time_monotonic();
      ms = left <= 0 ? 0 : (int)(left * 1000.0) + 1;
    }
    struct pollfd fd; fd.fd = p->out; fd.events = POLLIN; fd.revents = 0;
    int pr = poll(&fd, 1, ms);
    if (pr < 0) { if (errno == EINTR) continue; p->eof = 1; return 0; }
    if (pr == 0) return 2;
    ssize_t r = read(p->out, tmp, sizeof tmp);
    if (r < 0 && (errno == EINTR || errno == EAGAIN)) continue;
    if (r <= 0) { p->eof = 1; return 0; }
    milang_sys_buf b = { p->buf, p->len + p->start, p->cap };
    milang_sys_buf_add(&b, tmp, (size_t)r);
    p->buf = b.buf; p->cap = b.cap; p->len = b.len - p->start;
    return 1;
  }
#endif
}

/* Take output: a line (line != 0: up to a newline, which is dropped, as is a
 * \r before it; the rest at the end of output), or what is there, up to max
 * bytes, once there is some. Waits up to timeout seconds (< 0: no limit).
 * 1 with *out (malloc'd) and *outlen, 0 at the end of output, 2 on timeout,
 * -1 when there is no such process. */
static int milang_sys_proc_read(int id, int line, size_t max, double timeout,
                                char **out, size_t *outlen) {
  milang_sys_proc *p = milang_sys_proc_get(id);
  if (!p) return -1;
  double deadline = timeout < 0 ? -1 : milang_sys_time_monotonic() + timeout;
  int rc;
  MILANG_SYS_PROC_LOCK(p, outmu);
  size_t scanned = 0;
  for (;;) {
    char *s = p->buf ? p->buf + p->start : NULL;
    size_t take = 0, drop = 0;
    if (line) {
      char *nl = p->len > scanned ? memchr(s + scanned, '\n', p->len - scanned) : NULL;
      if (nl) { take = (size_t)(nl - s); drop = 1; }
      else if (p->eof && p->len > 0) take = p->len;
      else scanned = p->len;
    } else if (p->len > 0) take = p->len < max ? p->len : max;
    if (take > 0 || drop > 0) {
      size_t n = take;
      if (line && drop && n > 0 && s[n - 1] == '\r') n--;
      *out = (char *)malloc(n + 1);
      memcpy(*out, s, n); (*out)[n] = 0; *outlen = n;
      p->start += take + drop; p->len -= take + drop;
      if (p->len == 0) p->start = 0;
      rc = 1; break;
    }
    if (p->eof) { rc = 0; break; }
    int f = milang_sys_proc_fill(p, deadline);
    if (f == 2) { rc = 2; break; }
  }
  MILANG_SYS_PROC_UNLOCK(p, outmu);
  return rc;
}

/* Close the program's input (it sees the end of its input). */
static int milang_sys_proc_close_input(int id) {
  milang_sys_proc *p = milang_sys_proc_get(id);
  if (!p) return -1;
  MILANG_SYS_PROC_LOCK(p, inmu);
  milang_sys_proc_close_input_locked(p);
  MILANG_SYS_PROC_UNLOCK(p, inmu);
  return 0;
}

/* Close its input and wait for it to exit, up to timeout seconds (< 0: no
 * limit), keeping what it writes meanwhile for later reads. 1 with *status
 * (its exit code; 128 + n when killed by signal n), 2 on timeout, -1 when
 * there is no such process. */
static int milang_sys_proc_wait(int id, double timeout, int *status) {
  milang_sys_proc *p = milang_sys_proc_get(id);
  if (!p) return -1;
  double deadline = timeout < 0 ? -1 : milang_sys_time_monotonic() + timeout;
  int rc;
  MILANG_SYS_PROC_LOCK(p, inmu);
  milang_sys_proc_close_input_locked(p);
  MILANG_SYS_PROC_UNLOCK(p, inmu);
  MILANG_SYS_PROC_LOCK(p, outmu);
  for (;;) {
    if (milang_sys_proc_poll_exit(p)) { *status = p->status; rc = 1; break; }
    double now = milang_sys_time_monotonic();
    if (!p->eof) {
      /* (reading what it writes, so it cannot block on a full pipe) */
      double step = now + 0.05;
      if (milang_sys_proc_fill(p, deadline >= 0 && deadline < step ? deadline : step) == 1) continue;
    } else if (deadline < 0 || now < deadline) {
      milang_sys_sleep(0.005);
    }
    if (deadline >= 0 && milang_sys_time_monotonic() >= deadline) {
      if (milang_sys_proc_poll_exit(p)) { *status = p->status; rc = 1; } else rc = 2;
      break;
    }
  }
  MILANG_SYS_PROC_UNLOCK(p, outmu);
  return rc;
}

/* Ask the program to stop (SIGTERM; on Windows, terminate it). */
static int milang_sys_proc_kill(int id) {
  milang_sys_proc *p = milang_sys_proc_get(id);
  if (!p) return -1;
  /* (without its lock: a read in another task may be holding it) */
  if (p->exited) return 0;
#ifdef _WIN32
  TerminateProcess(p->proc, 1);
#else
  kill(p->pid, SIGTERM);
#endif
  return 0;
}

/* At exit: stop every program still running. */
static void milang_sys_proc_cleanup(void) {
  int n = milang_sys_nprocs;
  for (int i = 0; i < n; i++) {
    milang_sys_proc *p = milang_sys_procs[i];
    if (p->exited || milang_sys_proc_poll_exit(p)) continue;
    milang_sys_proc_close_input_locked(p);
#ifdef _WIN32
    TerminateProcess(p->proc, 1);
    WaitForSingleObject(p->proc, 1000);
#else
    kill(p->pid, SIGTERM);
    double until = milang_sys_time_monotonic() + 1.0;
    while (!milang_sys_proc_poll_exit(p) && milang_sys_time_monotonic() < until) milang_sys_sleep(0.005);
    if (!p->exited) {
      kill(p->pid, SIGKILL);
      int ws;
      while (waitpid(p->pid, &ws, 0) < 0 && errno == EINTR) {}
      p->exited = 1;
    }
#endif
  }
}
