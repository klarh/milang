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
#include <poll.h>
#include <signal.h>
#include <sys/wait.h>
extern char **environ;
#endif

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

/* kind: 1 = regular file, 2 = directory, 3 = other. 0 on success. */
static int milang_sys_stat(const char *path, int64_t *size, int *kind, double *mtime) {
#ifdef _WIN32
  /* stat() describes a symbolic link itself: open what it points to */
  DWORD attrs = GetFileAttributesA(path);
  if (attrs != INVALID_FILE_ATTRIBUTES && (attrs & FILE_ATTRIBUTE_REPARSE_POINT)) {
    HANDLE h = CreateFileA(path, 0, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                           NULL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
    if (h == INVALID_HANDLE_VALUE) return -1;
    BY_HANDLE_FILE_INFORMATION fi;
    BOOL ok = GetFileInformationByHandle(h, &fi);
    CloseHandle(h);
    if (!ok) return -1;
    *size = (int64_t)(((uint64_t)fi.nFileSizeHigh << 32) | fi.nFileSizeLow);
    *kind = (fi.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) ? 2 : 1;
    uint64_t t = ((uint64_t)fi.ftLastWriteTime.dwHighDateTime << 32) | fi.ftLastWriteTime.dwLowDateTime;
    *mtime = (double)((t - 116444736000000000ULL) / 10000000ULL);
    return 0;
  }
#endif
  struct stat st;
  if (stat(path, &st) != 0) return -1;
  *size = (int64_t)st.st_size;
  *kind = (st.st_mode & S_IFMT) == S_IFDIR ? 2 : (st.st_mode & S_IFMT) == S_IFREG ? 1 : 3;
  *mtime = (double)st.st_mtime;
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
  if (n < 0 || n >= cap - 1) return -1;
  buf[n] = 0;
  return (int)n;
#endif
}

static int milang_sys_mkdir1(const char *path) {
#ifdef _WIN32
  return _mkdir(path);
#else
  return mkdir(path, 0777);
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
static char **milang_sys_list_dir(const char *path, int *count) {
  int n = 0, cap = 16;
  char **names = (char **)malloc(cap * sizeof(char *));
  if (!names) return NULL;
#ifdef _WIN32
  size_t plen = strlen(path);
  char *pat = (char *)malloc(plen + 3);
  memcpy(pat, path, plen);
  memcpy(pat + plen, "\\*", 3);
  WIN32_FIND_DATAA fd;
  HANDLE h = FindFirstFileA(pat, &fd);
  free(pat);
  if (h == INVALID_HANDLE_VALUE) { free(names); return NULL; }
  do {
    const char *nm = fd.cFileName;
#else
  DIR *d = opendir(path);
  if (!d) { free(names); return NULL; }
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
static int milang_sys_run(char *const *argv, const char *cwd, char *const *env,
                          const char *in, size_t inlen,
                          char **out, size_t *outlen, char **err, size_t *errlen,
                          int *status, const char **msg) {
  *out = NULL; *err = NULL; *outlen = 0; *errlen = 0; *status = -1;
#ifdef _WIN32
  /* the command line, each argument quoted as the C runtime parses it */
  milang_sys_buf cl = {0};
  for (char *const *a = argv; *a; a++) {
    const char *p = *a;
    if (a != argv) milang_sys_buf_add(&cl, " ", 1);
    /* (quoted too: wildcards, which MSYS programs would expand) */
    if (*p && !strpbrk(p, " \t\n\v\"*?[]{}'")) { milang_sys_buf_add(&cl, p, strlen(p)); continue; }
    milang_sys_buf_add(&cl, "\"", 1);
    for (;;) {
      size_t bs = 0;
      while (*p == '\\') { p++; bs++; }
      if (!*p) { for (size_t i = 0; i < bs * 2; i++) milang_sys_buf_add(&cl, "\\", 1); break; }
      if (*p == '"') { for (size_t i = 0; i < bs * 2 + 1; i++) milang_sys_buf_add(&cl, "\\", 1); }
      else { for (size_t i = 0; i < bs; i++) milang_sys_buf_add(&cl, "\\", 1); }
      milang_sys_buf_add(&cl, p, 1); p++;
    }
    milang_sys_buf_add(&cl, "\"", 1);
  }
  /* the environment block: the inherited one with env's names replaced */
  milang_sys_buf eblk = {0};
  if (env) {
    size_t nx = 0;
    while (env[nx]) nx++;
    char *cur = GetEnvironmentStringsA();
    for (char *e = cur; e && *e; e += strlen(e) + 1) {
      const char *eq = strchr(e + 1, '=');   /* (names like "=C:" start with '=') */
      size_t nl = eq ? (size_t)(eq - e) : strlen(e);
      int replaced = 0;
      for (size_t j = 0; j < nx && !replaced; j++)
        replaced = _strnicmp(env[j], e, nl) == 0 && env[j][nl] == '=';
      if (!replaced) milang_sys_buf_add(&eblk, e, strlen(e) + 1);
    }
    if (cur) FreeEnvironmentStringsA(cur);
    for (size_t j = 0; j < nx; j++) milang_sys_buf_add(&eblk, env[j], strlen(env[j]) + 1);
    milang_sys_buf_add(&eblk, "", 1);   /* (the block ends with an empty string) */
  }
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
  char **cenv = NULL;
  if (env) {
    size_t ne = 0, nx = 0;
    while (environ[ne]) ne++;
    while (env[nx]) nx++;
    cenv = (char **)malloc((ne + nx + 1) * sizeof(char *));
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
  }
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
