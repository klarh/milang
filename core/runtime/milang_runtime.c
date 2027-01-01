#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <inttypes.h>
#include <stdarg.h>
#include <ctype.h>
#include <math.h>
#ifndef _WIN32
#include <sys/wait.h>
#endif
// @MILANG_SYS@ (CFFI.hs splices runtime/milang_sys.c here)

// ── Safe allocation wrappers (abort on OOM) ──
static void *mi_safe_malloc(size_t size) {
  void *p = malloc(size);
  if (!p) { fprintf(stderr, "milang: out of memory (malloc %zu bytes)\n", size); abort(); }
  return p;
}
static void *mi_safe_calloc(size_t n, size_t size) {
  void *p = calloc(n, size);
  if (!p) { fprintf(stderr, "milang: out of memory (calloc %zu*%zu bytes)\n", n, size); abort(); }
  return p;
}
static void *mi_safe_realloc(void *ptr, size_t size) {
  void *p = realloc(ptr, size);
  if (!p) { fprintf(stderr, "milang: out of memory (realloc %zu bytes)\n", size); abort(); }
  return p;
}

// ── Threads ──
// Threads use pthreads: on Windows, MinGW's winpthreads (gcc -pthread).
#if !defined(MI_NO_THREADS) && (!defined(_WIN32) || defined(__MINGW32__))
#define MI_THREADS 1
#endif
// Each thread evaluates in a heap of its own: the arena, the GC's roots and
// the lists of closure environments and managed pointers are per thread
// (MI_TLS). `par` runs its two halves in fresh heaps (one on a worker
// thread), which the heap that called it adopts when both are done; so a
// collection only ever moves or rewrites memory of its own heap, and the
// heaps below it stay unchanged while they wait (see mi_builtin_par).
#if defined(_MSC_VER)
#define MI_TLS __declspec(thread)
#else
#define MI_TLS __thread
#endif
// The heap that allocates now (closure environments and managed pointers
// record it: a collection leaves other heaps' ones alone), and whether it
// is the program's main heap, the only one whose collections move the
// top-level values.
// Set by an unboxed integer worker that cannot finish (see NativeCodegen)
MI_SHARED MI_TLS int mi_int_fail MI_INIT(0);
MI_SHARED MI_TLS int mi_heap_id MI_INIT(1);
MI_SHARED MI_TLS int mi_heap_is_main MI_INIT(1);
MI_SHARED int mi_heap_next_id MI_INIT(1);
// Inside a `par` half: the world's effects are refused there.
MI_SHARED MI_TLS int mi_par_depth MI_INIT(0);
#define MI_NO_PAR(what) do { if (mi_par_depth) mi_errorf(NULL, \
  "%s: effects are not allowed inside par (both halves must be pure)", what); } while (0)

// ── Arena allocator ──
#define MI_ARENA_BLOCK_SIZE (1024 * 1024)
// The first collection comes after 8 MiB has been allocated; each later one
// after the larger of that and (MI_GC_GROWTH - 1) times what the last full
// one kept (a small tool stays small, and one with much live data still
// collects seldom; see mi_old_first)
#ifndef MI_ARENA_GC_THRESHOLD
#define MI_ARENA_GC_THRESHOLD (8 * 1024 * 1024)
#endif
// (a half of par collects sooner: many run at once, and their collections
// leave the waiting heaps' data alone, so they are cheap)
#ifndef MI_PAR_GC_THRESHOLD
#define MI_PAR_GC_THRESHOLD (8 * 1024 * 1024)
#endif
typedef struct MiArenaBlock { char *data; size_t used; size_t cap; struct MiArenaBlock *next; } MiArenaBlock;
typedef struct { MiArenaBlock *head; } MiArena;
MI_SHARED MI_TLS MiArena mi_arena MI_INIT({0});
MI_SHARED MI_TLS size_t mi_arena_total MI_INIT(0);
MI_SHARED MI_TLS size_t mi_arena_gc_next MI_INIT(MI_ARENA_GC_THRESHOLD);
MI_SHARED MI_TLS int mi_arena_gc_running MI_INIT(0);
// Generations. A collection copies what is reached in the young part of
// the heap to blocks that become old, and leaves the old part where it is
// (as it does a waiting heap's): old data cannot point to young data, as
// values do not change once made, but for a closure's environment, which
// may be filled in after it is made and is looked through at every
// collection. When the old part has grown to MI_GC_GROWTH times what the
// last full collection kept, a collection copies both.
// The heap's blocks, closure environments and managed pointers are each
// one list, young first: these are where the old ones start (NULL: none)
MI_SHARED MI_TLS MiArenaBlock *mi_old_first MI_INIT(NULL);
MI_SHARED MI_TLS size_t mi_old_total MI_INIT(0);
MI_SHARED MI_TLS size_t mi_old_next MI_INIT(0);
// MILANG_GC_GENERATIONS=0: every collection copies all of the heap
MI_SHARED int mi_gc_generations MI_INIT(1);
// MILANG_GC_STRESS=n: collect after every n bytes allocated (for testing
// that every live value is reachable from a root)
MI_SHARED size_t mi_gc_stress MI_INIT(0);
// MILANG_GC_STATS: report each collection on stderr
MI_SHARED int mi_gc_stats MI_INIT(0);
// MILANG_GC_GROWTH=n: the next collection comes when the heap is n times
// what the last one kept (at least 2). A collection copies what is live,
// so between collections a program allocates (n - 1) times its live data
// for each copy of it: at 2, a program with much live data copied a byte
// for each byte it allocated. 4 made allocation-heavy programs (parsing
// JSON, msgpack, CSV) a quarter faster, in twice the memory.
#ifndef MI_GC_GROWTH
#define MI_GC_GROWTH 4
#endif
MI_SHARED size_t mi_gc_growth MI_INIT(MI_GC_GROWTH);
#if defined(__GNUC__) || defined(__clang__)
__attribute__((constructor)) static void mi_gc_stress_init(void) {
  mi_gc_stats = getenv("MILANG_GC_STATS") != NULL;
  const char *g = getenv("MILANG_GC_GROWTH");
  if (g && *g) {
    size_t n = (size_t)strtoull(g, NULL, 10);
    mi_gc_growth = n < 2 ? 2 : n;
  }
  const char *gen = getenv("MILANG_GC_GENERATIONS");
  if (gen && *gen == '0') mi_gc_generations = 0;
  const char *s = getenv("MILANG_GC_STRESS");
  if (s && *s) {
    mi_gc_stress = (size_t)strtoull(s, NULL, 10);
    if (mi_gc_stress == 0) mi_gc_stress = 1;
    mi_arena_gc_next = mi_gc_stress;
  }
}
#endif

static void *mi_alloc_raw(size_t size);
static void *mi_alloc(size_t size) {
  void *p = mi_alloc_raw(size);
  memset(p, 0, (size + 7) & ~7);
  return p;
}
// Arena memory the caller fills in completely
// Freed blocks of the usual size wait here to be used again, by any
// thread: a fresh one from malloc is often freshly mapped memory (glibc
// maps blocks this large itself, except on the main thread once it has
// freed some), which is slow to fill
#define MI_BLOCK_POOL_MAX 64
#if defined(__GNUC__) || defined(__clang__)
MI_SHARED MiArenaBlock *mi_block_pool MI_INIT(NULL);
MI_SHARED int mi_block_pool_n MI_INIT(0);
MI_SHARED int mi_block_pool_lock MI_INIT(0);
static void mi_block_pool_acquire(void) {
  while (__atomic_exchange_n(&mi_block_pool_lock, 1, __ATOMIC_ACQUIRE)) {}
}
static void mi_block_pool_release(void) { __atomic_store_n(&mi_block_pool_lock, 0, __ATOMIC_RELEASE); }
static MiArenaBlock *mi_block_get(void) {
  MiArenaBlock *b = NULL;
  if (__atomic_load_n(&mi_block_pool_n, __ATOMIC_RELAXED)) {
    mi_block_pool_acquire();
    b = mi_block_pool;
    if (b) { mi_block_pool = b->next; __atomic_sub_fetch(&mi_block_pool_n, 1, __ATOMIC_RELAXED); }
    mi_block_pool_release();
  }
  return b ? b : (MiArenaBlock*)mi_safe_malloc(sizeof(MiArenaBlock) + MI_ARENA_BLOCK_SIZE);
}
static void mi_block_free(MiArenaBlock *b) {
  if (b->cap == MI_ARENA_BLOCK_SIZE && __atomic_load_n(&mi_block_pool_n, __ATOMIC_RELAXED) < MI_BLOCK_POOL_MAX) {
    mi_block_pool_acquire();
    if (__atomic_load_n(&mi_block_pool_n, __ATOMIC_RELAXED) < MI_BLOCK_POOL_MAX) {
      b->next = mi_block_pool; mi_block_pool = b; b = NULL;
      __atomic_add_fetch(&mi_block_pool_n, 1, __ATOMIC_RELAXED);
    }
    mi_block_pool_release();
  }
  free(b);
}
#else
static MiArenaBlock *mi_block_get(void) { return (MiArenaBlock*)mi_safe_malloc(sizeof(MiArenaBlock) + MI_ARENA_BLOCK_SIZE); }
static void mi_block_free(MiArenaBlock *b) { free(b); }
#endif

// Set while a message is copied (see mi_chan_send): its heap starts with a
// small block, doubling as it fills, since most messages are small
MI_SHARED MI_TLS int mi_arena_small MI_INIT(0);

static void *mi_alloc_raw(size_t size) {
  size = (size + 7) & ~7;
  MiArenaBlock *b = mi_arena.head;
  if (!b || b->used + size > b->cap) {
    size_t cap = MI_ARENA_BLOCK_SIZE;
    if (mi_arena_small) {
      cap = b ? b->cap * 2 : 256;
      if (cap > MI_ARENA_BLOCK_SIZE) cap = MI_ARENA_BLOCK_SIZE;
    }
    if (size > cap) cap = size;
    b = cap == MI_ARENA_BLOCK_SIZE ? mi_block_get()
        : (MiArenaBlock*)mi_safe_malloc(sizeof(MiArenaBlock) + cap);
    b->data = (char*)(b + 1); b->used = 0; b->cap = cap;
    b->next = mi_arena.head; mi_arena.head = b;
  }
  void *p = b->data + b->used; b->used += size;
  mi_arena_total += size;
  return p;
}

// The heaps waiting for the current one (it is a half of `par`): their
// blocks do not change until it is done, so its collections leave data in
// them where it is (see mi_val_to_arena)
typedef struct MiFrozen { MiArenaBlock *blocks; struct MiFrozen *up; } MiFrozen;
MI_SHARED MI_TLS MiFrozen *mi_frozen MI_INIT(NULL);

// ── Arena mark/reset for TCO loops ──
typedef struct { MiArenaBlock *block; size_t used; } MiArenaMark;

static MiArenaMark mi_arena_mark(void) {
  MiArenaMark m; m.block = mi_arena.head; m.used = m.block ? m.block->used : 0; return m;
}

static void mi_arena_reset(MiArenaMark m) {
  // Free blocks allocated after the mark
  while (mi_arena.head && mi_arena.head != m.block) {
    MiArenaBlock *b = mi_arena.head; mi_arena.head = b->next; mi_block_free(b);
  }
  if (m.block) m.block->used = m.used;
}

// ── Forward declarations ──
typedef struct MiVal MiVal;

// ── MiVal: runtime values ──
typedef enum { MI_INT, MI_FLOAT, MI_FLOAT32, MI_STRING, MI_RECORD, MI_THUNK, MI_NATIVE, MI_POINTER, MI_MANAGED, MI_SIZED_INT, MI_TAILCALL,
  // (only during a collection: an old fields array already copied; see mi_val_to_arena)
  MI_FORWARD } MiType;

struct MiVal {
  MiType type;
  union {
    int64_t i;
    double f;
    float f32;
    struct { char *data; int len; } str;
    // fixed_names: names is a static array (shared, never copied or freed)
    struct { const char *tag; const char **names; MiVal *fields; int nfields; int fixed_names; } rec;
    // MI_NATIVE: a function; MI_THUNK: a lazy value, computed by calling
    // fn (with any argument) each time it is forced
    struct { MiVal (*fn)(MiVal, void*); void *env; int env_nfields; } native;
    void *ptr;
    // MI_POINTER: the pointer (the same as ptr) and the C type it points
    // to when the header named one (NULL: unknown, e.g. void *)
    struct { void *p; const char *ctype; } cp;
    struct { union { int64_t i; struct MiBignum *big; }; int width; int is_signed; int is_big; } sized;
  } as;
};

// ── MiGcManaged: GC-tracked pointer with finalizer ──
// The finalizer (a C function, or a milang function given the pointer) runs
// exactly once: when the arena GC finds the value unreachable, or when the
// program exits normally (mi_finalize_all), whichever comes first.
typedef struct MiGcManaged {
  void *ptr;
  void (*c_finalizer)(void*);
  MiVal native_fn;
  int gc_mark;        // GC epoch in which it was last reached
  int finalized;
  int owner;          // the heap it belongs to (mi_heap_id)
  const char *ctype;  // the pointer's C type, as for MI_POINTER
  struct MiGcManaged *gc_next;
} MiGcManaged;
MI_SHARED MI_TLS MiGcManaged *mi_gc_managed_list MI_INIT(NULL);
MI_SHARED MI_TLS MiGcManaged *mi_managed_old MI_INIT(NULL);  // (see mi_old_first)

// ── MiBignum: arbitrary-precision integer ──
typedef struct MiBignum {
  uint32_t *digits;  // base-2^32 digits, little-endian
  int len;           // number of digits
  int cap;           // allocated capacity
  int sign;          // 0 = non-negative, 1 = negative
} MiBignum;

static MiBignum *mi_bn_alloc(int cap) {
  MiBignum *b = (MiBignum*)mi_alloc(sizeof(MiBignum));
  b->digits = (uint32_t*)mi_alloc(cap * sizeof(uint32_t));
  memset(b->digits, 0, cap * sizeof(uint32_t));
  b->len = 0; b->cap = cap; b->sign = 0; return b;
}

static void mi_bn_ensure(MiBignum *b, int cap) {
  if (b->cap >= cap) return;
  int nc = b->cap * 2; if (nc < cap) nc = cap;
  uint32_t *nd = (uint32_t*)mi_alloc(nc * sizeof(uint32_t));
  memcpy(nd, b->digits, b->len * sizeof(uint32_t));
  memset(nd + b->len, 0, (nc - b->len) * sizeof(uint32_t));
  b->digits = nd; b->cap = nc;
}

static void mi_bn_trim(MiBignum *b) {
  while (b->len > 0 && b->digits[b->len - 1] == 0) b->len--;
  if (b->len == 0) b->sign = 0;
}

static MiBignum *mi_bn_from_i64(int64_t v) {
  MiBignum *b = mi_bn_alloc(2);
  uint64_t uv;
  if (v < 0) { b->sign = 1; uv = (v == INT64_MIN) ? ((uint64_t)INT64_MAX + 1) : (uint64_t)(-v); }
  else { b->sign = 0; uv = (uint64_t)v; }
  b->digits[0] = (uint32_t)(uv & 0xFFFFFFFFu);
  b->digits[1] = (uint32_t)(uv >> 32);
  b->len = 2; mi_bn_trim(b); return b;
}

static int mi_bn_is_zero(MiBignum *b) { return b->len == 0; }

static int mi_bn_fits_i64(MiBignum *b) {
  if (b->len == 0) return 1;
  if (b->len == 1) return 1;
  if (b->len == 2) {
    uint64_t uv = ((uint64_t)b->digits[1] << 32) | b->digits[0];
    if (b->sign) return uv <= ((uint64_t)INT64_MAX + 1);
    else return uv <= (uint64_t)INT64_MAX;
  }
  return 0;
}

static int64_t mi_bn_to_i64(MiBignum *b) {
  if (b->len == 0) return 0;
  uint64_t uv = b->digits[0];
  if (b->len >= 2) uv |= ((uint64_t)b->digits[1] << 32);
  if (b->sign) return -(int64_t)uv;
  return (int64_t)uv;
}

// compare magnitudes: -1, 0, 1
static int mi_bn_cmp_mag(MiBignum *a, MiBignum *b) {
  if (a->len != b->len) return (a->len > b->len) ? 1 : -1;
  for (int i = a->len - 1; i >= 0; i--) {
    if (a->digits[i] != b->digits[i]) return (a->digits[i] > b->digits[i]) ? 1 : -1;
  }
  return 0;
}

// signed compare
static int mi_bn_cmp(MiBignum *a, MiBignum *b) {
  if (mi_bn_is_zero(a) && mi_bn_is_zero(b)) return 0;
  if (a->sign != b->sign) return a->sign ? -1 : 1;
  int mc = mi_bn_cmp_mag(a, b);
  return a->sign ? -mc : mc;
}

// add magnitudes into result
static MiBignum *mi_bn_add_mag(MiBignum *a, MiBignum *b) {
  int n = (a->len > b->len ? a->len : b->len) + 1;
  MiBignum *r = mi_bn_alloc(n);
  uint64_t carry = 0;
  for (int i = 0; i < n; i++) {
    uint64_t s = carry;
    if (i < a->len) s += a->digits[i];
    if (i < b->len) s += b->digits[i];
    r->digits[i] = (uint32_t)(s & 0xFFFFFFFFu);
    carry = s >> 32;
  }
  r->len = n; mi_bn_trim(r); return r;
}

// subtract magnitudes (assumes |a| >= |b|)
static MiBignum *mi_bn_sub_mag(MiBignum *a, MiBignum *b) {
  MiBignum *r = mi_bn_alloc(a->len);
  int64_t borrow = 0;
  for (int i = 0; i < a->len; i++) {
    int64_t s = (int64_t)a->digits[i] - borrow;
    if (i < b->len) s -= (int64_t)b->digits[i];
    if (s < 0) { s += (int64_t)1 << 32; borrow = 1; } else { borrow = 0; }
    r->digits[i] = (uint32_t)s;
  }
  r->len = a->len; mi_bn_trim(r); return r;
}

static MiBignum *mi_bn_add(MiBignum *a, MiBignum *b) {
  if (a->sign == b->sign) {
    MiBignum *r = mi_bn_add_mag(a, b); r->sign = a->sign; return r;
  }
  int c = mi_bn_cmp_mag(a, b);
  if (c == 0) return mi_bn_alloc(1);
  if (c > 0) { MiBignum *r = mi_bn_sub_mag(a, b); r->sign = a->sign; return r; }
  MiBignum *r = mi_bn_sub_mag(b, a); r->sign = b->sign; return r;
}

static MiBignum *mi_bn_sub(MiBignum *a, MiBignum *b) {
  MiBignum tmp = *b; tmp.sign = !b->sign;
  return mi_bn_add(a, &tmp);
}

static MiBignum *mi_bn_mul(MiBignum *a, MiBignum *b) {
  if (mi_bn_is_zero(a) || mi_bn_is_zero(b)) return mi_bn_alloc(1);
  int n = a->len + b->len;
  MiBignum *r = mi_bn_alloc(n);
  for (int i = 0; i < a->len; i++) {
    uint64_t carry = 0;
    for (int j = 0; j < b->len; j++) {
      uint64_t prod = (uint64_t)a->digits[i] * b->digits[j] + r->digits[i+j] + carry;
      r->digits[i+j] = (uint32_t)(prod & 0xFFFFFFFFu);
      carry = prod >> 32;
    }
    r->digits[i + b->len] += (uint32_t)carry;
  }
  r->len = n; r->sign = (a->sign != b->sign) ? 1 : 0;
  mi_bn_trim(r); return r;
}

// divmod: returns quotient, stores remainder in *rem
static MiBignum *mi_bn_divmod(MiBignum *a, MiBignum *b, MiBignum **rem) {
  if (mi_bn_is_zero(b)) { fprintf(stderr, "Division by zero\n"); exit(1); }
  if (mi_bn_cmp_mag(a, b) < 0) {
    if (rem) { MiBignum *r = mi_bn_alloc(a->len); memcpy(r->digits, a->digits, a->len*sizeof(uint32_t)); r->len = a->len; r->sign = a->sign; *rem = r; }
    return mi_bn_alloc(1);
  }
  // single-digit divisor fast path
  if (b->len == 1) {
    uint32_t d = b->digits[0];
    MiBignum *q = mi_bn_alloc(a->len);
    uint64_t carry = 0;
    for (int i = a->len - 1; i >= 0; i--) {
      uint64_t cur = (carry << 32) | a->digits[i];
      q->digits[i] = (uint32_t)(cur / d);
      carry = cur % d;
    }
    q->len = a->len; q->sign = (a->sign != b->sign) ? 1 : 0; mi_bn_trim(q);
    if (rem) { MiBignum *r = mi_bn_from_i64((int64_t)carry); r->sign = a->sign; mi_bn_trim(r); *rem = r; }
    return q;
  }
  // multi-digit: binary long division
  int total_bits = a->len * 32;
  MiBignum *q = mi_bn_alloc(a->len);
  MiBignum *r = mi_bn_alloc(a->len + 1);
  r->len = 0;
  for (int i = total_bits - 1; i >= 0; i--) {
    // r = r << 1
    mi_bn_ensure(r, r->len + 1);
    uint32_t carry = 0;
    for (int j = 0; j < r->len; j++) {
      uint32_t nc = r->digits[j] >> 31;
      r->digits[j] = (r->digits[j] << 1) | carry; carry = nc;
    }
    if (carry) { r->digits[r->len] = carry; r->len++; }
    // set bit 0 of r from bit i of a
    int wi = i / 32, bi = i % 32;
    if (wi < a->len && (a->digits[wi] >> bi) & 1) {
      if (r->len == 0) { r->digits[0] = 1; r->len = 1; }
      else r->digits[0] |= 1;
    }
    mi_bn_trim(r);
    if (mi_bn_cmp_mag(r, b) >= 0) {
      MiBignum *nr = mi_bn_sub_mag(r, b);
      *r = *nr;
      int qw = i / 32, qb = i % 32;
      mi_bn_ensure(q, qw + 1);
      q->digits[qw] |= ((uint32_t)1 << qb);
      if (qw + 1 > q->len) q->len = qw + 1;
    }
  }
  q->sign = (a->sign != b->sign) ? 1 : 0; mi_bn_trim(q);
  if (rem) { r->sign = a->sign; mi_bn_trim(r); *rem = r; }
  return q;
}

static MiBignum *mi_bn_div(MiBignum *a, MiBignum *b) { return mi_bn_divmod(a, b, NULL); }

static MiBignum *mi_bn_mod(MiBignum *a, MiBignum *b) {
  MiBignum *rem; mi_bn_divmod(a, b, &rem); return rem;
}

static MiBignum *mi_bn_neg(MiBignum *a) {
  MiBignum *r = mi_bn_alloc(a->len);
  memcpy(r->digits, a->digits, a->len * sizeof(uint32_t));
  r->len = a->len; r->sign = mi_bn_is_zero(a) ? 0 : !a->sign; return r;
}

// Correctly rounded (via the exact decimal text and strtod), so the
// conversion agrees with the compiler's.
static int mi_bn_tostr(MiBignum *b, char *buf, int buflen);
static double mi_bn_to_double(MiBignum *b) {
  int n = b->len * 10 + 16;
  char *buf = mi_safe_malloc(n);
  mi_bn_tostr(b, buf, n);
  double r = strtod(buf, NULL);
  free(buf);
  return r;
}

static int mi_bn_tostr(MiBignum *b, char *buf, int buflen) {
  if (mi_bn_is_zero(b)) { buf[0] = '0'; buf[1] = '\0'; return 1; }
  MiBignum *tmp = mi_bn_alloc(b->len);
  memcpy(tmp->digits, b->digits, b->len * sizeof(uint32_t));
  tmp->len = b->len; tmp->sign = 0;
  int rbufcap = b->len * 10 + 16;
  char *rbuf = (char*)mi_alloc(rbufcap); int rlen = 0;
  MiBignum *ten = mi_bn_from_i64(10);
  while (!mi_bn_is_zero(tmp)) {
    MiBignum *rem; MiBignum *q = mi_bn_divmod(tmp, ten, &rem);
    rbuf[rlen++] = '0' + (mi_bn_is_zero(rem) ? 0 : (int)rem->digits[0]);
    tmp = q;
  }
  int pos = 0;
  if (b->sign) buf[pos++] = '-';
  for (int i = rlen - 1; i >= 0 && pos < buflen - 1; i--) buf[pos++] = rbuf[i];
  buf[pos] = '\0'; return pos;
}

static MiBignum *mi_bn_from_str(const char *s) {
  int neg = 0, start = 0;
  if (s[0] == '-') { neg = 1; start = 1; }
  MiBignum *r = mi_bn_alloc(1);
  MiBignum *ten = mi_bn_from_i64(10);
  for (int i = start; s[i]; i++) {
    if (s[i] < '0' || s[i] > '9') break;
    r = mi_bn_mul(r, ten);
    MiBignum *d = mi_bn_from_i64(s[i] - '0');
    r = mi_bn_add(r, d);
  }
  r->sign = neg && !mi_bn_is_zero(r); return r;
}

// ── Sized integer clamping ──

// ── Value constructors ──
static MiVal mi_int(int64_t v) { MiVal r; r.type = MI_INT; r.as.i = v; return r; }
static MiBignum *mi_bn_from_u64(uint64_t uv) {
  MiBignum *b = mi_bn_alloc(2); b->sign = 0;
  b->digits[0] = (uint32_t)(uv & 0xFFFFFFFFu);
  b->digits[1] = (uint32_t)(uv >> 32);
  b->len = 2; mi_bn_trim(b); return b;
}
// The low 64 bits of a bignum's two's-complement representation (its value
// modulo 2^64).
static uint64_t mi_bn_low64(MiBignum *b) {
  uint64_t uv = 0;
  if (b->len > 0) uv = b->digits[0];
  if (b->len > 1) uv |= ((uint64_t)b->digits[1] << 32);
  return b->sign ? (uint64_t)0 - uv : uv;
}
// Build a fixed-width (1..64 bit) sized int from a value given modulo 2^64:
// wraps to the width, then sign-extends (signed) or zero-extends (unsigned).
// Unsigned 64-bit values above INT64_MAX are stored as bignums so that every
// generic path (printing, comparison, division, float conversion) sees the
// true value.
static MiVal mi_sized_wrap(uint64_t bits, int w, int s) {
  MiVal r; r.type = MI_SIZED_INT; r.as.sized.width = w; r.as.sized.is_signed = s;
  r.as.sized.is_big = 0;
  if (w < 64) {
    uint64_t mask = ((uint64_t)1 << w) - 1;
    bits &= mask;
    if (s && ((bits >> (w - 1)) & 1)) bits |= ~mask;
  }
  if (!s && bits > (uint64_t)INT64_MAX) {
    r.as.sized.is_big = 1; r.as.sized.big = mi_bn_from_u64(bits);
  } else {
    r.as.sized.i = (int64_t)bits;
  }
  return r;
}
static MiVal mi_sized_int(int64_t v, int w, int s) {
  if (w != 0) return mi_sized_wrap((uint64_t)v, w, s);
  MiVal r; r.type = MI_SIZED_INT; r.as.sized.is_big = 0; r.as.sized.i = v;
  r.as.sized.width = 0; r.as.sized.is_signed = s; return r;
}
static MiVal mi_sized_big(MiBignum *b, int s) {
  if (mi_bn_fits_i64(b)) return mi_sized_int(mi_bn_to_i64(b), 0, s);
  MiVal r; r.type = MI_SIZED_INT; r.as.sized.is_big = 1;
  r.as.sized.big = b; r.as.sized.width = 0; r.as.sized.is_signed = s; return r;
}
static MiVal mi_float(double v) { MiVal r; r.type = MI_FLOAT; r.as.f = v; return r; }
static MiVal mi_float32(float v) { MiVal r; r.type = MI_FLOAT32; r.as.f32 = v; return r; }
static MiVal mi_string(const char *s) { MiVal r; r.type = MI_STRING; int n = strlen(s); r.as.str.data = mi_alloc(n+1); memcpy(r.as.str.data, s, n+1); r.as.str.len = n; return r; }
static MiVal mi_stringn(const char *s, int n) { MiVal r; r.type = MI_STRING; r.as.str.data = mi_alloc(n+1); memcpy(r.as.str.data, s, n); r.as.str.data[n] = '\0'; r.as.str.len = n; return r; }
static MiVal mi_pointer(void *p) { MiVal r; r.type = MI_POINTER; r.as.cp.p = p; r.as.cp.ctype = NULL; return r; }
static MiVal mi_pointer_t(void *p, const char *ctype) { MiVal r = mi_pointer(p); r.as.cp.ctype = ctype; return r; }
static MiVal mi_managed(void *p, void (*fin)(void*)) {
  MiGcManaged *m = (MiGcManaged*)mi_safe_malloc(sizeof(MiGcManaged));
  m->ptr = p; m->c_finalizer = fin; m->native_fn.type = MI_INT; m->native_fn.as.i = 0;
  m->gc_mark = 0; m->finalized = 0; m->ctype = NULL; m->owner = mi_heap_id;
  m->gc_next = mi_gc_managed_list; mi_gc_managed_list = m;
  MiVal r; r.type = MI_MANAGED; r.as.ptr = m; return r;
}
static void *mi_raw_ptr(MiVal v) {
  if (v.type == MI_MANAGED) return ((MiGcManaged*)v.as.ptr)->ptr;
  return v.as.ptr;
}
static void *mi_maybe_ptr(MiVal v) {
  if (v.type == MI_RECORD && strcmp(v.as.rec.tag, "Nothing") == 0) return NULL;
  if (v.type == MI_RECORD && strcmp(v.as.rec.tag, "Just") == 0 && v.as.rec.nfields > 0)
    return mi_raw_ptr(v.as.rec.fields[0]);
  return mi_raw_ptr(v);
}
static const char *mi_maybe_str(MiVal v) {
  if (v.type == MI_RECORD && strcmp(v.as.rec.tag, "Nothing") == 0) return NULL;
  if (v.type == MI_RECORD && strcmp(v.as.rec.tag, "Just") == 0 && v.as.rec.nfields > 0)
    return v.as.rec.fields[0].as.str.data;
  return v.as.str.data;
}
// Struct-by-value helpers
static MiVal mi_struct_to_record(int n, const char *names[], MiVal fields[]) {
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = "";
  r.as.rec.nfields = n;
  r.as.rec.names = mi_alloc(n * sizeof(const char*));
  r.as.rec.fields = mi_alloc(n * sizeof(MiVal));
  for (int i = 0; i < n; i++) { r.as.rec.names[i] = names[i]; r.as.rec.fields[i] = fields[i]; }
  return r;
}
// General-purpose record constructor with tag (used by native codegen)
static MiVal mi_make_rec(const char *tag, int n, const char *names[], MiVal fields[]) {
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = tag;
  r.as.rec.nfields = n;
  if (n == 0) { r.as.rec.names = NULL; r.as.rec.fields = NULL; return r; }
  r.as.rec.names = mi_alloc(n * sizeof(const char*));
  r.as.rec.fields = mi_alloc(n * sizeof(MiVal));
  for (int i = 0; i < n; i++) { r.as.rec.names[i] = names[i]; r.as.rec.fields[i] = fields[i]; }
  return r;
}
// Record whose names array is static (generated code): only the fields
// are allocated
// (not inlined: it is called at every record built, and inlining it there
// multiplies the C compiler's work for little gain)
static __attribute__((noinline)) MiVal mi_make_rec_s(const char *tag, int n, const char **names, MiVal fields[]) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = tag;
  r.as.rec.nfields = n; r.as.rec.fixed_names = 1; r.as.rec.names = names;
  r.as.rec.fields = mi_alloc_raw(n * sizeof(MiVal));
  memcpy(r.as.rec.fields, fields, n * sizeof(MiVal));
  return r;
}
static const char *mi_names_cons[] = {"head", "tail"};
static const char *mi_names_val[] = {"val"};
static const char *mi_names_value[] = {"value"};
static const char *mi_names_msg[] = {"msg"};
// Auto-constructor for capitalized names (e.g. Just, Nil, Cons)
static MiVal mi_auto_ctor(const char *name) {
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = name;
  r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL;
  return r;
}
static MiVal mi_struct_field(MiVal rec, const char *name) {
  for (int i = 0; i < rec.as.rec.nfields; i++)
    if (strcmp(rec.as.rec.names[i], name) == 0) return rec.as.rec.fields[i];
  fprintf(stderr, "struct field not found: %s\n", name); exit(1);
}
// whether a record has a field (a pattern naming one it lacks does not match)
static int mi_has_field(MiVal rec, const char *name) {
  for (int i = 0; i < rec.as.rec.nfields; i++)
    if (strcmp(rec.as.rec.names[i], name) == 0) return 1;
  return 0;
}
static MiVal mi_nil(void) {
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = "Nil"; r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL; return r;
}
static MiVal mi_cons(MiVal head, MiVal tail) {
  MiVal f[2] = {head, tail};
  return mi_make_rec_s("Cons", 2, mi_names_cons, f);
}
static MiVal mi_nothing(void) {
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = "Nothing"; r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL; return r;
}
static MiVal mi_just(MiVal val) {
  return mi_make_rec_s("Just", 1, mi_names_val, &val);
}
static MiVal mi_nullable_ptr(void *p) { if (p == NULL) return mi_nothing(); return mi_just(mi_pointer(p)); }
static MiVal mi_nullable_ptr_t(void *p, const char *ctype) { if (p == NULL) return mi_nothing(); return mi_just(mi_pointer_t(p, ctype)); }
static MiVal mi_nullable_str(const char *s) { if (s == NULL) return mi_nothing(); return mi_just(mi_string(s)); }
static MiVal mi_native(MiVal (*fn)(MiVal, void*)) {
  MiVal r; r.type = MI_NATIVE; r.as.native.fn = fn; r.as.native.env = NULL; r.as.native.env_nfields = 0; return r;
}
static MiVal mi_native_env(MiVal (*fn)(MiVal, void*), void *env) {
  MiVal r; r.type = MI_NATIVE; r.as.native.fn = fn; r.as.native.env = env; r.as.native.env_nfields = 0; return r;
}

// ── Heap-allocated native closure environments ──
// Native env layout: [gc_epoch (int)] [owner heap (int)] [MiVal fields...]
#define MI_NENV_HDR 8
typedef struct MiNenvNode { void *raw; int nfields; struct MiNenvNode *next; } MiNenvNode;
MI_SHARED MI_TLS MiNenvNode *mi_nenv_list MI_INIT(NULL);
MI_SHARED MI_TLS MiNenvNode *mi_nenv_old MI_INIT(NULL);  // (see mi_old_first)
// The epoch of the heap's latest collection. Epochs are numbered across all
// threads, so one heap's marks never look current to another's collection.
MI_SHARED MI_TLS int mi_gc_epoch MI_INIT(0);
MI_SHARED int mi_gc_epoch_counter MI_INIT(0);
// An environment is one allocation: its node in mi_nenv_list, then the
// header, then the fields. (Two, calloc'd and freed apart, cost a program
// building many closures a sixth of its time. Free lists by size, reusing
// the ones a collection frees, were faster still for some programs and
// slower for others: they hand out memory scattered where fresh memory
// comes in order.)
#define MI_NENV_NODE ((sizeof(MiNenvNode) + 7) & ~(size_t)7)
static void *mi_nenv_alloc(size_t size) {
  MiNenvNode *node = (MiNenvNode*)mi_safe_calloc(1, MI_NENV_NODE + MI_NENV_HDR + size);
  node->raw = (char*)node + MI_NENV_NODE;
  ((int*)node->raw)[1] = mi_heap_id;
  node->nfields = (int)(size / sizeof(MiVal));
  node->next = mi_nenv_list; mi_nenv_list = node;
  return (char*)node->raw + MI_NENV_HDR;
}
static MiVal mi_native_env_n(MiVal (*fn)(MiVal, void*), void *env, int nfields) {
  MiVal r; r.type = MI_NATIVE; r.as.native.fn = fn; r.as.native.env = env; r.as.native.env_nfields = nfields; return r;
}

// ── Error helpers ──
#if defined(__GNUC__) || defined(__clang__)
#define MI_NORETURN __attribute__((noreturn))
#elif defined(_MSC_VER)
#define MI_NORETURN __declspec(noreturn)
#else
#define MI_NORETURN _Noreturn
#endif
// Called before an error ends the program (the interpreter's FFI bridge
// flushes the interpreter's own output here).
static void (*mi_error_hook)(void) = NULL;
// Inside world.task.try (on this thread, not in a par half or a task it
// spawned): an error returns there, as Err of its message
#include <setjmp.h>
typedef struct MiTry {
  jmp_buf jb; char msg[1024]; MiVal res; struct MiTry *up;
#ifdef MI_ASYNC
  // (--threads async: the body runs in a fiber of its own, which an error
  // ends, in place of a jump: see mi_async_try)
  MiVal fn, world; int done, failed; void *handoff;
#endif
} MiTry;
MI_SHARED MI_TLS MiTry *mi_try_top MI_INIT(NULL);
#ifdef MI_ASYNC
static MI_NORETURN void mi_async_try_fail(void);
#endif
static MI_NORETURN void mi_error(const char *loc, const char *msg) {
  if (mi_try_top) {
    snprintf(mi_try_top->msg, sizeof(mi_try_top->msg), "%s", msg);
#ifdef MI_ASYNC
    mi_async_try_fail();
#else
    longjmp(mi_try_top->jb, 1);
#endif
  }
  if (mi_error_hook) mi_error_hook();
  fflush(stdout);
  if (loc) fprintf(stderr, "%s: %s\n", loc, msg);
  else fprintf(stderr, "%s\n", msg);
  exit(1);
}
// The C type a pointer value points to (NULL: not known, or not a pointer)
static const char *mi_ptr_ctype(MiVal v) {
  if (v.type == MI_RECORD && strcmp(v.as.rec.tag, "Just") == 0 && v.as.rec.nfields > 0)
    v = v.as.rec.fields[0];
  if (v.type == MI_POINTER) return v.as.cp.ctype;
  if (v.type == MI_MANAGED) return ((MiGcManaged*)v.as.ptr)->ctype;
  return NULL;
}
// A pointer passed to a C parameter of type want *: one known to point to
// another type is an error (not undefined behaviour in the C function)
static void *mi_typed_ptr(MiVal v, const char *want, const char *fn) {
  const char *have = mi_ptr_ctype(v);
  if (have && strcmp(have, want) != 0) {
    char msg[256];
    snprintf(msg, sizeof(msg), "%s: expected a pointer to %s, got a pointer to %s", fn, want, have);
    mi_error(NULL, msg);
  }
  return mi_maybe_ptr(v);
}
static MI_NORETURN void mi_errorf(const char *loc, const char *fmt, ...) {
  if (mi_try_top) {
    va_list args; va_start(args, fmt);
    vsnprintf(mi_try_top->msg, sizeof(mi_try_top->msg), fmt, args); va_end(args);
#ifdef MI_ASYNC
    mi_async_try_fail();
#else
    longjmp(mi_try_top->jb, 1);
#endif
  }
  if (mi_error_hook) mi_error_hook();
  fflush(stdout);
  if (loc) fprintf(stderr, "%s: ", loc);
  va_list args; va_start(args, fmt);
  vfprintf(stderr, fmt, args); va_end(args);
  fprintf(stderr, "\n"); exit(1);
}
// ── Crash reporting: turn a stack overflow into a readable message ──
#if (defined(__unix__) || defined(__APPLE__)) && !defined(MI_NO_CRASH_HANDLER)
#include <signal.h>
#include <unistd.h>
static void mi_crash_handler(int sig) {
  static const char msg[] = "error: segmentation fault (most likely a stack overflow from deep non-tail recursion)\n";
  ssize_t _w = write(2, msg, sizeof(msg) - 1); (void)_w;
  signal(sig, SIG_DFL); raise(sig);
}
__attribute__((constructor)) static void mi_install_crash_handler(void) {
  static char altstack[65536];
  stack_t ss; ss.ss_sp = altstack; ss.ss_size = sizeof(altstack); ss.ss_flags = 0;
  if (sigaltstack(&ss, NULL) != 0) return;
  struct sigaction sa; memset(&sa, 0, sizeof(sa));
  sa.sa_handler = mi_crash_handler; sa.sa_flags = SA_ONSTACK;
  sigemptyset(&sa.sa_mask);
  sigaction(SIGSEGV, &sa, NULL);
  sigaction(SIGBUS, &sa, NULL);
}
#endif
// The single float formatter (the compiler never folds float->string).
// %g style with the fewest significant digits that read back as the same
// value (so no precision is lost), and inf/nan spelled the same on every
// platform (glibc may print "-nan"; old Windows runtimes print "1.#INF").
// is32: the value is a Float32, so round-trip through float.
// Keep in sync with milang_fmt_g in core/cbits/milang_prim.c.
static void mi_fmt_float(char *out, size_t n, double d, int is32) {
  if (d != d) { snprintf(out, n, "nan"); return; }
  if (isinf(d)) { snprintf(out, n, d > 0 ? "inf" : "-inf"); return; }
  int maxp = is32 ? 9 : 17;
  for (int p = 6; p <= maxp; p++) {
    snprintf(out, n, "%.*g", p, d);
    double back = strtod(out, NULL);
    if (is32 ? ((float)back == (float)d) : (back == d)) return;
  }
}
static void mi_fmt_double(char *out, size_t n, double d) { mi_fmt_float(out, n, d, 0); }
static MiVal mi_raise_error(MiVal msg, void *env) {
  (void)env; mi_error(NULL, msg.type == MI_STRING ? msg.as.str.data : "error");
}

// ── Arena deep copy/free for TCO loop args ──
static MiVal mi_val_deep_copy(MiVal v) {
  switch (v.type) {
  case MI_STRING: {
    MiVal r = v;
    r.as.str.data = (char*)mi_safe_malloc(v.as.str.len + 1);
    memcpy(r.as.str.data, v.as.str.data, v.as.str.len + 1);
    return r;
  }
  case MI_RECORD: {
    MiVal root;
    MiVal *dst = &root;
    MiVal cur = v;
    for (;;) {
      MiVal r = cur;
      int n = cur.as.rec.nfields;
      if (n == 0) { *dst = r; break; }
      if (!cur.as.rec.fixed_names) {
        r.as.rec.names = (const char**)mi_safe_malloc(n * sizeof(const char*));
        memcpy((void*)r.as.rec.names, cur.as.rec.names, n * sizeof(const char*));
      }
      r.as.rec.fields = (MiVal*)mi_safe_malloc(n * sizeof(MiVal));
      for (int i = 0; i < n - 1; i++)
        r.as.rec.fields[i] = mi_val_deep_copy(cur.as.rec.fields[i]);
      *dst = r;
      MiVal tail = cur.as.rec.fields[n - 1];
      if (tail.type == MI_RECORD) {
        dst = &r.as.rec.fields[n - 1];
        cur = tail;
      } else {
        r.as.rec.fields[n - 1] = mi_val_deep_copy(tail);
        break;
      }
    }
    return root;
  }
  case MI_SIZED_INT: {
    if (!v.as.sized.is_big) return v;
    MiVal r = v;
    MiBignum *b = v.as.sized.big;
    MiBignum *nb = (MiBignum*)mi_safe_malloc(sizeof(MiBignum));
    nb->digits = (uint32_t*)mi_safe_malloc(b->cap * sizeof(uint32_t));
    memcpy(nb->digits, b->digits, b->len * sizeof(uint32_t));
    nb->len = b->len; nb->cap = b->cap; nb->sign = b->sign;
    r.as.sized.big = nb; return r;
  }
  case MI_THUNK: case MI_NATIVE: {
    if (v.as.native.env && v.as.native.env_nfields > 0) {
      int n = v.as.native.env_nfields;
      void *raw = mi_safe_calloc(1, MI_NENV_HDR + n * sizeof(MiVal));
      MiVal *nf = (MiVal*)((char*)raw + MI_NENV_HDR);
      MiVal *of = (MiVal*)v.as.native.env;
      for (int i = 0; i < n; i++) nf[i] = mi_val_deep_copy(of[i]);
      MiVal r = v; r.as.native.env = nf; return r;
    }
    return v;
  }
  default: return v;
  }
}

static void mi_val_free_deep(MiVal v) {
  MiVal cur = v;
  for (;;) {
    switch (cur.type) {
    case MI_STRING: free(cur.as.str.data); return;
    case MI_RECORD: {
      int n = cur.as.rec.nfields;
      for (int i = 0; i < n - 1; i++) mi_val_free_deep(cur.as.rec.fields[i]);
      if (n > 0) {
        MiVal tail = cur.as.rec.fields[n - 1];
        if (!cur.as.rec.fixed_names) free((void*)cur.as.rec.names);
        free(cur.as.rec.fields);
        if (tail.type == MI_RECORD) { cur = tail; continue; }
        mi_val_free_deep(tail);
      } else {
        if (!cur.as.rec.fixed_names) free((void*)cur.as.rec.names);
        free(cur.as.rec.fields);
      }
      return;
    }
    case MI_SIZED_INT:
      if (cur.as.sized.is_big) { free(cur.as.sized.big->digits); free(cur.as.sized.big); }
      return;
    case MI_THUNK: case MI_NATIVE:
      if (cur.as.native.env && cur.as.native.env_nfields > 0) {
        MiVal *f = (MiVal*)cur.as.native.env;
        for (int i = 0; i < cur.as.native.env_nfields; i++) mi_val_free_deep(f[i]);
        free((char*)cur.as.native.env - MI_NENV_HDR);
      }
      return;
    default: return;
    }
  }
}

// The blocks being collected (this heap's, during a collection), sorted by
// address: a fields array in one of them is replaced by a forwarding marker
// once copied, so that data reached several times is copied once. Arrays
// anywhere else (static data, a waiting heap's arena) are copied without
// being written to.
typedef struct { char *lo, *hi; int own; } MiGcRange;
MI_SHARED MI_TLS MiGcRange *mi_gc_old MI_INIT(NULL);
MI_SHARED MI_TLS int mi_gc_old_count MI_INIT(0);
MI_SHARED MI_TLS int mi_gc_old_cap MI_INIT(0);
// 1: in the blocks being collected; 2: in a waiting heap's (left alone);
// 0: anywhere else
static int mi_gc_where(const void *p) {
  const char *c = (const char*)p;
  int lo = 0, hi = mi_gc_old_count - 1;
  while (lo <= hi) {
    int mid = (lo + hi) >> 1;
    if (c < mi_gc_old[mid].lo) hi = mid - 1;
    else if (c >= mi_gc_old[mid].hi) lo = mid + 1;
    else return mi_gc_old[mid].own ? 1 : 2;
  }
  return 0;
}
static void mi_gc_add_ranges(MiArenaBlock *b, int own) {
  for (; b; b = b->next) {
    if (mi_gc_old_count == mi_gc_old_cap) {
      mi_gc_old_cap = mi_gc_old_cap ? mi_gc_old_cap * 2 : 256;
      mi_gc_old = (MiGcRange*)mi_safe_realloc(mi_gc_old, mi_gc_old_cap * sizeof(MiGcRange));
    }
    mi_gc_old[mi_gc_old_count].lo = b->data;
    mi_gc_old[mi_gc_old_count].hi = b->data + b->used;
    mi_gc_old[mi_gc_old_count].own = own;
    mi_gc_old_count++;
  }
}
static int mi_gc_range_cmp(const void *a, const void *b) {
  const char *x = ((const MiGcRange*)a)->lo, *y = ((const MiGcRange*)b)->lo;
  return x < y ? -1 : x > y;
}

static MiVal mi_val_to_arena(MiVal v) {
  switch (v.type) {
  case MI_STRING:
    if (mi_gc_old_count && mi_gc_where(v.as.str.data) == 2) return v;
    return mi_stringn(v.as.str.data, v.as.str.len);
  case MI_RECORD: {
    MiVal root;
    MiVal *dst = &root;
    MiVal cur = v;
    for (;;) {
      MiVal r = cur;
      int n = cur.as.rec.nfields;
      if (n == 0) { *dst = r; break; }
      MiVal *of = cur.as.rec.fields;
      int where = mi_gc_where(of);
      // a waiting heap's data stays where it is (it cannot point into this
      // heap: it was made before)
      if (where == 2) { *dst = r; break; }
      int old = where == 1;
      if (old && of[0].type == MI_FORWARD) {
        // copied already: share the copy
        r.as.rec.fields = of[0].as.rec.fields;
        r.as.rec.names = of[0].as.rec.names;
        *dst = r; break;
      }
      if (!cur.as.rec.fixed_names) {
        r.as.rec.names = mi_alloc_raw(n * sizeof(const char*));
        memcpy((void*)r.as.rec.names, cur.as.rec.names, n * sizeof(const char*));
      }
      r.as.rec.fields = mi_alloc_raw(n * sizeof(MiVal));
      MiVal f0 = of[0];
      if (old) {
        MiVal fw; fw.type = MI_FORWARD;
        fw.as.rec.fields = r.as.rec.fields; fw.as.rec.names = r.as.rec.names;
        of[0] = fw;
      }
      for (int i = 0; i < n - 1; i++)
        r.as.rec.fields[i] = mi_val_to_arena(i == 0 ? f0 : of[i]);
      *dst = r;
      MiVal tail = n == 1 ? f0 : of[n - 1];
      if (tail.type == MI_RECORD) {
        dst = &r.as.rec.fields[n - 1];
        cur = tail;
      } else {
        r.as.rec.fields[n - 1] = mi_val_to_arena(tail);
        break;
      }
    }
    return root;
  }
  case MI_SIZED_INT: {
    if (!v.as.sized.is_big) return v;
    MiBignum *b = v.as.sized.big;
    MiBignum *nb = mi_bn_alloc(b->cap);
    memcpy(nb->digits, b->digits, b->len * sizeof(uint32_t));
    nb->len = b->len; nb->sign = b->sign;
    MiVal r = v; r.as.sized.big = nb; return r;
  }
  case MI_MANAGED: {
    // reached: keep it, and its free function (which may hold arena data)
    MiGcManaged *m = (MiGcManaged*)v.as.ptr;
    if (m->owner == mi_heap_id && m->gc_mark != mi_gc_epoch) {
      m->gc_mark = mi_gc_epoch;
      m->native_fn = mi_val_to_arena(m->native_fn);
    }
    return v;
  }
  case MI_THUNK: case MI_NATIVE: {
    if (v.as.native.env && v.as.native.env_nfields > 0) {
      int *epoch = (int*)((char*)v.as.native.env - MI_NENV_HDR);
      // (another heap's closure is left as it is: that heap is waiting
      // for this one, and its memory stays where it is meanwhile)
      if (epoch[1] == mi_heap_id && *epoch != mi_gc_epoch) {
        *epoch = mi_gc_epoch;
        MiVal *f = (MiVal*)v.as.native.env;
        for (int i = 0; i < v.as.native.env_nfields; i++)
          f[i] = mi_val_to_arena(f[i]);
      }
    }
    return v;
  }
  default: return v;
  }
}

// ── GC roots ──
// Shadow stack: GC roots for MiVal locals on the C stack (dynamic)
#define MI_ROOT_INIT_CAP 4096
MI_SHARED MI_TLS MiVal **mi_gc_roots MI_INIT(NULL);
MI_SHARED MI_TLS int mi_gc_root_count MI_INIT(0);
MI_SHARED MI_TLS int mi_gc_root_cap MI_INIT(0);
// the first root of the current heap (the ones below are a waiting heap's)
MI_SHARED MI_TLS int mi_gc_root_base MI_INIT(0);
static void mi_gc_root_push(MiVal *v) {
  if (__builtin_expect(mi_gc_root_count >= mi_gc_root_cap, 0)) {
    mi_gc_root_cap = mi_gc_root_cap ? mi_gc_root_cap * 2 : MI_ROOT_INIT_CAP;
    mi_gc_roots = (MiVal**)mi_safe_realloc(mi_gc_roots, mi_gc_root_cap * sizeof(MiVal*));
  }
  mi_gc_roots[mi_gc_root_count++] = v;
}
// Long constant lists (the code generator's, for lists of literals)
static MiVal mi_list_of_ints(const int64_t *xs, int n, MiVal tail, const char *tag, const char **names) {
  int rc = mi_gc_root_count; mi_gc_root_push(&tail);
  for (int i = n - 1; i >= 0; i--) tail = mi_make_rec_s(tag, 2, names, (MiVal[]){mi_int(xs[i]), tail});
  mi_gc_root_count = rc;
  return tail;
}
static MiVal mi_list_of_strs(const char *const *xs, const int *lens, int n, MiVal tail, const char *tag, const char **names) {
  int rc = mi_gc_root_count; mi_gc_root_push(&tail);
  MiVal s = mi_int(0); mi_gc_root_push(&s);
  for (int i = n - 1; i >= 0; i--) {
    s = mi_stringn(xs[i], lens[i]);
    tail = mi_make_rec_s(tag, 2, names, (MiVal[]){s, tail});
  }
  mi_gc_root_count = rc;
  return tail;
}

// Pin list: closures pinned for async callbacks
MI_SHARED MiVal **mi_gc_pinned MI_INIT(NULL);
MI_SHARED int mi_gc_pin_count MI_INIT(0);
MI_SHARED int mi_gc_pin_cap MI_INIT(0);
static void mi_gc_pin(MiVal *v) {
  if (mi_gc_pin_count >= mi_gc_pin_cap) {
    mi_gc_pin_cap = mi_gc_pin_cap ? mi_gc_pin_cap * 2 : 16;
    mi_gc_pinned = mi_safe_realloc(mi_gc_pinned, mi_gc_pin_cap * sizeof(MiVal*));
  }
  mi_gc_pinned[mi_gc_pin_count++] = v;
}

// ── Arena value GC (copying collector) ──
// Global root table: pointers to static MiVal globals
MI_SHARED MiVal **mi_gc_val_globals MI_INIT(NULL);
MI_SHARED int mi_gc_val_global_count MI_INIT(0);
MI_SHARED int mi_gc_val_global_cap MI_INIT(0);
static void mi_gc_register_global(MiVal *v) {
  if (mi_gc_val_global_count >= mi_gc_val_global_cap) {
    mi_gc_val_global_cap = mi_gc_val_global_cap ? mi_gc_val_global_cap * 2 : 64;
    mi_gc_val_globals = mi_safe_realloc(mi_gc_val_globals, mi_gc_val_global_cap * sizeof(MiVal*));
  }
  mi_gc_val_globals[mi_gc_val_global_count++] = v;
}

// A pending tail call (see mi_tailcall), scanned by the collector
MI_SHARED MI_TLS MiVal mi_tc_fn;
MI_SHARED MI_TLS MiVal mi_tc_arg;

// Managed pointers found unreachable, waiting for their finalizers to run
MI_SHARED MI_TLS MiGcManaged *mi_gc_pending_final MI_INIT(NULL);
MI_SHARED MI_TLS int mi_gc_finalizing MI_INIT(0);
static MiVal mi_apply(MiVal f, MiVal arg);
static void mi_managed_finalize(MiGcManaged *m) {
  if (m->finalized) return;
  m->finalized = 1;
  if (!m->ptr) return;
  if (m->c_finalizer) m->c_finalizer(m->ptr);
  else if (m->native_fn.type != MI_INT) {
    mi_gc_root_push(&m->native_fn);
    mi_apply(m->native_fn, mi_pointer(m->ptr));
    mi_gc_root_count--;
  }
}
// Run pending finalizers (outside the collector: they may run milang code,
// which allocates and may itself trigger a collection).
static void mi_gc_run_finalizers(void) {
  if (mi_gc_finalizing) return;
  mi_gc_finalizing = 1;
  while (mi_gc_pending_final) {
    MiGcManaged *m = mi_gc_pending_final;
    mi_gc_pending_final = m->gc_next;
    mi_managed_finalize(m);
    free(m);
  }
  mi_gc_finalizing = 0;
}
// At normal program exit: finalize every managed pointer still alive.
static void mi_finalize_all(void) {
  mi_gc_run_finalizers();
  while (mi_gc_managed_list) {
    MiGcManaged *m = mi_gc_managed_list;
    mi_gc_managed_list = m->gc_next;
    mi_managed_finalize(m);
  }
}

static void mi_gc_collect_arena(void) {
  if (mi_arena_gc_running) return;
  mi_arena_gc_running = 1;
  mi_gc_epoch = __atomic_add_fetch(&mi_gc_epoch_counter, 1, __ATOMIC_RELAXED);
  // (a full collection: everything is young)
  int major = !mi_gc_generations || !mi_old_first || mi_old_total >= mi_old_next;
  if (major) { mi_old_first = NULL; mi_nenv_old = NULL; mi_managed_old = NULL; mi_old_total = 0; }
  // The young blocks, taken off the old ones
  MiArenaBlock *old = mi_arena.head, *oldgen = mi_old_first;
  if (oldgen) {
    if (old == oldgen) old = NULL;
    else { MiArenaBlock *b = old; while (b->next != oldgen) b = b->next; b->next = NULL; }
  }
  mi_arena.head = NULL;
  mi_arena_total = 0;
  mi_gc_old_count = 0;
  mi_gc_add_ranges(old, 1);
  mi_gc_add_ranges(oldgen, 0);
  for (MiFrozen *fz = mi_frozen; fz; fz = fz->up) mi_gc_add_ranges(fz->blocks, 0);
  qsort(mi_gc_old, mi_gc_old_count, sizeof(MiGcRange), mi_gc_range_cmp);
  // Copy global and pinned roots (the main heap's: a `par` half only reads
  // them, and they stay where they are until it is done)
  if (mi_heap_is_main) {
    for (int i = 0; i < mi_gc_val_global_count; i++)
      *mi_gc_val_globals[i] = mi_val_to_arena(*mi_gc_val_globals[i]);
    for (int i = 0; i < mi_gc_pin_count; i++)
      *mi_gc_pinned[i] = mi_val_to_arena(*mi_gc_pinned[i]);
  }
  // Copy stack roots (this heap's)
  for (int i = mi_gc_root_base; i < mi_gc_root_count; i++)
    *mi_gc_roots[i] = mi_val_to_arena(*mi_gc_roots[i]);
  mi_tc_fn = mi_val_to_arena(mi_tc_fn);
  mi_tc_arg = mi_val_to_arena(mi_tc_arg);
  // Old closure environments: one filled in after it was made may hold
  // young values
  for (MiNenvNode *nn = mi_nenv_old; nn; nn = nn->next) {
    MiVal *f = (MiVal*)((char*)nn->raw + MI_NENV_HDR);
    for (int i = 0; i < nn->nfields; i++) f[i] = mi_val_to_arena(f[i]);
  }
  // Managed pointers: finalizers still to run need their free functions
  for (MiGcManaged *m = mi_gc_pending_final; m; m = m->gc_next)
    m->native_fn = mi_val_to_arena(m->native_fn);
  // ...and so do the ones not reached now (which may in turn reach others),
  // and the old ones (which are not looked for)
  for (MiGcManaged *m = mi_gc_managed_list; m; m = m->gc_next)
    if (m->gc_mark != mi_gc_epoch) m->native_fn = mi_val_to_arena(m->native_fn);
  // (the young ones not reached are dead)
  { MiGcManaged **mp = &mi_gc_managed_list;
    while (*mp && *mp != mi_managed_old) {
      MiGcManaged *m = *mp;
      if (m->gc_mark != mi_gc_epoch) {
        *mp = m->gc_next; m->gc_next = mi_gc_pending_final; mi_gc_pending_final = m;
      } else mp = &m->gc_next;
    }
  }
  mi_managed_old = mi_gc_managed_list;
  // Young closure environments not reached are dead (their fields would
  // point into the blocks freed below): free them
  size_t nenv_kept = 0;
  { MiNenvNode **_np = &mi_nenv_list;
    while (*_np && *_np != mi_nenv_old) {
      MiNenvNode *nn = *_np;
      if (*(int*)nn->raw == mi_gc_epoch) { _np = &nn->next; nenv_kept++; }
      else { *_np = nn->next; free(nn); }
    }
  }
  mi_nenv_old = mi_nenv_list;
  size_t copied = mi_arena_total;
  if (mi_gc_stats) {
    size_t before = 0;
    for (MiArenaBlock *b = old; b; b = b->next) before += b->used;
    fprintf(stderr, "[gc heap %d%s] %zu KB -> %zu KB live; %zu KB old; %zu closure envs; %d roots\n",
            mi_heap_id, major ? " full" : "", before / 1024, copied / 1024,
            (mi_old_total + copied) / 1024, nenv_kept, mi_gc_root_count - mi_gc_root_base);
  }
  // Free the young blocks
  mi_gc_old_count = 0;
  while (old) { MiArenaBlock *n = old->next; mi_block_free(old); old = n; }
  // What was copied is old: its blocks go in front of the old ones, and
  // allocation goes on in a fresh block in front of them
  if (mi_arena.head) {
    MiArenaBlock *t = mi_arena.head;
    while (t->next) t = t->next;
    t->next = oldgen;
    mi_old_first = mi_arena.head;
  } else mi_old_first = oldgen;
  mi_old_total += copied;
  mi_arena.head = NULL;
  mi_arena_total = 0;
  if (mi_old_first) {
    MiArenaBlock *b = mi_block_get();
    b->data = (char*)(b + 1); b->used = 0; b->cap = MI_ARENA_BLOCK_SIZE;
    b->next = mi_old_first; mi_arena.head = b;
  }
  // The next collection: when the young part has grown to the larger of
  // the base and (MI_GC_GROWTH - 1) times what the last full collection
  // kept; a full one when the old part has grown to MI_GC_GROWTH times that
  { size_t base = mi_par_depth ? MI_PAR_GC_THRESHOLD : MI_ARENA_GC_THRESHOLD;
    if (major) {
      mi_old_next = mi_old_total * mi_gc_growth;
      if (mi_old_next < base) mi_old_next = base;
    }
    size_t kept = mi_old_next / mi_gc_growth;
    mi_arena_gc_next = kept * (mi_gc_growth - 1);
    if (mi_arena_gc_next < base) mi_arena_gc_next = base; }
  if (mi_gc_stress) mi_arena_gc_next = mi_gc_stress;
  mi_arena_gc_running = 0;
  mi_gc_run_finalizers();
}

// ── Helpers ──
static double mi_to_float(MiVal v) {
  if (v.type == MI_FLOAT) return v.as.f;
  if (v.type == MI_FLOAT32) return (double)v.as.f32;
  if (v.type == MI_SIZED_INT) return v.as.sized.is_big ? mi_bn_to_double(v.as.sized.big) : (double)v.as.sized.i;
  return (double)v.as.i;
}
static float mi_to_float32(MiVal v) {
  if (v.type == MI_FLOAT32) return v.as.f32;
  if (v.type == MI_FLOAT) return (float)v.as.f;
  if (v.type == MI_SIZED_INT) return v.as.sized.is_big ? (float)mi_bn_to_double(v.as.sized.big) : (float)v.as.sized.i;
  return (float)v.as.i;
}

static int mi_positional_idx(const char *name) {
  if (name[0] != '_' || name[1] == '\0') return -1;
  for (int i = 1; name[i]; i++) if (name[i] < '0' || name[i] > '9') return -1;
  return atoi(name + 1);
}

static MiVal mi_field_loc(MiVal rec, const char *name, const char *loc) {
  if (rec.type != MI_RECORD) { mi_error(loc, "field access on non-record"); }
  int idx = mi_positional_idx(name);
  if (idx >= 0 && idx < rec.as.rec.nfields) return rec.as.rec.fields[idx];
  for (int i = 0; i < rec.as.rec.nfields; i++)
    if (rec.as.rec.names && strcmp(rec.as.rec.names[i], name) == 0)
      return rec.as.rec.fields[i];
  mi_errorf(loc, "field '%s' not found in record '%s'", name, rec.as.rec.tag);
  exit(1);
}
static MiVal mi_field(MiVal rec, const char *name) { return mi_field_loc(rec, name, NULL); }

static MiVal mi_apply(MiVal f, MiVal arg);
static MiVal mi_force(MiVal v, void *unused);
static inline int64_t mi_truthy(MiVal v);

// ── Printing ──
static int mi_is_cons_list(MiVal v);

// Printing uses the same formatter as toString (mi_format_val_buf), so a
// value prints exactly as its string conversion reads.
static void mi_format_val_buf(MiVal v, char **buf, int *len, int *cap);
static void mi_fput_val(FILE *f, MiVal v) {
  v = mi_force(v, NULL);
  if (v.type == MI_STRING) { fwrite(v.as.str.data, 1, v.as.str.len, f); return; }
  int len = 0, cap = 256; char *buf = mi_safe_malloc(cap); buf[0] = 0;
  mi_format_val_buf(v, &buf, &len, &cap);
  fwrite(buf, 1, len, f); free(buf);
}
static void mi_print_val(MiVal v) { mi_fput_val(stdout, v); }
static int mi_is_cons_list(MiVal v) {
  // Iterative (long lists must not recurse); forces lazy tails, which
  // printing the list would force anyway.
  for (;;) {
    if (v.type != MI_RECORD) return 0;
    if (strcmp(v.as.rec.tag, "Nil") == 0) return v.as.rec.nfields == 0;
    if (strcmp(v.as.rec.tag, "Cons") != 0 || v.as.rec.nfields != 2) return 0;
    v = mi_force(v.as.rec.fields[1], NULL);
  }
}
// (a line is one write: lines printed by tasks running at once don't mix)
static void mi_fput_line(FILE *f, MiVal v) {
  v = mi_force(v, NULL);
  int len = 0, cap = 256; char *buf;
  if (v.type == MI_STRING) {
    len = v.as.str.len; buf = mi_safe_malloc((size_t)len + 1);
    memcpy(buf, v.as.str.data, (size_t)len);
  } else {
    buf = mi_safe_malloc(cap); buf[0] = 0;
    mi_format_val_buf(v, &buf, &len, &cap);
    if (len + 1 >= cap) buf = mi_safe_realloc(buf, (size_t)len + 2);
  }
  buf[len++] = '\n';
  fwrite(buf, 1, len, f); free(buf);
}
static void mi_println_val(MiVal v) { mi_fput_line(stdout, v); }

// ── Application ──
// Tail calls through function values (whose target is only known at run
// time) don't grow the C stack: in tail position the generated code returns
// an MI_TAILCALL marker with the call left pending in mi_tc_fn/mi_tc_arg,
// and the caller waiting for the result (mi_apply, or mi_resolve after a
// direct call) makes the call in a loop. A marker is only ever returned
// straight up to such a caller, never stored.
static MiVal mi_tailcall(MiVal f, MiVal arg) {
  mi_tc_fn = f; mi_tc_arg = arg;
  MiVal m; m.type = MI_TAILCALL; m.as.i = 0;
  return m;
}
static MiVal mi_apply(MiVal f, MiVal arg) {
  // (the function stays a root while it runs: its closure environment is
  // read after calls that may collect, so it must be kept up to date)
  int rc = mi_gc_root_count;
  mi_gc_root_push(&f);
  for (;;) {
    f = mi_force(f, NULL);
    if (f.type != MI_NATIVE) mi_error(NULL, "apply on non-function");
    MiVal r = f.as.native.fn(arg, f.as.native.env);
    if (r.type != MI_TAILCALL) { mi_gc_root_count = rc; return r; }
    f = mi_tc_fn; arg = mi_tc_arg;
    mi_tc_fn = mi_int(0); mi_tc_arg = mi_int(0);
  }
}
// The result of a direct call: makes the call it left pending, if any
static inline MiVal mi_resolve(MiVal v) {
  if (v.type != MI_TAILCALL) return v;
  MiVal f = mi_tc_fn, a = mi_tc_arg;
  mi_tc_fn = mi_int(0); mi_tc_arg = mi_int(0);
  return mi_apply(f, a);
}

// ── Force thunk ──
static inline MiVal mi_whnf(MiVal v) { return (v.type == MI_THUNK || v.type == MI_TAILCALL) ? mi_force(v, NULL) : v; }

static MiVal mi_force_slow(MiVal v);
static MiVal mi_force(MiVal v, void *unused) {
  (void)unused;
  if (__builtin_expect(v.type != MI_THUNK && v.type != MI_TAILCALL, 1)) return v;
  return mi_force_slow(v);
}
static MiVal mi_force_slow(MiVal v) {
  // A thunk may evaluate to another thunk (e.g. `~acc` where acc is itself
  // lazy), so keep forcing until we reach a value.
  // (a thunk stays a root while it runs, as a function does in mi_apply)
  int rc = mi_gc_root_count;
  MiVal t = mi_int(0);
  mi_gc_root_push(&t);
  for (;;) {
    if (v.type == MI_THUNK) { t = v; v = v.as.native.fn(mi_int(0), v.as.native.env); }
    else if (v.type == MI_TAILCALL) v = mi_resolve(v);
    else { mi_gc_root_count = rc; return v; }
  }
}

// ── Structural equality ──
// (True: 1, False: 0; anything else: -1)
static int mi_bool_tag(MiVal v) {
  if (v.type != MI_RECORD || v.as.rec.nfields != 0 || !v.as.rec.tag) return -1;
  if (strcmp(v.as.rec.tag, "True") == 0) return 1;
  if (strcmp(v.as.rec.tag, "False") == 0) return 0;
  return -1;
}
// (a True or False pattern on a number: is it 1, or 0)
static inline int mi_bool_int_is(MiVal v, int n) {
  v = mi_force(v, NULL);
  if (v.type == MI_INT) return v.as.i == n;
  if (v.type == MI_SIZED_INT) return !v.as.sized.is_big && v.as.sized.i == n;
  return 0;
}
static int mi_vals_equal(MiVal a, MiVal b);
static int mi_vals_equal(MiVal a, MiVal b) {
  a = mi_force(a, NULL); b = mi_force(b, NULL);
  if ((a.type == MI_INT || a.type == MI_SIZED_INT) && (b.type == MI_INT || b.type == MI_SIZED_INT)) {
    int a_big = (a.type == MI_SIZED_INT && a.as.sized.is_big);
    int b_big = (b.type == MI_SIZED_INT && b.as.sized.is_big);
    if (a_big || b_big) {
      MiBignum *ba = a_big ? a.as.sized.big : mi_bn_from_i64((a.type == MI_SIZED_INT) ? a.as.sized.i : a.as.i);
      MiBignum *bb = b_big ? b.as.sized.big : mi_bn_from_i64((b.type == MI_SIZED_INT) ? b.as.sized.i : b.as.i);
      return mi_bn_cmp(ba, bb) == 0;
    }
    int64_t va = (a.type == MI_SIZED_INT) ? a.as.sized.i : a.as.i;
    int64_t vb = (b.type == MI_SIZED_INT) ? b.as.sized.i : b.as.i;
    return va == vb;
  }
  // Mixed numbers compare by value, as < does (1 == 1.0)
  #define MI_IS_NUM(t) ((t) == MI_INT || (t) == MI_SIZED_INT || (t) == MI_FLOAT || (t) == MI_FLOAT32)
  if (a.type != b.type && MI_IS_NUM(a.type) && MI_IS_NUM(b.type))
    return mi_to_float(a) == mi_to_float(b);
  // True is 1 and False is 0, to == (comparisons give 1 or 0)
  if (a.type == MI_RECORD && MI_IS_NUM(b.type) && mi_bool_tag(a) >= 0) return mi_to_float(b) == (double)mi_bool_tag(a);
  if (b.type == MI_RECORD && MI_IS_NUM(a.type) && mi_bool_tag(b) >= 0) return mi_to_float(a) == (double)mi_bool_tag(b);
  #undef MI_IS_NUM
  if (a.type != b.type) return 0;
  switch (a.type) {
    case MI_INT: return a.as.i == b.as.i;
    case MI_FLOAT: return a.as.f == b.as.f;
    case MI_FLOAT32: return a.as.f32 == b.as.f32;
    case MI_STRING: return a.as.str.len == b.as.str.len && memcmp(a.as.str.data, b.as.str.data, a.as.str.len) == 0;
    case MI_RECORD:
      if (strcmp(a.as.rec.tag, b.as.rec.tag) != 0 || a.as.rec.nfields != b.as.rec.nfields) return 0;
      for (int i = 0; i < a.as.rec.nfields; i++) {
        if (strcmp(a.as.rec.names[i], b.as.rec.names[i]) != 0) return 0;
        if (!mi_vals_equal(a.as.rec.fields[i], b.as.rec.fields[i])) return 0;
      }
      return 1;
    case MI_POINTER: return a.as.ptr == b.as.ptr;
    case MI_MANAGED: return mi_raw_ptr(a) == mi_raw_ptr(b);
    default: return 0;
  }
}

// ── Arithmetic ──
static const char *mi_type_name(MiVal v) {
  switch (v.type) {
    case MI_INT: case MI_SIZED_INT: return "Int";
    case MI_FLOAT: case MI_FLOAT32: return "Float";
    case MI_STRING: return "String";
    case MI_RECORD: return (v.as.rec.tag && v.as.rec.tag[0]) ? v.as.rec.tag : "record";
    case MI_THUNK: case MI_NATIVE: return "function";
    case MI_POINTER: case MI_MANAGED: return "pointer";
    default: return "value";
  }
}
static int mi_is_numeric(MiVal v) {
  return v.type == MI_INT || v.type == MI_SIZED_INT || v.type == MI_FLOAT || v.type == MI_FLOAT32;
}
static MI_NORETURN void mi_binop_type_error(const char *op, MiVal a, MiVal b) {
  mi_errorf(NULL, "type error: cannot apply operator %s to %s and %s", op, mi_type_name(a), mi_type_name(b));
}
// Integer power by squaring on bignums (exponent must be >= 0)
static MiBignum *mi_bn_pow(MiBignum *base, int64_t e) {
  MiBignum *r = mi_bn_from_i64(1);
  while (e > 0) {
    if (e & 1) r = mi_bn_mul(r, base);
    e >>= 1;
    if (e > 0) base = mi_bn_mul(base, base);
  }
  return r;
}
static double mi_float_pow(double b, int64_t e) {
  int neg = e < 0; uint64_t ue = neg ? (uint64_t)(-(e + 1)) + 1 : (uint64_t)e;
  double r = 1.0;
  while (ue > 0) { if (ue & 1) r *= b; ue >>= 1; if (ue > 0) b *= b; }
  return neg ? 1.0 / r : r;
}
static int mi_is_int_val(MiVal v) { return v.type == MI_INT || v.type == MI_SIZED_INT; }
static int64_t mi_int_val_i64(MiVal v) {
  if (v.type == MI_SIZED_INT) return v.as.sized.is_big ? mi_bn_to_i64(v.as.sized.big) : v.as.sized.i;
  return v.as.i;
}
static int mi_int_val_is_zero(MiVal v) {
  if (v.type == MI_SIZED_INT) return v.as.sized.is_big ? mi_bn_is_zero(v.as.sized.big) : v.as.sized.i == 0;
  return v.as.i == 0;
}
static int mi_int_val_is_neg(MiVal v) {
  if (v.type == MI_SIZED_INT) return v.as.sized.is_big ? v.as.sized.big->sign : v.as.sized.i < 0;
  return v.as.i < 0;
}
static MI_NORETURN void mi_div_zero(void) { mi_error(NULL, "division by zero"); }
static MI_NORETURN void mi_neg_exponent(void) { mi_error(NULL, "negative exponent in integer **"); }
// Numeric MiVal -> double (type error for non-numbers)
static double mi_as_double(MiVal v) {
  if (!mi_is_numeric(v)) mi_errorf(NULL, "type error: expected a number, got %s", mi_type_name(v));
  return mi_to_float(v);
}
static int mi_str_cmp(MiVal a, MiVal b);
static MiVal mi_binop(const char *op, MiVal a, MiVal b) {
  a = mi_force(a, NULL); b = mi_force(b, NULL);
  if (strcmp(op, ":") == 0) return mi_cons(a, b);
  if (strcmp(op, "==") == 0) return mi_int(mi_vals_equal(a, b));
  if (strcmp(op, "/=") == 0) return mi_int(!mi_vals_equal(a, b));
  if (a.type == MI_STRING && b.type == MI_STRING) {
    if (strcmp(op, "+") == 0) {
      int la = a.as.str.len, lb = b.as.str.len;
      char *r = mi_alloc(la + lb + 1); memcpy(r, a.as.str.data, la); memcpy(r+la, b.as.str.data, lb); r[la+lb] = '\0';
      MiVal v; v.type = MI_STRING; v.as.str.data = r; v.as.str.len = la + lb; return v;
    }
    int cmp = mi_str_cmp(a, b);
    if (strcmp(op, "<") == 0) return mi_int(cmp < 0);
    if (strcmp(op, ">") == 0) return mi_int(cmp > 0);
    if (strcmp(op, "<=") == 0) return mi_int(cmp <= 0);
    if (strcmp(op, ">=") == 0) return mi_int(cmp >= 0);
    mi_binop_type_error(op, a, b);
  }
  if (!mi_is_numeric(a) || !mi_is_numeric(b)) mi_binop_type_error(op, a, b);
  if (a.type == MI_FLOAT || b.type == MI_FLOAT) {
    double fa = mi_to_float(a), fb = mi_to_float(b);
    if (strcmp(op, "+") == 0) return mi_float(fa + fb);
    if (strcmp(op, "-") == 0) return mi_float(fa - fb);
    if (strcmp(op, "*") == 0) return mi_float(fa * fb);
    if (strcmp(op, "/") == 0) return mi_float(fa / fb);
    if (strcmp(op, "**") == 0 && mi_is_int_val(b)) return mi_float(mi_float_pow(fa, mi_int_val_i64(b)));
    if (strcmp(op, "**") == 0) return mi_float(pow(fa, fb));
    if (strcmp(op, "<") == 0) return mi_int(fa < fb);
    if (strcmp(op, ">") == 0) return mi_int(fa > fb);
    if (strcmp(op, "<=") == 0) return mi_int(fa <= fb);
    if (strcmp(op, ">=") == 0) return mi_int(fa >= fb);
    mi_binop_type_error(op, a, b);
  }
  if (a.type == MI_FLOAT32 || b.type == MI_FLOAT32) {
    float fa = mi_to_float32(a), fb = mi_to_float32(b);
    if (strcmp(op, "+") == 0) return mi_float32(fa + fb);
    if (strcmp(op, "-") == 0) return mi_float32(fa - fb);
    if (strcmp(op, "*") == 0) return mi_float32(fa * fb);
    if (strcmp(op, "/") == 0) return mi_float32(fa / fb);
    if (strcmp(op, "**") == 0 && mi_is_int_val(b)) return mi_float32((float)mi_float_pow((double)fa, mi_int_val_i64(b)));
    if (strcmp(op, "**") == 0) return mi_float32(powf(fa, fb));
    if (strcmp(op, "<") == 0) return mi_int(fa < fb);
    if (strcmp(op, ">") == 0) return mi_int(fa > fb);
    if (strcmp(op, "<=") == 0) return mi_int(fa <= fb);
    if (strcmp(op, ">=") == 0) return mi_int(fa >= fb);
    mi_binop_type_error(op, a, b);
  }
  // Both operands are integers from here on.
  int is_div = (strcmp(op, "/") == 0 || strcmp(op, "%") == 0);
  if (is_div && mi_int_val_is_zero(b)) mi_div_zero();
  if (strcmp(op, "**") == 0 && mi_int_val_is_neg(b)) mi_neg_exponent();
  if (a.type == MI_SIZED_INT || b.type == MI_SIZED_INT) {
    // An arbitrary-precision (width 0) operand behaves like a plain Int: the
    // fixed-width operand decides the result's width and signedness.
    int a_fixed = a.type == MI_SIZED_INT && a.as.sized.width != 0;
    int b_fixed = b.type == MI_SIZED_INT && b.as.sized.width != 0;
    int w = a_fixed ? a.as.sized.width : b_fixed ? b.as.sized.width : 0;
    int s = a_fixed ? a.as.sized.is_signed : b_fixed ? b.as.sized.is_signed : 1;
    if (a_fixed && b_fixed) {
      w = (a.as.sized.width > b.as.sized.width) ? a.as.sized.width : b.as.sized.width;
      s = a.as.sized.is_signed || b.as.sized.is_signed;
    }
    int a_big = (a.type == MI_SIZED_INT && a.as.sized.is_big);
    int b_big = (b.type == MI_SIZED_INT && b.as.sized.is_big);
    // If either is bignum or width==0 (arbitrary precision), use bignum path
    // (fixed-width results are then wrapped back to the width)
    if (a_big || b_big || w == 0) {
      MiBignum *ba = a_big ? a.as.sized.big : mi_bn_from_i64(mi_int_val_i64(a));
      MiBignum *bb = b_big ? b.as.sized.big : mi_bn_from_i64(mi_int_val_i64(b));
      MiBignum *res = NULL;
      if (strcmp(op, "+") == 0) res = mi_bn_add(ba, bb);
      else if (strcmp(op, "-") == 0) res = mi_bn_sub(ba, bb);
      else if (strcmp(op, "*") == 0) res = mi_bn_mul(ba, bb);
      else if (strcmp(op, "/") == 0) res = mi_bn_div(ba, bb);
      else if (strcmp(op, "%") == 0) res = mi_bn_mod(ba, bb);
      else if (strcmp(op, "**") == 0) {
        if (w != 0) {  // only the low 64 bits matter: square-and-multiply mod 2^64
          uint64_t base = mi_bn_low64(ba), acc = 1;
          for (int64_t e = b_big ? mi_bn_to_i64(bb) : mi_int_val_i64(b); e > 0; e >>= 1) { if (e & 1) acc *= base; base *= base; }
          return mi_sized_wrap(acc, w, s);
        }
        res = mi_bn_pow(ba, b_big ? mi_bn_to_i64(bb) : mi_int_val_i64(b));
      }
      if (res) return w ? mi_sized_wrap(mi_bn_low64(res), w, s) : mi_sized_big(res, s);
      if (strcmp(op, "<") == 0) return mi_int(mi_bn_cmp(ba, bb) < 0);
      if (strcmp(op, ">") == 0) return mi_int(mi_bn_cmp(ba, bb) > 0);
      if (strcmp(op, "<=") == 0) return mi_int(mi_bn_cmp(ba, bb) <= 0);
      if (strcmp(op, ">=") == 0) return mi_int(mi_bn_cmp(ba, bb) >= 0);
      mi_binop_type_error(op, a, b);
    }
    // Fixed-width path: wrap via unsigned arithmetic (no C UB), then clamp to width
    int64_t ia = mi_int_val_i64(a), ib = mi_int_val_i64(b);
    int64_t r;
    if (strcmp(op, "+") == 0) r = (int64_t)((uint64_t)ia + (uint64_t)ib);
    else if (strcmp(op, "-") == 0) r = (int64_t)((uint64_t)ia - (uint64_t)ib);
    else if (strcmp(op, "*") == 0) r = (int64_t)((uint64_t)ia * (uint64_t)ib);
    else if (strcmp(op, "/") == 0) r = (ib == -1) ? (int64_t)(0 - (uint64_t)ia) : ia / ib;
    else if (strcmp(op, "%") == 0) r = (ib == -1) ? 0 : ia % ib;
    else if (strcmp(op, "**") == 0) {
      uint64_t base = (uint64_t)ia, acc = 1;
      for (int64_t e = ib; e > 0; e >>= 1) { if (e & 1) acc *= base; base *= base; }
      r = (int64_t)acc;
    }
    else if (strcmp(op, "<") == 0) return mi_int(ia < ib);
    else if (strcmp(op, ">") == 0) return mi_int(ia > ib);
    else if (strcmp(op, "<=") == 0) return mi_int(ia <= ib);
    else if (strcmp(op, ">=") == 0) return mi_int(ia >= ib);
    else mi_binop_type_error(op, a, b);
    return mi_sized_wrap((uint64_t)r, w, s);
  }
  int64_t ia = a.as.i, ib = b.as.i;
  // Overflow-detecting arithmetic for plain ints (auto-promote to bignum)
  if (strcmp(op, "+") == 0) { int64_t r; if (__builtin_add_overflow(ia, ib, &r)) { return mi_sized_big(mi_bn_add(mi_bn_from_i64(ia), mi_bn_from_i64(ib)), 1); } return mi_int(r); }
  if (strcmp(op, "-") == 0) { int64_t r; if (__builtin_sub_overflow(ia, ib, &r)) { return mi_sized_big(mi_bn_sub(mi_bn_from_i64(ia), mi_bn_from_i64(ib)), 1); } return mi_int(r); }
  if (strcmp(op, "*") == 0) { int64_t r; if (__builtin_mul_overflow(ia, ib, &r)) { return mi_sized_big(mi_bn_mul(mi_bn_from_i64(ia), mi_bn_from_i64(ib)), 1); } return mi_int(r); }
  if (strcmp(op, "/") == 0) { if (ia == INT64_MIN && ib == -1) return mi_sized_big(mi_bn_neg(mi_bn_from_i64(ia)), 1); return mi_int(ia / ib); }
  if (strcmp(op, "%") == 0) { if (ib == -1) return mi_int(0); return mi_int(ia % ib); }
  if (strcmp(op, "**") == 0) return mi_sized_big(mi_bn_pow(mi_bn_from_i64(ia), ib), 1);
  if (strcmp(op, "<") == 0) return mi_int(ia < ib);
  if (strcmp(op, ">") == 0) return mi_int(ia > ib);
  if (strcmp(op, "<=") == 0) return mi_int(ia <= ib);
  if (strcmp(op, ">=") == 0) return mi_int(ia >= ib);
  mi_errorf(NULL, "unknown operator: %s", op);
}

// ── Built-ins ──
static inline int64_t mi_truthy(MiVal v) {
  if (__builtin_expect(v.type == MI_INT, 1)) return v.as.i != 0;
  switch (v.type) {
    case MI_INT:    return v.as.i != 0;
    case MI_SIZED_INT: return v.as.sized.is_big ? !mi_bn_is_zero(v.as.sized.big) : v.as.sized.i != 0;
    case MI_FLOAT:  return v.as.f != 0.0;
    case MI_FLOAT32: return v.as.f32 != 0.0f;
    case MI_STRING: return v.as.str.len != 0;
    case MI_RECORD:
      if (v.as.rec.nfields != 0) return 1;
      if (strcmp(v.as.rec.tag, "False") == 0) return 0;
      if (strcmp(v.as.rec.tag, "Nil") == 0) return 0;
      if (strcmp(v.as.rec.tag, "Nothing") == 0) return 0;
      return 1;
    default: return 1;
  }
}
static MiVal mi_builtin_truthy(MiVal v, void *e) { (void)e; return mi_int(mi_truthy(v)); }
static MiVal mi_builtin_print(MiVal v, void *e) { (void)e; MI_NO_PAR("print"); mi_print_val(v); return mi_int(0); }
static MiVal mi_builtin_println(MiVal v, void *e) { (void)e; MI_NO_PAR("println"); mi_println_val(v); return mi_int(0); }
// stderr: flush stdout first so interleaved output keeps its order
static MiVal mi_builtin_eprint(MiVal v, void *e) { (void)e; MI_NO_PAR("eprint"); fflush(stdout); mi_fput_val(stderr, v); return mi_int(0); }
static MiVal mi_builtin_eprintln(MiVal v, void *e) { (void)e; MI_NO_PAR("eprintln"); fflush(stdout); mi_fput_line(stderr, v); return mi_int(0); }

// if: 3-arg curried
struct mi_if_env2 { MiVal cond; MiVal then_val; };
static MiVal mi_builtin_if3(MiVal else_val, void *env) {
  struct mi_if_env2 *e = (struct mi_if_env2 *)env;
  if (mi_truthy(e->cond)) return e->then_val;
  return else_val;
}
struct mi_if_env1 { MiVal cond; };
static MiVal mi_builtin_if2(MiVal then_val, void *env) {
  struct mi_if_env1 *e = (struct mi_if_env1 *)env;
  struct mi_if_env2 *e2 = mi_nenv_alloc(sizeof(struct mi_if_env2));
  e2->cond = e->cond; e2->then_val = then_val;
  return mi_native_env_n(mi_builtin_if3, e2, (int)(sizeof(*e2) / sizeof(MiVal)));
}
static MiVal mi_builtin_if(MiVal cond, void *env) {
  (void)env; struct mi_if_env1 *e = mi_nenv_alloc(sizeof(struct mi_if_env1));
  e->cond = cond; return mi_native_env_n(mi_builtin_if2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// ── par: evaluate two values at once ──
// par a b is (a, b), with a evaluated on a worker thread while b is
// evaluated here. Each half runs in a fresh heap; the heap that called par
// waits, unchanged, until both are done and then adopts their memory (no
// copying). With no idle worker, a and b are simply evaluated in turn.

// A heap's memory, handed from a finished half to the heap adopting it
typedef struct {
  MiArenaBlock *arena; size_t arena_total;
  MiNenvNode *nenv_list;
  MiGcManaged *managed, *pending_final;
} MiHeapPkg;
// The state of the heap a thread leaves while it evaluates a half
typedef struct {
  MiArena arena; size_t total, gc_next;
  MiArenaBlock *old_first; size_t old_total, old_next;
  MiNenvNode *nenv_old; MiGcManaged *managed_old;
  MiNenvNode *nenv_list;
  MiGcManaged *managed, *pending_final;
  int heap_id, is_main, root_base, epoch;
  MiFrozen *frozen;
} MiHeapSave;

static void mi_heap_enter(MiHeapSave *sv) {
  sv->arena = mi_arena; sv->total = mi_arena_total; sv->gc_next = mi_arena_gc_next;
  sv->old_first = mi_old_first; sv->old_total = mi_old_total; sv->old_next = mi_old_next;
  sv->nenv_old = mi_nenv_old; sv->managed_old = mi_managed_old;
  mi_old_first = NULL; mi_old_total = 0; mi_old_next = 0; mi_nenv_old = NULL; mi_managed_old = NULL;
  sv->nenv_list = mi_nenv_list;
  sv->managed = mi_gc_managed_list; sv->pending_final = mi_gc_pending_final;
  sv->heap_id = mi_heap_id; sv->is_main = mi_heap_is_main;
  sv->root_base = mi_gc_root_base; sv->epoch = mi_gc_epoch; sv->frozen = mi_frozen;
  mi_arena.head = NULL; mi_arena_total = 0;
  mi_arena_gc_next = mi_gc_stress ? mi_gc_stress : MI_PAR_GC_THRESHOLD;
  mi_nenv_list = NULL;
  mi_gc_managed_list = NULL; mi_gc_pending_final = NULL;
  mi_heap_id = __atomic_add_fetch(&mi_heap_next_id, 1, __ATOMIC_RELAXED);
  mi_heap_is_main = 0;
  mi_gc_root_base = mi_gc_root_count;
  mi_par_depth++;
}
static void mi_heap_leave(MiHeapSave *sv, MiHeapPkg *out) {
  out->arena = mi_arena.head; out->arena_total = mi_arena_total + mi_old_total;
  out->nenv_list = mi_nenv_list;
  out->managed = mi_gc_managed_list; out->pending_final = mi_gc_pending_final;
  mi_arena = sv->arena; mi_arena_total = sv->total; mi_arena_gc_next = sv->gc_next;
  mi_old_first = sv->old_first; mi_old_total = sv->old_total; mi_old_next = sv->old_next;
  mi_nenv_old = sv->nenv_old; mi_managed_old = sv->managed_old;
  mi_nenv_list = sv->nenv_list;
  mi_gc_managed_list = sv->managed; mi_gc_pending_final = sv->pending_final;
  mi_heap_id = sv->heap_id; mi_heap_is_main = sv->is_main;
  mi_gc_root_base = sv->root_base; mi_gc_epoch = sv->epoch; mi_frozen = sv->frozen;
  mi_par_depth--;
}
// The current heap takes over a finished half's memory: its arena blocks,
// closure environments and managed pointers become this heap's own.
static void mi_heap_adopt(MiHeapPkg *p) {
  if (p->arena && mi_arena.head && mi_arena.head == mi_old_first) {
    // (what is adopted is young: it goes in front of the old blocks)
    MiArenaBlock *b = mi_block_get();
    b->data = (char*)(b + 1); b->used = 0; b->cap = MI_ARENA_BLOCK_SIZE;
    b->next = mi_arena.head; mi_arena.head = b;
  }
  if (p->arena) {
    // (behind this heap's current block, which allocation goes on filling;
    // counted whole, so that many small heaps adopted bring a collection
    // as soon as the memory they hold calls for one)
    MiArenaBlock *tail = p->arena;
    size_t held = tail->cap;
    while (tail->next) { tail = tail->next; held += tail->cap; }
    if (mi_arena.head) { tail->next = mi_arena.head->next; mi_arena.head->next = p->arena; }
    else mi_arena.head = p->arena;
    mi_arena_total += held > p->arena_total ? held : p->arena_total;
  }
  if (p->nenv_list) {
    MiNenvNode *n = p->nenv_list;
    for (;;) { ((int*)n->raw)[1] = mi_heap_id; if (!n->next) break; n = n->next; }
    n->next = mi_nenv_list; mi_nenv_list = p->nenv_list;
  }
  MiGcManaged **mlists[2] = { &p->managed, &p->pending_final };
  MiGcManaged **mdests[2] = { &mi_gc_managed_list, &mi_gc_pending_final };
  for (int k = 0; k < 2; k++) {
    MiGcManaged *m = *mlists[k];
    if (!m) continue;
    for (;;) { m->owner = mi_heap_id; if (!m->gc_next) break; m = m->gc_next; }
    m->gc_next = *mdests[k]; *mdests[k] = *mlists[k];
  }
}

static const char *mi_names_pair[] = { "_0", "_1" };
static MiVal mi_pair(MiVal a, MiVal b) {
  MiVal f[2]; f[0] = a; f[1] = b;
  return mi_make_rec_s("", 2, mi_names_pair, f);
}

#ifdef MI_THREADS
#include <pthread.h>
#ifndef _WIN32
#include <sys/resource.h>
#endif
typedef struct {
  MiVal thunk, result; MiHeapPkg heap; MiFrozen *frozen;
  int done; pthread_mutex_t mu; pthread_cond_t cv;
} MiParTask;
typedef struct {
  pthread_t th; pthread_mutex_t mu; pthread_cond_t cv;
  MiParTask *task; int busy;
} MiWorker;
MI_SHARED MiWorker *mi_workers MI_INIT(NULL);
// threads get a stack as large as the main thread's
static size_t mi_thread_stack_size(void) {
  size_t stack = 8u << 20;
#ifdef _WIN32
  return stack;
#else
  struct rlimit rl;
  if (getrlimit(RLIMIT_STACK, &rl) == 0) {
    if (rl.rlim_cur == RLIM_INFINITY) stack = 1u << 30;
    else if (rl.rlim_cur > stack) stack = rl.rlim_cur;
  }
  if (stack > (1u << 30)) stack = 1u << 30;
  return stack;
#endif
}
static void mi_thread_signal_stack(void) {
#if (defined(__unix__) || defined(__APPLE__)) && !defined(MI_NO_CRASH_HANDLER)
  // (the crash handler runs on this thread's own signal stack)
  stack_t ss; ss.ss_sp = mi_safe_malloc(65536); ss.ss_size = 65536; ss.ss_flags = 0;
  sigaltstack(&ss, NULL);
#endif
}
MI_SHARED int mi_nworkers MI_INIT(0);
MI_SHARED pthread_once_t mi_workers_once MI_INIT(PTHREAD_ONCE_INIT);

static void *mi_worker_main(void *arg) {
  MiWorker *w = (MiWorker*)arg;
  mi_thread_signal_stack();
  mi_heap_is_main = 0;
  for (;;) {
    pthread_mutex_lock(&w->mu);
    while (!w->task) pthread_cond_wait(&w->cv, &w->mu);
    MiParTask *t = w->task;
    pthread_mutex_unlock(&w->mu);
    // a fresh heap for the task (this thread's own state is empty between tasks)
    MiHeapSave sv; mi_heap_enter(&sv);
    mi_frozen = t->frozen;
    MiVal r = mi_force(t->thunk, NULL);
    mi_heap_leave(&sv, &t->heap);
    t->result = r;
    pthread_mutex_lock(&w->mu); w->task = NULL; pthread_mutex_unlock(&w->mu);
    pthread_mutex_lock(&t->mu); t->done = 1; pthread_cond_signal(&t->cv); pthread_mutex_unlock(&t->mu);
    __atomic_store_n(&w->busy, 0, __ATOMIC_RELEASE);
  }
  return NULL;
}
static void mi_workers_start(void) {
  long n = 0;
  const char *env = getenv("MILANG_THREADS");
  if (env && *env) n = atol(env);
  else n = milang_sys_cpu_count();
  if (n < 1) n = 1;
  mi_nworkers = (int)n - 1;   // the calling thread works too
  if (mi_nworkers <= 0) { mi_nworkers = 0; return; }
  pthread_attr_t attr; pthread_attr_init(&attr);
  pthread_attr_setstacksize(&attr, mi_thread_stack_size());
  pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
  mi_workers = mi_safe_calloc((size_t)mi_nworkers, sizeof(MiWorker));
  for (int i = 0; i < mi_nworkers; i++) {
    MiWorker *w = &mi_workers[i];
    pthread_mutex_init(&w->mu, NULL); pthread_cond_init(&w->cv, NULL);
    if (pthread_create(&w->th, &attr, mi_worker_main, w) != 0) { mi_nworkers = i; break; }
  }
  pthread_attr_destroy(&attr);
}
static MiWorker *mi_claim_worker(void) {
  pthread_once(&mi_workers_once, mi_workers_start);
  for (int i = 0; i < mi_nworkers; i++) {
    if (__atomic_load_n(&mi_workers[i].busy, __ATOMIC_RELAXED)) continue;
    if (__atomic_exchange_n(&mi_workers[i].busy, 1, __ATOMIC_ACQUIRE) == 0) return &mi_workers[i];
  }
  return NULL;
}
#endif

static MiVal mi_par(MiVal a, MiVal b) {
#ifdef MI_THREADS
  MiWorker *w = mi_claim_worker();
  if (w) {
    MiParTask t; memset(&t, 0, sizeof t);
    // this heap waits, unchanged, while the halves run
    MiFrozen fz = { mi_arena.head, mi_frozen };
    t.thunk = a; t.frozen = &fz;
    pthread_mutex_init(&t.mu, NULL); pthread_cond_init(&t.cv, NULL);
    pthread_mutex_lock(&w->mu); w->task = &t; pthread_cond_signal(&w->cv); pthread_mutex_unlock(&w->mu);
    MiHeapSave sv; mi_heap_enter(&sv);
    mi_frozen = &fz;
    MiTry *tr = mi_try_top; mi_try_top = NULL;   // (an error in a half stops the program)
    MiVal rb = mi_force(b, NULL);
    mi_try_top = tr;
    MiHeapPkg pb; mi_heap_leave(&sv, &pb);
    pthread_mutex_lock(&t.mu);
    while (!t.done) pthread_cond_wait(&t.cv, &t.mu);
    pthread_mutex_unlock(&t.mu);
    pthread_mutex_destroy(&t.mu); pthread_cond_destroy(&t.cv);
    mi_heap_adopt(&t.heap); mi_heap_adopt(&pb);
    return mi_pair(t.result, rb);
  }
#endif
  // no idle worker: one after the other, here (still refusing effects)
  int rc = mi_gc_root_count;
  mi_gc_root_push(&a); mi_gc_root_push(&b);
  mi_par_depth++;
  MiTry *tr = mi_try_top; mi_try_top = NULL;
  a = mi_force(a, NULL);
  b = mi_force(b, NULL);
  mi_try_top = tr;
  mi_par_depth--;
  MiVal r = mi_pair(a, b);
  mi_gc_root_count = rc;
  return r;
}
static MiVal mi_builtin_par2(MiVal b, void *env) { return mi_par(*(MiVal*)env, b); }
static MiVal mi_builtin_par(MiVal a, void *env) {
  (void)env; MiVal *stored = mi_nenv_alloc(sizeof(MiVal)); *stored = a;
  return mi_native_env_n(mi_builtin_par2, stored, 1);
}

// ── Tasks: world.task.spawn and await ──
// spawn f runs f world on a thread of its own, with the world's effects
// allowed. The heap that spawns is sealed first: its memory becomes a
// frozen segment that both it and the task read but neither collects
// (data is never changed once built), and the spawner goes on in a fresh
// heap. await waits for the task and adopts its heap; a segment becomes the
// spawner's own memory again once every task spawned from it has been
// awaited. A task is awaited once, by the task (or main) that spawned it.
typedef struct MiSeg {
  MiFrozen fz;              // (first: the thread's frozen chain links these)
  MiHeapPkg pkg;
  int live;                 // tasks spawned from it, not yet awaited
  int heap_id;              // the id the heap had when it was sealed
  struct MiSeg *down;       // this thread's next older segment
} MiSeg;
MI_SHARED MI_TLS MiSeg *mi_own_segs MI_INIT(NULL);
MI_SHARED MI_TLS int64_t mi_task_self MI_INIT(0);   // 0: main
MI_SHARED MI_TLS MiVal mi_task_world;        // a task's world (main's is a global)
// The running task (NULL: main), and its cancel flag (main's: never set):
// a task checks it where it waits, and at the head of loops
MI_SHARED MI_TLS struct MiTask *mi_task_me MI_INIT(NULL);
MI_SHARED volatile int mi_cancel_never MI_INIT(0);
MI_SHARED MI_TLS volatile int *mi_cancel_flag MI_INIT(&mi_cancel_never);
// (what a task's body set aside as it began: put back as it ends, normally
// or cancelled)
typedef struct {
  MiHeapSave sv; int64_t self; MiVal oldworld; MiTry *oldtry; MiSeg *segs;
  int rc, depth; void *oldme; volatile int *oldflag;
} MiTaskFrame;
typedef struct MiTask {
  MiVal fn, world, result; MiHeapPkg pkg; MiFrozen *frozen; MiSeg *seg;
  int64_t id, spawner; int done;
  int orphans;              // it ended with tasks of its own still running
  volatile int cancel;      // task.cancel asked it to stop
  int cancelled;            // it stopped so
  MiTaskFrame *frame;
#ifndef MI_ASYNC
  jmp_buf jb;               // (where a cancel ends its body)
#endif
#ifdef MI_THREADS
  pthread_mutex_t mu; pthread_cond_t cv;
  // what it waits on, if it waits: cancel wakes it there
  pthread_mutex_t wreg; pthread_mutex_t *wait_mu; pthread_cond_t *wait_cv;
  pthread_mutex_t smu; pthread_cond_t scv;   // (its sleeps)
#endif
} MiTask;
MI_SHARED MiTask **mi_tasks MI_INIT(NULL);
MI_SHARED int64_t mi_tasks_cap MI_INIT(0);
MI_SHARED int64_t mi_tasks_next MI_INIT(1);
#ifdef MI_THREADS
MI_SHARED pthread_mutex_t mi_tasks_mu MI_INIT(PTHREAD_MUTEX_INITIALIZER);
#define MI_TASKS_LOCK() pthread_mutex_lock(&mi_tasks_mu)
#define MI_TASKS_UNLOCK() pthread_mutex_unlock(&mi_tasks_mu)
#else
#define MI_TASKS_LOCK() ((void)0)
#define MI_TASKS_UNLOCK() ((void)0)
#endif

// Seal this heap: its memory becomes a frozen segment, and allocation goes
// on in a fresh heap (with a new id, so collections leave the segment's
// closure environments alone)
static MiSeg *mi_heap_seal(void) {
  MiSeg *g = mi_safe_calloc(1, sizeof(MiSeg));
  g->pkg.arena = mi_arena.head; g->pkg.arena_total = mi_arena_total + mi_old_total;
  g->pkg.nenv_list = mi_nenv_list;
  g->pkg.managed = mi_gc_managed_list; g->pkg.pending_final = mi_gc_pending_final;
  g->heap_id = mi_heap_id;
  g->fz.blocks = mi_arena.head; g->fz.up = mi_frozen;
  g->down = mi_own_segs;
  mi_own_segs = g; mi_frozen = &g->fz;
  mi_arena.head = NULL; mi_arena_total = 0;
  mi_nenv_list = NULL; mi_gc_managed_list = NULL; mi_gc_pending_final = NULL;
  mi_old_first = NULL; mi_old_total = 0; mi_old_next = 0; mi_nenv_old = NULL; mi_managed_old = NULL;
  mi_heap_id = __atomic_add_fetch(&mi_heap_next_id, 1, __ATOMIC_RELAXED);
  return g;
}
// Segments no task reads any more become this heap's own memory again: the
// heap takes the segment's id back, and what it allocated since the seal
// (usually little) joins the segment's memory (which is not walked)
static void mi_heap_unseal(void) {
  while (mi_own_segs && mi_own_segs->live == 0 && mi_frozen == &mi_own_segs->fz) {
    MiSeg *g = mi_own_segs;
    mi_frozen = g->fz.up; mi_own_segs = g->down;
    int id = g->heap_id;
    if (mi_arena.head) {
      MiArenaBlock *b = mi_arena.head;
      while (b->next) b = b->next;
      b->next = g->pkg.arena;
    } else mi_arena.head = g->pkg.arena;
    // (made before what this heap holds, it is old when there is an old part)
    if (mi_old_first) mi_old_total += g->pkg.arena_total;
    else mi_arena_total += g->pkg.arena_total;
    if (mi_nenv_list) {
      MiNenvNode *n = mi_nenv_list;
      for (;;) { ((int*)n->raw)[1] = id; if (!n->next) break; n = n->next; }
      n->next = g->pkg.nenv_list;
    } else mi_nenv_list = g->pkg.nenv_list;
    // (its closure environments and managed pointers are old with its blocks)
    if (mi_old_first && !mi_nenv_old) mi_nenv_old = g->pkg.nenv_list;
    if (mi_old_first && !mi_managed_old) mi_managed_old = g->pkg.managed;
    MiGcManaged **lists[2] = { &mi_gc_managed_list, &mi_gc_pending_final };
    MiGcManaged *theirs[2] = { g->pkg.managed, g->pkg.pending_final };
    for (int k = 0; k < 2; k++) {
      if (*lists[k]) {
        MiGcManaged *m = *lists[k];
        for (;;) { m->owner = id; if (!m->gc_next) break; m = m->gc_next; }
        m->gc_next = theirs[k];
      } else *lists[k] = theirs[k];
    }
    mi_heap_id = id;
    free(g);
  }
}
// (the end of a task's body: r its result)
static void mi_task_end(MiTask *t, MiVal r) {
  MiTaskFrame *fr = t->frame;
  int rc = mi_gc_root_count; mi_gc_root_push(&r);
  // (segments this task sealed become its memory again, except ones a
  // task it never awaited may still read: that one and all older ones stay
  // where they are, for good; a collection meeting their data copies it)
  mi_heap_unseal();
  t->orphans = mi_own_segs != NULL;
  mi_own_segs = NULL;
  mi_gc_root_count = rc;
  mi_own_segs = fr->segs; mi_task_self = fr->self; mi_task_world = fr->oldworld; mi_try_top = fr->oldtry;
  mi_task_me = (MiTask*)fr->oldme; mi_cancel_flag = fr->oldflag;
  mi_par_depth++;
  mi_heap_leave(&fr->sv, &t->pkg);
  t->result = r;
  t->frame = NULL;
}
// (a cancelled task, out of whatever it was doing: as a try's error leaves
// things, at the task's own level, every try within it already unwound)
static void mi_task_end_cancelled(MiTask *t) {
  MiTaskFrame *fr = t->frame;
  mi_gc_root_count = fr->rc;
  mi_tc_fn = mi_int(0); mi_tc_arg = mi_int(0);
  mi_int_fail = 0; mi_arena_small = 0; mi_arena_gc_running = 0;
  mi_par_depth = fr->depth;
  t->cancelled = 1;
  mi_task_end(t, mi_int(0));
}
static void mi_task_body(MiTask *t) {
  MiTaskFrame fr;
  mi_heap_enter(&fr.sv);
  mi_par_depth--;                         // (effects are allowed in a task)
  mi_arena_gc_next = mi_gc_stress ? mi_gc_stress : MI_ARENA_GC_THRESHOLD;
  mi_frozen = t->frozen;
  fr.self = mi_task_self; mi_task_self = t->id;
  fr.oldworld = mi_task_world; mi_task_world = t->world;
  fr.oldtry = mi_try_top; mi_try_top = NULL;
  fr.segs = mi_own_segs; mi_own_segs = NULL;
  fr.oldme = mi_task_me; mi_task_me = t;
  fr.oldflag = mi_cancel_flag; mi_cancel_flag = &t->cancel;
  fr.rc = mi_gc_root_count; fr.depth = mi_par_depth;
  t->frame = &fr;
#ifndef MI_ASYNC
  if (setjmp(t->jb) != 0) { mi_task_end_cancelled(t); return; }
#endif
  mi_task_end(t, mi_force(mi_apply(t->fn, t->world), NULL));
}

#ifdef MI_ASYNC
// ── Tasks taking turns (--threads async, the web) ──
// Without threads, each task is a fiber (emscripten's, through Asyncify):
// tasks share the one thread, and a task gives way to the next only where
// it would wait (await, recv, a send to a full channel, sleep). What a
// thread keeps for itself (MI_TLS) is the running fiber's: it is saved when
// the fiber gives way, and restored when it runs again.
#include <emscripten.h>
#include <emscripten/fiber.h>
#define MI_TLS_VARS(X) \
  X(int, mi_int_fail) X(int, mi_heap_id) X(int, mi_heap_is_main) X(int, mi_par_depth) \
  X(MiArena, mi_arena) X(size_t, mi_arena_total) X(size_t, mi_arena_gc_next) \
  X(int, mi_arena_gc_running) X(int, mi_arena_small) X(MiFrozen*, mi_frozen) \
  X(MiGcManaged*, mi_gc_managed_list) X(MiNenvNode*, mi_nenv_list) X(int, mi_gc_epoch) \
  X(MiArenaBlock*, mi_old_first) X(size_t, mi_old_total) X(size_t, mi_old_next) \
  X(MiNenvNode*, mi_nenv_old) X(MiGcManaged*, mi_managed_old) \
  X(MiTry*, mi_try_top) X(MiGcRange*, mi_gc_old) X(int, mi_gc_old_count) X(int, mi_gc_old_cap) \
  X(MiVal**, mi_gc_roots) X(int, mi_gc_root_count) X(int, mi_gc_root_cap) X(int, mi_gc_root_base) \
  X(MiVal, mi_tc_fn) X(MiVal, mi_tc_arg) X(MiGcManaged*, mi_gc_pending_final) \
  X(int, mi_gc_finalizing) X(MiSeg*, mi_own_segs) X(int64_t, mi_task_self) X(MiVal, mi_task_world) \
  X(struct MiTask*, mi_task_me) X(volatile int*, mi_cancel_flag)
#define MI_TLS_FIELD(type, name) type name;
typedef struct { MI_TLS_VARS(MI_TLS_FIELD) } MiTlsSave;
#define MI_TLS_SAVE(type, name) sv->name = name;
#define MI_TLS_LOAD(type, name) name = sv->name;
static void mi_tls_save(MiTlsSave *sv) { MI_TLS_VARS(MI_TLS_SAVE) }
static void mi_tls_load(const MiTlsSave *sv) { MI_TLS_VARS(MI_TLS_LOAD) }

typedef struct MiFiber {
  emscripten_fiber_t f;
  MiTlsSave tls;
  void *cstack, *astack;
  MiTask *task;             // NULL: main (or a try's body)
  MiTry *try_;              // a try's body: the try
  int finished;             // its task is done: freed by the next fiber to run
  struct MiFiber *next;     // the ring of fibers, in turn
} MiFiber;
// A task's stacks: its C stack (what is not in wasm's own locals: small,
// as the engine's call stack runs out first; an overflow is caught, the
// program built with -sSTACK_OVERFLOW_CHECK=2), and Asyncify's, which keeps
// the task's calls while it waits. Made when the task first runs.
#define MI_FIBER_C_STACK (1u << 20)
#define MI_FIBER_ASYNCIFY_STACK (256u << 10)
MI_SHARED MiFiber mi_main_fiber;
MI_SHARED MiFiber *mi_fiber_cur MI_INIT(NULL);
// (bumped by whatever may let a waiting task go on: a value sent or taken,
// a channel closed, a task done, a sleep over)
MI_SHARED uint64_t mi_async_progress MI_INIT(0);
MI_SHARED int mi_async_sleepers MI_INIT(0);
// (the state a new thread starts with: a new fiber's)
MI_SHARED MiTlsSave mi_tls_fresh;
__attribute__((constructor)) static void mi_async_init(void) { mi_tls_save(&mi_tls_fresh); }

static void mi_fiber_main_init(void) {
  if (mi_fiber_cur) return;
  static char astack[1u << 20];
  emscripten_fiber_init_from_current_context(&mi_main_fiber.f, astack, sizeof astack);
  mi_main_fiber.next = &mi_main_fiber;
  mi_fiber_cur = &mi_main_fiber;
}
static void mi_fiber_entry(void *arg);
static void mi_async_try_entry(void *arg);
static void mi_fiber_alloc(MiFiber *fb) {
  if (posix_memalign(&fb->cstack, 16, MI_FIBER_C_STACK) != 0
      || posix_memalign(&fb->astack, 16, MI_FIBER_ASYNCIFY_STACK) != 0) {
    fprintf(stderr, "milang: out of memory (a task's stack)\n"); abort();
  }
  // (the C stack 16-byte aligned, as the wasm C ABI has it: malloc's 8 is
  // not enough, and code on a misaligned stack goes wrong in odd ways)
  emscripten_fiber_init(&fb->f, fb->try_ ? mi_async_try_entry : mi_fiber_entry, fb,
                        fb->cstack, MI_FIBER_C_STACK, fb->astack, MI_FIBER_ASYNCIFY_STACK);
}
// A finished fiber leaves the ring as it gives way for the last time; the
// fiber that runs next frees it (none can free the stack it runs on)
MI_SHARED MiFiber *mi_fiber_dead MI_INIT(NULL);
static void mi_fiber_reap(void) {
  if (!mi_fiber_dead) return;
  free(mi_fiber_dead->cstack); free(mi_fiber_dead->astack); free(mi_fiber_dead);
  mi_fiber_dead = NULL;
}
// Run the next fiber of the ring; back here when it is this one's turn
// again (never, for a finished one)
static void mi_fiber_next(void) {
  MiFiber *from = mi_fiber_cur, *to = from->next;
  if (to == from) return;
  if (from->finished) {
    MiFiber *p = to; while (p->next != from) p = p->next;
    p->next = to;
    mi_fiber_dead = from;
  }
  if (!to->cstack && to != &mi_main_fiber) mi_fiber_alloc(to);   // (its first turn)
  mi_tls_save(&from->tls);
  mi_tls_load(&to->tls);
  mi_fiber_cur = to;
  emscripten_fiber_swap(&from->f, &to->f);
  mi_fiber_reap();
}
static void mi_task_body(MiTask *t);
static void mi_fiber_entry(void *arg) {
  mi_fiber_reap();
  MiFiber *fb = (MiFiber*)arg;
  mi_heap_is_main = 0;
  mi_task_body(fb->task);
  fb->task->done = 1;
  fb->finished = 1;
  mi_async_progress++;
  // (a fiber's function must not return: it is never run again)
  for (;;) mi_fiber_next();
}
static int mi_async_start(MiTask *t) {
  mi_fiber_main_init();
  MiFiber *fb = mi_safe_calloc(1, sizeof(MiFiber));
  fb->task = t;
  fb->tls = mi_tls_fresh;
  // (after this one in the ring: it runs once this one waits)
  fb->next = mi_fiber_cur->next; mi_fiber_cur->next = fb;
  return 1;
}
// Wait (what: for the message) while the others run. Every task waiting,
// none sleeping, and nothing changed in a whole round: none ever will.
static void mi_async_wait(const char *what) {
  mi_fiber_main_init();
  uint64_t before = mi_async_progress;
  mi_fiber_next();
  if (mi_async_progress == before) {
    if (mi_async_sleepers) emscripten_sleep(1);
    else mi_errorf(NULL, "%s: every task is waiting, and none can go on (a deadlock)", what);
  }
}
// sleep: the other tasks run meanwhile; with none to run, the browser has
// the thread
static void mi_async_sleep(double secs) {
  mi_fiber_main_init();
  double until = milang_sys_time_monotonic() + secs;
  mi_async_sleepers++;
  while (milang_sys_time_monotonic() < until && !*mi_cancel_flag) {
    if (mi_fiber_cur->next == mi_fiber_cur) {
      double ms = (until - milang_sys_time_monotonic()) * 1000.0;
      if (ms > 0) emscripten_sleep((unsigned)(ms + 0.5));
    } else {
      uint64_t before = mi_async_progress;
      mi_fiber_next();
      if (mi_async_progress == before) emscripten_sleep(1);
    }
  }
  mi_async_sleepers--;
  mi_async_progress++;
}

// (wait a little while the others run, as a sleeper: never a deadlock)
static void mi_async_pause(void) {
  mi_fiber_main_init();
  mi_async_sleepers++;
  uint64_t before = mi_async_progress;
  mi_fiber_next();
  if (mi_async_progress == before) emscripten_sleep(1);
  mi_async_sleepers--;
}

// try f: f's body goes on in a fiber of its own, from where this one is
// (a copy of its state), while this one waits; an error ends that fiber,
// as a jump would end the body. Either way this one goes on from the state
// the body ended in (handoff), as after the jump.
static MI_NORETURN void mi_async_try_end(MiTry *t) {
  mi_tls_save((MiTlsSave*)t->handoff);
  t->done = 1;
  mi_fiber_cur->finished = 1;
  mi_async_progress++;
  for (;;) mi_fiber_next();
}
static MI_NORETURN void mi_async_try_fail(void) {
  mi_try_top->failed = 1;
  mi_async_try_end(mi_try_top);
}
static void mi_async_try_entry(void *arg) {
  mi_fiber_reap();
  MiTry *t = ((MiFiber*)arg)->try_;
  t->res = mi_force(mi_apply(t->fn, t->world), NULL);
  mi_async_try_end(t);
}
static void mi_async_try(MiTry *t) {
  mi_fiber_main_init();
  MiFiber *fb = mi_safe_calloc(1, sizeof(MiFiber));
  fb->try_ = t;
  t->done = 0; t->failed = 0;
  t->handoff = mi_safe_malloc(sizeof(MiTlsSave));
  mi_tls_save(&fb->tls);
  fb->next = mi_fiber_cur->next; mi_fiber_cur->next = fb;
  // (an error here while it waits is the enclosing try's, not this one's)
  mi_try_top = t->up;
  while (!t->done) mi_async_wait("task.try");
  mi_tls_load((MiTlsSave*)t->handoff);
  free(t->handoff);
}
#endif
#ifdef MI_THREADS
// Task threads are kept when their task is done, for the next one (a new
// thread is slow to start allocating: its malloc arena starts cold)
typedef struct MiTaskThread {
  pthread_mutex_t mu; pthread_cond_t cv; MiTask *task;
  struct MiTaskThread *next_idle;
} MiTaskThread;
MI_SHARED MiTaskThread *mi_idle_task_threads MI_INIT(NULL);
MI_SHARED pthread_mutex_t mi_idle_mu MI_INIT(PTHREAD_MUTEX_INITIALIZER);
static void *mi_task_main(void *arg) {
  MiTaskThread *th = (MiTaskThread*)arg;
  mi_thread_signal_stack();
  mi_heap_is_main = 0;
  for (;;) {
    pthread_mutex_lock(&th->mu);
    while (!th->task) pthread_cond_wait(&th->cv, &th->mu);
    MiTask *t = th->task; th->task = NULL;
    pthread_mutex_unlock(&th->mu);
    mi_task_body(t);
    // (idle before the task is marked done: its awaiter may spawn again)
    pthread_mutex_lock(&mi_idle_mu);
    th->next_idle = mi_idle_task_threads; mi_idle_task_threads = th;
    pthread_mutex_unlock(&mi_idle_mu);
    pthread_mutex_lock(&t->mu); t->done = 1; pthread_cond_signal(&t->cv); pthread_mutex_unlock(&t->mu);
  }
  return NULL;
}
static int mi_task_start(MiTask *t) {
  pthread_mutex_lock(&mi_idle_mu);
  MiTaskThread *th = mi_idle_task_threads;
  if (th) mi_idle_task_threads = th->next_idle;
  pthread_mutex_unlock(&mi_idle_mu);
  if (!th) {
    th = mi_safe_calloc(1, sizeof(MiTaskThread));
    pthread_mutex_init(&th->mu, NULL); pthread_cond_init(&th->cv, NULL);
    pthread_attr_t attr; pthread_attr_init(&attr);
    pthread_attr_setstacksize(&attr, mi_thread_stack_size());
    pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
    pthread_t pt;
    int ok = pthread_create(&pt, &attr, mi_task_main, th) == 0;
    pthread_attr_destroy(&attr);
    if (!ok) { free(th); return 0; }
  }
  pthread_mutex_lock(&th->mu); th->task = t; pthread_cond_signal(&th->cv); pthread_mutex_unlock(&th->mu);
  return 1;
}
#endif
// ── Cancelling (world.task.cancel) ──
// A cancelled task stops where it next waits (await, send, recv, sleep, the
// page's and fetch's waits) or at the head of a loop: it unwinds as an
// error would, through the tries it is in (each passes it on), and ends.
static MI_NORETURN void mi_cancel_raise(void) {
  if (mi_try_top) mi_error(NULL, "task cancelled");   // (the try passes it on)
  MiTask *t = mi_task_me;
#ifdef MI_ASYNC
  mi_task_end_cancelled(t);
  t->done = 1;
  mi_fiber_cur->finished = 1;
  mi_async_progress++;
  for (;;) mi_fiber_next();
#else
  longjmp(t->jb, 1);
#endif
}
#define MI_CANCEL_POINT() do { if (*mi_cancel_flag) mi_cancel_raise(); } while (0)
// (at the head of a loop; not with --threads async: no other task runs
// while one loops, to cancel it, and a check there would make Asyncify
// instrument every function with a loop, slowing them all)
#ifdef MI_ASYNC
#define MI_CANCEL_LOOP() ((void)0)
#else
#define MI_CANCEL_LOOP() do { if (*mi_cancel_flag) mi_cancel_at_loop(); } while (0)
#endif
// (at the head of a loop: not in a par half, which others wait for)
static void mi_cancel_at_loop(void) {
  if (mi_task_me && mi_task_me->frame && mi_par_depth <= mi_task_me->frame->depth) mi_cancel_raise();
}
#ifdef MI_THREADS
// A task about to wait on cv (with mu) says so first, so that a cancel can
// wake it; before it takes mu, and unsaid after it lets mu go (the
// canceller holds wreg while it takes mu: never the other way round)
static void mi_wait_reg(pthread_mutex_t *mu, pthread_cond_t *cv) {
  MiTask *t = mi_task_me;
  if (!t) return;
  pthread_mutex_lock(&t->wreg); t->wait_mu = mu; t->wait_cv = cv; pthread_mutex_unlock(&t->wreg);
}
static void mi_wait_unreg(void) { mi_wait_reg(NULL, NULL); }
static void mi_deadline(struct timespec *ts, double secs) {
  clock_gettime(CLOCK_REALTIME, ts);
  if (secs > 1e9) secs = 1e9;
  time_t whole = (time_t)secs;
  ts->tv_sec += whole;
  ts->tv_nsec += (long)((secs - (double)whole) * 1e9);
  if (ts->tv_nsec >= 1000000000L) { ts->tv_sec++; ts->tv_nsec -= 1000000000L; }
}
#define MI_WAIT_REG(mu, cv) mi_wait_reg(mu, cv)
#define MI_WAIT_UNREG() mi_wait_unreg()
#else
#define MI_WAIT_REG(mu, cv) ((void)0)
#define MI_WAIT_UNREG() ((void)0)
#endif
// sleep secs; a cancel ends it early (and raises)
static void mi_sleep(double secs) {
  MI_CANCEL_POINT();
#ifdef MI_ASYNC
  mi_async_sleep(secs);
#elif defined(MI_THREADS)
  MiTask *t = mi_task_me;
  if (!t) { milang_sys_sleep(secs); return; }
  if (!(secs > 0)) return;
  struct timespec until; mi_deadline(&until, secs);
  mi_wait_reg(&t->smu, &t->scv);
  pthread_mutex_lock(&t->smu);
  while (!*mi_cancel_flag && pthread_cond_timedwait(&t->scv, &t->smu, &until) != ETIMEDOUT) {}
  pthread_mutex_unlock(&t->smu);
  mi_wait_unreg();
#else
  milang_sys_sleep(secs);
#endif
  MI_CANCEL_POINT();
}
// cancel t: ask it to stop, and wake it if it waits
static int64_t mi_task_handle(MiVal h, const char *fn);
static MiVal mi_task_cancel(MiVal h) {
  MI_NO_PAR("task.cancel");
  int64_t id = mi_task_handle(h, "task.cancel");
  MI_TASKS_LOCK();
  MiTask *t = (id > 0 && id < mi_tasks_cap) ? mi_tasks[id] : NULL;
  MI_TASKS_UNLOCK();
  if (!t) mi_error(NULL, "task.cancel: no such task (or it was already awaited)");
  if (t->spawner != mi_task_self)
    mi_error(NULL, "task.cancel: a task can only be cancelled by the task that spawned it");
  __atomic_store_n(&t->cancel, 1, __ATOMIC_SEQ_CST);
#ifdef MI_THREADS
  pthread_mutex_lock(&t->wreg);
  if (t->wait_mu) {
    pthread_mutex_lock(t->wait_mu); pthread_cond_broadcast(t->wait_cv); pthread_mutex_unlock(t->wait_mu);
  }
  pthread_mutex_unlock(&t->wreg);
#elif defined(MI_ASYNC)
  mi_async_progress++;
#endif
  return mi_int(0);
}
static MiVal mi_task_spawn(MiVal f, MiVal world) {
  MI_NO_PAR("task.spawn");
  MiTask *t = mi_safe_calloc(1, sizeof(MiTask));
  t->fn = f; t->world = world; t->spawner = mi_task_self;
  // (everything the task can reach was built before now: it is sealed)
  t->seg = mi_heap_seal(); t->seg->live++;
  t->frozen = mi_frozen;
  MI_TASKS_LOCK();
  t->id = mi_tasks_next++;
  if (t->id >= mi_tasks_cap) {
    int64_t nc = mi_tasks_cap ? mi_tasks_cap * 2 : 64;
    while (nc <= t->id) nc *= 2;
    mi_tasks = mi_safe_realloc(mi_tasks, (size_t)nc * sizeof(MiTask*));
    memset(mi_tasks + mi_tasks_cap, 0, (size_t)(nc - mi_tasks_cap) * sizeof(MiTask*));
    mi_tasks_cap = nc;
  }
  mi_tasks[t->id] = t;
  MI_TASKS_UNLOCK();
  int started = 0;
#ifdef MI_THREADS
  pthread_mutex_init(&t->mu, NULL); pthread_cond_init(&t->cv, NULL);
  pthread_mutex_init(&t->wreg, NULL);
  pthread_mutex_init(&t->smu, NULL); pthread_cond_init(&t->scv, NULL);
  started = mi_task_start(t);
#elif defined(MI_ASYNC)
  started = mi_async_start(t);
#endif
  if (!started) { mi_task_body(t); t->done = 1; }   // (no threads: run it now)
  static const char *names[] = { "id" };
  MiVal fields[1]; fields[0] = mi_int(t->id);
  return mi_make_rec_s("Task", 1, names, fields);
}
static int64_t mi_task_handle(MiVal h, const char *fn) {
  h = mi_force(h, NULL);
  if (h.type != MI_RECORD || strcmp(h.as.rec.tag, "Task") != 0 || h.as.rec.nfields != 1)
    mi_errorf(NULL, "type error: %s expects a Task, got %s", fn, mi_type_name(h));
  MiVal iv = mi_force(h.as.rec.fields[0], NULL);
  if (iv.type != MI_INT) mi_errorf(NULL, "type error: %s expects a Task", fn);
  return iv.as.i;
}
static MiVal mi_task_await(MiVal h) {
  MI_NO_PAR("task.await");
  MI_CANCEL_POINT();
  int64_t id = mi_task_handle(h, "task.await");
  MI_TASKS_LOCK();
  MiTask *t = (id > 0 && id < mi_tasks_cap) ? mi_tasks[id] : NULL;
  MI_TASKS_UNLOCK();
  if (!t) mi_error(NULL, "task.await: no such task (or it was already awaited)");
  if (t->spawner != mi_task_self)
    mi_error(NULL, "task.await: a task can only be awaited by the task that spawned it");
  // (cancelled while it waits: the task stays, to be awaited or not)
#ifdef MI_THREADS
  mi_wait_reg(&t->mu, &t->cv);
  pthread_mutex_lock(&t->mu);
  while (!t->done && !*mi_cancel_flag) pthread_cond_wait(&t->cv, &t->mu);
  pthread_mutex_unlock(&t->mu);
  mi_wait_unreg();
  MI_CANCEL_POINT();
  pthread_mutex_destroy(&t->mu); pthread_cond_destroy(&t->cv);
  pthread_mutex_destroy(&t->wreg); pthread_mutex_destroy(&t->smu); pthread_cond_destroy(&t->scv);
#elif defined(MI_ASYNC)
  while (!t->done) { mi_async_wait("task.await"); MI_CANCEL_POINT(); }
#endif
  MI_TASKS_LOCK(); mi_tasks[id] = NULL; MI_TASKS_UNLOCK();
  mi_heap_adopt(&t->pkg);
  int cancelled = t->cancelled;
  MiVal r = t->result;
  // (tasks it left running read what it read, the segment it was spawned
  // from among it: that stays frozen for good)
  if (!t->orphans) t->seg->live--;
  free(t);
  int rc = mi_gc_root_count; mi_gc_root_push(&r);
  mi_heap_unseal();
  mi_gc_root_count = rc;
  if (cancelled) mi_error(NULL, "task.await: the task was cancelled");
  return r;
}
// ── Channels: world.task.channel, send, recv, close ──
// A value sent is copied into a small heap of its own (the sender goes on
// collecting its heap); the task that receives it adopts that heap. Parts
// shared within the value stay shared in the copy; lazy parts are copied
// unevaluated, and the receiver evaluates them.
typedef struct { const void *k; MiVal v; } MiCopyEnt;
typedef struct { MiCopyEnt *e; size_t cap, n; } MiCopyMap;
static size_t mi_copy_slot(const MiCopyMap *m, const void *k) {
  uintptr_t h = (uintptr_t)k; h ^= h >> 17; h *= 0x9E3779B97F4A7C15ull; h ^= h >> 29;
  return (size_t)h & (m->cap - 1);
}
static MiVal *mi_copy_find(MiCopyMap *m, const void *k) {
  if (!m->cap) return NULL;
  for (size_t i = mi_copy_slot(m, k); m->e[i].k; i = (i + 1) & (m->cap - 1))
    if (m->e[i].k == k) return &m->e[i].v;
  return NULL;
}
static void mi_copy_put(MiCopyMap *m, const void *k, MiVal v) {
  if ((m->n + 1) * 2 > m->cap) {
    MiCopyMap g = { NULL, m->cap ? m->cap * 2 : 256, 0 };
    g.e = mi_safe_calloc(g.cap, sizeof(MiCopyEnt));
    for (size_t i = 0; i < m->cap; i++) if (m->e[i].k) mi_copy_put(&g, m->e[i].k, m->e[i].v);
    free(m->e); *m = g;
  }
  size_t i = mi_copy_slot(m, k);
  while (m->e[i].k) i = (i + 1) & (m->cap - 1);
  m->e[i].k = k; m->e[i].v = v; m->n++;
}
static MiVal mi_val_send_copy(MiVal v, MiCopyMap *m) {
  MiVal root; MiVal *dst = &root; MiVal cur = v;
  for (;;) {
    switch (cur.type) {
    case MI_STRING: {
      MiVal *f = mi_copy_find(m, cur.as.str.data);
      if (f) { *dst = *f; return root; }
      MiVal r = mi_stringn(cur.as.str.data, cur.as.str.len);
      mi_copy_put(m, cur.as.str.data, r);
      *dst = r; return root;
    }
    case MI_SIZED_INT: {
      if (!cur.as.sized.is_big) { *dst = cur; return root; }
      MiBignum *b = cur.as.sized.big, *nb = mi_bn_alloc(b->cap);
      memcpy(nb->digits, b->digits, b->len * sizeof(uint32_t));
      nb->len = b->len; nb->sign = b->sign;
      MiVal r = cur; r.as.sized.big = nb; *dst = r; return root;
    }
    case MI_MANAGED:
      mi_error(NULL, "task.send: a pointer with a finalizer cannot be sent to another task");
      return root;
    case MI_THUNK: case MI_NATIVE: {
      if (!cur.as.native.env || cur.as.native.env_nfields <= 0) { *dst = cur; return root; }
      MiVal *f = mi_copy_find(m, cur.as.native.env);
      if (f) { MiVal r = cur; r.as.native.env = f->as.native.env; *dst = r; return root; }
      int n = cur.as.native.env_nfields;
      MiVal *of = (MiVal*)cur.as.native.env;
      MiVal *nf = (MiVal*)mi_nenv_alloc((size_t)n * sizeof(MiVal));
      MiVal r = cur; r.as.native.env = nf;
      mi_copy_put(m, of, r);
      for (int i = 0; i < n; i++) nf[i] = mi_val_send_copy(of[i], m);
      *dst = r; return root;
    }
    case MI_RECORD: {
      int n = cur.as.rec.nfields;
      if (n == 0) { *dst = cur; return root; }
      MiVal *of = cur.as.rec.fields;
      MiVal *f = mi_copy_find(m, of);
      if (f) { *dst = *f; return root; }
      MiVal r = cur;
      if (!cur.as.rec.fixed_names) {
        r.as.rec.names = mi_alloc_raw(n * sizeof(const char*));
        memcpy((void*)r.as.rec.names, cur.as.rec.names, n * sizeof(const char*));
      }
      r.as.rec.fields = mi_alloc_raw(n * sizeof(MiVal));
      mi_copy_put(m, of, r);
      for (int i = 0; i < n - 1; i++) r.as.rec.fields[i] = mi_val_send_copy(of[i], m);
      *dst = r;
      // (the last field in the loop: long lists don't recurse)
      dst = &r.as.rec.fields[n - 1];
      cur = of[n - 1];
      continue;
    }
    default: *dst = cur; return root;
    }
  }
}
typedef struct MiMsg { MiVal v; MiHeapPkg pkg; struct MiMsg *next; } MiMsg;
typedef struct {
  MiMsg *head, *tail; int closed;
  int64_t cap, count;       // cap 0: no limit
#ifdef MI_THREADS
  pthread_mutex_t mu; pthread_cond_t cv;   // cv: a value (or close) arrived
  pthread_cond_t space;                    // space: a value was taken (or close)
#endif
} MiChan;
MI_SHARED MiChan **mi_chans MI_INIT(NULL);
MI_SHARED int64_t mi_chans_cap MI_INIT(0);
MI_SHARED int64_t mi_chans_next MI_INIT(1);
static MiVal mi_chan_new(int64_t cap) {
  MiChan *c = mi_safe_calloc(1, sizeof(MiChan));
  c->cap = cap;
#ifdef MI_THREADS
  pthread_mutex_init(&c->mu, NULL); pthread_cond_init(&c->cv, NULL);
  pthread_cond_init(&c->space, NULL);
#endif
  MI_TASKS_LOCK();
  int64_t id = mi_chans_next++;
  if (id >= mi_chans_cap) {
    int64_t nc = mi_chans_cap ? mi_chans_cap * 2 : 64;
    while (nc <= id) nc *= 2;
    mi_chans = mi_safe_realloc(mi_chans, (size_t)nc * sizeof(MiChan*));
    memset(mi_chans + mi_chans_cap, 0, (size_t)(nc - mi_chans_cap) * sizeof(MiChan*));
    mi_chans_cap = nc;
  }
  mi_chans[id] = c;
  MI_TASKS_UNLOCK();
  static const char *names[] = { "id" };
  MiVal fields[1]; fields[0] = mi_int(id);
  return mi_make_rec_s("Channel", 1, names, fields);
}
static MiChan *mi_chan_get(MiVal h, const char *fn) {
  h = mi_force(h, NULL);
  if (h.type != MI_RECORD || strcmp(h.as.rec.tag, "Channel") != 0 || h.as.rec.nfields != 1)
    mi_errorf(NULL, "type error: %s expects a Channel, got %s", fn, mi_type_name(h));
  MiVal iv = mi_force(h.as.rec.fields[0], NULL);
  MiChan *c = NULL;
  MI_TASKS_LOCK();
  if (iv.type == MI_INT && iv.as.i > 0 && iv.as.i < mi_chans_cap) c = mi_chans[iv.as.i];
  MI_TASKS_UNLOCK();
  if (!c) mi_errorf(NULL, "%s: no such channel", fn);
  return c;
}
#ifdef MI_THREADS
#define MI_CHAN_LOCK(c) pthread_mutex_lock(&(c)->mu)
#define MI_CHAN_UNLOCK(c) pthread_mutex_unlock(&(c)->mu)
#else
#define MI_CHAN_LOCK(c) ((void)0)
#define MI_CHAN_UNLOCK(c) ((void)0)
#endif
static MiVal mi_chan_send(MiVal h, MiVal v) {
  MI_NO_PAR("task.send");
  MI_CANCEL_POINT();
  MiChan *c = mi_chan_get(h, "task.send");
  MiMsg *msg = mi_safe_calloc(1, sizeof(MiMsg));
  MiHeapSave sv; mi_heap_enter(&sv);
  mi_arena_small = 1;
  MiCopyMap m = { NULL, 0, 0 };
  msg->v = mi_val_send_copy(v, &m);
  free(m.e);
  mi_arena_small = 0;
  mi_heap_leave(&sv, &msg->pkg);
  MI_WAIT_REG(&c->mu, &c->space);
  MI_CHAN_LOCK(c);
  // (a full channel: wait for room)
#ifdef MI_THREADS
  while (c->cap && c->count >= c->cap && !c->closed && !*mi_cancel_flag) pthread_cond_wait(&c->space, &c->mu);
#elif defined(MI_ASYNC)
  while (c->cap && c->count >= c->cap && !c->closed && !*mi_cancel_flag) mi_async_wait("task.send");
#else
  if (c->cap && c->count >= c->cap && !c->closed) {
    MI_CHAN_UNLOCK(c);
    mi_error(NULL, "task.send: the channel is full, and without threads nothing else can receive from it");
  }
#endif
  int stop = *mi_cancel_flag;
  int closed = c->closed;
  if (!closed && !stop) {
    if (c->tail) c->tail->next = msg; else c->head = msg;
    c->tail = msg; c->count++;
#ifdef MI_ASYNC
    mi_async_progress++;
#endif
#ifdef MI_THREADS
    pthread_cond_signal(&c->cv);
#endif
  }
  MI_CHAN_UNLOCK(c);
  MI_WAIT_UNREG();
  if (stop) mi_cancel_raise();
  if (closed) mi_error(NULL, "task.send: the channel is closed");
  return mi_int(0);
}
// (the next message, the channel locked: NULL, none; or stop, cancelled)
static MiVal mi_chan_take(MiChan *c, int stop) {
  MiMsg *msg = stop ? NULL : c->head;
  if (msg) {
    c->head = msg->next; if (!c->head) c->tail = NULL; c->count--;
#ifdef MI_ASYNC
    mi_async_progress++;
#endif
#ifdef MI_THREADS
    if (c->cap) pthread_cond_signal(&c->space);
#endif
  }
  MI_CHAN_UNLOCK(c);
  MI_WAIT_UNREG();
  if (stop) mi_cancel_raise();
  if (!msg) return mi_nothing();
  mi_heap_adopt(&msg->pkg);
  MiVal v = msg->v;
  free(msg);
  return mi_just(v);
}
static MiVal mi_chan_recv(MiVal h) {
  MI_NO_PAR("task.recv");
  MI_CANCEL_POINT();
  MiChan *c = mi_chan_get(h, "task.recv");
  MI_WAIT_REG(&c->mu, &c->cv);
  MI_CHAN_LOCK(c);
#ifdef MI_THREADS
  while (!c->head && !c->closed && !*mi_cancel_flag) pthread_cond_wait(&c->cv, &c->mu);
#elif defined(MI_ASYNC)
  while (!c->head && !c->closed && !*mi_cancel_flag) mi_async_wait("task.recv");
#else
  if (!c->head && !c->closed) {
    MI_CHAN_UNLOCK(c);
    mi_error(NULL, "task.recv: the channel is empty, and without threads nothing else can send to it");
  }
#endif
  return mi_chan_take(c, *mi_cancel_flag);
}
// recv' ch secs: Just the next value, waiting up to secs seconds for one
// (0 or less: not at all; without threads nothing else can send, so it
// does not wait); Nothing if none came, or the channel is closed
static double mi_expect_seconds(MiVal v, const char *fn);
static MiVal mi_chan_recv_for(MiVal h, MiVal t) {
  MI_NO_PAR("task.recv'");
  MI_CANCEL_POINT();
  MiChan *c = mi_chan_get(h, "task.recv'");
  double secs = mi_expect_seconds(t, "task.recv'");
  MI_WAIT_REG(&c->mu, &c->cv);
  MI_CHAN_LOCK(c);
#ifdef MI_THREADS
  if (secs > 0) {
    struct timespec until; mi_deadline(&until, secs);
    while (!c->head && !c->closed && !*mi_cancel_flag)
      if (pthread_cond_timedwait(&c->cv, &c->mu, &until) == ETIMEDOUT) break;
  }
#elif defined(MI_ASYNC)
  double until = milang_sys_time_monotonic() + secs;
  while (secs > 0 && !c->head && !c->closed && !*mi_cancel_flag && milang_sys_time_monotonic() < until)
    mi_async_pause();
#else
  (void)secs;
#endif
  return mi_chan_take(c, *mi_cancel_flag);
}
static MiVal mi_chan_close(MiVal h) {
  MI_NO_PAR("task.close");
  MiChan *c = mi_chan_get(h, "task.close");
  MI_CHAN_LOCK(c);
  c->closed = 1;
#ifdef MI_ASYNC
  mi_async_progress++;
#endif
#ifdef MI_THREADS
  pthread_cond_broadcast(&c->cv);
  pthread_cond_broadcast(&c->space);
#endif
  MI_CHAN_UNLOCK(c);
  return mi_int(0);
}
static int64_t mi_expect_index(MiVal v, const char *fn);
// channel n: at most n values waiting (send waits while it is full); 0: no limit
static MiVal mi_world_task_channel(MiVal n, void *env) {
  (void)env; MI_NO_PAR("task.channel");
  int64_t cap = mi_expect_index(n, "task.channel");
  if (cap < 0) mi_error(NULL, "task.channel: the capacity must be 0 (no limit) or more");
  return mi_chan_new(cap);
}
static MiVal mi_world_task_send2(MiVal v, void *env) { return mi_chan_send(*(MiVal*)env, v); }
static MiVal mi_world_task_send(MiVal h, void *env) {
  (void)env; MiVal *stored = mi_nenv_alloc(sizeof(MiVal)); *stored = h;
  return mi_native_env_n(mi_world_task_send2, stored, 1);
}
static MiVal mi_world_task_recv(MiVal h, void *env) { (void)env; return mi_chan_recv(h); }
static MiVal mi_world_task_recv_for2(MiVal t, void *env) { return mi_chan_recv_for(*(MiVal*)env, t); }
static MiVal mi_world_task_recv_for(MiVal h, void *env) {
  (void)env; MiVal *stored = mi_nenv_alloc(sizeof(MiVal)); *stored = h;
  return mi_native_env_n(mi_world_task_recv_for2, stored, 1);
}
static MiVal mi_world_task_cancel(MiVal h, void *env) { (void)env; return mi_task_cancel(h); }
static MiVal mi_world_task_close(MiVal h, void *env) { (void)env; return mi_chan_close(h); }

// try f: f world as Ok of its value, or Err of the message of an error that
// stops it. It runs in a fresh heap while this one waits, as a par half
// does; that heap is adopted either way (what is unreachable is collected).
static MiVal mi_ok(MiVal v);
static MiVal mi_err(const char *msg);
static MiVal mi_task_try(MiVal f, MiVal world) {
  MI_NO_PAR("task.try");
  // (on the heap: tasks f leaves running may go on reading through it)
  MiFrozen *fz = mi_safe_malloc(sizeof(MiFrozen));
  fz->blocks = mi_arena.head; fz->up = mi_frozen;
  int depth = mi_par_depth, rc = mi_gc_root_count;
  MiHeapSave sv; mi_heap_enter(&sv);
  mi_par_depth = depth;                   // (effects are allowed)
  mi_arena_gc_next = mi_gc_stress ? mi_gc_stress : MI_ARENA_GC_THRESHOLD;
  mi_frozen = fz;
  MiSeg *segs = mi_own_segs; mi_own_segs = NULL;
  MiTry *t = mi_safe_malloc(sizeof(MiTry));
  t->up = mi_try_top; t->msg[0] = 0; t->res = mi_int(0);
  int failed = 0;
#ifdef MI_ASYNC
  t->fn = f; t->world = world;
  mi_try_top = t;
  mi_async_try(t);
  failed = t->failed;
  if (failed) {
#else
  if (setjmp(t->jb) == 0) {
    mi_try_top = t;
    t->res = mi_force(mi_apply(f, world), NULL);
  } else {
#endif
    // (back from wherever the error was: undo what it left half done)
    failed = 1;
    mi_gc_root_count = rc;   // (the roots it had when it began)
    mi_tc_fn = mi_int(0); mi_tc_arg = mi_int(0);
    mi_int_fail = 0; mi_arena_small = 0; mi_arena_gc_running = 0;
    mi_par_depth = depth;
  }
  mi_try_top = t->up;
  int rc2 = mi_gc_root_count; mi_gc_root_push(&t->res);
  // (segments sealed in it come back, except ones its tasks still read)
  mi_heap_unseal();
  int orphans = mi_own_segs != NULL;
  mi_gc_root_count = rc2;
  mi_own_segs = segs;
  mi_par_depth = depth + 1;               // (mi_heap_leave takes one off)
  MiHeapPkg pkg; mi_heap_leave(&sv, &pkg);
  mi_frozen = fz->up;
  if (orphans) {
    // (tasks f left running read this heap's memory: it is sealed, for
    // good, and this heap goes on in a fresh one, as after a spawn; sealed
    // before adopting, which would link blocks into what they read)
    mi_heap_seal()->live = 1;
  } else free(fz);
  mi_heap_adopt(&pkg);
  MiVal r = t->res;
  mi_gc_root_count = rc;
  mi_gc_root_push(&r);
  MiVal out = failed ? mi_err(t->msg) : mi_ok(r);
  mi_gc_root_count = rc;
  free(t);
  MI_CANCEL_POINT();   // (a cancel is the task's, not the try's: passed on)
  return out;
}
static MiVal mi_world_task_try(MiVal f, void *env) {
  return mi_task_try(f, mi_task_self ? mi_task_world : *(MiVal*)env);
}

static MiVal mi_world_task_spawn(MiVal f, void *env) {
  return mi_task_spawn(f, mi_task_self ? mi_task_world : *(MiVal*)env);
}
static MiVal mi_world_task_await(MiVal h, void *env) { (void)env; return mi_task_await(h); }

// ── Byte strings ──
// Strings may contain any byte (including NUL), so searches and comparisons
// use the stored length, never NUL termination.
static const char *mi_memfind(const char *hay, int hlen, const char *needle, int nlen) {
  if (nlen == 0) return hay;
  for (int i = 0; i + nlen <= hlen; i++)
    if (hay[i] == needle[0] && memcmp(hay + i, needle, nlen) == 0) return hay + i;
  return NULL;
}
static int mi_str_cmp(MiVal a, MiVal b) {
  int n = a.as.str.len < b.as.str.len ? a.as.str.len : b.as.str.len;
  int c = memcmp(a.as.str.data, b.as.str.data, n);
  if (c != 0) return c;
  return (a.as.str.len > b.as.str.len) - (a.as.str.len < b.as.str.len);
}

// ── Argument checks for builtins ──
static const char *mi_type_name(MiVal v);
static MiVal mi_expect_string(MiVal v, const char *fn) {
  v = mi_force(v, NULL);
  if (v.type != MI_STRING) mi_errorf(NULL, "type error: %s expects a String, got %s", fn, mi_type_name(v));
  return v;
}
// An integer argument used as an index or count; out-of-range bignums
// saturate (every builtin clamps indices anyway).
static int64_t mi_expect_index(MiVal v, const char *fn) {
  v = mi_force(v, NULL);
  if (v.type == MI_INT) return v.as.i;
  if (v.type == MI_SIZED_INT) {
    if (!v.as.sized.is_big) return v.as.sized.i;
    return v.as.sized.big->sign ? INT64_MIN : INT64_MAX;
  }
  mi_errorf(NULL, "type error: %s expects an Int index, got %s", fn, mi_type_name(v));
}
static int mi_is_tag(MiVal v, const char *tag) {
  return v.type == MI_RECORD && strcmp(v.as.rec.tag, tag) == 0;
}

// len: bytes of a string, elements of a list, 0/1 for Nothing/Just
static MiVal mi_builtin_len(MiVal v, void *e) {
  (void)e;
  v = mi_force(v, NULL);
  if (v.type == MI_STRING) return mi_int(v.as.str.len);
  if (mi_is_tag(v, "Nothing")) return mi_int(0);
  if (mi_is_tag(v, "Just")) return mi_int(1);
  if (mi_is_tag(v, "Nil") || mi_is_tag(v, "Cons")) {
    int64_t n = 0; MiVal cur = v;
    while (mi_is_tag(cur, "Cons")) { n++; cur = mi_force(cur.as.rec.fields[1], NULL); }
    return mi_int(n);
  }
  mi_errorf(NULL, "type error: len expects a String, List or Maybe, got %s", mi_type_name(v));
}

// slice s start end: bytes (or list elements) in [start, end), clamped
struct mi_slice_env1 { MiVal val; };
struct mi_slice_env2 { MiVal val; int64_t start; };
static MiVal mi_builtin_slice3(MiVal end_val, void *env) {
  struct mi_slice_env2 *e = (struct mi_slice_env2 *)env;
  int64_t s = e->start;
  int64_t end = mi_expect_index(end_val, "slice");
  if (e->val.type == MI_STRING) {
    int64_t n = e->val.as.str.len;
    if (end > n) end = n;
    if (end < 0) end = 0;
    if (s < 0) s = 0;
    if (s > end) s = end;
    return mi_stringn(e->val.as.str.data + s, (int)(end - s));
  }
  MiVal cur = e->val;
  for (int64_t i = 0; i < s && mi_is_tag(cur, "Cons"); i++) cur = mi_force(cur.as.rec.fields[1], NULL);
  int64_t count = end - (s < 0 ? 0 : s); if (count < 0) count = 0;
  MiVal result = mi_nil();
  for (int64_t i = 0; i < count && mi_is_tag(cur, "Cons"); i++) {
    result = mi_cons(cur.as.rec.fields[0], result); cur = mi_force(cur.as.rec.fields[1], NULL);
  }
  MiVal rev = mi_nil();
  while (mi_is_tag(result, "Cons")) {
    rev = mi_cons(result.as.rec.fields[0], rev); result = result.as.rec.fields[1];
  }
  return rev;
}
static MiVal mi_builtin_slice2(MiVal start, void *env) {
  struct mi_slice_env1 *e1 = (struct mi_slice_env1 *)env;
  struct mi_slice_env2 *e2 = mi_nenv_alloc(sizeof(struct mi_slice_env2));
  e2->val = e1->val; e2->start = mi_expect_index(start, "slice");
  return mi_native_env_n(mi_builtin_slice3, e2, (int)(sizeof(*e2) / sizeof(MiVal)));
}
static MiVal mi_builtin_slice(MiVal val, void *env) {
  (void)env; struct mi_slice_env1 *e = mi_nenv_alloc(sizeof(struct mi_slice_env1));
  val = mi_force(val, NULL);
  if (val.type != MI_STRING && !mi_is_tag(val, "Nil") && !mi_is_tag(val, "Cons"))
    mi_errorf(NULL, "type error: slice expects a String or List, got %s", mi_type_name(val));
  e->val = val; return mi_native_env_n(mi_builtin_slice2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// indexOf haystack needle: byte offset of the first match, -1 if none
struct mi_indexOf_env { MiVal haystack; };
static MiVal mi_builtin_indexOf2(MiVal needle, void *env) {
  struct mi_indexOf_env *e = (struct mi_indexOf_env *)env;
  needle = mi_expect_string(needle, "indexOf");
  const char *p = mi_memfind(e->haystack.as.str.data, e->haystack.as.str.len, needle.as.str.data, needle.as.str.len);
  return mi_int(p ? (int64_t)(p - e->haystack.as.str.data) : -1);
}
static MiVal mi_builtin_indexOf(MiVal haystack, void *env) {
  (void)env; struct mi_indexOf_env *e = mi_nenv_alloc(sizeof(struct mi_indexOf_env));
  e->haystack = mi_expect_string(haystack, "indexOf"); return mi_native_env_n(mi_builtin_indexOf2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// split str delim (an empty delimiter splits into single bytes)
struct mi_split_env { MiVal str; };
static MiVal mi_builtin_split2(MiVal delim, void *env) {
  struct mi_split_env *e = (struct mi_split_env *)env;
  delim = mi_expect_string(delim, "split");
  int dlen = delim.as.str.len;
  if (dlen == 0) {
    int n = e->str.as.str.len;
    MiVal lst = mi_nil();
    for (int i = n - 1; i >= 0; i--) lst = mi_cons(mi_stringn(e->str.as.str.data + i, 1), lst);
    return lst;
  }
  int cap = 16; int count = 0;
  MiVal *items = (MiVal*)mi_safe_malloc(cap * sizeof(MiVal));
  const char *p = e->str.as.str.data;
  const char *end = p + e->str.as.str.len;
  while (p <= end) {
    const char *found = mi_memfind(p, (int)(end - p), delim.as.str.data, dlen);
    if (!found) { found = end; }
    if (count >= cap) { cap *= 2; items = (MiVal*)mi_safe_realloc(items, cap * sizeof(MiVal)); }
    items[count++] = mi_stringn(p, (int)(found - p));
    if (found == end) break;
    p = found + dlen;
  }
  MiVal lst = mi_nil();
  for (int i = count - 1; i >= 0; i--) lst = mi_cons(items[i], lst);
  free(items);
  return lst;
}
// _joinStr sep list: the strings of list with sep between them, in one
// pass (linear, unlike folding with +). The bytes are gathered in a malloc'd
// buffer, out of reach of a collection run while forcing a lazy element.
struct mi_joinStr_env { MiVal sep; };
static MiVal mi_builtin_joinStr2(MiVal lst, void *env) {
  struct mi_joinStr_env *e = (struct mi_joinStr_env *)env;
  int slen = e->sep.as.str.len;
  char *sep = (char*)mi_safe_malloc(slen + 1);
  memcpy(sep, e->sep.as.str.data, slen);
  size_t cap = 64, n = 0;
  char *buf = (char*)mi_safe_malloc(cap);
  MiVal cur = lst;
  int rc = mi_gc_root_count; mi_gc_root_push(&cur);
  cur = mi_force(cur, NULL);
  int first = 1;
  while (mi_is_tag(cur, "Cons")) {
    MiVal h = mi_expect_string(cur.as.rec.fields[0], "join");
    size_t need = n + (first ? 0 : slen) + h.as.str.len;
    if (need > cap) { while (cap < need) cap *= 2; buf = (char*)mi_safe_realloc(buf, cap); }
    if (!first) { memcpy(buf + n, sep, slen); n += slen; }
    memcpy(buf + n, h.as.str.data, h.as.str.len); n += h.as.str.len;
    first = 0;
    cur = mi_force(cur.as.rec.fields[1], NULL);
  }
  mi_gc_root_count = rc;
  MiVal r = mi_stringn(buf, (int)n);
  free(buf); free(sep);
  return r;
}
static MiVal mi_builtin_joinStr(MiVal sep, void *env) {
  (void)env; struct mi_joinStr_env *e = mi_nenv_alloc(sizeof(struct mi_joinStr_env));
  e->sep = mi_expect_string(sep, "join"); return mi_native_env_n(mi_builtin_joinStr2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
static MiVal mi_builtin_split(MiVal str, void *env) {
  (void)env; struct mi_split_env *e = mi_nenv_alloc(sizeof(struct mi_split_env));
  e->str = mi_expect_string(str, "split"); return mi_native_env_n(mi_builtin_split2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// trim: strip ASCII space, tab, CR and LF from both ends
static int mi_is_trim_space(char c) { return c == ' ' || c == '\t' || c == '\n' || c == '\r'; }
static MiVal mi_builtin_trim(MiVal str, void *env) {
  (void)env;
  str = mi_expect_string(str, "trim");
  const char *s = str.as.str.data; int n = str.as.str.len;
  int start = 0; while (start < n && mi_is_trim_space(s[start])) start++;
  int end = n; while (end > start && mi_is_trim_space(s[end-1])) end--;
  return mi_stringn(s + start, end - start);
}

// toUpper / toLower: ASCII letters only (locale-independent)
static MiVal mi_map_ascii(MiVal str, const char *fn, int upper) {
  str = mi_expect_string(str, fn);
  int n = str.as.str.len; char *buf = mi_alloc(n + 1);
  for (int i = 0; i < n; i++) {
    char c = str.as.str.data[i];
    if (upper && c >= 'a' && c <= 'z') c = (char)(c - 'a' + 'A');
    else if (!upper && c >= 'A' && c <= 'Z') c = (char)(c - 'A' + 'a');
    buf[i] = c;
  }
  buf[n] = '\0';
  MiVal r; r.type = MI_STRING; r.as.str.data = buf; r.as.str.len = n; return r;
}
static MiVal mi_builtin_toUpper(MiVal str, void *env) { (void)env; return mi_map_ascii(str, "toUpper", 1); }
static MiVal mi_builtin_toLower(MiVal str, void *env) { (void)env; return mi_map_ascii(str, "toLower", 0); }

// replace str old new: every occurrence (an empty `old` changes nothing)
struct mi_replace_env1 { MiVal str; };
struct mi_replace_env2 { MiVal str; MiVal old; };
static MiVal mi_builtin_replace3(MiVal new_str, void *env) {
  struct mi_replace_env2 *e = (struct mi_replace_env2 *)env;
  new_str = mi_expect_string(new_str, "replace");
  int olen = e->old.as.str.len, slen = e->str.as.str.len;
  if (olen == 0) return e->str;
  const char *data = e->str.as.str.data, *end = data + slen, *p, *found;
  int count = 0;
  for (p = data; (found = mi_memfind(p, (int)(end - p), e->old.as.str.data, olen)) != NULL; p = found + olen) count++;
  if (count == 0) return e->str;
  int new_len = slen + count * (new_str.as.str.len - olen);
  char *buf = mi_alloc(new_len + 1); int pos = 0;
  for (p = data; (found = mi_memfind(p, (int)(end - p), e->old.as.str.data, olen)) != NULL; p = found + olen) {
    memcpy(buf + pos, p, found - p); pos += (int)(found - p);
    memcpy(buf + pos, new_str.as.str.data, new_str.as.str.len); pos += new_str.as.str.len;
  }
  memcpy(buf + pos, p, end - p);
  buf[new_len] = '\0';
  MiVal r; r.type = MI_STRING; r.as.str.data = buf; r.as.str.len = new_len; return r;
}
static MiVal mi_builtin_replace2(MiVal old, void *env) {
  struct mi_replace_env1 *e1 = (struct mi_replace_env1 *)env;
  struct mi_replace_env2 *e2 = mi_nenv_alloc(sizeof(struct mi_replace_env2));
  e2->str = e1->str; e2->old = mi_expect_string(old, "replace");
  return mi_native_env_n(mi_builtin_replace3, e2, (int)(sizeof(*e2) / sizeof(MiVal)));
}
static MiVal mi_builtin_replace(MiVal str, void *env) {
  (void)env; struct mi_replace_env1 *e = mi_nenv_alloc(sizeof(struct mi_replace_env1));
  e->str = mi_expect_string(str, "replace"); return mi_native_env_n(mi_builtin_replace2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// toString
static void mi_format_val_buf(MiVal v, char **buf, int *len, int *cap);
static void mi_buf_append(char **buf, int *len, int *cap, const char *s) {
  int slen = strlen(s);
  while (*len + slen >= *cap) { *cap *= 2; *buf = mi_safe_realloc(*buf, *cap); }
  memcpy(*buf + *len, s, slen); *len += slen; (*buf)[*len] = 0;
}
static void mi_format_val_buf(MiVal v, char **buf, int *len, int *cap) {
  char tmp[64];
  v = mi_force(v, NULL);
  switch (v.type) {
    case MI_INT: snprintf(tmp, sizeof(tmp), "%" PRId64, v.as.i); mi_buf_append(buf,len,cap,tmp); break;
    case MI_SIZED_INT: if (v.as.sized.is_big) { int bsz = v.as.sized.big->len*10+16; char *t2 = (char*)mi_alloc(bsz); mi_bn_tostr(v.as.sized.big, t2, bsz); mi_buf_append(buf,len,cap,t2); } else { snprintf(tmp, sizeof(tmp), "%" PRId64, v.as.sized.i); mi_buf_append(buf,len,cap,tmp); } break;
    case MI_FLOAT: mi_fmt_double(tmp, sizeof(tmp), v.as.f); mi_buf_append(buf,len,cap,tmp); break;
    case MI_FLOAT32: mi_fmt_float(tmp, sizeof(tmp), (double)v.as.f32, 1); mi_buf_append(buf,len,cap,tmp); break;
    case MI_STRING: {
      while (*len + v.as.str.len >= *cap) { *cap *= 2; *buf = mi_safe_realloc(*buf, *cap); }
      memcpy(*buf + *len, v.as.str.data, v.as.str.len); *len += v.as.str.len; (*buf)[*len] = 0;
      break; }
    case MI_RECORD:
      if (mi_is_cons_list(v)) {
        mi_buf_append(buf,len,cap,"[");
        int first = 1; MiVal cur = v;
        while (cur.type == MI_RECORD && strcmp(cur.as.rec.tag, "Cons") == 0) {
          if (!first) mi_buf_append(buf,len,cap,", ");
          mi_format_val_buf(cur.as.rec.fields[0], buf, len, cap);
          cur = mi_force(cur.as.rec.fields[1], NULL); first = 0;
        }
        mi_buf_append(buf,len,cap,"]");
      } else if (v.as.rec.tag[0] && v.as.rec.nfields == 0) {
        mi_buf_append(buf,len,cap,v.as.rec.tag);  // e.g. Nothing, True (as the compiler folds it)
      } else {
        /* (x = 1; y = 2), a tuple (1, 2) or (1,), Tag (...), () */
        int tuple = 1;
        if (v.as.rec.names)
          for (int i = 0; i < v.as.rec.nfields && tuple; i++) {
            const char *nm = v.as.rec.names[i];
            char want[24]; snprintf(want, sizeof(want), "_%d", i);
            if (strcmp(nm, want) != 0) tuple = 0;
          }
        if (v.as.rec.tag[0]) { mi_buf_append(buf,len,cap,v.as.rec.tag); mi_buf_append(buf,len,cap," ("); }
        else mi_buf_append(buf,len,cap,"(");
        for (int i = 0; i < v.as.rec.nfields; i++) {
          if (i > 0) mi_buf_append(buf,len,cap, tuple ? ", " : "; ");
          if (!tuple) { mi_buf_append(buf,len,cap,v.as.rec.names[i]); mi_buf_append(buf,len,cap," = "); }
          mi_format_val_buf(v.as.rec.fields[i], buf, len, cap);
        }
        if (tuple && v.as.rec.nfields == 1) mi_buf_append(buf,len,cap,",");
        mi_buf_append(buf,len,cap,")");
      }
      break;
    case MI_THUNK: mi_buf_append(buf,len,cap,"<closure>"); break;
    case MI_NATIVE:  mi_buf_append(buf,len,cap,"<closure>"); break;
    case MI_POINTER: { char tmp[64]; snprintf(tmp, sizeof(tmp), "<ptr:%p>", v.as.ptr); mi_buf_append(buf,len,cap,tmp); break; }
    case MI_MANAGED: { char tmp[64]; snprintf(tmp, sizeof(tmp), "<managed:%p>", mi_raw_ptr(v)); mi_buf_append(buf,len,cap,tmp); break; }
  }
}
static MiVal mi_builtin_toString(MiVal v, void *env) {
  (void)env;
  int len = 0, cap = 256;
  char *buf = mi_safe_malloc(cap);
  buf[0] = 0;
  mi_format_val_buf(v, &buf, &len, &cap);
  MiVal result = mi_stringn(buf, len);
  free(buf);
  return result;
}

// An integer-valued double as an Int (bignum beyond int64).  The caller
// has already rounded it; NaN and infinities are rejected by the caller.
static MiVal mi_int_from_integral_double(double d) {
  if (d >= -9223372036854775808.0 && d < 9223372036854775808.0) return mi_int((int64_t)d);
  char buf[400]; snprintf(buf, sizeof(buf), "%.0f", d);
  return mi_sized_big(mi_bn_from_str(buf), 1);
}
// Any integer value as a plain (unsized) Int.
static MiVal mi_plain_int(MiVal v) {
  if (v.type == MI_INT) return v;
  if (v.as.sized.is_big) {
    MiBignum *b = v.as.sized.big;
    return mi_sized_big(b, 1);
  }
  return mi_int(v.as.sized.i);
}

// toInt: Int unchanged; finite Float truncated toward zero; String must be
// [+-]?[0-9]+ (no whitespace).  Anything else gives Nothing.
static MiVal mi_builtin_toInt(MiVal v, void *env) {
  (void)env;
  v = mi_force(v, NULL);
  if (v.type == MI_INT || v.type == MI_SIZED_INT) return mi_just(mi_plain_int(v));
  if (v.type == MI_FLOAT || v.type == MI_FLOAT32) {
    double d = mi_as_double(v);
    if (isnan(d) || isinf(d)) return mi_nothing();
    return mi_just(mi_int_from_integral_double(trunc(d)));
  }
  if (v.type == MI_STRING) {
    const char *s = v.as.str.data; int n = v.as.str.len, i = 0, neg = 0;
    if (i < n && (s[i] == '+' || s[i] == '-')) { neg = (s[i] == '-'); i++; }
    if (i >= n) return mi_nothing();
    for (int j = i; j < n; j++) if (s[j] < '0' || s[j] > '9') return mi_nothing();
    uint64_t acc = 0; int overflow = 0;
    for (int j = i; j < n; j++) {
      uint64_t d = (uint64_t)(s[j] - '0');
      if (acc > (UINT64_MAX - d) / 10) { overflow = 1; break; }
      acc = acc * 10 + d;
    }
    if (!overflow && !neg && acc <= (uint64_t)INT64_MAX) return mi_just(mi_int((int64_t)acc));
    if (!overflow && neg && acc <= (uint64_t)INT64_MAX + 1) return mi_just(mi_int((int64_t)(0 - acc)));
    MiBignum *b = mi_bn_from_str(s + i);
    b->sign = neg && !mi_bn_is_zero(b);
    return mi_just(mi_sized_big(b, 1));
  }
  return mi_nothing();
}

// toFloat: numbers convert; a String is parsed with strtod but may not
// start with whitespace.  Anything else gives Nothing.
static MiVal mi_builtin_toFloat(MiVal v, void *env) {
  (void)env;
  v = mi_force(v, NULL);
  if (mi_is_numeric(v)) return mi_just(mi_float(mi_as_double(v)));
  if (v.type == MI_STRING) {
    const char *s = v.as.str.data;
    if (v.as.str.len == 0 || isspace((unsigned char)s[0])) return mi_nothing();
    char *end; double n = strtod(s, &end);
    if (end != s && end == s + v.as.str.len) return mi_just(mi_float(n));
    return mi_nothing();
  }
  return mi_nothing();
}

// float / round / floor / ceil
static MiVal mi_builtin_float(MiVal v, void *env) {
  (void)env;
  v = mi_force(v, NULL);
  if (!mi_is_numeric(v)) mi_errorf(NULL, "type error: float expects a number, got %s", mi_type_name(v));
  return mi_float(mi_as_double(v));
}
static MiVal mi_float_to_int(MiVal v, const char *fn, double (*conv)(double)) {
  v = mi_force(v, NULL);
  if (v.type == MI_INT || v.type == MI_SIZED_INT) return v;
  if (!mi_is_numeric(v)) mi_errorf(NULL, "type error: %s expects a number, got %s", fn, mi_type_name(v));
  double d = mi_as_double(v);
  if (isnan(d) || isinf(d))
    mi_errorf(NULL, "%s: cannot convert %s to Int", fn, isnan(d) ? "nan" : (d > 0 ? "inf" : "-inf"));
  return mi_int_from_integral_double(conv(d));
}
// round: halves round away from zero
static MiVal mi_builtin_round(MiVal v, void *env) { (void)env; return mi_float_to_int(v, "round", round); }
static MiVal mi_builtin_floor(MiVal v, void *env) { (void)env; return mi_float_to_int(v, "floor", floor); }
static MiVal mi_builtin_ceil(MiVal v, void *env) { (void)env; return mi_float_to_int(v, "ceil", ceil); }

// error msg: abort with a message (a non-string message is converted with
// toString)
static MiVal mi_builtin_toString(MiVal v, void *env);
static MiVal mi_builtin_error(MiVal msg, void *env) {
  (void)env;
  msg = mi_force(msg, NULL);
  if (msg.type != MI_STRING) msg = mi_builtin_toString(msg, NULL);
  mi_error(NULL, msg.as.str.data);
}

// byteAt s i: the byte at index i as an Int (0-255), as Maybe
struct mi_byteAt_env { MiVal str; };
static MiVal mi_builtin_byteAt2(MiVal idx, void *env) {
  struct mi_byteAt_env *e = (struct mi_byteAt_env *)env;
  int64_t i = mi_expect_index(idx, "byteAt");
  if (i < 0 || i >= e->str.as.str.len) return mi_nothing();
  return mi_just(mi_int((unsigned char)e->str.as.str.data[i]));
}
static MiVal mi_builtin_byteAt(MiVal str, void *env) {
  (void)env; struct mi_byteAt_env *e = mi_nenv_alloc(sizeof(struct mi_byteAt_env));
  e->str = mi_expect_string(str, "byteAt"); return mi_native_env_n(mi_builtin_byteAt2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// _fmath1 op x / _fmath2 op x y: the libm functions of std/math
struct mi_fmath_env { MiVal op; MiVal x; };  // mi_int op, mi_float x
static double mi_expect_double(MiVal v, const char *fn) {
  v = mi_force(v, NULL);
  if (!mi_is_numeric(v)) mi_errorf(NULL, "type error: %s expects a number, got %s", fn, mi_type_name(v));
  return mi_as_double(v);
}
static MiVal mi_builtin_fmath1b(MiVal x, void *env) {
  struct mi_fmath_env *e = (struct mi_fmath_env *)env;
  double r;
  if (milang_sys_fmath1(((int)e->op.as.i), mi_expect_double(x, "std/math"), &r) != 0)
    mi_errorf(NULL, "_fmath1: unknown operation %d", ((int)e->op.as.i));
  return mi_float(r);
}
static MiVal mi_builtin_fmath1(MiVal op, void *env) {
  (void)env; struct mi_fmath_env *e = mi_nenv_alloc(sizeof(struct mi_fmath_env));
  e->op = mi_int(mi_expect_index(op, "_fmath1")); return mi_native_env_n(mi_builtin_fmath1b, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
static MiVal mi_builtin_fmath2c(MiVal y, void *env) {
  struct mi_fmath_env *e = (struct mi_fmath_env *)env;
  double r;
  if (milang_sys_fmath2(((int)e->op.as.i), e->x.as.f, mi_expect_double(y, "std/math"), &r) != 0)
    mi_errorf(NULL, "_fmath2: unknown operation %d", ((int)e->op.as.i));
  return mi_float(r);
}
static MiVal mi_builtin_fmath2b(MiVal x, void *env) {
  struct mi_fmath_env *e0 = (struct mi_fmath_env *)env;
  struct mi_fmath_env *e = mi_nenv_alloc(sizeof(struct mi_fmath_env));
  e->op = e0->op; e->x = mi_float(mi_expect_double(x, "std/math"));
  return mi_native_env_n(mi_builtin_fmath2c, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
static MiVal mi_builtin_fmath2(MiVal op, void *env) {
  (void)env; struct mi_fmath_env *e = mi_nenv_alloc(sizeof(struct mi_fmath_env));
  e->op = mi_int(mi_expect_index(op, "_fmath2")); return mi_native_env_n(mi_builtin_fmath2b, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// fromByte n: a one-byte string (n must be 0-255)
static MiVal mi_builtin_fromByte(MiVal n, void *env) {
  (void)env;
  n = mi_force(n, NULL);
  if (n.type != MI_INT && n.type != MI_SIZED_INT)
    mi_errorf(NULL, "type error: fromByte expects an Int, got %s", mi_type_name(n));
  int64_t v = mi_expect_index(n, "fromByte");
  if (v < 0 || v > 255) {
    char tmp[512]; int len = 0, cap = sizeof(tmp);
    char *buf = mi_safe_malloc(cap); buf[0] = 0;
    mi_format_val_buf(n, &buf, &len, &cap);
    snprintf(tmp, sizeof(tmp), "fromByte: %s is not a byte (0-255)", buf); free(buf);
    mi_error(NULL, tmp);
  }
  char c = (char)(unsigned char)v;
  return mi_stringn(&c, 1);
}

// pack fmt list / unpack fmt bytes / unpackAt fmt bytes i: numbers as packed
// little-endian bytes (a string) and back. fmt: f32 f64 i8 i16 i32 i64 u8
// u16 u32.
typedef struct { int width; int is_float; int is_signed; const char *name; } MiPackFmt;
static MiPackFmt mi_pack_fmt(MiVal f, const char *fn) {
  static const MiPackFmt fmts[] = {
    {4, 1, 1, "f32"}, {8, 1, 1, "f64"}, {1, 0, 1, "i8"}, {2, 0, 1, "i16"}, {4, 0, 1, "i32"},
    {8, 0, 1, "i64"}, {1, 0, 0, "u8"}, {2, 0, 0, "u16"}, {4, 0, 0, "u32"} };
  f = mi_expect_string(f, fn);
  for (size_t i = 0; i < sizeof(fmts) / sizeof(fmts[0]); i++)
    if (strlen(fmts[i].name) == (size_t)f.as.str.len && memcmp(fmts[i].name, f.as.str.data, f.as.str.len) == 0)
      return fmts[i];
  mi_errorf(NULL, "%s: unknown format \"%.*s\" (f32 f64 i8 i16 i32 i64 u8 u16 u32)", fn, f.as.str.len, f.as.str.data);
  MiPackFmt none = {1, 0, 0, "?"}; return none;
}
static void mi_pack_put(char *out, MiPackFmt f, MiVal v) {
  uint64_t u;
  if (f.is_float) {
    if (!mi_is_numeric(v)) mi_errorf(NULL, "type error: pack %s expects numbers, got %s", f.name, mi_type_name(v));
    if (f.width == 4) { float x = (float)mi_as_double(v); uint32_t w; memcpy(&w, &x, 4); u = w; }
    else { double x = mi_as_double(v); memcpy(&u, &x, 8); }
  } else {
    if (v.type != MI_INT && v.type != MI_SIZED_INT)
      mi_errorf(NULL, "type error: pack %s expects Ints, got %s", f.name, mi_type_name(v));
    int big = v.type == MI_SIZED_INT && v.as.sized.is_big;
    int64_t n = v.type == MI_INT ? v.as.i : v.as.sized.i;
    int bits = 8 * f.width;
    int fits = !big && (f.is_signed
      ? (bits == 64 || (n >= -((int64_t)1 << (bits - 1)) && n <= ((int64_t)1 << (bits - 1)) - 1))
      : (n >= 0 && n <= (int64_t)(((uint64_t)1 << bits) - 1)));
    if (!fits) {
      char *buf = mi_safe_malloc(256); int len = 0, cap = 256; buf[0] = 0;
      mi_format_val_buf(v, &buf, &len, &cap);
      char tmp[512]; snprintf(tmp, sizeof(tmp), "pack: %s does not fit in %s", buf, f.name); free(buf);
      mi_error(NULL, tmp);
    }
    u = (uint64_t)n;
  }
  for (int k = 0; k < f.width; k++) out[k] = (char)((u >> (8 * k)) & 0xff);
}
static MiVal mi_pack_get(const char *in, MiPackFmt f) {
  uint64_t u = 0;
  for (int k = 0; k < f.width; k++) u |= (uint64_t)(unsigned char)in[k] << (8 * k);
  if (f.is_float) {
    if (f.width == 4) { uint32_t w = (uint32_t)u; float x; memcpy(&x, &w, 4); return mi_float((double)x); }
    double x; memcpy(&x, &u, 8); return mi_float(x);
  }
  int bits = 8 * f.width;
  if (f.is_signed && bits < 64 && ((u >> (bits - 1)) & 1)) u |= ~(((uint64_t)1 << bits) - 1);
  return mi_int((int64_t)u);
}
struct mi_pack_env { MiVal fmt; };
static MiVal mi_builtin_pack2(MiVal lst, void *env) {
  MiPackFmt f = mi_pack_fmt(((struct mi_pack_env *)env)->fmt, "pack");
  size_t cap = 64, n = 0;
  char *buf = (char*)mi_safe_malloc(cap);
  MiVal cur = lst;
  int rc = mi_gc_root_count; mi_gc_root_push(&cur);
  cur = mi_force(cur, NULL);
  while (mi_is_tag(cur, "Cons")) {
    MiVal h = mi_force(cur.as.rec.fields[0], NULL);
    if (n + f.width > cap) { while (cap < n + f.width) cap *= 2; buf = (char*)mi_safe_realloc(buf, cap); }
    mi_pack_put(buf + n, f, h); n += f.width;
    cur = mi_force(cur.as.rec.fields[1], NULL);
  }
  mi_gc_root_count = rc;
  MiVal r = mi_stringn(buf, (int)n);
  free(buf);
  return r;
}
static MiVal mi_builtin_pack(MiVal fmt, void *env) {
  (void)env; struct mi_pack_env *e = mi_nenv_alloc(sizeof(struct mi_pack_env));
  e->fmt = mi_expect_string(fmt, "pack"); (void)mi_pack_fmt(e->fmt, "pack");
  return mi_native_env_n(mi_builtin_pack2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
static MiVal mi_builtin_unpack2(MiVal str, void *env) {
  MiPackFmt f = mi_pack_fmt(((struct mi_pack_env *)env)->fmt, "unpack");
  str = mi_expect_string(str, "unpack");
  if (str.as.str.len % f.width != 0)
    mi_errorf(NULL, "unpack: %d bytes are not a whole number of %s (%d bytes each)", str.as.str.len, f.name, f.width);
  int rc = mi_gc_root_count; mi_gc_root_push(&str);
  MiVal lst = mi_nil(); mi_gc_root_push(&lst);
  for (int i = str.as.str.len / f.width - 1; i >= 0; i--)
    lst = mi_cons(mi_pack_get(str.as.str.data + (size_t)i * f.width, f), lst);
  mi_gc_root_count = rc;
  return lst;
}
static MiVal mi_builtin_unpack(MiVal fmt, void *env) {
  (void)env; struct mi_pack_env *e = mi_nenv_alloc(sizeof(struct mi_pack_env));
  e->fmt = mi_expect_string(fmt, "unpack"); (void)mi_pack_fmt(e->fmt, "unpack");
  return mi_native_env_n(mi_builtin_unpack2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
struct mi_unpackAt_env { MiVal fmt; MiVal str; };
static MiVal mi_builtin_unpackAt3(MiVal idx, void *env) {
  struct mi_unpackAt_env *e = (struct mi_unpackAt_env *)env;
  MiPackFmt f = mi_pack_fmt(e->fmt, "unpackAt");
  int64_t i = mi_expect_index(idx, "unpackAt");
  if (i < 0 || (i + 1) * (int64_t)f.width > (int64_t)e->str.as.str.len) return mi_nothing();
  return mi_just(mi_pack_get(e->str.as.str.data + i * f.width, f));
}
static MiVal mi_builtin_unpackAt2(MiVal str, void *env) {
  struct mi_unpackAt_env *e = mi_nenv_alloc(sizeof(struct mi_unpackAt_env));
  e->fmt = ((struct mi_pack_env *)env)->fmt; e->str = mi_expect_string(str, "unpackAt");
  return mi_native_env_n(mi_builtin_unpackAt3, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
static MiVal mi_builtin_unpackAt(MiVal fmt, void *env) {
  (void)env; struct mi_pack_env *e = mi_nenv_alloc(sizeof(struct mi_pack_env));
  e->fmt = mi_expect_string(fmt, "unpackAt"); (void)mi_pack_fmt(e->fmt, "unpackAt");
  return mi_native_env_n(mi_builtin_unpackAt2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// ── Bitwise and / or / xor ──
// Integers behave as infinite two's complement (like Haskell's Integer);
// fixed-width operands follow the arithmetic rules (result takes the sized
// operand's width/signedness and wraps).
static void mi_bn_to_twos(MiBignum *b, uint32_t *out, int n) {
  for (int i = 0; i < n; i++) out[i] = i < b->len ? b->digits[i] : 0;
  if (b->sign) {  // negate: invert, add one
    uint64_t carry = 1;
    for (int i = 0; i < n; i++) { uint64_t v = (uint64_t)(uint32_t)~out[i] + carry; out[i] = (uint32_t)v; carry = v >> 32; }
  }
}
static MiBignum *mi_bn_from_twos(const uint32_t *in, int n) {
  MiBignum *r = mi_bn_alloc(n);
  int neg = (in[n - 1] >> 31) & 1;
  uint64_t carry = 1;
  for (int i = 0; i < n; i++) {
    if (neg) { uint64_t v = (uint64_t)(uint32_t)~in[i] + carry; r->digits[i] = (uint32_t)v; carry = v >> 32; }
    else r->digits[i] = in[i];
  }
  r->len = n; r->sign = neg; mi_bn_trim(r); return r;
}
static uint64_t mi_bitop64(char op, uint64_t a, uint64_t b) {
  return op == '&' ? (a & b) : op == '|' ? (a | b) : (a ^ b);
}
static MiVal mi_bitop(char op, const char *fn, MiVal a, MiVal b) {
  a = mi_force(a, NULL); b = mi_force(b, NULL);
  if (!mi_is_int_val(a) || !mi_is_int_val(b))
    mi_errorf(NULL, "type error: %s expects Ints, got %s and %s", fn, mi_type_name(a), mi_type_name(b));
  if (a.type == MI_INT && b.type == MI_INT)
    return mi_int((int64_t)mi_bitop64(op, (uint64_t)a.as.i, (uint64_t)b.as.i));
  int a_sized = a.type == MI_SIZED_INT, b_sized = b.type == MI_SIZED_INT;
  int a_fixed = a_sized && a.as.sized.width != 0, b_fixed = b_sized && b.as.sized.width != 0;
  int w = 0, s = 1;
  if (a_fixed && b_fixed) {
    w = a.as.sized.width > b.as.sized.width ? a.as.sized.width : b.as.sized.width;
    s = a.as.sized.is_signed || b.as.sized.is_signed;
  } else if (a_fixed) { w = a.as.sized.width; s = a.as.sized.is_signed; }
  else if (b_fixed) { w = b.as.sized.width; s = b.as.sized.is_signed; }
  int a_big = a_sized && a.as.sized.is_big, b_big = b_sized && b.as.sized.is_big;
  if (w != 0) {
    uint64_t ua = a_big ? mi_bn_low64(a.as.sized.big) : (uint64_t)mi_int_val_i64(a);
    uint64_t ub = b_big ? mi_bn_low64(b.as.sized.big) : (uint64_t)mi_int_val_i64(b);
    return mi_sized_wrap(mi_bitop64(op, ua, ub), w, s);
  }
  if (!a_big && !b_big)
    return mi_sized_big(mi_bn_from_i64((int64_t)mi_bitop64(op, (uint64_t)mi_int_val_i64(a), (uint64_t)mi_int_val_i64(b))), s);
  MiBignum *ba = a_big ? a.as.sized.big : mi_bn_from_i64(mi_int_val_i64(a));
  MiBignum *bb = b_big ? b.as.sized.big : mi_bn_from_i64(mi_int_val_i64(b));
  int n = (ba->len > bb->len ? ba->len : bb->len) + 1;
  uint32_t *ta = mi_safe_malloc(n * sizeof(uint32_t)), *tb = mi_safe_malloc(n * sizeof(uint32_t));
  mi_bn_to_twos(ba, ta, n); mi_bn_to_twos(bb, tb, n);
  for (int i = 0; i < n; i++) ta[i] = (uint32_t)mi_bitop64(op, ta[i], tb[i]);
  MiBignum *r = mi_bn_from_twos(ta, n);
  free(ta); free(tb);
  return mi_sized_big(r, s);
}
#define MI_BITOP_BUILTIN(name, opch) \
  static MiVal mi_builtin_##name##2(MiVal b, void *env) { return mi_bitop(opch, #name, *(MiVal *)env, b); } \
  static MiVal mi_builtin_##name(MiVal a, void *env) { \
    (void)env; MiVal *e = mi_nenv_alloc(sizeof(MiVal)); *e = a; return mi_native_env_n(mi_builtin_##name##2, e, 1); }
MI_BITOP_BUILTIN(bitAnd, '&')
MI_BITOP_BUILTIN(bitOr, '|')
MI_BITOP_BUILTIN(bitXor, '^')

// ── Sized integer runtime builtins ──
struct mi_sized_env { MiVal width; };
static MiVal mi_sized_convert(MiVal val, int w, int s) {
  val = mi_force(val, NULL);
  if (val.type == MI_INT) return mi_sized_int(val.as.i, w, s);
  if (val.type != MI_SIZED_INT)
    mi_errorf(NULL, "type error: %s' expects an Int, got %s", s ? "Int" : "UInt", mi_type_name(val));
  if (val.as.sized.is_big) {
    if (w == 0) { MiVal r = val; r.as.sized.width = 0; r.as.sized.is_signed = s; return r; }
    return mi_sized_wrap(mi_bn_low64(val.as.sized.big), w, s);
  }
  return mi_sized_int(val.as.sized.i, w, s);
}
static MiVal mi_builtin_sized_int2(MiVal val, void *env) {
  return mi_sized_convert(val, (int)((struct mi_sized_env *)env)->width.as.i, 1);
}
static MiVal mi_builtin_sized_int(MiVal width, void *env) {
  (void)env; struct mi_sized_env *e = mi_nenv_alloc(sizeof(struct mi_sized_env));
  e->width = mi_int(width.as.i); return mi_native_env_n(mi_builtin_sized_int2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
static MiVal mi_builtin_sized_uint2(MiVal val, void *env) {
  return mi_sized_convert(val, (int)((struct mi_sized_env *)env)->width.as.i, 0);
}
static MiVal mi_builtin_sized_uint(MiVal width, void *env) {
  (void)env; struct mi_sized_env *e = mi_nenv_alloc(sizeof(struct mi_sized_env));
  e->width = mi_int(width.as.i); return mi_native_env_n(mi_builtin_sized_uint2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// ── Record introspection ──
static MiVal mi_builtin_fields(MiVal v, void *env) {
  (void)env; v = mi_force(v, NULL);
  if (v.type != MI_RECORD) return mi_nil();
  MiVal lst = mi_nil();
  for (int i = v.as.rec.nfields - 1; i >= 0; i--) lst = mi_cons(v.as.rec.fields[i], lst);
  return lst;
}
static MiVal mi_builtin_fieldNames(MiVal v, void *env) {
  (void)env; v = mi_force(v, NULL);
  if (v.type != MI_RECORD) return mi_nil();
  MiVal lst = mi_nil();
  for (int i = v.as.rec.nfields - 1; i >= 0; i--) lst = mi_cons(mi_string(v.as.rec.names[i]), lst);
  return lst;
}
static MiVal mi_builtin_tag(MiVal v, void *env) {
  (void)env; v = mi_force(v, NULL);
  if (v.type != MI_RECORD) return mi_string("");
  return mi_string(v.as.rec.tag);
}
// pointerType p: the C type a pointer points to ("" when not known)
static MiVal mi_builtin_pointerType(MiVal v, void *env) {
  (void)env; v = mi_force(v, NULL);
  const char *t = mi_ptr_ctype(v);
  return mi_string(t ? t : "");
}
// typeOf v: "Int", "Float", "Str", "Record", "Function" or "Pointer"
static MiVal mi_builtin_typeOf(MiVal v, void *env) {
  (void)env; v = mi_force(v, NULL);
  switch (v.type) {
  case MI_INT: case MI_SIZED_INT: return mi_string("Int");
  case MI_FLOAT: case MI_FLOAT32: return mi_string("Float");
  case MI_STRING: return mi_string("Str");
  case MI_RECORD: return mi_string("Record");
  case MI_POINTER: case MI_MANAGED: return mi_string("Pointer");
  default: return mi_string("Function");
  }
}
struct mi_getField_env { MiVal rec; };
static MiVal mi_builtin_getField2(MiVal name, void *env) {
  struct mi_getField_env *e = (struct mi_getField_env *)env;
  name = mi_force(name, NULL);
  if (name.type != MI_STRING) return mi_nothing();
  for (int i = 0; i < e->rec.as.rec.nfields; i++) {
    if (strcmp(e->rec.as.rec.names[i], name.as.str.data) == 0) return mi_just(e->rec.as.rec.fields[i]);
  }
  return mi_nothing();
}
static MiVal mi_builtin_getField2_notfound(MiVal name, void *env) {
  (void)name; (void)env; return mi_nothing();
}
static MiVal mi_builtin_getField(MiVal rec, void *env) {
  (void)env; rec = mi_force(rec, NULL);
  if (rec.type != MI_RECORD) return mi_native_env(mi_builtin_getField2_notfound, NULL);
  struct mi_getField_env *e = mi_nenv_alloc(sizeof(struct mi_getField_env));
  e->rec = rec; return mi_native_env_n(mi_builtin_getField2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
// A field name made at run time (setField's), kept for good: a record's
// names are plain C strings the collector does not follow, so one must not
// point into a string's bytes, which a collection moves or reuses. One copy
// of each name, in a hash table (shared by all threads).
static const char *mi_field_name(const char *s, size_t n) {
  static char **tab = NULL; static size_t cap = 0, used = 0;
#ifdef MI_THREADS
  static pthread_mutex_t mu = PTHREAD_MUTEX_INITIALIZER;
  pthread_mutex_lock(&mu);
#endif
  if (2 * (used + 1) > cap) {
    size_t ncap = cap ? cap * 2 : 256;
    char **nt = (char **)calloc(ncap, sizeof(char *));
    if (!nt) { fprintf(stderr, "milang: out of memory\n"); abort(); }
    for (size_t i = 0; i < cap; i++) if (tab[i]) {
      size_t h = 1469598103934665603ull;
      for (const char *q = tab[i]; *q; q++) h = (h ^ (unsigned char)*q) * 1099511628211ull;
      size_t j = h & (ncap - 1);
      while (nt[j]) j = (j + 1) & (ncap - 1);
      nt[j] = tab[i];
    }
    free(tab); tab = nt; cap = ncap;
  }
  size_t h = 1469598103934665603ull;
  for (size_t i = 0; i < n; i++) h = (h ^ (unsigned char)s[i]) * 1099511628211ull;
  size_t j = h & (cap - 1);
  while (tab[j] && !(strlen(tab[j]) == n && memcmp(tab[j], s, n) == 0)) j = (j + 1) & (cap - 1);
  if (!tab[j]) {
    char *c = mi_safe_malloc(n + 1); memcpy(c, s, n); c[n] = '\0';
    tab[j] = c; used++;
  }
  const char *r = tab[j];
#ifdef MI_THREADS
  pthread_mutex_unlock(&mu);
#endif
  return r;
}
struct mi_setField_env { MiVal rec; };
struct mi_setField_env2 { MiVal rec; MiVal name; };
static MiVal mi_builtin_setField3(MiVal val, void *env) {
  struct mi_setField_env2 *e = (struct mi_setField_env2 *)env;
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = e->rec.as.rec.tag;
  int n = e->rec.as.rec.nfields;
  int found = 0;
  for (int i = 0; i < n; i++) if (strcmp(e->rec.as.rec.names[i], e->name.as.str.data) == 0) found = 1;
  int nn = found ? n : n + 1;
  r.as.rec.nfields = nn;
  r.as.rec.names = mi_alloc(sizeof(const char*) * nn);
  r.as.rec.fields = mi_alloc(sizeof(MiVal) * nn);
  for (int i = 0; i < n; i++) {
    r.as.rec.names[i] = e->rec.as.rec.names[i];
    r.as.rec.fields[i] = (strcmp(e->rec.as.rec.names[i], e->name.as.str.data) == 0) ? val : e->rec.as.rec.fields[i];
  }
  if (!found) { r.as.rec.names[n] = mi_field_name(e->name.as.str.data, (size_t)e->name.as.str.len); r.as.rec.fields[n] = val; }
  return r;
}
static MiVal mi_builtin_setField_ignore(MiVal val, void *env) { (void)val; return *(MiVal *)env; }
static MiVal mi_builtin_setField_ignore2(MiVal name, void *env) {
  (void)name; return mi_native_env_n(mi_builtin_setField_ignore, env, 1);
}
static MiVal mi_builtin_setField2(MiVal name, void *env) {
  struct mi_setField_env *e = (struct mi_setField_env *)env;
  name = mi_force(name, NULL);
  if (name.type != MI_STRING) { MiVal *r = mi_nenv_alloc(sizeof(MiVal)); *r = e->rec; return mi_native_env_n(mi_builtin_setField_ignore, r, 1); }
  struct mi_setField_env2 *e2 = mi_nenv_alloc(sizeof(struct mi_setField_env2));
  e2->rec = e->rec; e2->name = name;
  return mi_native_env_n(mi_builtin_setField3, e2, (int)(sizeof(*e2) / sizeof(MiVal)));
}
static MiVal mi_builtin_setField(MiVal rec, void *env) {
  (void)env; rec = mi_force(rec, NULL);
  if (rec.type != MI_RECORD) { MiVal *r = mi_nenv_alloc(sizeof(MiVal)); *r = rec; return mi_native_env_n(mi_builtin_setField_ignore2, r, 1); }
  struct mi_setField_env *e = mi_nenv_alloc(sizeof(struct mi_setField_env));
  e->rec = rec; return mi_native_env_n(mi_builtin_setField2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// ── Builtins called with all their arguments ──
// The code generator calls these instead of applying the curried builtin
// one argument at a time (each step allocating the next stage's
// environment). Arguments are checked in the same order, with the same
// errors; the last stage's environment is on the stack, its fields roots.
static MiVal mi_call_slice(MiVal v, MiVal start, MiVal end) {
  int rc = mi_gc_root_count;
  struct mi_slice_env2 e; e.val = v; e.start = 0;
  mi_gc_root_push(&e.val); mi_gc_root_push(&start); mi_gc_root_push(&end);
  e.val = mi_force(e.val, NULL);
  if (e.val.type != MI_STRING && !mi_is_tag(e.val, "Nil") && !mi_is_tag(e.val, "Cons"))
    mi_errorf(NULL, "type error: slice expects a String or List, got %s", mi_type_name(e.val));
  e.start = mi_expect_index(start, "slice");
  MiVal r = mi_builtin_slice3(end, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_indexOf(MiVal h, MiVal needle) {
  int rc = mi_gc_root_count;
  struct mi_indexOf_env e; e.haystack = h;
  mi_gc_root_push(&e.haystack); mi_gc_root_push(&needle);
  e.haystack = mi_expect_string(e.haystack, "indexOf");
  MiVal r = mi_builtin_indexOf2(needle, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_split(MiVal str, MiVal delim) {
  int rc = mi_gc_root_count;
  struct mi_split_env e; e.str = str;
  mi_gc_root_push(&e.str); mi_gc_root_push(&delim);
  e.str = mi_expect_string(e.str, "split");
  MiVal r = mi_builtin_split2(delim, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_joinStr(MiVal sep, MiVal lst) {
  int rc = mi_gc_root_count;
  struct mi_joinStr_env e; e.sep = sep;
  mi_gc_root_push(&e.sep); mi_gc_root_push(&lst);
  e.sep = mi_expect_string(e.sep, "join");
  MiVal r = mi_builtin_joinStr2(lst, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_replace(MiVal str, MiVal old, MiVal new_str) {
  int rc = mi_gc_root_count;
  struct mi_replace_env2 e; e.str = str; e.old = old;
  mi_gc_root_push(&e.str); mi_gc_root_push(&e.old); mi_gc_root_push(&new_str);
  e.str = mi_expect_string(e.str, "replace");
  e.old = mi_expect_string(e.old, "replace");
  MiVal r = mi_builtin_replace3(new_str, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_pack(MiVal fmt, MiVal lst) {
  int rc = mi_gc_root_count;
  struct mi_pack_env e; e.fmt = fmt;
  mi_gc_root_push(&e.fmt); mi_gc_root_push(&lst);
  e.fmt = mi_expect_string(e.fmt, "pack");
  MiVal r = mi_builtin_pack2(lst, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_unpack(MiVal fmt, MiVal str) {
  int rc = mi_gc_root_count;
  struct mi_pack_env e; e.fmt = fmt;
  mi_gc_root_push(&e.fmt); mi_gc_root_push(&str);
  e.fmt = mi_expect_string(e.fmt, "unpack");
  MiVal r = mi_builtin_unpack2(str, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_unpackAt(MiVal fmt, MiVal str, MiVal idx) {
  int rc = mi_gc_root_count;
  struct mi_unpackAt_env e; e.fmt = fmt; e.str = str;
  mi_gc_root_push(&e.fmt); mi_gc_root_push(&e.str); mi_gc_root_push(&idx);
  e.fmt = mi_expect_string(e.fmt, "unpackAt"); e.str = mi_expect_string(e.str, "unpackAt");
  MiVal r = mi_builtin_unpackAt3(idx, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_byteAt(MiVal str, MiVal idx) {
  int rc = mi_gc_root_count;
  struct mi_byteAt_env e; e.str = str;
  mi_gc_root_push(&e.str); mi_gc_root_push(&idx);
  e.str = mi_expect_string(e.str, "byteAt");
  MiVal r = mi_builtin_byteAt2(idx, &e);
  mi_gc_root_count = rc; return r;
}
// byteAt s i as the code generator matches on it: the byte, or -1 for
// Nothing (no Just record made)
static int64_t mi_byte_index(MiVal str, MiVal idx) {
  int rc = mi_gc_root_count;
  mi_gc_root_push(&str); mi_gc_root_push(&idx);
  str = mi_expect_string(str, "byteAt");
  int64_t i = mi_expect_index(idx, "byteAt");
  mi_gc_root_count = rc;
  return (i < 0 || i >= str.as.str.len) ? -1 : (int64_t)(unsigned char)str.as.str.data[i];
}
static MiVal mi_call_getField(MiVal rec, MiVal name) {
  int rc = mi_gc_root_count;
  struct mi_getField_env e; e.rec = rec;
  mi_gc_root_push(&e.rec); mi_gc_root_push(&name);
  e.rec = mi_force(e.rec, NULL);
  MiVal r = e.rec.type != MI_RECORD ? mi_nothing() : mi_builtin_getField2(name, &e);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_setField(MiVal rec, MiVal name, MiVal val) {
  int rc = mi_gc_root_count;
  struct mi_setField_env2 e; e.rec = rec; e.name = name;
  mi_gc_root_push(&e.rec); mi_gc_root_push(&e.name); mi_gc_root_push(&val);
  MiVal r;
  e.rec = mi_force(e.rec, NULL);
  if (e.rec.type != MI_RECORD) r = e.rec;
  else {
    e.name = mi_force(e.name, NULL);
    r = e.name.type != MI_STRING ? e.rec : mi_builtin_setField3(val, &e);
  }
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_bitop(char op, const char *fn, MiVal a, MiVal b) {
  int rc = mi_gc_root_count; mi_gc_root_push(&a); mi_gc_root_push(&b);
  a = mi_force(a, NULL); b = mi_force(b, NULL);
  MiVal r = mi_bitop(op, fn, a, b);
  mi_gc_root_count = rc; return r;
}
static MiVal mi_call_bitAnd(MiVal a, MiVal b) { return mi_call_bitop('&', "bitAnd", a, b); }
static MiVal mi_call_bitOr(MiVal a, MiVal b) { return mi_call_bitop('|', "bitOr", a, b); }
static MiVal mi_call_bitXor(MiVal a, MiVal b) { return mi_call_bitop('^', "bitXor", a, b); }
static MiVal mi_call_fmath1(MiVal op, MiVal x) {
  struct mi_fmath_env e; e.op = mi_int(mi_expect_index(op, "_fmath1")); e.x = mi_int(0);
  return mi_builtin_fmath1b(x, &e);
}
static MiVal mi_call_fmath2(MiVal op, MiVal x, MiVal y) {
  int rc = mi_gc_root_count; mi_gc_root_push(&x); mi_gc_root_push(&y);
  struct mi_fmath_env e; e.op = mi_int(mi_expect_index(op, "_fmath2"));
  e.x = mi_float(mi_expect_double(x, "std/math"));
  MiVal r = mi_builtin_fmath2c(y, &e);
  mi_gc_root_count = rc; return r;
}

// ── gc_manage builtin: wraps pointer + native free → MI_MANAGED ──
static MiVal mi_builtin_gc_manage2(MiVal free_fn, void *env) {
  MiVal ptr_val = *(MiVal*)env;
  MiGcManaged *m = (MiGcManaged*)mi_safe_malloc(sizeof(MiGcManaged));
  m->ptr = mi_maybe_ptr(ptr_val); m->c_finalizer = NULL; m->native_fn = free_fn;
  m->ctype = mi_ptr_ctype(ptr_val);
  m->gc_mark = 0; m->finalized = 0; m->owner = mi_heap_id;
  m->gc_next = mi_gc_managed_list; mi_gc_managed_list = m;
  MiVal r; r.type = MI_MANAGED; r.as.ptr = m; return r;
}
static MiVal mi_builtin_gc_manage(MiVal ptr, void *env) {
  (void)env; MiVal *stored = mi_nenv_alloc(sizeof(MiVal)); *stored = ptr;
  return mi_native_env_n(mi_builtin_gc_manage2, stored, 1);
}

// ── World / IO ──
static MiVal mi_ok(MiVal v) {
  return mi_make_rec_s("Ok", 1, mi_names_value, &v);
}
static MiVal mi_err(const char *msg) {
  MiVal m = mi_string(msg);
  return mi_make_rec_s("Err", 1, mi_names_msg, &m);
}

/* Err "what: path: why" (why: the error code's text) */
static MiVal mi_sys_err(const char *what, MiVal path, int code) {
  char why[256]; milang_sys_reason(code, why, (int)sizeof(why));
  size_t n = strlen(what) + (size_t)path.as.str.len + strlen(why) + 8;
  char *buf = malloc(n);
  snprintf(buf, n, "%s: %s: %s", what, path.as.str.data, why);
  MiVal r = mi_err(buf);
  free(buf);
  return r;
}

static MiVal mi_world_readFile(MiVal path, void *env) {
  MI_NO_PAR("readFile");
  (void)env;
  path = mi_expect_string(path, "fs.read.file");
  /* (a folder opens on some systems, and reads as nothing) */
  milang_sys_statbuf st;
  int code = milang_sys_stat2(path.as.str.data, 1, &st) == 0 && st.kind == 2 ? EISDIR : 0;
  FILE *f = code ? NULL : fopen(path.as.str.data, "rb");
  if (!f) return mi_sys_err("Cannot open file", path, code ? code : milang_sys_errno());
  size_t cap = 65536, total = 0, n;
  char *contents = mi_safe_malloc(cap);
  while ((n = fread(contents + total, 1, cap - total, f)) > 0) {
    total += n;
    if (total == cap) { cap *= 2; contents = mi_safe_realloc(contents, cap); }
  }
  int failed = ferror(f) ? milang_sys_errno() : 0;
  fclose(f);
  if (failed) { free(contents); return mi_sys_err("Cannot read file", path, failed); }
  MiVal r = mi_ok(mi_stringn(contents, (int)total));
  free(contents);
  return r;
}

struct mi_wf_env { MiVal path; };
static MiVal mi_write_file(MiVal pathv, MiVal contents, const char *mode, const char *fn, const char *what) {
  contents = mi_expect_string(contents, fn);
  FILE *f = fopen(pathv.as.str.data, mode);
  if (!f) {
    char buf[512]; snprintf(buf, sizeof(buf), "Cannot %s file: %s", what, pathv.as.str.data);
    return mi_err(buf);
  }
  size_t written = fwrite(contents.as.str.data, 1, contents.as.str.len, f);
  int closed = fclose(f);
  if (written != (size_t)contents.as.str.len || closed != 0) {
    char buf[512]; snprintf(buf, sizeof(buf), "Cannot %s file: %s", what, pathv.as.str.data);
    return mi_err(buf);
  }
  return mi_ok(mi_int(0));
}
static MiVal mi_world_writeFile2(MiVal contents, void *env) {
  MI_NO_PAR("writeFile");
  return mi_write_file(((struct mi_wf_env *)env)->path, contents, "wb", "fs.write.file", "write");
}
static MiVal mi_world_writeFile(MiVal path, void *env) {
  MI_NO_PAR("writeFile");
  (void)env; struct mi_wf_env *e = mi_nenv_alloc(sizeof(struct mi_wf_env));
  e->path = mi_expect_string(path, "fs.write.file"); return mi_native_env_n(mi_world_writeFile2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}
static MiVal mi_world_appendFile2(MiVal contents, void *env) {
  MI_NO_PAR("appendFile");
  return mi_write_file(((struct mi_wf_env *)env)->path, contents, "ab", "fs.write.append", "append to");
}
static MiVal mi_world_appendFile(MiVal path, void *env) {
  MI_NO_PAR("appendFile");
  (void)env; struct mi_wf_env *e = mi_nenv_alloc(sizeof(struct mi_wf_env));
  e->path = mi_expect_string(path, "fs.write.append"); return mi_native_env_n(mi_world_appendFile2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

static MiVal mi_world_exists(MiVal path, void *env) {
  MI_NO_PAR("exists");
  (void)env;
  path = mi_expect_string(path, "fs.read.exists");
  FILE *f = fopen(path.as.str.data, "r");
  if (f) { fclose(f); return mi_int(1); }
  return mi_int(0);
}

static MiVal mi_world_remove(MiVal path, void *env) {
  MI_NO_PAR("remove");
  (void)env;
  path = mi_expect_string(path, "fs.write.remove");
  if (remove(path.as.str.data) == 0) return mi_ok(mi_int(0));
  char buf[512]; snprintf(buf, sizeof(buf), "Cannot remove: %s", path.as.str.data);
  return mi_err(buf);
}

// readLine prompt: Just the next line of stdin (without its newline), or
// Nothing at end of input.  A non-empty String prompt is printed first.
static MiVal mi_world_readLine(MiVal prompt, void *env) {
  MI_NO_PAR("readLine");
  (void)env;
  prompt = mi_force(prompt, NULL);
  if (prompt.type == MI_STRING && prompt.as.str.len > 0) {
    fwrite(prompt.as.str.data, 1, prompt.as.str.len, stdout);
  }
  fflush(stdout);
  size_t cap = 256, len = 0;
  char *buf = mi_safe_malloc(cap);
  int c, got_any = 0;
  while ((c = fgetc(stdin)) != EOF) {
    got_any = 1;
    if (c == '\n') break;
    if (len + 1 >= cap) { cap *= 2; buf = mi_safe_realloc(buf, cap); }
    buf[len++] = (char)c;
  }
  if (!got_any) { free(buf); return mi_nothing(); }
  if (len > 0 && buf[len - 1] == '\r') len--;  // tolerate CRLF input
  MiVal r = mi_just(mi_stringn(buf, (int)len));
  free(buf);
  return r;
}

// getEnv name: Just the value, or Nothing if unset
static MiVal mi_world_getEnv(MiVal name, void *env) {
  MI_NO_PAR("getEnv");
  (void)env;
  name = mi_expect_string(name, "getEnv");
  const char *val = getenv(name.as.str.data);
  if (val) return mi_just(mi_string(val));
  return mi_nothing();
}

// exec cmd args: run `cmd` through the shell with each argument passed
// literally (single-quoted), and return Ok output or Err message.
struct mi_exec_env { MiVal cmd; };
static void mi_sb_append(char **buf, size_t *len, size_t *cap, const char *s, size_t n) {
  while (*len + n + 1 > *cap) { *cap *= 2; *buf = mi_safe_realloc(*buf, *cap); }
  memcpy(*buf + *len, s, n); *len += n; (*buf)[*len] = '\0';
}
static MiVal mi_world_exec2(MiVal args, void *env) {
  MI_NO_PAR("process.exec");
  struct mi_exec_env *e = (struct mi_exec_env *)env;
  size_t cap = 256, len = 0;
  char *cmdline = mi_safe_malloc(cap); cmdline[0] = '\0';
  mi_sb_append(&cmdline, &len, &cap, e->cmd.as.str.data, e->cmd.as.str.len);
  MiVal cur = mi_force(args, NULL);
  while (mi_is_tag(cur, "Cons")) {
    MiVal a = mi_expect_string(cur.as.rec.fields[0], "process.exec");
#ifdef _WIN32
    mi_sb_append(&cmdline, &len, &cap, " \"", 2);
    for (int i = 0; i < a.as.str.len; i++) {
      if (a.as.str.data[i] == '"') mi_sb_append(&cmdline, &len, &cap, "\\\"", 2);
      else mi_sb_append(&cmdline, &len, &cap, a.as.str.data + i, 1);
    }
    mi_sb_append(&cmdline, &len, &cap, "\"", 1);
#else
    mi_sb_append(&cmdline, &len, &cap, " '", 2);
    for (int i = 0; i < a.as.str.len; i++) {
      if (a.as.str.data[i] == '\'') mi_sb_append(&cmdline, &len, &cap, "'\\''", 4);
      else mi_sb_append(&cmdline, &len, &cap, a.as.str.data + i, 1);
    }
    mi_sb_append(&cmdline, &len, &cap, "'", 1);
#endif
    cur = mi_force(cur.as.rec.fields[1], NULL);
  }
  fflush(stdout);
  FILE *p = popen(cmdline, "r");
  free(cmdline);
  if (!p) return mi_err("Failed to execute command");
  size_t ocap = 65536, total = 0, n;
  char *output = mi_safe_malloc(ocap);
  while ((n = fread(output + total, 1, ocap - total, p)) > 0) {
    total += n;
    if (total == ocap) { ocap *= 2; output = mi_safe_realloc(output, ocap); }
  }
  int status = pclose(p);
#ifndef _WIN32
  if (status != -1 && WIFEXITED(status)) status = WEXITSTATUS(status);
#endif
  if (status != 0) {
    free(output);
    char buf[512]; snprintf(buf, sizeof(buf), "Command exited with status %d", status);
    return mi_err(buf);
  }
  MiVal r = mi_ok(mi_stringn(output, (int)total));
  free(output);
  return r;
}
static MiVal mi_world_exec(MiVal cmd, void *env) {
  MI_NO_PAR("process.exec");
  (void)env; struct mi_exec_env *e = mi_nenv_alloc(sizeof(struct mi_exec_env));
  e->cmd = mi_expect_string(cmd, "process.exec"); return mi_native_env_n(mi_world_exec2, e, (int)(sizeof(*e) / sizeof(MiVal)));
}

// run (cmd = "git"; args = [...]; stdin = ""; cwd = "."; env = ["K=v"]):
// the program run directly (no shell), every field but cmd optional.
// Ok (status; stdout; stderr) once it ran (whatever its status), or
// Err message when it could not be started.
static int mi_rec_find(MiVal rec, const char *name, MiVal *out) {
  for (int i = 0; i < rec.as.rec.nfields; i++)
    if (strcmp(rec.as.rec.names[i], name) == 0) { *out = mi_force(rec.as.rec.fields[i], NULL); return 1; }
  return 0;
}
static MiVal mi_world_run(MiVal spec, void *env) {
  MI_NO_PAR("process.run");
  (void)env;
  // (forcing a lazy field can run code that collects the arena: keep the
  // record rooted while reading it, and copy every string out at once)
  int rc = mi_gc_root_count;
  spec = mi_force(spec, NULL);
  mi_gc_root_push(&spec);
  if (spec.type != MI_RECORD) mi_errorf(NULL, "type error: process.run expects a record (cmd = ...; args = [...]), got %s", mi_type_name(spec));
  MiVal v = mi_int(0), cur = mi_int(0);
  mi_gc_root_push(&v); mi_gc_root_push(&cur);
  if (!mi_rec_find(spec, "cmd", &v)) mi_errorf(NULL, "process.run: the record needs a cmd field");
  char *cmd = strdup(mi_expect_string(v, "process.run cmd").as.str.data);
  int argc = 1, cap = 8;
  char **argv = mi_safe_malloc(cap * sizeof(char *));
  argv[0] = cmd;
  if (mi_rec_find(spec, "args", &cur)) {
    while (mi_is_tag(cur, "Cons")) {
      char *a = strdup(mi_expect_string(cur.as.rec.fields[0], "process.run args").as.str.data);
      if (argc + 2 > cap) { cap *= 2; argv = mi_safe_realloc(argv, cap * sizeof(char *)); }
      argv[argc++] = a;
      cur = mi_force(cur.as.rec.fields[1], NULL);
    }
  }
  argv[argc] = NULL;
  char *in = NULL; size_t inlen = 0;
  if (mi_rec_find(spec, "stdin", &v)) {
    v = mi_expect_string(v, "process.run stdin");
    inlen = (size_t)v.as.str.len; in = mi_safe_malloc(inlen + 1); memcpy(in, v.as.str.data, inlen);
  }
  char *cwd = NULL;
  if (mi_rec_find(spec, "cwd", &v)) cwd = strdup(mi_expect_string(v, "process.run cwd").as.str.data);
  char **envs = NULL;
  if (mi_rec_find(spec, "env", &cur)) {
    int n = 0, ecap = 8;
    envs = mi_safe_malloc(ecap * sizeof(char *));
    while (mi_is_tag(cur, "Cons")) {
      char *e = strdup(mi_expect_string(cur.as.rec.fields[0], "process.run env").as.str.data);
      if (!strchr(e, '=')) mi_errorf(NULL, "process.run: env entries are \"NAME=value\", got \"%s\"", e);
      if (n + 2 > ecap) { ecap *= 2; envs = mi_safe_realloc(envs, ecap * sizeof(char *)); }
      envs[n++] = e;
      cur = mi_force(cur.as.rec.fields[1], NULL);
    }
    envs[n] = NULL;
  }
  mi_gc_root_count = rc;
  char *out, *err; size_t outlen, errlen; int status; const char *msg = NULL;
  int r = milang_sys_run(argv, cwd, envs, in ? in : "", inlen, &out, &outlen, &err, &errlen, &status, &msg);
  char buf[1024];
  if (r != 0) snprintf(buf, sizeof(buf), "%s: %s", msg, cmd);
  for (int i = 0; i < argc; i++) free(argv[i]);
  free(argv); free(in); free(cwd);
  if (envs) { for (char **e = envs; *e; e++) free(*e); free(envs); }
  if (r != 0) return mi_err(buf);
  const char **names = mi_alloc(3 * sizeof(const char*));
  MiVal *fields = mi_alloc(3 * sizeof(MiVal));
  names[0] = "status"; fields[0] = mi_int(status);
  names[1] = "stdout"; fields[1] = mi_stringn(out, (int)outlen);
  names[2] = "stderr"; fields[2] = mi_stringn(err, (int)errlen);
  free(out); free(err);
  MiVal res; res.type = MI_RECORD; res.as.rec.fixed_names = 0; res.as.rec.tag = ""; res.as.rec.nfields = 3;
  res.as.rec.names = names; res.as.rec.fields = fields;
  return mi_ok(res);
}

// spawn (cmd = "wish"; args = [...]; cwd = "."; env = ["K=v"]): a program
// that keeps running, its input and output piped to us (its errors go to
// ours); the platform code (milang_sys.c) keeps a table of them, and stops
// those still running when we exit. Ok (Process (id; pid)), or Err message.
static double mi_expect_seconds(MiVal v, const char *fn);
static const char *mi_process_names[] = { "id", "pid" };
static MiVal mi_world_spawn(MiVal spec, void *env) {
  MI_NO_PAR("process.spawn");
  (void)env;
  int rc = mi_gc_root_count;
  spec = mi_force(spec, NULL);
  mi_gc_root_push(&spec);
  if (spec.type != MI_RECORD) mi_errorf(NULL, "type error: process.spawn expects a record (cmd = ...; args = [...]), got %s", mi_type_name(spec));
  MiVal v = mi_int(0), cur = mi_int(0);
  mi_gc_root_push(&v); mi_gc_root_push(&cur);
  if (!mi_rec_find(spec, "cmd", &v)) mi_errorf(NULL, "process.spawn: the record needs a cmd field");
  char *cmd = strdup(mi_expect_string(v, "process.spawn cmd").as.str.data);
  int argc = 1, cap = 8;
  char **argv = mi_safe_malloc(cap * sizeof(char *));
  argv[0] = cmd;
  if (mi_rec_find(spec, "args", &cur)) {
    while (mi_is_tag(cur, "Cons")) {
      char *a = strdup(mi_expect_string(cur.as.rec.fields[0], "process.spawn args").as.str.data);
      if (argc + 2 > cap) { cap *= 2; argv = mi_safe_realloc(argv, cap * sizeof(char *)); }
      argv[argc++] = a;
      cur = mi_force(cur.as.rec.fields[1], NULL);
    }
  }
  argv[argc] = NULL;
  char *cwd = NULL;
  if (mi_rec_find(spec, "cwd", &v)) cwd = strdup(mi_expect_string(v, "process.spawn cwd").as.str.data);
  char **envs = NULL;
  if (mi_rec_find(spec, "env", &cur)) {
    int n = 0, ecap = 8;
    envs = mi_safe_malloc(ecap * sizeof(char *));
    while (mi_is_tag(cur, "Cons")) {
      char *e = strdup(mi_expect_string(cur.as.rec.fields[0], "process.spawn env").as.str.data);
      if (!strchr(e, '=')) mi_errorf(NULL, "process.spawn: env entries are \"NAME=value\", got \"%s\"", e);
      if (n + 2 > ecap) { ecap *= 2; envs = mi_safe_realloc(envs, ecap * sizeof(char *)); }
      envs[n++] = e;
      cur = mi_force(cur.as.rec.fields[1], NULL);
    }
    envs[n] = NULL;
  }
  int64_t shared = 0;
  if (mi_rec_find(spec, "shared", &v)) {
    shared = mi_expect_index(v, "process.spawn shared");
    if (shared < 0) mi_errorf(NULL, "process.spawn: shared is a number of bytes (0 or more), got %lld", (long long)shared);
  }
  mi_gc_root_count = rc;
  int id = 0; long long pid = 0; const char *msg = NULL;
  int r = milang_sys_spawn(argv, cwd, envs, (size_t)shared, &id, &pid, &msg);
  char buf[1024];
  if (r != 0) snprintf(buf, sizeof(buf), "%s: %s", msg, cmd);
  for (int i = 0; i < argc; i++) free(argv[i]);
  free(argv); free(cwd);
  if (envs) { for (char **e = envs; *e; e++) free(*e); free(envs); }
  if (r != 0) return mi_err(buf);
  MiVal fields[2]; fields[0] = mi_int(id); fields[1] = mi_int(pid);
  return mi_ok(mi_make_rec_s("Process", 2, mi_process_names, fields));
}
// A Process, or (process = p; timeout = seconds): its id, and the timeout
// (negative: none)
static int mi_process_of(MiVal h, const char *fn, double *timeout) {
  h = mi_force(h, NULL);
  *timeout = -1;
  MiVal v;
  if (h.type == MI_RECORD && strcmp(h.as.rec.tag, "Process") == 0 && mi_rec_find(h, "id", &v))
    return (int)mi_expect_index(v, fn);
  if (h.type == MI_RECORD && mi_rec_find(h, "process", &v)) {
    double ignored;
    int id = mi_process_of(v, fn, &ignored);
    MiVal t;
    if (mi_rec_find(h, "timeout", &t)) { *timeout = mi_expect_seconds(t, fn); if (*timeout < 0) *timeout = 0; }
    return id;
  }
  mi_errorf(NULL, "type error: %s expects a Process (or (process = p; timeout = seconds)), got %s", fn, mi_type_name(h));
}
static MiVal mi_timeout(void) {
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = "Timeout"; r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL; return r;
}
struct mi_proc_env { MiVal h; };
static MiVal mi_world_proc_write2(MiVal s, void *env) {
  MI_NO_PAR("process.write");
  double t;
  int id = mi_process_of(((struct mi_proc_env *)env)->h, "process.write", &t);
  s = mi_expect_string(s, "process.write");
  const char *msg = NULL; size_t written = 0;
  if (milang_sys_proc_write(id, s.as.str.data, (size_t)s.as.str.len, -1, &written, &msg) != 0) {
    if (strcmp(msg, "no such process") == 0) mi_error(NULL, "process.write: no such process");
    return mi_err(msg);
  }
  return mi_ok(mi_int(0));
}
static MiVal mi_world_proc_write(MiVal h, void *env) {
  (void)env; struct mi_proc_env *e = mi_nenv_alloc(sizeof(struct mi_proc_env));
  e->h = h; return mi_native_env_n(mi_world_proc_write2, e, 1);
}
// put p offset bytes / get p offset n: the memory shared with a program
// (spawn's shared), written or read at a byte offset
static int mi_proc_region(MiVal h, const char *fn, char **ptr, size_t *len) {
  double t;
  int id = mi_process_of(h, fn, &t);
  int r = milang_sys_proc_shared(id, ptr, len);
  if (r < 0) mi_errorf(NULL, "%s: no such process", fn);
  return r == 0;
}
struct mi_proc_put_env { MiVal h; MiVal off; };
static MiVal mi_world_proc_put3(MiVal bytes, void *env) {
  MI_NO_PAR("process.put");
  struct mi_proc_put_env *e = (struct mi_proc_put_env *)env;
  bytes = mi_expect_string(bytes, "process.put");
  int64_t off = mi_expect_index(e->off, "process.put");
  char *ptr; size_t len;
  if (!mi_proc_region(e->h, "process.put", &ptr, &len)) return mi_err("it was started without shared memory");
  if (off < 0 || (uint64_t)off + (uint64_t)bytes.as.str.len > (uint64_t)len)
    return mi_err("out of the shared memory's range");
  memcpy(ptr + off, bytes.as.str.data, (size_t)bytes.as.str.len);
  return mi_ok(mi_int(0));
}
static MiVal mi_world_proc_put2(MiVal off, void *env) {
  struct mi_proc_put_env *e = mi_nenv_alloc(sizeof(struct mi_proc_put_env));
  e->h = ((struct mi_proc_env *)env)->h; e->off = off;
  return mi_native_env_n(mi_world_proc_put3, e, 2);
}
static MiVal mi_world_proc_put(MiVal h, void *env) {
  (void)env; struct mi_proc_env *e = mi_nenv_alloc(sizeof(struct mi_proc_env));
  e->h = h; return mi_native_env_n(mi_world_proc_put2, e, 1);
}
static MiVal mi_world_proc_get3(MiVal n, void *env) {
  MI_NO_PAR("process.get");
  struct mi_proc_put_env *e = (struct mi_proc_put_env *)env;
  int64_t off = mi_expect_index(e->off, "process.get");
  int64_t cnt = mi_expect_index(n, "process.get");
  char *ptr; size_t len;
  if (!mi_proc_region(e->h, "process.get", &ptr, &len)) return mi_err("it was started without shared memory");
  if (off < 0 || cnt < 0 || (uint64_t)off + (uint64_t)cnt > (uint64_t)len)
    return mi_err("out of the shared memory's range");
  return mi_ok(mi_stringn(ptr + off, (int)cnt));
}
static MiVal mi_world_proc_get2(MiVal off, void *env) {
  struct mi_proc_put_env *e = mi_nenv_alloc(sizeof(struct mi_proc_put_env));
  e->h = ((struct mi_proc_env *)env)->h; e->off = off;
  return mi_native_env_n(mi_world_proc_get3, e, 2);
}
static MiVal mi_world_proc_get(MiVal h, void *env) {
  (void)env; struct mi_proc_env *e = mi_nenv_alloc(sizeof(struct mi_proc_env));
  e->h = h; return mi_native_env_n(mi_world_proc_get2, e, 1);
}
static MiVal mi_proc_read(MiVal h, int line, int64_t max, const char *fn) {
  MI_NO_PAR(fn);
  double t;
  int id = mi_process_of(h, fn, &t);
  char *out = NULL; size_t len = 0;
  int r = milang_sys_proc_read(id, line, (size_t)(max < 1 ? 1 : max), t, &out, &len);
  if (r < 0) mi_errorf(NULL, "%s: no such process", fn);
  if (r == 0) return mi_nothing();
  if (r == 2) return mi_timeout();
  MiVal s = mi_stringn(out, (int)len);
  free(out);
  return mi_just(s);
}
static MiVal mi_world_proc_readLine(MiVal h, void *env) { (void)env; return mi_proc_read(h, 1, 1, "process.readLine"); }
static MiVal mi_world_proc_read2(MiVal n, void *env) {
  return mi_proc_read(((struct mi_proc_env *)env)->h, 0, mi_expect_index(n, "process.read"), "process.read");
}
static MiVal mi_world_proc_read(MiVal h, void *env) {
  (void)env; struct mi_proc_env *e = mi_nenv_alloc(sizeof(struct mi_proc_env));
  e->h = h; return mi_native_env_n(mi_world_proc_read2, e, 1);
}
static MiVal mi_world_proc_closeInput(MiVal h, void *env) {
  MI_NO_PAR("process.closeInput");
  (void)env; double t;
  if (milang_sys_proc_close_input(mi_process_of(h, "process.closeInput", &t)) != 0)
    mi_error(NULL, "process.closeInput: no such process");
  return mi_int(0);
}
static MiVal mi_world_proc_wait(MiVal h, void *env) {
  MI_NO_PAR("process.wait");
  (void)env; double t;
  int id = mi_process_of(h, "process.wait", &t);
  fflush(stdout);
  int status = 0;
  int r = milang_sys_proc_wait(id, t, &status);
  if (r < 0) mi_error(NULL, "process.wait: no such process");
  if (r == 2) return mi_timeout();
  return mi_int(status);
}
static MiVal mi_world_proc_kill(MiVal h, void *env) {
  MI_NO_PAR("process.kill");
  (void)env; double t;
  if (milang_sys_proc_kill(mi_process_of(h, "process.kill", &t)) != 0)
    mi_error(NULL, "process.kill: no such process");
  return mi_int(0);
}

static MiVal mi_world_exit(MiVal code, void *env) {
  MI_NO_PAR("process.exit");
  (void)env;
  int64_t c = mi_expect_index(code, "process.exit");
  mi_finalize_all();
  fflush(stdout);
  exit((int)c);
}

// ── time, random, directories (platform code in milang_sys.c) ──
static double mi_expect_seconds(MiVal v, const char *fn) {
  v = mi_force(v, NULL);
  if (v.type == MI_FLOAT) return v.as.f;
  if (v.type == MI_FLOAT32) return (double)v.as.f32;
  return (double)mi_expect_index(v, fn);
}
static MiVal mi_world_time_now(MiVal unit, void *env) {
  MI_NO_PAR("time.now");
  (void)unit; (void)env; return mi_float(milang_sys_time_now());
}
static MiVal mi_world_time_monotonic(MiVal unit, void *env) {
  MI_NO_PAR("time.monotonic");
  (void)unit; (void)env; return mi_float(milang_sys_time_monotonic());
}
static MiVal mi_world_time_sleep(MiVal secs, void *env) {
  MI_NO_PAR("time.sleep");
  (void)env; fflush(stdout);
  mi_sleep(mi_expect_seconds(secs, "time.sleep"));
  return mi_int(0);
}
static MiVal mi_world_random_bytes(MiVal n, void *env) {
  MI_NO_PAR("random.bytes");
  (void)env;
  int64_t len = mi_expect_index(n, "random.bytes");
  if (len < 0) len = 0;
  unsigned char *buf = mi_safe_malloc((size_t)len + 1);
  if (milang_sys_random_bytes(buf, (size_t)len) != 0) mi_error(NULL, "random.bytes: no OS entropy source");
  MiVal r = mi_stringn((const char *)buf, (int)len);
  free(buf);
  return r;
}
static MiVal mi_world_random_seed(MiVal unit, void *env) {
  MI_NO_PAR("random.seed");
  (void)unit; (void)env;
  unsigned char b[8];
  if (milang_sys_random_bytes(b, 8) != 0) mi_error(NULL, "random.seed: no OS entropy source");
  uint64_t v = 0;
  for (int i = 0; i < 8; i++) v = (v << 8) | b[i];
  return mi_int((int64_t)(v & (uint64_t)INT64_MAX));
}
static MiVal mi_world_list(MiVal path, void *env) {
  MI_NO_PAR("list");
  (void)env;
  path = mi_expect_string(path, "fs.read.list");
  int n = 0, code = 0;
  char **names = milang_sys_list_dir(path.as.str.data, &n, &code);
  if (!names) return mi_sys_err("Cannot list directory", path, code);
  MiVal lst = mi_nil();
  for (int i = n - 1; i >= 0; i--) lst = mi_cons(mi_string(names[i]), lst);
  milang_sys_free_names(names, n);
  return mi_ok(lst);
}
/* stat (following a symbolic link) and lstat */
static MiVal mi_stat_record(MiVal path, int follow) {
  path = mi_expect_string(path, follow ? "fs.read.stat" : "fs.read.lstat");
  milang_sys_statbuf st;
  int code = milang_sys_stat2(path.as.str.data, follow, &st);
  if (code) return mi_sys_err(follow ? "Cannot stat" : "Cannot lstat", path, code);
  const int n = 12;
  const char **names = mi_alloc(n * sizeof(const char*));
  MiVal *fields = mi_alloc(n * sizeof(MiVal));
  names[0] = "size";    fields[0] = mi_int(st.size);
  names[1] = "isFile";  fields[1] = mi_int(st.kind == 1);
  names[2] = "isDir";   fields[2] = mi_int(st.kind == 2);
  names[3] = "mtime";   fields[3] = mi_float(st.mtime);
  names[4] = "isLink";  fields[4] = mi_int(st.link);
  names[5] = "inode";   fields[5] = mi_int(st.inode);
  names[6] = "nlink";   fields[6] = mi_int(st.nlink);
  names[7] = "dev";     fields[7] = mi_int(st.dev);
  names[8] = "blocks";  fields[8] = mi_int(st.blocks);
  names[9] = "mode";    fields[9] = mi_int(st.mode);
  names[10] = "uid";    fields[10] = mi_int(st.uid);
  names[11] = "gid";    fields[11] = mi_int(st.gid);
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = ""; r.as.rec.nfields = n;
  r.as.rec.names = names; r.as.rec.fields = fields;
  return mi_ok(r);
}
static MiVal mi_world_stat(MiVal path, void *env) {
  MI_NO_PAR("stat");
  (void)env;
  return mi_stat_record(path, 1);
}
static MiVal mi_world_lstat(MiVal path, void *env) {
  MI_NO_PAR("lstat");
  (void)env;
  return mi_stat_record(path, 0);
}
static MiVal mi_world_link(MiVal path, void *env) {
  MI_NO_PAR("link");
  (void)env;
  path = mi_expect_string(path, "fs.read.link");
  char buf[4096];
  int n = milang_sys_readlink(path.as.str.data, buf, (int)sizeof(buf));
  if (n < 0) {
    char msg[512]; snprintf(msg, sizeof(msg), "Not a symbolic link: %s", path.as.str.data);
    return mi_err(msg);
  }
  return mi_ok(mi_stringn(buf, n));
}
static MiVal mi_world_mkdir(MiVal path, void *env) {
  MI_NO_PAR("mkdir");
  (void)env;
  path = mi_expect_string(path, "fs.write.mkdir");
  if (milang_sys_mkdirs(path.as.str.data) == 0) return mi_ok(mi_int(0));
  char buf[512]; snprintf(buf, sizeof(buf), "Cannot create directory: %s", path.as.str.data);
  return mi_err(buf);
}
// readAll: the rest of stdin as one String
static MiVal mi_world_readAll(MiVal unit, void *env) {
  MI_NO_PAR("readAll");
  (void)unit; (void)env;
  fflush(stdout);
  size_t cap = 65536, total = 0, n;
  char *buf = mi_safe_malloc(cap);
  while ((n = fread(buf + total, 1, cap - total, stdin)) > 0) {
    total += n;
    if (total == cap) { cap *= 2; buf = mi_safe_realloc(buf, cap); }
  }
  MiVal r = mi_stringn(buf, (int)total);
  free(buf);
  return r;
}

#ifdef MI_TARGET_WEB
// ── The web's own: the page, and fetch (core/web/library.js) ──
#include <emscripten.h>
static MiVal mi_make_record(const char *tag, int n, const char **names, MiVal *fields);
#if defined(MI_ASYNC) || defined(MI_THREADS)
#define MI_WEB_FETCH 1
#endif
#ifdef MI_WEB_FETCH
extern int mi_web_fetch_start(const char *url, int ulen, const char *method, int mlen,
                              const char *hdrs, int hlen, const char *body, int blen);
extern int mi_web_fetch_done(int id);
extern int mi_web_fetch_status(int id);
extern int mi_web_fetch_size(int id, int part);
extern void mi_web_fetch_copy(int id, int part, char *dst);
extern void mi_web_fetch_forget(int id);
#endif

// a growing buffer of bytes
typedef struct { char *p; size_t n, cap; } MiBuf;
static void mi_buf_add(MiBuf *b, const char *s, size_t n) {
  if (b->n + n + 1 > b->cap) { b->cap = (b->n + n + 1) * 2; b->p = mi_safe_realloc(b->p, b->cap); }
  memcpy(b->p + b->n, s, n); b->n += n; b->p[b->n] = '\0';
}
// (a string field of a record, copied out: NULL when it has none)
static char *mi_web_text(MiVal rec, const char *field, const char *fn, int *len) {
  MiVal v;
  if (!mi_rec_find(rec, field, &v)) return NULL;
  char what[64]; snprintf(what, sizeof(what), "%s %s", fn, field);
  v = mi_expect_string(v, what);
  char *s = mi_safe_malloc((size_t)v.as.str.len + 1);
  memcpy(s, v.as.str.data, (size_t)v.as.str.len); s[v.as.str.len] = '\0';
  *len = v.as.str.len;
  return s;
}

// ── Values to and from JavaScript (JSON between the two) ──
// To JS: Int a number (beyond 2^53, {"$int": "..."}: a BigInt), Float a
// number, a string a string, a list an array, True and False booleans, a
// record an object (its tag, if any, as "$tag"). Back: the same, a whole
// number an Int, null Nothing. A function cannot go.
static void mi_json_string(MiBuf *b, const char *s, int n) {
  mi_buf_add(b, "\"", 1);
  for (int i = 0; i < n; i++) {
    unsigned char c = (unsigned char)s[i];
    if (c == '"' || c == '\\') { char e[2] = { '\\', (char)c }; mi_buf_add(b, e, 2); }
    else if (c < 0x20) { char e[8]; snprintf(e, sizeof(e), "\\u%04x", c); mi_buf_add(b, e, 6); }
    else mi_buf_add(b, (const char *)&c, 1);
  }
  mi_buf_add(b, "\"", 1);
}
static void mi_json_out(MiBuf *b, MiVal v, const char *fn, int depth) {
  if (depth > 10000) mi_errorf(NULL, "%s: the value is too deeply nested", fn);
  v = mi_force(v, NULL);
  char num[64];
  switch (v.type) {
  case MI_INT: case MI_SIZED_INT: {
    int64_t i = v.as.i;
    if (i > 9007199254740991LL || i < -9007199254740991LL) snprintf(num, sizeof(num), "{\"$int\":\"%" PRId64 "\"}", i);
    else snprintf(num, sizeof(num), "%" PRId64, i);
    mi_buf_add(b, num, strlen(num)); return;
  }
  case MI_FLOAT: case MI_FLOAT32: {
    double d = v.type == MI_FLOAT ? v.as.f : (double)v.as.f32;
    if (isfinite(d)) snprintf(num, sizeof(num), "%.17g", d); else strcpy(num, "null");
    mi_buf_add(b, num, strlen(num)); return;
  }
  case MI_STRING: mi_json_string(b, v.as.str.data, v.as.str.len); return;
  case MI_RECORD: {
    const char *tag = v.as.rec.tag ? v.as.rec.tag : "";
    if (strcmp(tag, "Cons") == 0 || strcmp(tag, "Nil") == 0) {
      mi_buf_add(b, "[", 1);
      int first = 1;
      MiVal cur = v;
      int rc = mi_gc_root_count; mi_gc_root_push(&cur);
      while (mi_is_tag(cur, "Cons")) {
        if (!first) mi_buf_add(b, ",", 1);
        first = 0;
        mi_json_out(b, cur.as.rec.fields[0], fn, depth + 1);
        cur = mi_force(cur.as.rec.fields[1], NULL);
      }
      mi_gc_root_count = rc;
      mi_buf_add(b, "]", 1); return;
    }
    if (v.as.rec.nfields == 0 && strcmp(tag, "True") == 0) { mi_buf_add(b, "true", 4); return; }
    if (v.as.rec.nfields == 0 && strcmp(tag, "False") == 0) { mi_buf_add(b, "false", 5); return; }
    mi_buf_add(b, "{", 1);
    int first = 1;
    if (tag[0]) { mi_buf_add(b, "\"$tag\":", 7); mi_json_string(b, tag, (int)strlen(tag)); first = 0; }
    int rc = mi_gc_root_count; mi_gc_root_push(&v);
    for (int i = 0; i < v.as.rec.nfields; i++) {
      if (!first) mi_buf_add(b, ",", 1);
      first = 0;
      mi_json_string(b, v.as.rec.names[i], (int)strlen(v.as.rec.names[i]));
      mi_buf_add(b, ":", 1);
      mi_json_out(b, v.as.rec.fields[i], fn, depth + 1);
    }
    mi_gc_root_count = rc;
    mi_buf_add(b, "}", 1); return;
  }
  default:
    mi_errorf(NULL, "%s: a %s cannot be sent to JavaScript (only numbers, strings, lists and records)", fn, mi_type_name(v));
  }
}

// (names and tags from JS: kept for good, one copy of each)
static const char *mi_intern(const char *s, int n) {
  static char **tab = NULL; static int ntab = 0, cap = 0;
  for (int i = 0; i < ntab; i++)
    if ((int)strlen(tab[i]) == n && memcmp(tab[i], s, (size_t)n) == 0) return tab[i];
  if (ntab == cap) { cap = cap ? cap * 2 : 64; tab = mi_safe_realloc(tab, (size_t)cap * sizeof(char *)); }
  char *c = mi_safe_malloc((size_t)n + 1); memcpy(c, s, (size_t)n); c[n] = '\0';
  return tab[ntab++] = c;
}
typedef struct { const char *p, *end; } MiJson;
static void mi_json_ws(MiJson *j) { while (j->p < j->end && (*j->p == ' ' || *j->p == '\n' || *j->p == '\t' || *j->p == '\r')) j->p++; }
static void mi_json_utf8(MiBuf *b, unsigned cp) {
  char o[4]; int n;
  if (cp < 0x80) { o[0] = (char)cp; n = 1; }
  else if (cp < 0x800) { o[0] = (char)(0xC0 | (cp >> 6)); o[1] = (char)(0x80 | (cp & 0x3F)); n = 2; }
  else if (cp < 0x10000) { o[0] = (char)(0xE0 | (cp >> 12)); o[1] = (char)(0x80 | ((cp >> 6) & 0x3F)); o[2] = (char)(0x80 | (cp & 0x3F)); n = 3; }
  else { o[0] = (char)(0xF0 | (cp >> 18)); o[1] = (char)(0x80 | ((cp >> 12) & 0x3F)); o[2] = (char)(0x80 | ((cp >> 6) & 0x3F)); o[3] = (char)(0x80 | (cp & 0x3F)); n = 4; }
  mi_buf_add(b, o, (size_t)n);
}
// (a JSON string, the opening quote passed: its bytes)
static MiBuf mi_json_str(MiJson *j) {
  MiBuf b = { NULL, 0, 0 }; mi_buf_add(&b, "", 0);
  while (j->p < j->end && *j->p != '"') {
    if (*j->p == '\\' && j->p + 1 < j->end) {
      char c = j->p[1]; j->p += 2;
      switch (c) {
      case 'n': mi_buf_add(&b, "\n", 1); break; case 't': mi_buf_add(&b, "\t", 1); break;
      case 'r': mi_buf_add(&b, "\r", 1); break; case 'b': mi_buf_add(&b, "\b", 1); break;
      case 'f': mi_buf_add(&b, "\f", 1); break;
      case 'u': {
        unsigned cp = 0;
        for (int k = 0; k < 4 && j->p < j->end; k++, j->p++) { char h = *j->p; cp = cp * 16 + (unsigned)(h <= '9' ? h - '0' : (h | 32) - 'a' + 10); }
        if (cp >= 0xD800 && cp < 0xDC00 && j->p + 6 <= j->end && j->p[0] == '\\' && j->p[1] == 'u') {
          unsigned lo = 0; j->p += 2;
          for (int k = 0; k < 4; k++, j->p++) { char h = *j->p; lo = lo * 16 + (unsigned)(h <= '9' ? h - '0' : (h | 32) - 'a' + 10); }
          cp = 0x10000 + ((cp - 0xD800) << 10) + (lo - 0xDC00);
        }
        mi_json_utf8(&b, cp); break;
      }
      default: mi_buf_add(&b, &c, 1);
      }
    } else { mi_buf_add(&b, j->p, 1); j->p++; }
  }
  j->p++;
  return b;
}
static MiVal mi_json_in(MiJson *j) {
  mi_json_ws(j);
  if (j->p >= j->end) return mi_nothing();
  char c = *j->p;
  if (c == '"') { j->p++; MiBuf b = mi_json_str(j); MiVal r = mi_stringn(b.p, (int)b.n); free(b.p); return r; }
  if (c == 't') { j->p += 4; return mi_make_record("True", 0, NULL, NULL); }
  if (c == 'f') { j->p += 5; return mi_make_record("False", 0, NULL, NULL); }
  if (c == 'n') { j->p += 4; return mi_nothing(); }
  if (c == '[') {
    j->p++;
    int rc = mi_gc_root_count;
    MiVal *items = NULL; int n = 0, cap = 0;
    mi_json_ws(j);
    while (j->p < j->end && *j->p != ']') {
      if (n == cap) { cap = cap ? cap * 2 : 8; items = mi_safe_realloc(items, (size_t)cap * sizeof(MiVal)); mi_gc_root_count = rc; for (int i = 0; i < n; i++) mi_gc_root_push(&items[i]); }
      items[n] = mi_json_in(j); mi_gc_root_push(&items[n]); n++;
      mi_json_ws(j); if (j->p < j->end && *j->p == ',') j->p++; mi_json_ws(j);
    }
    j->p++;
    MiVal list = mi_nil();
    mi_gc_root_push(&list);
    for (int i = n - 1; i >= 0; i--) list = mi_cons(items[i], list);
    mi_gc_root_count = rc;
    free(items);
    return list;
  }
  if (c == '{') {
    j->p++;
    int rc = mi_gc_root_count;
    const char **names = NULL; MiVal *vals = NULL; int n = 0, cap = 0;
    const char *tag = "";
    MiVal bigint = mi_int(0); int isBig = 0;
    mi_json_ws(j);
    while (j->p < j->end && *j->p != '}') {
      j->p++;   // (the key's quote)
      MiBuf k = mi_json_str(j);
      mi_json_ws(j); j->p++; mi_json_ws(j);   // (:)
      if (strcmp(k.p, "$tag") == 0 && *j->p == '"') {
        j->p++; MiBuf t = mi_json_str(j); tag = mi_intern(t.p, (int)t.n); free(t.p);
      } else if (strcmp(k.p, "$int") == 0 && *j->p == '"') {
        j->p++; MiBuf t = mi_json_str(j); bigint = mi_int(strtoll(t.p, NULL, 10)); isBig = 1; free(t.p);
      } else {
        if (n == cap) { cap = cap ? cap * 2 : 8; names = mi_safe_realloc(names, (size_t)cap * sizeof(char *)); vals = mi_safe_realloc(vals, (size_t)cap * sizeof(MiVal)); mi_gc_root_count = rc; for (int i = 0; i < n; i++) mi_gc_root_push(&vals[i]); }
        names[n] = mi_intern(k.p, (int)k.n);
        vals[n] = mi_json_in(j); mi_gc_root_push(&vals[n]); n++;
      }
      free(k.p);
      mi_json_ws(j); if (j->p < j->end && *j->p == ',') j->p++; mi_json_ws(j);
    }
    j->p++;
    mi_gc_root_count = rc;
    if (isBig && n == 0) { free(names); free(vals); return bigint; }
    const char **nm = mi_safe_malloc((size_t)(n ? n : 1) * sizeof(char *));   // (kept: a record's names outlive it here)
    memcpy(nm, names, (size_t)n * sizeof(char *));
    MiVal *fs = mi_alloc((size_t)(n ? n : 1) * sizeof(MiVal));
    memcpy(fs, vals, (size_t)n * sizeof(MiVal));
    free(names); free(vals);
    if (tag[0] && n == 0) { free(nm); return mi_make_record(tag, 0, NULL, NULL); }
    return mi_make_record(tag, n, nm, fs);
  }
  // a number: whole, an Int; else a Float
  const char *st = j->p; int isFloat = 0;
  while (j->p < j->end && strchr("+-0123456789.eE", *j->p)) { if (strchr(".eE", *j->p)) isFloat = 1; j->p++; }
  char tmp[64]; size_t len = (size_t)(j->p - st); if (len > 63) len = 63;
  memcpy(tmp, st, len); tmp[len] = '\0';
  if (len == 0) { j->p++; return mi_nothing(); }
  return isFloat ? mi_float(strtod(tmp, NULL)) : mi_int(strtoll(tmp, NULL, 10));
}

extern int mi_web_send(const char *kind, int klen, const char *json, int jlen);
extern int mi_web_inbox_size(void);
extern void mi_web_inbox_copy(char *dst);
extern void mi_web_serve_start(void);

// send (kind; data): data to the page's handler for kind. Ok, or Err with
// none for it
static MiVal mi_page_send(const char *kind, int klen, MiVal data, const char *fn) {
  MiBuf b = { NULL, 0, 0 }; mi_buf_add(&b, "", 0);
  mi_json_out(&b, data, fn, 0);
  fflush(stdout);   // (what was printed before shows before)
  int r = mi_web_send(kind, klen, b.p, (int)b.n);
  free(b.p);
  if (r != 0) {
    char buf[512];
    if (strcmp(fn, "page.set") == 0) snprintf(buf, sizeof(buf), "page.set: there is no page (in node, run() needs a handler for \"set\")");
    else snprintf(buf, sizeof(buf), "%s: the page has no handler for \"%.*s\"", fn, klen, kind);
    return mi_err(buf);
  }
  return mi_ok(mi_int(0));
}
static MiVal mi_world_page_send(MiVal spec, void *env) {
  MI_NO_PAR("page.send");
  (void)env;
  int rc = mi_gc_root_count;
  spec = mi_force(spec, NULL);
  mi_gc_root_push(&spec);
  if (spec.type != MI_RECORD) mi_errorf(NULL, "type error: page.send expects a record (kind = ...; data = ...), got %s", mi_type_name(spec));
  int klen = 0;
  char *kind = mi_web_text(spec, "kind", "page.send", &klen);
  if (!kind) mi_errorf(NULL, "page.send: the record needs a kind field");
  MiVal data = mi_nothing();
  mi_gc_root_push(&data);
  mi_rec_find(spec, "data", &data);
  MiVal r = mi_page_send(kind, klen, data, "page.send");
  free(kind);
  mi_gc_root_count = rc;
  return r;
}
// set (id; html): send (kind = "set"; data = (id; html)), to the page's own
// handler: the element id has html in it
static MiVal mi_world_page_set(MiVal spec, void *env) {
  MI_NO_PAR("page.set");
  (void)env;
  int rc = mi_gc_root_count;
  spec = mi_force(spec, NULL);
  mi_gc_root_push(&spec);
  if (spec.type != MI_RECORD) mi_errorf(NULL, "type error: page.set expects a record (id = ...; html = ...), got %s", mi_type_name(spec));
  MiVal v;
  if (!mi_rec_find(spec, "id", &v)) mi_errorf(NULL, "page.set: the record needs an id field");
  if (!mi_rec_find(spec, "html", &v)) mi_errorf(NULL, "page.set: the record needs an html field");
  MiVal r = mi_page_send("set", 3, spec, "page.set");
  mi_gc_root_count = rc;
  return r;
}

// (the next message from the page, if one has come: Just (kind; data))
static int mi_page_take(MiVal *out) {
  int n = mi_web_inbox_size();
  if (n < 0) return 0;
  char *buf = mi_safe_malloc((size_t)n + 1);
  mi_web_inbox_copy(buf);
  MiJson j = { buf, buf + n };
  *out = mi_json_in(&j);
  free(buf);
  return 1;
}

#ifdef MI_WEB_FETCH
// recv timeout: the next message from the page, Just (kind; data), waiting
// up to timeout seconds for one (less than 0: as long as it takes):
// Nothing if none came
static MiVal mi_world_page_recv(MiVal timeout, void *env) {
  MI_NO_PAR("page.recv");
  (void)env;
  timeout = mi_force(timeout, NULL);
  double secs = timeout.type == MI_FLOAT ? timeout.as.f : timeout.type == MI_FLOAT32 ? (double)timeout.as.f32
              : timeout.type == MI_INT ? (double)timeout.as.i
              : (mi_errorf(NULL, "type error: page.recv expects a number of seconds, got %s", mi_type_name(timeout)), 0.0);
  double deadline = secs < 0 ? -1 : milang_sys_time_monotonic() + secs;
  double pause = 0.001;
  for (;;) {
    MiVal m;
    if (mi_page_take(&m)) return mi_just(m);
    if (deadline >= 0 && milang_sys_time_monotonic() >= deadline) return mi_nothing();
    // (the others run meanwhile; it looks again sooner after a message)
    mi_sleep(pause);
    if (pause < 0.016) pause *= 2;
  }
}
#endif

// serve (state; step): each message from the page, as it comes, makes the
// next state, step world state message; it ends as the program does
// (world.process.exit). Without threads, main returns and the runtime
// stays, the page calling in for each message.
MI_SHARED MiVal mi_serve_state;
MI_SHARED MiVal mi_serve_step;
MI_SHARED MiVal mi_serve_world;
MI_SHARED int mi_serving MI_INIT(0);
static void mi_serve_one(MiVal m) {
  mi_gc_root_push(&m);
  MiVal f = mi_apply(mi_apply(mi_serve_step, mi_serve_world), mi_serve_state);
  mi_serve_state = mi_force(mi_apply(f, m), NULL);
  mi_gc_root_count--;
}
// (called from JS: one definition, in the file with main)
void mi_web_serve_wake(void);
#if !defined(MI_SPLIT) || defined(MI_SPLIT_MAIN)
EMSCRIPTEN_KEEPALIVE void mi_web_serve_wake(void) {
  if (!mi_serving) return;
  MiVal m;
  while (mi_page_take(&m)) mi_serve_one(m);
}
#endif
static MiVal mi_world_page_serve(MiVal spec, void *env) {
  MI_NO_PAR("page.serve");
  if (mi_serving) mi_errorf(NULL, "page.serve: the program serves the page already");
  int rc = mi_gc_root_count;
  spec = mi_force(spec, NULL);
  mi_gc_root_push(&spec);
  if (spec.type != MI_RECORD) mi_errorf(NULL, "type error: page.serve expects a record (state = ...; step = ...), got %s", mi_type_name(spec));
  MiVal st, step;
  if (!mi_rec_find(spec, "state", &st)) mi_errorf(NULL, "page.serve: the record needs a state field");
  if (!mi_rec_find(spec, "step", &step)) mi_errorf(NULL, "page.serve: the record needs a step field (step world state message)");
  mi_serve_state = st; mi_serve_step = step;
  mi_serve_world = mi_task_self ? mi_task_world : *(MiVal*)env;
  mi_gc_register_global(&mi_serve_state); mi_gc_register_global(&mi_serve_step); mi_gc_register_global(&mi_serve_world);
  mi_gc_root_count = rc;
  mi_serving = 1;
  fflush(stdout);
#ifdef MI_WEB_FETCH
  // (something can wait: a loop, here)
  for (;;) {
    MiVal m = mi_world_page_recv(mi_int(-1), NULL);
    mi_serve_one(m.as.rec.fields[0]);
  }
#else
  // (nothing can wait: what came already, then the page calls in, with a
  // stack of its own; the frames below this one are done with)
  mi_web_serve_wake();
  mi_gc_root_count = 0;
  mi_web_serve_start();
  emscripten_exit_with_live_runtime();
  return mi_int(0);
#endif
}

#ifdef MI_WEB_FETCH
static const char *mi_header_names[] = { "name", "value" };
static const char *mi_response_names[] = { "status", "headers", "body" };
static char *mi_web_fetch_part(int id, int part, int *len) {
  *len = mi_web_fetch_size(id, part);
  char *p = mi_safe_malloc((size_t)*len + 1);
  mi_web_fetch_copy(id, part, p);
  p[*len] = '\0';
  return p;
}
// fetch (url; method; headers = [(name; value)]; body): Ok (status;
// headers; body), whatever the status; Err when there is no answer. The
// task waits for it (the others go on meanwhile)
static MiVal mi_world_fetch(MiVal spec, void *env) {
  MI_NO_PAR("fetch");
  (void)env;
  int rc = mi_gc_root_count;
  spec = mi_force(spec, NULL);
  mi_gc_root_push(&spec);
  if (spec.type != MI_RECORD) mi_errorf(NULL, "type error: fetch expects a record (url = ...; method = ...; headers = [...]; body = ...), got %s", mi_type_name(spec));
  int ulen = 0, mlen = 0, blen = 0;
  char *url = mi_web_text(spec, "url", "fetch", &ulen);
  if (!url) mi_errorf(NULL, "fetch: the record needs a url field");
  char *method = mi_web_text(spec, "method", "fetch", &mlen);
  if (!method) { method = strdup("GET"); mlen = 3; }
  char *body = mi_web_text(spec, "body", "fetch", &blen);
  MiBuf hs = { NULL, 0, 0 };
  mi_buf_add(&hs, "", 0);
  MiVal cur = mi_int(0), h = mi_int(0), v = mi_int(0);
  mi_gc_root_push(&cur); mi_gc_root_push(&h); mi_gc_root_push(&v);
  if (mi_rec_find(spec, "headers", &cur)) {
    while (mi_is_tag(cur, "Cons")) {
      h = mi_force(cur.as.rec.fields[0], NULL);
      if (h.type != MI_RECORD || !mi_rec_find(h, "name", &v))
        mi_errorf(NULL, "fetch: headers are records (name = ...; value = ...)");
      v = mi_expect_string(v, "fetch header name");
      if (memchr(v.as.str.data, '\n', (size_t)v.as.str.len)) mi_errorf(NULL, "fetch: a header's name has a newline in it");
      mi_buf_add(&hs, v.as.str.data, (size_t)v.as.str.len); mi_buf_add(&hs, "\n", 1);
      if (!mi_rec_find(h, "value", &v)) mi_errorf(NULL, "fetch: headers are records (name = ...; value = ...)");
      v = mi_expect_string(v, "fetch header value");
      if (memchr(v.as.str.data, '\n', (size_t)v.as.str.len)) mi_errorf(NULL, "fetch: a header's value has a newline in it");
      mi_buf_add(&hs, v.as.str.data, (size_t)v.as.str.len); mi_buf_add(&hs, "\n", 1);
      cur = mi_force(cur.as.rec.fields[1], NULL);
    }
  }
  mi_gc_root_count = rc;
  int id = mi_web_fetch_start(url, ulen, method, mlen, hs.p, (int)hs.n, body ? body : "", blen);
  free(url); free(method); free(body); free(hs.p);
  // (wait: the other tasks run meanwhile)
  while (!mi_web_fetch_done(id)) {
    if (*mi_cancel_flag) mi_web_fetch_forget(id);   // (its answer goes unread)
    mi_sleep(0.002);
  }
  int status = mi_web_fetch_status(id), len;
  if (status < 0) {
    char *e = mi_web_fetch_part(id, 0, &len);
    mi_web_fetch_forget(id);
    char buf[1024]; snprintf(buf, sizeof(buf), "fetch: %s", e);
    free(e);
    return mi_err(buf);
  }
  char *hdrs = mi_web_fetch_part(id, 1, &len);
  int bodyLen;
  char *bytes = mi_web_fetch_part(id, 2, &bodyLen);
  mi_web_fetch_forget(id);
  // (the headers in order, each (name; value): "name\nvalue\n" from JS)
  MiVal list = mi_nil();
  int nh = 0;
  for (char *p = hdrs; *p; ) { char *e = strchr(p, '\n'); if (!e) break; p = e + 1; nh++; }
  char **parts = mi_safe_malloc(((size_t)nh + 1) * sizeof(char *));
  int k = 0;
  for (char *p = hdrs; *p && k < nh; k++) { parts[k] = p; char *e = strchr(p, '\n'); *e = '\0'; p = e + 1; }
  for (int i = nh - 2; i >= 0; i -= 2) {
    MiVal *fs = mi_alloc(2 * sizeof(MiVal));
    fs[0] = mi_string(parts[i]); fs[1] = mi_string(parts[i + 1]);
    MiVal hrec = mi_make_record("", 2, mi_header_names, fs);
    list = mi_cons(hrec, list);
  }
  free(parts); free(hdrs);
  MiVal *fs = mi_alloc(3 * sizeof(MiVal));
  fs[0] = mi_int(status); fs[1] = list; fs[2] = mi_stringn(bytes, bodyLen);
  free(bytes);
  return mi_ok(mi_make_record("", 3, mi_response_names, fs));
}
#endif
#endif

// The program's end: main's return natively; on the web, exit, so whatever
// runs it hears of the end once main is done (main may have waited for a
// task, or run on a thread of its own, and returned to no one)
static int mi_main_end(int status) {
#ifdef MI_TARGET_WEB
  fflush(stdout);
  exit(status);
#endif
  return status;
}

static MiVal mi_make_record(const char *tag, int n, const char **names, MiVal *fields) {
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = tag;
  r.as.rec.nfields = n; r.as.rec.names = names; r.as.rec.fields = fields;
  return r;
}

static MiVal mi_build_world(int argc, char **argv) {
  /* milang run names the source file (not the cached binary) as argv[0] */
  const char *argv0 = getenv("MILANG_ARGV0");
  if (argv0 && argc > 0) {
    argv[0] = mi_safe_malloc(strlen(argv0) + 1);
    strcpy(argv[0], argv0);
#ifdef _WIN32
    _putenv("MILANG_ARGV0=");
#else
    unsetenv("MILANG_ARGV0");
#endif
  }
  MiVal argvList = mi_nil();
  for (int i = argc - 1; i >= 0; i--) argvList = mi_cons(mi_string(argv[i]), argvList);

  // (the web target's world (MI_TARGET_WEB) has no standard input, files,
  // environment or other programs: of process, only exit)
#ifdef MI_TARGET_WEB
  const int io_n = 4;
#else
  const int io_n = 6;
#endif
  const char **io_names = mi_alloc(io_n * sizeof(const char*));
  MiVal *io_fields = mi_alloc(io_n * sizeof(MiVal));
  io_names[0] = "println";  io_fields[0] = mi_native(mi_builtin_println);
  io_names[1] = "print";    io_fields[1] = mi_native(mi_builtin_print);
  io_names[2] = "eprintln"; io_fields[2] = mi_native(mi_builtin_eprintln);
  io_names[3] = "eprint";   io_fields[3] = mi_native(mi_builtin_eprint);
#ifndef MI_TARGET_WEB
  io_names[4] = "readLine"; io_fields[4] = mi_native(mi_world_readLine);
  io_names[5] = "readAll";  io_fields[5] = mi_native(mi_world_readAll);
#endif
  MiVal io_rec = mi_make_record("_io_", io_n, io_names, io_fields);

#ifdef MI_TARGET_WEB
  const int proc_n = 1;
  const char **proc_names = mi_alloc(proc_n * sizeof(const char*));
  MiVal *proc_fields = mi_alloc(proc_n * sizeof(MiVal));
  proc_names[0] = "exit"; proc_fields[0] = mi_native(mi_world_exit);
  MiVal proc_rec = mi_make_record("_process_", proc_n, proc_names, proc_fields);
#else

  const int fsr_n = 6;
  const char **fsr_names = mi_alloc(fsr_n * sizeof(const char*));
  MiVal *fsr_fields = mi_alloc(fsr_n * sizeof(MiVal));
  fsr_names[2] = "list";   fsr_fields[2] = mi_native(mi_world_list);
  fsr_names[3] = "stat";   fsr_fields[3] = mi_native(mi_world_stat);
  fsr_names[0] = "file";   fsr_fields[0] = mi_native(mi_world_readFile);
  fsr_names[1] = "exists"; fsr_fields[1] = mi_native(mi_world_exists);
  fsr_names[4] = "link";   fsr_fields[4] = mi_native(mi_world_link);
  fsr_names[5] = "lstat";  fsr_fields[5] = mi_native(mi_world_lstat);
  MiVal fsr_rec = mi_make_record("_fs_read_", fsr_n, fsr_names, fsr_fields);

  const int fsw_n = 4;
  const char **fsw_names = mi_alloc(fsw_n * sizeof(const char*));
  MiVal *fsw_fields = mi_alloc(fsw_n * sizeof(MiVal));
  fsw_names[3] = "mkdir";  fsw_fields[3] = mi_native(mi_world_mkdir);
  fsw_names[0] = "file";   fsw_fields[0] = mi_native(mi_world_writeFile);
  fsw_names[1] = "append"; fsw_fields[1] = mi_native(mi_world_appendFile);
  fsw_names[2] = "remove"; fsw_fields[2] = mi_native(mi_world_remove);
  MiVal fsw_rec = mi_make_record("_fs_write_", fsw_n, fsw_names, fsw_fields);

  const int fs_n = 2;
  const char **fs_names = mi_alloc(fs_n * sizeof(const char*));
  MiVal *fs_fields = mi_alloc(fs_n * sizeof(MiVal));
  fs_names[0] = "read";  fs_fields[0] = fsr_rec;
  fs_names[1] = "write"; fs_fields[1] = fsw_rec;
  MiVal fs_rec = mi_make_record("_fs_", fs_n, fs_names, fs_fields);

  const int proc_n = 12;
  const char **proc_names = mi_alloc(proc_n * sizeof(const char*));
  MiVal *proc_fields = mi_alloc(proc_n * sizeof(MiVal));
  proc_names[0] = "exec"; proc_fields[0] = mi_native(mi_world_exec);
  proc_names[1] = "exit"; proc_fields[1] = mi_native(mi_world_exit);
  proc_names[2] = "run";  proc_fields[2] = mi_native(mi_world_run);
  proc_names[3] = "spawn"; proc_fields[3] = mi_native(mi_world_spawn);
  proc_names[4] = "write"; proc_fields[4] = mi_native(mi_world_proc_write);
  proc_names[5] = "readLine"; proc_fields[5] = mi_native(mi_world_proc_readLine);
  proc_names[6] = "read"; proc_fields[6] = mi_native(mi_world_proc_read);
  proc_names[7] = "closeInput"; proc_fields[7] = mi_native(mi_world_proc_closeInput);
  proc_names[8] = "wait"; proc_fields[8] = mi_native(mi_world_proc_wait);
  proc_names[9] = "kill"; proc_fields[9] = mi_native(mi_world_proc_kill);
  proc_names[10] = "put"; proc_fields[10] = mi_native(mi_world_proc_put);
  proc_names[11] = "get"; proc_fields[11] = mi_native(mi_world_proc_get);
  MiVal proc_rec = mi_make_record("_process_", proc_n, proc_names, proc_fields);
#endif

  const int time_n = 3;
  const char **time_names = mi_alloc(time_n * sizeof(const char*));
  MiVal *time_fields = mi_alloc(time_n * sizeof(MiVal));
  time_names[0] = "now";       time_fields[0] = mi_native(mi_world_time_now);
  time_names[1] = "monotonic"; time_fields[1] = mi_native(mi_world_time_monotonic);
  time_names[2] = "sleep";     time_fields[2] = mi_native(mi_world_time_sleep);
  MiVal time_rec = mi_make_record("_time_", time_n, time_names, time_fields);

  const int rand_n = 2;
  const char **rand_names = mi_alloc(rand_n * sizeof(const char*));
  MiVal *rand_fields = mi_alloc(rand_n * sizeof(MiVal));
  rand_names[0] = "bytes"; rand_fields[0] = mi_native(mi_world_random_bytes);
  rand_names[1] = "seed";  rand_fields[1] = mi_native(mi_world_random_seed);
  MiVal rand_rec = mi_make_record("_random_", rand_n, rand_names, rand_fields);

  // (spawn hands the task the world: the record is built below, its address
  // kept here)
  MiVal *task_world = mi_safe_malloc(sizeof(MiVal));
  *task_world = mi_int(0); mi_gc_register_global(task_world);
  const int task_n = 9;
  const char **task_names = mi_alloc(task_n * sizeof(const char*));
  MiVal *task_fields = mi_alloc(task_n * sizeof(MiVal));
  task_names[0] = "spawn"; task_fields[0] = mi_native_env(mi_world_task_spawn, task_world);
  task_names[1] = "await"; task_fields[1] = mi_native(mi_world_task_await);
  task_names[2] = "channel"; task_fields[2] = mi_native(mi_world_task_channel);
  task_names[3] = "send";  task_fields[3] = mi_native(mi_world_task_send);
  task_names[4] = "recv";  task_fields[4] = mi_native(mi_world_task_recv);
  task_names[5] = "close"; task_fields[5] = mi_native(mi_world_task_close);
  task_names[6] = "try";   task_fields[6] = mi_native_env(mi_world_task_try, task_world);
  task_names[7] = "recv'"; task_fields[7] = mi_native(mi_world_task_recv_for);
  task_names[8] = "cancel"; task_fields[8] = mi_native(mi_world_task_cancel);
  MiVal task_rec = mi_make_record("_task_", task_n, task_names, task_fields);

#ifdef MI_TARGET_WEB
#ifdef MI_WEB_FETCH
  const int page_n = 4;
#else
  const int page_n = 3;
#endif
  const char **page_names = mi_alloc(page_n * sizeof(const char*));
  MiVal *page_fields = mi_alloc(page_n * sizeof(MiVal));
  page_names[0] = "set";   page_fields[0] = mi_native(mi_world_page_set);
  page_names[1] = "send";  page_fields[1] = mi_native(mi_world_page_send);
  page_names[2] = "serve"; page_fields[2] = mi_native_env(mi_world_page_serve, task_world);
#ifdef MI_WEB_FETCH
  page_names[3] = "recv";  page_fields[3] = mi_native(mi_world_page_recv);
#endif
  MiVal page_rec = mi_make_record("_page_", page_n, page_names, page_fields);
#ifdef MI_WEB_FETCH
  const int world_n = 8;
#else
  const int world_n = 7;
#endif
#else
  const int world_n = 8;
#endif
  const char **world_names = mi_alloc(world_n * sizeof(const char*));
  MiVal *world_fields = mi_alloc(world_n * sizeof(MiVal));
  world_names[0] = "argv";    world_fields[0] = argvList;
  world_names[1] = "io";      world_fields[1] = io_rec;
  world_names[2] = "process"; world_fields[2] = proc_rec;
  world_names[3] = "time";    world_fields[3] = time_rec;
  world_names[4] = "random";  world_fields[4] = rand_rec;
  world_names[5] = "task";    world_fields[5] = task_rec;
#ifdef MI_TARGET_WEB
  world_names[6] = "page";    world_fields[6] = page_rec;
#ifdef MI_WEB_FETCH
  world_names[7] = "fetch";   world_fields[7] = mi_native(mi_world_fetch);
#endif
#else
  world_names[6] = "getEnv";  world_fields[6] = mi_native(mi_world_getEnv);
  world_names[7] = "fs";      world_fields[7] = fs_rec;
#endif
  *task_world = mi_make_record("_world_", world_n, world_names, world_fields);
  return *task_world;
}

