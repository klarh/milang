#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <inttypes.h>
#include <stdarg.h>
#include <ctype.h>
#include <math.h>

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

// ── Arena allocator ──
#define MI_ARENA_BLOCK_SIZE (1024 * 1024)
#define MI_ARENA_GC_THRESHOLD (64 * 1024 * 1024)
typedef struct MiArenaBlock { char *data; size_t used; size_t cap; struct MiArenaBlock *next; } MiArenaBlock;
typedef struct { MiArenaBlock *head; } MiArena;
static MiArena mi_arena = {0};
static size_t mi_arena_total = 0;
static size_t mi_arena_gc_next = MI_ARENA_GC_THRESHOLD;
static int mi_arena_gc_running = 0;

static void *mi_alloc(size_t size) {
  size = (size + 7) & ~7;
  MiArenaBlock *b = mi_arena.head;
  if (!b || b->used + size > b->cap) {
    size_t cap = MI_ARENA_BLOCK_SIZE;
    if (size > cap) cap = size;
    b = (MiArenaBlock*)mi_safe_malloc(sizeof(MiArenaBlock) + cap);
    b->data = (char*)(b + 1); b->used = 0; b->cap = cap;
    b->next = mi_arena.head; mi_arena.head = b;
  }
  void *p = b->data + b->used; b->used += size;
  mi_arena_total += size;
  memset(p, 0, size);
  return p;
}

static char *mi_strdup(const char *s) {
  size_t n = strlen(s) + 1;
  char *p = (char*)mi_alloc(n);
  memcpy(p, s, n);
  return p;
}

// Permanent allocator for program structures (MiExpr, MiPat, MiBinding)
// These are created at startup and must survive arena GC.
static void *mi_perm_alloc(size_t size) {
  void *p = mi_safe_calloc(1, size); return p;
}
static char *mi_perm_strdup(const char *s) {
  size_t n = strlen(s) + 1;
  char *p = (char*)mi_safe_malloc(n);
  memcpy(p, s, n);
  return p;
}

// ── Arena mark/reset for TCO loops ──
typedef struct { MiArenaBlock *block; size_t used; } MiArenaMark;

static MiArenaMark mi_arena_mark(void) {
  MiArenaMark m; m.block = mi_arena.head; m.used = m.block ? m.block->used : 0; return m;
}

static void mi_arena_reset(MiArenaMark m) {
  // Free blocks allocated after the mark
  while (mi_arena.head && mi_arena.head != m.block) {
    MiArenaBlock *b = mi_arena.head; mi_arena.head = b->next; free(b);
  }
  if (m.block) m.block->used = m.used;
}

// ── Forward declarations ──
typedef struct MiVal MiVal;
typedef struct MiExpr MiExpr;
typedef struct MiEnv MiEnv;
typedef struct MiBinding MiBinding;
typedef struct MiAlt MiAlt;
typedef struct MiPat MiPat;

// ── MiVal: runtime values ──
typedef enum { MI_INT, MI_FLOAT, MI_FLOAT32, MI_STRING, MI_RECORD, MI_CLOSURE, MI_NATIVE, MI_POINTER, MI_MANAGED, MI_SIZED_INT, MI_TAIL_CALL } MiType;

struct MiVal {
  MiType type;
  union {
    int64_t i;
    double f;
    float f32;
    struct { char *data; int len; } str;
    struct { const char *tag; const char **names; MiVal *fields; int nfields; } rec;
    struct { MiExpr *body; const char *param; MiEnv *env; } closure;
    struct { MiVal (*fn)(MiVal, void*); void *env; int env_nfields; } native;
    void *ptr;
    struct { union { int64_t i; struct MiBignum *big; }; int width; int is_signed; int is_big; } sized;
    struct { MiVal *args; int nargs; } tail_call;
  } as;
};

// ── MiExpr: expression tree ──
typedef enum {
  EXPR_INT, EXPR_FLOAT, EXPR_FLOAT32, EXPR_STRING, EXPR_NAME, EXPR_BINOP, EXPR_APP,
  EXPR_LAM, EXPR_WITH, EXPR_RECORD, EXPR_FIELD, EXPR_NAMESPACE,
  EXPR_CASE, EXPR_THUNK, EXPR_VAL, EXPR_SIZED_INT,
  EXPR_IF, EXPR_FOR_RANGE, EXPR_TAIL_LOOP, EXPR_TAIL_CALL,
  EXPR_NATIVE_BINOP
} ExprType;

struct MiExpr {
  ExprType type;
  const char *loc;
  union {
    int64_t i;
    double f;
    char *s;
    char *name;
    struct { char *op; MiExpr *left; MiExpr *right; } binop;
    struct { MiExpr *fn; MiExpr *arg; } app;
    struct { char *param; MiExpr *body; } lam;
    struct { MiExpr *body; int nbindings; MiBinding *bindings; } with;
    struct { char *tag; int nbindings; MiBinding *bindings; } record;
    struct { MiExpr *expr; char *field; } field;
    struct { int nbindings; MiBinding *bindings; } ns;
    struct { MiExpr *scrut; int nalts; MiAlt *alts; } cas;
    struct { MiExpr *body; } thunk;
    struct { int64_t i; int width; int is_signed; } sized;
    struct { MiExpr *cond; MiExpr *then_br; MiExpr *else_br; } if_expr;
    struct { char *acc_var; char *iter_var; MiExpr *init; MiExpr *start; MiExpr *end; MiExpr *body; } for_range;
    struct { int nparams; char **params; MiExpr **inits; MiExpr *body; } tail_loop;
    struct { int nargs; MiExpr **args; } tail_call;
    struct { char *op; MiExpr *left; MiExpr *right; } native_binop;
    MiVal val;
  } as;
};

struct MiBinding {
  char *name;
  int lazy;
  int nparams;
  char **params;
  MiExpr *body;
};

// ── MiPat ──
typedef enum { PAT_VAR, PAT_WILD, PAT_INT, PAT_STRING, PAT_REC } PatType;

struct MiPat {
  PatType type;
  union {
    char *var;
    int64_t i;
    char *s;
    struct { char *tag; int nfields; char **field_names; MiPat **field_pats; } rec;
  } as;
};

struct MiAlt {
  MiPat *pat;
  MiExpr *guard;
  MiExpr *body;
};

// ── MiEnv ──
struct MiEnv {
  char *name;
  MiVal val;
  MiEnv *next;
  MiEnv *parent;
  int gc_mark;
  MiEnv *gc_all;
};

// ── MiGcManaged: GC-tracked pointer with finalizer ──
typedef struct MiGcManaged {
  void *ptr;
  void (*c_finalizer)(void*);
  MiVal native_fn;
  int gc_mark;
  struct MiGcManaged *gc_next;
} MiGcManaged;
static MiGcManaged *mi_gc_managed_list = NULL;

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

static double mi_bn_to_double(MiBignum *b) {
  double r = 0.0, base = 1.0;
  for (int i = 0; i < b->len; i++) {
    r += b->digits[i] * base;
    base *= 4294967296.0;
  }
  return b->sign ? -r : r;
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
static int64_t mi_clamp_signed(int w, int64_t v) {
  if (w >= 64) return v;
  int64_t half = (int64_t)1 << (w - 1);
  int64_t mod = (int64_t)1 << w;
  return ((v % mod + mod + half) % mod) - half;
}
static uint64_t mi_clamp_unsigned(int w, int64_t v) {
  if (w >= 64) return (uint64_t)v;
  uint64_t mod = (uint64_t)1 << w;
  return ((uint64_t)v) % mod;
}

// ── Value constructors ──
static MiVal mi_int(int64_t v) { MiVal r; r.type = MI_INT; r.as.i = v; return r; }
static MiVal mi_sized_int(int64_t v, int w, int s) {
  MiVal r; r.type = MI_SIZED_INT; r.as.sized.is_big = 0;
  if (w == 0) { r.as.sized.i = v; }
  else { r.as.sized.i = s ? mi_clamp_signed(w, v) : (int64_t)mi_clamp_unsigned(w, v); }
  r.as.sized.width = w; r.as.sized.is_signed = s; return r;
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
static MiVal mi_pointer(void *p) { MiVal r; r.type = MI_POINTER; r.as.ptr = p; return r; }
static MiVal mi_managed(void *p, void (*fin)(void*)) {
  MiGcManaged *m = (MiGcManaged*)mi_safe_malloc(sizeof(MiGcManaged));
  m->ptr = p; m->c_finalizer = fin; m->native_fn.type = MI_INT; m->native_fn.as.i = 0;
  m->gc_mark = 0; m->gc_next = mi_gc_managed_list; mi_gc_managed_list = m;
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
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = "";
  r.as.rec.nfields = n;
  r.as.rec.names = mi_alloc(n * sizeof(const char*));
  r.as.rec.fields = mi_alloc(n * sizeof(MiVal));
  for (int i = 0; i < n; i++) { r.as.rec.names[i] = names[i]; r.as.rec.fields[i] = fields[i]; }
  return r;
}
// General-purpose record constructor with tag (used by native codegen)
static MiVal mi_make_rec(const char *tag, int n, const char *names[], MiVal fields[]) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = tag;
  r.as.rec.nfields = n;
  if (n == 0) { r.as.rec.names = NULL; r.as.rec.fields = NULL; return r; }
  r.as.rec.names = mi_alloc(n * sizeof(const char*));
  r.as.rec.fields = mi_alloc(n * sizeof(MiVal));
  for (int i = 0; i < n; i++) { r.as.rec.names[i] = names[i]; r.as.rec.fields[i] = fields[i]; }
  return r;
}
// Auto-constructor for capitalized names (e.g. Just, Nil, Cons)
static MiVal mi_auto_ctor(const char *name) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = name;
  r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL;
  return r;
}
static MiVal mi_struct_field(MiVal rec, const char *name) {
  for (int i = 0; i < rec.as.rec.nfields; i++)
    if (strcmp(rec.as.rec.names[i], name) == 0) return rec.as.rec.fields[i];
  fprintf(stderr, "struct field not found: %s\n", name); exit(1);
}
static MiVal mi_nil(void) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = "Nil"; r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL; return r;
}
static MiVal mi_cons(MiVal head, MiVal tail) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = "Cons"; r.as.rec.nfields = 2;
  r.as.rec.names = mi_alloc(2 * sizeof(const char*)); r.as.rec.names[0] = "head"; r.as.rec.names[1] = "tail";
  r.as.rec.fields = mi_alloc(2 * sizeof(MiVal)); r.as.rec.fields[0] = head; r.as.rec.fields[1] = tail;
  return r;
}
static MiVal mi_nothing(void) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = "Nothing"; r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL; return r;
}
static MiVal mi_just(MiVal val) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = "Just"; r.as.rec.nfields = 1;
  r.as.rec.names = mi_alloc(sizeof(const char*)); r.as.rec.names[0] = "val";
  r.as.rec.fields = mi_alloc(sizeof(MiVal)); r.as.rec.fields[0] = val;
  return r;
}
static MiVal mi_nullable_ptr(void *p) { if (p == NULL) return mi_nothing(); return mi_just(mi_pointer(p)); }
static MiVal mi_nullable_str(const char *s) { if (s == NULL) return mi_nothing(); return mi_just(mi_string(s)); }
static MiVal mi_native(MiVal (*fn)(MiVal, void*)) {
  MiVal r; r.type = MI_NATIVE; r.as.native.fn = fn; r.as.native.env = NULL; r.as.native.env_nfields = 0; return r;
}
static MiVal mi_native_env(MiVal (*fn)(MiVal, void*), void *env) {
  MiVal r; r.type = MI_NATIVE; r.as.native.fn = fn; r.as.native.env = env; r.as.native.env_nfields = 0; return r;
}

// ── Heap-allocated native closure environments ──
// Native env layout: [gc_epoch (8 bytes, aligned)] [MiVal fields...]
#define MI_NENV_HDR 8
typedef struct MiNenvNode { void *raw; int nfields; struct MiNenvNode *next; } MiNenvNode;
static MiNenvNode *mi_nenv_list = NULL;
static MiNenvNode *mi_nenv_deferred = NULL;
static int mi_gc_epoch = 0;
// Nenv mark stack: scoped sweep boundaries
#define MI_NENV_MARK_STACK_SIZE 256
static MiNenvNode *mi_nenv_marks[MI_NENV_MARK_STACK_SIZE];
static int mi_nenv_mark_count = 0;
static void mi_nenv_push_mark(void) {
  if (mi_nenv_mark_count < MI_NENV_MARK_STACK_SIZE)
    mi_nenv_marks[mi_nenv_mark_count++] = mi_nenv_list;
}
static void mi_nenv_pop_mark(void) {
  if (mi_nenv_mark_count > 0) {
    MiNenvNode *mark = mi_nenv_marks[--mi_nenv_mark_count];
    // Move nodes from this scope to deferred list for lazy cleanup
    while (mi_nenv_list && mi_nenv_list != mark) {
      MiNenvNode *nn = mi_nenv_list;
      mi_nenv_list = nn->next;
      nn->next = mi_nenv_deferred;
      mi_nenv_deferred = nn;
    }
  }
}
static void *mi_nenv_alloc(size_t size) {
  void *raw = mi_safe_calloc(1, MI_NENV_HDR + size);
  void *env = (char*)raw + MI_NENV_HDR;
  MiNenvNode *node = (MiNenvNode*)mi_safe_malloc(sizeof(MiNenvNode));
  node->raw = raw; node->nfields = (int)(size / sizeof(MiVal));
  node->next = mi_nenv_list; mi_nenv_list = node;
  return env;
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
static MI_NORETURN void mi_error(const char *loc, const char *msg) {
  fflush(stdout);
  if (loc) fprintf(stderr, "%s: %s\n", loc, msg);
  else fprintf(stderr, "%s\n", msg);
  exit(1);
}
static MI_NORETURN void mi_errorf(const char *loc, const char *fmt, ...) {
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
// C %g, with inf/nan spelled the same on every platform (glibc may print
// "-nan"; old Windows runtimes print "1.#INF").
static void mi_fmt_double(char *out, size_t n, double d) {
  if (d != d) snprintf(out, n, "nan");
  else if (isinf(d)) snprintf(out, n, d > 0 ? "inf" : "-inf");
  else snprintf(out, n, "%g", d);
}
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
      r.as.rec.names = (const char**)mi_safe_malloc(n * sizeof(const char*));
      r.as.rec.fields = (MiVal*)mi_safe_malloc(n * sizeof(MiVal));
      memcpy((void*)r.as.rec.names, cur.as.rec.names, n * sizeof(const char*));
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
  case MI_NATIVE: {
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
        free((void*)cur.as.rec.names); free(cur.as.rec.fields);
        if (tail.type == MI_RECORD) { cur = tail; continue; }
        mi_val_free_deep(tail);
      } else {
        free((void*)cur.as.rec.names); free(cur.as.rec.fields);
      }
      return;
    }
    case MI_SIZED_INT:
      if (cur.as.sized.is_big) { free(cur.as.sized.big->digits); free(cur.as.sized.big); }
      return;
    case MI_NATIVE:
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

static MiVal mi_val_to_arena(MiVal v) {
  switch (v.type) {
  case MI_STRING: return mi_stringn(v.as.str.data, v.as.str.len);
  case MI_RECORD: {
    MiVal root;
    MiVal *dst = &root;
    MiVal cur = v;
    for (;;) {
      MiVal r = cur;
      int n = cur.as.rec.nfields;
      if (n == 0) { *dst = r; break; }
      r.as.rec.names = mi_alloc(n * sizeof(const char*));
      r.as.rec.fields = mi_alloc(n * sizeof(MiVal));
      memcpy((void*)r.as.rec.names, cur.as.rec.names, n * sizeof(const char*));
      for (int i = 0; i < n - 1; i++)
        r.as.rec.fields[i] = mi_val_to_arena(cur.as.rec.fields[i]);
      *dst = r;
      MiVal tail = cur.as.rec.fields[n - 1];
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
  case MI_NATIVE: {
    if (v.as.native.env && v.as.native.env_nfields > 0) {
      int *epoch = (int*)((char*)v.as.native.env - MI_NENV_HDR);
      if (*epoch != mi_gc_epoch) {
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

// ── Env pool & GC ──
static int mi_in_eval = 0;
static MiEnv *mi_env_pool = NULL;
static MiEnv *mi_gc_all = NULL;
static int mi_gc_alloc_count = 0;
#define MI_GC_INTERVAL 100000

// Shadow stack: GC roots for MiVal locals on the C stack (dynamic)
#define MI_ROOT_INIT_CAP 4096
static MiVal **mi_gc_roots = NULL;
static int mi_gc_root_count = 0;
static int mi_gc_root_cap = 0;
static void mi_gc_root_push(MiVal *v) {
  if (mi_gc_root_count >= mi_gc_root_cap) {
    mi_gc_root_cap = mi_gc_root_cap ? mi_gc_root_cap * 2 : MI_ROOT_INIT_CAP;
    mi_gc_roots = (MiVal**)mi_safe_realloc(mi_gc_roots, mi_gc_root_cap * sizeof(MiVal*));
  }
  mi_gc_roots[mi_gc_root_count++] = v;
}

// Shadow stack: GC roots for MiEnv* locals on the C stack (dynamic)
static MiEnv **mi_gc_env_roots = NULL;
static int mi_gc_env_root_count = 0;
static int mi_gc_env_root_cap = 0;
static void mi_gc_env_root_push(MiEnv *e) {
  if (mi_gc_env_root_count >= mi_gc_env_root_cap) {
    mi_gc_env_root_cap = mi_gc_env_root_cap ? mi_gc_env_root_cap * 2 : MI_ROOT_INIT_CAP;
    mi_gc_env_roots = (MiEnv**)mi_safe_realloc(mi_gc_env_roots, mi_gc_env_root_cap * sizeof(MiEnv*));
  }
  mi_gc_env_roots[mi_gc_env_root_count++] = e;
}

// Pin list: closures pinned for async callbacks
static MiVal **mi_gc_pinned = NULL;
static int mi_gc_pin_count = 0;
static int mi_gc_pin_cap = 0;
static void mi_gc_pin(MiVal *v) {
  if (mi_gc_pin_count >= mi_gc_pin_cap) {
    mi_gc_pin_cap = mi_gc_pin_cap ? mi_gc_pin_cap * 2 : 16;
    mi_gc_pinned = mi_safe_realloc(mi_gc_pinned, mi_gc_pin_cap * sizeof(MiVal*));
  }
  mi_gc_pinned[mi_gc_pin_count++] = v;
}

static MiEnv *mi_env_pool_get(void) {
  mi_gc_alloc_count++;
  MiEnv *e;
  if (mi_env_pool) { e = mi_env_pool; mi_env_pool = e->next; }
  else { e = (MiEnv*)mi_safe_malloc(sizeof(MiEnv)); }
  memset(e, 0, sizeof(MiEnv));
  e->gc_all = mi_gc_all; mi_gc_all = e;
  return e;
}

// ── Env operations ──
static MiEnv *mi_env_new(MiEnv *parent) {
  MiEnv *e;
  if (mi_in_eval) { e = mi_env_pool_get(); }
  else { e = mi_alloc(sizeof(MiEnv)); memset(e, 0, sizeof(MiEnv)); }
  e->parent = parent; return e;
}

static void mi_env_set(MiEnv *env, const char *name, MiVal val) {
  for (MiEnv *e = env->next; e; e = e->next) {
    if (e->name && strcmp(e->name, name) == 0) { e->val = val; return; }
  }
  MiEnv *entry;
  if (mi_in_eval) { entry = mi_env_pool_get(); entry->name = (char*)name; }
  else { entry = mi_alloc(sizeof(MiEnv)); memset(entry, 0, sizeof(MiEnv)); entry->name = mi_strdup(name); }
  entry->val = val;
  entry->next = env->next; entry->parent = NULL;
  env->next = entry;
}

static MiVal mi_env_get_loc(MiEnv *env, const char *name, const char *loc) {
  MiEnv *frame = env;
  while (frame) {
    for (MiEnv *e = frame; e; e = e->next)
      if (e->name && strcmp(e->name, name) == 0) return e->val;
    frame = frame->parent;
  }
  if (name[0] >= 'A' && name[0] <= 'Z') {
    MiVal r; r.type = MI_RECORD; r.as.rec.tag = name;
    r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL;
    return r;
  }
  mi_errorf(loc, "unbound variable: %s", name);
  exit(1);
}
static MiVal mi_env_get(MiEnv *env, const char *name) { return mi_env_get_loc(env, name, NULL); }

// ── Env GC (mark-sweep for pool-allocated envs) ──
static void mi_gc_scan_val(MiVal v);
static void mi_gc_mark_env(MiEnv *env) {
  while (env && !env->gc_mark) {
    env->gc_mark = 1;
    for (MiEnv *e = env->next; e && !e->gc_mark; e = e->next) {
      e->gc_mark = 1;
      mi_gc_scan_val(e->val);
    }
    env = env->parent;
  }
}
static void mi_gc_scan_val(MiVal v) {
  restart:;
  if (v.type == MI_CLOSURE && v.as.closure.env) {
    mi_gc_mark_env(v.as.closure.env);
  } else if (v.type == MI_MANAGED && v.as.ptr) {
    MiGcManaged *m = (MiGcManaged*)v.as.ptr; m->gc_mark = 1;
    mi_gc_scan_val(m->native_fn);
  } else if (v.type == MI_RECORD && v.as.rec.fields) {
    for (int i = 0; i < v.as.rec.nfields - 1; i++)
      mi_gc_scan_val(v.as.rec.fields[i]);
    if (v.as.rec.nfields > 0) { v = v.as.rec.fields[v.as.rec.nfields - 1]; goto restart; }
  } else if (v.type == MI_NATIVE && v.as.native.env && v.as.native.env_nfields > 0) {
    MiVal *f = (MiVal*)v.as.native.env;
    for (int i = 0; i < v.as.native.env_nfields - 1; i++)
      mi_gc_scan_val(f[i]);
    if (v.as.native.env_nfields > 0) { v = f[v.as.native.env_nfields - 1]; goto restart; }
  }
}
static void mi_gc_collect(MiEnv *root) {
  mi_gc_mark_env(root);
  for (int i = 0; i < mi_gc_root_count; i++) mi_gc_scan_val(*mi_gc_roots[i]);
  for (int i = 0; i < mi_gc_env_root_count; i++) mi_gc_mark_env(mi_gc_env_roots[i]);
  for (int i = 0; i < mi_gc_pin_count; i++) mi_gc_scan_val(*mi_gc_pinned[i]);
  MiEnv *live = NULL;
  MiEnv *e = mi_gc_all;
  while (e) {
    MiEnv *next = e->gc_all;
    if (!e->gc_mark) {
      e->next = mi_env_pool; mi_env_pool = e;
    } else {
      e->gc_mark = 0;
      e->gc_all = live; live = e;
    }
    e = next;
  }
  mi_gc_all = live;
  // Sweep managed pointers
  MiGcManaged *live_m = NULL;
  MiGcManaged *m = mi_gc_managed_list;
  while (m) {
    MiGcManaged *next_m = m->gc_next;
    if (!m->gc_mark) {
      if (m->c_finalizer) m->c_finalizer(m->ptr);
      else if (m->native_fn.type == MI_NATIVE) m->native_fn.as.native.fn(mi_pointer(m->ptr), m->native_fn.as.native.env);
      free(m);
    } else {
      m->gc_mark = 0; m->gc_next = live_m; live_m = m;
    }
    m = next_m;
  }
  mi_gc_managed_list = live_m;
  mi_gc_alloc_count = 0;
}

// ── Arena value GC (copying collector) ──
// Global root table: pointers to static MiVal globals
static MiVal **mi_gc_val_globals = NULL;
static int mi_gc_val_global_count = 0;
static int mi_gc_val_global_cap = 0;
static void mi_gc_register_global(MiVal *v) {
  if (mi_gc_val_global_count >= mi_gc_val_global_cap) {
    mi_gc_val_global_cap = mi_gc_val_global_cap ? mi_gc_val_global_cap * 2 : 64;
    mi_gc_val_globals = mi_safe_realloc(mi_gc_val_globals, mi_gc_val_global_cap * sizeof(MiVal*));
  }
  mi_gc_val_globals[mi_gc_val_global_count++] = v;
}

static void mi_gc_copy_env_vals(MiEnv *env) {
  while (env) {
    for (MiEnv *e = env; e; e = e->next) {
      if (e->name) e->val = mi_val_to_arena(e->val);
    }
    env = env->parent;
  }
}

static void mi_gc_collect_arena(void) {
  if (mi_arena_gc_running) return;
  mi_arena_gc_running = 1;
  mi_gc_epoch++;
  MiArenaBlock *old = mi_arena.head;
  mi_arena.head = NULL;
  mi_arena_total = 0;
  // Copy global roots
  for (int i = 0; i < mi_gc_val_global_count; i++)
    *mi_gc_val_globals[i] = mi_val_to_arena(*mi_gc_val_globals[i]);
  // Copy env root values
  for (int i = 0; i < mi_gc_env_root_count; i++)
    mi_gc_copy_env_vals(mi_gc_env_roots[i]);
  // Copy stack roots
  for (int i = 0; i < mi_gc_root_count; i++)
    *mi_gc_roots[i] = mi_val_to_arena(*mi_gc_roots[i]);
  // Copy pinned roots
  for (int i = 0; i < mi_gc_pin_count; i++)
    *mi_gc_pinned[i] = mi_val_to_arena(*mi_gc_pinned[i]);
  // Walk ALL live envs (from mi_gc_all list)
  for (MiEnv *e = mi_gc_all; e; e = e->gc_all) {
    if (e->name) e->val = mi_val_to_arena(e->val);
  }
  // Scoped nenv sweep: free unreachable nodes within innermost mark boundary.
  // Nodes before boundary: reachable ones already updated by root scanning;
  // dead ones are skipped to avoid copying dead data to new arena.
  MiNenvNode *_nenv_boundary = (mi_nenv_mark_count > 0) ? mi_nenv_marks[mi_nenv_mark_count - 1] : NULL;
  { MiNenvNode **_np = &mi_nenv_list;
    while (*_np && *_np != _nenv_boundary) {
      MiNenvNode *nn = *_np;
      int *ep = (int*)nn->raw;
      if (*ep == mi_gc_epoch) { _np = &nn->next; }
      else { *_np = nn->next; free(nn->raw); free(nn); }
    }
  }
  // Sweep deferred nenv list: free dead nodes from completed scopes
  { MiNenvNode **_dp = &mi_nenv_deferred;
    while (*_dp) {
      MiNenvNode *nn = *_dp;
      int *ep = (int*)nn->raw;
      if (*ep == mi_gc_epoch) { _dp = &nn->next; }
      else { *_dp = nn->next; free(nn->raw); free(nn); }
    }
  }
  // Free old arena blocks
  while (old) { MiArenaBlock *n = old->next; free(old); old = n; }
  // Dynamic threshold: next GC at max(base, 2x live data)
  mi_arena_gc_next = mi_arena_total * 2;
  if (mi_arena_gc_next < MI_ARENA_GC_THRESHOLD) mi_arena_gc_next = MI_ARENA_GC_THRESHOLD;
  mi_arena_gc_running = 0;
}

// ── Expr constructors ──
static MiExpr *mi_expr_int(int64_t v) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_INT; e->as.i = v; return e;
}
static MiExpr *mi_expr_sized_int(int64_t v, int width, int is_signed) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_SIZED_INT;
  e->as.sized.i = v; e->as.sized.width = width; e->as.sized.is_signed = is_signed; return e;
}
static MiExpr *mi_expr_float(double v) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_FLOAT; e->as.f = v; return e;
}
static MiExpr *mi_expr_float32(float v) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_FLOAT32; e->as.f = (double)v; return e;
}
static MiExpr *mi_expr_string(const char *s) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_STRING; e->as.s = mi_perm_strdup(s); return e;
}
static MiExpr *mi_expr_name(const char *n) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_NAME; e->as.name = mi_perm_strdup(n); return e;
}
static MiExpr *mi_expr_binop(const char *op, MiExpr *l, MiExpr *r) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_BINOP;
  e->as.binop.op = mi_perm_strdup(op); e->as.binop.left = l; e->as.binop.right = r; return e;
}
static MiExpr *mi_expr_app(MiExpr *fn, MiExpr *arg) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_APP;
  e->as.app.fn = fn; e->as.app.arg = arg; return e;
}
static MiExpr *mi_expr_lam(const char *param, MiExpr *body) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_LAM;
  e->as.lam.param = mi_perm_strdup(param); e->as.lam.body = body; return e;
}
static MiExpr *mi_expr_val(MiVal v) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_VAL;
  if (v.type == MI_STRING && v.as.str.data) {
    char *s = (char*)mi_safe_malloc(v.as.str.len + 1);
    memcpy(s, v.as.str.data, v.as.str.len + 1);
    v.as.str.data = s;
  }
  e->as.val = v; return e;
}
static MiExpr *mi_expr_field(MiExpr *expr, const char *field) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_FIELD;
  e->as.field.expr = expr; e->as.field.field = mi_perm_strdup(field); return e;
}
static MiExpr *mi_expr_thunk(MiExpr *body) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_THUNK; e->as.thunk.body = body; return e;
}

static MiBinding mi_binding(const char *name, int lazy, int nparams, ...) {
  MiBinding b; b.name = mi_perm_strdup(name); b.lazy = lazy; b.nparams = nparams;
  va_list args; va_start(args, nparams);
  if (nparams > 0) {
    b.params = mi_perm_alloc(nparams * sizeof(char*));
    for (int i = 0; i < nparams; i++) b.params[i] = mi_perm_strdup(va_arg(args, char*));
  } else { b.params = NULL; }
  b.body = va_arg(args, MiExpr*); va_end(args); return b;
}

static MiExpr *mi_expr_with(MiExpr *body, int n, ...) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_WITH;
  e->as.with.body = body; e->as.with.nbindings = n;
  e->as.with.bindings = mi_perm_alloc(n * sizeof(MiBinding));
  va_list args; va_start(args, n);
  for (int i = 0; i < n; i++) e->as.with.bindings[i] = va_arg(args, MiBinding);
  va_end(args); return e;
}

static MiExpr *mi_expr_record(const char *tag, int n, ...) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_RECORD;
  e->as.record.tag = mi_perm_strdup(tag); e->as.record.nbindings = n;
  e->as.record.bindings = mi_perm_alloc(n * sizeof(MiBinding));
  va_list args; va_start(args, n);
  for (int i = 0; i < n; i++) e->as.record.bindings[i] = va_arg(args, MiBinding);
  va_end(args); return e;
}

static MiExpr *mi_expr_namespace(int n, ...) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_NAMESPACE;
  e->as.ns.nbindings = n; e->as.ns.bindings = mi_perm_alloc(n * sizeof(MiBinding));
  va_list args; va_start(args, n);
  for (int i = 0; i < n; i++) e->as.ns.bindings[i] = va_arg(args, MiBinding);
  va_end(args); return e;
}

static MiExpr *mi_expr_loc(MiExpr *e, const char *loc) { e->loc = loc; return e; }

// ── Pat constructors ──
static MiPat *mi_pat_var(const char *v) {
  MiPat *p = mi_perm_alloc(sizeof(MiPat)); p->type = PAT_VAR; p->as.var = mi_perm_strdup(v); return p;
}
static MiPat *mi_pat_wild(void) { MiPat *p = mi_perm_alloc(sizeof(MiPat)); p->type = PAT_WILD; return p; }
static MiPat *mi_pat_int(int64_t v) {
  MiPat *p = mi_perm_alloc(sizeof(MiPat)); p->type = PAT_INT; p->as.i = v; return p;
}
static MiPat *mi_pat_string(const char *s) {
  MiPat *p = mi_perm_alloc(sizeof(MiPat)); p->type = PAT_STRING; p->as.s = mi_perm_strdup(s); return p;
}
static MiPat *mi_pat_rec(const char *tag, int n, ...) {
  MiPat *p = mi_perm_alloc(sizeof(MiPat)); p->type = PAT_REC;
  p->as.rec.tag = mi_perm_strdup(tag); p->as.rec.nfields = n;
  p->as.rec.field_names = mi_perm_alloc(n * sizeof(char*));
  p->as.rec.field_pats = mi_perm_alloc(n * sizeof(MiPat*));
  va_list args; va_start(args, n);
  for (int i = 0; i < n; i++) {
    p->as.rec.field_names[i] = mi_perm_strdup(va_arg(args, char*));
    p->as.rec.field_pats[i] = va_arg(args, MiPat*);
  }
  va_end(args); return p;
}

static MiAlt mi_alt(MiPat *pat, MiExpr *guard, MiExpr *body) { MiAlt a; a.pat = pat; a.guard = guard; a.body = body; return a; }

static MiExpr *mi_expr_case(MiExpr *scrut, int n, ...) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_CASE;
  e->as.cas.scrut = scrut; e->as.cas.nalts = n;
  e->as.cas.alts = mi_perm_alloc(n * sizeof(MiAlt));
  va_list args; va_start(args, n);
  for (int i = 0; i < n; i++) e->as.cas.alts[i] = va_arg(args, MiAlt);
  va_end(args); return e;
}

// ── Optimized expression constructors ──
static MiExpr *mi_expr_if(MiExpr *cond, MiExpr *then_br, MiExpr *else_br) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_IF;
  e->as.if_expr.cond = cond; e->as.if_expr.then_br = then_br;
  e->as.if_expr.else_br = else_br; return e;
}
static MiExpr *mi_expr_for_range(const char *acc_var, const char *iter_var,
    MiExpr *init, MiExpr *start, MiExpr *end, MiExpr *body) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_FOR_RANGE;
  e->as.for_range.acc_var = mi_perm_strdup(acc_var);
  e->as.for_range.iter_var = mi_perm_strdup(iter_var);
  e->as.for_range.init = init; e->as.for_range.start = start;
  e->as.for_range.end = end; e->as.for_range.body = body; return e;
}
static MiExpr *mi_expr_tail_loop(int nparams, char **params, MiExpr **inits, MiExpr *body) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_TAIL_LOOP;
  e->as.tail_loop.nparams = nparams; e->as.tail_loop.params = params;
  e->as.tail_loop.inits = inits; e->as.tail_loop.body = body; return e;
}
static MiExpr *mi_expr_tail_call(int nargs, ...) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_TAIL_CALL;
  e->as.tail_call.nargs = nargs;
  e->as.tail_call.args = mi_perm_alloc(nargs * sizeof(MiExpr*));
  va_list args; va_start(args, nargs);
  for (int i = 0; i < nargs; i++) e->as.tail_call.args[i] = va_arg(args, MiExpr*);
  va_end(args); return e;
}

static MiExpr *mi_expr_native_binop(const char *op, MiExpr *left, MiExpr *right) {
  MiExpr *e = mi_perm_alloc(sizeof(MiExpr)); e->type = EXPR_NATIVE_BINOP;
  e->as.native_binop.op = mi_perm_strdup(op);
  e->as.native_binop.left = left; e->as.native_binop.right = right; return e;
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
static MiVal mi_eval(MiExpr *expr, MiEnv *env);
static MiVal mi_force(MiVal v, MiEnv *env);
static int64_t mi_truthy(MiVal v);

// ── Printing ──
static int mi_is_cons_list(MiVal v);
static void mi_print_cons_items(MiVal v, int first);

static void mi_print_val(MiVal v) {
  switch (v.type) {
    case MI_INT:    printf("%" PRId64, v.as.i); break;
    case MI_SIZED_INT: if (v.as.sized.is_big) { int bsz = v.as.sized.big->len*10+16; char *t = (char*)mi_alloc(bsz); mi_bn_tostr(v.as.sized.big, t, bsz); printf("%s", t); } else printf("%" PRId64, v.as.sized.i); break;
    case MI_FLOAT:  { char _t[64]; mi_fmt_double(_t, sizeof(_t), v.as.f); fputs(_t, stdout); } break;
    case MI_FLOAT32: { char _t[64]; mi_fmt_double(_t, sizeof(_t), (double)v.as.f32); fputs(_t, stdout); } break;
    case MI_STRING: printf("%.*s", v.as.str.len, v.as.str.data); break;
    case MI_RECORD:
      if (mi_is_cons_list(v)) {
        printf("["); mi_print_cons_items(v, 1); printf("]");
      } else {
        printf("%s {", v.as.rec.tag);
        for (int i = 0; i < v.as.rec.nfields; i++) {
          if (i > 0) printf(", ");
          if (v.as.rec.names) printf("%s = ", v.as.rec.names[i]);
          mi_print_val(v.as.rec.fields[i]);
        }
        printf("}");
      }
      break;
    case MI_CLOSURE: printf("<closure>"); break;
    case MI_NATIVE:  printf("<closure>"); break;
    case MI_POINTER: printf("<ptr:%p>", v.as.ptr); break;
    case MI_MANAGED: printf("<managed:%p>", mi_raw_ptr(v)); break;
  }
}
static int mi_is_cons_list(MiVal v) {
  if (v.type != MI_RECORD) return 0;
  if (strcmp(v.as.rec.tag, "Nil") == 0 && v.as.rec.nfields == 0) return 1;
  if (strcmp(v.as.rec.tag, "Cons") == 0 && v.as.rec.nfields == 2) return mi_is_cons_list(v.as.rec.fields[1]);
  return 0;
}
static void mi_print_cons_items(MiVal v, int first) {
  if (strcmp(v.as.rec.tag, "Nil") == 0) return;
  if (!first) printf(", ");
  mi_print_val(v.as.rec.fields[0]);
  mi_print_cons_items(v.as.rec.fields[1], 0);
}
static void mi_println_val(MiVal v) { mi_print_val(v); printf("\n"); }

// ── Application ──
static MiVal mi_apply(MiVal f, MiVal arg) {
  f = mi_force(f, NULL);
  if (f.type == MI_NATIVE) return f.as.native.fn(arg, f.as.native.env);
  if (f.type == MI_CLOSURE) {
    MiEnv *call_env = mi_env_new(f.as.closure.env);
    mi_env_set(call_env, f.as.closure.param, arg);
    return mi_eval(f.as.closure.body, call_env);
  }
  mi_error(NULL, "apply on non-function");
}

// ── Force thunk ──
static MiVal mi_force(MiVal v, MiEnv *env) {
  (void)env;
  if (v.type == MI_CLOSURE && v.as.closure.param && strcmp(v.as.closure.param, "_thunk_") == 0)
    return mi_eval(v.as.closure.body, v.as.closure.env);
  return v;
}

// ── Pattern matching ──
static int mi_match(MiPat *pat, MiVal val, MiEnv *env) {
  switch (pat->type) {
    case PAT_VAR:    mi_env_set(env, pat->as.var, val); return 1;
    case PAT_WILD:   return 1;
    case PAT_INT:    return (val.type == MI_INT && val.as.i == pat->as.i) || (val.type == MI_SIZED_INT && !val.as.sized.is_big && val.as.sized.i == pat->as.i);
    case PAT_STRING: return val.type == MI_STRING && strcmp(val.as.str.data, pat->as.s) == 0;
    case PAT_REC:
      if (val.type != MI_RECORD || strcmp(val.as.rec.tag, pat->as.rec.tag) != 0) return 0;
      for (int i = 0; i < pat->as.rec.nfields; i++) {
        int idx = mi_positional_idx(pat->as.rec.field_names[i]);
        if (idx >= 0 && idx < val.as.rec.nfields) {
          if (!mi_match(pat->as.rec.field_pats[i], val.as.rec.fields[idx], env)) return 0;
          continue;
        }
        int found = 0;
        for (int j = 0; j < val.as.rec.nfields; j++) {
          if (strcmp(val.as.rec.names[j], pat->as.rec.field_names[i]) == 0) {
            if (!mi_match(pat->as.rec.field_pats[i], val.as.rec.fields[j], env)) return 0;
            found = 1; break;
          }
        }
        if (!found) return 0;
      }
      return 1;
  }
  return 0;
}

// ── Structural equality ──
static int mi_vals_equal(MiVal a, MiVal b);
static int mi_vals_equal(MiVal a, MiVal b) {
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
    case MI_CLOSURE: case MI_NATIVE: return "function";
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
    int cmp = strcmp(a.as.str.data, b.as.str.data);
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
    int w = (a.type == MI_SIZED_INT) ? a.as.sized.width : b.as.sized.width;
    int s = (a.type == MI_SIZED_INT) ? a.as.sized.is_signed : b.as.sized.is_signed;
    if (a.type == MI_SIZED_INT && b.type == MI_SIZED_INT) {
      w = (a.as.sized.width > b.as.sized.width) ? a.as.sized.width : b.as.sized.width;
      s = a.as.sized.is_signed || b.as.sized.is_signed;
    }
    int a_big = (a.type == MI_SIZED_INT && a.as.sized.is_big);
    int b_big = (b.type == MI_SIZED_INT && b.as.sized.is_big);
    // If either is bignum or width==0 (arbitrary precision), use bignum path
    if (a_big || b_big || w == 0) {
      MiBignum *ba = a_big ? a.as.sized.big : mi_bn_from_i64(mi_int_val_i64(a));
      MiBignum *bb = b_big ? b.as.sized.big : mi_bn_from_i64(mi_int_val_i64(b));
      if (strcmp(op, "+") == 0) return mi_sized_big(mi_bn_add(ba, bb), s);
      if (strcmp(op, "-") == 0) return mi_sized_big(mi_bn_sub(ba, bb), s);
      if (strcmp(op, "*") == 0) return mi_sized_big(mi_bn_mul(ba, bb), s);
      if (strcmp(op, "/") == 0) return mi_sized_big(mi_bn_div(ba, bb), s);
      if (strcmp(op, "%") == 0) return mi_sized_big(mi_bn_mod(ba, bb), s);
      if (strcmp(op, "**") == 0) return mi_sized_big(mi_bn_pow(ba, b_big ? mi_bn_to_i64(bb) : mi_int_val_i64(b)), s);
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
    return mi_sized_int(r, w, s);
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

// ── Wrap params ──
static MiExpr *mi_wrap_lambda(int nparams, char **params, MiExpr *body) {
  MiExpr *e = body;
  for (int i = nparams - 1; i >= 0; i--) e = mi_expr_lam(params[i], e);
  return e;
}

// ── Evaluator (with TCO trampoline) ──
static MiVal mi_eval(MiExpr *expr, MiEnv *env) {
  eval_top:;
  if (mi_in_eval && mi_gc_alloc_count > MI_GC_INTERVAL) mi_gc_collect(env);
  switch (expr->type) {
    case EXPR_INT:    return mi_int(expr->as.i);
    case EXPR_SIZED_INT: return mi_sized_int(expr->as.sized.i, expr->as.sized.width, expr->as.sized.is_signed);
    case EXPR_FLOAT:  return mi_float(expr->as.f);
    case EXPR_FLOAT32: return mi_float32((float)expr->as.f);
    case EXPR_STRING: return mi_string(expr->as.s);
    case EXPR_VAL:    return expr->as.val;
    case EXPR_NAME:   return mi_env_get_loc(env, expr->as.name, expr->loc);

    case EXPR_BINOP: {
      mi_gc_env_root_push(env);
      MiVal l = mi_force(mi_eval(expr->as.binop.left, env), env);
      mi_gc_root_push(&l);
      MiVal r = mi_force(mi_eval(expr->as.binop.right, env), env);
      if (mi_gc_root_count > 0) mi_gc_root_count--;
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      return mi_binop(expr->as.binop.op, l, r);
    }

    case EXPR_APP: {
      mi_gc_env_root_push(env);
      MiVal fn = mi_force(mi_eval(expr->as.app.fn, env), env);
      mi_gc_root_push(&fn);
      MiVal a = mi_eval(expr->as.app.arg, env);
      if (mi_gc_root_count > 0) mi_gc_root_count--;
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      if (fn.type == MI_CLOSURE) {
        MiEnv *call_env = mi_env_new(fn.as.closure.env);
        mi_env_set(call_env, fn.as.closure.param, a);
        expr = fn.as.closure.body; env = call_env; goto eval_top;
      }
      if (fn.type == MI_NATIVE) {
        MiVal result = fn.as.native.fn(a, fn.as.native.env);
        if (result.type == MI_CLOSURE && result.as.closure.param
            && strcmp(result.as.closure.param, "_thunk_") == 0) {
          expr = result.as.closure.body; env = result.as.closure.env; goto eval_top;
        }
        return result;
      }
      mi_error(expr->loc, "apply on non-function");
    }

    case EXPR_LAM: {
      MiVal r; r.type = MI_CLOSURE;
      r.as.closure.body = expr->as.lam.body;
      r.as.closure.param = expr->as.lam.param;
      r.as.closure.env = env;
      return r;
    }

    case EXPR_WITH: {
      MiEnv *inner = mi_env_new(env);
      mi_gc_env_root_push(inner);
      for (int i = 0; i < expr->as.with.nbindings; i++) {
        MiBinding *b = &expr->as.with.bindings[i];
        MiExpr *body = b->nparams > 0 ? mi_wrap_lambda(b->nparams, b->params, b->body) : b->body;
        if (b->lazy) {
          MiVal thunk; thunk.type = MI_CLOSURE;
          thunk.as.closure.body = body; thunk.as.closure.param = "_thunk_";
          thunk.as.closure.env = inner;
          mi_env_set(inner, b->name, thunk);
        } else {
          mi_env_set(inner, b->name, mi_force(mi_eval(body, inner), inner));
        }
      }
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      expr = expr->as.with.body; env = inner; goto eval_top;
    }

    case EXPR_RECORD: {
      int n = expr->as.record.nbindings;
      MiVal *fields = mi_alloc(n * sizeof(MiVal));
      const char **names = mi_alloc(n * sizeof(char*));
      mi_gc_env_root_push(env);
      for (int i = 0; i < n; i++) {
        MiBinding *b = &expr->as.record.bindings[i];
        names[i] = b->name;
        MiExpr *body = b->nparams > 0 ? mi_wrap_lambda(b->nparams, b->params, b->body) : b->body;
        fields[i] = mi_eval(body, env);
      }
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      MiVal r; r.type = MI_RECORD;
      r.as.rec.tag = expr->as.record.tag; r.as.rec.names = names;
      r.as.rec.fields = fields; r.as.rec.nfields = n;
      return r;
    }

    case EXPR_FIELD: {
      MiVal v = mi_eval(expr->as.field.expr, env);
      v = mi_force(v, env);
      return mi_field_loc(v, expr->as.field.field, expr->loc);
    }

    case EXPR_NAMESPACE: {
      MiEnv *inner = mi_env_new(env);
      int n = expr->as.ns.nbindings;
      MiVal *vals = mi_alloc(n * sizeof(MiVal));
      const char **names = mi_alloc(n * sizeof(const char *));
      mi_gc_env_root_push(inner);
      for (int i = 0; i < n; i++) {
        MiBinding *b = &expr->as.ns.bindings[i];
        MiExpr *body = b->nparams > 0 ? mi_wrap_lambda(b->nparams, b->params, b->body) : b->body;
        names[i] = b->name;
        if (b->lazy) {
          MiVal thunk; thunk.type = MI_CLOSURE;
          thunk.as.closure.body = body; thunk.as.closure.param = "_thunk_";
          thunk.as.closure.env = inner;
          mi_env_set(inner, b->name, thunk); vals[i] = thunk;
        } else {
          vals[i] = mi_force(mi_eval(body, inner), inner);
          mi_env_set(inner, b->name, vals[i]);
        }
      }
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      MiVal rec; rec.type = MI_RECORD;
      rec.as.rec.tag = "_module_";
      rec.as.rec.nfields = n;
      rec.as.rec.names = names;
      rec.as.rec.fields = vals;
      return rec;
    }

    case EXPR_CASE: {
      mi_gc_env_root_push(env);
      MiVal scrut = mi_eval(expr->as.cas.scrut, env);
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      scrut = mi_force(scrut, env);
      for (int i = 0; i < expr->as.cas.nalts; i++) {
        MiEnv *match_env = mi_env_new(env);
        if (mi_match(expr->as.cas.alts[i].pat, scrut, match_env)) {
          if (expr->as.cas.alts[i].guard) {
            MiVal gv = mi_eval(expr->as.cas.alts[i].guard, match_env);
            if (!mi_truthy(gv)) continue;
          }
          expr = expr->as.cas.alts[i].body; env = match_env; goto eval_top;
        }
      }
      mi_error(expr->loc, "match: no matching pattern");
    }

    case EXPR_IF: {
      mi_gc_env_root_push(env);
      MiVal cond = mi_force(mi_eval(expr->as.if_expr.cond, env), env);
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      if (mi_truthy(cond)) {
        expr = expr->as.if_expr.then_br; goto eval_top;
      } else {
        expr = expr->as.if_expr.else_br; goto eval_top;
      }
    }

    case EXPR_FOR_RANGE: {
      MiEnv *loop_env = mi_env_new(env);
      mi_gc_env_root_push(loop_env);
      MiVal acc = mi_force(mi_eval(expr->as.for_range.init, env), env);
      int64_t start = mi_force(mi_eval(expr->as.for_range.start, env), env).as.i;
      int64_t end = mi_force(mi_eval(expr->as.for_range.end, env), env).as.i;
      MiArenaMark _fr_mark = mi_arena_mark();
      mi_nenv_push_mark();
      for (int64_t _i = start; _i < end; _i++) {
        if (mi_arena_total > mi_arena_gc_next) {
          mi_env_set(loop_env, expr->as.for_range.acc_var, acc);
          mi_gc_collect_arena();
          acc = mi_env_get(loop_env, expr->as.for_range.acc_var);
        }
        mi_env_set(loop_env, expr->as.for_range.iter_var, mi_int(_i));
        mi_env_set(loop_env, expr->as.for_range.acc_var, acc);
        acc = mi_force(mi_eval(expr->as.for_range.body, loop_env), loop_env);
      }
      mi_nenv_pop_mark();
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      return acc;
    }

    case EXPR_TAIL_LOOP: {
      MiEnv *loop_env = mi_env_new(env);
      mi_gc_env_root_push(loop_env);
      for (int _ti = 0; _ti < expr->as.tail_loop.nparams; _ti++) {
        MiVal init_val = mi_force(mi_eval(expr->as.tail_loop.inits[_ti], env), env);
        mi_env_set(loop_env, expr->as.tail_loop.params[_ti], init_val);
      }
      MiArenaMark _tco_mark = mi_arena_mark();
      mi_nenv_push_mark();
      for (;;) {
        if (mi_arena_total > mi_arena_gc_next)
          mi_gc_collect_arena();
        MiVal result = mi_eval(expr->as.tail_loop.body, loop_env);
        result = mi_force(result, loop_env);
        if (result.type != MI_TAIL_CALL) {
          mi_nenv_pop_mark();
          if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
          return result;
        }
        int _tn = result.as.tail_call.nargs;
        for (int _ti = 0; _ti < _tn; _ti++) {
          mi_env_set(loop_env, expr->as.tail_loop.params[_ti], result.as.tail_call.args[_ti]);
        }
        free(result.as.tail_call.args);
      }
    }

    case EXPR_TAIL_CALL: {
      int _tn = expr->as.tail_call.nargs;
      MiVal *_targs = (MiVal*)mi_safe_malloc(_tn * sizeof(MiVal));
      mi_gc_env_root_push(env);
      for (int _ti = 0; _ti < _tn; _ti++) {
        _targs[_ti] = mi_force(mi_eval(expr->as.tail_call.args[_ti], env), env);
      }
      if (mi_gc_env_root_count > 0) mi_gc_env_root_count--;
      MiVal r; r.type = MI_TAIL_CALL;
      r.as.tail_call.args = _targs; r.as.tail_call.nargs = _tn;
      return r;
    }

    case EXPR_NATIVE_BINOP: {
      MiVal _vl = mi_eval(expr->as.native_binop.left, env);
      MiVal _vr = mi_eval(expr->as.native_binop.right, env);
      const char *_nop = expr->as.native_binop.op;
      if (_vl.type == MI_INT && _vr.type == MI_INT) {
        int64_t _nl = _vl.as.i, _nr = _vr.as.i;
        if (_nop[0] == '+' && !_nop[1]) { int64_t _res; if (__builtin_add_overflow(_nl, _nr, &_res)) return mi_sized_big(mi_bn_add(mi_bn_from_i64(_nl), mi_bn_from_i64(_nr)), 1); return mi_int(_res); }
        if (_nop[0] == '-' && !_nop[1]) { int64_t _res; if (__builtin_sub_overflow(_nl, _nr, &_res)) return mi_sized_big(mi_bn_sub(mi_bn_from_i64(_nl), mi_bn_from_i64(_nr)), 1); return mi_int(_res); }
        if (_nop[0] == '*' && !_nop[1]) { int64_t _res; if (__builtin_mul_overflow(_nl, _nr, &_res)) return mi_sized_big(mi_bn_mul(mi_bn_from_i64(_nl), mi_bn_from_i64(_nr)), 1); return mi_int(_res); }
        if (_nop[0] == '/' && !_nop[1] && _nr != 0 && _nr != -1) return mi_int(_nl / _nr);
        if (_nop[0] == '%' && !_nop[1] && _nr != 0 && _nr != -1) return mi_int(_nl % _nr);
        if (_nop[0] == '<' && !_nop[1]) return mi_int(_nl < _nr);
        if (_nop[0] == '<' && _nop[1] == '=') return mi_int(_nl <= _nr);
        if (_nop[0] == '>' && !_nop[1]) return mi_int(_nl > _nr);
        if (_nop[0] == '>' && _nop[1] == '=') return mi_int(_nl >= _nr);
        if (_nop[0] == '=' && _nop[1] == '=') return mi_int(_nl == _nr);
        if (_nop[0] == '/' && _nop[1] == '=') return mi_int(_nl != _nr);
        return mi_binop(_nop, mi_int(_nl), mi_int(_nr));
      }
      if (_vl.type == MI_FLOAT && _vr.type == MI_FLOAT) {
        double _fl = _vl.as.f, _fr = _vr.as.f;
        if (_nop[0] == '+' && !_nop[1]) return mi_float(_fl + _fr);
        if (_nop[0] == '-' && !_nop[1]) return mi_float(_fl - _fr);
        if (_nop[0] == '*' && !_nop[1]) return mi_float(_fl * _fr);
        if (_nop[0] == '/' && !_nop[1]) return mi_float(_fl / _fr);
        if (_nop[0] == '<' && !_nop[1]) return mi_int(_fl < _fr);
        if (_nop[0] == '<' && _nop[1] == '=') return mi_int(_fl <= _fr);
        if (_nop[0] == '>' && !_nop[1]) return mi_int(_fl > _fr);
        if (_nop[0] == '>' && _nop[1] == '=') return mi_int(_fl >= _fr);
        if (_nop[0] == '=' && _nop[1] == '=') return mi_int(_fl == _fr);
        if (_nop[0] == '/' && _nop[1] == '=') return mi_int(_fl != _fr);
        if (_nop[0] == '*' && _nop[1] == '*') return mi_float(pow(_fl, _fr));
      }
      if (_vl.type == MI_FLOAT32 && _vr.type == MI_FLOAT32) {
        float _fl = _vl.as.f32, _fr = _vr.as.f32;
        if (_nop[0] == '+' && !_nop[1]) return mi_float32(_fl + _fr);
        if (_nop[0] == '-' && !_nop[1]) return mi_float32(_fl - _fr);
        if (_nop[0] == '*' && !_nop[1]) return mi_float32(_fl * _fr);
        if (_nop[0] == '/' && !_nop[1]) return mi_float32(_fl / _fr);
        if (_nop[0] == '<' && !_nop[1]) return mi_int(_fl < _fr);
        if (_nop[0] == '<' && _nop[1] == '=') return mi_int(_fl <= _fr);
        if (_nop[0] == '>' && !_nop[1]) return mi_int(_fl > _fr);
        if (_nop[0] == '>' && _nop[1] == '=') return mi_int(_fl >= _fr);
        if (_nop[0] == '=' && _nop[1] == '=') return mi_int(_fl == _fr);
        if (_nop[0] == '/' && _nop[1] == '=') return mi_int(_fl != _fr);
        if (_nop[0] == '*' && _nop[1] == '*') return mi_float32(powf(_fl, _fr));
      }
      return mi_binop(_nop, _vl, _vr);
    }

    case EXPR_THUNK: {
      MiVal r; r.type = MI_CLOSURE;
      r.as.closure.body = expr->as.thunk.body;
      r.as.closure.param = "_thunk_";
      r.as.closure.env = env;
      return r;
    }
  }
  mi_errorf(expr->loc, "eval: unknown expr type %d", expr->type);
}

// ── Built-ins ──
static int64_t mi_truthy(MiVal v) {
  switch (v.type) {
    case MI_INT:    return v.as.i != 0;
    case MI_SIZED_INT: return v.as.sized.is_big ? !mi_bn_is_zero(v.as.sized.big) : v.as.sized.i != 0;
    case MI_FLOAT:  return v.as.f != 0.0;
    case MI_FLOAT32: return v.as.f32 != 0.0f;
    case MI_STRING: return v.as.str.len != 0;
    case MI_RECORD:
      if (strcmp(v.as.rec.tag, "False") == 0 && v.as.rec.nfields == 0) return 0;
      if (strcmp(v.as.rec.tag, "Nil") == 0 && v.as.rec.nfields == 0) return 0;
      return 1;
    default: return 1;
  }
}
static MiVal mi_builtin_truthy(MiVal v, void *e) { (void)e; return mi_int(mi_truthy(v)); }
static MiVal mi_builtin_print(MiVal v, void *e) { (void)e; mi_print_val(v); return mi_int(0); }
static MiVal mi_builtin_println(MiVal v, void *e) { (void)e; mi_println_val(v); return mi_int(0); }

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
  struct mi_if_env2 *e2 = mi_alloc(sizeof(struct mi_if_env2));
  e2->cond = e->cond; e2->then_val = then_val;
  return mi_native_env(mi_builtin_if3, e2);
}
static MiVal mi_builtin_if(MiVal cond, void *env) {
  (void)env; struct mi_if_env1 *e = mi_alloc(sizeof(struct mi_if_env1));
  e->cond = cond; return mi_native_env(mi_builtin_if2, e);
}

// len
static MiVal mi_builtin_len(MiVal v, void *e) {
  (void)e;
  if (v.type == MI_STRING) return mi_int(v.as.str.len);
  if (v.type == MI_RECORD) {
    int64_t n = 0; MiVal cur = v;
    while (cur.type == MI_RECORD && strcmp(cur.as.rec.tag, "Cons") == 0) { n++; cur = cur.as.rec.fields[1]; }
    return mi_int(n);
  }
  return mi_int(0);
}

// charAt
struct mi_charAt_env { MiVal str; };
static MiVal mi_builtin_charAt2(MiVal idx, void *env) {
  struct mi_charAt_env *e = (struct mi_charAt_env *)env;
  int i = (int)idx.as.i;
  if (i < 0 || i >= e->str.as.str.len) return mi_nothing();
  return mi_just(mi_stringn(e->str.as.str.data + i, 1));
}
static MiVal mi_builtin_charAt(MiVal str, void *env) {
  (void)env; struct mi_charAt_env *e = mi_alloc(sizeof(struct mi_charAt_env));
  e->str = str; return mi_native_env(mi_builtin_charAt2, e);
}

// slice
struct mi_slice_env1 { MiVal val; };
struct mi_slice_env2 { MiVal val; int start; };
static MiVal mi_builtin_slice3(MiVal end_val, void *env) {
  struct mi_slice_env2 *e = (struct mi_slice_env2 *)env;
  int s = e->start;
  int end = (int)end_val.as.i;
  if (e->val.type == MI_STRING) {
    int n = e->val.as.str.len;
    if (s < 0) s = 0; if (end > n) end = n; if (s > end) s = end;
    return mi_stringn(e->val.as.str.data + s, end - s);
  }
  MiVal cur = e->val;
  for (int i = 0; i < s && cur.type == MI_RECORD && strcmp(cur.as.rec.tag, "Cons") == 0; i++) cur = cur.as.rec.fields[1];
  int count = end - s; if (count < 0) count = 0;
  MiVal result = mi_nil();
  for (int i = 0; i < count && cur.type == MI_RECORD && strcmp(cur.as.rec.tag, "Cons") == 0; i++) {
    result = mi_cons(cur.as.rec.fields[0], result); cur = cur.as.rec.fields[1];
  }
  MiVal rev = mi_nil();
  while (result.type == MI_RECORD && strcmp(result.as.rec.tag, "Cons") == 0) {
    rev = mi_cons(result.as.rec.fields[0], rev); result = result.as.rec.fields[1];
  }
  return rev;
}
static MiVal mi_builtin_slice2(MiVal start, void *env) {
  struct mi_slice_env1 *e1 = (struct mi_slice_env1 *)env;
  struct mi_slice_env2 *e2 = mi_alloc(sizeof(struct mi_slice_env2));
  e2->val = e1->val; e2->start = (int)start.as.i;
  return mi_native_env(mi_builtin_slice3, e2);
}
static MiVal mi_builtin_slice(MiVal val, void *env) {
  (void)env; struct mi_slice_env1 *e = mi_alloc(sizeof(struct mi_slice_env1));
  e->val = val; return mi_native_env(mi_builtin_slice2, e);
}

// indexOf
struct mi_indexOf_env { MiVal haystack; };
static MiVal mi_builtin_indexOf2(MiVal needle, void *env) {
  struct mi_indexOf_env *e = (struct mi_indexOf_env *)env;
  char *p = strstr(e->haystack.as.str.data, needle.as.str.data);
  return mi_int(p ? (int64_t)(p - e->haystack.as.str.data) : -1);
}
static MiVal mi_builtin_indexOf(MiVal haystack, void *env) {
  (void)env; struct mi_indexOf_env *e = mi_alloc(sizeof(struct mi_indexOf_env));
  e->haystack = haystack; return mi_native_env(mi_builtin_indexOf2, e);
}

// split
struct mi_split_env { MiVal str; };
static MiVal mi_builtin_split2(MiVal delim, void *env) {
  struct mi_split_env *e = (struct mi_split_env *)env;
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
    const char *found = strstr(p, delim.as.str.data);
    if (!found || found >= end) { found = end; }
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
static MiVal mi_builtin_split(MiVal str, void *env) {
  (void)env; struct mi_split_env *e = mi_alloc(sizeof(struct mi_split_env));
  e->str = str; return mi_native_env(mi_builtin_split2, e);
}

// trim
static MiVal mi_builtin_trim(MiVal str, void *env) {
  (void)env;
  const char *s = str.as.str.data; int n = str.as.str.len;
  int start = 0; while (start < n && (s[start]==' '||s[start]=='\t'||s[start]=='\n'||s[start]=='\r')) start++;
  int end = n; while (end > start && (s[end-1]==' '||s[end-1]=='\t'||s[end-1]=='\n'||s[end-1]=='\r')) end--;
  return mi_stringn(s + start, end - start);
}

// toUpper / toLower
static MiVal mi_builtin_toUpper(MiVal str, void *env) {
  (void)env; int n = str.as.str.len; char *buf = mi_alloc(n+1);
  for (int i = 0; i < n; i++) buf[i] = toupper((unsigned char)str.as.str.data[i]);
  buf[n] = '\0';
  MiVal r; r.type = MI_STRING; r.as.str.data = buf; r.as.str.len = n; return r;
}
static MiVal mi_builtin_toLower(MiVal str, void *env) {
  (void)env; int n = str.as.str.len; char *buf = mi_alloc(n+1);
  for (int i = 0; i < n; i++) buf[i] = tolower((unsigned char)str.as.str.data[i]);
  buf[n] = '\0';
  MiVal r; r.type = MI_STRING; r.as.str.data = buf; r.as.str.len = n; return r;
}

// replace
struct mi_replace_env1 { MiVal str; };
struct mi_replace_env2 { MiVal str; MiVal old; };
static MiVal mi_builtin_replace3(MiVal new_str, void *env) {
  struct mi_replace_env2 *e = (struct mi_replace_env2 *)env;
  if (e->old.as.str.len == 0) return e->str;
  int count = 0;
  const char *p = e->str.as.str.data;
  while ((p = strstr(p, e->old.as.str.data)) != NULL) { count++; p += e->old.as.str.len; }
  if (count == 0) return e->str;
  int new_len = e->str.as.str.len + count * (new_str.as.str.len - e->old.as.str.len);
  char *buf = mi_alloc(new_len + 1); int pos = 0;
  p = e->str.as.str.data;
  while (*p) {
    const char *found = strstr(p, e->old.as.str.data);
    if (!found) { int rem = e->str.as.str.len - (int)(p - e->str.as.str.data); memcpy(buf+pos, p, rem); pos += rem; break; }
    int seg = (int)(found - p); memcpy(buf+pos, p, seg); pos += seg;
    memcpy(buf+pos, new_str.as.str.data, new_str.as.str.len); pos += new_str.as.str.len;
    p = found + e->old.as.str.len;
  }
  buf[new_len] = '\0';
  MiVal r; r.type = MI_STRING; r.as.str.data = buf; r.as.str.len = new_len; return r;
}
static MiVal mi_builtin_replace2(MiVal old, void *env) {
  struct mi_replace_env1 *e1 = (struct mi_replace_env1 *)env;
  struct mi_replace_env2 *e2 = mi_alloc(sizeof(struct mi_replace_env2));
  e2->str = e1->str; e2->old = old;
  return mi_native_env(mi_builtin_replace3, e2);
}
static MiVal mi_builtin_replace(MiVal str, void *env) {
  (void)env; struct mi_replace_env1 *e = mi_alloc(sizeof(struct mi_replace_env1));
  e->str = str; return mi_native_env(mi_builtin_replace2, e);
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
    case MI_FLOAT32: mi_fmt_double(tmp, sizeof(tmp), (double)v.as.f32); mi_buf_append(buf,len,cap,tmp); break;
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
      } else {
        if (v.as.rec.tag[0]) { mi_buf_append(buf,len,cap,v.as.rec.tag); mi_buf_append(buf,len,cap," {"); }
        else mi_buf_append(buf,len,cap,"{");
        for (int i = 0; i < v.as.rec.nfields; i++) {
          if (i > 0) mi_buf_append(buf,len,cap,", ");
          if (v.as.rec.names) { mi_buf_append(buf,len,cap,v.as.rec.names[i]); mi_buf_append(buf,len,cap," = "); }
          mi_format_val_buf(v.as.rec.fields[i], buf, len, cap);
        }
        mi_buf_append(buf,len,cap,"}");
      }
      break;
    case MI_CLOSURE: mi_buf_append(buf,len,cap,"<closure>"); break;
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
  MiVal result = mi_string(buf);
  free(buf);
  return result;
}

// toInt
static MiVal mi_builtin_toInt(MiVal v, void *env) {
  (void)env;
  if (v.type == MI_INT) return mi_just(v);
  if (v.type == MI_SIZED_INT) { if (v.as.sized.is_big) return mi_just(mi_int(mi_bn_to_i64(v.as.sized.big))); return mi_just(mi_int(v.as.sized.i)); }
  if (v.type == MI_FLOAT) return mi_just(mi_int((int64_t)v.as.f));
  if (v.type == MI_FLOAT32) return mi_just(mi_int((int64_t)v.as.f32));
  if (v.type == MI_STRING) {
    char *end; long long n = strtoll(v.as.str.data, &end, 10);
    if (end != v.as.str.data && *end == '\0') return mi_just(mi_int(n));
    return mi_nothing();
  }
  return mi_nothing();
}

// toFloat
static MiVal mi_builtin_toFloat(MiVal v, void *env) {
  (void)env;
  if (v.type == MI_FLOAT) return mi_just(v);
  if (v.type == MI_FLOAT32) return mi_just(mi_float((double)v.as.f32));
  if (v.type == MI_INT) return mi_just(mi_float((double)v.as.i));
  if (v.type == MI_STRING) {
    char *end; double n = strtod(v.as.str.data, &end);
    if (end != v.as.str.data && *end == '\0') return mi_just(mi_float(n));
    return mi_nothing();
  }
  return mi_nothing();
}

// float / round / floor / ceil
static MiVal mi_builtin_float(MiVal v, void *env) {
  (void)env;
  if (v.type == MI_FLOAT) return v;
  if (v.type == MI_FLOAT32) return mi_float((double)v.as.f32);
  if (v.type == MI_SIZED_INT) return mi_float(v.as.sized.is_big ? mi_bn_to_double(v.as.sized.big) : (double)v.as.sized.i);
  return mi_float((double)v.as.i);
}
static MiVal mi_builtin_round(MiVal v, void *env) {
  (void)env;
  if (v.type == MI_INT || v.type == MI_SIZED_INT) return v;
  double d = v.as.f; return mi_int((int64_t)(d < 0 ? d - 0.5 : d + 0.5));
}
static MiVal mi_builtin_floor(MiVal v, void *env) {
  (void)env;
  if (v.type == MI_INT || v.type == MI_SIZED_INT) return v;
  double d = v.as.f; return mi_int((int64_t)(d >= 0 ? d : d - 1));
}
static MiVal mi_builtin_ceil(MiVal v, void *env) {
  (void)env;
  if (v.type == MI_INT || v.type == MI_SIZED_INT) return v;
  double d = v.as.f; int64_t i = (int64_t)d; return mi_int(d > (double)i ? i + 1 : i);
}

// ── Sized integer runtime builtins ──
struct mi_sized_env { int width; };
static MiVal mi_builtin_sized_int2(MiVal val, void *env) {
  struct mi_sized_env *e = (struct mi_sized_env *)env;
  int64_t v = (val.type == MI_SIZED_INT) ? (val.as.sized.is_big ? mi_bn_to_i64(val.as.sized.big) : val.as.sized.i) : val.as.i;
  return mi_sized_int(v, e->width, 1);
}
static MiVal mi_builtin_sized_int(MiVal width, void *env) {
  (void)env; struct mi_sized_env *e = mi_alloc(sizeof(struct mi_sized_env));
  e->width = (int)width.as.i; return mi_native_env(mi_builtin_sized_int2, e);
}
static MiVal mi_builtin_sized_uint2(MiVal val, void *env) {
  struct mi_sized_env *e = (struct mi_sized_env *)env;
  int64_t v = (val.type == MI_SIZED_INT) ? (val.as.sized.is_big ? mi_bn_to_i64(val.as.sized.big) : val.as.sized.i) : val.as.i;
  return mi_sized_int(v, e->width, 0);
}
static MiVal mi_builtin_sized_uint(MiVal width, void *env) {
  (void)env; struct mi_sized_env *e = mi_alloc(sizeof(struct mi_sized_env));
  e->width = (int)width.as.i; return mi_native_env(mi_builtin_sized_uint2, e);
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
struct mi_getField_env { MiVal rec; };
static MiVal mi_builtin_getField2(MiVal name, void *env) {
  struct mi_getField_env *e = (struct mi_getField_env *)env;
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
  struct mi_getField_env *e = mi_alloc(sizeof(struct mi_getField_env));
  e->rec = rec; return mi_native_env(mi_builtin_getField2, e);
}
struct mi_setField_env { MiVal rec; };
struct mi_setField_env2 { MiVal rec; const char *name; };
static MiVal mi_builtin_setField3(MiVal val, void *env) {
  struct mi_setField_env2 *e = (struct mi_setField_env2 *)env;
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = e->rec.as.rec.tag;
  int n = e->rec.as.rec.nfields;
  int found = 0;
  for (int i = 0; i < n; i++) if (strcmp(e->rec.as.rec.names[i], e->name) == 0) found = 1;
  int nn = found ? n : n + 1;
  r.as.rec.nfields = nn;
  r.as.rec.names = mi_alloc(sizeof(const char*) * nn);
  r.as.rec.fields = mi_alloc(sizeof(MiVal) * nn);
  for (int i = 0; i < n; i++) {
    r.as.rec.names[i] = e->rec.as.rec.names[i];
    r.as.rec.fields[i] = (strcmp(e->rec.as.rec.names[i], e->name) == 0) ? val : e->rec.as.rec.fields[i];
  }
  if (!found) { r.as.rec.names[n] = e->name; r.as.rec.fields[n] = val; }
  return r;
}
static MiVal mi_builtin_setField2(MiVal name, void *env) {
  struct mi_setField_env *e = (struct mi_setField_env *)env;
  if (name.type != MI_STRING) return e->rec;
  struct mi_setField_env2 *e2 = mi_alloc(sizeof(struct mi_setField_env2));
  e2->rec = e->rec; e2->name = name.as.str.data;
  return mi_native_env(mi_builtin_setField3, e2);
}
static MiVal mi_builtin_setField(MiVal rec, void *env) {
  (void)env; rec = mi_force(rec, NULL);
  if (rec.type != MI_RECORD) return rec;
  struct mi_setField_env *e = mi_alloc(sizeof(struct mi_setField_env));
  e->rec = rec; return mi_native_env(mi_builtin_setField2, e);
}

// ── gc_manage builtin: wraps pointer + native free → MI_MANAGED ──
static MiVal mi_builtin_gc_manage2(MiVal free_fn, void *env) {
  MiVal ptr_val = *(MiVal*)env;
  MiGcManaged *m = (MiGcManaged*)mi_safe_malloc(sizeof(MiGcManaged));
  m->ptr = mi_maybe_ptr(ptr_val); m->c_finalizer = NULL; m->native_fn = free_fn;
  m->gc_mark = 0; m->gc_next = mi_gc_managed_list; mi_gc_managed_list = m;
  MiVal r; r.type = MI_MANAGED; r.as.ptr = m; return r;
}
static MiVal mi_builtin_gc_manage(MiVal ptr, void *env) {
  (void)env; MiVal *stored = mi_alloc(sizeof(MiVal)); *stored = ptr;
  return mi_native_env(mi_builtin_gc_manage2, stored);
}

// ── World / IO ──
static MiVal mi_ok(MiVal v) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = "Ok";
  r.as.rec.nfields = 1;
  r.as.rec.names = mi_alloc(sizeof(const char*)); r.as.rec.names[0] = "value";
  r.as.rec.fields = mi_alloc(sizeof(MiVal)); r.as.rec.fields[0] = v;
  return r;
}
static MiVal mi_err(const char *msg) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = "Err";
  r.as.rec.nfields = 1;
  r.as.rec.names = mi_alloc(sizeof(const char*)); r.as.rec.names[0] = "msg";
  r.as.rec.fields = mi_alloc(sizeof(MiVal)); r.as.rec.fields[0] = mi_string(msg);
  return r;
}
static MiVal mi_none(void) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = "None";
  r.as.rec.nfields = 0; r.as.rec.names = NULL; r.as.rec.fields = NULL;
  return r;
}

static MiVal mi_world_readFile(MiVal path, void *env) {
  (void)env;
  FILE *f = fopen(path.as.str.data, "r");
  if (!f) {
    char buf[512]; snprintf(buf, sizeof(buf), "Cannot open file: %s", path.as.str.data);
    return mi_err(buf);
  }
  fseek(f, 0, SEEK_END); long len = ftell(f); fseek(f, 0, SEEK_SET);
  char *contents = mi_alloc(len + 1);
  long nread = fread(contents, 1, len, f); contents[nread] = '\0'; fclose(f);
  return mi_ok(mi_stringn(contents, (int)nread));
}

struct mi_wf_env { MiVal path; };
static MiVal mi_world_writeFile2(MiVal contents, void *env) {
  struct mi_wf_env *e = (struct mi_wf_env *)env;
  FILE *f = fopen(e->path.as.str.data, "w");
  if (!f) {
    char buf[512]; snprintf(buf, sizeof(buf), "Cannot write file: %s", e->path.as.str.data);
    return mi_err(buf);
  }
  fwrite(contents.as.str.data, 1, contents.as.str.len, f); fclose(f);
  return mi_ok(mi_int(0));
}
static MiVal mi_world_writeFile(MiVal path, void *env) {
  (void)env; struct mi_wf_env *e = mi_alloc(sizeof(struct mi_wf_env));
  e->path = path; return mi_native_env(mi_world_writeFile2, e);
}

static MiVal mi_world_appendFile2(MiVal contents, void *env) {
  struct mi_wf_env *e = (struct mi_wf_env *)env;
  FILE *f = fopen(e->path.as.str.data, "a");
  if (!f) {
    char buf[512]; snprintf(buf, sizeof(buf), "Cannot append file: %s", e->path.as.str.data);
    return mi_err(buf);
  }
  fwrite(contents.as.str.data, 1, contents.as.str.len, f); fclose(f);
  return mi_ok(mi_int(0));
}
static MiVal mi_world_appendFile(MiVal path, void *env) {
  (void)env; struct mi_wf_env *e = mi_alloc(sizeof(struct mi_wf_env));
  e->path = path; return mi_native_env(mi_world_appendFile2, e);
}

static MiVal mi_world_exists(MiVal path, void *env) {
  (void)env; FILE *f = fopen(path.as.str.data, "r");
  if (f) { fclose(f); return mi_int(1); }
  return mi_int(0);
}

static MiVal mi_world_remove(MiVal path, void *env) {
  (void)env;
  if (remove(path.as.str.data) == 0) return mi_ok(mi_int(0));
  char buf[512]; snprintf(buf, sizeof(buf), "Cannot remove: %s", path.as.str.data);
  return mi_err(buf);
}

static MiVal mi_world_readLine(MiVal prompt, void *env) {
  (void)env;
  if (prompt.type == MI_STRING && prompt.as.str.len > 0) {
    printf("%.*s", prompt.as.str.len, prompt.as.str.data); fflush(stdout);
  }
  char buf[4096];
  if (fgets(buf, sizeof(buf), stdin)) {
    size_t len = strlen(buf);
    if (len > 0 && buf[len-1] == '\n') buf[len-1] = '\0';
    return mi_string(buf);
  }
  return mi_string("");
}

static MiVal mi_world_getEnv(MiVal name, void *env) {
  (void)env;
  const char *val = getenv(name.as.str.data);
  if (val) return mi_ok(mi_string(val));
  return mi_none();
}

struct mi_exec_env { MiVal cmd; };
static MiVal mi_world_exec2(MiVal args, void *env) {
  struct mi_exec_env *e = (struct mi_exec_env *)env;
  char cmdline[8192];
  int pos = snprintf(cmdline, sizeof(cmdline), "%s", e->cmd.as.str.data);
  MiVal cur = args;
  while (cur.type == MI_RECORD && strcmp(cur.as.rec.tag, "Cons") == 0 && pos < (int)sizeof(cmdline)-1) {
    MiVal a = cur.as.rec.fields[0];
    pos += snprintf(cmdline + pos, sizeof(cmdline) - pos, " %s", a.as.str.data);
    cur = cur.as.rec.fields[1];
  }
  FILE *p = popen(cmdline, "r");
  if (!p) return mi_err("Failed to execute command");
  char *output = mi_alloc(65536); size_t total = 0; size_t n;
  while ((n = fread(output + total, 1, 65536 - total - 1, p)) > 0) total += n;
  output[total] = '\0';
  int status = pclose(p);
  if (status != 0) {
    char buf[512]; snprintf(buf, sizeof(buf), "Command exited with status %d", status);
    return mi_err(buf);
  }
  return mi_ok(mi_stringn(output, (int)total));
}
static MiVal mi_world_exec(MiVal cmd, void *env) {
  (void)env; struct mi_exec_env *e = mi_alloc(sizeof(struct mi_exec_env));
  e->cmd = cmd; return mi_native_env(mi_world_exec2, e);
}

static MiVal mi_world_exit(MiVal code, void *env) {
  (void)env; exit((int)code.as.i);
  return mi_int(0);
}

static MiVal mi_make_record(const char *tag, int n, const char **names, MiVal *fields) {
  MiVal r; r.type = MI_RECORD; r.as.rec.tag = tag;
  r.as.rec.nfields = n; r.as.rec.names = names; r.as.rec.fields = fields;
  return r;
}

static MiVal mi_build_world(int argc, char **argv) {
  MiVal argvList = mi_nil();
  for (int i = argc - 1; i >= 0; i--) argvList = mi_cons(mi_string(argv[i]), argvList);

  const int io_n = 3;
  const char **io_names = mi_alloc(io_n * sizeof(const char*));
  MiVal *io_fields = mi_alloc(io_n * sizeof(MiVal));
  io_names[0] = "println";  io_fields[0] = mi_native(mi_builtin_println);
  io_names[1] = "print";    io_fields[1] = mi_native(mi_builtin_print);
  io_names[2] = "readLine"; io_fields[2] = mi_native(mi_world_readLine);
  MiVal io_rec = mi_make_record("_io_", io_n, io_names, io_fields);

  const int fsr_n = 2;
  const char **fsr_names = mi_alloc(fsr_n * sizeof(const char*));
  MiVal *fsr_fields = mi_alloc(fsr_n * sizeof(MiVal));
  fsr_names[0] = "file";   fsr_fields[0] = mi_native(mi_world_readFile);
  fsr_names[1] = "exists"; fsr_fields[1] = mi_native(mi_world_exists);
  MiVal fsr_rec = mi_make_record("_fs_read_", fsr_n, fsr_names, fsr_fields);

  const int fsw_n = 3;
  const char **fsw_names = mi_alloc(fsw_n * sizeof(const char*));
  MiVal *fsw_fields = mi_alloc(fsw_n * sizeof(MiVal));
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

  const int proc_n = 2;
  const char **proc_names = mi_alloc(proc_n * sizeof(const char*));
  MiVal *proc_fields = mi_alloc(proc_n * sizeof(MiVal));
  proc_names[0] = "exec"; proc_fields[0] = mi_native(mi_world_exec);
  proc_names[1] = "exit"; proc_fields[1] = mi_native(mi_world_exit);
  MiVal proc_rec = mi_make_record("_process_", proc_n, proc_names, proc_fields);

  const int world_n = 5;
  const char **world_names = mi_alloc(world_n * sizeof(const char*));
  MiVal *world_fields = mi_alloc(world_n * sizeof(MiVal));
  world_names[0] = "argv";    world_fields[0] = argvList;
  world_names[1] = "getEnv";  world_fields[1] = mi_native(mi_world_getEnv);
  world_names[2] = "io";      world_fields[2] = io_rec;
  world_names[3] = "fs";      world_fields[3] = fs_rec;
  world_names[4] = "process"; world_fields[4] = proc_rec;
  return mi_make_record("_world_", world_n, world_names, world_fields);
}

