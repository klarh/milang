// ── Interpreter FFI bridge ──
// Appended to the C runtime and a program's C function wrappers, compiled
// into a shared library that "milang run --interpret" loads.  The
// interpreter holds C values through MiVal* handles and builds, inspects
// and applies them with these functions.  The library's GC never runs, so
// handles stay valid for the whole run.

// Functions the interpreter looks up in the library
#if defined(_WIN32)
#define BR_EXPORT __declspec(dllexport)
#else
#define BR_EXPORT __attribute__((visibility("default")))
#endif

typedef MiVal *(*br_hs_call_t)(int64_t id, MiVal *arg);
static br_hs_call_t br_hs_call = NULL;

BR_EXPORT void br_init(br_hs_call_t call, void (*flush)(void)) {
  br_hs_call = call;
  mi_error_hook = flush;
}

static MiVal *br_box(MiVal v) { MiVal *p = (MiVal*)mi_alloc(sizeof(MiVal)); *p = v; return p; }
static const char *br_strdup(const char *s) {
  size_t n = strlen(s); char *p = (char*)mi_alloc(n + 1); memcpy(p, s, n + 1); return p;
}

// Construction
BR_EXPORT MiVal *br_int(int64_t i) { return br_box(mi_int(i)); }
BR_EXPORT MiVal *br_big(const char *dec) { return br_box(mi_sized_big(mi_bn_from_str(dec), 1)); }
BR_EXPORT MiVal *br_sized(uint64_t bits, int w, int s) { return br_box(mi_sized_wrap(bits, w, s)); }
BR_EXPORT MiVal *br_float(double d) { return br_box(mi_float(d)); }
BR_EXPORT MiVal *br_float32(float f) { return br_box(mi_float32(f)); }
BR_EXPORT MiVal *br_str(const char *s, int n) { return br_box(mi_stringn(s, n)); }
BR_EXPORT MiVal *br_ptr(void *p) { return br_box(mi_pointer(p)); }
BR_EXPORT MiVal *br_rec(const char *tag, int n) {
  MiVal r; r.type = MI_RECORD; r.as.rec.fixed_names = 0; r.as.rec.tag = br_strdup(tag); r.as.rec.nfields = n;
  r.as.rec.names = n ? (const char**)mi_alloc(n * sizeof(const char*)) : NULL;
  r.as.rec.fields = n ? (MiVal*)mi_alloc(n * sizeof(MiVal)) : NULL;
  return br_box(r);
}
BR_EXPORT void br_rec_set(MiVal *r, int i, const char *name, MiVal *v) {
  r->as.rec.names[i] = br_strdup(name); r->as.rec.fields[i] = *v;
}
// An interpreter function as a C closure
static MiVal br_callback_fn(MiVal arg, void *env) {
  MiVal *r = br_hs_call(*(int64_t*)env, br_box(arg));
  return *r;
}
BR_EXPORT MiVal *br_callback(int64_t id) {
  int64_t *env = (int64_t*)mi_alloc(sizeof(int64_t)); *env = id;
  return br_box(mi_native_env(br_callback_fn, env));
}

// Inspection (of forced values)
BR_EXPORT MiVal *br_force(MiVal *v) { return br_box(mi_force(*v, NULL)); }
BR_EXPORT int br_type(MiVal *v) { return (int)v->type; }
BR_EXPORT int64_t br_get_int(MiVal *v) { return v->as.i; }
BR_EXPORT double br_get_float(MiVal *v) { return v->as.f; }
BR_EXPORT float br_get_float32(MiVal *v) { return v->as.f32; }
BR_EXPORT const char *br_str_data(MiVal *v) { return v->as.str.data; }
BR_EXPORT int br_str_len(MiVal *v) { return v->as.str.len; }
BR_EXPORT const char *br_rec_tag(MiVal *v) { return v->as.rec.tag; }
BR_EXPORT int br_rec_n(MiVal *v) { return v->as.rec.nfields; }
BR_EXPORT const char *br_rec_name(MiVal *v, int i) { return v->as.rec.names[i]; }
BR_EXPORT MiVal *br_rec_field(MiVal *v, int i) { return br_box(v->as.rec.fields[i]); }
BR_EXPORT void *br_get_ptr(MiVal *v) { return v->as.ptr; }
BR_EXPORT void *br_raw_ptr(MiVal *v) { return mi_raw_ptr(*v); }
BR_EXPORT const char *br_ptr_ctype(MiVal *v) { const char *t = mi_ptr_ctype(*v); return t ? t : ""; }
BR_EXPORT int br_sized_width(MiVal *v) { return v->as.sized.width; }
BR_EXPORT int br_sized_signed(MiVal *v) { return v->as.sized.is_signed; }
BR_EXPORT int br_sized_isbig(MiVal *v) { return v->as.sized.is_big; }
BR_EXPORT int64_t br_sized_int(MiVal *v) { return v->as.sized.i; }
// Decimal text of a big sized int (malloc'd; the caller frees it)
BR_EXPORT char *br_big_str(MiVal *v) {
  int n = v->as.sized.big->len * 10 + 16;
  char *buf = (char*)malloc(n);
  mi_bn_tostr(v->as.sized.big, buf, n);
  return buf;
}

// Application: the result in weak head normal form.  C output is flushed
// so it interleaves correctly with the interpreter's.
BR_EXPORT MiVal *br_apply(MiVal *f, MiVal *x) {
  MiVal r = mi_force(mi_apply(*f, *x), NULL);
  fflush(stdout);
  return br_box(r);
}

BR_EXPORT MiVal *br_gc_manage(void) { return br_box(mi_native(mi_builtin_gc_manage)); }

// At the end of a run (the interpreter calls this before exiting normally)
BR_EXPORT void br_finalize_all(void) { mi_finalize_all(); fflush(stdout); }
