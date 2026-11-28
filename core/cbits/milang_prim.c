/* libc-backed pieces of the milang primitive semantics, used by the
 * compiler's evaluator (Core.Prim) so it formats and parses floats exactly
 * as the C runtime does. */
#include <stdio.h>
#include <stdlib.h>

/* %g, as mi_fmt_double uses for finite values */
int milang_fmt_g(double d, char *out, int n) { return snprintf(out, n, "%g", d); }

/* %p, as the runtime prints pointers */
int milang_fmt_ptr(void *p, char *out, int n) { return snprintf(out, n, "%p", p); }

/* strtod on a NUL-terminated copy; returns the number of bytes consumed */
int milang_strtod(const char *s, double *out) {
  char *end;
  *out = strtod(s, &end);
  return (int)(end - s);
}
