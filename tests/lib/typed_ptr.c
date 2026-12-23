#include <stdlib.h>
#include <string.h>
#include "typed_ptr.h"
struct Counter { long n; };
struct Label { char text[32]; };
Counter *counter_new(long start) { Counter *c = malloc(sizeof *c); c->n = start; return c; }
long counter_next(Counter *c) { return c->n++; }
void counter_free(Counter *c) { free(c); }
struct Label *label_new(const char *text) {
  struct Label *l = malloc(sizeof *l); strncpy(l->text, text, 31); l->text[31] = 0; return l;
}
const char *label_text(const struct Label *l) { return l->text; }
long is_null(void *p) { return p == NULL; }
long *int_buffer(long n) { long *b = calloc(n, sizeof *b); for (long i = 0; i < n; i++) b[i] = i; return b; }
long int_buffer_sum(long *b, long n) { long s = 0; for (long i = 0; i < n; i++) s += b[i]; return s; }
