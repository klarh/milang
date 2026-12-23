#ifndef TYPED_PTR_H
#define TYPED_PTR_H
/* two handle types, and functions taking either or any pointer */
typedef struct Counter Counter;
struct Label;

Counter *counter_new(long start);
long counter_next(Counter *c);
void counter_free(Counter *c);
struct Label *label_new(const char *text);
const char *label_text(const struct Label *l);
long is_null(void *p);
long *int_buffer(long n);
long int_buffer_sum(long *b, long n);
#endif
