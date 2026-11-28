#ifndef GC_COUNT_FFI_H
#define GC_COUNT_FFI_H

typedef struct { long value; } GcCountObj;

GcCountObj* gc_count_alloc(long val);
void gc_count_free(GcCountObj* obj);
long gc_count_read(GcCountObj* obj);
long gc_count_live(void);

#endif
