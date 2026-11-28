// Counts allocations and frees of managed objects; at exit, reports how many
// were freed (each must be freed exactly once).
#include "gc_count_ffi.h"
#include <stdio.h>
#include <stdlib.h>

static long allocated = 0, freed = 0;

static void report(void) {
  printf("allocated %ld, freed %ld\n", allocated, freed);
  fflush(stdout);
}

GcCountObj* gc_count_alloc(long val) {
  if (allocated == 0) atexit(report);
  GcCountObj* obj = (GcCountObj*)malloc(sizeof(GcCountObj));
  obj->value = val;
  allocated++;
  return obj;
}

void gc_count_free(GcCountObj* obj) {
  obj->value = -1;   // a use after free reads -1 (until the memory is reused)
  free(obj);
  freed++;
}

long gc_count_read(GcCountObj* obj) { return obj->value; }

long gc_count_live(void) { return allocated - freed; }
