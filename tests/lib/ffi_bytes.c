#include <stdlib.h>
#include <string.h>
#include "ffi_bytes.h"

static const unsigned char blob[] = { 'a', 0, 'b', 0xff, 0 };

/* which 0: 4 bytes with a NUL inside; 1: NULL */
const unsigned char *fb_blob(int which, size_t *outlen) {
  if (which != 0) { *outlen = 0; return NULL; }
  *outlen = 4;
  return blob;
}

/* s (n bytes, may contain NULs) repeated, in a malloc'd buffer */
char *fb_repeat(const char *s, int n, int times, int *outlen) {
  char *out = malloc((size_t)(n * times) + 1);
  for (int i = 0; i < times; i++) memcpy(out + i * n, s, (size_t)n);
  *outlen = n * times;
  return out;
}

const char *fb_name(int i) { return i == 1 ? "one" : NULL; }

const char *fb_with_extra(int n, size_t *outlen, int *extra) {
  *outlen = (size_t)n;
  *extra = n * 10;
  return "0123456789";
}
