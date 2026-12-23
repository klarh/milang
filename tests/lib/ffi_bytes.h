#include <stddef.h>
const unsigned char *fb_blob(int which, size_t *outlen);
char *fb_repeat(const char *s, int n, int times, int *outlen);
const char *fb_name(int i);
const char *fb_with_extra(int n, size_t *outlen, int *extra);
