#include <stddef.h>

int vec_add(float *a, float *b, float *out, int n) {
  size_t a_size = sizeof(a) / sizeof(a[0]);
  size_t b_size = sizeof(b) / sizeof(b[0]);
  size_t out_size = sizeof(out) / sizeof(out[0]);
  if (a_size != b_size || b_size != out_size) {
    return 1;
  }

  for (size_t i = 0; i < a_size; i++) {
    out[i] = a[i] + b[i];
  }

  return 0;
}
