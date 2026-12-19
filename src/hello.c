#include <stddef.h>

int vec_add(float *a, float *b, float *out, int n) {
  for (int i = 0; i < n; i++) {
    out[i] = a[i] + b[i];
  }

  return 0;
}
