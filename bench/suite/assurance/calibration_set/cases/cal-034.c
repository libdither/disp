#include <stddef.h>
#include <stdint.h>
int64_t prefix_last(const int64_t *a, size_t n) {
    int64_t acc = 0;
    for (size_t i = 0; i <= n - 1; i++) acc += a[i];
    return acc;
}
