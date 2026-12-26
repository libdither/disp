#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
    uint32_t *d;
    size_t len;
    size_t cap;
    int neg;
} BigInt;

static void bn_init(BigInt *a) {
    a->d = NULL;
    a->len = 0;
    a->cap = 0;
    a->neg = 0;
}

static void bn_free(BigInt *a) {
    free(a->d);
    a->d = NULL;
    a->len = 0;
    a->cap = 0;
    a->neg = 0;
}

static int bn_reserve(BigInt *a, size_t need) {
    if (need <= a->cap) {
        return 1;
    }
    size_t new_cap = (a->cap == 0) ? 16 : a->cap;
    while (new_cap < need) {
        new_cap *= 2;
    }
    uint32_t *p = (uint32_t *)realloc(a->d, new_cap * sizeof(uint32_t));
    if (!p) {
        return 0;
    }
    a->d = p;
    a->cap = new_cap;
    return 1;
}

static inline void bn_norm(BigInt *a) {
    while (a->len > 0 && a->d[a->len - 1] == 0u) {
        a->len--;
    }
    if (a->len == 0) {
        a->neg = 0;
    }
}

static int bn_set_u32(BigInt *a, uint32_t v) {
    if (v == 0u) {
        a->len = 0;
        a->neg = 0;
        return 1;
    }
    if (!bn_reserve(a, 1)) {
        return 0;
    }
    a->d[0] = v;
    a->len = 1;
    a->neg = 0;
    return 1;
}

static int bn_cmp_mag(const BigInt *a, const BigInt *b) {
    if (a->len != b->len) {
        return (a->len < b->len) ? -1 : 1;
    }
    for (size_t i = a->len; i > 0; i--) {
        uint32_t av = a->d[i - 1];
        uint32_t bv = b->d[i - 1];
        if (av != bv) {
            return (av < bv) ? -1 : 1;
        }
    }
    return 0;
}

static int bn_add_mag(BigInt *dst, const BigInt *b) {
    size_t max_len = (dst->len > b->len) ? dst->len : b->len;
    if (!bn_reserve(dst, max_len + 1)) {
        return 0;
    }
    uint64_t carry = 0;
    for (size_t i = 0; i < max_len; i++) {
        uint64_t av = (i < dst->len) ? (uint64_t)dst->d[i] : 0ULL;
        uint64_t bv = (i < b->len) ? (uint64_t)b->d[i] : 0ULL;
        uint64_t sum = av + bv + carry;
        dst->d[i] = (uint32_t)sum;
        carry = sum >> 32;
    }
    dst->len = max_len;
    if (carry) {
        dst->d[dst->len++] = (uint32_t)carry;
    }
    return 1;
}

static void bn_sub_mag(BigInt *dst, const BigInt *b) {
    uint64_t borrow = 0;
    for (size_t i = 0; i < dst->len; i++) {
        uint64_t av = (uint64_t)dst->d[i];
        uint64_t bv = (i < b->len) ? (uint64_t)b->d[i] : 0ULL;
        uint64_t sub = bv + borrow;
        if (av >= sub) {
            dst->d[i] = (uint32_t)(av - sub);
            borrow = 0;
        } else {
            dst->d[i] = (uint32_t)((1ULL << 32) + av - sub);
            borrow = 1;
        }
    }
    bn_norm(dst);
}

static int bn_sub_mag_rev(BigInt *dst, const BigInt *b) {
    if (!bn_reserve(dst, b->len)) {
        return 0;
    }
    uint64_t borrow = 0;
    for (size_t i = 0; i < b->len; i++) {
        uint64_t bv = (uint64_t)b->d[i];
        uint64_t av = (i < dst->len) ? (uint64_t)dst->d[i] : 0ULL;
        uint64_t sub = av + borrow;
        if (bv >= sub) {
            dst->d[i] = (uint32_t)(bv - sub);
            borrow = 0;
        } else {
            dst->d[i] = (uint32_t)((1ULL << 32) + bv - sub);
            borrow = 1;
        }
    }
    dst->len = b->len;
    bn_norm(dst);
    return 1;
}

static int bn_mul_u32_in_place(BigInt *a, uint32_t m) {
    if (a->len == 0 || m == 0u) {
        a->len = 0;
        a->neg = 0;
        return 1;
    }
    if (!bn_reserve(a, a->len + 1)) {
        return 0;
    }
    uint64_t carry = 0;
    uint64_t mm = (uint64_t)m;
    for (size_t i = 0; i < a->len; i++) {
        uint64_t prod = (uint64_t)a->d[i] * mm + carry;
        a->d[i] = (uint32_t)prod;
        carry = prod >> 32;
    }
    if (carry) {
        a->d[a->len++] = (uint32_t)carry;
    }
    return 1;
}

static int bn_mul_u32_to(BigInt *dst, const BigInt *src, uint32_t m) {
    if (src->len == 0 || m == 0u) {
        dst->len = 0;
        dst->neg = 0;
        return 1;
    }
    if (!bn_reserve(dst, src->len + 1)) {
        return 0;
    }
    uint64_t carry = 0;
    uint64_t mm = (uint64_t)m;
    for (size_t i = 0; i < src->len; i++) {
        uint64_t prod = (uint64_t)src->d[i] * mm + carry;
        dst->d[i] = (uint32_t)prod;
        carry = prod >> 32;
    }
    dst->len = src->len;
    if (carry) {
        dst->d[dst->len++] = (uint32_t)carry;
    }
    dst->neg = 0;
    return 1;
}

static int bn_add_signed_pos(BigInt *acc, const BigInt *pos) {
    if (pos->len == 0) {
        return 1;
    }
    if (!acc->neg) {
        return bn_add_mag(acc, pos);
    }
    int c = bn_cmp_mag(acc, pos);
    if (c <= 0) {
        if (!bn_sub_mag_rev(acc, pos)) {
            return 0;
        }
        acc->neg = 0;
    } else {
        bn_sub_mag(acc, pos);
    }
    return 1;
}

static int bn_sub_signed_pos(BigInt *acc, const BigInt *pos) {
    if (pos->len == 0) {
        return 1;
    }
    if (acc->neg) {
        return bn_add_mag(acc, pos);
    }
    int c = bn_cmp_mag(acc, pos);
    if (c >= 0) {
        bn_sub_mag(acc, pos);
        acc->neg = 0;
    } else {
        if (!bn_sub_mag_rev(acc, pos)) {
            return 0;
        }
        acc->neg = (acc->len > 0) ? 1 : 0;
    }
    return 1;
}

static int clz32(uint32_t x) {
    int n = 0;
    while ((x & 0x80000000u) == 0u) {
        x <<= 1;
        n++;
    }
    return n;
}

static int bn_divrem_small(BigInt *rem, const BigInt *den, BigInt *prod, uint32_t *q_out) {
    if (bn_cmp_mag(rem, den) < 0) {
        *q_out = 0u;
        return 1;
    }
    if (den->len == 1) {
        uint64_t dv = (uint64_t)den->d[0];
        uint64_t av = (uint64_t)rem->d[0] +
                      ((rem->len > 1) ? ((uint64_t)rem->d[1] << 32) : 0ULL);
        *q_out = (uint32_t)(av / dv);
        return bn_set_u32(rem, (uint32_t)(av % dv));
    }

    size_t bn = den->len;
    size_t an = rem->len;
    int sh = clz32(den->d[bn - 1]);
    uint64_t b_hi = ((uint64_t)den->d[bn - 1] << 32) | (uint64_t)den->d[bn - 2];
    uint64_t b_norm = (sh == 0) ? (uint64_t)den->d[bn - 1] : ((b_hi << sh) >> 32);

    uint32_t a2 = (an > bn) ? rem->d[bn] : 0u;
    uint32_t a1 = rem->d[bn - 1];
    uint32_t a0 = rem->d[bn - 2];
    uint64_t a_norm = ((uint64_t)a2 << 32) | (uint64_t)a1;
    if (sh > 0) {
        a_norm = (a_norm << sh) | ((uint64_t)a0 >> (32 - sh));
    }

    uint64_t q64 = a_norm / b_norm;
    uint32_t q = (q64 > 0xFFFFFFFFULL) ? 0xFFFFFFFFu : (uint32_t)q64;

    if (!bn_mul_u32_to(prod, den, q)) {
        return 0;
    }
    while (bn_cmp_mag(rem, prod) < 0) {
        q--;
        bn_sub_mag(prod, den);
    }
    bn_sub_mag(rem, prod);
    while (bn_cmp_mag(rem, den) >= 0) {
        q++;
        bn_sub_mag(rem, den);
    }

    *q_out = q;
    return 1;
}

int main(int argc, char **argv) {
    int n = (argc > 1) ? atoi(argv[1]) : 30;
    if (n < 0) {
        return 1;
    }

    BigInt acc, den, num, tmp, prod;
    bn_init(&acc);
    bn_init(&den);
    bn_init(&num);
    bn_init(&tmp);
    bn_init(&prod);

    if (!bn_set_u32(&acc, 0u) || !bn_set_u32(&den, 1u) || !bn_set_u32(&num, 1u)) {
        goto oom;
    }

    char line[11];
    int col = 0;
    int emitted = 0;
    uint32_t k = 0;

    while (emitted < n) {
        k++;
        uint32_t k2 = k * 2u + 1u;

        if (!bn_mul_u32_to(&tmp, &num, 2u)) goto oom;
        if (!bn_add_signed_pos(&acc, &tmp)) goto oom;
        if (!bn_mul_u32_in_place(&acc, k2)) goto oom;
        if (!bn_mul_u32_in_place(&den, k2)) goto oom;
        if (!bn_mul_u32_in_place(&num, k)) goto oom;

        if (acc.neg || bn_cmp_mag(&num, &acc) > 0) {
            continue;
        }

        if (!bn_mul_u32_to(&tmp, &num, 3u)) goto oom;
        if (!bn_add_mag(&tmp, &acc)) goto oom;

        uint32_t d3 = 0;
        if (!bn_divrem_small(&tmp, &den, &prod, &d3)) goto oom;

        if (!bn_add_mag(&tmp, &num)) goto oom;
        if (bn_cmp_mag(&tmp, &den) >= 0) {
            continue;
        }

        line[col++] = (char)('0' + d3);
        emitted++;
        if (col == 10) {
            line[10] = '\0';
            printf("%s\t:%d\n", line, emitted);
            col = 0;
        }

        if (d3 > 0u) {
            if (!bn_mul_u32_to(&prod, &den, d3)) goto oom;
            if (!bn_sub_signed_pos(&acc, &prod)) goto oom;
        }
        if (!bn_mul_u32_in_place(&acc, 10u)) goto oom;
        if (!bn_mul_u32_in_place(&num, 10u)) goto oom;
    }

    if (col > 0) {
        while (col < 10) {
            line[col++] = ' ';
        }
        line[10] = '\0';
        printf("%s\t:%d\n", line, emitted);
    }

    bn_free(&acc);
    bn_free(&den);
    bn_free(&num);
    bn_free(&tmp);
    bn_free(&prod);
    return 0;

oom:
    bn_free(&acc);
    bn_free(&den);
    bn_free(&num);
    bn_free(&tmp);
    bn_free(&prod);
    return 1;
}
