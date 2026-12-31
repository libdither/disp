#include <algorithm>
#include <bit>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <vector>

namespace {

struct BigInt {
    std::vector<uint32_t> d;
    bool neg = false;

    void norm() {
        while (!d.empty() && d.back() == 0u) {
            d.pop_back();
        }
        if (d.empty()) {
            neg = false;
        }
    }

    void set_u32(uint32_t v) {
        d.clear();
        neg = false;
        if (v != 0u) {
            d.push_back(v);
        }
    }

    static int cmp_mag(const BigInt &a, const BigInt &b) {
        if (a.d.size() != b.d.size()) {
            return (a.d.size() < b.d.size()) ? -1 : 1;
        }
        for (size_t i = a.d.size(); i > 0; i--) {
            uint32_t av = a.d[i - 1];
            uint32_t bv = b.d[i - 1];
            if (av != bv) {
                return (av < bv) ? -1 : 1;
            }
        }
        return 0;
    }

    void add_mag(const BigInt &b) {
        size_t max_len = std::max(d.size(), b.d.size());
        if (d.size() < max_len) {
            d.resize(max_len, 0u);
        }
        uint64_t carry = 0;
        for (size_t i = 0; i < max_len; i++) {
            uint64_t av = d[i];
            uint64_t bv = (i < b.d.size()) ? b.d[i] : 0ULL;
            uint64_t sum = av + bv + carry;
            d[i] = static_cast<uint32_t>(sum);
            carry = sum >> 32;
        }
        if (carry) {
            d.push_back(static_cast<uint32_t>(carry));
        }
    }

    void sub_mag(const BigInt &b) {
        uint64_t borrow = 0;
        for (size_t i = 0; i < d.size(); i++) {
            uint64_t av = d[i];
            uint64_t bv = (i < b.d.size()) ? b.d[i] : 0ULL;
            uint64_t sub = bv + borrow;
            if (av >= sub) {
                d[i] = static_cast<uint32_t>(av - sub);
                borrow = 0;
            } else {
                d[i] = static_cast<uint32_t>((1ULL << 32) + av - sub);
                borrow = 1;
            }
        }
        norm();
    }

    void sub_mag_rev(const BigInt &b) {
        size_t old_len = d.size();
        d.resize(b.d.size(), 0u);
        uint64_t borrow = 0;
        for (size_t i = 0; i < b.d.size(); i++) {
            uint64_t bv = b.d[i];
            uint64_t av = (i < old_len) ? d[i] : 0ULL;
            uint64_t sub = av + borrow;
            if (bv >= sub) {
                d[i] = static_cast<uint32_t>(bv - sub);
                borrow = 0;
            } else {
                d[i] = static_cast<uint32_t>((1ULL << 32) + bv - sub);
                borrow = 1;
            }
        }
        norm();
    }

    void mul_u32_in_place(uint32_t m) {
        if (d.empty() || m == 0u) {
            d.clear();
            neg = false;
            return;
        }
        uint64_t carry = 0;
        uint64_t mm = m;
        for (uint32_t &limb : d) {
            uint64_t prod = static_cast<uint64_t>(limb) * mm + carry;
            limb = static_cast<uint32_t>(prod);
            carry = prod >> 32;
        }
        if (carry) {
            d.push_back(static_cast<uint32_t>(carry));
        }
    }

    static void mul_u32_to(BigInt &dst, const BigInt &src, uint32_t m) {
        if (src.d.empty() || m == 0u) {
            dst.d.clear();
            dst.neg = false;
            return;
        }
        dst.d.resize(src.d.size());
        uint64_t carry = 0;
        uint64_t mm = m;
        for (size_t i = 0; i < src.d.size(); i++) {
            uint64_t prod = static_cast<uint64_t>(src.d[i]) * mm + carry;
            dst.d[i] = static_cast<uint32_t>(prod);
            carry = prod >> 32;
        }
        if (carry) {
            dst.d.push_back(static_cast<uint32_t>(carry));
        }
        dst.neg = false;
    }

    void add_signed_pos(const BigInt &pos) {
        if (pos.d.empty()) return;
        if (!neg) {
            add_mag(pos);
            return;
        }
        int c = cmp_mag(*this, pos);
        if (c <= 0) {
            sub_mag_rev(pos);
            neg = false;
        } else {
            sub_mag(pos);
        }
    }

    void sub_signed_pos(const BigInt &pos) {
        if (pos.d.empty()) return;
        if (neg) {
            add_mag(pos);
            return;
        }
        int c = cmp_mag(*this, pos);
        if (c >= 0) {
            sub_mag(pos);
            neg = false;
        } else {
            sub_mag_rev(pos);
            neg = !d.empty();
        }
    }
};

uint32_t divrem_small(BigInt &rem, const BigInt &den, BigInt &prod) {
    if (BigInt::cmp_mag(rem, den) < 0) {
        return 0u;
    }
    if (den.d.size() == 1) {
        uint64_t dv = den.d[0];
        uint64_t av = static_cast<uint64_t>(rem.d[0]) +
                      ((rem.d.size() > 1) ? (static_cast<uint64_t>(rem.d[1]) << 32) : 0ULL);
        uint32_t q = static_cast<uint32_t>(av / dv);
        rem.set_u32(static_cast<uint32_t>(av % dv));
        return q;
    }

    size_t bn = den.d.size();
    size_t an = rem.d.size();
    int sh = std::countl_zero(den.d[bn - 1]);
    uint64_t b_hi = (static_cast<uint64_t>(den.d[bn - 1]) << 32) | static_cast<uint64_t>(den.d[bn - 2]);
    uint64_t b_norm = (sh == 0) ? static_cast<uint64_t>(den.d[bn - 1]) : ((b_hi << sh) >> 32);

    uint32_t a2 = (an > bn) ? rem.d[bn] : 0u;
    uint32_t a1 = rem.d[bn - 1];
    uint32_t a0 = rem.d[bn - 2];
    uint64_t a_norm = (static_cast<uint64_t>(a2) << 32) | static_cast<uint64_t>(a1);
    if (sh > 0) {
        a_norm = (a_norm << sh) | (static_cast<uint64_t>(a0) >> (32 - sh));
    }

    uint64_t q64 = a_norm / b_norm;
    uint32_t q = (q64 > 0xFFFFFFFFULL) ? 0xFFFFFFFFu : static_cast<uint32_t>(q64);

    BigInt::mul_u32_to(prod, den, q);
    while (BigInt::cmp_mag(rem, prod) < 0) {
        q--;
        prod.sub_mag(den);
    }
    rem.sub_mag(prod);
    while (BigInt::cmp_mag(rem, den) >= 0) {
        q++;
        rem.sub_mag(den);
    }
    return q;
}

} // namespace

int main(int argc, char **argv) {
    int n = (argc > 1) ? std::atoi(argv[1]) : 30;
    if (n < 0) {
        return 1;
    }

    BigInt acc, den, num, tmp, prod;
    acc.set_u32(0u);
    den.set_u32(1u);
    num.set_u32(1u);

    char line[11];
    int col = 0;
    int emitted = 0;
    uint32_t k = 0;

    while (emitted < n) {
        k++;
        uint32_t k2 = k * 2u + 1u;

        BigInt::mul_u32_to(tmp, num, 2u);
        acc.add_signed_pos(tmp);
        acc.mul_u32_in_place(k2);
        den.mul_u32_in_place(k2);
        num.mul_u32_in_place(k);

        if (acc.neg || BigInt::cmp_mag(num, acc) > 0) {
            continue;
        }

        BigInt::mul_u32_to(tmp, num, 3u);
        tmp.add_mag(acc);

        uint32_t d3 = divrem_small(tmp, den, prod);

        tmp.add_mag(num);
        if (BigInt::cmp_mag(tmp, den) >= 0) {
            continue;
        }

        line[col++] = static_cast<char>('0' + d3);
        emitted++;
        if (col == 10) {
            line[10] = '\0';
            std::printf("%s\t:%d\n", line, emitted);
            col = 0;
        }

        if (d3 > 0u) {
            BigInt::mul_u32_to(prod, den, d3);
            acc.sub_signed_pos(prod);
        }
        acc.mul_u32_in_place(10u);
        num.mul_u32_in_place(10u);
    }

    if (col > 0) {
        while (col < 10) {
            line[col++] = ' ';
        }
        line[10] = '\0';
        std::printf("%s\t:%d\n", line, emitted);
    }
    return 0;
}
