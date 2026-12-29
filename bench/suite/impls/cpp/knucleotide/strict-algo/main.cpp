#include <algorithm>
#include <array>
#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <string_view>
#include <vector>

namespace {

constexpr uint64_t EMPTY_KEY = UINT64_MAX;
constexpr size_t IO_BUF_CAP = 65536;

struct Slot {
    uint64_t key = EMPTY_KEY;
    uint64_t val = 0;
};

inline uint64_t hash_u64(uint64_t x) {
    x ^= x >> 33;
    x *= 0xff51afd7ed558ccdULL;
    x ^= x >> 33;
    return x;
}

class HashTable {
public:
    explicit HashTable(size_t initial_cap) : slots_(initial_cap) {}

    void inc(uint64_t key) {
        if (size_ * 2 >= slots_.size()) {
            grow();
        }
        size_t mask = slots_.size() - 1;
        size_t idx = static_cast<size_t>(hash_u64(key)) & mask;
        for (;;) {
            uint64_t k = slots_[idx].key;
            if (k == key) {
                slots_[idx].val++;
                return;
            }
            if (k == EMPTY_KEY) {
                slots_[idx].key = key;
                slots_[idx].val = 1;
                size_++;
                return;
            }
            idx = (idx + 1) & mask;
        }
    }

    uint64_t get(uint64_t key) const {
        size_t mask = slots_.size() - 1;
        size_t idx = static_cast<size_t>(hash_u64(key)) & mask;
        for (;;) {
            uint64_t k = slots_[idx].key;
            if (k == key) {
                return slots_[idx].val;
            }
            if (k == EMPTY_KEY) {
                return 0;
            }
            idx = (idx + 1) & mask;
        }
    }

private:
    void grow() {
        size_t new_cap = slots_.size() * 2;
        std::vector<Slot> ns(new_cap);
        size_t mask = new_cap - 1;
        for (const auto &s : slots_) {
            if (s.key != EMPTY_KEY) {
                size_t idx = static_cast<size_t>(hash_u64(s.key)) & mask;
                while (ns[idx].key != EMPTY_KEY) {
                    idx = (idx + 1) & mask;
                }
                ns[idx] = s;
            }
        }
        slots_.swap(ns);
    }

    std::vector<Slot> slots_;
    size_t size_ = 0;
};

struct FreqEntry {
    int code;
    uint64_t count;
};

void print_pct(uint64_t cnt, uint64_t total) {
    uint64_t val = (UINT64_C(200000) * cnt + total) / (UINT64_C(2) * total);
    std::printf("%" PRIu64 ".%03" PRIu64 "\n", val / UINT64_C(1000), val % UINT64_C(1000));
}

uint64_t encode_query(std::string_view q) {
    uint64_t key = 0;
    for (char ch : q) {
        uint64_t code = 0;
        switch (ch) {
            case 'A': case 'a': code = 0; break;
            case 'C': case 'c': code = 1; break;
            case 'G': case 'g': code = 2; break;
            case 'T': case 't': code = 3; break;
            default: break;
        }
        key = (key << 2) | code;
    }
    return key;
}

uint64_t count_kmer(const std::vector<uint8_t> &seq, int k, uint64_t qkey) {
    size_t n = seq.size();
    if (n < static_cast<size_t>(k)) {
        return 0;
    }
    size_t init_cap = 65536;
    if (k == 3) init_cap = 256;
    else if (k == 4) init_cap = 1024;
    else if (k == 6) init_cap = 8192;

    HashTable ht(init_cap);
    uint64_t mask = (1ULL << (2 * k)) - 1ULL;
    uint64_t key = 0;
    for (int i = 0; i < k; i++) {
        key = (key << 2) | static_cast<uint64_t>(seq[static_cast<size_t>(i)]);
    }
    ht.inc(key);
    for (size_t i = static_cast<size_t>(k); i < n; i++) {
        key = ((key << 2) | static_cast<uint64_t>(seq[i])) & mask;
        ht.inc(key);
    }
    return ht.get(qkey);
}

} // namespace

int main() {
    std::array<int8_t, 256> enc;
    enc.fill(-1);
    enc['A'] = enc['a'] = 0;
    enc['C'] = enc['c'] = 1;
    enc['G'] = enc['g'] = 2;
    enc['T'] = enc['t'] = 3;

    std::vector<char> in_buf(IO_BUF_CAP);
    std::vector<uint8_t> seq;
    seq.reserve(65536);

    int state = 0;
    bool at_bol = true;
    constexpr std::string_view target = ">THREE";
    size_t match_pos = 0;

    size_t nread;
    while (state != 3 && (nread = std::fread(in_buf.data(), 1, in_buf.size(), stdin)) > 0) {
        for (size_t i = 0; i < nread; i++) {
            unsigned char c = static_cast<unsigned char>(in_buf[i]);
            if (state == 0) {
                if (at_bol) {
                    match_pos = (c == static_cast<unsigned char>(target[0])) ? 1 : 0;
                    at_bol = false;
                } else if (match_pos > 0 && match_pos < 6) {
                    if (c == static_cast<unsigned char>(target[match_pos])) {
                        match_pos++;
                        if (match_pos == 6) {
                            state = 1;
                        }
                    } else {
                        match_pos = 0;
                    }
                }
                if (c == '\n') {
                    at_bol = true;
                    match_pos = 0;
                }
            } else if (state == 1) {
                if (c == '\n') {
                    state = 2;
                    at_bol = true;
                }
            } else if (state == 2) {
                if (at_bol && c == '>') {
                    state = 3;
                    break;
                }
                if (c == '\n') {
                    at_bol = true;
                } else {
                    at_bol = false;
                    int8_t b = enc[c];
                    if (b >= 0) {
                        seq.push_back(static_cast<uint8_t>(b));
                    }
                }
            }
        }
    }

    constexpr char bases[4] = {'A', 'C', 'G', 'T'};
    auto cmp_freq = [](const FreqEntry &a, const FreqEntry &b) {
        if (a.count != b.count) return a.count > b.count;
        return a.code < b.code;
    };

    std::array<uint64_t, 4> c1{};
    for (uint8_t b : seq) {
        c1[b]++;
    }
    std::array<FreqEntry, 4> e1;
    for (int i = 0; i < 4; i++) {
        e1[static_cast<size_t>(i)] = {i, c1[static_cast<size_t>(i)]};
    }
    std::sort(e1.begin(), e1.end(), cmp_freq);
    uint64_t denom1 = seq.empty() ? 1ULL : static_cast<uint64_t>(seq.size());
    for (const auto &e : e1) {
        std::printf("%c ", bases[e.code]);
        print_pct(e.count, denom1);
    }
    std::putchar('\n');

    std::array<uint64_t, 16> c2{};
    for (size_t i = 0; i + 1 < seq.size(); i++) {
        c2[(seq[i] << 2) | seq[i + 1]]++;
    }
    std::array<FreqEntry, 16> e2;
    for (int i = 0; i < 16; i++) {
        e2[static_cast<size_t>(i)] = {i, c2[static_cast<size_t>(i)]};
    }
    std::sort(e2.begin(), e2.end(), cmp_freq);
    uint64_t denom2 = (seq.size() > 1) ? static_cast<uint64_t>(seq.size() - 1) : 1ULL;
    for (const auto &e : e2) {
        std::printf("%c%c ", bases[e.code >> 2], bases[e.code & 3]);
        print_pct(e.count, denom2);
    }
    std::putchar('\n');

    constexpr std::array<std::string_view, 5> queries{{
        "GGT",
        "GGTA",
        "GGTATT",
        "GGTATTTTAATT",
        "GGTATTTTAATTTATAGT",
    }};
    for (auto q : queries) {
        uint64_t qkey = encode_query(q);
        uint64_t cnt = count_kmer(seq, static_cast<int>(q.size()), qkey);
        std::printf("%" PRIu64 "\t%.*s\n", cnt, static_cast<int>(q.size()), q.data());
    }
    return 0;
}
