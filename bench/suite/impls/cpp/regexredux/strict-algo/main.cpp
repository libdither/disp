#include <array>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <string_view>
#include <vector>

namespace {

constexpr size_t IO_BUF_CAP = 65536;

std::vector<uint8_t> read_all_stdin() {
    std::vector<uint8_t> out;
    std::array<uint8_t, IO_BUF_CAP> chunk;
    size_t n;
    while ((n = std::fread(chunk.data(), 1, chunk.size(), stdin)) > 0) {
        out.insert(out.end(), chunk.begin(), chunk.begin() + static_cast<ptrdiff_t>(n));
    }
    return out;
}

inline void record_match(size_t idx, size_t pat, std::array<size_t, 9> &counts, std::array<size_t, 9> &last_end) {
    size_t start = idx - 7;
    if (start >= last_end[pat]) {
        counts[pat]++;
        last_end[pat] = idx + 1;
    }
}

void count_variants(const uint8_t *seq, size_t len, std::array<size_t, 9> &counts) {
    std::array<uint8_t, 256> base_id{};
    base_id['a'] = base_id['A'] = 1;
    base_id['c'] = base_id['C'] = 2;
    base_id['g'] = base_id['G'] = 3;
    base_id['t'] = base_id['T'] = 4;

    constexpr uint32_t win_mask = (1u << 24) - 1u;
    constexpr uint32_t lo12_mask = (1u << 12) - 1u;
    constexpr uint32_t fwd_stem =
        (1u << 21) | (3u << 18) | (3u << 15) | (3u << 12) |
        (4u << 9)  | (1u << 6)  | (1u << 3)  | 1u;
    constexpr uint32_t rev_stem =
        (4u << 21) | (4u << 18) | (4u << 15) | (1u << 12) |
        (2u << 9)  | (2u << 6)  | (2u << 3)  | 4u;

    constexpr uint32_t m_p0 = win_mask & ~(7u << 21);
    constexpr uint32_t m_p1 = win_mask & ~(7u << 18);
    constexpr uint32_t m_p2 = win_mask & ~(7u << 15);
    constexpr uint32_t m_p3 = win_mask & ~(7u << 12);
    constexpr uint32_t m_p4 = win_mask & ~(7u << 9);
    constexpr uint32_t m_p5 = win_mask & ~(7u << 6);
    constexpr uint32_t m_p6 = win_mask & ~(7u << 3);
    constexpr uint32_t m_p7 = win_mask & ~7u;

    counts.fill(0);
    std::array<size_t, 9> last_end{};

    uint32_t win = 0;
    size_t ok = 0;

    for (size_t i = 0; i < len; i++) {
        uint32_t bid = base_id[seq[i]];
        if (bid == 0) {
            win = 0;
            ok = 0;
            continue;
        }
        win = ((win << 3) | bid) & win_mask;
        ok++;
        if (ok < 8) {
            continue;
        }

        uint32_t df = win ^ fwd_stem;
        if ((df & lo12_mask) == 0 || (df >> 12) == 0) {
            if (df == 0) record_match(i, 0, counts, last_end);
            else if ((df & m_p0) == 0) record_match(i, 1, counts, last_end);
            else if ((df & m_p1) == 0) record_match(i, 2, counts, last_end);
            else if ((df & m_p2) == 0) record_match(i, 3, counts, last_end);
            else if ((df & m_p3) == 0) record_match(i, 4, counts, last_end);
            else if ((df & m_p4) == 0) record_match(i, 5, counts, last_end);
            else if ((df & m_p5) == 0) record_match(i, 6, counts, last_end);
            else if ((df & m_p6) == 0) record_match(i, 7, counts, last_end);
            else if ((df & m_p7) == 0) record_match(i, 8, counts, last_end);
        }

        uint32_t dr = win ^ rev_stem;
        if ((dr & lo12_mask) == 0 || (dr >> 12) == 0) {
            if (dr == 0) record_match(i, 0, counts, last_end);
            else if ((dr & m_p7) == 0) record_match(i, 1, counts, last_end);
            else if ((dr & m_p6) == 0) record_match(i, 2, counts, last_end);
            else if ((dr & m_p5) == 0) record_match(i, 3, counts, last_end);
            else if ((dr & m_p4) == 0) record_match(i, 4, counts, last_end);
            else if ((dr & m_p3) == 0) record_match(i, 5, counts, last_end);
            else if ((dr & m_p2) == 0) record_match(i, 6, counts, last_end);
            else if ((dr & m_p1) == 0) record_match(i, 7, counts, last_end);
            else if ((dr & m_p0) == 0) record_match(i, 8, counts, last_end);
        }
    }
}

size_t pass1_sub(const uint8_t *in, size_t n, uint8_t *out) {
    size_t j = 0;
    for (size_t i = 0; i < n; ) {
        if (in[i] == 't' && i + 4 <= n && in[i + 1] == 'H' && in[i + 2] == 'a' &&
            (in[i + 3] == 'N' || in[i + 3] == 't')) {
            out[j++] = '<';
            out[j++] = '4';
            out[j++] = '>';
            i += 4;
        } else {
            out[j++] = in[i++];
        }
    }
    return j;
}

size_t pass2_sub(const uint8_t *in, size_t n, uint8_t *out) {
    size_t j = 0;
    for (size_t i = 0; i < n; ) {
        uint8_t c0 = in[i];
        bool hit = false;
        if (i + 3 <= n) {
            if (c0 == 'a' && in[i + 1] == 'N' && in[i + 2] == 'D') hit = true;
            else if (c0 == 'c' && in[i + 1] == 'a' && in[i + 2] == 'N') hit = true;
            else if (c0 == 'H' && in[i + 1] == 'a' && (in[i + 2] == 'D' || in[i + 2] == 'S')) hit = true;
            else if (c0 == 'W' && in[i + 1] == 'a' && in[i + 2] == 'S') hit = true;
        }
        if (hit) {
            out[j++] = '<';
            out[j++] = '3';
            out[j++] = '>';
            i += 3;
        } else {
            out[j++] = c0;
            i++;
        }
    }
    return j;
}

size_t pass3_sub(const uint8_t *in, size_t n, uint8_t *out) {
    size_t j = 0;
    for (size_t i = 0; i < n; ) {
        uint8_t c0 = in[i];
        bool hit = false;
        if (i + 2 <= n) {
            if (c0 == 'a' && (in[i + 1] == 'N' || in[i + 1] == 'S' || in[i + 1] == 't')) hit = true;
            else if (c0 == 'B' && in[i + 1] == 'Y') hit = true;
        }
        if (hit) {
            out[j++] = '<';
            out[j++] = '2';
            out[j++] = '>';
            i += 2;
        } else {
            out[j++] = c0;
            i++;
        }
    }
    return j;
}

size_t pass4_sub(const uint8_t *in, size_t n, uint8_t *out) {
    size_t j = 0;
    bool no_gt = false;
    for (size_t i = 0; i < n; ) {
        if (!no_gt && in[i] == '<') {
            const auto *gt = static_cast<const uint8_t *>(std::memchr(in + i + 1, '>', n - i - 1));
            if (gt) {
                out[j++] = '|';
                i = static_cast<size_t>(gt - in) + 1;
                continue;
            }
            no_gt = true;
        }
        out[j++] = in[i++];
    }
    return j;
}

size_t pass5_sub(const uint8_t *in, size_t n, uint8_t *out) {
    size_t j = 0;
    for (size_t i = 0; i < n; ) {
        if (in[i] == '|' && i + 1 < n && in[i + 1] != '|') {
            const auto *bar = static_cast<const uint8_t *>(std::memchr(in + i + 2, '|', n - i - 2));
            if (bar) {
                out[j++] = '-';
                i = static_cast<size_t>(bar - in) + 1;
                continue;
            }
            std::memcpy(out + j, in + i, n - i);
            j += (n - i);
            break;
        }
        out[j++] = in[i++];
    }
    return j;
}

} // namespace

int main() {
    auto raw = read_all_stdin();
    size_t ilen = raw.size();
    size_t cap = ilen * 2 + 16;
    std::vector<uint8_t> buf_a(cap);
    std::vector<uint8_t> buf_b(cap);

    size_t clen = 0;
    for (size_t i = 0; i < ilen; ) {
        if (raw[i] == '>') {
            size_t k = i + 1;
            while (k < ilen && raw[k] != '\n') {
                k++;
            }
            if (k < ilen) {
                i = k + 1;
                continue;
            }
        }
        if (raw[i] == '\n') {
            i++;
            continue;
        }
        buf_a[clen++] = raw[i++];
    }
    raw.clear();
    raw.shrink_to_fit();

    std::array<size_t, 9> counts{};
    count_variants(buf_a.data(), clen, counts);

    constexpr std::array<std::string_view, 9> patterns{{
        "agggtaaa|tttaccct",
        "[cgt]gggtaaa|tttaccc[acg]",
        "a[act]ggtaaa|tttacc[agt]t",
        "ag[act]gtaaa|tttac[agt]ct",
        "agg[act]taaa|ttta[agt]cct",
        "aggg[acg]aaa|ttt[cgt]ccct",
        "agggt[cgt]aa|tt[acg]accct",
        "agggta[cgt]a|t[acg]taccct",
        "agggtaa[cgt]|[acg]ttaccct",
    }};

    size_t l1 = pass1_sub(buf_a.data(), clen, buf_b.data());
    size_t l2 = pass2_sub(buf_b.data(), l1, buf_a.data());
    size_t l3 = pass3_sub(buf_a.data(), l2, buf_b.data());
    size_t l4 = pass4_sub(buf_b.data(), l3, buf_a.data());
    size_t flen = pass5_sub(buf_a.data(), l4, buf_b.data());

    for (size_t p = 0; p < 9; p++) {
        std::printf("%.*s %zu\n", static_cast<int>(patterns[p].size()), patterns[p].data(), counts[p]);
    }
    std::printf("\n%zu\n%zu\n%zu\n", ilen, clen, flen);
    return 0;
}
