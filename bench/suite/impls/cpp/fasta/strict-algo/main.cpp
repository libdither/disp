#include <array>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string_view>
#include <vector>

namespace {

constexpr uint32_t IM = 139968u;
constexpr uint32_t IA = 3877u;
constexpr uint32_t IC = 29573u;
constexpr size_t LINE_LEN = 60;
constexpr size_t OUT_BUF_CAP = 65536;

struct Nucleotide {
    char ch;
    double prob;
};

class OutBuf {
public:
    OutBuf() { buf_.reserve(OUT_BUF_CAP); }

    void flush() {
        if (!buf_.empty()) {
            std::fwrite(buf_.data(), 1, buf_.size(), stdout);
            buf_.clear();
        }
    }

    void write(const char *data, size_t n) {
        if (buf_.size() + n > OUT_BUF_CAP) {
            flush();
            if (n >= OUT_BUF_CAP) {
                std::fwrite(data, 1, n, stdout);
                return;
            }
        }
        buf_.insert(buf_.end(), data, data + n);
    }

    void write(std::string_view sv) {
        write(sv.data(), sv.size());
    }

private:
    std::vector<char> buf_;
};

constexpr std::string_view ALU =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG"
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT"
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG"
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

void repeat_fasta(OutBuf &out, std::string_view seq, size_t count) {
    std::vector<char> ext(seq.size() + LINE_LEN);
    std::memcpy(ext.data(), seq.data(), seq.size());
    std::memcpy(ext.data() + seq.size(), seq.data(), LINE_LEN);

    char line[LINE_LEN + 1];
    size_t pos = 0;
    size_t rem = count;
    while (rem > 0) {
        size_t m = (rem >= LINE_LEN) ? LINE_LEN : rem;
        std::memcpy(line, ext.data() + pos, m);
        line[m] = '\n';
        out.write(line, m + 1);
        pos += m;
        if (pos >= seq.size()) {
            pos -= seq.size();
        }
        rem -= m;
    }
}

template <size_t K>
uint32_t random_fasta(OutBuf &out, const std::array<Nucleotide, K> &table, size_t count, uint32_t seed) {
    std::array<double, K> cum{};
    double acc = 0.0;
    for (size_t i = 0; i < K; i++) {
        acc += table[i].prob;
        cum[i] = acc;
    }
    cum[K - 1] = 2.0;

    char line[LINE_LEN + 1];
    size_t rem = count;
    while (rem > 0) {
        size_t m = (rem >= LINE_LEN) ? LINE_LEN : rem;
        for (size_t i = 0; i < m; i++) {
            seed = (seed * IA + IC) % IM;
            double r = static_cast<double>(seed) / static_cast<double>(IM);
            size_t j = 0;
            while (cum[j] <= r) {
                j++;
            }
            line[i] = table[j].ch;
        }
        line[m] = '\n';
        out.write(line, m + 1);
        rem -= m;
    }
    return seed;
}

} // namespace

int main(int argc, char **argv) {
    long long n_arg = (argc > 1) ? std::atoll(argv[1]) : 1000LL;
    if (n_arg < 1) {
        return 1;
    }
    size_t n = static_cast<size_t>(n_arg);

    constexpr std::array<Nucleotide, 15> iub{{
        {'a', 0.27}, {'c', 0.12}, {'g', 0.12}, {'t', 0.27},
        {'B', 0.02}, {'D', 0.02}, {'H', 0.02}, {'K', 0.02},
        {'M', 0.02}, {'N', 0.02}, {'R', 0.02}, {'S', 0.02},
        {'V', 0.02}, {'W', 0.02}, {'Y', 0.02},
    }};
    constexpr std::array<Nucleotide, 4> homosapiens{{
        {'a', 0.3029549426680},
        {'c', 0.1979883004921},
        {'g', 0.1975473066391},
        {'t', 0.3015094502008},
    }};

    OutBuf out;
    out.write(">ONE Homo sapiens alu\n");
    repeat_fasta(out, ALU, 2 * n);

    out.write(">TWO IUB ambiguity codes\n");
    uint32_t seed = random_fasta(out, iub, 3 * n, 42u);

    out.write(">THREE Homo sapiens frequency\n");
    random_fasta(out, homosapiens, 5 * n, seed);

    out.flush();
    return 0;
}
