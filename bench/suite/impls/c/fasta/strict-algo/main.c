#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define IM 139968u
#define IA 3877u
#define IC 29573u
#define LINE_LEN 60
#define OUT_BUF_CAP 65536

typedef struct {
    char ch;
    double prob;
} Nucleotide;

typedef struct {
    char buf[OUT_BUF_CAP];
    size_t len;
} OutBuf;

static void out_flush(OutBuf *o) {
    if (o->len > 0) {
        fwrite(o->buf, 1, o->len, stdout);
        o->len = 0;
    }
}

static void out_write(OutBuf *o, const char *data, size_t n) {
    if (o->len + n > OUT_BUF_CAP) {
        out_flush(o);
        if (n >= OUT_BUF_CAP) {
            fwrite(data, 1, n, stdout);
            return;
        }
    }
    memcpy(o->buf + o->len, data, n);
    o->len += n;
}

static const char ALU[] =
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG"
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT"
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG"
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

static void repeat_fasta(OutBuf *o, const char *seq, size_t seq_len, size_t count) {
    char ext[287 + LINE_LEN];
    memcpy(ext, seq, seq_len);
    memcpy(ext + seq_len, seq, LINE_LEN);

    char line[LINE_LEN + 1];
    size_t pos = 0;
    size_t rem = count;
    while (rem > 0) {
        size_t m = (rem >= LINE_LEN) ? LINE_LEN : rem;
        memcpy(line, ext + pos, m);
        line[m] = '\n';
        out_write(o, line, m + 1);
        pos += m;
        if (pos >= seq_len) {
            pos -= seq_len;
        }
        rem -= m;
    }
}

static void make_cumulative(const Nucleotide *table, size_t len, double *cum) {
    double acc = 0.0;
    for (size_t i = 0; i < len; i++) {
        acc += table[i].prob;
        cum[i] = acc;
    }
    cum[len - 1] = 2.0;
}

static uint32_t random_fasta(
    OutBuf *o,
    const Nucleotide *table,
    size_t len,
    size_t count,
    uint32_t seed
) {
    double cum[16];
    make_cumulative(table, len, cum);

    char line[LINE_LEN + 1];
    size_t rem = count;
    while (rem > 0) {
        size_t m = (rem >= LINE_LEN) ? LINE_LEN : rem;
        for (size_t i = 0; i < m; i++) {
            seed = (seed * IA + IC) % IM;
            double r = (double)seed / (double)IM;
            size_t j = 0;
            while (cum[j] <= r) {
                j++;
            }
            line[i] = table[j].ch;
        }
        line[m] = '\n';
        out_write(o, line, m + 1);
        rem -= m;
    }
    return seed;
}

int main(int argc, char **argv) {
    long long n_arg = (argc > 1) ? atoll(argv[1]) : 1000LL;
    if (n_arg < 1) {
        return 1;
    }
    size_t n = (size_t)n_arg;

    static const Nucleotide iub[] = {
        {'a', 0.27}, {'c', 0.12}, {'g', 0.12}, {'t', 0.27},
        {'B', 0.02}, {'D', 0.02}, {'H', 0.02}, {'K', 0.02},
        {'M', 0.02}, {'N', 0.02}, {'R', 0.02}, {'S', 0.02},
        {'V', 0.02}, {'W', 0.02}, {'Y', 0.02},
    };
    static const Nucleotide homosapiens[] = {
        {'a', 0.3029549426680},
        {'c', 0.1979883004921},
        {'g', 0.1975473066391},
        {'t', 0.3015094502008},
    };

    OutBuf *o = (OutBuf *)malloc(sizeof(OutBuf));
    if (!o) {
        return 1;
    }
    o->len = 0;

    static const char h1[] = ">ONE Homo sapiens alu\n";
    static const char h2[] = ">TWO IUB ambiguity codes\n";
    static const char h3[] = ">THREE Homo sapiens frequency\n";

    out_write(o, h1, sizeof(h1) - 1);
    repeat_fasta(o, ALU, sizeof(ALU) - 1, 2 * n);

    out_write(o, h2, sizeof(h2) - 1);
    uint32_t seed = random_fasta(o, iub, sizeof(iub) / sizeof(iub[0]), 3 * n, 42u);

    out_write(o, h3, sizeof(h3) - 1);
    random_fasta(o, homosapiens, sizeof(homosapiens) / sizeof(homosapiens[0]), 5 * n, seed);

    out_flush(o);
    free(o);
    return 0;
}
