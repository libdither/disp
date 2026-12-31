#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <vector>

int main(int argc, char **argv) {
    int n = 200;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = nullptr;
        long parsed = std::strtol(argv[1], &end, 10);
        if (end != argv[1]) {
            if (parsed < 1 || parsed > 2147483647L) {
                return 1;
            }
            n = static_cast<int>(parsed);
        }
    }
    if (n < 1) {
        return 1;
    }

    std::printf("P4\n%d %d\n", n, n);
    const double inv_n = 2.0 / static_cast<double>(n);
    const size_t row_bytes = (static_cast<size_t>(n) / 8) + ((static_cast<size_t>(n) % 8) != 0 ? 1 : 0);
    std::vector<uint8_t> row(row_bytes);

    for (int y = 0; y < n; y++) {
        const double ci = static_cast<double>(y) * inv_n - 1.0;
        uint8_t byte_acc = 0;
        int bit_num = 0;
        size_t pos = 0;

        for (int x = 0; x < n; x++) {
            const double cr = static_cast<double>(x) * inv_n - 1.5;
            double zr = 0.0;
            double zi = 0.0;
            uint8_t inside = 1;

            for (int iter = 0; iter < 50; iter++) {
                double tr = zr * zr;
                double ti = zi * zi;
                if (tr + ti > 4.0) {
                    inside = 0;
                    break;
                }
                zi = (zr + zr) * zi + ci;
                zr = tr - ti + cr;
            }
            if (inside && (zr * zr + zi * zi > 4.0)) {
                inside = 0;
            }

            byte_acc = static_cast<uint8_t>((byte_acc << 1) | inside);
            bit_num++;
            if (bit_num == 8) {
                row[pos++] = byte_acc;
                byte_acc = 0;
                bit_num = 0;
            }
        }

        if (bit_num != 0) {
            row[pos++] = static_cast<uint8_t>(byte_acc << (8 - bit_num));
        }
        std::fwrite(row.data(), 1, pos, stdout);
    }

    return 0;
}
