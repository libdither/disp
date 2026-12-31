#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <vector>

namespace {

inline double eval_a(int i, int j) {
    int64_t s = static_cast<int64_t>(i) + static_cast<int64_t>(j);
    int64_t denom = (s * (s + 1)) / 2 + static_cast<int64_t>(i) + 1;
    return 1.0 / static_cast<double>(denom);
}

void mul_av(int n, const std::vector<double> &u, std::vector<double> &out) {
    for (int i = 0; i < n; i++) {
        double sum = 0.0;
        for (int j = 0; j < n; j++) {
            sum += eval_a(i, j) * u[static_cast<size_t>(j)];
        }
        out[static_cast<size_t>(i)] = sum;
    }
}

void mul_atv(int n, const std::vector<double> &u, std::vector<double> &out) {
    for (int i = 0; i < n; i++) {
        double sum = 0.0;
        for (int j = 0; j < n; j++) {
            sum += eval_a(j, i) * u[static_cast<size_t>(j)];
        }
        out[static_cast<size_t>(i)] = sum;
    }
}

void mul_atav(int n, const std::vector<double> &u, std::vector<double> &out, std::vector<double> &tmp) {
    mul_av(n, u, tmp);
    mul_atv(n, tmp, out);
}

} // namespace

int main(int argc, char **argv) {
    int n = (argc > 1) ? std::atoi(argv[1]) : 100;
    if (n < 1) {
        return 1;
    }

    std::vector<double> u(static_cast<size_t>(n), 1.0);
    std::vector<double> v(static_cast<size_t>(n), 0.0);
    std::vector<double> tmp(static_cast<size_t>(n), 0.0);

    for (int iter = 0; iter < 10; iter++) {
        mul_atav(n, u, v, tmp);
        mul_atav(n, v, u, tmp);
    }

    double v_bv = 0.0;
    double vv = 0.0;
    for (int i = 0; i < n; i++) {
        v_bv += u[static_cast<size_t>(i)] * v[static_cast<size_t>(i)];
        vv += v[static_cast<size_t>(i)] * v[static_cast<size_t>(i)];
    }

    std::printf("%.9f\n", std::sqrt(v_bv / vv));
    return 0;
}
