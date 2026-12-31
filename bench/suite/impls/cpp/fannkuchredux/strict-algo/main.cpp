#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <vector>

int main(int argc, char **argv) {
    int n = (argc > 1) ? std::atoi(argv[1]) : 7;
    if (n < 1) {
        return 1;
    }

    std::vector<int> perm(static_cast<size_t>(n));
    std::vector<int> perm1(static_cast<size_t>(n));
    std::vector<int> count(static_cast<size_t>(n));

    for (int i = 0; i < n; i++) {
        perm1[static_cast<size_t>(i)] = i;
    }

    int r = n;
    int max_flips = 0;
    long long checksum = 0;
    int sign = 1;

    for (;;) {
        while (r != 1) {
            count[static_cast<size_t>(r - 1)] = r;
            r--;
        }

        std::copy(perm1.begin(), perm1.end(), perm.begin());

        int flips = 0;
        int k;
        while ((k = perm[0]) != 0) {
            int k2 = (k + 1) >> 1;
            for (int i = 0; i < k2; i++) {
                std::swap(perm[static_cast<size_t>(i)], perm[static_cast<size_t>(k - i)]);
            }
            flips++;
        }

        if (flips > max_flips) {
            max_flips = flips;
        }
        checksum += static_cast<long long>(sign) * flips;
        sign = -sign;

        bool done = false;
        for (;;) {
            if (r == n) {
                done = true;
                break;
            }
            int p0 = perm1[0];
            for (int i = 0; i < r; i++) {
                perm1[static_cast<size_t>(i)] = perm1[static_cast<size_t>(i + 1)];
            }
            perm1[static_cast<size_t>(r)] = p0;
            count[static_cast<size_t>(r)]--;
            if (count[static_cast<size_t>(r)] > 0) {
                break;
            }
            r++;
        }
        if (done) {
            break;
        }
    }

    std::printf("%lld\nPfannkuchen(%d) = %d\n", checksum, n, max_flips);
    return 0;
}
