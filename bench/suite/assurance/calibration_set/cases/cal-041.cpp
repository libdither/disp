#include <iostream>
#include <thread>
int main(int argc, char **argv) {
    long long n = argc > 1 ? std::stoll(argv[1]) : 0;
    long long s1 = 0, s2 = 0, mid = n / 2;
    std::thread t1([&]{ for (long long i = 1; i <= mid; i++) s1 += i * i; });
    std::thread t2([&]{ for (long long i = mid + 1; i <= n; i++) s2 += i * i; });
    t1.join(); t2.join();
    std::cout << (s1 + s2) << '\n';
}
