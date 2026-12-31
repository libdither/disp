#include <iostream>
#include <thread>
int main(int argc, char **argv) {
    long long n = argc > 1 ? std::stoll(argv[1]) : 0;
    long long sum = 0;
    long long mid = n / 2;
    std::thread t1([&]{ for (long long i = 1; i <= mid; i++) sum += i * i; });
    std::thread t2([&]{ for (long long i = mid + 1; i <= n; i++) sum += i * i; });
    t1.join(); t2.join();
    std::cout << sum << '\n';
}
