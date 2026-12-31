#include <iostream>
int main() {
    std::ios::sync_with_stdio(false);
    std::cin.tie(nullptr);
    long long acc = 0, x = 0;
    while (std::cin >> x) acc += x;
    std::cout << acc << '\n';
}
