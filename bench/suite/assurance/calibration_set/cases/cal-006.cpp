#include <iostream>
#include <vector>
int main() {
    std::vector<long long> v;
    v.push_back(0);
    long long &head = v[0];
    long long x;
    while (std::cin >> x) {
        v.push_back(x);
        head += x;
    }
    std::cout << head << '\n';
}
