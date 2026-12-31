#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <memory>
#include <string>

namespace {

struct Stage {
    uint64_t prime;
    std::unique_ptr<Stage> next;
};

} // namespace

int main(int argc, char **argv) {
    int n = (argc > 1) ? std::atoi(argv[1]) : 100;
    if (n <= 0) {
        return 0;
    }

    std::unique_ptr<Stage> head;
    Stage *tail = nullptr;
    int found = 0;
    uint64_t cand = 2;

    std::string out;
    out.reserve(static_cast<size_t>(n) * 7);

    while (found < n) {
        bool passed = true;
        for (const Stage *s = head.get(); s != nullptr; s = s->next.get()) {
            if (cand % s->prime == 0) {
                passed = false;
                break;
            }
        }
        if (passed) {
            out.append(std::to_string(cand));
            out.push_back('\n');
            auto node = std::make_unique<Stage>(Stage{cand, nullptr});
            Stage *raw = node.get();
            if (tail) {
                tail->next = std::move(node);
            } else {
                head = std::move(node);
            }
            tail = raw;
            found++;
        }
        cand++;
    }

    std::fwrite(out.data(), 1, out.size(), stdout);

    while (head) {
        auto next = std::move(head->next);
        head = std::move(next);
    }
    return 0;
}
