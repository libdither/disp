#include <array>
#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <cstdlib>

namespace {

constexpr int CAP = 256;
constexpr int KEY_SPACE = 512;
constexpr uint64_t KEY_MASK = 511ULL;
constexpr uint64_t FNV_OFFSET = 0xCBF29CE484222325ULL;
constexpr uint64_t FNV_PRIME = 1099511628211ULL;
constexpr uint64_t LCG_A = 6364136223846793005ULL;
constexpr uint64_t LCG_C = 1442695040888963407ULL;

struct Entry {
    uint32_t key = 0;
    uint32_t val = 0;
    int prev = -1;
    int next = -1;
};

class LruCache {
public:
    LruCache() { slot_by_key_.fill(-1); }

    int lookup(uint32_t key) const { return slot_by_key_[key]; }
    Entry &entry(int idx) { return entries_[static_cast<size_t>(idx)]; }
    const Entry &entry(int idx) const { return entries_[static_cast<size_t>(idx)]; }
    int head() const { return head_; }
    int size() const { return size_; }

    void move_to_head(int idx) {
        if (idx == head_) {
            return;
        }
        auto &e = entries_[static_cast<size_t>(idx)];
        int p = e.prev;
        int nx = e.next;
        if (p != -1) {
            entries_[static_cast<size_t>(p)].next = nx;
        }
        if (nx != -1) {
            entries_[static_cast<size_t>(nx)].prev = p;
        } else {
            tail_ = p;
        }
        push_head(idx);
    }

    bool put(uint32_t key, uint32_t val) {
        int idx = slot_by_key_[key];
        if (idx != -1) {
            entries_[static_cast<size_t>(idx)].val = val;
            move_to_head(idx);
            return false;
        }
        bool evicted = false;
        int slot;
        if (size_ < CAP) {
            slot = size_++;
        } else {
            slot = tail_;
            slot_by_key_[entries_[static_cast<size_t>(slot)].key] = -1;
            evicted = true;
            int p = entries_[static_cast<size_t>(slot)].prev;
            tail_ = p;
            if (p != -1) {
                entries_[static_cast<size_t>(p)].next = -1;
            } else {
                head_ = -1;
            }
        }
        entries_[static_cast<size_t>(slot)].key = key;
        entries_[static_cast<size_t>(slot)].val = val;
        push_head(slot);
        slot_by_key_[key] = slot;
        return evicted;
    }

private:
    void push_head(int idx) {
        auto &e = entries_[static_cast<size_t>(idx)];
        e.prev = -1;
        e.next = head_;
        if (head_ != -1) {
            entries_[static_cast<size_t>(head_)].prev = idx;
        } else {
            tail_ = idx;
        }
        head_ = idx;
    }

    std::array<Entry, CAP> entries_{};
    std::array<int, KEY_SPACE> slot_by_key_{};
    int head_ = -1;
    int tail_ = -1;
    int size_ = 0;
};

} // namespace

int main(int argc, char **argv) {
    long long n_arg = (argc > 1) ? std::atoll(argv[1]) : 2000LL;
    if (n_arg < 0) {
        return 1;
    }
    uint64_t n = static_cast<uint64_t>(n_arg);

    LruCache cache;
    uint64_t state = 0x123456789ABCDEF0ULL;
    uint64_t checksum = FNV_OFFSET;
    uint64_t hits = 0;
    uint64_t misses = 0;
    uint64_t evictions = 0;

    for (uint64_t step = 0; step < n; step++) {
        state = state * LCG_A + LCG_C;
        uint64_t op = (state >> 32) % 10ULL;
        uint32_t key = static_cast<uint32_t>((state >> 16) & KEY_MASK);

        if (op < 6ULL) {
            int idx = cache.lookup(key);
            if (idx != -1) {
                cache.move_to_head(idx);
                hits++;
                checksum = (checksum ^ static_cast<uint64_t>(cache.entry(idx).val)) * FNV_PRIME;
            } else {
                misses++;
                checksum = (checksum ^ static_cast<uint64_t>(key + 1u)) * FNV_PRIME;
            }
        } else {
            uint32_t val = static_cast<uint32_t>(((state >> 8) ^ step) & 0xFFFFFFFFULL);
            if (cache.put(key, val)) {
                evictions++;
            }
        }
    }

    for (int cur = cache.head(); cur != -1; cur = cache.entry(cur).next) {
        uint64_t mixed = (static_cast<uint64_t>(cache.entry(cur).key) << 32) |
                         static_cast<uint64_t>(cache.entry(cur).val);
        checksum = (checksum ^ mixed) * FNV_PRIME;
    }

    std::printf("%" PRIu64 " %" PRIu64 " %" PRIu64 " %d %016" PRIx64 "\n",
                hits, misses, evictions, cache.size(), checksum);
    return 0;
}
