#include <array>
#include <cstdint>
#include <cstdio>
#include <string_view>
#include <vector>

namespace {

constexpr size_t LINE_LEN = 60;
constexpr size_t IO_BUF_CAP = 65536;

class OutBuf {
public:
    OutBuf() { buf_.reserve(IO_BUF_CAP); }

    void flush() {
        if (!buf_.empty()) {
            std::fwrite(buf_.data(), 1, buf_.size(), stdout);
            buf_.clear();
        }
    }

    void write(const uint8_t *data, size_t n) {
        if (buf_.size() + n > IO_BUF_CAP) {
            flush();
            if (n >= IO_BUF_CAP) {
                std::fwrite(data, 1, n, stdout);
                return;
            }
        }
        buf_.insert(buf_.end(), data, data + n);
    }

private:
    std::vector<uint8_t> buf_;
};

void flush_section(OutBuf &out, std::vector<uint8_t> &hdr, std::vector<uint8_t> &seq) {
    if (hdr.empty() && seq.empty()) {
        return;
    }
    if (!hdr.empty()) {
        out.write(hdr.data(), hdr.size());
    }
    uint8_t line[LINE_LEN + 1];
    size_t rem = seq.size();
    while (rem > 0) {
        size_t m = (rem >= LINE_LEN) ? LINE_LEN : rem;
        for (size_t i = 0; i < m; i++) {
            line[i] = seq[rem - 1 - i];
        }
        line[m] = '\n';
        out.write(line, m + 1);
        rem -= m;
    }
    hdr.clear();
    seq.clear();
}

} // namespace

int main() {
    std::array<uint8_t, 256> comp{};
    for (size_t i = 0; i < 256; i++) {
        comp[i] = static_cast<uint8_t>(i);
    }
    constexpr std::string_view from = "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy";
    constexpr std::string_view to   = "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR";
    for (size_t i = 0; i < from.size(); i++) {
        comp[static_cast<uint8_t>(from[i])] = static_cast<uint8_t>(to[i]);
    }

    std::vector<uint8_t> in_buf(IO_BUF_CAP);
    OutBuf out;
    std::vector<uint8_t> hdr;
    std::vector<uint8_t> seq;
    seq.reserve(65536);

    bool at_bol = true;
    bool in_header = false;

    size_t nread;
    while ((nread = std::fread(in_buf.data(), 1, in_buf.size(), stdin)) > 0) {
        for (size_t i = 0; i < nread; i++) {
            uint8_t c = in_buf[i];
            if (in_header) {
                hdr.push_back(c);
                if (c == '\n') {
                    in_header = false;
                    at_bol = true;
                }
            } else if (at_bol && c == '>') {
                flush_section(out, hdr, seq);
                in_header = true;
                at_bol = false;
                hdr.push_back(c);
            } else if (c == '\n') {
                at_bol = true;
            } else if (c == '\r') {
                continue;
            } else {
                at_bol = false;
                seq.push_back(comp[c]);
            }
        }
    }

    flush_section(out, hdr, seq);
    out.flush();
    return 0;
}
