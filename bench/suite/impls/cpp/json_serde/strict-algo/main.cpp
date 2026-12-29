#include <charconv>
#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

namespace {

constexpr uint64_t FNV_OFFSET = 0xCBF29CE484222325ULL;
constexpr uint64_t FNV_PRIME = 1099511628211ULL;

void append_i64(std::string &out, int64_t v) {
    char tmp[32];
    auto [ptr, ec] = std::to_chars(tmp, tmp + sizeof(tmp), v);
    out.append(tmp, static_cast<size_t>(ptr - tmp));
}

std::string generate_json(int64_t n) {
    std::string out;
    out.reserve(static_cast<size_t>(n) * 110 + 32);
    out.append("{\"items\":[");
    for (int64_t i = 0; i < n; i++) {
        if (i > 0) out.push_back(',');
        out.append("{\"id\":");
        append_i64(out, i);
        out.append((i % 2 == 0) ? ",\"active\":true,\"name\":\"item_"
                                : ",\"active\":false,\"name\":\"item_");
        append_i64(out, i);
        out.append("\",\"tags\":[");
        append_i64(out, i % 7);
        out.push_back(',');
        append_i64(out, (i + 1) % 7);
        out.push_back(',');
        append_i64(out, (i + 2) % 7);
        out.append("],\"meta\":{\"score\":");
        append_i64(out, (i * 37 + 11) % 10000);
        out.append(",\"opt\":");
        if (i % 5 == 0) {
            out.append("null");
        } else {
            append_i64(out, (i * 17 + 3) % 1000);
        }
        out.append("}}");
    }
    out.append("],\"count\":");
    append_i64(out, n);
    out.push_back('}');
    return out;
}

struct JsonVal {
    using Arr = std::vector<JsonVal>;
    using Obj = std::vector<std::pair<std::string, JsonVal>>;
    std::variant<std::monostate, bool, int64_t, std::string, Arr, Obj> data;
};

class Parser {
public:
    explicit Parser(std::string_view s) : s_(s) {}

    void skip_ws() {
        while (pos_ < s_.size()) {
            char c = s_[pos_];
            if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
                pos_++;
            } else {
                break;
            }
        }
    }

    bool at_end() const { return pos_ == s_.size(); }

    std::optional<JsonVal> parse_value() {
        skip_ws();
        if (pos_ >= s_.size()) return std::nullopt;
        char c = s_[pos_];
        if (c == '{') return parse_object();
        if (c == '[') return parse_array();
        if (c == '"') {
            auto str = parse_raw_string();
            if (!str) return std::nullopt;
            return JsonVal{std::move(*str)};
        }
        if (c == '-' || (c >= '0' && c <= '9')) return parse_int();
        if (s_.substr(pos_, 4) == "null") {
            pos_ += 4;
            return JsonVal{std::monostate{}};
        }
        if (s_.substr(pos_, 4) == "true") {
            pos_ += 4;
            return JsonVal{true};
        }
        if (s_.substr(pos_, 5) == "false") {
            pos_ += 5;
            return JsonVal{false};
        }
        return std::nullopt;
    }

private:
    std::optional<std::string> parse_raw_string() {
        if (pos_ >= s_.size() || s_[pos_] != '"') return std::nullopt;
        pos_++;
        size_t start = pos_;
        while (pos_ < s_.size()) {
            char c = s_[pos_];
            if (c == '"') {
                std::string res(s_.data() + start, pos_ - start);
                pos_++;
                return res;
            }
            if (c == '\\') break;
            pos_++;
        }
        if (pos_ >= s_.size()) return std::nullopt;

        std::string res(s_.data() + start, pos_ - start);
        while (pos_ < s_.size()) {
            char c = s_[pos_++];
            if (c == '"') return res;
            if (c == '\\') {
                if (pos_ >= s_.size()) return std::nullopt;
                char esc = s_[pos_++];
                switch (esc) {
                    case '"': c = '"'; break;
                    case '\\': c = '\\'; break;
                    case '/': c = '/'; break;
                    case 'b': c = '\b'; break;
                    case 'f': c = '\f'; break;
                    case 'n': c = '\n'; break;
                    case 'r': c = '\r'; break;
                    case 't': c = '\t'; break;
                    default: return std::nullopt;
                }
            }
            res.push_back(c);
        }
        return std::nullopt;
    }

    std::optional<JsonVal> parse_int() {
        bool neg = false;
        if (pos_ < s_.size() && s_[pos_] == '-') {
            neg = true;
            pos_++;
        }
        if (pos_ >= s_.size() || s_[pos_] < '0' || s_[pos_] > '9') return std::nullopt;
        uint64_t mag = 0;
        while (pos_ < s_.size() && s_[pos_] >= '0' && s_[pos_] <= '9') {
            mag = mag * 10ULL + static_cast<uint64_t>(s_[pos_] - '0');
            pos_++;
        }
        int64_t val = neg ? -static_cast<int64_t>(mag) : static_cast<int64_t>(mag);
        return JsonVal{val};
    }

    std::optional<JsonVal> parse_array() {
        pos_++;
        JsonVal::Arr arr;
        skip_ws();
        if (pos_ < s_.size() && s_[pos_] == ']') {
            pos_++;
            return JsonVal{std::move(arr)};
        }
        for (;;) {
            auto elem = parse_value();
            if (!elem) return std::nullopt;
            arr.push_back(std::move(*elem));
            skip_ws();
            if (pos_ >= s_.size()) return std::nullopt;
            if (s_[pos_] == ',') {
                pos_++;
            } else if (s_[pos_] == ']') {
                pos_++;
                return JsonVal{std::move(arr)};
            } else {
                return std::nullopt;
            }
        }
    }

    std::optional<JsonVal> parse_object() {
        pos_++;
        JsonVal::Obj obj;
        skip_ws();
        if (pos_ < s_.size() && s_[pos_] == '}') {
            pos_++;
            return JsonVal{std::move(obj)};
        }
        for (;;) {
            skip_ws();
            auto key = parse_raw_string();
            if (!key) return std::nullopt;
            skip_ws();
            if (pos_ >= s_.size() || s_[pos_] != ':') return std::nullopt;
            pos_++;
            auto val = parse_value();
            if (!val) return std::nullopt;
            obj.emplace_back(std::move(*key), std::move(*val));
            skip_ws();
            if (pos_ >= s_.size()) return std::nullopt;
            if (s_[pos_] == ',') {
                pos_++;
            } else if (s_[pos_] == '}') {
                pos_++;
                return JsonVal{std::move(obj)};
            } else {
                return std::nullopt;
            }
        }
    }

    std::string_view s_;
    size_t pos_ = 0;
};

void walk_ast(const JsonVal &v, uint64_t &node_count, uint64_t &int_sum) {
    node_count++;
    if (const auto *iv = std::get_if<int64_t>(&v.data)) {
        int_sum += static_cast<uint64_t>(*iv);
    } else if (const auto *av = std::get_if<JsonVal::Arr>(&v.data)) {
        for (const auto &elem : *av) {
            walk_ast(elem, node_count, int_sum);
        }
    } else if (const auto *ov = std::get_if<JsonVal::Obj>(&v.data)) {
        for (const auto &[k, val] : *ov) {
            walk_ast(val, node_count, int_sum);
        }
    }
}

void serialize_str(std::string &out, std::string_view s) {
    out.push_back('"');
    for (char c : s) {
        switch (c) {
            case '"': out.append("\\\""); break;
            case '\\': out.append("\\\\"); break;
            case '\b': out.append("\\b"); break;
            case '\f': out.append("\\f"); break;
            case '\n': out.append("\\n"); break;
            case '\r': out.append("\\r"); break;
            case '\t': out.append("\\t"); break;
            default: out.push_back(c); break;
        }
    }
    out.push_back('"');
}

void serialize_json(std::string &out, const JsonVal &v) {
    if (std::holds_alternative<std::monostate>(v.data)) {
        out.append("null");
    } else if (const auto *bv = std::get_if<bool>(&v.data)) {
        out.append(*bv ? "true" : "false");
    } else if (const auto *iv = std::get_if<int64_t>(&v.data)) {
        append_i64(out, *iv);
    } else if (const auto *sv = std::get_if<std::string>(&v.data)) {
        serialize_str(out, *sv);
    } else if (const auto *av = std::get_if<JsonVal::Arr>(&v.data)) {
        out.push_back('[');
        for (size_t i = 0; i < av->size(); i++) {
            if (i > 0) out.push_back(',');
            serialize_json(out, (*av)[i]);
        }
        out.push_back(']');
    } else if (const auto *ov = std::get_if<JsonVal::Obj>(&v.data)) {
        out.push_back('{');
        for (size_t i = 0; i < ov->size(); i++) {
            if (i > 0) out.push_back(',');
            serialize_str(out, (*ov)[i].first);
            out.push_back(':');
            serialize_json(out, (*ov)[i].second);
        }
        out.push_back('}');
    }
}

uint64_t fnv1a_64(std::string_view data) {
    uint64_t h = FNV_OFFSET;
    for (unsigned char c : data) {
        h = (h ^ static_cast<uint64_t>(c)) * FNV_PRIME;
    }
    return h;
}

} // namespace

int main(int argc, char **argv) {
    long long n_arg = (argc > 1) ? std::atoll(argv[1]) : 50LL;
    if (n_arg < 0) {
        return 1;
    }

    std::string s1 = generate_json(static_cast<int64_t>(n_arg));

    Parser parser(s1);
    auto ast = parser.parse_value();
    parser.skip_ws();
    if (!ast || !parser.at_end()) {
        return 1;
    }

    uint64_t node_count = 0;
    uint64_t int_sum = 0;
    walk_ast(*ast, node_count, int_sum);

    std::string s2;
    s2.reserve(s1.size());
    serialize_json(s2, *ast);

    if (s2 != s1) {
        return 1;
    }

    uint64_t hash = fnv1a_64(s2);
    std::printf("%zu %" PRIu64 " %" PRIu64 " %016" PRIx64 "\n",
                s2.size(), node_count, int_sum, hash);
    return 0;
}
