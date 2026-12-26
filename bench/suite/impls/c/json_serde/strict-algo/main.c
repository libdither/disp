#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define FNV_OFFSET 0xCBF29CE484222325ULL
#define FNV_PRIME 1099511628211ULL

typedef struct {
    char *data;
    size_t len;
    size_t cap;
} StrBuf;

static int sb_reserve(StrBuf *sb, size_t need) {
    if (need <= sb->cap) {
        return 1;
    }
    size_t new_cap = (sb->cap == 0) ? 4096 : sb->cap;
    while (new_cap < need) {
        new_cap *= 2;
    }
    char *p = (char *)realloc(sb->data, new_cap);
    if (!p) {
        return 0;
    }
    sb->data = p;
    sb->cap = new_cap;
    return 1;
}

static int sb_push_char(StrBuf *sb, char c) {
    if (!sb_reserve(sb, sb->len + 1)) {
        return 0;
    }
    sb->data[sb->len++] = c;
    return 1;
}

static int sb_push_bytes(StrBuf *sb, const char *s, size_t n) {
    if (!sb_reserve(sb, sb->len + n)) {
        return 0;
    }
    memcpy(sb->data + sb->len, s, n);
    sb->len += n;
    return 1;
}

static int sb_push_str(StrBuf *sb, const char *s) {
    return sb_push_bytes(sb, s, strlen(s));
}

static int sb_push_i64(StrBuf *sb, int64_t v) {
    char tmp[32];
    int n = snprintf(tmp, sizeof(tmp), "%" PRId64, v);
    if (n < 0) {
        return 0;
    }
    return sb_push_bytes(sb, tmp, (size_t)n);
}

static int generate_json(StrBuf *sb, int64_t n) {
    if (!sb_push_str(sb, "{\"items\":[")) return 0;
    for (int64_t i = 0; i < n; i++) {
        if (i > 0 && !sb_push_char(sb, ',')) return 0;
        if (!sb_push_str(sb, "{\"id\":")) return 0;
        if (!sb_push_i64(sb, i)) return 0;
        if (!sb_push_str(sb, (i % 2 == 0) ? ",\"active\":true,\"name\":\"item_"
                                          : ",\"active\":false,\"name\":\"item_")) return 0;
        if (!sb_push_i64(sb, i)) return 0;
        if (!sb_push_str(sb, "\",\"tags\":[")) return 0;
        if (!sb_push_i64(sb, i % 7)) return 0;
        if (!sb_push_char(sb, ',')) return 0;
        if (!sb_push_i64(sb, (i + 1) % 7)) return 0;
        if (!sb_push_char(sb, ',')) return 0;
        if (!sb_push_i64(sb, (i + 2) % 7)) return 0;
        if (!sb_push_str(sb, "],\"meta\":{\"score\":")) return 0;
        if (!sb_push_i64(sb, (i * 37 + 11) % 10000)) return 0;
        if (!sb_push_str(sb, ",\"opt\":")) return 0;
        if (i % 5 == 0) {
            if (!sb_push_str(sb, "null")) return 0;
        } else {
            if (!sb_push_i64(sb, (i * 17 + 3) % 1000)) return 0;
        }
        if (!sb_push_str(sb, "}}")) return 0;
    }
    if (!sb_push_str(sb, "],\"count\":")) return 0;
    if (!sb_push_i64(sb, n)) return 0;
    if (!sb_push_char(sb, '}')) return 0;
    return 1;
}

typedef enum {
    J_NULL,
    J_BOOL,
    J_INT,
    J_STR,
    J_ARR,
    J_OBJ
} JsonKind;

typedef struct JsonVal JsonVal;
typedef struct JsonPair JsonPair;

struct JsonPair {
    char *key;
    size_t key_len;
    JsonVal *val;
};

struct JsonVal {
    JsonKind kind;
    union {
        int bval;
        int64_t ival;
        struct {
            char *data;
            size_t len;
        } sval;
        struct {
            JsonVal **items;
            size_t len;
            size_t cap;
        } aval;
        struct {
            JsonPair *pairs;
            size_t len;
            size_t cap;
        } oval;
    } u;
};

static void json_free(JsonVal *v) {
    if (!v) {
        return;
    }
    switch (v->kind) {
        case J_NULL:
        case J_BOOL:
        case J_INT:
            break;
        case J_STR:
            free(v->u.sval.data);
            break;
        case J_ARR:
            for (size_t i = 0; i < v->u.aval.len; i++) {
                json_free(v->u.aval.items[i]);
            }
            free(v->u.aval.items);
            break;
        case J_OBJ:
            for (size_t i = 0; i < v->u.oval.len; i++) {
                free(v->u.oval.pairs[i].key);
                json_free(v->u.oval.pairs[i].val);
            }
            free(v->u.oval.pairs);
            break;
    }
    free(v);
}

typedef struct {
    const char *s;
    size_t len;
    size_t pos;
} Parser;

static void skip_ws(Parser *p) {
    while (p->pos < p->len) {
        char c = p->s[p->pos];
        if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
            p->pos++;
        } else {
            break;
        }
    }
}

static JsonVal *parse_value(Parser *p);

static int parse_raw_string(Parser *p, char **out_data, size_t *out_len) {
    if (p->pos >= p->len || p->s[p->pos] != '"') {
        return 0;
    }
    p->pos++;
    size_t start = p->pos;
    while (p->pos < p->len) {
        char c = p->s[p->pos];
        if (c == '"') {
            size_t slen = p->pos - start;
            char *buf = (char *)malloc(slen + 1);
            if (!buf) {
                return 0;
            }
            if (slen > 0) {
                memcpy(buf, p->s + start, slen);
            }
            buf[slen] = '\0';
            p->pos++;
            *out_data = buf;
            *out_len = slen;
            return 1;
        }
        if (c == '\\') {
            break;
        }
        p->pos++;
    }
    if (p->pos >= p->len) {
        return 0;
    }

    size_t cap = (p->pos - start) + 32;
    char *buf = (char *)malloc(cap);
    if (!buf) {
        return 0;
    }
    size_t slen = p->pos - start;
    if (slen > 0) {
        memcpy(buf, p->s + start, slen);
    }

    while (p->pos < p->len) {
        char c = p->s[p->pos++];
        if (c == '"') {
            buf[slen] = '\0';
            *out_data = buf;
            *out_len = slen;
            return 1;
        }
        if (c == '\\') {
            if (p->pos >= p->len) {
                free(buf);
                return 0;
            }
            char esc = p->s[p->pos++];
            switch (esc) {
                case '"': c = '"'; break;
                case '\\': c = '\\'; break;
                case '/': c = '/'; break;
                case 'b': c = '\b'; break;
                case 'f': c = '\f'; break;
                case 'n': c = '\n'; break;
                case 'r': c = '\r'; break;
                case 't': c = '\t'; break;
                default:
                    free(buf);
                    return 0;
            }
        }
        if (slen + 2 > cap) {
            cap *= 2;
            char *nb = (char *)realloc(buf, cap);
            if (!nb) {
                free(buf);
                return 0;
            }
            buf = nb;
        }
        buf[slen++] = c;
    }
    free(buf);
    return 0;
}

static JsonVal *parse_string(Parser *p) {
    char *data = NULL;
    size_t len = 0;
    if (!parse_raw_string(p, &data, &len)) {
        return NULL;
    }
    JsonVal *v = (JsonVal *)malloc(sizeof(JsonVal));
    if (!v) {
        free(data);
        return NULL;
    }
    v->kind = J_STR;
    v->u.sval.data = data;
    v->u.sval.len = len;
    return v;
}

static JsonVal *parse_int(Parser *p) {
    int neg = 0;
    if (p->pos < p->len && p->s[p->pos] == '-') {
        neg = 1;
        p->pos++;
    }
    if (p->pos >= p->len || p->s[p->pos] < '0' || p->s[p->pos] > '9') {
        return NULL;
    }
    uint64_t mag = 0;
    while (p->pos < p->len && p->s[p->pos] >= '0' && p->s[p->pos] <= '9') {
        mag = mag * 10ULL + (uint64_t)(p->s[p->pos] - '0');
        p->pos++;
    }
    JsonVal *v = (JsonVal *)malloc(sizeof(JsonVal));
    if (!v) {
        return NULL;
    }
    v->kind = J_INT;
    v->u.ival = neg ? -(int64_t)mag : (int64_t)mag;
    return v;
}

static JsonVal *parse_array(Parser *p) {
    p->pos++; // skip '['
    JsonVal *v = (JsonVal *)malloc(sizeof(JsonVal));
    if (!v) {
        return NULL;
    }
    v->kind = J_ARR;
    v->u.aval.items = NULL;
    v->u.aval.len = 0;
    v->u.aval.cap = 0;

    skip_ws(p);
    if (p->pos < p->len && p->s[p->pos] == ']') {
        p->pos++;
        return v;
    }

    for (;;) {
        skip_ws(p);
        JsonVal *elem = parse_value(p);
        if (!elem) {
            json_free(v);
            return NULL;
        }
        if (v->u.aval.len == v->u.aval.cap) {
            size_t new_cap = (v->u.aval.cap == 0) ? 4 : v->u.aval.cap * 2;
            JsonVal **ni = (JsonVal **)realloc(v->u.aval.items, new_cap * sizeof(JsonVal *));
            if (!ni) {
                json_free(elem);
                json_free(v);
                return NULL;
            }
            v->u.aval.items = ni;
            v->u.aval.cap = new_cap;
        }
        v->u.aval.items[v->u.aval.len++] = elem;

        skip_ws(p);
        if (p->pos >= p->len) {
            json_free(v);
            return NULL;
        }
        if (p->s[p->pos] == ',') {
            p->pos++;
        } else if (p->s[p->pos] == ']') {
            p->pos++;
            return v;
        } else {
            json_free(v);
            return NULL;
        }
    }
}

static JsonVal *parse_object(Parser *p) {
    p->pos++; // skip '{'
    JsonVal *v = (JsonVal *)malloc(sizeof(JsonVal));
    if (!v) {
        return NULL;
    }
    v->kind = J_OBJ;
    v->u.oval.pairs = NULL;
    v->u.oval.len = 0;
    v->u.oval.cap = 0;

    skip_ws(p);
    if (p->pos < p->len && p->s[p->pos] == '}') {
        p->pos++;
        return v;
    }

    for (;;) {
        skip_ws(p);
        char *key = NULL;
        size_t key_len = 0;
        if (!parse_raw_string(p, &key, &key_len)) {
            json_free(v);
            return NULL;
        }
        skip_ws(p);
        if (p->pos >= p->len || p->s[p->pos] != ':') {
            free(key);
            json_free(v);
            return NULL;
        }
        p->pos++;
        skip_ws(p);
        JsonVal *val = parse_value(p);
        if (!val) {
            free(key);
            json_free(v);
            return NULL;
        }
        if (v->u.oval.len == v->u.oval.cap) {
            size_t new_cap = (v->u.oval.cap == 0) ? 4 : v->u.oval.cap * 2;
            JsonPair *np = (JsonPair *)realloc(v->u.oval.pairs, new_cap * sizeof(JsonPair));
            if (!np) {
                free(key);
                json_free(val);
                json_free(v);
                return NULL;
            }
            v->u.oval.pairs = np;
            v->u.oval.cap = new_cap;
        }
        v->u.oval.pairs[v->u.oval.len].key = key;
        v->u.oval.pairs[v->u.oval.len].key_len = key_len;
        v->u.oval.pairs[v->u.oval.len].val = val;
        v->u.oval.len++;

        skip_ws(p);
        if (p->pos >= p->len) {
            json_free(v);
            return NULL;
        }
        if (p->s[p->pos] == ',') {
            p->pos++;
        } else if (p->s[p->pos] == '}') {
            p->pos++;
            return v;
        } else {
            json_free(v);
            return NULL;
        }
    }
}

static JsonVal *parse_value(Parser *p) {
    skip_ws(p);
    if (p->pos >= p->len) {
        return NULL;
    }
    char c = p->s[p->pos];
    if (c == '{') return parse_object(p);
    if (c == '[') return parse_array(p);
    if (c == '"') return parse_string(p);
    if (c == '-' || (c >= '0' && c <= '9')) return parse_int(p);
    if (c == 'n' && p->pos + 4 <= p->len && memcmp(p->s + p->pos, "null", 4) == 0) {
        p->pos += 4;
        JsonVal *v = (JsonVal *)malloc(sizeof(JsonVal));
        if (v) v->kind = J_NULL;
        return v;
    }
    if (c == 't' && p->pos + 4 <= p->len && memcmp(p->s + p->pos, "true", 4) == 0) {
        p->pos += 4;
        JsonVal *v = (JsonVal *)malloc(sizeof(JsonVal));
        if (v) {
            v->kind = J_BOOL;
            v->u.bval = 1;
        }
        return v;
    }
    if (c == 'f' && p->pos + 5 <= p->len && memcmp(p->s + p->pos, "false", 5) == 0) {
        p->pos += 5;
        JsonVal *v = (JsonVal *)malloc(sizeof(JsonVal));
        if (v) {
            v->kind = J_BOOL;
            v->u.bval = 0;
        }
        return v;
    }
    return NULL;
}

static void walk_ast(const JsonVal *v, uint64_t *node_count, uint64_t *int_sum) {
    (*node_count)++;
    switch (v->kind) {
        case J_NULL:
        case J_BOOL:
        case J_STR:
            break;
        case J_INT:
            *int_sum += (uint64_t)v->u.ival;
            break;
        case J_ARR:
            for (size_t i = 0; i < v->u.aval.len; i++) {
                walk_ast(v->u.aval.items[i], node_count, int_sum);
            }
            break;
        case J_OBJ:
            for (size_t i = 0; i < v->u.oval.len; i++) {
                walk_ast(v->u.oval.pairs[i].val, node_count, int_sum);
            }
            break;
    }
}

static int serialize_str(StrBuf *sb, const char *s, size_t len) {
    if (!sb_push_char(sb, '"')) return 0;
    for (size_t i = 0; i < len; i++) {
        char c = s[i];
        switch (c) {
            case '"': if (!sb_push_bytes(sb, "\\\"", 2)) return 0; break;
            case '\\': if (!sb_push_bytes(sb, "\\\\", 2)) return 0; break;
            case '\b': if (!sb_push_bytes(sb, "\\b", 2)) return 0; break;
            case '\f': if (!sb_push_bytes(sb, "\\f", 2)) return 0; break;
            case '\n': if (!sb_push_bytes(sb, "\\n", 2)) return 0; break;
            case '\r': if (!sb_push_bytes(sb, "\\r", 2)) return 0; break;
            case '\t': if (!sb_push_bytes(sb, "\\t", 2)) return 0; break;
            default: if (!sb_push_char(sb, c)) return 0; break;
        }
    }
    return sb_push_char(sb, '"');
}

static int serialize_json(StrBuf *sb, const JsonVal *v) {
    switch (v->kind) {
        case J_NULL:
            return sb_push_bytes(sb, "null", 4);
        case J_BOOL:
            return v->u.bval ? sb_push_bytes(sb, "true", 4) : sb_push_bytes(sb, "false", 5);
        case J_INT:
            return sb_push_i64(sb, v->u.ival);
        case J_STR:
            return serialize_str(sb, v->u.sval.data, v->u.sval.len);
        case J_ARR:
            if (!sb_push_char(sb, '[')) return 0;
            for (size_t i = 0; i < v->u.aval.len; i++) {
                if (i > 0 && !sb_push_char(sb, ',')) return 0;
                if (!serialize_json(sb, v->u.aval.items[i])) return 0;
            }
            return sb_push_char(sb, ']');
        case J_OBJ:
            if (!sb_push_char(sb, '{')) return 0;
            for (size_t i = 0; i < v->u.oval.len; i++) {
                if (i > 0 && !sb_push_char(sb, ',')) return 0;
                if (!serialize_str(sb, v->u.oval.pairs[i].key, v->u.oval.pairs[i].key_len)) return 0;
                if (!sb_push_char(sb, ':')) return 0;
                if (!serialize_json(sb, v->u.oval.pairs[i].val)) return 0;
            }
            return sb_push_char(sb, '}');
    }
    return 0;
}

static uint64_t fnv1a_64(const char *data, size_t len) {
    uint64_t h = FNV_OFFSET;
    for (size_t i = 0; i < len; i++) {
        h = (h ^ (uint64_t)(unsigned char)data[i]) * FNV_PRIME;
    }
    return h;
}

int main(int argc, char **argv) {
    long long n_arg = (argc > 1) ? atoll(argv[1]) : 50LL;
    if (n_arg < 0) {
        return 1;
    }

    StrBuf s1 = {NULL, 0, 0};
    if (!generate_json(&s1, (int64_t)n_arg)) {
        free(s1.data);
        return 1;
    }

    Parser parser;
    parser.s = s1.data;
    parser.len = s1.len;
    parser.pos = 0;

    JsonVal *ast = parse_value(&parser);
    skip_ws(&parser);
    if (!ast || parser.pos != parser.len) {
        json_free(ast);
        free(s1.data);
        return 1;
    }

    uint64_t node_count = 0;
    uint64_t int_sum = 0;
    walk_ast(ast, &node_count, &int_sum);

    StrBuf s2 = {NULL, 0, 0};
    if (!sb_reserve(&s2, s1.len) || !serialize_json(&s2, ast)) {
        free(s2.data);
        json_free(ast);
        free(s1.data);
        return 1;
    }

    if (s2.len != s1.len || memcmp(s2.data, s1.data, s1.len) != 0) {
        free(s2.data);
        json_free(ast);
        free(s1.data);
        return 1;
    }

    uint64_t hash = fnv1a_64(s2.data, s2.len);
    printf("%zu %" PRIu64 " %" PRIu64 " %016" PRIx64 "\n",
           s2.len, node_count, int_sum, hash);

    free(s2.data);
    json_free(ast);
    free(s1.data);
    return 0;
}
