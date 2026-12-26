#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define LINE_LEN 60
#define IO_BUF_CAP 65536

typedef struct {
    unsigned char *data;
    size_t len;
    size_t cap;
} ByteBuf;

typedef struct {
    unsigned char buf[IO_BUF_CAP];
    size_t len;
} OutBuf;

static int buf_reserve(ByteBuf *b, size_t need) {
    if (need <= b->cap) {
        return 1;
    }
    size_t new_cap = (b->cap == 0) ? 4096 : b->cap;
    while (new_cap < need) {
        new_cap *= 2;
    }
    unsigned char *p = (unsigned char *)realloc(b->data, new_cap);
    if (!p) {
        return 0;
    }
    b->data = p;
    b->cap = new_cap;
    return 1;
}

static int buf_push(ByteBuf *b, unsigned char c) {
    if (b->len == b->cap && !buf_reserve(b, b->len + 1)) {
        return 0;
    }
    b->data[b->len++] = c;
    return 1;
}

static void out_flush(OutBuf *o) {
    if (o->len > 0) {
        fwrite(o->buf, 1, o->len, stdout);
        o->len = 0;
    }
}

static void out_write(OutBuf *o, const unsigned char *data, size_t n) {
    if (o->len + n > IO_BUF_CAP) {
        out_flush(o);
        if (n >= IO_BUF_CAP) {
            fwrite(data, 1, n, stdout);
            return;
        }
    }
    memcpy(o->buf + o->len, data, n);
    o->len += n;
}

static void flush_section(OutBuf *o, ByteBuf *hdr, ByteBuf *seq) {
    if (hdr->len == 0 && seq->len == 0) {
        return;
    }
    if (hdr->len > 0) {
        out_write(o, hdr->data, hdr->len);
    }
    unsigned char line[LINE_LEN + 1];
    size_t rem = seq->len;
    while (rem > 0) {
        size_t m = (rem >= LINE_LEN) ? LINE_LEN : rem;
        for (size_t i = 0; i < m; i++) {
            line[i] = seq->data[rem - 1 - i];
        }
        line[m] = '\n';
        out_write(o, line, m + 1);
        rem -= m;
    }
    hdr->len = 0;
    seq->len = 0;
}

int main(void) {
    unsigned char comp[256];
    for (int i = 0; i < 256; i++) {
        comp[i] = (unsigned char)i;
    }
    static const char from[] = "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy";
    static const char to[]   = "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR";
    for (size_t i = 0; from[i] != '\0'; i++) {
        comp[(unsigned char)from[i]] = (unsigned char)to[i];
    }

    unsigned char *in_buf = (unsigned char *)malloc(IO_BUF_CAP);
    OutBuf *out = (OutBuf *)malloc(sizeof(OutBuf));
    if (!in_buf || !out) {
        free(in_buf);
        free(out);
        return 1;
    }
    out->len = 0;

    ByteBuf hdr = {NULL, 0, 0};
    ByteBuf seq = {NULL, 0, 0};
    int at_bol = 1;
    int in_header = 0;

    size_t nread;
    while ((nread = fread(in_buf, 1, IO_BUF_CAP, stdin)) > 0) {
        for (size_t i = 0; i < nread; i++) {
            unsigned char c = in_buf[i];
            if (in_header) {
                if (!buf_push(&hdr, c)) {
                    goto oom;
                }
                if (c == '\n') {
                    in_header = 0;
                    at_bol = 1;
                }
            } else if (at_bol && c == '>') {
                flush_section(out, &hdr, &seq);
                in_header = 1;
                at_bol = 0;
                if (!buf_push(&hdr, c)) {
                    goto oom;
                }
            } else if (c == '\n') {
                at_bol = 1;
            } else if (c == '\r') {
                continue;
            } else {
                at_bol = 0;
                if (!buf_push(&seq, comp[c])) {
                    goto oom;
                }
            }
        }
    }

    flush_section(out, &hdr, &seq);
    out_flush(out);

    free(hdr.data);
    free(seq.data);
    free(in_buf);
    free(out);
    return 0;

oom:
    free(hdr.data);
    free(seq.data);
    free(in_buf);
    free(out);
    return 1;
}
