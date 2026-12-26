import std.conv : to;
import std.stdio : writefln;

struct BigUint {
    uint[] limbs;
    size_t len = 0;

    void ensure(size_t need) @safe pure nothrow {
        if (limbs.length < need) {
            size_t newCap = (limbs.length == 0) ? 64 : limbs.length * 2;
            while (newCap < need) {
                newCap *= 2;
            }
            limbs.length = newCap;
        }
    }

    void trim() @safe pure nothrow @nogc {
        while (len > 0 && limbs[len - 1] == 0) {
            len--;
        }
    }

    void setU32(uint v) @safe pure nothrow {
        if (v == 0) {
            len = 0;
        } else {
            ensure(1);
            limbs[0] = v;
            len = 1;
        }
    }
}

int cmpBig(const ref BigUint a, const ref BigUint b) @safe pure nothrow @nogc {
    if (a.len != b.len) {
        return (a.len < b.len) ? -1 : 1;
    }
    for (size_t i = a.len; i > 0; i--) {
        uint av = a.limbs[i - 1];
        uint bv = b.limbs[i - 1];
        if (av != bv) {
            return (av < bv) ? -1 : 1;
        }
    }
    return 0;
}

void mulU32InPlace(ref BigUint a, uint m) @safe pure nothrow {
    if (a.len == 0 || m == 0) {
        a.len = 0;
        return;
    }
    ulong carry = 0;
    foreach (i; 0 .. a.len) {
        ulong prod = cast(ulong) a.limbs[i] * m + carry;
        a.limbs[i] = cast(uint) prod;
        carry = prod >> 32;
    }
    if (carry != 0) {
        a.ensure(a.len + 1);
        a.limbs[a.len++] = cast(uint) carry;
    }
}

void copyMulU32(ref BigUint dst, const ref BigUint src, uint m) @safe pure nothrow {
    if (src.len == 0 || m == 0) {
        dst.len = 0;
        return;
    }
    dst.ensure(src.len + 1);
    ulong carry = 0;
    foreach (i; 0 .. src.len) {
        ulong prod = cast(ulong) src.limbs[i] * m + carry;
        dst.limbs[i] = cast(uint) prod;
        carry = prod >> 32;
    }
    dst.len = src.len;
    if (carry != 0) {
        dst.limbs[dst.len++] = cast(uint) carry;
    }
}

void addMagInPlace(ref BigUint a, const ref BigUint b) @safe pure nothrow {
    const size_t maxLen = (a.len > b.len) ? a.len : b.len;
    if (maxLen == 0) {
        return;
    }
    a.ensure(maxLen + 1);
    ulong carry = 0;
    foreach (i; 0 .. maxLen) {
        ulong av = (i < a.len) ? a.limbs[i] : 0;
        ulong bv = (i < b.len) ? b.limbs[i] : 0;
        ulong s = av + bv + carry;
        a.limbs[i] = cast(uint) s;
        carry = s >> 32;
    }
    a.len = maxLen;
    if (carry != 0) {
        a.limbs[a.len++] = cast(uint) carry;
    }
}

/// Computes dst = a - b assuming a >= b. dst may alias a or b.
void subMag(ref BigUint dst, const ref BigUint a, const ref BigUint b) @safe pure nothrow {
    dst.ensure(a.len);
    ulong borrow = 0;
    foreach (i; 0 .. a.len) {
        ulong av = a.limbs[i];
        ulong bv = ((i < b.len) ? cast(ulong) b.limbs[i] : 0UL) + borrow;
        if (av < bv) {
            dst.limbs[i] = cast(uint) ((av + (1UL << 32)) - bv);
            borrow = 1;
        } else {
            dst.limbs[i] = cast(uint) (av - bv);
            borrow = 0;
        }
    }
    dst.len = a.len;
    dst.trim();
}

/// Computes a -= b * q assuming a >= b * q.
void subMulU32InPlace(ref BigUint a, const ref BigUint b, uint q) @safe pure nothrow @nogc {
    ulong mulCarry = 0;
    ulong borrow = 0;
    foreach (i; 0 .. a.len) {
        ulong p = ((i < b.len) ? cast(ulong) b.limbs[i] : 0UL) * q + mulCarry;
        ulong subLo = p & 0xFFFF_FFFFUL;
        mulCarry = p >> 32;

        ulong av = a.limbs[i];
        ulong subTot = subLo + borrow;
        if (av < subTot) {
            a.limbs[i] = cast(uint) ((av + (1UL << 32)) - subTot);
            borrow = 1;
        } else {
            a.limbs[i] = cast(uint) (av - subTot);
            borrow = 0;
        }
    }
    a.trim();
}

void accAddSigned(ref BigUint acc, ref bool accNeg, const ref BigUint term, bool termNeg) @safe pure nothrow {
    if (term.len == 0) {
        return;
    }
    if (acc.len == 0) {
        acc.ensure(term.len);
        acc.limbs[0 .. term.len] = term.limbs[0 .. term.len];
        acc.len = term.len;
        accNeg = termNeg;
        return;
    }
    if (accNeg == termNeg) {
        addMagInPlace(acc, term);
    } else {
        int c = cmpBig(acc, term);
        if (c == 0) {
            acc.len = 0;
            accNeg = false;
        } else if (c > 0) {
            subMag(acc, acc, term);
        } else {
            subMag(acc, term, acc);
            accNeg = termNeg;
        }
    }
}

uint extractDigit(
    ref BigUint tmp,
    const ref BigUint num,
    const ref BigUint acc,
    const ref BigUint den,
    uint nth
) @safe pure nothrow {
    copyMulU32(tmp, num, nth);
    addMagInPlace(tmp, acc);

    uint q = 0;
    while (cmpBig(tmp, den) >= 0) {
        ulong step = 1;
        if (tmp.len == den.len) {
            ulong th = tmp.limbs[den.len - 1];
            ulong dh = cast(ulong) den.limbs[den.len - 1] + 1UL;
            step = th / dh;
        } else if (tmp.len == den.len + 1) {
            ulong th = (cast(ulong) tmp.limbs[den.len] << 32) | tmp.limbs[den.len - 1];
            ulong dh = cast(ulong) den.limbs[den.len - 1] + 1UL;
            step = th / dh;
        }
        if (step <= 1) {
            subMag(tmp, tmp, den);
            q += 1;
        } else {
            if (step > uint.max) {
                step = uint.max;
            }
            subMulU32InPlace(tmp, den, cast(uint) step);
            q += cast(uint) step;
        }
    }
    return q;
}

void main(string[] args) @safe {
    size_t n = (args.length > 1) ? to!size_t(args[1]) : 30;

    BigUint acc;
    bool accNeg = false;
    BigUint den;
    BigUint num;
    BigUint tmp;
    den.setU32(1);
    num.setU32(1);

    uint k = 0;
    size_t emitted = 0;
    size_t col = 0;
    char[10] line;

    while (emitted < n) {
        // next_term
        k++;
        uint k2 = 2 * k + 1;
        copyMulU32(tmp, num, 2);
        accAddSigned(acc, accNeg, tmp, false);
        mulU32InPlace(acc, k2);
        if (acc.len == 0) {
            accNeg = false;
        }
        mulU32InPlace(den, k2);
        mulU32InPlace(num, k);

        if (accNeg || cmpBig(acc, num) < 0) {
            continue;
        }

        uint d3 = extractDigit(tmp, num, acc, den, 3);
        uint d4 = extractDigit(tmp, num, acc, den, 4);
        if (d3 != d4) {
            continue;
        }

        line[col++] = cast(char) ('0' + d3);
        emitted++;
        if (col == 10) {
            writefln("%s\t:%d", line[0 .. 10], emitted);
            col = 0;
        }

        // elim_digit
        copyMulU32(tmp, den, d3);
        accAddSigned(acc, accNeg, tmp, true);
        mulU32InPlace(acc, 10);
        if (acc.len == 0) {
            accNeg = false;
        }
        mulU32InPlace(num, 10);
    }

    if (col > 0) {
        foreach (p; col .. 10) {
            line[p] = ' ';
        }
        writefln("%s\t:%d", line[0 .. 10], emitted);
    }
}
