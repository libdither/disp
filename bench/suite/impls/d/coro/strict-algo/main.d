import std.array : appender;
import std.conv : to;
import std.format : formattedWrite;
import std.stdio : write;

final class Stage {
    uint prime;
    Stage next;
    this(uint p) @safe pure nothrow {
        prime = p;
    }
}

void main(string[] args) @safe {
    int n = (args.length > 1) ? to!int(args[1]) : 100;
    if (n <= 0) return;

    Stage head = null;
    Stage tail = null;
    int found = 0;
    uint cand = 2;

    auto buf = appender!string();
    buf.reserve(cast(size_t) n * 6);
    while (found < n) {
        bool passed = true;
        for (Stage cur = head; cur !is null; cur = cur.next) {
            if (cand % cur.prime == 0) {
                passed = false;
                break;
            }
        }
        if (passed) {
            formattedWrite(buf, "%u\n", cand);
            auto node = new Stage(cand);
            if (tail !is null) {
                tail.next = node;
            } else {
                head = node;
            }
            tail = node;
            found++;
        }
        cand++;
    }
    write(buf.data);
}
