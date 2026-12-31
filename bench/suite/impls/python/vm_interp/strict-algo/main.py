import os
import sys
import time

PUSH, ADD, SUB, MUL, MOD, XOR, DUP, SWAP, LOAD, STORE, JMP, JZ, CALL, RET, HALT = range(
    15
)
MASK = (1 << 64) - 1
PROGRAM = [
    (LOAD, 0),
    (JZ, 8),
    (CALL, 10),
    (LOAD, 0),
    (PUSH, 1),
    (SUB, 0),
    (STORE, 0),
    (JMP, 0),
    (LOAD, 3),
    (HALT, 0),
    (LOAD, 1),
    (LOAD, 2),
    (DUP, 0),
    (STORE, 1),
    (ADD, 0),
    (DUP, 0),
    (STORE, 2),
    (PUSH, 65521),
    (MOD, 0),
    (LOAD, 3),
    (PUSH, 1000003),
    (MUL, 0),
    (SWAP, 0),
    (XOR, 0),
    (STORE, 3),
    (RET, 0),
]


def solve(n):
    locals_ = [n, 0, 1, 0]
    stack, calls = [], []
    pc = steps = 0
    while True:
        op, arg = PROGRAM[pc]
        pc += 1
        steps += 1
        if op == PUSH:
            stack.append(arg)
        elif op == LOAD:
            stack.append(locals_[arg])
        elif op == STORE:
            locals_[arg] = stack.pop()
        elif op == DUP:
            stack.append(stack[-1])
        elif op == SWAP:
            stack[-2], stack[-1] = stack[-1], stack[-2]
        elif op == JMP:
            pc = arg
        elif op == JZ:
            if stack.pop() == 0:
                pc = arg
        elif op == CALL:
            calls.append(pc)
            pc = arg
        elif op == RET:
            pc = calls.pop()
        elif op == HALT:
            return f"{steps} {stack[-1]:016x}\n"
        else:
            b = stack.pop()
            a = stack.pop()
            if op == ADD:
                x = a + b
            elif op == SUB:
                x = a - b
            elif op == MUL:
                x = a * b
            elif op == MOD:
                x = a % b
            elif op == XOR:
                x = a ^ b
            else:
                raise ValueError(op)
            stack.append(x & MASK)


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 500
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = ""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(n)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.write(out)
    else:
        sys.stdout.write(solve(n))


if __name__ == "__main__":
    main()
