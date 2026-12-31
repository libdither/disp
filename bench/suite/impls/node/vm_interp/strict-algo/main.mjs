const [
  PUSH,
  ADD,
  SUB,
  MUL,
  MOD,
  XOR,
  DUP,
  SWAP,
  LOAD,
  STORE,
  JMP,
  JZ,
  CALL,
  RET,
  HALT,
] = Array.from({ length: 15 }, (_, i) => i);
const program = [
  [LOAD, 0],
  [JZ, 8],
  [CALL, 10],
  [LOAD, 0],
  [PUSH, 1n],
  [SUB],
  [STORE, 0],
  [JMP, 0],
  [LOAD, 3],
  [HALT],
  [LOAD, 1],
  [LOAD, 2],
  [DUP],
  [STORE, 1],
  [ADD],
  [DUP],
  [STORE, 2],
  [PUSH, 65521n],
  [MOD],
  [LOAD, 3],
  [PUSH, 1000003n],
  [MUL],
  [SWAP],
  [XOR],
  [STORE, 3],
  [RET],
];
function solve(n) {
  const locals = [BigInt(n), 0n, 1n, 0n], stack = [], calls = [];
  let pc = 0, steps = 0;
  for (;;) {
    const [op, arg] = program[pc++];
    steps++;
    const sp = stack.length;
    switch (op) {
      case PUSH:
        stack.push(arg);
        break;
      case LOAD:
        stack.push(locals[arg]);
        break;
      case STORE:
        locals[arg] = stack.pop();
        break;
      case DUP:
        stack.push(stack[sp - 1]);
        break;
      case SWAP:
        [stack[sp - 2], stack[sp - 1]] = [stack[sp - 1], stack[sp - 2]];
        break;
      case JMP:
        pc = arg;
        break;
      case JZ:
        if (stack.pop() === 0n) pc = arg;
        break;
      case CALL:
        calls.push(pc);
        pc = arg;
        break;
      case RET:
        pc = calls.pop();
        break;
      case HALT:
        return steps + " " + stack[sp - 1].toString(16).padStart(16, "0") +
          "\n";
      default: {
        const b = stack.pop(), a = stack.pop();
        switch (op) {
          case ADD:
            stack.push(BigInt.asUintN(64, a + b));
            break;
          case SUB:
            stack.push(BigInt.asUintN(64, a - b));
            break;
          case MUL:
            stack.push(BigInt.asUintN(64, a * b));
            break;
          case MOD:
            stack.push(a % b);
            break;
          case XOR:
            stack.push(a ^ b);
            break;
          default:
            throw Error("unknown opcode");
        }
      }
    }
  }
}

const arg = process.argv[2];
const n = arg !== undefined && arg !== "" ? parseInt(arg, 10) : 500;
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
if (Number.isInteger(iters) && iters > 0) {
  let out = "";
  for (let i = 0; i < iters; i++) {
    const t0 = process.hrtime.bigint();
    out = solve(n);
    const dt = process.hrtime.bigint() - t0;
    process.stderr.write(`ITER_NS ${dt}\n`);
  }
  process.stdout.write(out);
} else {
  process.stdout.write(solve(n));
}
