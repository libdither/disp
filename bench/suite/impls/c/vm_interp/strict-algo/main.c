#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>

enum Opcode {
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
  HALT
};
typedef struct {
  uint8_t op;
  uint32_t arg;
} Instruction;
static const Instruction program[] = {
    {LOAD, 0},       {JZ, 8},    {CALL, 10},    {LOAD, 0},  {PUSH, 1},
    {SUB, 0},        {STORE, 0}, {JMP, 0},      {LOAD, 3},  {HALT, 0},
    {LOAD, 1},       {LOAD, 2},  {DUP, 0},      {STORE, 1}, {ADD, 0},
    {DUP, 0},        {STORE, 2}, {PUSH, 65521}, {MOD, 0},   {LOAD, 3},
    {PUSH, 1000003}, {MUL, 0},   {SWAP, 0},     {XOR, 0},   {STORE, 3},
    {RET, 0}};
int main(int argc, char **argv) {
  uint64_t n = argc > 1 ? strtoull(argv[1], NULL, 10) : 500;
  uint64_t locals[] = {n, 0, 1, 0}, stack[8], steps = 0;
  unsigned pc = 0, sp = 0, rp = 0, calls[8];
  for (;;) {
    Instruction ins = program[pc++];
    unsigned arg = ins.arg;
    uint64_t tmp;
    steps++;
    switch (ins.op) {
    case PUSH:
      stack[sp++] = arg;
      break;
    case ADD:
      sp--;
      stack[sp - 1] += stack[sp];
      break;
    case SUB:
      sp--;
      stack[sp - 1] -= stack[sp];
      break;
    case MUL:
      sp--;
      stack[sp - 1] *= stack[sp];
      break;
    case MOD:
      sp--;
      stack[sp - 1] %= stack[sp];
      break;
    case XOR:
      sp--;
      stack[sp - 1] ^= stack[sp];
      break;
    case DUP:
      stack[sp] = stack[sp - 1];
      sp++;
      break;
    case SWAP:
      tmp = stack[sp - 1];
      stack[sp - 1] = stack[sp - 2];
      stack[sp - 2] = tmp;
      break;
    case LOAD:
      stack[sp++] = locals[arg];
      break;
    case STORE:
      locals[arg] = stack[--sp];
      break;
    case JMP:
      pc = arg;
      break;
    case JZ:
      if (!stack[--sp])
        pc = arg;
      break;
    case CALL:
      calls[rp++] = pc;
      pc = arg;
      break;
    case RET:
      pc = calls[--rp];
      break;
    case HALT:
      printf("%" PRIu64 " %016" PRIx64 "\n", steps, stack[sp - 1]);
      return 0;
    }
  }
}
