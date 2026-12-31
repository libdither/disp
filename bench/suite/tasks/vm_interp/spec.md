# Stack bytecode interpreter

The positive integer argument `N` defaults to 500 iterations. Print `<executed_ops> <top_of_stack_u64_hex>\n` with a decimal instruction count and a zero-padded, lowercase 16-digit result.

## Strict algorithm

Interpret the program below. Start at instruction 0 with empty data and return stacks and locals `[N, 0, 1, 0]`. Count each dispatched opcode once, including HALT. Each instruction occupies one logical address, including any immediate operand. Advance the program counter before executing the instruction.

| Address | Instructions in order |
| --- | --- |
| 0–3 | `LOAD 0`, `JZ 8`, `CALL 10`, `LOAD 0` |
| 4–7 | `PUSH 1`, `SUB`, `STORE 0`, `JMP 0` |
| 8–9 | `LOAD 3`, `HALT` |
| 10–13 | `LOAD 1`, `LOAD 2`, `DUP`, `STORE 1` |
| 14–17 | `ADD`, `DUP`, `STORE 2`, `PUSH 65521` |
| 18–21 | `MOD`, `LOAD 3`, `PUSH 1000003`, `MUL` |
| 22–25 | `SWAP`, `XOR`, `STORE 3`, `RET` |

PUSH pushes an immediate. LOAD pushes a local and STORE pops into a local. DUP copies the top word and SWAP exchanges the top two. Binary operations pop the right operand first, then the left, and push one unsigned 64-bit result. ADD, SUB and MUL wrap modulo 2^64. MOD computes the unsigned remainder and XOR is bitwise exclusive or.

JMP transfers to an absolute address. JZ pops a word and jumps if it is zero. CALL pushes the advanced program counter onto the return stack and jumps. RET pops the return address into the program counter. HALT stops with the hash on top.

The subroutine advances a Fibonacci pair and mixes the new second word into the hash. Only the oracle may evaluate the recurrence and instruction count directly.
