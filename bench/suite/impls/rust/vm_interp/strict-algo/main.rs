#[derive(Clone, Copy)]
#[repr(u8)]
enum Op {
    Push(u64),
    Add,
    Sub,
    Mul,
    Mod,
    Xor,
    Dup,
    Swap,
    Load(usize),
    Store(usize),
    Jmp(usize),
    Jz(usize),
    Call(usize),
    Ret,
    Halt,
}
use Op::*;
const PROGRAM: &[Op] = &[
    Load(0),
    Jz(8),
    Call(10),
    Load(0),
    Push(1),
    Sub,
    Store(0),
    Jmp(0),
    Load(3),
    Halt,
    Load(1),
    Load(2),
    Dup,
    Store(1),
    Add,
    Dup,
    Store(2),
    Push(65521),
    Mod,
    Load(3),
    Push(1000003),
    Mul,
    Swap,
    Xor,
    Store(3),
    Ret,
];
fn main() {
    let n: u64 = std::env::args()
        .nth(1)
        .map(|s| s.parse().unwrap())
        .unwrap_or(500);
    let mut locals = [n, 0, 1, 0];
    let mut stack = Vec::with_capacity(8);
    let mut calls = Vec::with_capacity(8);
    let (mut pc, mut steps) = (0usize, 0u64);
    loop {
        let op = PROGRAM[pc];
        pc += 1;
        steps += 1;
        match op {
            Push(x) => stack.push(x),
            Load(i) => stack.push(locals[i]),
            Store(i) => locals[i] = stack.pop().unwrap(),
            Dup => stack.push(*stack.last().unwrap()),
            Swap => {
                let sp = stack.len();
                stack.swap(sp - 1, sp - 2);
            }
            Jmp(addr) => pc = addr,
            Jz(addr) => {
                if stack.pop().unwrap() == 0 {
                    pc = addr
                }
            }
            Call(addr) => {
                calls.push(pc);
                pc = addr;
            }
            Ret => pc = calls.pop().unwrap(),
            Halt => {
                println!("{} {:016x}", steps, stack.last().unwrap());
                break;
            }
            Add | Sub | Mul | Mod | Xor => {
                let b = stack.pop().unwrap();
                let a = stack.pop().unwrap();
                stack.push(match op {
                    Add => a.wrapping_add(b),
                    Sub => a.wrapping_sub(b),
                    Mul => a.wrapping_mul(b),
                    Mod => a % b,
                    Xor => a ^ b,
                    _ => unreachable!(),
                });
            }
        }
    }
}
