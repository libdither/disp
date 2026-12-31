package main

import (
	"fmt"
	"os"
	"strconv"
)

func argument() int {
	if len(os.Args) < 2 {
		return 500
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil || n <= 0 {
		panic("expected positive N")
	}
	return n
}

const (
	PUSH = iota
	ADD
	SUB
	MUL
	MOD
	XOR
	DUP
	SWAP
	LOAD
	STORE
	JMP
	JZ
	CALL
	RET
	HALT
)

type instruction struct {
	op  byte
	arg int
}

var program = []instruction{
	{LOAD, 0}, {JZ, 8}, {CALL, 10}, {LOAD, 0}, {PUSH, 1}, {SUB, 0}, {STORE, 0}, {JMP, 0},
	{LOAD, 3}, {HALT, 0},
	{LOAD, 1}, {LOAD, 2}, {DUP, 0}, {STORE, 1}, {ADD, 0}, {DUP, 0}, {STORE, 2},
	{PUSH, 65521}, {MOD, 0}, {LOAD, 3}, {PUSH, 1000003}, {MUL, 0}, {SWAP, 0}, {XOR, 0}, {STORE, 3}, {RET, 0},
}

func main() {
	locals := [4]uint64{uint64(argument()), 0, 1, 0}
	var stack [8]uint64
	var calls [8]int
	pc, sp, rp, steps := 0, 0, 0, 0
	for {
		ins := program[pc]
		pc++
		steps++
		switch ins.op {
		case PUSH:
			stack[sp] = uint64(ins.arg)
			sp++
		case ADD:
			sp--
			stack[sp-1] += stack[sp]
		case SUB:
			sp--
			stack[sp-1] -= stack[sp]
		case MUL:
			sp--
			stack[sp-1] *= stack[sp]
		case MOD:
			sp--
			stack[sp-1] %= stack[sp]
		case XOR:
			sp--
			stack[sp-1] ^= stack[sp]
		case DUP:
			stack[sp] = stack[sp-1]
			sp++
		case SWAP:
			stack[sp-1], stack[sp-2] = stack[sp-2], stack[sp-1]
		case LOAD:
			stack[sp] = locals[ins.arg]
			sp++
		case STORE:
			sp--
			locals[ins.arg] = stack[sp]
		case JMP:
			pc = ins.arg
		case JZ:
			sp--
			if stack[sp] == 0 {
				pc = ins.arg
			}
		case CALL:
			calls[rp] = pc
			rp++
			pc = ins.arg
		case RET:
			rp--
			pc = calls[rp]
		case HALT:
			fmt.Printf("%d %016x\n", steps, stack[sp-1])
			return
		}
	}
}
