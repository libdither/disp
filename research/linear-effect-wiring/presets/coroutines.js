import { build } from '../core/builder.js'
import { LEAF, Fork, bit, nat, list } from '../core/tree.js'
import { preset, reverse } from './common.js'
import { cases } from './linear_lists.js'
import { copyNat } from './arithmetic.js'
import { copyTree } from './trees.js'

// The host always enters with (reply, saved). ReadLine is Leaf and
// Print(x) is (Leaf,x). A read returns Leaf at EOF or (Leaf,line).
const done = (b, answer) => [b.pair(b.leaf(), answer)]
const suspend = (b, request, saved) => [b.pair(b.pair(b.leaf(), request), saved)]
const print = (b, x) => b.pair(b.leaf(), x)

const counter = build(1, (b, input) => {
  const [ack, left, count] = b.untuple(input, 3)
  b.unleaf(ack)
  return b.match(left, [count], done, (b, h, t, count) => {
    const [value, next] = b.box('copy_count', copyNat, count)
    return suspend(b, print(b, value), b.pair(t, b.pair(h, next)))
  })
})

const echo = build(1, (b, input) => {
  const [reply, reading, history] = b.untuple(input, 3)
  return cases(
    b,
    reading,
    [reply, history],
    [
      (b, ack, h) => {
        b.unleaf(ack)
        return suspend(b, b.leaf(), b.pair(b.one(), h))
      },
      (b, reply, h) =>
        b.match(
          reply,
          [h],
          (b, h) => done(b, reverse(b, h)),
          (b, blank, line, h) => {
            const [value, copy] = b.box('save_line', copyTree, line)
            return suspend(b, print(b, value), b.pair(blank, b.pair(copy, h)))
          },
        ),
    ],
  )
})

export const counterStart = (n) => Fork(LEAF, Fork(nat(n), LEAF))
export const echoStart = Fork(LEAF, Fork(LEAF, LEAF))
export const lineReply = (text) => Fork(LEAF, text)
const packet = (req, state) => Fork(Fork(LEAF, req), state)
const ports = [[['state', 'Tree']], [['packet', 'Tree']]]
export const coroutines = [
  preset(
    7,
    'console_counter',
    'Print successive counts, resuming each time with a blank acknowledgment.',
    counter,
    ...ports,
    [3, 0, 1, 5].map((n) => [
      [counterStart(n)],
      [n ? packet(Fork(LEAF, LEAF), Fork(nat(n - 1), nat(1))) : Fork(LEAF, LEAF)],
    ]),
  ),
  preset(
    7,
    'echo_repl',
    'Read and echo lines until EOF, then return the history in input order.',
    echo,
    ...ports,
    [
      [[echoStart], [packet(LEAF, Fork(bit(1), LEAF))]],
      [[Fork(lineReply(nat(2)), Fork(bit(1), LEAF))], [packet(Fork(LEAF, nat(2)), Fork(LEAF, list([nat(2)])))]],
      [[Fork(LEAF, Fork(bit(1), list([nat(2), nat(1)])))], [Fork(LEAF, list([nat(1), nat(2)]))]],
    ],
  ),
]
