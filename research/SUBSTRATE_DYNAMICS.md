# One reversible block rule under a clock, single pulses and noise, with heat and error counted

Design analysis with small simulations, 2026-11-26 and 27. Nothing here is in an evaluator, and nothing
is built in hardware: every number is for a toy model. Code and pages in `research/substrate-dynamics/`:
`wires/` (small reversible programs drawn as wires over time), `margolus/` (a reversible block automaton
drawn in space and time), `thermal/` (the three probes and the chart of heat against speed).
`../SUBSTRATE_GOALS.md` is the goals draft this led to.

The questions, in the order they came up: what are the generators of an adiabatic (energy-recovering)
circuit; can the same programs run as a reversible cellular automaton, and how real is that; how does
the billiard-ball model carry over to a world where signals meet when they meet and power sets the
error rate; and can one automaton show all of these with heat and error drawn.

Terms used throughout:
- **block rule**: an automaton that cuts the grid into 2×2 blocks, rewrites every block by one table,
  then shifts the cut by one cell and repeats (Margolus's neighbourhood). It is reversible exactly when
  the table is a permutation.
- **the ball rule**: Margolus's billiard-ball table for that scheme. A 1 is a particle, a still 2×2
  square of particles is a mirror, and the table is its own inverse.
- **clean run**: the run with every block fired on every tick and no noise.
- **kT**: the size of a thermal kick. Energies below are in kT.

## Summary

- **The generators of an adiabatic circuit are partial.** "Write f(x) onto a wire known to be blank"
  and its mirror image "blank a wire known to hold f(x)", plus wiring. Each is one-to-one where it is
  defined and undefined elsewhere. There is no erase, no merge and no bit that clears itself.
- **A block rule is the same thing laid out in space.** One block step is: compute the 4 new bits,
  then uncompute the 4 old ones. The ball rule runs exactly, but two signals must reach a gate on the
  same tick.
- **Three known ways to drop that timing need**, each giving something up: a shared clock that carries
  the energy (adiabatic), one moving pulse that meets parts with memory (asynchronous), and heat-driven
  wandering with a weak push (Brownian).
- **One substrate shows all three.** Keep the block rule as the only set of moves. Three things outside
  the rule decide whether a block fires: noise, an energy height on each cell, and a clock that moves
  the heights. Heat is the energy that accepted moves give up. Error is departure from the clean run.
  No published model covering all three with one dial was found; each piece is published.
- **A skipped block reverses a particle.** The direction of a particle is stored in which block it sits
  in, so a missed firing does not delay it, it turns it around. Noise here means losing direction.
- **One moving particle is safe under any firing order.** With one particle and fixed parts, every state
  a noisy or randomly fired run reaches is a state of the clean run (0 off-path states in 1.9 million
  noisy ticks). The two-ball gate is not safe: at a 1% skip chance it ends wrong in 23% of runs.
- **Heat per step, measured.** A push with noise costs about 2 × noise × speed / (1 − noise) per cell at
  low speed. A smoothly moving clock costs heat in proportion to speed, about 5 times the push alone at
  the same speed, and holds arrival time to 48 ticks where the push alone spreads over 14,000. A clock
  that jumps a cell at a time costs 2.2 kT a cell at any speed, which is the regular-circuit case.
- **Local step counters make random firing exact for many particles**, at a price: empty space must be
  stepped too, and the run needs a push of about 3 kT a firing to finish.

## 1. The generators of adiabatic circuits

An adiabatic circuit has a node (a wire holding one bit as charge), a switch (a transistor joining two
nodes while a third is high) and a ramp (a clock rail that rises or falls slowly). Two rules keep it
from making heat ([Frank 2003](https://revcomp.info/legacy/revcomp/MLPD03-Mistakes-paper.pdf#page=3)):
never turn a switch on while its two sides differ in voltage, and never turn it off while current
flows. Under those rules one step can only hold the control nodes still and let a ramp pass through a
switch network onto a target node.

| generator | what it does | defined when |
|---|---|---|
| compute | `y := f(x)`, `x` held | `y = 0` |
| uncompute | `y := 0`, `x` held | `y = f(x)` |
| rewire | permute wires | always |
| add a wire | bring in a wire that holds 0 | always |
| drop a wire | remove a wire | only when it holds 0 |

`f` is whatever a switch network computes: switches in series give AND, in parallel OR, and NOT is free
when a bit is two wires. Frank names these `rSET`, `rCLR`, `rCOPY` and the general `rF`
([Frank 2017](https://arxiv.org/pdf/1806.10183#page=25)). An update in place is two steps: compute the
new value on a blank wire, then uncompute the old value from the new one.

- **As an algebra** it is not a group of bijections but an inverse category: every map has a partial
  mirror image. Cockett and Comfort take the Toffoli gate plus "make a known bit" and "assert a known
  bit", give a complete finite set of equations, and prove the result equals
  [all partial one-to-one maps between sets of size 2ⁿ](https://arxiv.org/pdf/1804.10360#page=1). The
  smaller system with only controlled-not is done [the same way](https://arxiv.org/pdf/1707.02348#page=1).
- **What that algebra leaves out is time.** A circuit also needs the order of its ramps: nested (power
  stages up in order and down in reverse) or pipelined (each stage released by the next one's inverse).
  No algebra with clock phases and complete equations was found.
- **The primitive depends on the device.** Flux devices give a 3-input majority gate, a splitter and an
  inverter instead of AND and OR ([Takeuchi et al. 2014](https://www.nature.com/articles/srep06354#Sec2-content)).
  Both sets generate the same maps.
- **Link to the nets** (`linear-ic-net/`): the `records` cost in the search statement counts the bits
  a run must keep to stay one-to-one. That is the quantity an adiabatic circuit pays heat for when it
  erases.

`wires/index.html` draws eleven small programs made of these generators and checks each on every input
when it loads. Ten meet every step's condition on all inputs; the eleventh is the erase case and makes
heat on one input of four. Its three axes are time, wire number and voltage, so nothing in it is a place.

## 2. The same thing as a block automaton

`margolus/index.html` runs the ball rule with the floor as the grid and height as time: a particle, a
mirror, a two-ball collision gate. Each example is checked by script: the run reverses exactly and no
particle appears or vanishes.

- **The block scheme is buildable in principle.** A block step is one small reversible gate copied across
  the chip and clocked in two alternating phases. Margolus argues the limits that make these models
  like physics [also make them easier to build](https://arxiv.org/pdf/comp-gas/9811002#page=3).
- **The balls are not balls.** The original billiard-ball computer assumes
  [perfectly hard balls and instant collisions](https://www.cs.princeton.edu/courses/archive/fall05/frs119/papers/fredkin_toffoli82.pdf#page=18).
  The automaton avoids that because every step lands back on the grid: it runs
  [without roundoff](https://arxiv.org/pdf/comp-gas/9811002#page=3). A particle is a 1 bit the gates pass along.
- **Hardware exists only small.** A superconducting reversible gate
  [was built and measured](https://www.nature.com/articles/srep06354#Abs1-content) in 2014. No chip running
  a whole grid like this was found.
- **The picture leaves out** slow ramps, leakage and the cost of the clock. Computing with balls also
  wastes space: one gate takes a 14 by 16 grid.

## 3. Meeting in time against meeting when they meet

In the ball model a bit is "is there a ball at this spot at this instant", and a gate is a collision,
so both balls must arrive on the same instant. Frank: such schemes fail through
[exponential amplification of timing differences](https://www.sandia.gov/app/uploads/sites/210/2022/06/ICRC17-Frank-ABRC-preprint-6.0.pdf#page=1).
In a regular circuit a bit is a level held on a wire, and an early input waits for the late one. What
pays for the waiting is damping: a held level is a state the circuit keeps pulling itself back to, and
what the pull throws away leaves as heat. Bennett lists what ordinary computers spend power on: holding
bits, [synchronizing and standardizing signals](https://fab.cba.mit.edu/classes/862.16/notes/computation/Bennett-1982.pdf#page=1),
and speed.

| translation | who keeps time | what power buys | what it gives up |
|---|---|---|---|
| clocked: adiabatic circuits, the block automaton | a shared clock that also carries the energy | speed | free flight: every step is driven from outside |
| one pulse at a time: Frank's asynchronous design, Morita's rotary element | nobody | little, in principle | gates where two moving signals meet |
| noise-driven: Bennett's Brownian computer, enzymes copying DNA | nobody | speed and accuracy | running fast for free |

In the second row a pulse never meets another pulse. It meets a part that remembers the last pulse, so
meeting in time becomes meeting through memory; Morita built his element because ordinary gates
[need some synchronization mechanism](https://www.cs.auckland.ac.nz/~cristian/UMCreadings/revcomputCA.pdf#page=12).
In the third row parts wander by heat and react when they meet, and a weak push gives the wandering a
direction.

"Power sets the error rate" mixes two energies (my summary, not a quote). The energy held in a signal,
against kT, sets how often a bit flips by itself. The energy spent per step is a separate number.
Regular circuits spend the whole held energy on every switch, so the two look like one. Clocked
reversible circuits split them: a big held signal keeps errors low, and spending only buys speed.

## 4. One substrate for all three

The model (`thermal/`): the ball rule from `margolus/` (`model.js`), extended with a switch cell, and
four dials outside the rule.

1. **Noise**: each block is skipped with some chance per tick.
2. **Push**: each cell on a track has a height. A move downhill always happens and gives its drop to
   the bath as heat. A move uphill happens with chance e^(−rise/kT) and takes heat from the bath. A
   refused or skipped move turns the particle around.
3. **Clock**: the heights are wells that travel along the track.
4. **Local step counter**, optional: a block may fire only when its four cells agree on the step, and
   un-fire when they agree on the step before.

| dynamics | dials | heat per step | what goes wrong |
|---|---|---|---|
| ball model | no noise, flat | zero | at a 1% skip chance the two-ball gate ends wrong in 23% of runs, at 10% in 94% |
| one pulse at a time | any noise, one particle, switch cells | the push | nothing: 0 states off the clean run in 1.9 million noisy ticks |
| noise-driven | noise 0.5, small push | the push, and speed rises with it | timing: a 20,000 tick trip arrives with a spread of 14,000 |
| clocked | travelling wells | rises with speed | the particle leaves its well; each extra kT of depth cuts that about 2.4 times |

### What was found (`chain.cjs`, `heat.cjs`, `timemarks.cjs`)

- **Skipping reverses.** A lone particle with one block skipped: 4,4 → 5,5 → 6,6 → 7,7 → 7,7 → 6,6 → 5,5.
  So a noisy run is a walk forward and back along the clean run.
- **The chain property.** With one moving particle and fixed parts, every reachable state under skip
  noise or random single-block firing is a state of the clean run. Checked on mirrors and on two switch
  cells on a 12×12 torus (35 distinct clean states, period 70): 0 off-path states. The argument: the
  rule is its own inverse and only the block holding the particle can change anything, so each firing
  is one step forward or back on a chain.
- **The switch cell** (new here). Cell values: 0 empty, 1 particle, 2 and 3 a switch in state a or b. A
  block holding one particle and one switch turns the particle clockwise or counter-clockwise by the
  switch's state and flips the switch. The extended table is still its own inverse on all 256 block
  states. Whether it is universal was not checked; Morita's theorem says
  [every non-degenerate 2-state element with more than two symbols is universal](https://www.kurims.kyoto-u.ac.jp/~kyodo/kokyuroku/contents/pdf/1744-11.pdf#page=7).
- **The two-ball gate under noise.** Share of runs ending wrong over 8 ticks, both balls sent: 0.027,
  0.075, 0.23, 0.55, 0.94 at skip chance 0.001, 0.003, 0.01, 0.03, 0.1, close to 1 − (1 − skip)³².
  Under random single-block firing 199,974 of 200,000 states were off the clean run.
- **Push with noise.** With noise η and a drop of f per cell, speed is v = (a − b)/(2 − a − b) for
  a = 1 − η and b = (1 − η)e^(−f), and the heat per cell is exactly f; the simulation matches to three
  digits. Top speed is (1 − η)/(1 + η). At low speed the heat per cell is about 2ηv/(1 − η): at
  speed 0.01, 0.0002 kT for noise 0.01 and 0.02 kT for noise 0.5.
- **Smooth clock** (wells 16 kT deep, period 8 cells, noise 0.5): heat per cell 0.031, 0.099, 0.30,
  1.04, 2.94 at speed 0.003, 0.01, 0.03, 0.1, 0.3, so in proportion to speed until the particle starts
  falling out (29% of steps lost at 0.3). Wells 8 kT deep lose about 1% of steps, 4 kT about 22%.
  Noise 0.1 gives about a third of the heat.
- **Jumping clock**: 2.24 kT per cell with 16 kT wells and 1.00 with 8 kT wells, the same at every
  speed. Going slower saves nothing when the well jumps.
- **Held wells**: the chance per tick of leaving a resting well falls from 6.5·10⁻³ at 2 kT to 9·10⁻⁶
  at 10 kT, about 2.3 to 2.5 times per kT.
- **Timing.** Arrival at cell 200, mean and spread in ticks: push alone at noise 0.5 and 0.02 kT a cell
  19,978 ± 14,043; at 0.25 kT 2,005 ± 410; at 3 kT 623 ± 43. Clocked at the same speeds: 19,908 ± 48
  for 0.09 kT a cell, 1,999 ± 15 for 1.05 kT. So the clock costs about 5 times the heat and holds time.
- **Local step counters** on the two-ball gate, random firing, all three input settings: 0 cells ever
  disagreed with the clean history. The 8 steps took 448 net firings (56 blocks a layer), of which
  about 30 had a particle in the block. With a push of 3 kT a firing it finished 20 of 20 runs in about
  3,500 tries; at 1 kT and at 0 it did not finish in 3 million.

`thermal/index.html` charts heat per step against speed for the push at three noise levels, the smooth
clock and the jumping clock, with the cost of erasing one bit as a reference line.

### How to draw heat and error

- **Heat**: one small heat particle leaves the cell for each kT a move gives up, and one arrives for
  each kT a move takes; a counter keeps the total. This is D'Souza and Margolus's picture
  ([one heat particle released for each aggregation event](https://arxiv.org/pdf/cond-mat/9810258#page=3)).
- **Error**: a faint ghost of the clean run with every differing cell marked, the usual
  [damage spreading](https://arxiv.org/pdf/cond-mat/9508106#page=3) measure. For the clock, an empty well.
  For step counters, the counter as a height, so the time axis becomes a bumpy sheet.

### Not done

- **The clocked two-ball gate.** Balls rattle inside their wells, so they do not collide on a fixed
  tick. It needs wells one cell wide or an energy between particles.
- **The bath inside the lattice.** Here the bath is dice outside the grid. The strict version puts heat
  bits in the lattice and was not tested. It matters: a reversible automaton with noise and no exit for
  it [forgets its start exponentially fast](https://arxiv.org/pdf/2105.00725#page=1).
- **Universality of the switch cell**, and any circuit bigger than two switches.
- **The pages**: the dials, heat particles and ghost are not in `margolus/index.html`; the chart's hover
  and narrow layout were not tested with a real pointer.

## 5. Prior work

- **Random firing of this exact rule.** Winfree and Qian add small marks so that random single-block
  updates [correspond exactly to synchronous updating with alternating blocks](https://arxiv.org/pdf/2301.01929#page=13);
  with no push the whole computation [random-walks back and forth](https://arxiv.org/pdf/2301.01929#page=13).
- **Noise-driven automata.** In Lee and Peper's Brownian circuits an early token
  [keeps fluctuating on its line](http://www.oldcitypublishing.com/wp-content/uploads/2016/11/IJUCv12n5-6p341-362Lee.pdf#page=3)
  until its partner comes. Ratchets give a direction, and
  [ratchets consume energy](https://www.cs.upc.edu/~jordicf/gavina/BIB/files/BrownianCircuits_JETC2013.pdf#page=20).
  They give no error rates. Utsumi et al. put the cost in
  [error-free output detection and resets](https://arxiv.org/pdf/2205.10735#page=1).
- **One pulse at a time.** Morita's [rotary element](https://www.cs.auckland.ac.nz/~cristian/UMCreadings/revcomputCA.pdf#page=11);
  Frank's [asynchronous ballistic devices](https://www.sandia.gov/app/uploads/sites/210/2022/06/ICRC17-Frank-ABRC-preprint-6.0.pdf#page=5).
- **Heat inside the lattice.** Margolus's [heat-bath bits at each site](https://arxiv.org/pdf/comp-gas/9811002#page=7),
  with the automaton still invertible; Creutz's [demons](https://latticeguy.net/mypubs/pub070.pdf#page=2).
- **Heat per move.** Local detailed balance ties the heat of a move to the ratio of its forward and
  backward rates ([Seifert](https://arxiv.org/pdf/1205.4176#page=64), [Maes](https://arxiv.org/pdf/2011.09200#page=5)).
  The walk that keeps its direction until refused is a lifted walk ([Vucelja](https://arxiv.org/pdf/1412.8762#page=8)).
- **Slower costs less.** Erasing in finite time costs [extra heat that falls as one over the time](https://arxiv.org/pdf/2006.03242#page=1);
  a dragged trap ([Mazonka and Jarzynski](https://arxiv.org/pdf/cond-mat/9912121#page=7)) is the travelling well.
- **Clocked cells.** In quantum-dot cellular automata
  [dissipation rises with clock frequency](https://academicweb.nd.edu/~lent/pdf/nd/Power_gain_and_dissipation_in_quantum-dot_cellular_automata.pdf#page=7),
  and a slow switch can cost [less than kT](https://academicweb.nd.edu/~lent/pdf/nd/Power_gain_and_dissipation_in_quantum-dot_cellular_automata.pdf#page=8).
- **One automaton containing the others.** A reversible automaton based on the billiard-ball model can
  [simulate any reversible automaton of its dimension in linear time](https://dmtcs.episciences.org/articles/2297/download#page=9).
  The order behind "contains" is simulation up to regrouping cells and ticks:
  [an injection of some rescaling of A into some rescaling of B](https://arxiv.org/pdf/1001.5471#page=2).
- **Undoing in any order.** In causal-consistent reversibility
  [any action can be undone provided that its consequences are undone beforehand](https://arxiv.org/pdf/2307.13360#page=2).
  The chain property is the one-particle case.
- **Searched for and not found**: one model spanning ballistic, Brownian and clocked running with a dial
  between them; an error-rate study of Brownian automata or of the ball rule under noise.

## Reproducing

```sh
cd research/substrate-dynamics/thermal
cap() { systemd-run --user --scope -q -p MemoryMax=2G -p MemorySwapMax=512M timeout 900 "$@"; }
cap node chain.cjs       # the switch rule, the chain property, the gate under noise (about a minute)
cap node heat.cjs        # push and clock: speed, heat per cell, steps lost (10 seconds)
cap node timemarks.cjs   # local step counters on the gate, and arrival times (15 seconds)
```

All three were rerun from this folder on 2026-11-27 and gave the numbers above. The pages are single
files: open `wires/index.html`, `margolus/index.html`, `thermal/index.html`.

## Sources

Every link above was fetched and its quote or topic found with `scripts/verify-source.sh`. Not verified
(no open copy): Toffoli and Margolus 1990 on invertible automata, Athas on adiabatic switching, the full
text of Zurek 1984 (abstract only), Zhirnov's limit formula, Diaconis, Holmes and Neal on lifted walks.
