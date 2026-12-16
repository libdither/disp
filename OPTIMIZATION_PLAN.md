# A continuous optimizer for Disp

A developer asks for a faster implementation and keeps working. The local
compiler can always return its current checked implementation. Two DGX Sparks
keep searching across requests. **Both machines generate candidates, check
them, run experiments and learn at the same time. The optimizer decides how
to divide the work and which data to send.**

**The first job is to sum an array of unsigned 32-bit integers modulo $2^{32}$.**
Give both machines the same specification, a CPU fallback and different
candidate ranges. Change the input size, compilation deadline, number of
future calls and cost of the network link. Can the optimizer beat a fixed
split after paying for its decisions? Can it transfer what it learned to
an unfamiliar reduction?

This is a build plan. The distributed service and the learned scheduler are
still to be built. [GOALS.md](GOALS.md) describes the longer aim. The
[previous plan](https://github.com/libdither/disp/blob/27a1b302cd12fd85a58fe4824f54aeb4ce558931/OPTIMIZATION_PLAN.md)
preserves the compiler migration, original experiments and reproduction notes.

## What a request means

A request names a reference program or specification, permitted transformations,
required evidence, target machine, input distribution, resource limits and an
incumbent if one exists. The target is where the answer must perform well.
Either Spark can search for a faster x86 program, but the x86 host must
measure the result. A developer can keep private inputs local and send a
public specification, shapes and a reproducible generator instead.

The client can take a checked answer immediately, wait up to a deadline or
subscribe to better answers. Each answer identifies the exact program,
applicable inputs, target, evidence and measured costs. An explicit decision
installs a new default. A failed search, lost connection or late answer
leaves the previous default usable. Ordinary builds stay offline.

### Size, time and reuse

Vary three constraints independently. Publish the best admissible result
at each combination, including cases where doing nothing wins.

| Variable | What the experiment fixes |
| --- | --- |
| **S** · size | Cap the initial optimizer and its reachable state in canonical encoded bytes. Enforce a retained-state limit after every change. |
| **B** · time | Set a deadline from submission to a usable answer. Reserve enough time for final checks and delivery. |
| **H** · reuse | Give a forecast of how often the implementation will run. Charge the actual uses as they arrive. |

For a sequential request, minimize the time until the selected answer is
usable plus the time of its actual calls.

$$
L = T_{\mathrm{ready}} + \sum_{i=1}^{H_{\mathrm{actual}}} T_{\mathrm{call},i}
$$

The forecast guides the search. A further second of work that saves 1 ms
per call breaks even at 1,000 calls. For overlapping work, measure
completion at the client. For a stream, sum the agreed per-request losses.
Fix the arrival trace, priorities and any resource prices before comparing
policies. Keep unseen calls and later requests private.

* **Latency** includes waiting, search, compilation, transfers, checking and
  delivery on the critical path. Two simultaneous ten-second searches can
  take ten seconds of elapsed time.
* **Resources** include both searches. Limit peak memory and charge all CPU
  and GPU work, bytes sent, external calls, failed trials and idle practice
  against shared budgets. Compare policies under equal allowances. Record
  resource totals separately from elapsed time so parallel work is charged
  once and a fast response cannot hide a costly background search.
* **Size** includes code, rules, models, decoders, indexes and any old
  generation the optimizer can consult. Pin the common runtime and report its
  size separately. Count shared content once in the logical image and each
  physical copy against its machine's storage. Prove the boundary by restarting
  with only the declared objects. Also report the smallest initial image that
  reaches a fixed performance target.
* **Validity** is a hard constraint. An invalid delivery or a missed hard
  deadline loses the request. Failed candidates still cost work. Returning
  a valid fallback on time is a measurable outcome.

Keep the [reference step score](research/LIFETIME_OPTIMIZATION.md#what-counts-as-work)
for deterministic experiments. Native latency, memory and network traffic
need their own measurements. A fast kernel can still be a poor answer.

## How the two Sparks cooperate

Run the same Disp worker on each Spark. Give each a local queue, an immutable
object store and a bounded share of the global budget. Overlap CPU generation
and proof work with GPU evaluation and data transfer on **each** machine.
Isolate timed comparisons from competing work when needed and bill that
reservation. Both peers can propose where the next work should run.

The client submits to either peer. The receiving peer coordinates that
request and continues generating and testing candidates. It records which
worker owns each piece of work, for how long and at what cost. The optimizer
chooses a joint plan. A small fixed executor on each peer enforces budgets,
permissions and evidence requirements. The service can use its idle budget
while the developer is offline.

For the first sum, one Spark could explore workgroup sizes while the other
varies the number of elements each lane consumes. On both machines the CPU
prepares the next kernels while the GPU times the previous batch. Exchange
promising recipes as they appear. Either peer can combine the choices,
test the interaction and send back a counterexample. If one search runs out
of useful options, give it part of the other peer's remaining range.

### The optimizer chooses a schedule

At every arrival, completed trial, resource change or lease expiry, expose
the remaining deadline and budget, available CPU and GPU slots, memory,
queued work, object locations, recent transfer rates and uncertainty in
predicted savings. Let the policy choose a **set of concurrent actions**.

| Choice | Alternatives available to the policy |
| --- | --- |
| Search | Split one candidate space into disjoint ranges, run different proposers, race promising alternatives or serve separate requests. |
| Placement | Run locally, send a computation to the data, fetch missing data, replicate a useful object or let a free peer take a queued task. |
| Granularity | Change batch size, CPU and GPU allocation, simultaneous trials, outstanding bytes and the interval between decisions. |
| Evidence | Check a proof, try a counterexample, time on the target, repeat a noisy comparison on the other peer or stop. |
| Learning | Fit a predictor, compress retained state, revise the scheduler itself or spend the next slice serving live work. |

Start by comparing a few feasible schedules against stopping now. Estimate
how much each reduces remaining loss after paying for the work, the network
and the decision itself. Predict finish times from dependencies and
overlapping resource reservations. Discount a second search that is likely
to find the same answer. Keep a small budget for measurements that resolve
uncertainty. Test replacements for this scheduling rule like any other policy.

Suppose the first Spark can finish a trial in 30 ms. The second can finish
and return the result in 22 ms if it has the input. Sending 12 MB at 1 GB/s
adds 12 ms if the transfer cannot overlap. The first Spark should keep this
trial and offer the second a different one. When the second already holds
the input, sending just the candidate and input ID saves 8 ms. Test both
decisions with measured link costs and competing traffic.

### Network and recovery

1. Identify each request, candidate, program, input shard, proof, checkpoint
   and measurement by a typed content hash. Include the parent generation,
   compiler, workload, device, driver and numerical contract in the relevant
   measurement keys. Give each execution attempt a separate ID.
2. Exchange small manifests and availability first. Transfer missing objects
   directly between the peers in bounded chunks. Prefer a generator and seed
   when cheaper. Verify received bytes, acknowledge complete objects and
   resume partial transfers. Account for serialization, compression and
   retransmission. Keep device buffers resident when profitable.
3. Reserve resources before issuing a time-limited lease on a search range.
   Workers can subdivide their allowance. Reassign expired work with a new
   lease version. Deduplicate repeated deliveries by attempt ID. Charge
   separate attempts even if they produce identical bytes. A disconnected
   worker can finish only its reserved work. Until spending is reconciled,
   count the entire reservation against the budget.
4. Persist decisions, inputs, seeds, transfers, failures, timing samples and
   accepted successors. Replay the decision order from the log without a
   network or model. Re-measure performance on hardware. Only the current
   owner can advance a generation from its expected parent, atomically.
   Restore outstanding leases on restart. Reject stale writes and recheck
   any late proposal against the current parent before considering it.

Reuse [archive objects](lib/flywheel/archive.disp) and
[evidence checks](lib/flywheel/evidence.disp). Each worker owns its local
store. Synchronize immutable objects over the network and keep mutable
pointers local. A hash establishes identity. The receiving side still checks
the evidence before executing or installing a proposal.

## What to build, in order

### A. Make one job interruptible and replayable

Start with [scorers](lib/search/scorer.disp), [search](lib/search/trial.disp)
and [effects](lib/search/eff.disp). Today's search proposes and ranks a batch
before visiting it, and a win requires completion. Introduce bounded steps
that can resume from an explicit frontier. Meter generation and ranking too.
Keep the best checked answer separately from the status of continuing search.

**Pass when** a forced stop at any completed step returns the best eligible
answer so far or an explicit refusal if none qualifies. A cold restart
continues from the saved state. Replaying the same observations reproduces
the decisions, recorded charges and successor bytes.

### B. Make a Spark a reproducible execution target

First use the local compiler to emit portable kernels and a small host
adapter to execute them on the Sparks. Then bring up a Linux ARM64 Disp
worker on each Spark so both peers generate candidates locally. Require
that step before evaluating distributed search. Keep policy, scheduling
and scoring in Disp. Restrict host code to bootstrap, transport, device
access and independent audit. Keep reducing the Rust seed and moving active
TypeScript and Python logic into Disp.

The [GPU surface](lib/gpu/surface.disp) builds explicit kernels. Disp has a
[reference evaluator](lib/gpu/eval.disp), [optimizer](lib/gpu/opt.disp),
[SPIR-V emitter](lib/gpu/spirv.disp) and [specific proofs](lib/gpu/proofs.disp).
The [Vulkan harness](scripts/test-gpu-vulkan.py) selects software Vulkan and
AMD hardware. The NVIDIA feasibility test needed temporary driver selection
and runtime dependencies. Make that support reproducible on both Sparks.

Keep the device, pipelines and buffers alive across jobs. Record cold setup,
host packing, upload, dispatch timestamps, synchronization, readback and
end-to-end time separately. Start with [vector addition and unsigned
reduction](test/gpu/programs.disp). Vary workgroup size, tail length, batch
size and whether the input is already on the device. Include empty inputs,
partial workgroups and sums that wrap around. Keep a CPU implementation
in the competition and charge for moving the answer back to the caller.

**Pass when** both workers independently reproduce the reference outputs,
report unsupported features explicitly and give repeatable paired timings.
Require in-bounds accesses and a declared floating-point policy. The
[IR](lib/gpu/ir.disp) and emitter handle some invalid dynamic accesses
differently. A passing sample or valid SPIR-V module cannot certify arbitrary
kernel equivalence. Keep experimental results separate from proved rewrites.

### C. Run both peers continuously

Implement the network protocol above. Start with an equal split and
independent local queues. On a single reduction request, have both peers
generate different candidates while each checks and measures earlier ones.
Exchange the best candidates, then try the same job with the buffers already
present on only one peer. Add priority for local development requests and
preemptible background jobs with explicit limits.

**Pass when** a trace shows overlapping generation and evaluation on both
peers, actual data transfer and reuse, and recovery after a worker restart,
lost acknowledgement, duplicate result and interrupted transfer. Disconnect
either machine during a live request. Verify the deadline, budget, fallback
and archive after reconnecting.

### D. Let the optimizer allocate the work

Fit separate estimates of program cost, proof success, compilation time,
queue delay and transfer cost from the measured trials. Predict the value
of another experiment. Measure how often the scheduler overlooks a useful
candidate and what it costs to consult the model.

**Pass when** the adaptive policy beats the strongest predeclared baseline
on fresh request streams at equal resource limits. Compare one peer, equal
splitting, independent searches, work stealing and a fixed split between
generation and evaluation. Repeat paired runs in alternating order. Vary
link speed, cache warmth, target, deadline and competing load. Report losses,
tail latency, total compute and bytes transferred. Retain the simpler policy
wherever adaptation fails to pay.

### E. Practice between requests

Start from the [Computer Language Benchmarks Game programs](bench/games)
and new numerical problems. The staged x86 programs are handwritten controls.
Give the optimizer independent specifications, vary **S**, **B** and **H**,
and hold out whole families. Include CPU-only work and small requests where
launching a GPU loses. Later replay real edit sequences with a pinned compiler
to test reuse across changed files, linting, verification and rebuilding.

When the queue is empty, both peers may generate tasks, search, challenge
predictions, learn proof templates and compress the archive. Prefer cases
where two strategies disagree and a measurement could change a later
decision. Stop when the allowance runs out or the predicted return is too
small. Leave enough resources to answer incoming work promptly.

**Pass when** a successor trained during idle time lowers total loss on
fresh external sequences against an equal-budget frozen optimizer, a cache
of exact solutions and a simple fixed practice schedule. Include practice
cost in the resource budget. Repeat with exact answers removed to distinguish
learning from recall. Use separate development, validation and single-use
evaluation streams. Never let the task generator choose its own exam.

### F. Make the two towers programmable

A proposer can offer programs, transformations, proof tactics or better
proposers. A heuristic can estimate the cost of a program, a search strategy
or a learning rule. Apply the same search to the predictor, scheduler,
practice generator, representation and updater. The optimizer receives its
own program and the public request, then returns an answer and a candidate
successor. Compare keeping, editing, compressing and discarding parts of
itself by their effect on later requests. Charge nested work to the same
parent budget.

Allow an optional external model to seed proposals. Meter calls and tokens,
record responses for private replay and validate them like any other input.
Run a separate evaluation with the model disabled. Predictions can order
work. Only a sound bound can rule out a candidate on cost alone. Keep the
kernel, external loss, held-out tasks and resource enforcement outside the
editable program.

Stage a proposed successor beside its parent. Have both solve the same
fresh stream in isolation, then use the independent judge to decide whether
to advance the active generation. A worker may propose a cheaper way to
predict the outcome but cannot change the test that admits its own replacement.

**Pass when** successive optimizers improve the rate of verified progress
on unfamiliar tasks across multiple generations. Give parent and child the
same starting knowledge, then compare their actual retained states too.
Test whether the child's own successor can still adapt after the workload
changes. Preserve evidence for rejected changes and a working rollback.

## Running the experiment

These are the **local baselines** available today. Use the
[native launcher](bin/disp) on Linux x86-64 and a fresh private state
directory for each comparison. The driver can execute saved compiler images.

* [The two-round study](scripts/optimizer-study.py) takes a native compiler
  and a new output directory. It measures policy learning, writes a report
  after each round and reloads promoted policies in fresh processes.
  [Earlier measurements](bench/recursive-methods) include confirmation on
  optimizer functions. [Compiler evolution](lib/flywheel/compiler.disp)
  supports inspection and rollback.
* [Transfer and reproduction](bench/transfer/README.md#reproduce) compare
  saved equations and proof strategies against fresh search. Larger fixed
  searches sometimes find the same code for less total work.
* [The lifetime pilot](bench/lifetime/README.md#evidence-and-reproduction)
  measures state changes and service over a sequence of requests. Its
  [independent review](research/LIFETIME_OPTIMIZATION.md#independent-review)
  isolates the benefit of changing the updater and the cost of carrying it.

The first deliverable is a pair of workers that can finish one useful job
together, explain the cost of the split and restart without losing a checked
answer. Keep that experiment runnable as the optimizer learns to replace
its own scheduling policy.
