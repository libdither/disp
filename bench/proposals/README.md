# What does a model add to the optimizer?

An external process proposes a search order. Disp rebuilds the candidate from a bounded
grammar, checks its evidence, and measures it. Compare two questions separately. Does an
ordering lead to a better compiler policy? Can it put a useful equation inside a small
search budget on a new program?

## Running the comparisons

Use a Linux x86-64 checkout. Check available memory first. The drivers pin one available
CPU, alternate order and use [the capped launcher](../../scripts/capped.sh) and explicit
timeouts. An enclosing systemd scope must provide its own memory limit. Use a fresh store
for each study. Neither driver modifies the installed compiler.

```sh
bin/disp opt --help
opt="$PWD/.disp-cache/native/optimizer"
work="$(mktemp -d)"
python -B bench/proposals/test.py
python -B bench/proposals/laws.py --disp "$opt" --case frames --mixed \
    --store "$work/control" > "$work/control.jsonl"
```

The control uses only Python's standard library and the built optimizer. To rerun the
equation comparison on CPU, use the [saved rankings](../../archive/bench/proposals/).
This repeats search, proof generation and measurement in a new store.

```sh
for case in frames reverse duplicate; do
    python -B bench/proposals/laws.py --disp "$opt" --case "$case" \
        --ranking "archive/bench/proposals/$case.json" --mixed --fuel 6 \
        --store "$work/replay-$case" > "$work/replay-$case.jsonl"
done
```

To generate new suggestions, set `MODEL` to a local causal language model directory. The two GPU scripts
use PyTorch, Transformers and a tokenizer with a chat template. They only read local
weights. Ranking can run on a different machine. Copy its JSON back before running Disp.

```sh
for case in frames reverse duplicate; do
    python -B bench/proposals/rank.py --model "$MODEL" --case "$case" --batch 54 > "$work/$case.json"
    python -B bench/proposals/laws.py --disp "$opt" --ranking "$work/$case.json" \
        --mixed --fuel 6 --store "$work/$case" > "$work/$case.jsonl"
done
```

Both [rank.py](rank.py) and [propose.py](propose.py) reuse shared-prefix KV caches by default (`--no-kv-cache` restores full-prefix recomputation). [embed_rank.py](embed_rank.py) benchmarks batched bi-encoder retrieval, and [bench_gpu.py](bench_gpu.py) measures throughput, GPU utilization, unified memory headroom, and hit-rate against deterministic orders; see [GB10 CUDA results](RESULTS_GB10.md).

### Reusable equations

[rank.py](rank.py) scores all 216 equations in the explicit two-operator branch of
[Schema.space](../../lib/legacy_compiler/flywheel/derive/grammar.disp). It gets a description of the
training operations and scores the conditional log probability of each right-hand side.
The description is supplied by hand. There are no examples of a solution in the prompt.

[laws.py](laws.py) compares the default order, a structural ordering that tries to preserve
variables and operators, and the model. `--mixed` also alternates each ordering with
the six single-operator candidates at the front of the default order, starting with
the default and removing duplicates. The external order only applies during training.
The optimizer rejects duplicate keys, out-of-grammar keys and mismatched attempt counts.

Each trial starts with an empty ledger. A successful trial requires all of the following
to count as transfer.

1. Train on a unary function with six equation attempts and validate on another with one.
   The same equation must pass the native speed test on both, with
   `6 × candidate cost ≤ 5 × original cost`. Check the resulting active hint in the ledger.
2. Spend one attempt on a third program. Require the same approved equation, a new graph,
   and fresh proof work. Compare against both a zero-attempt baseline and one attempt on
   an empty ledger. An equation the latter finds independently gets no transfer credit.
3. Check every executable against an independent output calculation on input sizes
   0, 16, 160 and 1,024. Each size gets ten alternating samples by default.

The JSON records the individual trial results even where transfer fails. `approved` and
`transferred` concern different stages. The limit counts attempts. It excludes scoring
the 216 candidates and does not guarantee equal proof cost. Charge the recorded model
setup and inference times when comparing elapsed time.

| Workload | Training | Validation | Held out |
| --- | --- | --- | --- |
| [Framing](frames.disp) | frame | block | [pattern_end](../../test/fixtures/optimizer/pattern_end.disp) |
| [Reversal](reverse.disp) | packet | batch | push |
| [Duplication](duplicate.disp) | backwards | marked | selected |

Framing and reversal share their producers and use interpolation on the held-out input.
Duplication uses different producers and combines selected rows under a mask.

### Search policies

[propose.py](propose.py) decodes only valid pass and emitter sequences by constrained beam
search. [run.py](run.py) requests as many distinct alternatives as the local learner
generates. The optimizer rejects an invalid batch, a parent policy, or a missing response
in `--external-only` mode. The program has 20 seconds and the response limit is 256 bytes.
The ordinary single-suggestion interface still augments local search.

```sh
python -B bench/proposals/run.py --disp "$opt" --fuel 512 --repeat 2 learn \
    --store "$work/policies" --llm="$PWD/bench/proposals/propose.py" \
    --llm-arg=--model --llm-arg="$MODEL" > "$work/policies.jsonl"
```

The training target is `p_err`, validation uses `raw_len`, and initial transfer tests use
`Nat.dist` and `Nat.dbl`. The optimizer sorts policies by encoded length with stable ties
and scores the training and validation examples together. The driver checks the recorded
order, response, remaining budget, proposal overlap and disjoint program identities.
The cost includes the external call. Only race stores whose receipts show promotion.

```sh
for i in 1 2; do
    python -B bench/proposals/run.py --disp "$opt" --repeat 10 race \
        "$work/policies/local$i" "$work/policies/model$i" > "$work/race$i.jsonl"
done
```

The race uses four new targets from [raw_util.disp](../../lib/raw_util.disp).
Each pair reverses both store order and target order relative to the preceding pair.
The driver requires the same inputs, arities, bodies and constants. Compare the sum of
the four search times separately from process wall time. This measures the cost of finding
the implementations. Identical machine code provides no evidence of faster execution.

## Pilot results

The [equation trials](../../archive/bench/proposals/equations.jsonl.gz) contain the
digest of each ranking file, the proposals in evaluation order, approval decisions
and held-out results. The [policy trials](../../archive/bench/proposals/policies.jsonl.gz)
contain two learning rounds followed by their two groups of ten races. Both are
gzip-compressed JSON Lines. Each record identifies the optimizer executable used.
The [execution samples](../../archive/bench/proposals/cycles.json) group pairs of
cycle counts by case and proposal source, with the empty-ledger control listed first
in every pair. These files preserve historical measurements. Reruns build fresh proofs.

We checked the saved rankings once more with a rebuilt optimizer and empty stores.
All 21 held-out graphs, proof operation counts and executable digests matched the first
trial for each case, including the controls. All 168 output checks passed, with two
samples per input size. This run checked reproducibility and contributes no timings below.

The pilot used a local Qwen3-0.6B checkpoint. Both DGX Sparks agreed on the first six
equations in each ranking. Setup took 5.2–6.5 seconds per ranking and scoring about
1.5 seconds. The table gives the one-based positions of the useful equations in the
unmixed orders. Each row has two trials with reversed arm order.

| Case | Equation | Native | Structural | Model |
| --- | --- | ---: | ---: | ---: |
| Framing | `sacoasbc` | 10 | 1 | 3 |
| Reversal | `sacsbsac` | 3 | 106 | 61 |
| Duplication | `sacsasbc` | 1 | 15 | 32 |

The model put the framing equation inside six attempts. The structural order put it
first. Only native search found the reversal equation within six attempts among the
three unmixed orders. Both mixed orders got the reversal solution from their native
component in slot five. The mixed orders were designed after looking at the first two
cases and should be treated as exploratory.

We then froze the orders and added duplication. Native search found the useful
equation first. The two unmixed alternatives missed it during training. All five
stores produced the same optimized executable on the held-out program, including the
two with no approved hint. The empty ledger found that solution on its first attempt
too, so none of the five can claim transfer on this case.

We also replayed the saved executables against a one-attempt search with an empty
ledger. Each comparison used input size 1,024, one logical CPU, and 24 alternating
pairs from each of the two trials. All 288 results matched the independent calculation.
The ratio is the median of the 48 paired cycle ratios, control divided by candidate.
It measures the emitted function and excludes proposal and proof costs.

| Held-out operation | Candidate | Cycle ratio | Faster pairs |
| --- | --- | ---: | ---: |
| Framing | Model | 2.28 | 47 of 48 |
| Reversal | Native | 2.73 | 46 of 48 |
| Duplication | Model | 0.93 | 22 of 48 |

The structural and model orders emitted byte-identical framing code. On reversal,
the model produced the same executable as the empty ledger. On duplication both
timed binaries were identical. That last row gives a sense of the measurement noise.

For policy learning, both arms promoted a challenger in each of two alternating pairs.
Each tried three policies with a 512-unit ceiling. Local search spent 88 units, the
model arm spent 82. They both proposed `*B/X`. Local search selected `*BOIEAL/X`
twice. The model selected `*E/X` and then `*B/X`. Its policies won 4 of 10 and 3 of
10 paired races on aggregate search time. Every compared output matched.

These trials establish that an external proposal can lead to checked code. They give
no reason yet to pay for inference by default.
