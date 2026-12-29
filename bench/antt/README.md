# Disp checker workloads for comparison with AnTT

These original Disp programs follow the [AnTT workload][workload] and [cross-system cases][cross] at one pinned revision.
The driver runs the **native Disp checker**. Use Linux with Python 3.10+ (standard library only), Bash,
GNU `timeout`, a built native executable and the matching Disp sources. The driver uses the repository's
[profile parser](../../scripts/perf.py) and [session client](../../scripts/proof_bench.py).
Runs stay offline and use a temporary directory for input and module caches.

## Run from the repository root

- `python -B bench/antt/test.py` runs the generator and profile tests plus a native Fan 4 parity check.
  Set `DISP_NATIVE` and `DISP_ROOT` to test a different executable and source tree.
- `python -B bench/antt/run.py --case fan:16 --mode cached --mode warm --fresh-edits` checks
  every revision in fresh processes and in a single editing session.
- `python -B bench/antt/run.py --disp /path/to/disp --root /path/to/sources --case fan:64 --mode warm --repeat 3`
  runs three separate sessions. Add `--policy direct,full` to try direct dependencies before full proof search.
- `python -B bench/antt/corpus.py fan:16 leaf` prints one exact input. Omit the edit to see the original.

With no arguments the runner uses `DISP_NATIVE` or `.disp-cache/native/disp` and runs the cases below in all three modes.
Repeat `--case` or `--mode` to select a subset. Use a positive integer for each size. Large cases can be slow.
`--timeout` is in seconds per request (90 by default). The driver uses the repository's
[memory cap wrapper](../../scripts/capped.sh) with `--mem-max 3G` and 256 MiB swap, plus an explicit timeout.
In an existing systemd scope the caller supplies the memory cap. Check available memory first.

## Coverage

| Default case | Checked root members | Work |
| --- | ---: | --- |
| `fan:16` | N + 2 | One recursive addition, N independent proofs of 2 + 1 = 3, one balanced product of equalities involving every proof. |
| `nat` | 16 | [Arithmetic](Nat.disp) by structural recursion, addition and multiplication laws including commutativity, and closed examples. |
| `list` | 42 | The 16 arithmetic members plus 26 [list declarations](List.disp) on naturals, including append, map, fold, length, reverse, reversal twice, and a sum of 66. |
| `copies:2` | 42 × K | K [independently renamed copies][copies] of the combined arithmetic and list workload in the same root. |
| `natconv:100` | 21 | Two [Church numerals](Church.disp) composed by different factorizations, compared for an arbitrary carrier, successor and seed. |
| `treeconv:5` | 21 | Complete Church trees generated at the same depth via two numeral expressions, compared for arbitrary node and leaf operations. |
| `forcetree:5` | 20 | Fold Church conjunction over a complete tree of true leaves and compare the resulting Church boolean with true. |

[AnTT Fan][fan] includes a natural-number data declaration. Disp imports its natural numbers.
Each Disp leaf is a named proof function so identical proof values cannot collapse the join to a single certificate.
The driver checks one certificate dependency per leaf and N at the join. AnTT reports N + 1 **body reads** at the join.
Certificate dependencies include any extra evidence chosen by proof search and measure a different quantity.

[Nat][nat] and [List][list] cover selected laws. Disp uses its own equality and induction.
There is no claim of cubical equivalence or coverage of the entire 234-item AnTT library.
The [conversion cases][conv] use pointwise equality under binders. Their default sizes are small,
and the evaluator can share subtrees. No traversal count or time ratio follows from matching a numeral or depth.

## Comparing the checkers

Point `--source` at the trusted `antt/` directory containing [the generators][workload].
The comparison executes those generators. Set `--cpu` to an available logical CPU or let the driver
choose the first one. The two processes alternate order and run serially on that CPU.

```sh
python -B bench/antt/compare.py --source "$ANTT_SOURCE" --antt "$ANTT" --disp "$DISP_NATIVE" \
  --repeat 4 --timeout 300 --mem-max 2400M --case fan:16 --case fan:64 --case fan:256 --case fan:1024 \
  --case natconv:1000 --case forcetree:15 --case treeconv:15 --case nat --case list --case copies:2
python -B bench/antt/edits.py --source "$ANTT_SOURCE" --antt "$ANTT" --disp "$DISP_NATIVE" \
  --repeat 4 --case fan:16 --case fan:256
```

### Fresh processes

The original Disp compiler reached the join at Fan 1024 and timed out after 600 seconds under 3 GiB.
It rejected the two depth-15 equalities and hit the evaluator stack limit on NatConv 1,000.
After the [search changes](../../lib/theories/auto.disp) all four checked successfully.
The altered roots failed at the intended claims. Replaying the three real conversion certificates
against the altered equalities also failed.

These are medians over four alternating pairs on a shared Ryzen 7 5700G (pre-Wave-2A baseline, recorded before later cold-proof optimizations cut `TreeConv 15` to ~4.2 s and `NatConv 1,000` to ~7.9 s; see [`CONTINUOUS_RSI.md`](../../CONTINUOUS_RSI.md)), with one core of execution,
2,400 MiB RAM and 192 MiB swap for the enclosing scope. All 80 processes succeeded. AnTT used a release
build with LTO off, 16 codegen units and [one checker thread][measure] (`check --no-cache --timings -j 1`).
Disp used a self-built compiler, `test --verify --profile`, the default proof policy and no disk cache.
Wall time includes process startup, parsing and imports. The last three columns cover just the join or
conversion declaration. Each column is a separate median.

| Case | AnTT wall s | Disp wall s | AnTT check ms | Disp search ms | Disp replay ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| Fan 16 | 0.021 | 4.97 | 0.34 | 11 | 10 |
| Fan 64 | 0.028 | 5.40 | 0.95 | 35 | 26 |
| Fan 256 | 0.048 | 8.07 | 3.60 | 177 | 166 |
| Fan 1024 | 0.132 | 33.16 | 15.38 | 870 | 845 |
| NatConv 1,000 | 0.027 | 22.32 | 0.08 | 6,780 | 2,570 |
| ForceTree 15 | 0.035 | 5.79 | 13.69 | 841 | 88 |
| TreeConv 15 | 0.020 | 57.30 | 0.07 | 33,807 | 18,399 |
| Nat | 0.024 | 5.03 | | | |
| List | 0.047 | 9.79 | | | |
| Two copies | 0.054 | 15.82 | | | |

The systems perform different work. AnTT gets explicit proof terms. Disp discovers and replays
certificates. Nat, List and two copies have 57, 139 and 278 AnTT items versus 16, 42 and 84 Disp
root declarations. Avoid inferring a kernel speed ratio from these times. At Fan 1024 the join
now occupies a small fraction of the request. At TreeConv 15 it is still worth studying both
discovery and replay of the final equality.

### Reporting a failed proof

In a separate comparison, only the [loader's diagnostic path](../../lib/frontend/loader.disp)
changed. The previous compiler searched the successful prefix again when it diagnosed
a fresh root. The new one can resume at the first failure for the default policy when
the prefix used the initial certificate checks and no explicit proof wrapped a hint.
Both still diagnose the rest of the file.

These are median wall seconds for fresh processes with primed imports, alternating
compiler order. A bad join at width 1,024 follows 1,025 successful declarations.

| Revision | Previous | Resume diagnosis | Pairs |
| --- | ---: | ---: | ---: |
| Fan 256 bad append | 6.41 | 4.25 | 4 |
| Fan 256 bad join | 5.39 | 3.92 | 4 |
| Fan 1024 bad join | 47.36 | 28.52 | 2 |

All 110 pairs agreed on verdict, diagnostics, checked declaration order, dependency
counts, replay path and search stage. They included 96 small pairs across four policies
and 14 wide cases, including successful controls. The timings are from a shared host.

### Live edits

[The edit driver](edits.py) opens one file and restores the base after every edit.
It gives each AnTT leaf an explicit argument and applies it to zero in the join. This allows
the same single-declaration generalizations in both languages. The cold generator is unchanged.
Each of four alternating pairs per width starts a new session for each checker. The table shows
median request milliseconds after loading the base, with default Disp search and warm imports.

| Width | Checker | Append | Middle leaf | Shared function | Join |
| ---: | --- | ---: | ---: | ---: | ---: |
| 16 | AnTT | 6.2 | 5.8 | 6.2 | 6.6 |
| 16 | Disp | 75 | 152 | 276 | 161 |
| 256 | AnTT | 51 | 52 | 53 | 54 |
| 256 | Disp | 869 | 3,118 | 3,978 | 1,169 |

The AnTT timer covers sending the new text through the language server and reading diagnostics.
The server also updates its editor indexes. A numbered definition request after each publication
checks that the server has processed the change. AnTT skips identical text, so this comparison
excludes consecutive identical requests. Disp times the path submission through the numbered
result, including file reads and excluding the preceding write. A broken shared function
produces a first failure in AnTT and diagnostics for all affected leaves in Disp.

All 272 primary requests passed their checks, including 64 intentional rejections and 64 subsequent
restores. Fresh processes agreed on every distinct source. At width 256 Disp checked 1, 129, 258
and 1 declarations for the four edits. An additional run with `--policy direct,full` reduced the
middle leaf to two checks in both widths. Some failures took longer. With the default policy,
restores after rejection reused all 258 declarations yet took 547 ms median, with only 4.7 ms
in the reported root phases. Reuse counts alone cannot predict editor latency.

An earlier run measured 1,198 ms on those restores. Profiling found the verifier built
three IO continuations per unchanged declaration. A separate comparison changed only the
prefix scan, alternating the two binaries in both orders. At width 256, median user CPU
for an append fell from 1.43 s to 0.69 s and undo from 1.22 s to 0.59 s over four samples
per binary. At width 1,024 the corresponding medians were 6.25 s to 3.68 s and 6.74 s to
3.22 s over two samples. All 218 paired requests, including real modules, matched on
verification results. Initial loads and the smallest edits gave mixed timings.

## Reading the JSON Lines output

- `cold` starts a fresh process with the verified module cache disabled. This leaves the operating system file cache alone.
- `cached` starts a fresh process after a separate imports-only run has filled a private cache. The root is checked anew.
  Both fresh modes report end-to-end request time including the process wrappers and `peak_rss_mb`.
  By default they check only `base`. Add `--fresh-edits` to include every good and bad edit.
- `warm` sends the same path repeatedly through one `test --verify --stdin --profile` process per trial and case.
  The first request (`base`) starts the session with primed imports. Compare `unchanged` and individual edits separately.
  `wall_s` runs from sending the path to receiving its numbered result, excluding file writes.
  `session_peak_rss_mb` is the peak for the whole session, repeated on each row.

Within a trial the runner compares identical source hashes across modes, unchanged requests
and restores. It requires matching verdicts, full rejection messages and dependency counts
for declarations checked in both requests. Use `--fresh-edits` with a fresh mode and
`--mode warm` to cover all edits. Reused declarations have no individual timing row.

Fan appends one lemma **after** the existing join, generalizes the middle leaf, changes the shared addition algorithm,
or generalizes one field in the join. Each edit also has a `bad-*` variant. The bad shared edit keeps addition
well-typed but wrong, so an unchanged leaf must fail. Each other case has a `bad` final equality.
A `restore-*` request reinstates the original after every edit, including failures.

Rows include compiler and source hashes, trial, mode, edit, expected and actual verdicts, and `ok`.
`members` counts source declarations. `checked`, `deps`, and `checked_deps` count successfully profiled declarations,
their individual certificate dependency counts and the sum of those counts. Failed requests can have partial profiles.
`reuse` contains total, reused, checked and prefix counts when the compiler reports them, otherwise null.
`search_s`, `check_s`, `extra_s` and `edges_s` are root-only phase sums. `target` (join or last declaration)
and `slowest` give individual timings in milliseconds when checked. Discovery and certificate replay are separate costs.
The driver exits nonzero for unexpected verdicts, bad profile counts, timeouts, stack limits, kills or broken sessions.
A negative case passes only on a kernel rejection naming the intended declaration. After an interrupted session,
remaining requests are labeled `not_run`.

[fan]: https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/bench/workload/gen/fan.py
[copies]: https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/bench/workload/gen/copies.py
[workload]: https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/bench/workload/README.md
[measure]: https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/bench/workload/measure_parallel.py
[cross]: https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/bench/cross/README.md
[nat]: https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/third_party/redtt/bench/workload/Nat.core.antt
[list]: https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/third_party/redtt/bench/workload/List.core.antt
[conv]: https://raw.githubusercontent.com/anthropics/rattle/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/third_party/smalltt/bench/cross/conv_eval.prelude.core.antt
