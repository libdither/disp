# Native test map

The names on the left below are the former Vitest suites, without
`.test.ts`. The [last host tree](https://github.com/libdither/disp/tree/1bbdb10a26ccbe8139cf775ac71e9de96da1590f/test)
retains the original assertions. Each row identifies the behavior that still
has a consumer, or the interface that disappeared. A native test of the same
feature does not imply that two different optimizers generate the same code.

[The runner](../scripts/native-check.py) discovers every `*.test.disp` in
`core` and `lib` and every `test/*.cases`. It also runs the [stream tutorial](../GRADUAL.disp). Each case is a separate checked
root. A rejection has to name the expected error or definition. Crashes,
missing summaries, wrong diagnostics and missing cases fail the run.
[CI](../.github/workflows/test.yml) also runs the command and target tests.

## Checks and source behavior

| Former suite | Native coverage |
|---|---|
| `disp`, `disp-groups` | File discovery and weighted shards replace the host groups and their `disp-groups.ts` helper. [Tool tests](../scripts/test-native-tools.py) check discovery order, shard coverage, diagnostics and exits. |
| `checked`, `by-proof` | [Checked programs](checked.cases), [explicit witnesses and mixed batches](proofs.cases), and the two kernel suites. |
| `guards`, `modules`, `mutual-rec` | [Guard ordering and failed optimizations](guards.cases), [imports, visibility, fills and local annotations](modules.cases), [mutual recursion](mutual.cases) and [module steps](../lib/frontend/module.test.disp). |
| `gadt-traits`, `std_traits`, `sugar`, `contextual-worlds` | [Indexed types and trait laws](algebra.cases), [dispatch](methods.cases), [syntax](syntax.cases) and the GADT, sugar and transport tests in [lib/tests](../lib/tests). The contextual-world tests went with the worlds they described; their transport cases remain. |
| `host-bridge-soundness`, `p1-kernel-trust-chain`, `t1-bootstrap-cert`, `world-bootstrap` | [Forgery and unverified dependencies](trust.cases), [loader tests](../lib/frontend/loader.test.disp), [guard tests](guards.cases) and [CLI fixtures](../scripts/native-check.py). The TypeScript proof receipt cache and its deserializer are gone. |
| `soundness-pin`, `power-hierarchy` | [Core export](../core/export.py), kernel and extension locks, [independent Lean and Rocq verification](../scripts/verify-proofs.sh), [status graph](../website/scripts/check-status-graph.mts) and [credence](../website/scripts/credence.test.mts). |
| `driver`, `run-defaults`, `io-executor`, `native-frontend`, `self-hosting-e2e` | [CLI tests](../scripts/test-native-cli.py), the Wasmtime tests and the [bootstrap fixed point](../scripts/bootstrap.sh). These run executable files and check IO, file permissions, entry points, output and replay. Backend selection ended with the host. |
| `parser`, `inlays`, `doc-annotations`, `lint` | [Native frontend](../lib/frontend), [native tools](../lib/tools), [editor grammar](../website/scripts/parser.test.mts) and [inlay tests](../website/scripts/inlays.test.mts). The TypeScript autofixer and rules specific to its AST are retired. The strict documentation check scans both core and library sources. |
| `compositional-syntax`, `dispcst`, `frontend-agnostic`, `stage2-disp-frontends`, `syn-mirror`, `syntax-compression` | [Cross-syntax imports](hosted.cases), [syntax modules](../lib/syntax), [parser](../lib/frontend/parse.test.disp) and [editor](../website/scripts/parser.test.mts). The JavaScript frontend plugin API, TypeScript mirror timings and compression experiments are retired. |
| `syn-engine-wasm`, `syntax-lens-wasm` | [Wasm emission](../lib/wasm/emit.test.disp), the two native [editor kernel builds](../scripts/web-kernels.disp) and [lens checks](../website/scripts/lens-check.mts). |
| `canopy-graph-sync`, `native-measurements` | The [graph](../website/scripts/check-status-graph.mts) and [benchmark ledger](../website/scripts/native-measurements.test.mts) checks moved with the site code. |

## Optimization and execution

| Former suite | What survives |
|---|---|
| `tree`, `core-ir`, `machine` | [Tree equality](../lib/tests/tree_eq.test.disp), [intermediate terms](../lib/frontend/cir.test.disp), [resumable evaluation](../lib/tests/refuter.test.disp), and the Rust seed tests. The old JavaScript dispatch counter and its equality with the host's step count no longer exist. |
| `bridge4`, `repr-opt`, `refinement-store`, `graph-store`, `graph-stress` | [Scoring and representation swaps](../lib/search), [graph operations](../lib/graph/store.test.disp), and [state corruption tests](../scripts/test-native-optimizer.py). The JavaScript database, backend matrix, invalidation hooks and Pareto installer were host interfaces. |
| `checker-opt`, `kernel-opt`, `fast-bundle`, `memo-cache` | Cranelift checker patches, the sealed host bundle, snapshots of host memo tables and their warm step accounting have no consumers. Native checks cover [evidence](../lib/legacy_compiler/flywheel/evidence.test.disp), [binary changes](../scripts/test-native-generation.py), [rejected proofs](../lib/legacy_compiler/flywheel/kernel_cert.test.disp) and the [unaccelerated audit](../.github/workflows/nightly.yml). |
| `flywheel`, `flywheel-f0`, `flywheel-f1`, `flywheel-f2`, `flywheel-apps`, `flywheel-fundamental`, `flywheel-next4`, `flywheel-upgrades` | [Search](../lib/search/search.test.disp), [compiler and Wasm proofs](../lib/wasm), [closed search](../lib/tests/flywheel_closed.test.disp), [recursive trials](../lib/search/trial.test.disp) and [policy tests](../lib/legacy_compiler/flywheel/policy.test.disp). The TypeScript search spaces, CDCL and MaxSAT engine, JIT registration and four-backend timings were separate experiments and have been removed. |
| `meta-x86-stage1`, `meta-x86-stage2`, `meta-x86-stage3`, `meta-x86-stage4`, `x86-self-improve`, `x86-wave2-flywheel` | [Optimizer and offline replay](../scripts/test-native-optimizer.py), [admission and rollback](../lib/tests/generation.test.disp), [executable audit](../scripts/test-native-generation.py) and [reproducible transfer experiment](../scripts/optimizer-study.py). The old staged Node launcher and the host callback that installed generated code are gone. |
| `disp-cli-x86`, `x86-avx2-par`, `x86-integration`, `x86-isa-ext`, `x86-model`, `x86-phases-1-4`, `clbg-mt`, `clbg-simd` | [Instruction encodings and floating-point bits](../lib/x86/encoding.test.disp), [proofs, simulator and runtime](../lib/x86), [standalone executables](../scripts/test-native-targets.py) and [CLI builds](../scripts/test-native-cli.py). The addon-specific CPU feature API and in-process timing assertions are gone. |
| `domain3-bench` | The multi-backend benchmark requires the retired host. Historical results remain in the website data. The [verification pilot](../lib/bench/verify_pilot.test.disp) still runs as a Disp suite. |
| `eval-abi`, `eval-export`, `eval-ic-net`, `eval-lambada`, `eval-naive`, `eval-naive-elaborate`, `eval-rust-eager`, `eval-rust-eager-native`, `eval-spacetime`, `eval-wasm-eval` | These exercised the deleted host session ABI, external peers, adapters, native addon and experimental evaluators. The separate browser Wasm reducer is still exercised by [playground tests](../website/scripts/native.test.mts) and the Learn examples. |
