# Archived `judge` / `confirm.disp` Checker

Retired once Disp's promoted evaluator-map kernel at [`lib/kernel/`](../../lib/kernel/) covered all theory suites, resource/effect/cost systems, stratified universes, callable types, and stream-backed refutation with mechanized soundness:

- `theories/{cube,system_t,mltt}.test.disp` → [`lib/kernel/pts.test.disp`](../../lib/kernel/pts.test.disp)
- `theories/{affine,graded,cost}.test.disp` → [`lib/kernel/resources.test.disp`](../../lib/kernel/resources.test.disp)
- `theories/finite.test.disp` → [`lib/kernel/soundness.test.disp`](../../lib/kernel/soundness.test.disp)
- `theories/{grammar,dialectica,classical}.test.disp` → [`lib/kernel/theories.test.disp`](../../lib/kernel/theories.test.disp)
- `theories/checked.disp` + `test/checked.test.ts` → [`lib/kernel/surface.disp`](../../lib/kernel/surface.disp) + [`test/checked.test.ts`](../../test/checked.test.ts)
- `confirm.disp`, `rules.disp`, `TYPES.html`, `JUDGE.html`, `tests/{confirmer,rules,types_doc,claim}.test.disp` → superseded by [`lib/kernel/`](../../lib/kernel/) and [`TYPE_SYSTEM.typ`](../../TYPE_SYSTEM.typ).
