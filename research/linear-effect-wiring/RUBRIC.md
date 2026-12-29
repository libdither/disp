# Boxed Wire-Tree Studio — Review Rubric

Quality rubric for iterating the interactive **Boxed Wire-Tree Calculus** player & visual creation editor (`research/linear-effect-wiring/`), benchmarked against Disp's tree playground (`website/src/lib/playground/RUBRIC.md`), `archive/research/linear-ic-net/player/`, and `archive/research/spacetime-wiring/index.html`.

Target bar: **overall weighted score >= 9.0 / 10**, **every category >= 8.5 / 10**, and **zero hard fails**.

---

## Scenarios (verified headlessly in Chromium + Node every UI round)

| ID | Scenario | Verification |
|---|---|---|
| S1 | **First 5 minutes (Desktop 1440×900 dark + light)** | Fresh storage: default preset loads immediately with live signals, clean hierarchy, zero overlapping labels, obvious next action (welcome strip / quick tour). |
| S2 | **Reversible logic & true `dagger` (`not`, `cnot`, `toffoli`, `reversible_adder_4bit`)** | Step forward watching animated packets; toggle input pads live; click `⇄ dagger` and watch outputs run strictly backward to exact original inputs with `Erased: 0b` and zero history. |
| S3 | **Bennett ancillas (`copy_bit`, `compute_copy_uncompute`)** | Switch to **Thermodynamic / Heat Lens**: ancillas rise on `Leaf` and return cleanly to 0 on `Unleaf` with `0 Forget` heat puffs. |
| S4 | **Irreversible loops & Entropy Tray (`nat_add`, `fib_loop`)** | Play through multiple `Loop` iterations; verify top back-edge arcs visibly, red `Forget` puffs land in Entropy Tray, stepping backward past `Forget` highlights Bennett residue re-feeding. |
| S5 | **Hardware Boxing & `.opt.disp` Override Workbench (`u64_add`, `ripple_vs_parallel_adder`, `linear_ram_sort`)** | Switch to **Hardware / Unboxing Lens** (gold unboxed registers vs cyan dynamic trees vs green native `Box`); double-click `Box` to zoom in via breadcrumbs; toggle fast override & check the displayed input cases; compare spec vs override cost. |
| S6 | **Dynamic recursive trees (`tree_mirror`, `tree_size`, `tree_eq`)** | Edit input tree value; step through `Pair`/`Unpair` + `Loop` stack; confirm `tree_mirror` is 100% reversible (`0 Forget`, `dagger` restores original tree). |
| S7 | **Self-Reflection split-pane (`meta_dagger`, `meta_heat_audit`, `meta_self_interp`, `higher_order_map`)** | Switch to **Reflection / Meta Lens**: secondary synced viewport displays the live `Graph` tree travelling on the wire, highlights nodes as the outer graph transforms/interprets it, and `meta_self_interp` genuinely runs the encoded graph (not faked in JS!). |
| S8 | **External Coroutine IO (`console_counter`, `echo_repl`)** | Step closed `Graph` to `Yield(...)`, interact via live mini-terminal panel, resume graph with user reply without any external `Op` parameter. |
| S9 | **Visual Creation & Structural Editing** | Drag/drop primitive + Box Shelf item onto canvas; drag node; click/drag port-to-port rewiring; trigger non-linear port warning & apply 1-click linear quick-fix; marquee-select nodes & press `B` (Extract Box) then `U` (Inline Box); edit Disp text in right drawer & verify live canvas sync; test Undo/Redo (`Ctrl+Z`/`Ctrl+Y`). |
| S10 | **Interruptions, Keyboard & Mobile (420×860)** | Press `→` 8× fast, scrub timeline mid-flight, switch preset mid-Play, verify zero ghost pills/errors; verify full keyboard navigation + `prefers-reduced-motion`; verify responsive 420×860 layout has usable tabs/stepping with zero overflow/clipping. |
| S11 | **Programs as data** | Edit a function, invert it, connect the generated graph to an interpreter, inspect the intermediate wire and exercise a failing inverse. Pin and reuse the result. |
| S12 | **Saved programs** | Choose a saved graph by name, drag a preset onto an input, undo and switch examples. |
| S13 | **Zoom and replacement checks** | Zoom through a box and back without losing the playback position. Catch a wrong replacement that agrees on the displayed input. |
| S14 | **Nested input edits** | Change a loop input, reset it, change it again and return to the same parent step and comparison. |
| S15 | **Local definitions** | Change one occurrence of a function. Reject a paste that would silently change its meaning and exercise full graph transfer. |
| S16 | **First wires** | Insert a box on a wire, check the remaining ports by name and finish a working copier. |
| S17 | **Short mobile screens** | Keep the active inverter and intermediate program visible while stepping the composed circuit. Change its inputs and confirm the failing assertion. |
| S18 | **Two-finger navigation** | Zoom and translate around the contact midpoint. Preserve the camera across tabs and the zoom level when a finger rejoins a pinch. Cancel a drag or add a second finger without moving the node or adding undo history. Undo a completed drag immediately. |
| S19 | **Touch selection and nesting** | Pick two nodes, box them, delete, undo, and open the recovered box by double-tap. Pinch into and out of the same box. Check the full change in scale, the position under the midpoint and the parent step. |
| S20 | **Touch wiring** | Insert a box into a wire. Snap a drag near a pin, try a repair and undo it, then join two pins by tapping. Run the copier and check both outputs. |
| S21 | **Scrolling and playback** | Flick the box shelf without adding a box. Scrub the timeline and change the playback speed by touch. |
| S22 | **Rotation** | Keep the active box, its inputs and the current step visible across portrait and landscape sizes from 320×568 to 1024×768. Finish the program, then rotate a circuit opened in landscape and check its labels. |
| S23 | **Zoom and edit** | Check the pointer anchor and visible labels at low magnification. Zoom through a box and a switch arm, bypass an inverter, delete it and return to the parent. Check the changed output and undo back to the original computation. Check that a single wheel event immediately moves the same SVG drawings around the pointer, with no animation or opacity gap. |
| S24 | **Large sub-circuits** | Count all 255 nodes inside the adder before entering it. Fit the entire adder and zoom out to its parent. Repeat a round trip with reduced motion. |
| S25 | **Code drafts** | Switch presets and descend into another circuit with incomplete text in both code formats. Restore bindings, metadata and selection. Require confirmation before a draft can overwrite a newer edit. |
| S26 | **Shared definitions** | Edit one of two calls to the same inverter. Select the neighboring circuit directly, verify its position and outputs, then undo and redo. Check the parent timeline and original preset. |
| S27 | **Working copies** | Close an unsaved copy, resume it from Presets and discard the draft. |
| S28 | **Renumbering** | Keep different drafts in two calls. Delete the first, reopen the second under its new number, undo and verify both drafts. |
| S29 | **Nested values** | Change the parent inputs after completing a child run. Check that obsolete signals clear from the same drawing, the next run uses the new inputs, and temporary child values stay local. |
| S30 | **Live inputs** | Toggle both arms of a switch, inspect all wire values in a copier, and change and reset a nested input. Check the camera and selection. |
| S31 | **Repeat** | Replay a single step across a cycle boundary. Change inputs during playback and after pausing. Verify that stepping still works. |
| S32 | **Adding nodes** | Rebuild the inverter in the fork arm of `cnot` from the picker. Check the pins, parent result, keyboard shortcuts, undo and wire insertion. |
| S33 | **Mobile editing** | Pinch, edit a bit and verify the camera and live outputs. Add and delete a node, then open the picker on small portrait and landscape screens. |

---

## Weighted Categories (0–10 each)

- **10:** Nothing a picky first-time PL researcher would fault; clearly matches or beats Disp's tree playground & spacetime-wiring studio.
- **8:** Works cleanly, minor visual or interaction polish left.
- **6:** Functional, but a newcomer hits friction or an obvious rough edge.
- **4:** Significant missing capability, fake/mocked behavior, or confusing UX.
- **2:** Broken.

### 1. Animation & Physical Readability (weight 30)
- **The calculus is visible in the motion:** packets glide smoothly along curved `WireEdge` paths with physical easing (`requestAnimationFrame` + `getPointAtLength`), `Switch` clearly routes port 0 and dims the untaken arm, `Loop` pulses visibly over the top back-edge, `Forget` visibly puffs discarded bits toward the Entropy Tray, `dagger` visibly reverses flow.
- **Identity & restraint:** unchanged nodes stay still; single clear focal point per step; timing (~250–500 ms default, adjustable speed); rapid stepping/scrubbing cancels cleanly with zero ghost particles; `prefers-reduced-motion` respected.

### 2. Visual Creation & Structural Editing (weight 22)
- Feels like a genuine structural IDE for a future boxed-graph Disp, not a read-only viewer.
- Drag/drop from Primitives & Content-Addressed Box Shelf; port-to-port rewiring with live port-bijection checker; 1-click linear repairs (`CopyBit`, `Forget`, `Leaf`, `Pair`/`Unpair`); marquee-select + **`B` Extract Box** / **`U` Inline Box**; **bidirectional Disp text $\leftrightarrow$ visual canvas** sync with parse diagnostics; Undo/Redo and custom Box persistence (`localStorage`).

### 3. Fractal Navigation, Multi-Lens & `.opt.disp` Workbench (weight 16)
- Wheel and pinch keep the circuit under the pointer or midpoint through nested boxes, switch arms and loop bodies. Double-click and breadcrumbs offer direct navigation.
- All 4 lenses (**Signal**, **Heat**, **Hardware**, **Reflection**) genuinely transform understanding rather than cosmetic color swaps.
- `.opt.disp` Override Workbench lets users attach/toggle native or algorithmic overrides on a `Box`, compare observed and generated test cases with explicit coverage counts, and compare Spec vs. Override costs.

### 4. Preset Breadth & Semantic Authenticity (weight 14)
- All 7 categories (25 presets) present, rich, and **100% genuine** — executed by the real closed 8-constructor Wire-Tree engine (`Leaf`, `Unleaf`, `Pair`, `Unpair`, `Switch`, `Loop`, `Box`, `Forget`), NEVER hard-coded shortcut outputs disguised as graph runs.
- `check.mjs` verifies linearity, outputs, exact heat counts, `dagger` roundtrip, `graphToTree`/`treeToGraph`, `printDisp`/`parseDisp`, `boxSelection`/`inlineBox`, and reported matches for the supplied override cases.

### 5. Visual Design, Dual Theme & Layout (weight 10)
- Crisp Disp visual language (inspired by `archive/research/linear-ic-net/player/`, `archive/research/spacetime-wiring/index.html`, and `/playground/`) in **both Dark and Light themes**.
- Clean visual hierarchy, zero clipped text or overlapping SVG boxes/labels at 1440×900 and 1080×800, clear iconography and labels, welcoming first-5-minutes onboarding without clutter.

### 6. Robustness, Accessibility & Mobile (weight 8)
- Zero console errors or uncaught exceptions across every scenario.
- Phone and tablet layouts keep the graph usable with touch controls in both orientations. Exercise gestures with Chromium touch contacts at device scale factor 2.
- Full keyboard navigation (`Space`, `←`/`→`, `Home`/`End`, `B`, `U`, `Esc`, `D`, `1`–`4`, `Ctrl+Z`/`Ctrl+Y`, `?` help), visible focus rings, legible contrast in both themes.

---

## Hard Fails (cap overall score at 5.0 until resolved)

1. Any browser console error or uncaught JS exception in any scenario.
2. Any preset that fakes its computation in JS instead of actually running through the closed Wire-Tree engine (except when a user explicitly enables an override on a `Box` after the implementation and the spec agree on the tested inputs).
3. Any wrong computation output, broken linearity check, or broken `dagger` inversion on a reversible preset.
4. Any clipped, overlapping, or unreadable SVG labels/wires at 1440×900, 1080×800, or 420×860.
5. Any stale ghost animation artifacts after rapid stepping, scrubbing, or switching presets mid-Play.
