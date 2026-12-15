"""Negative controls for the published measurements. Run with python bench/transfer/test_audit.py."""

import copy
import shutil
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

import activation
import audit
import callers
import chain_trials
import codecs_study
import dual_trials
import engines
import expense
import factorial
import forest_trials
import forward_trials
import frozen as measured_sources
import generations
import index_trials
import integrated
import native_trials
import payback
import policies
import portable
import proof_order
import proof_paths
import proof_trials
import ranking
import recheck
import replication
import representations
import robustness
import sample
import scales
import stream
import study
import upgrade
import witness


class AuditTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.original = audit.audit(audit.record("final/followup", None))
        cls.cases = {c.name: c for c in study.load_suite("followup")}

    def test_history(self):
        for path, value in [
            (("examples", 0, "before"), "1234"),
            (("examples", 0, "phase"), "validate"),
            (("examples", 0, "proof_ns"), "99999999999999"),
            (("examples", 4, "attempts"), "2"),
            (("active", "c00100001"), "sacsasbc"),
            (("active", "examples"), "7"),
            (("objects", "equations"), "0" * 64),
            (("parent",), "1" * 64),
            (("train_ns",), 0),
        ]:
            with self.subTest(field=path):
                frozen = copy.deepcopy(self.original["freeze"])
                assign(frozen, path, value)
                with self.assertRaises(ValueError):
                    audit.ledger(frozen)

    def test_paired_evidence(self):
        name = "audit_trail"
        subject = self.original["cases"][name]
        build = ("builds", "learned")
        sample = ("samples", subject["large"])
        for path, value in [
            (build + ("attempts",), 3),
            (build + ("rank",), "1,0"),
            (build + ("proof_ns",), -1),
            (build + ("state",), "0" * 64),
            (build + ("valid",), 0),
            (build + ("elf",), "0" * 64),
            (build + ("graph",), subject["builds"]["plain"]["graph"]),
            (sample + ("output_hash",), "0" * 64),
            (sample + ("ticks", "comparison", "cold", "ratio"), 3),
            (sample + ("wall_ns", "raw", "plain"), [1] * study.PAIRS),
            (("aliases", "learned"), "cold"),
            (("large",), "32"),
            (("error",), "erase timing"),
        ]:
            with self.subTest(field=path):
                row = copy.deepcopy(subject)
                assign(row, path, value)
                with self.assertRaises(ValueError):
                    audit.verify_case(row, self.cases[name], self.original)

    def test_independent_controls(self):
        fixed = audit.record("final/fixed", None)
        fixed["choices"].pop(next(iter(fixed["choices"])))
        with self.assertRaises(ValueError):
            audit.check_fixed(fixed, self.original)
        reverse = audit.record("final/reversed", None)
        reverse["cases"]["billable"]["elf"] = "f" * 64
        with self.assertRaises(ValueError):
            audit.check_reversed(reverse, self.original)
        first = {"first/holdout": audit.record("first/holdout", None)}
        with self.assertRaisesRegex(ValueError, "reused the history"):
            next(replication.compare(first, first))

    def test_nearest_hint_agreement(self):
        report = audit.record("ordered/challenge", None)
        total, exact, orders = audit.nearest_hints(report)
        self.assertEqual((total, exact), (6, 0))
        self.assertEqual(sorted(orders.values()), [4, 4, 4, 6, 6, 6])
        report["freeze"]["examples"].reverse()
        self.assertEqual(audit.nearest_hints(report), (total, exact, orders))
        report["freeze"]["active"].clear()
        self.assertEqual(audit.nearest_hints(report), (6, 0, {(): 0}))

    def test_projection_includes_entire_cohort(self):
        pairs = audit.record("final/pairs", None)
        same = audit.projection(pairs, "four")
        self.assertEqual((same["programs"], same["saving"]), (24, 0))
        self.assertIsNone(audit.projection(audit.record("ordered/distance", None), "cold"))
        cohort = audit.record("ordered/challenge", None)
        self.assertGreater(audit.projection(cohort, "cold")["saving"], 0)
        self.assertLess(audit.projection(cohort, "four")["saving"], 0)
        self.assertEqual(audit.projection(cohort, "prior")["training"], cohort["freeze"]["additional_ns"])

    def test_caller_coverage(self):
        data = callers.read()
        report = audit.record("shared/sharing", None)
        result = callers.coverage(data, report)
        groups = result["groups"]
        self.assertEqual(
            (result["selected"], result["parsed"], result["graphs"], result["new"]), (151, 76, 71, 66)
        )
        self.assertCountEqual((name for group in groups.values() for name in group), data["cases"])
        self.assertEqual(len(groups["error"]), 75)
        self.assertEqual(groups["different"], [])
        self.assertEqual(groups["declined"], ["lib/wasm/eval.disp:trie_set"])
        spec = groups["same"][0]
        build = data["cases"][spec]["learned"]
        build["error"] = "omit"
        with self.assertRaisesRegex(ValueError, "invalid inventory failure"):
            callers.coverage(data, report)
        del data["cases"][spec]
        with self.assertRaisesRegex(ValueError, "missing definition"):
            callers.coverage(data, report)
        del data["files"][spec.split(":")[0]]
        with self.assertRaisesRegex(ValueError, "different source manifest"):
            callers.coverage(data, report)

    def test_representation_pairs(self):
        runs = representations.read()
        histories = [
            {k: audit.record(k, None) for k in audit.BATCHES},
            audit.archive(replication.ARCHIVE),
        ]
        second = {k: histories[1][k] for k in audit.BATCHES}
        histories[1] = second
        representations.check(runs, histories)
        # Counting a single encoding or one repeated run would be a more lenient test.
        matched = set(representations.paired_wins(runs, "cold"))
        expected = set()
        for name, pair in representations.problems(runs[0]).items():
            if all(
                "error" not in run["cases"][n]
                and all(audit.comparison(run["cases"][n], ref)["win"] for ref in ("plain", "cold"))
                for run in runs
                for n in pair
            ):
                expected.add(name)
        self.assertEqual(matched, expected)
        runs[1]["affinity"] = runs[0]["affinity"]
        with self.assertRaisesRegex(ValueError, "wrong run|same CPU"):
            representations.check(runs, histories)

    def test_proof_guide_evidence(self):
        data = proof_trials.archive()
        summary = proof_trials.check(data)
        name = next(k for k, s in summary.items() if s["restored"])
        pairs = data["runs"][name]
        base = data["native"]["cases"][name]["builds"]["learned"]
        guide = study.fields(data["fit"]["log"][-1])["proof_state"]
        for method, field, value in (
            ("auto", "restored", 0),
            ("auto", "proof_state", "-"),
            ("auto", "check_ns", -1),
            ("auto", "graph", "0" * 64),
            ("full", "elf", "0" * 64),
            ("full", "fallbacks", 1),
            ("full", "elapsed_ns", 0),
            ("full", "proof_ops", -1),
        ):
            with self.subTest(method=method, field=field):
                altered = copy.deepcopy(pairs[0])
                altered[method][field] = value
                with self.assertRaises(ValueError):
                    proof_trials.check_pair(altered, base, guide)
        fitted = copy.deepcopy(data["fit"])
        fitted["objects"][guide] = "AA=="
        with self.assertRaisesRegex(ValueError, "wrong guide digest"):
            proof_trials.validate_fit(fitted, data["native"]["freeze"])
        pairs[1]["order"].reverse()
        with self.assertRaisesRegex(ValueError, "wrong proof order"):
            proof_trials.check(data)

    def test_proof_timing_thresholds(self):
        def performance(ratios):
            return proof_trials.metric([{"auto": {"t": x}, "full": {"t": y}} for x, y in ratios], "t")

        neutral = performance([(10, 12)] * 4 + [(10, 9)] * 3)
        self.assertFalse(neutral["win"] or neutral["loss"])
        self.assertTrue(performance([(10, 12)] * 5 + [(10, 9)] * 2)["win"])
        self.assertTrue(performance([(12, 10)] * 5 + [(9, 10)] * 2)["loss"])
        self.assertIsNone(performance([(0, 0)] * 7)["ratio"])
        with self.assertRaisesRegex(ValueError, "inconsistent proof coverage"):
            performance([(10, 12)] * 6 + [(0, 0)])


class TransferTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.windows = chain_trials.archive(chain_trials.WINDOWS)
        cls.cases = {case.name: case for case in chain_trials.subjects("windows")}

    def rejects(self, check, data, edits):
        for path, value in edits:
            with self.subTest(path=path):
                bad = copy.deepcopy(data)
                assign(bad, path, value)
                with self.assertRaises(ValueError):
                    check(bad)

    def test_lint_and_compiler_controls(self):
        data = chain_trials.archive(upgrade.ARCHIVE)
        result = upgrade.check(data, self.windows[0])
        self.assertTrue(result["accepted"])
        self.assertEqual((len(result["won"]), result["lost"], result["files"]), (10, [], 183))
        self.rejects(
            lambda records: upgrade.check(records, self.windows[0]),
            data,
            [
                ((0, "evidence", "receipt"), data[0]["evidence"]["receipt"] + " "),
                ((0, "evidence", "byte"), 0),
                ((1, "core"), data[0]["core"]),
                ((1, "samples"), data[0]["samples"]),
                ((1, "samples", "deadline", 0, "successor", "elf"), "0" * 64),
                ((0, "samples", "x86", 0, "successor", "output"), []),
                ((0, "profiles", "wasm", "parent", "counters"), []),
            ],
        )

    def test_rejected_generations(self):
        initial = chain_trials.archive(upgrade.ARCHIVE)[0]["evidence"]
        policy = chain_trials.archive(policies.ARCHIVE)
        data = chain_trials.archive(generations.ARCHIVE)
        result = generations.check(data, initial, policy)
        self.assertEqual([r["accepted"] for r in result["rounds"]], [True, False, False])
        self.rejects(
            lambda records: generations.check(records, initial, policy),
            data,
            [
                (("rollback",), data["rollback"][:-1]),
                (("trials", 0, "active"), initial["trial"]),
                (("trials", 0, "markers"), []),
                (("trials", 1, "markers"), data["trials"][0]["markers"]),
                (("trials", 1, "policy"), "f" * 64),
                (("trials", 1), data["trials"][0]),
            ],
        )

    def test_guide_control(self):
        data = engines.archive(engines.GUIDE)
        reference = proof_trials.archive()
        self.assertEqual(len(engines.check_control(data, reference)), len(reference["runs"]))
        self.rejects(
            lambda records: engines.check_control(records, reference),
            data,
            [
                (("compiler",), engines.OPTIMIZER),
                (("guide",), "-"),
                (("runs", "debounce"), reference["runs"]["debounce"]),
            ],
        )

    def test_saved_proofs(self):
        data = chain_trials.archive(witness.ARCHIVE)
        cases = witness.check(data, self.windows[0])
        self.assertEqual(sum(c["obligations"] for c in cases.values()), 171)
        self.assertEqual(sum(c["steps"] for c in cases.values()), 24)
        self.rejects(
            lambda d: witness.check(d, self.windows[0]),
            data,
            [
                (("checker",), "-"),
                (("recorder",), "-"),
                (("cases", "deadline", "sha256"), "0" * 64),
                (("cases", "solo", "elf"), "0" * 64),
                (("cases", "switches", "data"), data["cases"]["solo"]["data"]),
            ],
        )
        row = self.windows[0]["cases"]["deadline"]["builds"]["learned"]
        payload = witness.decode(data["cases"]["deadline"])
        i, j = witness.parse(payload, row)[-1]
        self.assertGreater(j - i, 1)
        for invalid in (
            payload[:-1],
            payload[:i] + payload[j:],
            payload.replace(b"sacoasbc", b"sacsbsac", 1),
        ):
            with self.assertRaises(ValueError):
                witness.parse(invalid, row)

    def test_deployment(self):
        trials = chain_trials.archive(payback.ARCHIVE)
        reference = expense.archive()

        def checked(data):
            return payback.check(data, self.windows[0], reference)

        summary = checked(trials)
        self.assertEqual(summary["requests"], 6144)
        self.assertEqual(summary["costs"]["ten"]["runtime"], summary["costs"]["learned"]["runtime"])
        self.assertEqual(
            summary["costs"]["learned"]["upfront"], summary["training"] + summary["costs"]["learned"]["build"]
        )
        self.rejects(
            checked,
            trials,
            [
                (("stream", "sha256"), "-"),
                (("times", "plain", "deadline", 3), -1),
                (("times", "learned", "solo"), trials["times"]["plain"]["solo"]),
                (("history", "train_ns"), 0),
                (("builds", "channels", "plain", "elf"), "-"),
                (("builds", "clockwise", "ten", "elapsed_ns"), 0),
            ],
        )

    def test_build_cost(self):
        data = expense.archive()
        results = expense.check(data, self.windows)
        self.assertEqual(len(results), len(self.cases))
        first = ("rounds", 0, 0)
        self.rejects(
            lambda rows: expense.check(rows, self.windows),
            data,
            [
                (("rounds",), data["rounds"][1:]),
                (first + ("order",), []),
                (first + ("builds", "ten", "elf"), "0" * 64),
                (first + ("builds", "four", "proof_state"), "0" * 64),
                (first + ("builds", "full", "elapsed_ns"), 0),
            ],
        )
        budget = expense.budget(results, self.windows[0], "full")
        self.assertEqual(budget["saving"], 0)
        self.assertIsNone(budget["payback"])

    def test_ranking(self):
        data = chain_trials.archive(ranking.ARCHIVE)
        result = ranking.check(data, self.windows)
        self.assertEqual(len(result), len(self.cases))
        self.rejects(
            lambda records: ranking.check(records, self.windows),
            data,
            [
                (("control",), chain_trials.HELPERS),
                (("runs", 0, "order"), []),
                (("runs", 0, "stored", "rank"), "0"),
                (("runs", 1, "stored", "attempts"), 0),
                (("runs", 3, "stored", "state"), "-"),
                (("runs", 4, "learned", "elf"), "0" * 64),
                (("runs",), data["runs"][:-1]),
            ],
        )

    def test_regression_evidence(self):
        data = integrated.archive(integrated.REPAIRED)
        self.assertEqual(data["rejections"], [])
        self.rejects(
            integrated.check,
            data,
            [
                (("initial", "examples"), []),
                (("extended", "parent"), "f" * 64),
                (("reports", "holdout", "freeze", "objects"), {}),
            ],
        )
        extra = chain_trials.archive(recheck.ARCHIVE)
        self.rejects(
            lambda trials: recheck.check(trials, data),
            extra,
            [
                (("history", "objects"), {}),
                (("reports", "encoding", "cases"), {}),
                (("reports", "conditions", "sources"), {}),
                (("reports", "windows", "cases", "deadline", "oracle"), []),
                (("reports", "windows", "cases", "solo", "build", "proof_state"), "-"),
            ],
        )

    def test_activation_selection(self):
        record = chain_trials.archive(activation.ARCHIVE)["selection"]
        decisions = activation.check(record)
        self.assertTrue(decisions)
        lines = record["trials"][0]
        pos = next(i for i, s in enumerate(lines) if s.startswith("measure "))
        measure = lines[pos].split()
        measure[4] = str(int(measure[4]) + 1)
        self.rejects(
            activation.check,
            record,
            [
                (("parent",), "0" * 64),
                (("procedure",), "0" * 64),
                (("trials", 0, pos), " ".join(measure)),
                (("trials", 0, 0), lines[0].replace("1000", "2")),
                (("trials", 0, 1), lines[1].replace(activation.CHOICES[0], activation.CHOICES[1])),
            ],
        )
        if decisions[-1]["active"]:
            self.rejects(
                activation.check,
                record,
                [
                    (("checked",), "0" * 64),
                    (("validation",), []),
                    (("layout", "slots"), []),
                    (("checker",), activation.PARENT),
                ],
            )

    def test_activation_transfer(self):
        policy = chain_trials.archive(policies.ARCHIVE)
        data = chain_trials.archive(activation.ARCHIVE)

        def validate(d):
            return native_trials.check(d, policy, self.windows[0])

        result = validate(data)
        if not result["trials"][-1]["active"]:
            self.rejects(validate, data, [(("runs",), [{}])])
            return
        self.assertEqual(len(result["runs"]), 2)
        for suite, count in [("programs", 12), ("library", 22)]:
            metrics = result[suite]
            self.assertEqual(len(metrics["matched"]) + len(metrics["missed"]), count)
        one = ("runs", 0, "programs", "deadline", 0)
        self.rejects(
            validate,
            data,
            [
                (("runs", 1, "cpu"), data["runs"][0]["cpu"]),
                (("runs", 0, "inputs"), "0" * 64),
                (one + ("child", "graph"), "-"),
                (one + ("child", "proof_ops"), "0"),
                (one + ("observer", "counters"), []),
                (one + ("order",), []),
                (("runs", 1, "library"), {}),
            ],
        )

    def test_library_sample(self):
        policy = chain_trials.archive(policies.ARCHIVE)
        data = chain_trials.archive(sample.ARCHIVE)
        report = sample.check(data, policy)
        self.assertEqual(report["total"], len(report["matched"]) + len(report["missed"]))
        key = next(iter(data[0]["artifacts"]))
        self.rejects(
            lambda records: sample.check(records, policy),
            data,
            [
                ((0, "selection", "targets"), {}),
                ((0, "policy"), "0" * 64),
                ((1, "core"), data[0]["core"]),
                ((1, "samples"), data[0]["samples"]),
                ((0, "artifacts", key), "AA=="),
            ],
        )

    def test_sample_rejects_changed_module(self):
        with measured_sources.library("helpers") as root, TemporaryDirectory() as temp:
            changed = Path(temp)
            shutil.copytree(root / "lib", changed / "lib")
            self.assertEqual(sample.selection(root=changed), sample.recorded_selection(False))
            (changed / "lib/wasm/eval.disp").write_text("// different library\n")
            with self.assertRaisesRegex(ValueError, "different library sample"):
                sample.selection(root=changed)

    def test_typed_sample(self):
        policy = chain_trials.archive(policies.ARCHIVE)
        data = chain_trials.archive(sample.TYPED)
        report = sample.check(data, policy, True)
        self.assertEqual(report["total"], 11)
        with measured_sources.library("helpers") as root:
            earlier = sample.selection(root=root)["targets"].keys() | native_trials.cohort(root).keys()
        self.assertFalse(report["targets"].keys() & earlier)
        spec = report["matched"][0]
        self.rejects(
            lambda records: sample.check(records, policy, True),
            data,
            [
                (("reference", "rows", spec, "checked", "graph"), "0" * 64),
                (("reference", "rows", spec, "original", "error"), "timeout"),
                (("reference", "compiler"), sample.TYPED_COMPILER),
                (("runs", 0, "compiler"), policy["compiler"]),
                (("runs", 1, "selection", "targets"), {}),
            ],
        )

    def test_new_equations(self):
        data = chain_trials.archive(index_trials.ARCHIVE)
        report = index_trials.check(data)
        self.assertEqual(len(report["cases"]), 12)
        self.assertEqual(len(report["retained"]["changed"]), 2)
        self.rejects(
            index_trials.check,
            data,
            [
                (("source",), "0" * 64),
                (("learned", "train_ns"), -1),
                (("retention",), {}),
                (("runs", 1, "core"), data["runs"][0]["core"]),
                (("runs", 0, "rows", "followers", "builds", "learned", "state"), "-"),
            ],
        )

    def test_dual_calls(self):
        prior = chain_trials.archive(index_trials.ARCHIVE)
        data = chain_trials.archive(dual_trials.ARCHIVE)

        def check(trial):
            return dual_trials.check(trial, prior)

        result = check(data)
        self.assertEqual(len(result["cases"]), 8)
        self.assertEqual(len(result["retained"]["full"]["changed"]), 2)
        self.rejects(
            check,
            data,
            [
                (("replayed",), {}),
                (("control", 0), "-"),
                (("retention", "legacy"), {}),
                (("runs", 0, "rows", "registry", "builds", "projected", "feature"), "-"),
                (("runs", 1, "rows", "reported", "checks"), 0),
            ],
        )

    def test_state_forwarding(self):
        previous = forward_trials.previous()
        data = chain_trials.archive(forward_trials.ARCHIVE)

        def check(trial):
            return forward_trials.check(trial, previous)

        result = check(data)
        self.assertEqual(len(result["cases"]), 8)
        self.assertEqual(result["retained"]["full"]["changed"], [])
        self.rejects(
            check,
            data,
            [
                (("replayed", "dual"), {}),
                (("previous",), {}),
                (("retention", "full"), {}),
                (("compiler", 1), "-"),
                (("runs", 1, "rows", "blocks", "builds", "basecase", "graph"), "-"),
                (("runs", 0, "rows", "alarms", "aliases", "wide"), "-"),
            ],
        )

    def test_new_proofs(self):
        data = chain_trials.archive(portable.ARCHIVE)
        builds = chain_trials.archive(forward_trials.ARCHIVE)

        def check(trial):
            return portable.check(trial, builds)

        report = check(data)
        self.assertEqual(set(report), set(portable.SUITES))
        self.rejects(
            check,
            data,
            [
                (("forward", "cases"), {}),
                (("dual", "cases", "calendar", "elf"), "0" * 64),
                (("indexing", "cases", "followers", "data"), "AA=="),
                (("indexing", "checker"), data["indexing"]["recorder"]),
            ],
        )

    def test_proof_methods(self):
        programs = chain_trials.archive(forward_trials.ARCHIVE)
        data = chain_trials.archive(proof_paths.ARCHIVE)

        def check(trial):
            return proof_paths.check(trial, programs)

        report = check(data)
        self.assertTrue(report["rows"]["escapes"]["qualifies"])
        self.assertFalse(report["passed"])
        self.assertEqual(report["rows"]["tickets"]["valid"], 1)
        self.assertEqual(report["rows"]["interrupts"]["split"], 2)
        subject = ("subjects", "escapes")
        self.rejects(
            check,
            data,
            [
                (("training", "guide"), "unknown"),
                (("training", "elapsed_ns"), 1),
                (("negative", 3), {}),
                (subject + ("builds", "portfolio", "choices"), []),
                (subject + ("builds", "cases", "proof_ops"), "0"),
                (subject + ("builds", "full", "valid"), "2"),
                (subject + ("builds", "split", "law"), "sacpasbc,sacpasbc"),
                (subject + ("times", 1, 0, "proof_state"), "other"),
                (subject + ("times", 2, 1, "generate_ns"), "999999999999"),
            ],
        )

    def test_proof_order(self):
        programs = chain_trials.archive(forward_trials.ARCHIVE)
        paths = chain_trials.archive(proof_paths.ARCHIVE)

        def check(trial):
            return proof_order.check(trial, programs, paths)

        data = chain_trials.archive(proof_order.ARCHIVE)
        runs = proof_order.reproductions(programs, paths)
        self.assertEqual(len(runs), 3)
        for run in runs:
            self.assertEqual(run["extra_proofs"]["learned-first"], 2)
            self.assertEqual(run["extra_proofs"]["split-first"], 2)
        job = ("rows", "escapes", "learned-first")
        self.rejects(
            check,
            data,
            [
                (job + ("fallbacks",), "1"),
                (job + ("elapsed_ns",), 0),
                (job + ("elf",), "0" * 64),
                (job + ("proof_state",), "-"),
            ],
        )

    def test_branching_inputs(self):
        builds = chain_trials.archive(forward_trials.ARCHIVE)
        selection = chain_trials.archive(activation.ARCHIVE)["selection"]
        data = chain_trials.archive(forest_trials.ARCHIVE)

        def check(trial):
            return forest_trials.check(trial, builds, selection)

        result = check(data)
        self.assertFalse(result["problems"])
        deployed = result["deployment"]
        self.assertEqual(deployed["requests"], forest_trials.BATCHES * 8)
        self.assertEqual(deployed["costs"]["wide"]["same"], 8)
        repeat = chain_trials.archive(forest_trials.REPEAT)
        self.assertTrue(check(repeat)["goal"])
        forest_trials.compare_replay(data, repeat)
        with self.assertRaisesRegex(ValueError, "reused timings"):
            forest_trials.compare_replay(data, data)
        name = "after_breaks"
        image = next(iter(data["stream"]["times"][name]))
        self.rejects(
            check,
            data,
            [
                (("original", "rows", name, "learned", "graph"), "0" * 64),
                (("proof", "replay_ns"), 0),
                (("lanes", 1, "cpu"), data["lanes"][0]["cpu"]),
                (("stream", "order"), "0" * 64),
                (("stream", "times", name, image, 2), 0),
            ],
        )

    def test_native_io(self):
        data = chain_trials.archive(codecs_study.ARCHIVE)
        programs = chain_trials.archive(forward_trials.ARCHIVE)

        def check(trial):
            return codecs_study.check(trial, programs)

        report = check(data)
        self.assertEqual(set(report["effects"]), {"library", "windows", "forward"})
        self.assertEqual(len(report["cores"]), 2)
        row = ("builds", "forward", "revisions", "ten")
        self.rejects(
            check,
            data,
            [
                (("training", "search_ns"), 0),
                (("training", "builds", "b", "both", "law"), "not an equation"),
                (("setup", "timing", "builder"), 0),
                (row + ("build", "trained", "graph"), "0" * 64),
                (row + ("extra",), 0),
                (("runs", 1, "cpu"), data["runs"][0]["cpu"]),
                (("runs", 0, "cases", "raw_len", "small"), {}),
                (("runs", 1, "order"), "f" * 64),
            ],
        )

    def test_large_inputs(self):
        data = chain_trials.archive(scales.ARCHIVE)
        builds = chain_trials.archive(codecs_study.ARCHIVE)

        def verify(traces):
            return scales.check(traces, builds)

        result = verify(data)
        self.assertEqual(set(result["results"]), {"2", "4"})
        self.assertGreater(result["calls"], 0)
        case = (1, "cases", "4", "decisions")
        image = next(iter(data[1]["cases"]["4"]["decisions"]))
        self.rejects(
            verify,
            data,
            [
                ((1, "cpu"), data[0]["cpu"]),
                ((0, "inputs"), ""),
                (case, {}),
                (case + (image, 3), -1),
                ((0, "order"), ""),
            ],
        )
        fail = copy.deepcopy(data)
        assign(fail, case + (image, 3), "timeout")
        self.assertGreater(len(verify(fail)["errors"]), len(result["errors"]))

    def test_forwarding_stream(self):
        data = chain_trials.archive(stream.ARCHIVE)
        builds = chain_trials.archive(forward_trials.ARCHIVE)

        def check(trial):
            return stream.check(trial, builds)

        result = check(data)
        self.assertEqual(result["requests"], stream.COUNT * 8)
        self.assertEqual(result["costs"]["learned"]["same"], 8)
        first, second = list(data["times"]["blocks"])[:2]
        self.rejects(
            check,
            data,
            [
                (("stream", "inputs"), "-"),
                (("order",), "0" * 64),
                (("times", "blocks", first, 0), 0),
                (("times", "blocks", first), data["times"]["blocks"][second]),
                (("times", "revisions"), {}),
            ],
        )

    def test_two_native_functions(self):
        data = chain_trials.archive(factorial.ARCHIVE)
        choices = chain_trials.archive(activation.ARCHIVE)["selection"]

        def check(trial):
            return factorial.check(trial, choices, self.windows[0])

        self.assertEqual(check(data)["runs"], 768)
        self.rejects(
            check,
            data,
            [
                (("cores", 0, "core"), data["cores"][1]["core"]),
                (("cores", 1, "ids", "emitter"), activation.PARENT),
                (("audit", factorial.VERIFY), []),
                (("cores", 0, "runs", 0, "order"), []),
                (("cores", 1, "runs", 1, "builds", "both", "process_ns"), 0),
                (("cores", 0, "runs", 0, "builds", "verifier", "elf"), "-"),
            ],
        )

    def test_real_composition(self):
        result = chain_trials.check(self.windows)
        seq = result["sequences"]
        self.assertEqual((seq["unique"], seq["unseen"], seq["exact"], seq["best_fixed"]), (9, 9, 1, 3))
        self.assertEqual(seq["inventory"], [0, 6, 9])
        self.assertEqual(sorted(seq["nearest"]), [2, 3, 3, 6, 6, 8])
        first = self.windows[0]
        keys = first["freeze"]["active"]
        approved = {v for k, v in keys.items() if k == "direct" or k.startswith("c")}
        for name, case in self.cases.items():
            builds = first["cases"][name]["builds"]
            good = case.group != "boundary"
            self.assertEqual(chain_trials.complete(case, builds, approved), good)
            if good:
                self.assertFalse(chain_trials.complete(case, builds, set()))
        for path, value in [
            (("earlier", "elf"), first["cases"]["deadline"]["builds"]["learned"]["elf"]),
            (("full", "elf"), "0" * 64),
            (("learned", "proof_ops"), 0),
            (("learned", "rank"), "1,1,2"),
            (("learned", "law"), "sacoasbc,sacoasbc,sacoasbc"),
            (("four", "attempts"), 3),
        ]:
            with self.subTest(path=path):
                builds = copy.deepcopy(first["cases"]["deadline"]["builds"])
                assign(builds, path, value)
                self.assertFalse(chain_trials.complete(self.cases["deadline"], builds, approved))

    def test_selector_reconstruction(self):
        report = self.windows[0]
        decisions = chain_trials.decisions(report)
        a, b = (decisions[n]["steps"][-1] for n in ("before_break", "priority_job"))
        self.assertFalse(a["used"])
        self.assertTrue(b["used"])
        self.assertEqual(dict(a, used=True), b)
        self.assertEqual(decisions["deadline"]["positions"], [10, 10, 3])
        self.assertEqual([s["questions"] for s in decisions["deadline"]["steps"]], [[1, 2], [1, 2], [1]])
        bad = copy.deepcopy(report)
        row = bad["cases"]["deadline"]["builds"]["learned"]
        row["feature"] = row["feature"].replace("c00100001", "c11001001")
        with self.assertRaisesRegex(ValueError, "different first proposal"):
            chain_trials.decisions(bad)

    def test_independent_measurements(self):
        a, b = self.windows
        with self.assertRaisesRegex(ValueError, "different cores"):
            chain_trials.check([a, a])
        bad = copy.deepcopy(b)
        task = bad["cases"]["switches"]
        task["samples"][task["large"]]["wall_ns"]["order"][2].reverse()
        with self.assertRaisesRegex(ValueError, "execution order"):
            chain_trials.check_rotation(task, "switches", b["affinity"])
        with self.assertRaisesRegex(ValueError, "different binaries"):
            bad = copy.deepcopy(b)
            # The original elapsed time is part of the frozen per-mode build.
            bad["cases"]["accents"]["builds"]["plain"]["elapsed_ns"] += 1
            chain_trials.check([a, bad])

    def test_raw_arguments(self):
        data = chain_trials.archive(robustness.TUPLES)
        report = self.windows[0]
        result = robustness.check_tuples(data, report)
        self.assertEqual(result["inputs"], 8 * 814 + 4 * 588)
        key = next(iter(data["solo"]["outputs"]))
        self.rejects(
            lambda records: robustness.check_tuples(records, report),
            data,
            [
                (("solo", "outputs", key), "0" * 64),
                (("deadline", "outputs"), {}),
                (("accents", "executions"), 0),
            ],
        )

    def test_distinct_output_checks(self):
        tests = chain_trials.archive(robustness.ARCHIVE)
        self.assertEqual(robustness.check(tests, self.windows), 4608)
        tests[0]["cases"]["switches"]["runs"] += 1
        with self.assertRaisesRegex(ValueError, "different simulation"):
            robustness.check(tests, self.windows)
        for name in robustness.MATCHES:
            probe = robustness.challenge(self.cases[name])
            original = self.cases[name].workloads[-1]
            inputs, expected = probe.workloads[-1][1:]
            self.assertNotEqual(inputs, original[1])
            self.assertEqual(expected, inputs[-1])

    def test_native_proofs(self):
        records = engines.archive()
        proofs = proof_trials.archive()
        name = next(iter(records["times"]))
        baseline = proofs["native"]["cases"][name]["builds"]["learned"]
        sample = records["times"][name][0]
        engines.check_pair(sample, baseline)
        for k, value in [("proof_method", "direct"), ("proof_ops", -1), ("graph", "0" * 64), ("restored", 1)]:
            with self.subTest(metric=k):
                bad = copy.deepcopy(sample)
                bad["regular"][k] = value
                with self.assertRaises(ValueError):
                    engines.check_pair(bad, baseline)
        records["control"] = engines.OPTIMIZER
        with self.assertRaisesRegex(ValueError, "wrong optimizer control"):
            engines.check(records, proofs)

    def test_policy(self):
        data = engines.archive(policies.ARCHIVE)
        summary = policies.check(data)
        self.assertEqual(set(summary["batches"]), set(policies.BATCHES))
        first = data["objects"]["initial"].splitlines()[0]
        for path, value in [
            (("objects", "active"), "0" * 64),
            (("objects", "history"), data["objects"]["initial"]),
            (("groups", "terms", "artifacts", "Term.factor", "module"), first),
            (("groups", "terms", "runs", 0, "learned", "process_ns"), 1),
            (("groups", "proposals", "artifacts", "Schema.valid", "code_sha256"), first),
        ]:
            with self.subTest(path=path):
                bad = copy.deepcopy(data)
                assign(bad, path, value)
                with self.assertRaises((KeyError, ValueError)):
                    policies.check(bad)
        self.assertEqual(policies.assess([[100, 95]] * 3 + [[100, 99], [100, 101]])["saving_ns"], 5)
        self.assertEqual(policies.assess([[100, 95]] * 3 + [[100, 101]] * 2)["saving_ns"], 0)
        self.assertEqual(policies.assess([[100, 95]] * 2 + [[100, 99]] * 3)["saving_ns"], 0)


def assign(record, path, value):
    for key in path[:-1]:
        record = record[key]
    record[path[-1]] = value


if __name__ == "__main__":
    unittest.main()
