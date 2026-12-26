#!/usr/bin/env python
"""Offline checks for the proposal sampler and the comparison protocol."""

import hashlib
import math
import re
import sys
import tempfile
import types
import unittest
from contextlib import contextmanager
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

import propose
import laws
import rank
import run
import embed_rank
import bench_gpu


class Suggestions(unittest.TestCase):
    def test_transfer_requires_validation_and_a_missed_control(self):
        train = dict(law="sacoasbc", before=120, after=100, feature="f100101001")
        hints = ["f100101001=sacoasbc"]
        approved = laws.approved_law(train, train, hints)
        self.assertEqual(approved, train["law"])
        for row in (dict(train, after=101), dict(train, law="-"), dict(train, law="sacsbsac")):
            self.assertIsNone(laws.approved_law(train, row, []))
            with self.assertRaisesRegex(ValueError, "active hints"):
                laws.approved_law(train, row, hints)
        result = dict(program="p", graph="new", law=train["law"])
        arm = dict(heldout=result, approved=approved)
        control = dict(program="p", graph="p")
        self.assertTrue(laws.transferred(arm, control))
        self.assertFalse(laws.transferred(arm, result))
        self.assertFalse(laws.transferred(dict(arm, approved=None), control))
        self.assertFalse(laws.transferred(dict(arm, approved="sacsbsac"), control))
        with self.assertRaisesRegex(ValueError, "control program"):
            laws.transferred(arm, dict(control, program="other"))

    def test_equation_rankings(self):
        rows = [dict(key=k, left=l, right=r, logp=-i)
                for i, (k, l, r) in enumerate(rank.candidates())]
        self.assertEqual(len({row["key"] for row in rows}), 216)
        choices = laws.orders({"ranking": rows}, 6)
        self.assertEqual(choices["local"], [])
        self.assertEqual(choices["model"], [row["key"] for row in rows[:6]])
        self.assertEqual(choices["structure"][0], "sacoasbc")
        for corrupt in (rows[:-1], [rows[1], *rows[1:]], rows[::-1],
                        [dict(rows[0], right="mislabelled"), *rows[1:]],
                        [dict(rows[0], logp=float("nan")), *rows[1:]]):
            with self.assertRaises(ValueError):
                laws.orders({"ranking": corrupt}, 6)

    def test_prefix_trees(self):
        self.assertEqual(laws.tree([1, 0, 0]), bytes([2, 2, 0, 0, 2, 0, 2, 0, 0]))
        payload, expected = laws.example(2)
        self.assertEqual(payload, laws.tree([2, 1]) + laws.tree([0, 1]) + laws.tree([3]))
        self.assertEqual(expected, laws.tree([2, 1, 0, 2, 1, 1, 2, 1, 0, 0, 3]))
        payload2, reversed_output = laws.example(2, "reverse")
        self.assertEqual(payload2, payload)
        self.assertEqual(reversed_output, laws.tree([1, 2, 1, 1, 2, 0, 1, 2, 3]))
        rows, doubled = laws.example(2, "duplicate")
        self.assertEqual(rows, b"\x02" + laws.tree([0, 1]) + b"\x02" + laws.tree([1, 2]) +
                         b"\0" + laws.tree([0, 1]) + laws.tree([3]))
        self.assertEqual(doubled, laws.tree([1, 1, 2, 2, 0, 0, 3]))

    def test_mixed_order_uses_the_same_budget(self):
        controls = laws.orders(None, 6, mixed=True)
        self.assertNotIn("model", controls)
        self.assertEqual(controls["mixed_structure"][:2], ["sacsasbc", "sacoasbc"])
        for n in (1, 6, 20, 216):
            keys = laws.orders(None, n, mixed=True)["mixed_structure"]
            self.assertEqual(len(set(keys)), n)
        self.assertNotEqual(rank.prompt("frames"), rank.prompt("reverse"))
        for n in (0, 217):
            with self.assertRaises(ValueError):
                laws.orders(None, n)

    def test_beam(self):
        def rank(prefixes):
            return [{c: -1.0 for c in propose.choices(p)} for p in prefixes]

        for n in range(1, 6):
            prompt = f"Suggest {n} distinct policies, one per line. Exclude *O/X.\n"
            result = propose.generate(prompt, rank, 12)
            self.assertEqual(len(set(result)), n)
            self.assertNotIn("*O/X", result)
            for policy in result:
                self.assertRegex(policy, r"^\*[BOIEAL]+/[RXM]+$")
                self.assertEqual(len(policy), len(set(policy)))
        self.assertEqual(propose.request("Suggest one search policy for ..."), (1, ""))
        with self.assertRaises(ValueError):
            propose.generate(prompt, rank, n)
        with self.assertRaises(ValueError):
            propose.request("unrecognized")

    def test_prefix(self):
        self.assertEqual(propose.choices("*"), "BOIEAL")
        self.assertEqual(propose.choices("*BOI"), "EAL/")
        self.assertEqual(propose.choices("*BOIEAL/"), "RXM")
        self.assertEqual(propose.choices("*B/RXM"), "\n")

    def test_gpu_bench_prompts_and_quality_metrics(self):
        prompts = bench_gpu.make_policy_prompts(8)
        self.assertEqual(len(prompts), 8)
        for p in prompts:
            slots, excl = propose.request(p)
            self.assertEqual(slots, 3)
            self.assertTrue(excl.startswith("*"))
        all_keys = [k for k, _, _ in rank.candidates()]
        struct_order = sorted(all_keys, key=laws.structural)
        mixed_struct = laws.interleave(struct_order)
        q_struct = bench_gpu.eval_ordering_quality(
            "structural", {c: struct_order for c in bench_gpu.GROUND_TRUTH}
        )
        self.assertEqual(q_struct["ranks"], {"frames": 1, "reverse": 106, "duplicate": 15})
        self.assertEqual(q_struct["hit_at_6"], 1)
        q_mixed = bench_gpu.eval_ordering_quality(
            "mixed_structural", {c: mixed_struct for c in bench_gpu.GROUND_TRUTH}
        )
        self.assertEqual(q_mixed["hit_at_6"], 3)
        self.assertTrue(hasattr(embed_rank, "mean_pool_normalize"))


class Receipts(unittest.TestCase):
    def put(self, kind, text):
        data = text.encode()
        key = hashlib.sha256(kind.encode() + b":" + data).hexdigest()
        (self.directory / key).write_bytes(data)
        return key

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.directory = Path(tmp.name)
        self.ids = [str(i) * 64 for i in range(1, 6)]
        a, b, c, d, _ = self.ids
        desc = "parent=- policy=*B/X reason="
        self.rows = [desc, "prior=-", f"training p_err={a}", f"validation raw_len={b}",
                     f"heldout Nat.dist={c} Nat.dbl={d}", "response=local", "selected *B/X"]
        self.detail = self.put("measurements", "\n".join(self.rows) + "\n")
        self.key = self.put("experiment", f"promoted reason= measurements={self.detail}\n{desc}\n{self.detail}\n")
        active = self.put("policy", f"-\n*B/X\n{self.key}\n")
        (self.directory / "active").write_text(active)

    def test_single_cohort(self):
        self.assertEqual(run.receipt(self.directory, self.key)[2]["training"]["p_err"], self.ids[0])
        with self.assertRaises(ValueError):
            run.inputs(self.rows + [self.rows[2]])
        self.rows[3] = f"validation raw_len={self.ids[0]}"
        with self.assertRaises(ValueError):
            run.inputs(self.rows)
        (self.directory / self.detail).write_text("altered")
        with self.assertRaises(ValueError):
            run.receipt(self.directory, self.key)

    def test_stable_policy_ranking(self):
        request = self.put("request", "request")
        source = self.put("response", request + "\n*BO/X\n*E/X\n*B/X\n")
        run.verify_response(self.directory, source, ["*E/X", "*B/X", "*BO/X"])
        for policies in (["*B/X", "*E/X", "*BO/X"], ["*E/X", "*B/X"], ["*E/X", "*B/X", "*O/X"]):
            with self.assertRaisesRegex(ValueError, "evaluated policies"):
                run.verify_response(self.directory, source, policies)

    def race(self, program, repeat=1):
        self.body = self.put("body", "code")
        self.table = self.put("constants", "table")
        view = self.put("view", f"{program}\n2\nBX\n{self.body}\n{self.table}\n")
        out = f"solved raw_nat_add policy=*B/X choices=BX view={view} body={self.body} search_ns=41\n"
        with patch.object(run, "run", return_value=(out * repeat, 43)):
            return run.apply(None, self.directory, run.RACE[:1])

    def test_disjoint_race(self):
        for key in self.ids[:4]:
            with self.assertRaisesRegex(ValueError, "reused race"):
                self.race(key)
        with self.assertRaisesRegex(ValueError, "reused race"):
            self.race(self.ids[-1], repeat=2)
        targets = self.race(self.ids[-1])["targets"]
        self.assertEqual(targets["raw_nat_add"]["constants"], self.table)
        self.assertEqual(targets["raw_nat_add"]["search_ns"], 41)

    def test_body_and_constants(self):
        self.race(self.ids[-1])
        for kind, key in (("body", self.body), ("constants", self.table)):
            with self.subTest(kind=kind):
                (self.directory / key).write_bytes(b"changed")
                with self.assertRaisesRegex(ValueError, re.escape(kind)):
                    run.read_object(self.directory, kind, key)

    def test_heldout_ledger_is_immutable(self):
        pointer = self.directory / "equations"
        pointer.write_text(self.ids[0])

        def change_ledger(*args):
            pointer.write_text(self.ids[1])
            return f"program={self.ids[2]} state={self.ids[1]}", 1

        with patch.object(laws, "run", side_effect=change_ledger):
            with self.assertRaisesRegex(ValueError, "ledger"):
                laws.apply(SimpleNamespace(case="frames"), self.directory, 1)


def _tensor_shape(x):
    if isinstance(x, list):
        return (len(x),) + (_tensor_shape(x[0]) if x else ())
    return ()


def _map_leaves(x, fn):
    return [_map_leaves(e, fn) for e in x] if isinstance(x, list) else fn(x)


def _binop_broadcast(a, b, fn):
    if isinstance(a, list) and isinstance(b, list):
        if len(a) == 1 and len(b) > 1:
            return [_binop_broadcast(a[0], eb, fn) for eb in b]
        if len(b) == 1 and len(a) > 1:
            return [_binop_broadcast(ea, b[0], fn) for ea in a]
        assert len(a) == len(b), f"shape mismatch {len(a)} vs {len(b)}"
        return [_binop_broadcast(ea, eb, fn) for ea, eb in zip(a, b)]
    if isinstance(a, list):
        return [_binop_broadcast(ea, b, fn) for ea in a]
    if isinstance(b, list):
        return [_binop_broadcast(a, eb, fn) for eb in b]
    return fn(a, b)


def _make_mini_torch():
    class MiniTensor:
        def __init__(self, data, dtype="float32"):
            self.data = data
            self.dtype = dtype

        @property
        def shape(self):
            return _tensor_shape(self.data)

        def tolist(self):
            return _map_leaves(self.data, lambda v: v)

        def float(self):
            return MiniTensor(_map_leaves(self.data, float), "float32")

        def to(self, dtype):
            if dtype == "float32":
                return self.float()
            if dtype == "long":
                return MiniTensor(_map_leaves(self.data, int), "long")
            if dtype == "bool":
                return MiniTensor(_map_leaves(self.data, bool), "bool")
            return MiniTensor(self.tolist(), dtype)

        def contiguous(self):
            return self

        def unsqueeze(self, dim):
            nd = len(self.shape)
            if dim < 0:
                dim += nd + 1
            def go(x, d):
                if d == 0:
                    return [x]
                return [go(e, d - 1) for e in x]
            return MiniTensor(go(self.data, dim), self.dtype)

        def transpose(self, d0, d1):
            assert len(self.shape) == 3 and {d0, d1} == {1, 2}
            return MiniTensor(
                [[[row[s][v] for s in range(len(row))] for v in range(len(row[0]))] for row in self.data],
                self.dtype,
            )

        def expand(self, *sizes):
            cur = self.data
            def go(x, szs):
                if not szs:
                    return x
                target = szs[0]
                if target == -1 or target == len(x):
                    return [go(e, szs[1:]) for e in x]
                assert len(x) == 1
                sub = go(x[0], szs[1:])
                return [_map_leaves(sub, lambda v: v) for _ in range(target)]
            return MiniTensor(go(cur, sizes), self.dtype)

        def index_select(self, dim, index):
            idxs = index.tolist() if isinstance(index, MiniTensor) else list(index)
            nd = len(self.shape)
            if dim < 0:
                dim += nd
            if dim == 0:
                return MiniTensor([_map_leaves(self.data[i], lambda v: v) for i in idxs], self.dtype)
            assert dim == nd - 1 and nd == 2
            return MiniTensor([[row[i] for i in idxs] for row in self.data], self.dtype)

        def cumsum(self, dim=1):
            assert dim == 1 and len(self.shape) == 2
            out = []
            for row in self.data:
                acc = 0
                r = []
                for v in row:
                    acc += v
                    r.append(acc)
                out.append(r)
            return MiniTensor(out, self.dtype)

        def clamp_min(self, lo):
            return MiniTensor(_map_leaves(self.data, lambda v: lo if v < lo else v), self.dtype)

        def clamp(self, min=None):
            return self.clamp_min(min) if min is not None else self

        def masked_fill(self, mask, value):
            mdata = mask.data if isinstance(mask, MiniTensor) else mask
            return MiniTensor(_binop_broadcast(self.data, mdata, lambda a, m: value if m else a), self.dtype)

        def log_softmax(self, dim=-1):
            assert dim == -1 and len(self.shape) == 2
            out = []
            for row in self.data:
                mx = max(row)
                lse = mx + math.log(sum(math.exp(v - mx) for v in row))
                out.append([v - lse for v in row])
            return MiniTensor(out, "float32")

        def sum(self, dim=1):
            assert dim == 1
            if len(self.shape) == 2:
                return MiniTensor([sum(row) for row in self.data], self.dtype)
            assert len(self.shape) == 3
            return MiniTensor(
                [[sum(row[s][d] for s in range(len(row))) for d in range(len(row[0]))] for row in self.data],
                self.dtype,
            )

        def __getitem__(self, key):
            if not isinstance(key, tuple):
                key = (key,)
            def sel(x, ks):
                if not ks:
                    return x
                k = ks[0]
                if isinstance(k, slice):
                    return [sel(e, ks[1:]) for e in x[k]]
                if isinstance(k, list):
                    return [sel(x[i], ks[1:]) for i in k]
                return sel(x[k], ks[1:])
            return MiniTensor(sel(self.data, key), self.dtype)

        def __neg__(self):
            return MiniTensor(_map_leaves(self.data, lambda v: -v), self.dtype)

        def __invert__(self):
            return MiniTensor(_map_leaves(self.data, lambda v: not v), "bool")

        def __add__(self, other):
            o = other.data if isinstance(other, MiniTensor) else other
            return MiniTensor(_binop_broadcast(self.data, o, lambda a, b: a + b), self.dtype)

        def __sub__(self, other):
            o = other.data if isinstance(other, MiniTensor) else other
            return MiniTensor(_binop_broadcast(self.data, o, lambda a, b: a - b), self.dtype)

        def __mul__(self, other):
            o = other.data if isinstance(other, MiniTensor) else other
            return MiniTensor(_binop_broadcast(self.data, o, lambda a, b: a * b), self.dtype)

        def __truediv__(self, other):
            o = other.data if isinstance(other, MiniTensor) else other
            return MiniTensor(_binop_broadcast(self.data, o, lambda a, b: a / b), "float32")

        def __ge__(self, other):
            o = other.data if isinstance(other, MiniTensor) else other
            return MiniTensor(_binop_broadcast(self.data, o, lambda a, b: a >= b), "bool")

        def __lt__(self, other):
            o = other.data if isinstance(other, MiniTensor) else other
            return MiniTensor(_binop_broadcast(self.data, o, lambda a, b: a < b), "bool")

        def __and__(self, other):
            o = other.data if isinstance(other, MiniTensor) else other
            return MiniTensor(_binop_broadcast(self.data, o, lambda a, b: bool(a) and bool(b)), "bool")

    class _InferenceMode:
        def __call__(self, fn):
            return fn

        def __enter__(self):
            return self

        def __exit__(self, *_exc):
            return False

    def cross_entropy(logits_bvs, targets_bs, reduction="none"):
        assert reduction == "none"
        out = []
        for b, tgt_row in enumerate(targets_bs.data):
            row_nll = []
            for s, tgt in enumerate(tgt_row):
                col = [logits_bvs.data[b][v][s] for v in range(len(logits_bvs.data[b]))]
                mx = max(col)
                lse = mx + math.log(sum(math.exp(v - mx) for v in col))
                row_nll.append(lse - col[tgt])
            out.append(row_nll)
        return MiniTensor(out, "float32")

    def normalize(x_bd, p=2, dim=-1):
        assert p == 2 and dim == -1
        out = []
        for row in x_bd.data:
            norm = max(math.sqrt(sum(v * v for v in row)), 1e-12)
            out.append([v / norm for v in row])
        return MiniTensor(out, "float32")

    def cat(tensors, dim=0):
        nd = len(tensors[0].shape)
        if dim < 0:
            dim += nd
        if dim == 0:
            res = []
            for t in tensors:
                res.extend(t.tolist())
            return MiniTensor(res, tensors[0].dtype)
        if dim == 1:
            return MiniTensor([a + b for a, b in zip(tensors[0].tolist(), tensors[1].tolist())], tensors[0].dtype)
        if dim == 2 and nd == 4:
            out = []
            for b in range(tensors[0].shape[0]):
                heads = []
                for h in range(tensors[0].shape[1]):
                    seq = []
                    for t in tensors:
                        seq.extend(t.data[b][h])
                    heads.append(seq)
                out.append(heads)
            return MiniTensor(out, tensors[0].dtype)
        raise NotImplementedError(f"cat dim={dim} nd={nd}")

    torch_mod = types.ModuleType("torch")
    nn_mod = types.ModuleType("torch.nn")
    f_mod = types.ModuleType("torch.nn.functional")
    f_mod.cross_entropy = cross_entropy
    f_mod.normalize = normalize
    nn_mod.functional = f_mod
    torch_mod.nn = nn_mod
    torch_mod.long = "long"
    torch_mod.bool = "bool"
    torch_mod.float32 = "float32"
    torch_mod.float16 = "float16"
    torch_mod.inf = float("inf")
    torch_mod.cuda = SimpleNamespace(is_available=lambda: False)
    torch_mod.inference_mode = _InferenceMode
    torch_mod.tensor = lambda data, device=None, dtype=None: MiniTensor(data, dtype or "float32")
    torch_mod.arange = lambda start, end=None, device=None: MiniTensor(
        list(range(start)) if end is None else list(range(start, end)), "long"
    )
    torch_mod.ones = lambda shape, device=None, dtype="float32": MiniTensor(
        [[1] * shape[1] for _ in range(shape[0])], dtype
    )
    torch_mod.cat = cat

    class MiniDynamicCache:
        def __init__(self):
            self.layers = []

        def update(self, k, v, layer_idx):
            while len(self.layers) <= layer_idx:
                self.layers.append(None)
            if self.layers[layer_idx] is None:
                self.layers[layer_idx] = SimpleNamespace(keys=k, values=v)
            else:
                prev = self.layers[layer_idx]
                self.layers[layer_idx] = SimpleNamespace(
                    keys=cat([prev.keys, k], dim=2),
                    values=cat([prev.values, v], dim=2),
                )
            return self.layers[layer_idx].keys, self.layers[layer_idx].values

        def batch_select_indices(self, idx):
            for layer in self.layers:
                layer.keys = layer.keys.index_select(0, idx)
                layer.values = layer.values.index_select(0, idx)

    tf_mod = types.ModuleType("transformers")
    tf_mod.DynamicCache = MiniDynamicCache
    return torch_mod, nn_mod, f_mod, tf_mod, MiniDynamicCache


@contextmanager
def _torch_env():
    """Use real torch/transformers when available; otherwise inject the pure-Python shim."""
    try:
        import torch as real_torch
        from transformers import DynamicCache as real_cache
        yield real_torch, real_cache
    except ImportError:
        t_mod, nn_mod, f_mod, tf_mod, mini_cache = _make_mini_torch()
        with patch.dict(sys.modules, {
            "torch": t_mod,
            "torch.nn": nn_mod,
            "torch.nn.functional": f_mod,
            "transformers": tf_mod,
        }):
            yield t_mod, mini_cache


class _FakeAsciiTokenizer:
    pad_token_id = 0

    def apply_chat_template(self, messages, tokenize=False, enable_thinking=False, add_generation_prompt=True):
        return messages[0]["content"] + "\n"

    def encode(self, text, add_special_tokens=False):
        return [ord(ch) for ch in text]


class _FakeCausalLM:
    """Position- and history-sensitive causal LM that asserts KV-cache mask/position invariants."""

    VOCAB = 128

    def __init__(self, torch_mod, cache_cls):
        self.torch = torch_mod
        self.cache_cls = cache_cls

    @classmethod
    def _row_logits(cls, real_tokens: list[int], pos: int) -> list[float]:
        h = 17
        for idx, tok in enumerate(real_tokens):
            h = (h * 31 + (tok + 1) * (idx + 3)) % 997
        return [
            math.sin((h + 1) * 0.13 + (v + 1) * 0.37) + 0.5 * math.cos((pos + 1) * 0.29 - (v + 1) * 0.19)
            for v in range(cls.VOCAB)
        ]

    def __call__(
        self,
        input_ids,
        attention_mask=None,
        position_ids=None,
        past_key_values=None,
        cache_position=None,
        use_cache=False,
        logits_to_keep=None,
    ):
        ids_rows = input_ids.tolist()
        bsz = len(ids_rows)
        cur_len = len(ids_rows[0])

        past_toks = [[] for _ in range(bsz)]
        past_masks = [[] for _ in range(bsz)]
        past_len = 0
        if past_key_values is not None:
            layer0 = past_key_values.layers[0]
            k_list = layer0.keys.tolist()
            assert len(k_list) == bsz, f"cache batch mismatch {len(k_list)} vs {bsz}"
            past_len = len(k_list[0][0])
            for b in range(bsz):
                past_toks[b] = [int(round(pair[0])) for pair in k_list[b][0]]
                past_masks[b] = [int(round(pair[1])) for pair in k_list[b][0]]

        if cache_position is not None:
            got_cpos = cache_position.tolist()
            want_cpos = list(range(past_len, past_len + cur_len))
            assert got_cpos == want_cpos, f"cache_position mismatch: {got_cpos} != {want_cpos}"

        if attention_mask is not None:
            am_rows = attention_mask.tolist()
            assert len(am_rows) == bsz and len(am_rows[0]) == past_len + cur_len
            for b in range(bsz):
                if past_len > 0:
                    assert am_rows[b][:past_len] == past_masks[b], "attention_mask past prefix mismatch"
                    assert all(v == 1 for v in am_rows[b][past_len:]), "decode step must have attention_mask=1"
                else:
                    # Verify left-padding only (no 0 after a 1).
                    seen_one = False
                    for v in am_rows[b]:
                        if v == 1:
                            seen_one = True
                        elif seen_one:
                            raise AssertionError("non-left padding detected in attention_mask")
            cur_masks = [row[past_len:] for row in am_rows]
        else:
            cur_masks = [[1] * cur_len for _ in range(bsz)]

        pos_rows = position_ids.tolist() if position_ids is not None else None
        logits_all = []
        for b in range(bsz):
            real_hist = [tok for tok, m in zip(past_toks[b], past_masks[b]) if m == 1]
            row_out = []
            for j in range(cur_len):
                if cur_masks[b][j] == 1:
                    real_hist.append(ids_rows[b][j])
                    pos = len(real_hist) - 1
                    if pos_rows is not None:
                        assert pos_rows[b][j] == pos, f"position_ids[{b},{j}]={pos_rows[b][j]} != {pos}"
                    row_out.append(self._row_logits(real_hist, pos))
                else:
                    if pos_rows is not None:
                        assert pos_rows[b][j] == 0, f"pad position_id should be 0, got {pos_rows[b][j]}"
                    row_out.append([0.0] * self.VOCAB)
            if logits_to_keep is not None:
                row_out = row_out[-logits_to_keep:]
            logits_all.append(row_out)

        out_cache = None
        if use_cache:
            cache = past_key_values if past_key_values is not None else self.cache_cls()
            kv_step = [
                [[[float(ids_rows[b][j]), float(cur_masks[b][j])] for j in range(cur_len)]]
                for b in range(bsz)
            ]
            kt = self.torch.tensor(kv_step, dtype=self.torch.float32)
            vt = self.torch.tensor(kv_step, dtype=self.torch.float32)
            cache.update(kt, vt, 0)
            out_cache = cache

        return SimpleNamespace(
            logits=self.torch.tensor(logits_all, dtype=self.torch.float32),
            past_key_values=out_cache,
        )


class KVCacheOfflineTests(unittest.TestCase):
    def test_propose_multiprompt_left_padded_kv_cache_matches_uncached(self):
        with _torch_env() as (t_mod, cache_cls):
            tok = _FakeAsciiTokenizer()
            model = _FakeCausalLM(t_mod, cache_cls)
            prompts = bench_gpu.make_policy_prompts(4)
            # Confirm prompts genuinely have unequal lengths so left-padding is exercised.
            lengths = [len(propose.encode_prompt(tok, p)) for p in prompts]
            self.assertGreater(len(set(lengths)), 1)

            expected = [
                propose.generate(p, propose.ranker_loaded(tok, model, "cpu", p), width=6)
                for p in prompts
            ]
            actual = propose.generate_batch_cached(prompts, tok, model, "cpu", width=6)
            self.assertEqual(actual, expected)

    def test_rank_kv_cache_matches_uncached_across_batch_sizes(self):
        with _torch_env() as (t_mod, cache_cls):
            tok = _FakeAsciiTokenizer()
            model = _FakeCausalLM(t_mod, cache_cls)
            subset = list(rank.candidates())[:8] + list(rank.candidates())[108:116]
            with patch.object(rank, "candidates", return_value=subset):
                base_ranking, _ = rank.score_candidates_loaded(tok, model, "cpu", batch=5, case="frames", kv_cache=False)
                kv_ranking, _ = rank.score_candidates_loaded(tok, model, "cpu", batch=3, case="frames", kv_cache=True)
            base_map = {k: sc for sc, (k, _, _) in base_ranking}
            kv_map = {k: sc for sc, (k, _, _) in kv_ranking}
            self.assertEqual(set(base_map), set(kv_map))
            for k in base_map:
                self.assertAlmostEqual(base_map[k], kv_map[k], places=5)
            self.assertEqual([k for _, (k, _, _) in kv_ranking], [k for _, (k, _, _) in base_ranking])

    def test_embed_mean_pool_normalize_mask_and_fp16(self):
        with _torch_env() as (t_mod, _):
            hs = t_mod.tensor(
                [[[1.0, 3.0], [3.0, 1.0], [99.0, -99.0]], [[0.0, 0.0], [0.0, 0.0], [0.0, 0.0]]],
                dtype=t_mod.float16,
            )
            mask = t_mod.tensor([[1, 1, 0], [0, 0, 0]], dtype=t_mod.long)
            out = embed_rank.mean_pool_normalize(hs, mask).tolist()
            # Row 0: mean of [1,3] and [3,1] is [2,2] -> L2 normalized [1/sqrt(2), 1/sqrt(2)], ignoring pad [99,-99].
            inv_sqrt2 = 1.0 / math.sqrt(2.0)
            self.assertAlmostEqual(out[0][0], inv_sqrt2, places=5)
            self.assertAlmostEqual(out[0][1], inv_sqrt2, places=5)
            # Row 1: all-masked must stay finite (no NaN/Inf even from fp16 input).
            self.assertTrue(all(math.isfinite(v) for v in out[1]))
            self.assertAlmostEqual(out[1][0], 0.0, places=5)
            self.assertAlmostEqual(out[1][1], 0.0, places=5)


if __name__ == "__main__":
    unittest.main()
