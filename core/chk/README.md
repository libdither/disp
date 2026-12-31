# Independent certificate checkers

Two small C11 programs re-check proofs made for [`core/min_kernel.disp`](../min_kernel.disp) without running any Disp
tool. They need only a C compiler and libc.

| Program | How it checks | Lines |
| --- | --- | --- |
| [`ref_eval.c`](ref_eval.c) | Runs the kernel's own `check_cert` tree with the five Tree Calculus rules. The tree must match `rootSha256` in [`min_kernel.lock.json`](../min_kernel.lock.json). | ~70 |
| [`disp_chk.c`](disp_chk.c) | Applies the 17 proof rules, written directly in C. It never runs `check_cert`. | ~950 |

Both include [`tree.h`](tree.h) (~190 lines): the file reader, the tree store and SHA-256.

## Usage

```shell
cc -std=c11 -O2 -o /tmp/ref_eval core/chk/ref_eval.c
cc -std=c11 -O2 -o /tmp/disp_chk core/chk/disp_chk.c
python core/chk/export_certs.py core/chk/corpus.disp accept_nat_add reject_empty -o /tmp/certs
/tmp/ref_eval /tmp/certs/kernel.dcert core/min_kernel.lock.json /tmp/certs/accept_nat_add.dcert
/tmp/disp_chk /tmp/certs/kernel.dcert core/min_kernel.lock.json /tmp/certs/accept_nat_add.dcert
```

Each certificate gets one line, `ACCEPT|REJECT path type=<sha256> value=<sha256>`. The exit code is 0 if every certificate
was accepted, 1 if one was rejected, 2 for a bad file, lock or command line, and 3 when memory runs out. Anything else,
such as a crash on a very deep proof, is also not an acceptance. A hostile file can make either program run very long, so
give them a time and memory limit.

`export_certs.py MODULE NAME... -o DIR` exports raw definitions of `min_kernel` certificates. Translate a certificate
of the production kernel first with `D_prod` from
[`prod_translator.disp`](../../lib/checkers/prod_translator.disp), as [`corpus.disp`](corpus.disp) does.

## The `.dcert` format, version 1

A file holds one binary tree in which equal subtrees may be shared.

- 8 bytes of magic: `DCERT1\r\n`.
- One little-endian 64-bit word per node, `tag | a << 2 | b << 33`, with 31-bit child indices `a` and `b`. Tag 1 is
  `stem(a)`, where `b` must be 0. Tag 2 is `fork(a, b)`. Other tags are errors.
- Index 1 is the leaf, index 2 is `stem(leaf)`, and word `i` (from 0) defines index `i + 3`. A child index must be at
  least 1 and smaller than the index being defined, so a file cannot contain a cycle.
- The last word is the root. A file with no words or a partial word is an error.

A certificate is the tree `(row, (deps, (type, (value, proof))))`: the allowed rule families, a list of certificates it
relies on, the claim `value : type`, and the proof. `kernel.dcert` holds every definition named in the lock. The checkers
pick out what they need by hash, so nothing else about that file is trusted.

A tree's hash is the lowercase hex SHA-256 of `L` for a leaf, `S:<hash>` for a stem and `F:<hash>:<hash>` for a fork, the
same as in [`export.py`](../export.py).

## What an acceptance means

- **It covers only the printed claim.** The exporter is not trusted and could export a different theorem. Compare the
  `type` and `value` hashes with those of the statement you care about.
- **`ref_eval` trusts** the C compiler, libc, `tree.h`, the lock file, and the soundness of `min_kernel` that the
  [Lean](../lean/) and [Rocq](../rocq/) proofs cover.
- **`disp_chk` trusts** the C compiler, libc, `tree.h`, the lock file and its own rules. It takes 20 type programs such as
  `Pi` and `Universe` from the locked kernel, because certificates mention those exact trees.
- **They are not fully independent of each other.** A bug in `tree.h` could affect both. `disp_chk` shares no code with the
  kernel, but it was written with `min_kernel.disp` open: variable numbering, step budgets and the order in which facts are
  learned have to match for the same proofs to pass. A mistake in the design of those rules would be in both.

## Tests

```shell
python core/chk/test.py            # or: python core/chk/test.py bin/disp-native --jobs 2
```

This takes about two minutes and also runs in CI. It checks that both programs and `min_kernel` under Disp give the same
verdict on [`corpus.disp`](corpus.disp) and on about 450 certificates harvested from
[`kernel.test.disp`](../kernel.test.disp), that both programs agree on 400 distinct random
mutations of valid certificates, and that malformed files are refused. The accepted certificates use all 17 rules.

Known limits:

- Folds over `W` types proved for the production kernel do not carry over, because the type programs they mention are
  different trees in `min_kernel`. The corpus has a native one instead.
- `ref_eval` runs out of memory on the largest certificate tried, `cert_skip_case` in
  [`rule_elim_bench.disp`](../../lib/checkers/rule_elim_bench.disp). `disp_chk` accepts it in under a second. It is not in the
  test suite.
