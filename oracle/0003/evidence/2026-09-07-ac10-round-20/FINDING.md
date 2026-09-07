<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC10 round 20 — NOT SATISFIED, two HIGHs, both repaired

Fresh independent reviewer, no authorship, working tree. Both HIGHs are at the
**observation point of round 19's repairs** — one layer in from where round 19
looked.

## HIGH 1 — "the channel" was one primitive

Amendment 1a claimed *"every path opened for writing is recorded, wherever it
points."* The hook read only the string `mode`:

```python
path, mode = (args + (None, None))[:2]
if isinstance(mode, str) and any(c in mode for c in "wxa+"):
```

Measured directly — the `open` audit event carries write intent in **two**
places, and `os.open` uses the other one:

```
builtin open("…","wb")   mode='w'   flags=16778753   -> seen
os.open(…, O_WRONLY|O_CREAT)  mode=None  flags=16777729  -> MISSED
```

`tempfile.mkstemp` and `Path.touch` both funnel through `os.open`, so all three
were invisible. The reviewer demonstrated `os.write` of the canonical document
to `/tmp` with **220/220 green**, recovering the frozen bundle exactly
(1291 bytes, sha256 `9917dd52…`).

**Repaired:** both the mode and the integer flags are read.

```
os.open + os.write to /tmp  ->  FAILED, "canonicalize": ["/tmp/jstg_side_channel.out"]
clean tree                  ->  OK
```

**Newly declared bound**, because an in-process hook cannot see it: a write by
another process (`subprocess`), or by a C library that does not route through
Python's io (`sqlite3`, `ctypes` on libc `fopen`), raises no `open` event at
all. Round 20 named this as an undeclared gap; it is declared now.

## HIGH 2 — the argv ban was a ban on one spelling

Amendment 1a claimed the invariant was module-wide and *"a helper has nowhere
left to stand."* It banned `ast.Attribute` with `attr == "argv"`, which misses:

* `sys.orig_argv` — a different attribute name
* `getattr(sys, "ar" + "gv")` — no `Attribute` node at all

The reviewer dispatched a hidden `leak` subcommand before argparse with
`getattr(sys, "ori"+"g_argv")`, 220/220 green, emitting the document.

**Repaired:** the ban now covers any attribute whose name *contains* `argv`,
and **any `getattr()` on the `sys` module**, however its name is built.

```
getattr(sys,"ori"+"g_argv") predispatch  ->  FAILED
clean tree                                ->  OK
```

## Attack 3 was correctly graded a BOUND by the reviewer

`exec(compile(src, "<string>", "exec"))` yields a `co_filename` that is not a
file, so the exec arm skips it. The reviewer recorded this as a **BOUND** under
the declared dimension *"any construction not enumerated in the syntactic
scans"* rather than inflating the count — and noted it hides only the codec
body, which HIGH 1 shows is unnecessary anyway. That is the grading rule
working in the direction that costs the reviewer a finding.

## Does this converge? Stated honestly.

Rounds 18, 19, 20 found 5, 2, 2 HIGHs. That is not obviously convergence, and
the shape is consistent: **every repair has a scope, and the next round finds
its edge.** `open` → which primitive. `argv` → which spelling.

What *is* different from rounds 11–18: each round now also **declares** what
the instrument does not reach, so the uncovered set is written down rather than
discovered. Round 20's own contribution to that list — out-of-process writes —
is declared above. A round that finds only already-declared dimensions is a
round that found nothing, and the grading rule makes that outcome reportable
instead of ambiguous.

Whether the next round finds a third layer is a question for the next round,
not an argument to be made here.
