<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 step 8 — backend/verifier/security review

Fresh reviewer, no authorship, working tree from a clone at `8582f07f`.
Baseline 134 tests OK. Severity is the 0004 freeze's, applied literally.

**Verdict: AC10 NOT MET. Nine HIGHs. Goal 0004 does not complete.**

| AC | verdict |
|---|---|
| 1 | **NOT MET at the artifact** — F5 |
| 2 | PARTIAL — F3 |
| 3 | MET |
| 4 | PARTIAL — F6, F9 |
| 5 | MET at the manifest, vacuous in bytecode |
| 6 | MET at the artifact |
| 7 | MET |
| 8 | MET at the artifact |
| 9 | **NOT MET as worded** — F7 |
| 10 | **NOT MET** — F1–F9 |

## The two that decide it, verified by me against source

**F1 — `CASE` truncates a 64-bit `Int#`. A silent wrong answer.**

`Emit.java:619-620` emits `getLong` then **`l2i`** before `lookupswitch`:

```
pickSum us0 =  4294967298  ->  values=0   expected=99
isZero  n   =  4294967296  ->  values=1   expected=0
```

`case n of 0# ->` is the corpus's own shape. Execution tests use scrutinees
≤ 99, so every one passes. **This is a miscompile, not a refusal** — the worst
class the freeze contemplates, because nothing downstream can detect it.

**F4 — the kernel cannot lower its own golden corpus.**

`C1Prim.addPrim`, in `patches/ghc/corpus/observed/C1Prim-stg.txt:23-31`, is a
chain of `case <app> of`:

```
case +# [i n] of addPrim_sat { __DEFAULT ->
case int2Double# [addPrim_sat] of addPrim_sat { __DEFAULT -> … }}
```

`ir.Case.scrutinee` is a `str` — a slot name. There is **no strict-sequencing
node**, so `Case(App(...))` raises `Refusal: unknown slot`. Of the golden
bundle's 15 exports, **2 are expressible**.

That is not a bound: it is undeclared in ABI §5, in `ir.py`, in `lower.py`, and
in freeze §6. And it explains AC4's shape — no oversized input can reach the
planner through `lower()`, so every adversarial fixture is a hand-built `Block`.

## The rest

* **F2** — a self-jump that permutes parameters clobbers: `k(1,0)` gives 0, not
  1. Sequential copies where a parallel move is required. Every corpus join has
  one parameter, which is why no test sees it.
* **F3** — emitted bytes depend on **block presentation order**, which the
  naming doc §1 forbids by name. `test_determinism` fixes the order, so N=20
  cannot observe it.
* **F5** — `lower_bundle` admits the *text*, then lowers whatever `Binding` it
  is handed: `lower_bundle(GOLDEN, Binding("Ghost.f"))` succeeds. The bundle
  carries `export` identities and they are not checked. AC1's gate is not the
  bypass I closed; it is the entry itself.
* **F6** — `plan.py`'s "conservative upper bound" is false for `OpJump`:
  estimate 7224 ≤ 8000 while emitted code is **8408**. My own upper-bound test
  used one `+#` block with slots 0–2.
* **F7** — AC9's "credential-stripped env" pops three named keys; 172 variables
  pass through, including a planted `AWS_SECRET_ACCESS_KEY`.
* **F8** — `2.0##` and `0.0##`, both in `C6Xmod-stg.txt`, are refused; `1.5#` is
  accepted and emitted as a double, but in GHC `1.5#` is `Float#`.
* **F9** — lowering recurses per nesting level; depth 1500 gives `RecursionError`,
  not a `Refusal`.

## What held, from real attempts

Hostile identities cannot collide or escape their package. There is **one door
to `defineClass`** and no `Lookup.defineClass`, hidden class, `URLClassLoader`
or `Unsafe` anywhere under `backend/`. The determinism instrument discriminates
(the re-planted `nanoTime` mutation failed it). AC7 holds under
`env -i PATH=/var/empty JAVA=/nonexistent`. AC8 holds under a stronger soak
than the shipped one.

## Judgement

Steps 1–7 built a kernel that passes 134 tests and **miscompiles its own
corpus**. The tests are not weak in the ways review 1030 found — those were
repaired — they are weak in a new way: **every fixture is small enough, flat
enough, and single-parameter enough to miss F1, F2, F3 and F4 simultaneously.**

The corpus was available the whole time. Nothing lowered it.
