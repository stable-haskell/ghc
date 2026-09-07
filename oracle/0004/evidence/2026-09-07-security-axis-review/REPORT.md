<!-- SPDX-License-Identifier: Apache-2.0 -->
# Security-axis adversarial review — AC10

Independent read-only review dispatched against `0a7f68a6`; the tree moved to
`36f80791` during the run and the reviewer re-verified every finding against
the current tree rather than reporting against a stale one. 21 mutations,
each applied to a scratch copy with the edit asserted present before the run
and the file restored and byte-compared after.

**Reviewer:** Opus 5, read-only against the main checkout, mutating only a
scratch copy. The supervising goal routes goal-completion and
"expensive to be wrong" reviews to Fable 5.1; this was dispatched to Opus 5
as a slice review of AC10's security axis. Recorded per the rule that a
non-Fable reviewer must be named in the evidence, not silently substituted.

**AC10 VERDICT: NOT MET. 3 HIGH, 7 MEDIUM, 2 LOW, 3 BOUND.**

## The reviewer's own error, disclosed and corrected

Its first mutation was applied by hand and not restored, so an entire round
ran with `Loader.check`'s verifier already removed. The reviewer detected
this by byte-comparing the scratch tree against the checkout, declared it,
and re-ran every SURVIVED result from that round on a verified-clean tree.
KILLED results stand regardless, since a contaminated tree cannot manufacture
a kill.

This is recorded because it is the correct handling. A result from a
contaminated control is not a result, and the failure mode it guards against
— a mutation that silently did not apply, or did not un-apply — has produced
false readings in this project four times.

## HIGH

**H1 — the F7 credential control cannot fail.** `test_sandbox.py:228-242`.
The canary is planted into `open_env = os.environ.copy()`, while
`_child_env()` filters `os.environ`. The filter is never exercised on the
thing it exists to drop. `assertNotIn` is true for any filter including the
identity; `assertLess(child_n, open_n)` is 170 < 171 with no filter at all;
`assertLess(child_n, 172)` is a magic number above the ambient size.
Replacing `_child_env`'s body with `return dict(os.environ)` — the allowlist
deleted outright — leaves the suite 160/160 green.

The mechanism is correct. The governor measured it independently the same
day: with the names genuinely in `os.environ`, the child receives 10 and the
canaries reach nothing. Both facts hold at once — the code works and nothing
tests it — and the second is what makes a future edit to `_CHILD_ALLOW`
silently dangerous.

**H2 — `Case.bound` is honoured on one path and discarded on the other.**
`lower.py:256-264` aliases the case binder on the strict-sequencing path;
`:266-288`, the branching path, never reads `expr.bound`. A binder that
shadows an existing slot yields the old value: `i=3, n=4` returns 3 where STG
scoping says 7. No refusal, wrong answer. The shape is in the corpus —
`C5Unar-stg.txt:22` is a branching case with an `of` binder — and both
fixtures drop the binder. No test anywhere passes `bound=` to a case with
more than one alt.

**H3 — a fall-through CASE at a shard boundary loses the chain silently.**
`plan.py:191-195`. `_terminates` treats every `OpCase` as terminating; the op
*kind* stands in for a property of the alternatives. A 163-op block, a
fall-through case, then 40 ops: unsplit gives 204, split gives two shards
both with `continue_to=None`, `check_plan` accepts, and the emitted class
runs rc=0 printing nothing. `check_plan` — the documented refusal instrument
for plans — never inspects continuations at all.

The reviewer explicitly retracted a sub-claim here: it hypothesised that a
one-token change at `lower.py:285` would let `lower()` produce such a case,
tested it, and found it does not, because the recursion always appends an
`OpReturn`. So the shape is hand-built-IR-reachable only, and the reviewer
said plainly that a governor taking a narrower reading should regrade it
MEDIUM. Graded HIGH and fixed: `plan_block` is the shipped artifact, `Block`
is its declared input type, and every split test hand-builds `Block`s.

## MEDIUM — recorded, not all fixed in this goal

M1 the verification arms of `Loader.check` and `Emit.main` have no control
that distinguishes them (the plant puts its bad `ireturn` in `<clinit>`, so
the clinit gate catches it when the verifier is removed; HotSpot backstops
execution, so the loss is AC3's typed `Unverified` rather than unverified
code running). M2 `Admitted` is a forgeable public token whose docstring
claims otherwise. M3 the export check consults `export` records and never
`status`, so `C7Reject.inspect` lowers despite a REFUSE status — harm blocked
today by the independent form denial in `lower()`. M4 the Python/Java block
encoding is unescaped, so a newline in an alt tag injects a whole extra
method. M5 nothing validates that a `continue` target is a member that is
actually emitted. M6 `Loader` is a per-class door, not a classloader door —
it overrides neither `findClass` nor `loadClass`, so anything a checked class
references is resolved by the parent loader unchecked; latent today because
the emitter only references `Bank`/`I`/`D`. M7 `lower()` admits dotless
`Double#` literals like `1e5##` that the emitter cannot emit, because
`indexOf('.') >= 0` is a substring test standing in for "is a double".

## Positive evidence: eleven mutations that KILLED

The loader `<clinit>` gate; the F5 export binding check; F8's literal shapes;
F1's full 64-bit case compare; F2's parallel move; the `copySlot` object
lane; the slots-not-`Arity` trap; the foreign-form refusal; `_max_slot` (35
failures); the stack-map arm; and `check_plan`'s join-locality check. These
instruments are real.

Also confirmed by reading or measurement: the `IDENTITY` and `DIGEST` regexes
close path traversal everywhere a bundle-derived name reaches a class name,
method name or filesystem path; `escape_occ`/`unescape_occ` are injective and
`$s` is an unambiguous delimiter; `Loader.check` verifies and defines the
same byte array, so there is no TOCTOU; and `test_sandbox.py` fails loud off
macOS rather than skipping — no `skip`, `skipIf`, `skipUnless` or platform
guard exists anywhere under `backend/tests/`.

## Not covered

The JSTG validator internals beyond reading; the Goal 0003 adapter; `make
check` beyond `backend-tests`; independent re-measurement of the N=20
determinism and soak bounds; fuzzing `Emit.parseAll` with malformed
classfiles; any non-macOS platform; and the new `estimate_pool` code, which
was read but not mutation-tested. The reviewer deliberately read no
`oracle/` evidence, so this review is independent of this directory.

Every SURVIVED/KILLED result is one deterministic run of a deterministic
suite — a single observation, not a sampled rate.
