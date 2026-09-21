# W0.9-r2 delta review — `30755b50..5ebee8a5`

- Branch `agent/grok/w0.9-jstg-fe235-r2`, tip `5ebee8a5`, delta parent `30755b50`.
- Worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.9-jstg-fe235-r2`.
- Reviewer prefix **J9D**. Fresh context, read-only: no repository file edited, created,
  moved or deleted; `git status --porcelain` empty at start and end. Probe documents and
  harness classes were written to the session scratchpad only.
- Two commits: `4f26f635` (records the r2 review verbatim), `5ebee8a5` (the repair).
- Builds run: `make jvm` only (javac/jar; no Nix/GHC toolchain build, no `make check`).
  It reported the two jars already up to date at the tip.

## Verdict

**INTEGRATE (batch with W0.3-r3).**

All three must-precede items of `W0.9-R2-REVIEW.md` are closed, and the fourth follow-up
(J9R-4) is closed too:

- **J9R-1 — fixed, VERIFIED-BY-EXECUTION.** `vec:2147483648:int32` and a 20-digit count
  now leave the compiler with exit **3** and `V8.1: vec count out of range: …`; the
  boundary `vec:2147483647:int32` and `vec:4:int32` still exit 0 with the unchanged
  per-binding refusal `argument representation vec is not supported`.
- **J9R-2 — honest, and the co-requisite exists.** The harness stays under
  `tests/jstg_reader/`; `J9R-2-WIRING.md` states plainly that moving it to escape the
  guard is rejected and that this tip must enter the same batch as W0.3-r3. W0.3-r3
  (`4d526350`) carries `jstg-reader-check` (`Makefile:123-125`), lists it in `CHECKS`
  (`Makefile:19`, `:140`) and in the literal `check` prerequisite list (`Makefile:143`),
  and its `test_gate_covers_all_suites.py:180` now *requires* `jstg_reader` to be a
  `check` leaf. **This is the one integration constraint: do not land W0.9-r2 without
  W0.3-r3.**
- **J9R-3 — substantively wired.** All seven spec features now route through
  `Check.needFeature`, which consults the closed `Features.SUPPORTED`; `SUPPORTED` is
  correctly still `Set.of()` (nothing is implemented) and `UNSUPPORTED_CONSTRUCT` is
  asserted total over `KNOWN \ SUPPORTED`. Diagnostic text is unchanged on every path
  (verified by execution, below), so the N03 EXPECT contract is untouched. Residual:
  J9D-1/J9D-2.
- **J9R-4 — fixed.** The agreement check now runs the real `jstg2.validate` over the
  fixtures: `ok agreement (+) reader/validator on 175 fixtures; in-scope negs=18`.

Findings below are all LOW follow-ups; none blocks integration.

## Findings

### J9D-1 — LOW — `needFeature`'s two unsupported arms are identical; `unsupportedDeclared` still cannot change a decision

`jvm/compiler/src/ghcjvm/compiler/Admission.java:249-258` (tip):

```java
    void needFeature(String feature, String why) throws Refusal {
      if (Features.isSupported(feature)) {
        return;
      }
      if (declaredUnsupported.contains(feature) || !doc.requires().contains(feature)) {
        refuse(why);
        return;
      }
      // In requires, not SUPPORTED, yet missing from unsupportedDeclared: table drift.
      refuse(why);
    }
```

The second `if` and the "table drift" fallthrough do the same thing, so the method is
exactly `if (!Features.isSupported(feature)) refuse(why);`. The **decision** is now
genuinely feature-driven (through `SUPPORTED`, which is the substance of J9R-3 and is a
real improvement over the discarded expression), but the `Features.unsupportedDeclared`
*result* that J9R-3 asked to be consumed is still decision-neutral: deleting the
`declaredUnsupported` field changes no behaviour. `Admission.java:123` and the
`Check` javadoc claim more than the code does.

Confidence: **CONFIRMED-BY-READING** (all three arms refuse with the same argument).

Fix: either collapse to the one-line form and say construct routing + `SUPPORTED` is the
FE-3 mechanism, or give the two arms different outcomes (see J9D-2), which is the only
way the set earns its place.

### J9D-2 — LOW — latent: an *implemented* feature used without being declared in `requires` will be accepted silently

Same code path. Because `isSupported` returns before the declaration test, the moment a
name enters `SUPPORTED` the reader/admission pair stops caring whether the document
declared it. The validator's V2.5 exactness rule would refuse such a document, but
`ghcjvm.compiler.Main` never runs the validator (the standing item in
`docs/research/CODEBASE-REVIEW-2026-09-21.md:160`). Today `SUPPORTED` is empty, so this
is unreachable.

Confidence: **CONFIRMED-BY-READING**, latent only.

Fix: check declaration first (`!doc.requires().contains(feature)` → refuse with a V2.5
style "uses feature X not declared in requires"), then `isSupported`. Test: with a
stubbed one-element `SUPPORTED`, an undeclared use refuses and a declared use passes.

### J9D-3 — LOW — per-feature admission coverage is 2 of 7; the mapping table is asserted structurally, not behaviourally

`tests/jstg_reader/ReaderFe235Harness.java:116-163` asserts the set algebra
(`SUPPORTED ⊆ KNOWN`, `UNSUPPORTED_CONSTRUCT` total) plus the `vec` per-binding refusal;
`:299-333` asserts `foreign operation llabs`. `bignat`, `prim-call`, `profiling`,
`rubbish` and `ticks` get no admission-level assertion, so the prior review's suggested
J9R-3 test ("for each of the seven `KNOWN` names, a minimal document whose only
unsupported construct is that feature's, asserting the exact per-binding refusal text")
is not implemented. Nothing fails if a future edit drops a `needFeature` call site while
`UNSUPPORTED_CONSTRUCT` stays total.

I verified the missing five by execution (all texts unchanged from master's):

```
pos.F3PrimCall-O1.json  -> refused F3PrimCall.callPrim: primcall operation stg_jstgFixturePrim
V2.5.pos.synthetic-ticks-profiling-rubbish-bignat.json
                        -> refused C5Unar.swapTup: tick source
                        -> refused C5Unar.pickSum: literal rubbish is not supported
                        -> refused C5Unar.$trModule3: profiling cost-centre stack
pos.F1Ffi-O1.json       -> refused F1Ffi.cAbs: foreign operation abs
```

(`bignat` has no fixture instance; it is reachable only from a synthetic document.)

Confidence: **VERIFIED-BY-EXECUTION** (the behaviour), **CONFIRMED-BY-READING** (the
absent coverage).

Fix: drive one table-driven case per `UNSUPPORTED_CONSTRUCT` key from a synthetic
document, asserting the exact refusal string.

### J9D-4 — LOW — the suite can go green against stale jars

`tests/jstg_reader/test_reader_fe235.py:43-45`:

```python
def _ensure_jars() -> None:
    if RTS_JAR.is_file() and COMPILER_JAR.is_file():
        return
```

Run standalone, the suite compiles the harness against whatever `.build/jvm/*.jar`
happens to exist, so an edit to `Reader.java`/`Admission.java` that was never rebuilt is
reported green. My first run hit exactly this path (jars present from 13:20); I then ran
`make jvm` and confirmed they were in fact current, and the harness passes against them.
Mitigated once batched, because W0.3-r3's `jstg-reader-check` recipe runs
`$(MAKE) jvm` first — which is also why this is LOW, not a gate hole.

Confidence: **VERIFIED-BY-EXECUTION**.

Fix: always run `make --no-print-directory jvm` (it is a no-op when current), or compare
jar mtimes against `jvm/**/*.java`.

### J9D-5 — LOW — the agreement check's in-scope set is 18 hard-coded file names, not a rule-derived set

`ReaderFe235Harness.java:345-364` lists the in-scope negatives literally and asserts the
count matches (`:437-445`) plus one out-of-scope canary (`:427-434`). A *new* FE-2/3/5
negative fixture added later is therefore swept but not asserted, and the prior review's
"removing any entry makes the test fail" tightness property is not implemented. The
positives side is solid: any validator-clean document the reader refuses fails the check
(`:390-394`).

Confidence: **CONFIRMED-BY-READING**.

Fix: derive the in-scope set from the fixture's rule-id prefix (`V2.4`, `V5.4`, `V6.1`,
`V6.2`, `V6.3`, `V8.1`) and keep an explicit, non-empty exception list for the rules the
reader deliberately leaves to the validator (V2.4 ordering, V2.5 exactness, V7.2 ranges).

### J9D-6 — LOW — two small dead pieces the repair leaves behind

1. `Reader.java:220-231`: given the `VEC` regex (digits only) and the `length() > 10`
   guard, `Long.parseLong` cannot throw, so `catch (NumberFormatException e)` is
   unreachable. Harmless belt-and-braces; it does make the typed-refusal guarantee
   obvious, so keeping it is defensible if the comment says it is defensive.
2. `ReaderFe235Harness.java:269-285`: `sawTicks` is computed and printed but never
   asserted; the ticks case only asserts `requires()` is non-empty, so the FE-2 *con
   ticks* read is not actually pinned by the harness.
3. Carried over from the prior review, unchanged at this tip: the dead
   `for (Object r : rawArgReps)` loop past the V6.2 throw (`Reader.java:365-372`, J9R-8).

Confidence: **CONFIRMED-BY-READING**.

### J9D-7 — LOW — `Features`'s static initializer is a build-time assertion inside a production class

`Features.java` static block throws `ExceptionInInitializerError` when
`UNSUPPORTED_CONSTRUCT` is not total over `KNOWN \ SUPPORTED`. Both sets are compile-time
constants, so the condition can only change by a source edit — i.e. this is a unit test
living in production code, duplicated by `fe3FeaturesDriveAdmission` (which is where it
belongs under ALWAYS-CHECK (e)). Its failure mode is also the worst available one: a
sticky class-initialization error rather than a typed diagnostic.

Confidence: **CONFIRMED-BY-READING**. Fix: keep the assertion in the harness only.

### J9D-8 — LOW — the harness now pins a known out-of-contract crash

`ReaderFe235Harness.java:368`: `Set<String> knownCrash = Set.of("V5.1.neg.string-bytes-odd-length.json")`
with `continue` at `:396-398`. Recording the exception is honest and correctly labelled
as J9R-6's pre-existing defect, but the effect is that an exit-1-with-stack-trace
behaviour is now an accepted expectation in a test. Convert the two `HexFormat.parseHex`
calls to typed `V5.1`/`V7.2` refusals and empty the set (the same one-line pattern
J9R-1 just used); until then the comment should say the set must only shrink.

Confidence: **CONFIRMED-BY-READING**.

### Not a finding — J9R-1's failing-first record

`oracle/0000/evidence/2026-09-22-w0.9-r2-repair/EVIDENCE.md` tabulates parent `1260b556`
(accept, exit 0), broken `3c2a072b`/`30755b50` (`NumberFormatException`, **exit 1**) and
the repair (typed `Refused`, exit 3), naming the delta parent explicitly. The exit-1 row
is the prior review's executed measurement rather than a fresh transcript; I confirmed
the cause by reading `git show 30755b50:…/Reader.java` (`Integer.parseInt(m.group(1))`)
and re-measured the repaired tip myself. Acceptable under wave-plan §4 given the harness
cannot compile against `1260b556` (J9R-11), which the record also states.

### Not a finding — diagnostics did not drift

The `needFeature` refactor preserves every refusal string (`ccs`, `vec` reps, `bignat`,
`rubbish`, `label`, `foreign`, `primcall`, `tick`, con-`ticks`), verified by compiling
three fixtures at the tip (J9D-3 transcript) and by reading the diff: each arm re-emits
the byte-identical text the `default -> refuse(...)` arms produced at `30755b50`. No
`oracle/*/corpus` or EXPECT file is touched by the delta.

## ALWAYS-CHECK results (delta only)

| # | Check | Result |
|---|---|---|
| (a) | author and committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution | **PASS** — both fields on `4f26f635` and `5ebee8a5`; no `Co-authored-by` / `cursoragent` / "generated by" in either message |
| (b) | no `MANIFEST.json` / `SHA256SUMS` / `goals/` / `state/` / `docs/adr/` / `*FREEZE*` / AC-STATUS / `oracle/*/expected` / thresholds / allowlists / `NORMATIVE_DOCS` | **PASS** — 8 paths changed; `oracle/` touches are `oracle/0000/evidence/**` only |
| (c) | SPDX on new sources and `.md` per convention | **PASS** — both new evidence `.md` carry `<!-- SPDX-License-Identifier: Apache-2.0 -->` (stricter than the existing evidence precedent); no new `.java`/`.py` in the delta; `tests.foundation.test_spdx_headers` green |
| (d) | new test module run by a `check`-reachable gate; no silent skip | **PASS when batched with W0.3-r3** (`jstg-reader-check` is a `check` leaf there). No green-on-missing-build hole; stale-jar hole is J9D-4 |
| (e) | no test hooks in production classes; case counts are distinct behaviours | **PASS with a note** — J9D-7 (static assertion in `Features`). The seven harness case groups are distinct behaviours, still aggregated into one `unittest` case |
| (f) | commits small, coherent, buildable, one concern each | **PASS** — `4f26f635` is the review record only; `5ebee8a5` is one repair concern (J9R-1..4) across reader/admission/harness, which cannot be split buildably |
| (g) | `Goal-0005-Category:` trailer on `jvm/compiler` commits | **PASS** — `5ebee8a5` carries `Goal-0005-Category: none`; accepted by `tests/goal0005/test_order.py:105-106`; no corpus/EXPECT change, so `none` is correct. `4f26f635` carries it harmlessly |
| (h) | no absolute machine paths or secrets in committed evidence | **PASS** — 0 occurrences of `/Users/angerman` in both new evidence files; the committed `REVIEW.md` has 3, matching the `2026-09-22-w0.1-independent-review/REVIEW.md` precedent |
| (i) | stayed in the W0.9 allowlist; no other WP's work | **PASS** — `Reader.java`, `Admission.java`, `Features.java`, the harness, its module, two evidence files. No `Makefile` edit (correctly deferred to W0.3-r3), no `Codegen.java`/`Jstg.java` edit in this delta, no ADR 0014 §7 single-owner file |
| extra | committed review byte-identical to the scratch `W0.9-R2-REVIEW.md` | **PASS** — `oracle/0000/evidence/2026-09-22-w0.9-r2-independent-review/REVIEW.md` and the scratch copy both SHA-256 `fdcfd47139756823b16ad95ba87307959d795dc1016a77506459ed4b333a9d4f`, `diff -q` identical, 499 lines each. (Note the directory name is `…-w0.9-r2-independent-review`, not the `…-w0.9-jstg-fe235-r2` path the prior review predicted) |
| extra | whitespace / linearity | **PASS** — `git diff --check 30755b50..5ebee8a5` clean; two commits, linear |

## Tests run

All from the worktree; `make jvm` reported both jars current at the tip.

| command | outcome |
|---|---|
| `timeout 900 nix develop --command python -m unittest discover -s tests/jstg_reader -v` | **OK, Ran 1 test** in 19.0 s |
| `timeout 600 nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated -v` | **OK, Ran 4 tests** |
| `timeout 600 nix develop --command python -m unittest tests.foundation.test_gate_covers_all_suites tests.foundation.test_spdx_headers tests.foundation.test_no_test_hides_after_main` | **OK, Ran 10 tests** |
| `timeout 900 nix develop --command make --no-print-directory jvm` | rc 0, jars already current |
| harness run directly (compiled into the scratchpad, tip jars) | **exit 0**, 9 `ok` lines, including `ok agreement (+) reader/validator on 175 fixtures; in-scope negs=18` (the fixture directory holds 177 `*.json`, of which `INDEX.json` and `PROVENANCE.json` are skipped) |
| **J9R-1 probes (mine):** `ghcjvm.compiler.Main --jar … DOC` on four documents derived in the scratchpad from `jstg2/fixtures/pos.C1Prim-O1.json` (binder rep and `type_reps` replaced, compact JSON) | `vec:2147483648:int32` → **exit 3**, `V8.1: vec count out of range: vec:2147483648:int32`; `vec:99999999999999999999:int32` → **exit 3**, same rule; `vec:2147483647:int32` → exit 0 with `refused C1Prim.addPrim: argument representation vec is not supported`; `vec:4:int32` → exit 0, identical refusal. No stack trace, no exit 1 |
| **Diagnostic-drift probes (mine):** compile `pos.F1Ffi-O1.json`, `pos.F3PrimCall-O1.json`, `V2.5.pos.synthetic-ticks-profiling-rubbish-bignat.json` | all **exit 0** with per-binding refusals `foreign operation abs`, `primcall operation stg_jstgFixturePrim`, `tick source`, `literal rubbish is not supported`, `profiling cost-centre stack` |

Not run (PREAMBLE forbids, and this worktree has no `.cache`/frontend product):
`make check`, `make ready`, `tests.e2e.*`, the N03 negative driver, and the 8-minute
`tests.goal0005.test_order` repository sweep (the prior review ran it green at
`30755b50`; the delta adds one commit whose trailer I checked against the rule by hand).
My derived probe documents are *not* validator-clean (my `type_reps` edit trips an
out-of-scope rule), so the "spec-legal and validator-clean" half of J9R-1 rests on the
prior review's measurement, not mine; the typed-refusal half is mine and executed.
