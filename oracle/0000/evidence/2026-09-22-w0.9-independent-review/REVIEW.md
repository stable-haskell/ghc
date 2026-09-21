# W0.9 first slice (FE-2 / FE-3 / FE-5) — adversarial review

- Target: branch `agent/grok/w0.9-jstg-fe235`, tip `6ae1e90e`, base `5e73923e`
- Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.9-jstg-fe235`
- One commit, three files (`jvm/compiler/src/ghcjvm/compiler/Reader.java`,
  `jvm/compiler/test/ghcjvm/compiler/ReaderRefusalTest.java`,
  `tests/jstg_reader/test_reader_fe235.py`).
- Reviewer prefix: J9. Read-only; no repository tree was modified.

## Verdict

**DO-NOT-INTEGRATE.**

Blocking reasons:

1. **J9-1 (CRITICAL).** The fix moves refusal from per-binding admission to
   whole-document refusal. That deletes the ADR 0012 §8 contract — "the linker
   refuses a program only when a refused binding is reachable" — which the
   repository has a dedicated positive control for
   (`tests/e2e/.../R1Unreached`). That control now fails.
2. **J9-2 (CRITICAL).** Four protected negative-corpus cases
   (`oracle/0005/corpus/N03CCall`, `N03LabelCall`, `N03Sin`;
   `oracle/0022/corpus/N03Foreign`) pin exit status 5 / phase `link` and a
   `foreign operation …` diagnostic. The branch makes them exit 4 at the
   compile phase with a different message. INV-TEST-001/003 forbid editing
   those expectations to accommodate the change, so `make check` is red and
   cannot be made green inside this WP.
3. **J9-3 (CRITICAL, verified by execution).**
   `tests/foundation/test_java_test_classes_are_gated` fails at the tip and
   passes on master: the new `ReaderRefusalTest.java` is named by no gate.
   `make check` is red for this reason alone.

The underlying design question — *refuse the document, or read the fields into
the model and keep refusing per binding?* — should go back to the coordinator
before another attempt. FE-2 offered both options; this slice picked the one
that changes the compiler's externally pinned contract.

Follow-ups that need not precede a re-attempt: J9-5, J9-6, J9-7.

---

## Findings

### J9-1 — CRITICAL — document-level refusal breaks per-binding admission (ADR 0012 §8)

`jvm/compiler/src/ghcjvm/compiler/Reader.java:109-115` and `:318-322` at the tip:

```java
      String feature = str(o, "requires");
      if (!SUPPORTED_FEATURES.contains(feature)) {
        throw new Refused("feature " + feature + " is not implemented by this reader");
      }
```

```java
          case "primcall" -> throw new Refused("V6.3: primcall unit is not implemented by this reader");
          case "foreign" -> throw new Refused(
              "V6.3: foreign conv, safety, target and is_function are not implemented by this reader");
```

`Reader.read` is called once per document from `Main.compile`
(`Main.java:100`), before `new Admission(program)`. A `Refused` there aborts the
whole document, so a construct anywhere in any binding now kills the program.

`Admission`'s own doc comment states the design it replaces
(`Admission.java:57-59`):

```java
 * <p>A verdict carries the identities the binding refers to, so that the
 * linker refuses a program only when a refused binding is reachable.
```

Failure scenario, already written down as a test:
`tests/e2e/fixtures/review-1215/R1Unreached/R1Unreached.hs` is a module whose
`foreign import ccall unsafe "labs"` is reachable only from an exported-but-
unreachable `caller`; its header comment says "the program must compile, link
and run". `tests/e2e/test_compiler_regressions.py:86-89` asserts
`self.assertEqual(c.returncode, 0, c.stderr)` for it at both levels. At the tip
the document declares `requires: ["ffi"]` and carries a `foreign` op, so
`Reader.read` refuses, the compile step returns non-zero, and the assertion
fails. The sibling case `R1Refused` (`:75-84`) fails the same way, for the
same reason, one line earlier than the behaviour it is checking.

Confidence: CONFIRMED-BY-READING (the compiler JAR was not built here; see
"Tests run").

Suggested fix: keep the reader lossless and keep refusal where ADR 0012 puts
it. Either (a) read `vec:<count>:<element>`, `foreign` {`conv`, `safety`,
`target`, `label`, `is_function`}, `primcall` {`label`, `unit`}, `label`
{`name`, `what`}, `rubbish` {`reps`} and con `ticks` into new model fields and
let `Admission` refuse the bindings that use them (so the verdict still names
the binding and reachability still decides), or (b) carry an explicit
`Unsupported(reason)` node in the model that `Admission` refuses. Only
`requires` negotiation plausibly belongs at document level, and even that needs
the decision in J9-2 first.

Tests: the two `RefusedCallee` cases already exist and are the regression
tests; add a positive one for each newly modelled field (a document that reads
back identically) and a negative one per field value outside its spec set.

### J9-2 — CRITICAL — protected negative expectations now disagree (INV-TEST-001/003)

`oracle/0005/corpus/N03CCall/EXPECT` (also `N03LabelCall`, `N03Sin`; both
levels each):

```json
      "diagnostic": "N03CCall.entry is refused: foreign operation llabs",
      "phase": "link",
      "status": 5,
      "tool": "build"
```

`scripts/ghc_jvm.py:132-168` maps the phases: validator failure returns 3,
**compiler failure returns 4**, link failure returns 5. `jstg2/validate.py`
accepts these documents (they are valid V2 with `requires: ["ffi"]`), so the
run reaches the compiler, which now refuses — status 4, not 5, and with the
reader's message rather than `… is refused: foreign operation llabs`.

`scripts/goal0005_negative.py:207-217` compares both fields exactly:

```python
    if result.returncode != status:
        problems.append(f"exit status {result.returncode}, expected {status} ({phase})")
    text = (result.stdout or "") + (result.stderr or "")
    if expect["diagnostic"] not in text:
        problems.append(f"diagnostic {expect['diagnostic']!r} not in the output")
```

`tests/goal0005/test_corpus_negative.py` runs every N case at `-O0` and `-O1`,
so three cases at two levels each go red inside `make goal0005-tests`, itself a
prerequisite of `check`. The same mechanism hits `oracle/0022/corpus/N03Foreign`
through `tests/e2e/test_execution.py:180-198`, which asserts
`self.assertEqual(r.returncode, 5, r.stderr)` and `"foreign operation labs"`.

That test module's own docstring states the trap:

> for a `build` case, a refusal at an earlier phase changes the exit status and
> fails the verdict

`oracle/*/corpus/*/EXPECT` are protected expectations; INV-TEST-003 forbids
rewriting them after observing the failure. Three of three N03 programs are
affected, so the freeze §7.3 N03 row loses every counted program as well.

Confidence: CONFIRMED-BY-READING.

Suggested fix: as J9-1. If document-level refusal is genuinely wanted, it is a
contract change that needs an ADR and a separately committed, justified
revision of the N03 expectations — not a WP slice.

### J9-3 — CRITICAL — the new Java test class is gated by nothing; `make check` is red

`tests/foundation/test_java_test_classes_are_gated.py:126-147` scans
`jvm/*/test` for classes with `public static void main` or `@Test` and requires
each simple name to appear as a whole token in a recipe reachable from `check`,
or in a file such a recipe discovers. `ReaderRefusalTest` appears only in its
own source and in `tests/jstg_reader/test_reader_fe235.py`, which no Makefile
target names.

Executed in the worktree:

```
FAIL: test_every_jvm_test_entry_is_named_by_a_makefile_target
AssertionError: Lists differ: ['jvm/compiler/test/ghcjvm/compiler/ReaderRefusalTest.java'] != []
Ran 4 tests in 1.986s
FAILED (failures=1)
```

The same module on master (`9c3bda62`) runs 4 tests, `OK`. Failing-first is
therefore established in the wrong direction: the branch introduces the
failure.

Note also that `make jvm` (Makefile:155-164) compiles `jvm/rts/src`,
`jvm/compiler/src` and `jvm/rts/test` — **not** `jvm/compiler/test`. The new
directory is built only by the Python harness's own `javac`, without the
`-Xlint:all -Werror` the Makefile uses everywhere else.

Confidence: VERIFIED-BY-EXECUTION.

Suggested fix: the class must be reachable from `check`. W0.9 does not own the
Makefile (W0.3 does), so the honest move is to put the Java assertions in the
Python harness or under a directory an existing discovered target already
covers, or to hold the test commit until W0.3 lands the `jvm/compiler/test`
build and gate — and record that dependency in the commit message.

### J9-4 — HIGH — `tests/jstg_reader` runs in no gate and no request to W0.3 is recorded

`tests/jstg_reader/test_reader_fe235.py` is a new suite. `grep -n jstg_reader
Makefile` finds nothing, and `check`'s prerequisite list (Makefile:106) does not
reach it. `tests/foundation/test_gate_covers_all_suites.py` only measures
`patches/ghc/*/test_*.py` and `backend/**/test_*.py`, so nothing catches this
one — it passed here. Wave-plan §4 evidence rule 5 is explicit: "every new test
class or test module is run by a gate reachable from `check`".

The commit message is:

```
Refuse unimplemented JSTG fields in the Java reader (FE-2/3/5).
…
Goal-0005-Category: none
```

There is no note of a pending Makefile request for W0.3 in the message, and the
branch adds no handoff file. The suite therefore exists, reports nothing, and
has no owner.

To its credit the harness does **not** skip silently: `_ensure_jars`
(`test_reader_fe235.py:38-50`) runs `make jvm` and raises `AssertionError` on
failure, so a missing build product is red, not green. That part is right.

Confidence: VERIFIED-BY-EXECUTION (grep; `check` prerequisite list read).

Suggested fix: name the module in a `check`-reachable target, or, if the
Makefile is off-limits, state the request explicitly in the commit message and
in the WP report so the coordinator can serialise it with W0.3.

### J9-5 — MEDIUM — FE-3 is only half-wired: no known-feature set, no sharing, `Doc.requires()` still dead

`Reader.java:67-72`:

```java
  /**
   * Optional JSTG features (spec V2.4) this reader implements. Empty until a
   * later goal wires each construct; any {@code requires} entry outside this
   * set is refused by name (FE-3).
   */
  static final Set<String> SUPPORTED_FEATURES = Set.of();
```

Three gaps against the check:

* **The closed set is absent.** Spec V2.4 names exactly `bignat`, `ffi`,
  `prim-call`, `profiling`, `rubbish`, `ticks`, `vec`. The reader holds only the
  *supported* set, so it cannot tell a spec-invalid name from a valid-but-
  unimplemented one. `jstg2/fixtures/V2.4.neg.unknown-feature.json`
  (`requires: ["threads"]`) is a **malformed document**, and the reader reports
  it as "feature threads is not implemented by this reader". The branch's own
  test bakes that in (`ReaderRefusalTest.java:59`, injected feature `quantum`,
  labelled "boundary"), so the wrong diagnostic is now pinned.
* **No rule id.** Every other refusal in the file carries its spec rule
  (`V1.2:`, `V5.3:`, `V6.3:`, `V7.2:`, `V8.1:`). This one carries none; it
  should be `V2.4:` (unknown name) or a distinct "unsupported" class.
* **Not one place, and not shared.** `git grep SUPPORTED_FEATURES` shows a
  second, independent definition in `patches/ghc/jstg/features.py:37` (the v1
  adapter). `Admission` never consults the Java one. And `git grep -n
  "requires()" -- '*.java'` returns **nothing**: `Doc.requires()` still has no
  caller, which is the literal FE-3 complaint. After this change the list is
  provably always empty, so the field is now dead rather than merely unused.

Confidence: VERIFIED-BY-EXECUTION (greps) / CONFIRMED-BY-READING.

Suggested fix: add `KNOWN_FEATURES` (the seven V2.4 names) beside
`SUPPORTED_FEATURES`, refuse an unknown name as `V2.4:` and an unimplemented
known one with its own message naming the feature, and either consume
`Doc.requires()` or delete it. A test per branch: unknown name, known-but-
unsupported name, empty list.

### J9-6 — LOW — dead code left behind by the refusals

* `Jstg.java:40` still declares `Rep.VEC`; `Reader.rep` can no longer produce
  it (`git grep "Rep.VEC"` finds only the new comment at `Reader.java:193`).
* `Reader.java:257-261` now always passes `false` for con ticks, so
  `Admission.java:167` and `Admission.java:454` (`if (con.ticks())`) are
  unreachable, and `Jstg.ConRhs`'s `boolean ticks` component is always false.
* `Reader.java:306-311` builds `argReps`, refuses when it is non-empty, then
  passes `List.copyOf(argReps)` — provably `[]` — into `ConE`.

None of this is wrong today; all of it is a trap for the next editor, because
the `Admission` ticks refusal looks like live coverage and is not.

Confidence: CONFIRMED-BY-READING.

### J9-7 — LOW — FE-5 checks the elements before the emptiness rule

`Reader.java:306-311`:

```java
        for (Object r : arr(get(m, "arg_reps", "con"), "arg_reps")) {
          argReps.add(reps(r));
        }
        if (!argReps.isEmpty()) {
          throw new Refused("V6.2: arg_reps is always empty");
        }
```

Each element is fully parsed before the V6.2 rule fires, so
`arg_reps: [["vec:2:int32"]]` is refused with the V8.1 vec message rather than
V6.2. Both refuse, so it is a diagnostic-quality point only. Also, "arg_reps is
always empty" states the rule rather than the fault; "V6.2: arg_reps must be
empty in codegen-input STG" names what the document did wrong.

Confidence: CONFIRMED-BY-READING.

### J9-8 — LOW — the slice created files outside the WP's named owner list

Wave plan §7 gives W0.9 the owners `docs/spec`, `schemas/`, `jstg2/`,
`frontend/`, `Reader.java`. The branch creates `jvm/compiler/test/` (a new
directory tree under `jvm/`, which `make jvm` does not build) and
`tests/jstg_reader/`. Adding a test for one's own change is reasonable, but
these two paths are exactly what produced J9-3 and J9-4; a WP that cannot edit
the Makefile cannot land a gated Java test class on its own.

Confidence: CONFIRMED-BY-READING.

---

## Check-by-check answers

### 1. FE-2 — read or fail-closed?

Every field in the finding is **refused**, none is read. No partial fix in the
"read but unvalidated" sense — there is nothing to validate, because nothing is
modelled.

| Field (finding) | Tip behaviour | Line |
|---|---|---|
| vec count/element | `throw new Refused("V8.1: vec representation is not implemented by this reader: " + s)` | `Reader.java:192-194` |
| foreign `conv`/`safety`/`target`/`is_function` | `throw new Refused("V6.3: foreign conv, safety, target and is_function are not implemented by this reader")` | `Reader.java:320-321` |
| primcall `unit` | `throw new Refused("V6.3: primcall unit is not implemented by this reader")` | `Reader.java:319` |
| `label` name/what | `throw new Refused("V7.2: label name and what are not implemented by this reader")` | `Reader.java:291` |
| `rubbish` reps | `throw new Refused("V7.2: rubbish reps are not implemented by this reader")` | `Reader.java:290` |
| con `ticks` kinds | `throw new Refused("V5.4: con ticks are not implemented by this reader")` | `Reader.java:258-260` |

The refusal path is the project's typed mechanism, `ghcjvm.rts.Json.Refused`
(a checked `Exception`), caught in `Main.run` (`Main.java:74-76`) and in
`Main.compile` (`:100-102`). Under the driver that is exit 3 from `Main`, mapped
to build status 4 by `scripts/ghc_jvm.py:161-163` — not an uncaught exception,
not exit 1. So the M-compiler-1 class is avoided. But see J9-1/J9-2: the
*granularity* of the refusal, not its typing, is the defect.

Residual: a `tick` **expression** is still read as a bare kind string with no
closed-set check (`Reader.java:357-358`), and `ccs: "singleton"` (profiling) is
still read. Both are caught in practice only because `requires` must declare
them — the same door J9-1 walks through.

### 2. FE-3 — negotiated?

Partly. The comparison exists and names the feature, but the supported set is
empty, there is no known-feature set, it is not shared with `Admission`, and a
second `SUPPORTED_FEATURES` already lives in `patches/ghc/jstg/features.py`.
`Doc.requires()` still has no caller. See J9-5.

Against the spec's closed set and the fixtures: the reader refuses all seven
V2.4 names and every name outside them, with the same message. Fixtures with a
non-empty `requires` that the validator accepts and the reader now refuses:
`pos.F1Ffi-O1.json`, `pos.F3PrimCall-O1.json`, `pos.F4Vec-O1.json`,
`V2.5.pos.synthetic-label-only-ffi.json`,
`V2.5.pos.synthetic-ticks-profiling-rubbish-bignat.json`.

### 3. FE-5 — refused, and reached by the standalone CLI?

Yes on both counts. `Reader.java:309-311` refuses a non-empty `arg_reps`, and
`Main.compile` calls `Reader.read` directly (`Main.java:100`) with no validator
in the path, so `java -cp … ghcjvm.compiler.Main --jar OUT.jar DOC…` reaches it
and exits 3. Ordering nit in J9-7.

### 4. Consistency with `jstg2/validate.py` and the schema

Not executed: the worktree has no build products and the rules for this review
forbid running the build, so the compiler JAR could not be produced. Reasoned
from the fixtures instead, and said so.

* **Reader refuses, validator accepts** — the five `requires`-bearing positive
  fixtures listed above, plus any document carrying one of the six constructs.
  For a subset compiler "refuses more" is legitimate *in principle*; the defect
  is that it now refuses at document granularity, which ADR 0012 §8 assigns to
  the binding (J9-1).
* **Reader accepts, validator refuses** — unchanged and still large: the reader
  checks no `requires` sortedness (`V2.4.neg.requires-unsorted.json`), no V2.5
  exactness, no canonical-key ordering beyond what `Json.parse` enforces. The
  branch narrows this gap for the `V2.5.neg.undeclared-*` family only
  incidentally.
* Schema `schemas/jstg-v2.schema.json` is untouched and still describes the
  full V2 surface, so it and the reader now disagree on five positive fixtures.
  That is the second W0.9 slice's problem (the V3 contract) and is noted, not
  charged to this one.

### 5. Tests

`tests/jstg_reader/test_reader_fe235.py` drives one Java entry point,
`ReaderRefusalTest`, which runs three groups over `jstg2/fixtures` plus
injected documents.

Negative cases (each would be accepted on the parent `5e73923e`, so each is
genuinely failing-first — read from the parent's `Reader.java`: `vec:` mapped
to `Rep.VEC`; `rubbish`/`label` fell into the shared
`case "null-addr", "rubbish", "label"` arm; `primcall`/`foreign` produced
`op.containsKey("label") ? … : "<dynamic>"`; con `ticks` became a boolean;
`arg_reps` was read and ignored; `requires` was appended unchecked):

* `pos.F4Vec-O1.json` (requires `vec`), injected `requires: ["quantum"]`,
  injected `vec:4:int32` and `vec:2:double`, injected `label`, `rubbish`,
  static `foreign`, `primcall`, con `ticks`, and
  `V6.2.neg.arg-reps-single.json`.

Positive cases: `pos.C1Prim-O1.json` (`requires: []`), `pos.C2Data-O1.json`
(empty `arg_reps`), and an injected `null-addr` literal.

Assessment: the shapes are distinct behaviours, not loop padding, and the
adjacent positive per rule is present. Two weaknesses: the `quantum` case pins
the wrong diagnostic class (J9-5), and `expectRefused` matches a bare substring
("vec", "label", "ticks") which several unrelated refusals would also satisfy —
`"ticks"` in particular is a substring of the message the `requires` check
would produce for the feature `ticks`, so that case does not distinguish the
V5.4 path from the V2.4 path.

The harness does not skip silently (J9-4 records this in its favour). It is
wired into no gate (J9-3, J9-4).

**Not run.** `tests.jstg_reader.test_reader_fe235` calls `make jvm`, which
compiles into `.build/` inside the repository tree and is a build; the review
rules forbid both. The three foundation modules below were run instead, being
pure-stdlib and read-only.

### 6. The `Goal-0005-Category:` trailer

`tests/goal0005/test_order.py:31-33` defines `LOWERING` as paths starting with
`jvm/`, `frontend/`, `jstg2/`, `scripts/ghc_jvm.py`,
`scripts/goal0005_classify.py`, `scripts/goal0005_audit.py`. All three changed
files match `jvm/` or are outside the set; `jvm/compiler/...` matches, so the
rule applies. The commit carries `Goal-0005-Category: none`, and
`order_report` accepts a trailer whose text starts with `none`
(`test_order.py:105`). The docstring records the bound: "a `none` trailer on a
lowering change is visible only to review".

Verified by execution: `tests.goal0005.test_order` runs 6 tests at the tip and
is green, so the gate is satisfied.

Formally satisfied, therefore. Substantively `none` is wrong: the change alters
the verdict of three N03 corpus programs (J9-2), which is exactly what the
trailer exists to surface — and the declared bound above says precisely that
only a reviewer, not the gate, will notice.

### 7. Scope

Inside scope for what it did **not** touch: no `docs/spec/JSTG-V2.md`, no
`schemas/`, no `jstg2/`, no `frontend/`, no validator. The V3-contract slice is
untouched. The two new files sit outside the WP's named owner list (J9-8).

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| a | Author and committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution | **PASS** — single commit `6ae1e90e`; `%an/%ae/%cn/%ce` all match; body has no `Co-authored-by`, `cursoragent` or "generated by" |
| b | No touch of MANIFEST.json, SHA256SUMS, `goals/`, `state/`, `docs/adr/`, FREEZE docs, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** — three files only |
| c | SPDX on new `.java`/`.py` | **PASS** — both new files carry `SPDX-License-Identifier: Apache-2.0`; `tests.foundation.test_spdx_headers` green |
| d | Every new test module/class run by a `check`-reachable target; no silent skip | **FAIL** — J9-3, J9-4. (No silent skip: the harness builds or errors.) |
| e | No test hooks in production classes; case counts are distinct behaviours | **PASS** — `SUPPORTED_FEATURES` is production configuration, not a hook; cases are distinct shapes |
| f | Small, coherent, buildable commits, one concern each | **PARTIAL** — one commit carries three findings (FE-2, FE-3, FE-5); buildability of the Java could not be verified without a build |
| g | `Goal-0005-Category:` trailer on `jvm/…` commits | **PASS** — `tests.goal0005.test_order` green at the tip (6 tests); see §6 for the substantive objection to `none` |
| h | No absolute machine paths or secrets in committed evidence | **PASS** — no evidence files added; paths in the new sources are repository-relative |
| i | Stayed inside the WP allowlist; did not do another WP's work | **PARTIAL** — J9-8; no other WP's work was done |

## Tests run

All read-only, from the worktree, `PYTHONDONTWRITEBYTECODE=1`, plain
`python3 -m unittest` (pure stdlib; no Nix or Java needed):

| Module | Result |
|---|---|
| `tests.foundation.test_java_test_classes_are_gated` (tip) | **1 of 4 FAILED** — `test_every_jvm_test_entry_is_named_by_a_makefile_target`, missing `jvm/compiler/test/ghcjvm/compiler/ReaderRefusalTest.java` |
| `tests.foundation.test_java_test_classes_are_gated` (master `9c3bda62`, control) | 4 tests, OK |
| `tests.foundation.test_spdx_headers`, `tests.foundation.test_gate_covers_all_suites`, `tests.foundation.test_documented_suite_counts` (tip, one run) | 11 tests, OK |
| `tests.goal0005.test_order` (tip) | 6 tests, OK — the `Goal-0005-Category: none` trailer is accepted |

Not run, with reasons: `tests.jstg_reader.test_reader_fe235` and
`ReaderRefusalTest` (invoke `make jvm`, a build, writing into the repository
tree); `tests.goal0005.test_corpus_negative`, `tests.e2e.*` (require the GHC
frontend and the JARs); `make check` / `make ready` (forbidden for this
review).

## Remaining uncertainty

* J9-1 and J9-2 are CONFIRMED-BY-READING, not executed. The reading is tight —
  the phase-to-status map, the comparison function, the assertions and the
  fixture sources were each read at the tip — but a build would settle it, and
  the coordinator can settle it cheaply with `make goal0005-negative` and
  `make e2e`.
* Whether any **positive** Goal 0005 or Goal 0006+ corpus program emits a
  document with a non-empty `requires` (most plausibly `rubbish` at `-O1`, which
  GHC produces for absent fields after worker/wrapper) is **not determined**.
  If one does, it turns from green to red by the same mechanism as J9-2. This
  is a HYPOTHESIS; it needs a build to confirm or refute, and it does not change
  the verdict either way.
