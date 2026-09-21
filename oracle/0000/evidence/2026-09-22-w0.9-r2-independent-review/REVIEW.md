# W0.9 second attempt (FE-2 / FE-3 / FE-5) — independent adversarial review

- Target: branch `agent/grok/w0.9-jstg-fe235-r2`, tip `30755b50`, base `1260b556` (master).
- Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.9-jstg-fe235-r2`.
- Two commits: `3c2a072b` (reader/admission), `30755b50` (records the first review).
- Reviewer prefix: **J9R**. Fresh context, read-only. No repository file was edited,
  created, moved or deleted; `git status --porcelain` in the worktree is empty at the
  end of this review. (Disclosure: running the branch's own test module created
  `tests/jstg_reader/__pycache__`, which `.gitignore:31` covers; all later runs used
  `python3 -B`.)
- No Nix/GHC build was run. `make jvm` was **not** invoked. Probes used the JAR
  products already present in the worktree (`.build/jvm/*.jar`, verified to contain
  `ghcjvm/compiler/Features.class`, i.e. built from this tip), snapshotted into the
  scratchpad because another process rebuilt `.build/jvm` at 12:00 during the review.

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS.**

The two architectural blockers of the first attempt are **closed at the root and
verified by execution**: the reader no longer refuses a document for a
known-but-unsupported construct, `Admission` refuses **per binding** with byte-identical
diagnostics, and the refusal reaches the linker, which is what produces the driver's
status 5 / phase `link`. The reader and `jstg2/validate.py` now agree on every fixture
whose rule is in FE-2/FE-3/FE-5 scope (178 fixtures swept through both).

The AGENTS.md "two failed attempts for the same architectural reason = STOP" rule is
**not** triggered: the architectural choice that sank attempt 1 was reversed, and I
verified the reversal.

Must precede integration:

1. **J9R-1 (HIGH)** — new untyped crash: a **spec-legal, validator-clean** `vec:` count
   above `Integer.MAX_VALUE` makes the reader throw `NumberFormatException`; the driver
   exits 1 with a stack trace, outside the documented 0/2/3/4 contract. This is a
   regression against `1260b556`, where the same document produced a clean per-binding
   refusal. One-line fix plus one fixture.
2. **J9R-2 (HIGH)** — the slice's only executable evidence is run by no gate. J9-3 and
   J9-4 were not closed; the Java harness was **relocated** out of `jvm/*/test` so the
   guard cannot see it, and `tests/jstg_reader/` is named by no Makefile target. Either
   `W0.3`'s `jstg-reader-check` lands in the same integration window, or the coordinator
   owns the one-line Makefile edit at integration.

Follow-ups that need not precede integration: J9R-3 (FE-3 is not actually wired to
`Features`), J9R-4 (the "agreement" harness never runs the validator), J9R-5..J9R-11.

Do not record FE-3 as closed on this branch: see J9R-3.

---

## Findings

### J9R-1 — HIGH — a spec-legal `vec:` count crashes the reader (new in `3c2a072b`)

`jvm/compiler/src/ghcjvm/compiler/Reader.java:199-216` at the tip:

```java
  private static Rep rep(String s) throws Refused {
    if (s.startsWith("vec:")) {
      Matcher m = VEC.matcher(s);
      if (!m.matches()) {
        ...
      }
      return Rep.vec(Integer.parseInt(m.group(1)), m.group(2));
```

`VEC` is `^vec:(0|[1-9][0-9]*):(int8|…|double)$`. The count is unbounded, exactly as
`docs/spec/JSTG-V2.md:271-276` ("`vec:<count>:<element>` with a decimal count") and
`schemas/jstg-v2.schema.json` `$defs.rep` define it. `Integer.parseInt` is not.

Measured (VERIFIED-BY-EXECUTION), on `pos.C1Prim-O1.json` with one binder rep replaced:

| document | `jstg2` (the independent judge) | `Reader.read` | `ghcjvm.compiler.Main` |
|---|---|---|---|
| `vec:4:int32` | rc 0 | ACCEPT | exit 0, per-binding `argument representation vec is not supported` |
| `vec:2147483648:int32` | rc 0 | `NumberFormatException` | **exit 1**, `Exception in thread "main" java.lang.NumberFormatException: For input string: "2147483648"` |
| `vec:99999999999999999999:int32` | rc 0 | `NumberFormatException` | **exit 1**, same shape |

Failure scenario: a hand-written or future-GHC document — precisely the class FE-2
exists to defend against — passes the validator, and the compiler dies with a Java
stack trace instead of the documented exit 3 refusal. `Main.java:40-43` documents
"0 success; 2 usage; 3 a document was refused …; 4 an I/O error"; `run()` catches
`Json.Refused | Codegen.Failure | Admission.Inconsistent`, `IOException` and
`StackOverflowError`, and nothing else.

This is a **regression**: at `1260b556` the same function was
`if (s.startsWith("vec:")) { return Rep.VEC; }` — no parse, document accepted, binding
refused cleanly. The commit whose stated premise is "fails closed only on malformed
values" turns a well-formed value into a crash.

Confidence: **VERIFIED-BY-EXECUTION**.

Suggested fix: bound the count in the reader —
`long n = Long.parseLong(m.group(1)); if (n > Integer.MAX_VALUE) throw new Refused("V8.1: vec count out of range: " + s);`
(a `Long.parseLong` on 20 digits still overflows, so parse with `java.math.BigInteger`
or cap the digit count first). Better: state the bound in V8.1 and in `$defs.rep`, and
add the rule to `jstg2/validate.py` so the two judges stay aligned.

Tests: `jstg2/fixtures/V8.1.neg.vec-count-out-of-range.json` (−, refused by both
reader and validator for `V8.1`); `vec:2147483647:int32` (+ boundary, reader accepts,
admission refuses the binding); the existing `vec:4:int32` positive unchanged.

### J9R-2 — HIGH — the slice's only executable evidence is gated by nothing (J9-3/J9-4 relocated, not closed)

`tests/jstg_reader/test_reader_fe235.py:20-23` and
`tests/jstg_reader/ReaderFe235Harness.java:23-26`:

```java
 * FE-2 / FE-3 / FE-5 harness for the JSTG Java reader and per-binding
 * admission. Lives under {@code tests/jstg_reader/} (not under
 * {@code jvm/&lt;component&gt;/test}) so {@code test_java_test_classes_are_gated}
 * stays green until W0.3 wires {@code jstg-reader-check}.
```

FACT: `tests/foundation/test_java_test_classes_are_gated.py:131` enumerates
`(ROOT / "jvm").glob("*/test")` only; `tests/foundation/test_gate_covers_all_suites.py`
covers `patches/ghc/*/test_*.py` and `backend/**/test_*.py` only. FACT (verified):
`grep -n "unittest\|discover\|tests/" Makefile` names no `tests/jstg_reader`.

So the guard is green *because* the class was moved where the guard does not look, and
the suite is invisible to `make check`. The branch records the obligation
(`oracle/0000/evidence/2026-09-22-w0.9-jstg-fe235-r2/W0.3-GATE-WIRING.md`, which does
carry the exact target text — quoted below), which is the honest thing to do given that
ADR 0014 §7 and the wave plan make `Makefile` a single-owner W0.3 file. It is still the
class of defect the guard exists to prevent (I2-1/I3-5), and PREAMBLE rule (d) /
wave-plan §4 evidence rule (5) say a new test module must be run by a gate reachable
from `check`.

The recorded target text, verbatim from `W0.3-GATE-WIRING.md`:

```make
jstg-reader-check: ## W0.9 FE-2/3/5 Java reader/admission suite
	@$(MAKE) --no-print-directory jvm
	@$(PYTHON) -m unittest discover -s tests/jstg_reader -v
```

Mitigating: the test does **not** skip silently when the build is absent —
`test_reader_fe235.py:_ensure_jars` runs `make jvm` and raises
`AssertionError(f"make jvm failed: …")` on failure. No green-on-missing-build hole.

Confidence: **VERIFIED-BY-EXECUTION** (guard run, Makefile grepped).

Fix: land W0.3's `jstg-reader-check` in the same integration window, or have the
coordinator add it in the integration commit. Also worth widening
`test_gate_covers_all_suites` to `tests/*/test_*.py` in the W0.3 slice, so the next
suite cannot repeat this; that is the class, not the instance.

### J9R-3 — MEDIUM — FE-3's "Admission consults Features" is a discarded expression

`jvm/compiler/src/ghcjvm/compiler/Admission.java:122-126`:

```java
  public Verdict admitBind(Doc doc, Bind bind) {
    // FE-3: Doc.requires() is consulted so known-but-unsupported features stay
    // per-binding (ADR 0012 §8), not whole-document refusals.
    Features.unsupportedDeclared(doc.requires());
    Check c = new Check(doc, bind.binder().id());
```

The return value is thrown away. `Features.SUPPORTED` is `Set.of()`;
`Features.isSupported` and `Features.SUPPORTED` are referenced by no decision in
`Admission`, `Reader` or `Codegen` (grep: `Features.` appears at `Admission.java:125`
and `Reader.java:119-120` only). Deleting line 125 changes no behaviour.

FACT: every known-but-unsupported feature *is* refused per binding today, but by the
**pre-existing construct rules**, not by `Features`: `vec` by `Check.reps`, `ffi` and
`prim-call` by the `OpE` rule, `ticks` by `TickE` and the `ConRhs` rule, `profiling` by
`Check.ccs` (`refuse("profiling cost-centre stack")`), `rubbish` and `bignat` by
`Check.lit`. So FE-3 is implemented only in its *unknown-name, document-refusal* half
(`Reader.java:119-120`, which is correct and verified); the "known but unsupported →
per-binding" half is a restatement of what master already did, with a dead call added
to give `Doc.requires()` a caller. Nothing guards the invariant the comment asserts:
add a feature to `KNOWN` tomorrow with no refusing construct rule, and it compiles
silently.

Confidence: **CONFIRMED-BY-READING** (plus the executed evidence that the construct
rules, not `Features`, produce the refusals).

Fix (pick one, and say which in the completion record):
(a) delete line 125 and state plainly that construct rules carry the per-binding half; or
(b) make `Features` authoritative — one table mapping each `KNOWN \ SUPPORTED` name to
the construct predicate that must refuse it — with a test asserting the mapping is total.
Test either way: for each of the seven `KNOWN` names, a minimal document whose only
unsupported construct is that feature's, asserting the exact per-binding refusal text.

### J9R-4 — MEDIUM — the harness's "reader/validator agreement" check never runs the validator

`tests/jstg_reader/ReaderFe235Harness.java:221-258`, `readerValidatorAgreement`:

```java
      try {
        Doc d = Reader.read(Files.readAllBytes(p));
        if (d.requires().isEmpty()) {
          System.err.println("FAIL agreement: " + name + " has empty requires after read");
          failures++;
```

It reads five hard-coded file names and asserts only that `Reader.read` succeeds and
`requires()` is non-empty. The validator's verdict is assumed from the `pos.` /
`V2.5.pos.` naming convention; `jstg2/validate.py` is never invoked, and the check
covers 5 of 178 fixtures. The first review's "reader/validator divergence on five
requires-bearing fixtures" is therefore *fixed* but not *tested*: a future reader change
that refuses a validator-clean document, or accepts one the validator refuses on an
in-scope rule, passes this harness.

I ran the real cross-check myself (see "Tests run"): agreement holds on every in-scope
rule today.

Confidence: **CONFIRMED-BY-READING** (the property itself: VERIFIED-BY-EXECUTION by me,
not by the branch).

Fix: drive the comparison from `test_reader_fe235.py`, which already has a Python
process: for every file under `jstg2/fixtures`, run `python3 -m jstg2 FILE` and the
reader probe, and assert the accept/refuse decisions agree except on a short, explicitly
listed out-of-scope set (V2.5 feature exactness, V2.4 ordering, numeric range rules,
`primop` name emptiness, JSON-level V1.x byte rules). Assert the exclusion list is
non-empty *and* that removing any entry makes the test fail, so it cannot silently grow.

### J9R-5 — LOW — the reader now emits `V2.4` for half of rule V2.4

`Reader.java:117-121` refuses an unknown feature name with `V2.4:`; the same rule also
requires `requires` to be "sorted and without duplicates"
(`docs/spec/JSTG-V2.md:63-64`). Measured: `V2.4.neg.requires-unsorted.json` — reader
ACCEPT, validator REFUSE. Owning a rule id for one clause and silently accepting the
other is the kind of partial claim INV-TEST-002 polices. Either enforce ordering and
duplicates in the reader too (three lines), or name the split in the FE-3 record.

Confidence: **VERIFIED-BY-EXECUTION**.

### J9R-6 — LOW — a pre-existing untyped crash the slice leaves in place

`jstg2/fixtures/V5.1.neg.string-bytes-odd-length.json` through
`ghcjvm.compiler.Main` → **exit 1**,
`Exception in thread "main" java.lang.IllegalArgumentException: string length not even: 11`
(from `HexFormat.of().parseHex(...)`, `Reader.java` string-literal cases).

NOT a regression: `git show 1260b556:jvm/compiler/src/ghcjvm/compiler/Reader.java`
carries the identical `parseHex` calls at lines 213 and 268. It is, however, the item
`docs/research/CODEBASE-REVIEW-2026-09-21.md:160` records as "Untyped crashes on
malformed input (open since 2026-09-15): … FE-2, FE-5. The standalone compiler never
runs the validator, so reader gaps become exit 1 with a stack trace, outside the
documented exit contract." A slice that reports FE-2 closed while that instance stands
in the same function is a claim mismatch, not a new defect. Fix alongside J9R-1: wrap
both hex parses and refuse with `V5.1` / `V7.2`.

Confidence: **VERIFIED-BY-EXECUTION** (crash), **CONFIRMED-BY-READING** (pre-existing).

### J9R-7 — LOW — test class in a production package; a drift guard pinned to "nothing is supported"

`tests/jstg_reader/ReaderFe235Harness.java:2` declares `package ghcjvm.compiler;`, yet
every API it uses is public (`Admission`, `Admission.Verdict`, `Admission.admitBind`,
`Reader.read`, `Jstg.Doc/Item/BindGroup/Bind/Rep/Lit/Op`, `Features`). The package
declaration is unnecessary and puts a test class in a production package name at test
time (split package; it would break under JPMS or a sealed JAR).

`ReaderFe235Harness.java:76-79`:

```java
    if (Features.KNOWN.size() != 7 || Features.SUPPORTED.size() != 0) {
      System.err.println("FAIL FE-3: KNOWN/SUPPORTED feature set drift");
      failures++;
    }
```

`SUPPORTED.size() != 0` fails the day the first feature is implemented, for the wrong
reason. Pin the *contents* against the schema enum instead (read
`schemas/jstg-v2.schema.json` and compare `KNOWN` to
`properties.requires.items.enum`, which is the only drift that matters), and drop the
`SUPPORTED` clause.

Confidence: **CONFIRMED-BY-READING**.

### J9R-8 — LOW — dead loop left behind by the FE-5 refusal

`Reader.java:348-357`:

```java
      case "con": {
        List<Object> rawArgReps = arr(get(m, "arg_reps", "con"), "arg_reps");
        if (!rawArgReps.isEmpty()) {
          throw new Refused("V6.2: arg_reps must be empty in codegen-input STG");
        }
        List<List<Rep>> argReps = new ArrayList<>();
        for (Object r : rawArgReps) {
          argReps.add(reps(r));
        }
```

`rawArgReps` is provably empty past the throw, so the loop never runs and
`ConE.argReps` is always `List.of()`. Delete the loop (and consider dropping the
`ConE.argReps` component, which `Admission` and `Codegen` never read).

Confidence: **CONFIRMED-BY-READING**.

### J9R-9 — LOW — scope: four compiler files outside the wave plan's W0.9 owner list, two of them W0.8's working surface

The wave plan (§7, W0.9) names W0.9's owner as `docs/spec`, `schemas/`, `jstg2/`,
`frontend/`, `Reader.java`. The branch also edits `Admission.java`, `Jstg.java`,
`Codegen.java` and adds `Features.java`. The first review's J9-1/J9-2 made exactly that
unavoidable (per-binding admission with unchanged diagnostics cannot be done in
`Reader.java` alone), and the coordinator's task manifest lists these files, so this is
a recorded scope widening rather than a breach.

ADR 0014 §7 single-owner list is **not** breached: it names "`Codegen.java`'s ABI core"
and "`Primops.java`'s `Spec`", and the `Codegen.java` edit is entirely in the
link-manifest emitter (`Codegen.java:2353-2455` plus the new private `manifestRep`), not
in `Values`/`Frames`/`Calls`. The residual risk is practical: W0.8 owns the
`Admission` primop rule and is splitting `Codegen.java` into ten files, and this branch
adds a comment inside that primop rule (`Admission.java:376-378`). Serialize the two
integrations or have the coordinator own the merge.

Confidence: **CONFIRMED-BY-READING**.

### J9R-10 — LOW — latent link-manifest spelling change under an unchanged manifest `version`

`Codegen.java:2450-2454` (new):

```java
  /** Link-manifest spelling of a representation (scalars lowercased; vec keeps count/element). */
  private static String manifestRep(Rep r) {
    return r.kind() == Rep.Kind.VEC ? r.name() : r.diagnosticName();
  }
```

Where the parent wrote `vec` into `constructors[].field_reps`, `imports[].arg_reps` and
`bindings[].result_reps`, the tip writes `vec:N:E`, while `m.put("version", 1)` is
unchanged. No fixture produces such a manifest — verified: compiling
`jstg2/fixtures/pos.F4Vec-O1.json` yields a manifest containing no `vec:` spelling,
because a vec-carrying binding is always refused and a refused entry carries no reps,
and that fixture's `constructors`/`externals` tables contain no vec rep. So this is
latent, not observable today. `ghcjvm.rts.Linker.repCode` (`Linker.java:360-375`) throws
`IllegalArgumentException` for `vec` and for `vec:2:double` alike, so the Linker's
behaviour is unchanged. Note the spelling in the V3 contract document W0.9 still owes,
or revert `manifestRep` to `"vec"` until the contract says otherwise.

Confidence: **VERIFIED-BY-EXECUTION** (no producible instance), **CONFIRMED-BY-READING**
(the latent change).

### J9R-11 — LOW — no recorded failing-first evidence; the harness cannot compile against the parent

Wave plan §4 and AGENTS.md rule 4 want the regression proved failing from the recorded
parent. `oracle/0000/evidence/2026-09-22-w0.9-jstg-fe235-r2/` contains only
`W0.3-GATE-WIRING.md`; there is no parent-fail / fixed-pass transcript. The harness
*cannot* be compiled against `1260b556` — it references `Features`, `Jstg.Rep.Kind`,
`Rep.vecCount()`, `Op.conv()`, `ConRhs.ticks()` as a list — so an executed
failing-first for this harness is not available, which is a legitimate structural
limitation and should be said, not skipped.

Per-case parent behaviour, read from `git show 1260b556:…/Reader.java`
(CONFIRMED-BY-READING, each now refused at the tip):

| case | at `1260b556` | at `30755b50` |
|---|---|---|
| `requires: ["quantum"]` | accepted (`requires.add(str(o, "requires"))`, no check) | `V2.4` document refusal |
| non-empty `con.arg_reps` | read and ignored | `V6.2` refusal |
| `label` with `what: "code"` | `case "null-addr", "rubbish", "label" -> new Lit(l, null, null, null, null)` — `what` never read | `V7.2` refusal |
| `vec:01:int32` | `startsWith("vec:") -> Rep.VEC` | `V8.1` refusal |
| unknown tick kind / empty `ticks` | accepted, binding refused later | `V6.1` / `V5.4` refusal |
| `foreign` / `primcall` missing or extra keys | accepted (`label` optional, nothing else read) | `V6.3` refusal |

Fix: record that table, with the exact parent source lines, in the completion evidence.

### Not a finding — J9-1 and J9-2 are closed, verified by execution

Because the worktree has no `.cache` and no frontend build product, the GHC-dependent
gates (`tests.e2e.*`, `tests.goal0005.test_negative`) **cannot** be run here, and the
PREAMBLE forbids building them. I verified the same property on the substrate those
tests exercise, using a **frontend-produced** FFI document
(`jstg2/fixtures/pos.F1Ffi-O1.json`, real `ccall` static + dynamic ops):

```
compile: java … ghcjvm.compiler.Main --jar f1.jar pos.F1Ffi-O1.json   ->  exit 0
manifest F1Ffi.link.json:
  refused {"…","name":"cAbs",…}    :: foreign operation abs
  refused {"…","name":"callDyn",…} :: field of GHC.Internal.Ptr.FunPtr representation addr is not supported
link:    java … ghcjvm.rts.Main --link-only f1.jar F1Ffi.cAbs 0        ->  exit 3
         ghc-jvm: link refused: reachable binding F1Ffi.cAbs is refused: foreign operation abs
```

- **J9-1 closed.** The compile phase exits 0 and the refusal is recorded per binding;
  `Linker.java:170-171` refuses only a *reachable* refused binding, so an unreached
  foreign binding still compiles and links — the ADR 0012 §8 contract
  `tests/e2e/fixtures/review-1215/R1Unreached` pins. At the first attempt's tip the
  document was refused at read time and the compile step failed.
- **J9-2 closed.** `scripts/ghc_jvm.py:159-167` maps a non-zero compiler to status 4 and
  a non-zero linker to status 5; the refusal text now reaches the `link` step unchanged,
  and `scripts/goal0005_negative.py:216` matches `expect["diagnostic"]` as a substring of
  the tool output, so `N03CCall.entry is refused: foreign operation llabs` is satisfied by
  `link refused: reachable binding N03CCall.entry is refused: foreign operation llabs`.
  The four EXPECT files are untouched by the branch (`git diff --name-only` lists no
  `oracle/*/corpus` path) and the diagnostic construction is unchanged
  (`Admission.java:379`, `refuse(op.op().k() + " operation " + op.op().name())`), with
  `<dynamic>` still produced for a dynamic target (`Reader.java:433-436`).
- Residual uncertainty (labelled): I did not execute `tests.e2e.test_compiler_regressions`
  or the N03 negative driver. The inference rests on (i) the executed evidence above and
  (ii) the reader's new `exactKeys` sets matching the schema and the real producer's
  output exactly (next section). A coordinator-side run of
  `make jvm && python -m unittest tests.e2e.test_compiler_regressions tests.e2e.test_execution`
  plus the N03 negative driver, in a worktree that has the frontend, remains owed.

### Not a finding — FE-2 allowed-value sets match the schema exactly

`Reader.java:72-80`, and the schema `$defs` of `schemas/jstg-v2.schema.json`:

```java
  private static final Set<String> TICK_KINDS = Set.of("prof", "hpc", "breakpoint", "source");
  private static final Set<String> CONV = Set.of("ccall", "capi", "stdcall", "prim", "javascript");
  private static final Set<String> SAFETY = Set.of("safe", "interruptible", "unsafe");
  private static final Set<String> LABEL_WHAT = Set.of("function", "data");
  private static final Set<String> VEC_ELEMENTS =
      Set.of("int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64", "float", "double");
```

| field | reader | schema | agree |
|---|---|---|---|
| tick kind (`tick` expr and `con.ticks`) | `TICK_KINDS` | `$defs.tickKind` enum | yes |
| `foreign.conv` | `CONV` | `$defs.conv` enum | yes |
| `foreign.safety` | `SAFETY` | `$defs.safety` enum | yes |
| `label.what` | `LABEL_WHAT` | `$defs.lit` label branch enum | yes |
| vec count/element | `VEC` pattern | `$defs.rep` pattern | yes (count bound: see J9R-1) |
| `con.ticks` non-empty | `V5.4: ticks must be non-empty` | `minItems: 1` | yes |
| `foreign` static keys | `exactKeys(op, {conv, is_function, k, label, safety, target})` | `$defs.op` static branch `required` + `additionalProperties:false` | yes |
| `foreign` dynamic keys | `exactKeys(op, {conv, k, safety, target})` | dynamic branch | yes |
| `primcall` keys | `exactKeys(op, {k, label, unit})` | primcall branch | yes |
| `rubbish.reps` | `reps(get(m, "reps", "rubbish"))` (required) | `required: ["l","reps"]` | yes |
| `label.name` | `str(get(m, "name", "label"), "name")` (required) | `required: ["l","name","what"]` | yes |

And the real producer's output matches those key sets: `pos.F1Ffi-O1.json` carries
`{"conv":"ccall","is_function":true,"k":"foreign","label":"abs","safety":"unsafe","target":"static"}`
and `{"conv":"ccall","k":"foreign","safety":"safe","target":"dynamic"}`;
`pos.F3PrimCall-O1.json` carries `{"k":"primcall","label":"stg_jstgFixturePrim","unit":"main"}`.

### Not a finding — FE-3's feature set has no drift across the three sources

`Features.KNOWN` = `Features.KNOWN_LIST` = `{bignat, ffi, prim-call, profiling, rubbish,
ticks, vec}` (`Features.java:26-35`); `docs/spec/JSTG-V2.md:63-72` table lists the same
seven; `schemas/jstg-v2.schema.json:58-62` `properties.requires.items.enum` lists the
same seven in the same order. `jstg2/validate.py` holds no separate name list — it
derives features from constructs (`validate.py:473` `def feature`, `:501`/`:504` the
V2.5 messages) and gets the enum from the schema, so there is nothing to drift.
`patches/ghc/jstg/features.py:37 SUPPORTED_FEATURES` is the **v1 adapter-bundle** policy
(magic `GHC-JVM-ADAPTER-BUNDLE-v0`, `REQUIRE_KEYS`, `R2.6` refusals) — a different
format, correctly described as such in `Features.java`'s javadoc. Verified by reading
both.

`Doc.requires()` now has a caller (`Admission.java:125` and `Reader.java:119`), which is
the letter of J9-5; see J9R-3 for the substance.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | author and committer exactly `Moritz Angermann <moritz@zw3rk.com>` on both commits; no tool attribution | **PASS** — `git log --format` shows both fields for `3c2a072b` and `30755b50`; no `Co-authored-by`, `cursoragent`, "generated by" anywhere in either message |
| (b) | no `MANIFEST.json` / `SHA256SUMS` / `goals/` / `state/` / `docs/adr/` / `*FREEZE*` / AC-STATUS / `oracle/*/expected` / thresholds / allowlists / `NORMATIVE_DOCS` | **PASS** — 9 changed files, none matches; `oracle/` touches are two new evidence files under `oracle/0000/evidence/` only |
| (c) | SPDX on new `.java`/`.py`; `.md` per the docs convention | **PASS** — `Features.java:1`, `ReaderFe235Harness.java:1`, `test_reader_fe235.py:1` all carry `SPDX-License-Identifier: Apache-2.0`; `tests.foundation.test_spdx_headers` passes (4/4). The two new `.md` under `oracle/0000/evidence/` carry none, matching the existing precedent (`2026-09-22-w0.1-independent-review/REVIEW.md` has none either); the SPDX guard scopes `.py/.hs/.java` |
| (d) | every new test module / Java test class run by a gate reachable from `check`; no silent skip on a missing build | **FAIL** — J9R-2. No silent-skip hole: `_ensure_jars` runs `make jvm` and asserts |
| (e) | no test hooks in production classes; case counts are distinct behaviours | **PASS with a note** — `Features.java` is a genuine production concern, not a hook. The harness's cases are distinct behaviours (FE-3 ×4, FE-5 ×2, FE-2 ×8, per-binding admission ×1, agreement ×5), not loop padding; but they aggregate into **one** `unittest` case, and `readerValidatorAgreement` is a weaker check than its name (J9R-4) |
| (f) | commits small, coherent, buildable, one concern each | **PASS with a note** — `3c2a072b` carries FE-2 + FE-3 + FE-5 + the `Rep` enum→class refactor + the `Codegen` adaptation. The `Rep` change couples them, so splitting would produce non-buildable commits; acceptable. `30755b50` is documentation only |
| (g) | `Goal-0005-Category:` trailer on `jvm/rts` or `jvm/compiler` commits | **PASS** — `3c2a072b` touches `jvm/compiler` and carries `Goal-0005-Category: none`. `tests/goal0005/test_order.py:106` accepts `none`; the wave plan says "`none` when not corpus", and no corpus case or expectation changes, so `none` is correct. Note the freeze's own declared bound (`test_order.py:18`): "a `none` trailer on a lowering change is visible only to review" — a reviewer scanning for commits that touch the N03 code path will not find this one from its trailer. `30755b50` touches no lowering path and carries the trailer anyway (harmless) |
| (h) | no absolute machine paths or secrets in committed evidence beyond the existing convention | **PASS** — `W0.3-GATE-WIRING.md` has 0 occurrences of `/Users/angerman`; the committed `REVIEW.md` has 1, against 3 in the already-committed `2026-09-22-w0.1-independent-review/REVIEW.md`. No secrets |
| (i) | stayed inside the file allowlist; did not do another WP's work | **PARTIAL** — J9R-9. Four compiler files beyond the wave plan's W0.9 list, required by the first review's blockers and listed in the coordinator's task manifest; ADR 0014 §7 not breached; no W0.3 Makefile edit (correctly deferred), no W0.8 ABI-core edit |
| extra | committed `REVIEW.md` byte-identical to the scratchpad copy | **PASS** — both SHA-256 `2abfaf11b5a8c3dc6d9b80a31c48ba5b7e165893e2d79b50b2191c3f22f6b903`; `diff -q` reports identical |
| extra | whitespace / linearity | **PASS** — `git diff --check 1260b556..30755b50` clean (rc 0); two commits, linear, no merge |
| extra | worktree clean after review | **PASS** — `git status --porcelain` empty |

## Tests run

All in `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.9-jstg-fe235-r2`. The devshell's
JDK is `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3` (confirmed by
`nix develop --command bash -c 'echo $JAVA_HOME'`) and is the `java`/`javac` already on
`PATH`, and `python3` is 3.12.14 in both, so the runs below are equivalent to devshell
runs without paying a devshell evaluation.

| command | outcome |
|---|---|
| `python3 -m unittest discover -s tests/jstg_reader -v` (the branch's own suite) | **OK, Ran 1 test** in 43.3 s — one `unittest` case wrapping the Java harness |
| `python3 -B -m unittest tests.jstg_reader.test_reader_fe235` | **OK, Ran 1 test** in 37.3 s |
| `java … ghcjvm.compiler.ReaderFe235Harness jstg2/fixtures` (harness run directly, compiled into the scratchpad with `javac --release 25`) | **exit 0**, `ok ReaderFe235Harness`, with 8 `ok` lines printed; 0 failures |
| `python3 -m unittest tests.foundation.test_java_test_classes_are_gated tests.foundation.test_gate_covers_all_suites tests.foundation.test_no_test_hides_after_main tests.foundation.test_spdx_headers tests.foundation.test_documented_suite_counts -v` | **OK, Ran 16 tests** in 37.8 s. `test_java_test_classes_are_gated` passes — see J9R-2 for why that is not reassurance |
| `python3 -B -m unittest tests.goal0005.test_order` (trailer/order rule over git history: 6 controls) | **exit 0**, 6 cases |
| `python3 -B -m unittest tests.goal0005.test_order.OrderTest.test_this_repository_meets_the_order_rule -v` (the real history sweep, run alone) | **OK, Ran 1 test** in 489.9 s — the branch's trailers satisfy freeze §7.4 |
| **Reader/validator sweep (mine, not the branch's):** a 20-line `ReaderProbe` compiled into the scratchpad calling `Reader.read` per file, versus `python3 -m jstg2 FILE`, over **all 178 fixtures** under `jstg2/fixtures` (181 entries less `INDEX.json`, `PROVENANCE.json` and the `src/` directory) | Reader: 114 ACCEPT, 63 REFUSE, 1 CRASH. Validator: 20 ACCEPT, 158 REFUSE. **On every rule in FE-2/FE-3/FE-5 scope the two agree** — all 20 positives ACCEPT/ACCEPT (including `pos.F1Ffi-O1`, `pos.F3PrimCall-O1`, `pos.F4Vec-O1`, `V2.5.pos.synthetic-label-only-ffi`, `V2.5.pos.synthetic-ticks-profiling-rubbish-bignat`, the five the first review flagged as divergent), and REFUSE/REFUSE on `V2.4.neg.unknown-feature`, `V5.4.neg.{empty-ticks,unknown-tick-kind,con-missing-ccs}`, `V6.1.neg.{unknown-tick-kind,con-expression-missing-arg-reps}`, `V6.2.neg.{arg-reps-single,arg-reps-one-per-argument,arg-reps-not-array}`, `V6.3.neg.{foreign-unknown-convention,dynamic-foreign-with-label,static-foreign-missing-label,primcall-missing-unit}`, `V8.1.neg.{unknown-rep,vec-unknown-element,vec-count-leading-zero,reps-not-array,prim-alternative-rep}`. The 96 reader-ACCEPT / validator-REFUSE rows are all out of scope by design (V2.5 feature exactness, V2.4 ordering, V3.x identity, V4.x scoping, V7.2 numeric ranges, V9.x tables — the validator is the independent judge the driver runs first); the one CRASH is J9R-6 |
| **Exit-contract probes (mine):** `ghcjvm.compiler.Main --jar … DOC` on 5 documents | `V6.2.neg.arg-reps-single.json` → **exit 3**, `V6.2: arg_reps must be empty in codegen-input STG` (FE-5 reachable from the standalone `Main` path ✔); `V2.4.neg.unknown-feature.json` → **exit 3**, `V2.4: feature threads is not one of [bignat, ffi, prim-call, profiling, rubbish, ticks, vec]`; `vec:4:int32` → exit 0 with per-binding `argument representation vec is not supported`; `vec:2147483648:int32` and `vec:99999999999999999999:int32` → **exit 1 + stack trace** (J9R-1); `V5.1.neg.string-bytes-odd-length.json` → **exit 1 + stack trace** (J9R-6) |
| **Per-binding / reachability probe (mine):** compile `pos.F1Ffi-O1.json`, then `ghcjvm.rts.Main --link-only` with three entries | compile exit 0; manifest records `cAbs :: foreign operation abs` as `kind: refused`; link with entry `F1Ffi.cAbs` → exit 3 `link refused: reachable binding F1Ffi.cAbs is refused: foreign operation abs` (→ driver status 5, phase `link`) |

`tests.goal0005.test_order` was run in two parts because its repository sweep does a
`git merge-base` per post-freeze commit and takes over eight minutes: the six controls
first, then `test_this_repository_meets_the_order_rule` alone (**OK**, 489.9 s). Both
green, so the `Goal-0005-Category` rule of freeze §7.4 holds at the tip. I also checked
the trailer by hand against `test_order.py:101-107`.

**Not run, and owed to the coordinator side** (no `.cache`, no frontend product in this
worktree; PREAMBLE forbids the build):
`make jvm && python -m unittest tests.e2e.test_compiler_regressions tests.e2e.test_execution`
and the N03 negative driver (`scripts/goal0005_negative.py` via `tests/goal0005/`).
Those are the only checks that would turn the J9-1/J9-2 inference above into direct
evidence.
