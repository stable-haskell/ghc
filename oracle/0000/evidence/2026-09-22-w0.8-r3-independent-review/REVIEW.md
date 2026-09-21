# W0.8-r3 independent adversarial review (prefix A8T)

Target: branch `agent/grok/w0.8-compiler-abi-r3`, tip `e3a33719`, base `c9f358ae` (current master,
which carries W0.3-r3 and W0.9-r2).
Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.8-compiler-abi-r3` — read-only throughout;
no repository tree was modified. Every build, mutation and probe lived in the session scratchpad,
built from `git archive` exports of `e3a33719` and `c9f358ae`.
Prior rounds: `W0.8-REVIEW.md` (A8, tip `e082e0b5`, DO-NOT-INTEGRATE);
`W0.8-R2-REVIEW.md` (A8R, tip `c8d04ddf`, INTEGRATE-WITH-FOLLOW-UPS);
verdict `coord/verdicts/W0.8-c8d04ddf.md` with two must-precede items A8R-1 and A8R-2.

---

## VERDICT: INTEGRATE-WITH-FOLLOW-UPS — nothing must precede integration

Both must-precede items are **closed, and I closed them by execution, not by reading**.

- **A8R-1 CLOSED.** The branch is recreated on `c9f358ae`; `VOID` is ported onto W0.9's `Rep`
  *class*; both new rep rules now compare by value (`Objects.equals`). I proved the difference
  matters: with the `vec` feature forced on in a scratch copy, a Spec whose `argRep` is
  `Rep.vec(2,"int32")` **admits** a document binder carrying a *distinct but equal* `vec(2,"int32")`
  under the tip's `Objects.equals`, and **refuses it absurdly** — `expects vec:2:int32, got
  [vec:2:int32]` — when I put r2's `!=` back. The whole export compiles under
  `javac --release 25 -Xlint:all -Werror` with zero diagnostics, `CompilerAbiCheck` is 30/30
  EXIT 0, the digest pin is real, the 48-document byte-identity result reproduces unchanged,
  and `test_order` is 7/7.
- **A8R-2 CLOSED.** Freeze §2.1 now reads `Int64# / Word64# -> INT64 / WORD64`; I re-derived all
  240 Spec rows against `primops/generated/table.tsv` under the corrected bridge and got **zero**
  name, arity, result-count or representation disagreements. Exactly **40** rows carry
  `INT64`/`WORD64`, matching A8R-2's stated blast radius. `Primops.java` is byte-identical between
  `c8d04ddf` and `e3a33719`, so the pinned digest never had to move — which upgrades the r2
  review's INFERENCE on that point to VERIFIED-BY-EXECUTION.

A8-1 is also closed for real now: master carries W0.3-r3's `compiler-test` target, `make -n
compiler-test` in the worktree shows it compiling `jvm/compiler/test` and running
`CompilerAbiCheck`, `check` lists `compiler-test`, and
`tests.foundation.test_java_test_classes_are_gated` is 4/4 green at this tip.

The follow-ups below are all things a later WP should carry. The one I would most like the
coordinator to look at before pressing the button is **A8T-1**: four of the seven commits do not
compile `jvm/compiler/test`, so `make check` is red at four points inside this range. That is
history hygiene (rule 2), not tip behaviour — the tip is green — so I do not make it blocking.

**Follow-ups (assign; none blocks this batch):**

1. **A8T-1 (MEDIUM)** — four of seven commits fail `javac` on the test source set; `make check`
   would be red at each. Squash or fold the port before integration if the coordinator wants a
   bisectable range; otherwise record it.
2. **A8T-2 (MEDIUM, latent)** — the PR-3/PR-7 block runs for `foreign` and `primcall` operations
   too. The day `ffi` or `prim-call` enters `Features.SUPPORTED`, `Primops.spec(<label>)` throws
   an unchecked `IllegalArgumentException` instead of refusing. Assign to W1.10 / W2.6.
3. **A8T-3 (LOW)** — `Rep.scalarNamed` gained `case "void"`, a spelling JSTG spec V8.1 does not
   define. Inert today; it is a spec-vocabulary widening made by W0.8 in a file W0.9 owns.
4. **A8T-4 (LOW)** — the new PR-7 refusals speak **UPPERCASE** Spec names while every other
   Admission refusal speaks lowercase. Deliberate, but the freeze document does not say so.
5. **A8T-5 (LOW)** — the PR-3 multi-binder rule is **vacuous over all 48 documents** I compiled;
   the r2 review's claim that it is "traversed rather than vacuous" is wrong and is now committed
   as oracle evidence. PR-7's exact-rep rule, by contrast, is traversed 153 times.
6. Carried from r2, still open and unchanged at this tip: **A8R-3** (public `putTestSpec` /
   `removeTestSpec` on a production class), **A8R-4** (the void lane still has no *committed*
   test that reaches `Codegen` — `CompilerAbiCheck` only checks the slot-count arithmetic; my
   probe below shows the real path works, so this is a coverage gap, not a defect),
   **A8R-8** (`check-abi.sh` is now a redundant third build path: `make compiler-test` on master
   does the same job — retire it).

No CRITICAL and no HIGH findings. No attribution, SPDX, trailer, protected-path, MANIFEST or
oracle-expectation finding.

---

## Findings

### A8T-1 (MEDIUM) — four of the seven commits do not build

FACT, VERIFIED-BY-EXECUTION. I exported each commit and ran the three-stage
`javac --release 25 -Xlint:all -Werror` build (rts, compiler src, compiler test):

```text
9ee04bbb rts=0 compiler=0 test=-      (no test dir yet)
457007bf rts=0 compiler=0 test=-      (no test dir yet)
897590ea rts=0 compiler=0 test=1  <-- breaks here
96a0e9bc rts=0 compiler=0 test=1
e09c2ca4 rts=0 compiler=0 test=1
b24581af rts=0 compiler=0 test=1
e3a33719 rts=0 compiler=0 test=0  <-- repaired only at the tip
```

The error at `jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java:107` (and `:132` after
`e09c2ca4`) is:

```text
error: constructor Op in record Op cannot be applied to given types;
        new OpE(new Op("primop", "+#"),
                ^
  required: String,String,String,String,String,String,Boolean
```

Cause: `897590ea` is a verbatim cherry-pick of the r2 commit, written against r2's two-field
`Jstg.Op`; master's W0.9-r2 `Op` has seven components. Only `e3a33719` ports it.

Failure scenario: master now runs `compiler-test` from `check` (W0.3-r3). Anyone bisecting a
compiler regression across this range with `make check` gets four false failures, and rule 2
("small, coherent, **buildable** commits") is not met at four of seven points. The production
source set `jvm/compiler/src` builds at every commit, so nothing else is affected.

Suggested fix: fold `e3a33719`'s `CompilerAbiCheck` hunks into `897590ea` (and the second batch
into `e09c2ca4`) when recreating, or squash `897590ea..e3a33719`. Test: the per-commit build loop
above, as a coordinator pre-integration step for any cherry-picked branch.

### A8T-2 (MEDIUM, latent) — the primop Spec lookup runs for `foreign` and `primcall` too

`jvm/compiler/src/ghcjvm/compiler/Admission.java:405-416` at the tip — FACT:

```java
          switch (op.op().k()) {
            case "foreign" -> needFeature("ffi", "foreign operation " + op.op().name());
            case "primcall" -> needFeature("prim-call", "primcall operation " + op.op().name());
            case "primop" -> {
              if (!Primops.supported(op.op().name())) {
                refuse("primop " + op.op().name() + " is not supported");
              }
            }
            default -> refuse(op.op().k() + " operation " + op.op().name());
          }
          // PR-3 / PR-7: Spec is the sole arity, result-count, and lane source.
          Primops.Spec spec = Primops.spec(op.op().name());
```

`needFeature` returns normally when `Features.isSupported(feature)` — it only refuses while the
feature is unimplemented. `Features.SUPPORTED` is `Set.of()` today, so every `foreign` /
`primcall` still refuses first and the next line is unreachable. The moment W2.6 or W1.10 adds
`"ffi"` or `"prim-call"` to `SUPPORTED`, control reaches `Primops.spec(<C symbol or label>)`,
which is:

```java
  public static Spec spec(String name) {
    Spec s = SPECS.get(name);
    if (s == null) {
      throw new IllegalArgumentException("unsupported primop " + name);
    }
```

Failure scenario: the first FFI document compiled after the feature flips crashes the compiler
with an unchecked `IllegalArgumentException: unsupported primop malloc` escaping `Main.run`
(not one of the three caught types), instead of producing a typed per-binding refusal. A freeze
document that says "Spec is the sole arity, result-count, and lane source" for *primops* has
quietly become a claim about every operation kind.

Confidence: **CONFIRMED-BY-READING** for the crash; **VERIFIED-BY-EXECUTION** that it is
unreachable today (`Features.SUPPORTED = Set.of()`, and every `foreign`/`primcall` document in
the 48 I compiled refuses at `needFeature`).

Suggested fix: move the PR-3/PR-7 block inside `case "primop"`. Tests: (−) a `foreign` OpE with
`ffi` in `SUPPORTED` must not throw; (+) it must still reach the FFI path or a typed refusal.

### A8T-3 (LOW) — `Rep.scalarNamed` learned a rep spelling the spec does not define

`jvm/compiler/src/ghcjvm/compiler/Jstg.java:112` — FACT (added by `e09c2ca4`):

```java
        case "double" -> DOUBLE;
        case "void" -> VOID;
        default -> throw new IllegalArgumentException("not a scalar representation: " + lower);
```

`docs/spec/JSTG-V2.md` V8.1 lists sixteen scalar `REP` names and `vec:<count>:<element>`; `void`
is not among them, and "An empty `REPS` is a zero-width value" is the spec's encoding.

Inert today, two gates deep: `Reader.rep()` has its own switch without `"void"`, and the only
caller, `Admission.argReps`, reaches `scalarNamed` solely for `number` literals whose `type` was
already restricted by `Admission.lit()` to the int/word set. So no document can produce `VOID`.
Confidence: **CONFIRMED-BY-READING**.

Why it is worth a line: `Jstg.java` is the JSTG model, W0.9's territory, and this is the only
name→`Rep` factory. A later reader change that routes document rep strings through `scalarNamed`
would silently admit a rep the spec forbids. Suggested fix: drop the case, or comment that it is
Spec-internal and must never be reachable from a document; test: a negative fixture with
`"reps": ["void"]` must refuse with V8.1.

(Adjacent, **pre-existing on master, not this branch's**: `argReps` calls
`Rep.scalarNamed(la.lit().type())`, which throws `IllegalArgumentException` for `bignat` — a
literal type `lit()` admits once the `bignat` feature is enabled. The branch adds a second call
path into that latent throw, so it is worth fixing in the same edit.)

### A8T-4 (LOW) — two spellings of the representation vocabulary in one diagnostic stream

`Admission.java:631` (new) versus `Admission.java:800` (pre-existing) — FACT:

```java
    private static List<String> repNames(List<Rep> reps) {
      return reps.stream().map(Rep::name).toList();          // INT, DOUBLE, vec:2:int32
    }
...
  private static List<String> names(List<Rep> reps) {
    return reps.stream().map(r -> r.kind() == Rep.Kind.VEC ? r.name() : r.diagnosticName()).toList();
  }                                                          // int, double, vec:2:int32
```

Measured at the tip (VERIFIED-BY-EXECUTION), the same module can emit both
`primop +# argument 0 expects INT, got [DOUBLE]` and `result representation double is not
supported`. The choice is deliberate — `e3a33719`'s message says "keep exact-Rep diagnostics in
uppercase Spec names so planted negatives still match freeze wording", and it is the right call,
because master's `Rep.toString()` is lowercase and an unported r2 would have silently changed the
r2-recorded refusal text. But the freeze document does not record the convention, so the next
author has a coin to flip. Suggested fix: one sentence in freeze §3 saying Spec-lane diagnostics
use Spec (uppercase) names and feature/shape diagnostics use spec (lowercase) names.

### A8T-5 (LOW) — the PR-3 multi-binder rule is vacuous on the whole corpus, and the committed r2 review says otherwise

FACT, VERIFIED-BY-EXECUTION. Across the 48 documents I compiled, there are exactly **three**
`multi` alternatives whose scrutinee is a primop `OpE`, all in `jstg2/fixtures/pos.F2Lits-O1.json`:

```text
pos.F2Lits-O1.json  newByteArray#            supported by Spec: False
pos.F2Lits-O1.json  copyAddrToByteArray#     supported by Spec: False
pos.F2Lits-O1.json  unsafeFreezeByteArray#   supported by Spec: False
```

The rule is guarded by `&& Primops.supported(op.op().name())`, so all three are skipped. Eight
documents contain a `multi` alternative at all; in the other five the scrutinee is not a primop,
which the rule also skips. So PR-3's binder-count rule is exercised **only** by
`CompilerAbiCheck.refuseMultiBinderMismatch` and by the r2 reviewer's synthetic document.

The r2 review, now committed unchanged at
`oracle/0000/evidence/2026-09-22-w0.8-r2-independent-review/REVIEW.md`, states: "Six of the 32
corpus documents contain a `multi` alternative, so the new PR-3 rule is traversed rather than
vacuous". The premise is right and the conclusion does not follow — those six are `multi` over
non-primop scrutinees. Recording the correction here rather than asking for the evidence copy to
be edited: it is a byte-identical record of what that reviewer wrote, and that is its value.

The corresponding measurement for PR-7 is good news and I did not find it stated anywhere:
**153** primop `OpE` sites across **36** of the 48 documents name a primop that *is* in Spec, so
the exact arg/result rep rules are traversed 153 times and refuse nothing GHC emits.

---

## Verification I ran

### A8T-V1 — build and gate from the export

| step | result |
|---|---|
| `javac --release 25 -Xlint:all -Werror`, `jvm/rts/src` | clean |
| same, `jvm/compiler/src` | clean |
| same, `jvm/compiler/test` | clean |
| `java … ghcjvm.compiler.CompilerAbiCheck` | **30 `ok` lines, 0 FAIL, EXIT 0** |
| same three stages on base `c9f358ae` | clean (no test dir on base) |

### A8T-V2 — where the two rep rules compare, and a vec pair equal by value

Tip, `Admission.java:427-432` and `:625-628` — FACT, both by value:

```java
            Rep have = op.resultReps().get(i);
            Rep want = spec.resultReps().get(i);
            if (!Objects.equals(have, want)) {
              refuse("primop " + op.op().name() + " result " + i + " expects " + want.name()
                  + ", got " + have.name());
...
      if (have.size() != 1 || !Objects.equals(have.get(0), want)) {
        refuse("primop " + name + " argument " + i + " expects " + want.name()
            + ", got " + repNames(have));
```

`Jstg.Rep.equals` compares `kind`, `vecCount` and `vecElement`, so equality is by value for every
`Rep` including vec. The third comparison in the new code, `if (have != want)` at
`Admission.java:459`, is an `int` comparison of binder counts, not a `Rep` comparison — I checked.

Vec reps are not constructible into these paths today (`Features.SUPPORTED` is empty, so
`reps()` sends every vec to `needFeature("vec")` first). To make the question answerable I built
two scratch variants of the tip with `SUPPORTED = Set.of("vec")`, one with the tip's
`Objects.equals` and one with r2's `!=` restored, installed a `__test_vec_id#` Spec whose
`argRep` is `Rep.vec(2,"int32")`, and passed a **distinct** `Rep.vec(2,"int32")` object on the
binder:

```text
identity specVec==docVec : false
value    .equals         : true
--- value equality (tip):
matching vec lane   -> ADMITTED
mismatched vec lane -> refused: primop __test_vec_id# argument 0 expects vec:2:int32, got [vec:4:int32]
--- reference identity (r2's form):
matching vec lane   -> refused: primop __test_vec_id# argument 0 expects vec:2:int32, got [vec:2:int32]
mismatched vec lane -> refused: primop __test_vec_id# argument 0 expects vec:2:int32, got [vec:4:int32]
```

That is A8R-1's exact hazard, reproduced and shown fixed. VERIFIED-BY-EXECUTION.

### A8T-V3 — A8R-2: §2.1 against the code, all 240 rows

Method: dump `name / arity / results / argReps / resultReps / argSlots / resultSlots` from the
tip's own `Primops.names()` (excluding `__test_*`); join against `primops/generated/table.tsv` on
master keeping the rows marked `implemented`; map GHC surface tokens with freeze §2.1 exactly as
written at the tip.

| comparison | result |
|---|---|
| rows each side | 240 and 240 |
| names in one and not the other | 0 |
| arity disagreements | 0 |
| result-count disagreements | 0 |
| representation disagreements | 0 |
| GHC surface tokens across implemented rows | 13, all mapped by §2.1 |
| rows carrying `INT64` or `WORD64` | 40 |
| `narrow*` rows taking §2.1's wide-result exception | 6 |

The only §2.1 rows the join needs beyond the obvious ones are `Char# -> WORD` (also stated in
§2 prose) and the wide `narrow*` results, both documented. Digest: `Primops.java` is byte-identical
between `c8d04ddf` and `e3a33719`, `SPEC_INVENTORY_DIGEST` is unchanged at
`be51729e…bce554`, and `CompilerAbiCheck`'s recomputation matches it at the tip, so the pin
survived the `Rep` redesign — VERIFIED-BY-EXECUTION, replacing the r2 review's INFERENCE.

### A8T-V4 — the digest pin still fails on a rep change

I copied the export, changed `int2Double#`'s `argReps` from `INT` to `WORD`, and rebuilt:

```text
FAIL spec: inventory digest: got 2014c48e5337c5af46a1f01337460e376ac01819d108b5c8b3d4eaf189798037
…
failed: [spec: inventory digest]
EXIT=1
```

One representation change on one of 240 rows turns the gate red. VERIFIED-BY-EXECUTION.

### A8T-V5 — A8-2 and A8-3 are still typed refusals, with the recorded wording

Same synthetic bindings run against **both** compilers. Master `c9f358ae` admits every one of
them; the tip refuses every one of them:

| case | base `c9f358ae` | tip `e3a33719` |
|---|---|---|
| `DOUBLE` local into `+#` | ADMITTED | `primop +# argument 0 expects INT, got [DOUBLE]` |
| `FLOAT` local into `+#` | ADMITTED | `primop +# argument 0 expects INT, got [FLOAT]` |
| `INT8` local into `+#` | ADMITTED | `primop +# argument 0 expects INT, got [INT8]` |
| `result_reps=[DOUBLE]` on `+#` | ADMITTED | `primop +# result 0 expects INT, got DOUBLE` |
| `result_reps=[LIFTED]` on `+#` | ADMITTED | `primop +# result 0 expects INT, got LIFTED` |
| `multi` alt, two binders over `+#` | ADMITTED | `primop +# multi alternative has 2 binders, expected 1 results` |

The strings are **character-for-character** the ones the r2 review recorded (modulo the argument
index it happened to choose). That is what `e3a33719`'s `name()` / `repNames()` change buys: under
master's `Rep`, `toString()` is lowercase (`Rep.INT.toString()` prints `int`), so an unported r2
would have silently rewritten every one of these to lowercase and broken
`CompilerAbiCheck`'s `contains("INT")` assertions. VERIFIED-BY-EXECUTION.

### A8T-V6 — the void lane, end to end on the rebased tip

A `__test_void_state#` row `Spec(2, 2, [VOID, INT], [INT, VOID])`, admitted and driven through
`Codegen.compile()` with an emitter that records what it is handed:

```text
arity=2 results=2 argSlots=1 resultSlots=1
admit(void in void position)   -> ADMITTED + code-generated
admit(INT in void position)    -> refused: primop __test_void_state# argument 0 expects void (State#), got [INT]
emitter called=true argSlots=[2] resultSlots=[4]
```

`argSlots=[2] resultSlots=[4]` — identical to the r2 review's result, one slot each, the void
positions elided. VERIFIED-BY-EXECUTION. This is a *reviewer's* probe again: `CompilerAbiCheck`
still only asserts `s.argSlots() == 1 && s.resultSlots() == 1` on a locally built record and never
calls `Codegen`, so A8R-4 remains open.

### A8T-V7 — byte identity, master versus tip, 48 documents

Method as in the r2 review: `javac -Werror` both exports, run `ghcjvm.compiler.Main --jar` from
each over the same document, `cmp` the JARs (built sorted, fixed entry times, no manifest, so
byte-comparable), and also diff stderr. Corpus: the 16 tracked `jstg2/fixtures/pos.*.json` plus
the 32 GHC-captured Goal 0005 documents from `.build/corpus-jstg`, which are still stale
(pre-`interface`/`profile` key set) and which I re-enveloped in the scratchpad with a canonical
`profile` block and a computed `interface` hash, re-serialised canonically. Only those two
envelope keys are mine.

| corpus | documents | JARs identical | JARs differing | exit-status changes | non-zero on both |
|---|---|---|---|---|---|
| `jstg2/fixtures/pos.*.json` | 16 | 15 | 0 | 0 | 1 |
| Goal 0005 corpus via `.build/corpus-jstg` | 32 | 32 | 0 | 0 | 0 |
| total | 48 | 47 | 0 | 0 | 1 |

Zero stderr differences on any of the 48 as well, so no existing refusal text moved. The one
non-zero document is `pos.C3Clos-O0`, which fails identically on master and tip — the pre-existing
`Codegen.functionVal` NPE recorded as A8-13. This reproduces the r2 result exactly on the
rebased tip.

Still **not** the wave plan's whole-corpus gate: two envelope keys are mine, the 0006/0007 corpora
are absent, and the real conformance driver was not used. The branch says exactly that in
`oracle/0000/evidence/2026-09-22-w0.8-r2/CORPUS-BYTE-IDENTITY-RESIDUAL.md` and assigns the gate to
W0.8b. That record is honest.

### A8T-V8 — the Makefile gate (A8-1) at this tip

`make -n compiler-test` in the worktree — FACT:

```text
make --no-print-directory compiler-test-build
python3 scripts/jvm_module_install_nix.py rts
python3 scripts/jvm_module_install_nix.py compiler
python3 scripts/jvm_module_install_nix.py compiler-test
java -cp ".../jvm/rts:.../jvm/compiler:.../jvm/compiler-test" ghcjvm.compiler.CompilerAbiCheck
```

It compiles the test source set (it is not a `test -f` stub) and runs the checker; `Makefile:143`
lists `compiler-test` in `check` and `Makefile:181` in `gate-jvm`. So `CompilerAbiCheck` is gated
and compiled. There is no silent skip: `compiler-test-build` builds rather than tolerating a
missing product.

### A8T-V9 — diagnostic wording and protected expectations (check 4)

Greps over `oracle/*/corpus` `EXPECT` files and `tests/e2e` for the new wording
(`argument N expects`, `result N expects`, `multi alternative has`, `expects … got`): **no hits
outside the branch's own two committed review copies and `Admission.java` itself**. These
diagnostics do not exist on master at all, so no protected expectation can depend on the old
text. The one place the *r2* wording is recorded is the committed r2 review, and A8T-V5 shows the
tip reproduces it verbatim — which is precisely why the `name()` change was needed rather than
cosmetic.

### Check 5 — `docs/operations/BUILD-LAYOUT.md`

**Not changed by this branch.** `git log c9f358ae..e3a33719 -- docs/operations/BUILD-LAYOUT.md`
is empty and the path does not appear in `git diff --name-status c9f358ae e3a33719`, which lists
eleven paths. The 47-line change the brief mentions is not in this range; W0.3 still owns build
docs and this WP did not touch them. Nor did it touch the Makefile, which is the A8-1 obligation's
explicit instruction. FACT.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | author **and** committer exactly `Moritz Angermann <moritz@zw3rk.com>` on all 7 commits | **PASS** — verified per commit |
| (a) | no `Co-authored-by`, `cursoragent`, "generated by", model or tool attribution in any message | **PASS** — case-insensitive grep over all 7 full messages: no hits |
| (b) | no touch of `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** — the eleven changed paths are 4 compiler sources, 1 new script, 1 new `docs/architecture` doc and 4 new `oracle/0000/evidence/` files. `docs/testing/GOAL-0024-FREEZE.md` exists on master and is untouched; the new doc is not in `MANIFEST.json`, which is the coordinator's W0.1 pin step |
| (c) | SPDX on new `.java` / `.sh` / `.md` | **PASS with a noted convention** — `check-abi.sh`, `CompilerAbiCheck.java`, `GOAL-0024-COMPILER-ABI-FREEZE.md`, and both `oracle/…/w0.8-r2/*.md` notes carry `SPDX-License-Identifier: Apache-2.0`. The two committed **review copies** carry none, because they are byte-identical copies of the reviewers' files; master already contains committed reviews both with and without the header (`infra2-delta-independent-review/REVIEW.md` has none), so this follows existing practice |
| (d) | every new Java test class is run by a Makefile target reachable from `check`; no silent skip | **PASS** — `compiler-test` → `compiler-test-build` → compiles `jvm/compiler/test`, then runs `CompilerAbiCheck`; `check` and `gate-jvm` both list it; `tests.foundation.test_java_test_classes_are_gated` 4/4 green |
| (e) | no test hooks in production classes | **FAIL, carried as A8R-3** — `Primops.putTestSpec` / `removeTestSpec` are `public static synchronized` on a production class. Guarded by a `__test_` name prefix and excluded from the digest and the row count, so the blast radius is small, but they are test hooks in `jvm/compiler/src`. Already a recorded follow-up; unchanged at r3 |
| (e) | case counts are distinct behaviours, not loop padding | **PASS** — 30 checks; the only loop is `specNarrowWide` over six genuinely distinct rows |
| (f) | commits small, coherent, one concern, **buildable** | **PARTIAL FAIL** — one concern each is roughly met; `e09c2ca4` bundles six concerns (carried A8R-5). **Buildable fails at four of seven commits** — see A8T-1 |
| (g) | `Goal-0005-Category:` trailer on commits touching `jvm/rts` or `jvm/compiler` | **PASS** — `none` on all five commits that touch compiler sources plus `b24581af`; `96a0e9bc` touches only `oracle/0000/evidence/` so the rule does not apply. `tests.goal0005.test_order` 7/7 green at the tip |
| (h) | no absolute machine paths or secrets in committed evidence beyond convention | **PASS** — zero `/private/tmp/claude-501` occurrences in either committed review; two `/Users/angerman/…` worktree paths in the r2 copy, where master's existing committed reviews carry between 2 and 11 |
| (i) | stayed inside the WP's files; did not do another WP's work | **PASS with one note** — owners per the wave plan are `Primops.java` `Spec`, the `Codegen` ABI core and the `Admission` primop rule. The branch also edits `Jstg.java` (adding `Rep.VOID` / `isVoid()`), which is W0.9's area and is exactly the file that forced this rebase; the conflict was resolved by serialising — W0.9-r2 landed first and W0.8 recreated on top — which is what the multi-agent policy prescribes. It correctly did **not** edit the W0.3-owned `Makefile`. The wave plan's W0.8 entry also includes the mechanical `Codegen` split with whole-corpus byte identity as its gate; that is deferred to W0.8b with a recorded residual, a deferral the r2 verdict already accepted |
| — | committed r2 review byte-identical to the scratch file | **PASS** — both sides `sha256 a45936f0…3ba373`; the first review likewise `6c4361c8…6e535`. Neither scratch file was appended to after commit |

---

## Tests and probes run

| what | how | result |
|---|---|---|
| module gate, tip export | `javac --release 25 -Xlint:all -Werror` × 3 source sets, then `CompilerAbiCheck` | clean; **30 checks, 30 ok, EXIT 0** |
| module gate, base export | same, 2 source sets | clean |
| per-commit buildability | the same three-stage build at each of the 7 commits | 3 of 7 fully green, 4 fail the test source set (A8T-1) |
| digest pin | one rep mutated on `int2Double#`, rebuilt | **1 mutation, 1 digest failure, EXIT 1** |
| vec value-vs-identity | 2 scratch variants (`SUPPORTED={"vec"}`; `equals` vs `!=`), 2 cases each | 4 runs; value equality admits the equal-by-value vec, identity refuses it |
| Spec vs generated table | 240 rows joined against `primops/generated/table.tsv` under §2.1 | 240 vs 240; 0 name, 0 arity, 0 result-count, 0 rep disagreements; 13 tokens, 0 unmapped |
| A8-2 / A8-3 refusals | 6 synthetic bindings against base and tip | base admits 6, tip refuses 6, wording matches the r2 record |
| void lane end to end | `Spec(2,2,[VOID,INT],[INT,VOID])` through `Admission` + `Codegen` | `argSlots=[2] resultSlots=[4]`; non-void in a void position refused |
| corpus byte identity | `Main --jar` from both compilers, `cmp` | **48 documents, 47 identical, 0 differing, 0 exit-status changes, 1 pre-existing failure on both** |
| rule traversal census | static walk of all 48 documents | 153 supported-primop `OpE` sites in 36 documents; 3 multi-over-primop sites, 0 supported |
| `Goal-0005-Category` order | `timeout 900 nix develop --command python -m unittest tests.goal0005.test_order -v`, in the worktree | **7 tests, OK** (264 s) |
| Java-test gating | `timeout 600 nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated -v`, in the worktree | **4 tests, OK** (0.7 s) |
| `compiler-test` wiring | `make -n compiler-test` in the worktree | compiles `jvm/compiler/test`, runs `CompilerAbiCheck` |

Not run, and why: `make check` / `make ready` / any Nix or GHC build (forbidden by the review
protocol) — the coordinator must run the full gate on the integrated tree, in particular
`manifest-inputs-check` and the normative-document tests, since this branch adds a tracked
document that is not yet in `MANIFEST.json` and whose pin is the W0.1 batch step. The whole-corpus
byte-identity gate over oracle 0005..0007 through the real conformance driver is undischarged and
belongs to W0.8b by recorded decision.
