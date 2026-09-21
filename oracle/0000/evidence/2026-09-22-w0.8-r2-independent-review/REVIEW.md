# W0.8-r2 compiler ABI freeze — independent adversarial review (second attempt)

Reviewer: fresh read-only reviewer, prefix A8R. Read-only throughout; no repository tree was
modified. Every build, probe and mutation lived in the session scratchpad.
Target: WP W0.8 second attempt, branch `agent/grok/w0.8-compiler-abi-r2`, tip `c8d04ddf`,
recorded base `90cae61d`.
Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.8-compiler-abi-r2` (clean; tip unchanged
under me throughout).
Prior round: `W0.8-REVIEW.md` (prefix A8) on tip `e082e0b5`; verdict
`coord/verdicts/W0.8-e082e0b5.md` (DO-NOT-INTEGRATE, ten required items A8-1..A8-10 plus the
whole-corpus byte-identity gate).

---

## VERDICT: INTEGRATE-WITH-FOLLOW-UPS

The substance is good and it is better than the first attempt claimed to be. Every one of the ten
required items is materially addressed, and I verified seven of them by execution rather than by
reading: PR-3's exact crash document is now a typed refusal where the parent still crashes to
exit 1; PR-7 now refuses `DOUBLE`, `FLOAT` and `INT8` lanes into `+#` by **exact `Rep` equality**,
not by `isRef()`; the inventory digest really fails on a rep change, an arity change and an added
row; all 240 rows now agree with the W0.5 generated table on names, arity, result count **and
representations**; the `State#`/`VOID` slot contract is not prose any more — I built a void-lane
Spec row, drove it through Admission and `Codegen`, and the emitter received exactly one argument
slot and one result slot; the reference lane now executes; and byte identity against the parent
holds over a wider corpus than the first review could assemble (48 documents, 47 byte-identical
JARs, zero exit-status changes, one pre-existing failure on both sides).

The reason this is not a plain INTEGRATE is that **master moved under the branch**. W0.9-r2 landed
on master (`c9f358ae`) and replaced `Jstg.Rep` — the enum this branch patched — with a final class
of interned constants. The tip no longer applies, and two of its three central new rules are
written on enum reference identity. That is a rebase, not a redesign, but it changes the code I
verified, so the verified state has to be re-established on the rebased tip.

**Must precede integration:**

1. **A8R-1 (HIGH)** — the tip does not apply to current master `c9f358ae`. `git apply --check`
   fails on `Jstg.java` and `Admission.java`; applying only the files that do apply leaves six
   `cannot find symbol` errors for `Rep.isVoid()` in the merged tree. Rebase, port `VOID` onto W0.9's `Rep` class,
   change the two `!=` rep comparisons to `.equals()`, and re-run the module gate, the digest and
   the corpus comparison on the rebased tip.
2. **A8R-2 (MEDIUM)** — freeze §2.1, the bridge table added to close A8-8, states
   `Int64# -> INT` and `Word64# -> WORD`. The code says `INT64` / `WORD64` on 40 implemented rows.
   A one-row document fix, but it is a wrong row in the normative table nine WPs will read, and
   the new exact-rep rule turns a reader's mistake into a refusal.

**Follow-ups that may trail integration** (assign to a named WP; A8R-3 and A8R-4 belong with
W1.10, which is the first consumer): A8R-3 production-class test hooks, A8R-4 the void lane has no
test, A8R-5 commit granularity, A8R-6..A8R-9 recorded-count and document accuracy, A8R-10 A8-1
closes only in the batch (verified both ways).

No CRITICAL findings. No metadata, attribution, SPDX, trailer, protected-path or oracle finding.

---

## Disposition of the ten required items

| Item | Required | Disposition | Confidence |
|---|---|---|---|
| A8-1 | `CompilerAbiCheck` compiled and gated | **Deferred with a recorded obligation, correctly.** The foundation test is RED at this tip alone and GREEN with W0.3-r3's `Makefile`; both measured. Obligation in `coord/` and on-branch. See A8R-10 | VERIFIED-BY-EXECUTION |
| A8-2 | PR-3 binder count; typed refusal not exit 1 | **CLOSED.** The exact document crashes the parent at `Codegen.bindAndDispatch` (exit 1) and is a typed per-binding refusal at the tip. Lower binder count also closed (parent admitted it silently) | VERIFIED-BY-EXECUTION |
| A8-3 | PR-7 exact rep equality; DOUBLE plant | **CLOSED.** `DOUBLE`, `FLOAT`, `INT8` argument lanes and a `DOUBLE` result rep all refused, naming the mismatch; the planted negative uses `DOUBLE` | VERIFIED-BY-EXECUTION |
| A8-4 | inventory digest that fails on any change | **CLOSED.** Three mutations (rep, added row, arity) each turn the digest check red | VERIFIED-BY-EXECUTION |
| A8-5 | narrow* rows against the W0.5 table | **CLOSED.** Result reps are wide; zero rep disagreements across all 240 rows | VERIFIED-BY-EXECUTION |
| A8-6 | define the void/`State#` lane with a test | **Implemented and working; the test is thin.** See A8R-4 | VERIFIED-BY-EXECUTION (works) / CONFIRMED-BY-READING (untested) |
| A8-7 | authorise the `specWordOnlyToday` removal | **CLOSED.** The check is gone; §7 names W1.10 and requires a document revision plus a new digest in the same commit | CONFIRMED-BY-READING |
| A8-8 | state the bridge to the W0.5 table | **CLOSED in shape, one wrong row.** §2.1 exists; see A8R-2 | VERIFIED-BY-EXECUTION |
| A8-9 | execute the reference lane | **CLOSED.** `referenceLaneEmitRun` builds a hidden class from a `__test_*` stub's emitter and invokes it; object identity preserved | VERIFIED-BY-EXECUTION |
| A8-10 | RC-2's compiler half, aligned with W0.7-r2 | **CLOSED.** §8 matches W0.7-r2's `Dispatcher.hasResumeNext` exactly. Quoted below | CONFIRMED-BY-READING |
| corpus | whole-corpus byte identity | **Not discharged; honestly recorded as a residual owned by W0.8b.** I widened the sample to 48 documents; 47 byte-identical | VERIFIED-BY-EXECUTION |

---

## What Goal 0024 WPs — W1.10 first — can rely on from this tip

Can rely on (each verified by execution unless noted):

- `Primops.Spec(arity, results, argReps, resultReps, emitter)` with `argSlots()` / `resultSlots()`
  that **really** exclude void positions, and `Codegen.primop` that really skips them. I built
  `Spec(2, 2, [VOID, INT], [INT, VOID])` as a `__test_*` row, admitted a document against it, and
  code-generated it: `argSlots=1 resultSlots=1`, `emitter called=true argSlots=[2]
  resultSlots=[4]`. W1.10's `State#` threading can be written against this today.
- Admission refusing an operand or result whose `Rep` is not **exactly** the Spec's, with a
  diagnostic naming both: `primop +# argument 1 expects INT, got [DOUBLE]`,
  `primop +# result 0 expects INT, got DOUBLE`.
- Admission refusing a `multi` alternative whose non-void binder count differs from
  `spec.resultSlots()`, in both directions, and `Codegen` refusing an undersized value list as a
  recoverable `Codegen.Failure` rather than indexing blind — which also covers the `App`-scrutinee
  case Admission's rule does not reach.
- `Rep.VOID` / `Rep.isVoid()`, and an empty binder `reps` list, as interchangeable spellings of a
  zero-width position at both Admission and `Codegen.bind`.
- `Primops.SPEC_ABI` plus `SPEC_INVENTORY_DIGEST`, a real pin: three independent mutations each
  break it. Under W0.9's `Rep` class `name()` still returns `kind.name()` for scalars, so the
  pinned digest value survives the rebase unchanged — INFERENCE from reading master's `Rep.name()`.
- All 240 rows agreeing with `primops/generated/table.tsv` on name, arity, result count and reps
  under the §2.1 bridge, with all thirteen GHC surface tokens mapped and none left over.
- The reference lane executing at least once.
- Byte-identical generated classes versus the recorded base over 47 documents.
- The RC-2 compiler-side contract in §8, consistent with W0.7-r2's checking-mode assertion.

Cannot rely on:

- §2.1's `Int64#` / `Word64#` rows (A8R-2). Read the code, not the table, for those 40 rows.
- Rep comparison by value. Both new rules compare with `!=`. On the enum that is equality; on
  W0.9's `Rep` class it is equality only for interned scalars, and a `vec:N:E` rep parsed from a
  document is a fresh object (A8R-1).
- The void lane staying correct under later edits — no gate covers it (A8R-4).
- `alt_type.arity` meaning anything. It is parsed and never checked (A8R-9).
- Whole-corpus byte identity, which remains W0.8b's gate.

---

## Findings

### A8R-1 (HIGH) — the tip does not apply to current master; `Jstg.Rep` was W0.9's and W0.9 landed

`jvm/compiler/src/ghcjvm/compiler/Jstg.java:39-51` at the tip — FACT:

```java
  public enum Rep {
    LIFTED, UNLIFTED, BOXED, INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64, ADDR, FLOAT, DOUBLE, VEC,
    /** Zero-width {@code State#} / void lane (W0.8 Spec; JSTG may still use empty binder reps). */
    VOID;

    public boolean isRef() {
      return this == LIFTED || this == UNLIFTED || this == BOXED;
    }

    /** True for zero-width positions omitted from emitter slot arrays. */
    public boolean isVoid() {
      return this == VOID;
    }
  }
```

The first attempt's own freeze document forbade this ("Do **not** add `VOID` to `Jstg.Rep` here;
W0.9 may name it"), and the wave plan's W0.8 owner list is `Primops.java` `Spec`, the `Codegen` ABI
core and the `Admission` primop rule — `Jstg.java` is not in it. The verdict's A8-6 item did require
a void lane in `Spec`, so taking the rep was a defensible call; the cost is now measurable.

Master is `c9f358ae` ("Integrate W0.9-r2 into Wave 0 batch; refresh hashes") — FACT, and
`coord/STATUS.md` records W0.3-r3 and W0.9-r2 as INTEGRATED with W0.7-r2 / W0.8-r2 still waiting.
On master, `Jstg.Rep` is a `public static final class` of interned scalars with `kind()`,
`vecCount()`, `vecElement()`, `name()`, `diagnosticName()`, `equals`, `hashCode` — and **no**
`VOID` and no `isVoid()`.

Confidence: **VERIFIED-BY-EXECUTION**. Against a scratchpad export of `master`:

```
Checking patch jvm/compiler/src/ghcjvm/compiler/Admission.java...
error: patch failed: jvm/compiler/src/ghcjvm/compiler/Admission.java:240
error: jvm/compiler/src/ghcjvm/compiler/Admission.java: patch does not apply
Checking patch jvm/compiler/src/ghcjvm/compiler/Jstg.java...
error: patch failed: jvm/compiler/src/ghcjvm/compiler/Jstg.java:37
error: jvm/compiler/src/ghcjvm/compiler/Jstg.java: patch does not apply
```

`Codegen.java`, `Primops.java`, `CompilerAbiCheck.java`, `check-abi.sh` and the three documents do
apply. Applying only those to a scratchpad export of master and compiling gives **six** errors,
every one a missing `Rep.isVoid()` — four in `Codegen.java` (the `bind` zero-width test, the two
`primop` void skips, the `multi` non-void count) and two in `Primops.java` (`argSlots`,
`resultSlots`). Those line numbers are the merged tree's, not either commit's.

Two consequences beyond the mechanical conflict:

1. `Admission.reps()` on master switches on `r.kind()` and has a `case VEC -> needFeature("vec", …)`
   arm that the tip's version does not know about. The rebase must add `VOID` to the master shape,
   not replace it, or W0.9's vec feature-gating is lost.
2. The tip's two headline rules use reference inequality:
   `jvm/compiler/src/ghcjvm/compiler/Admission.java:584-592` — FACT:

```java
      for (Rep r : have) {
        if (r != have.get(0)) {
          refuse("primop " + name + " argument " + i + " mixes representations");
          return;
        }
      }
      if (have.size() != 1 || have.get(0) != want) {
        refuse("primop " + name + " argument " + i + " expects " + want + ", got " + have);
      }
```

   and `:392-397` compares `have != want` on results the same way. On an enum that is equality. On
   W0.9's `Rep`, scalars are interned so it still is, but `Rep.vec(4, "int32")` is constructed fresh
   per parse, so two equal vec reps compare unequal. Not live today — no Spec row has a VEC rep and
   W0.9's `reps()` feature-gates vec anyway — but this is the freeze's definition of PR-7 closure,
   written in a style that silently inverts when the first vec row arrives. HYPOTHESIS that it is
   not live today, from reading; I did not construct a vec row.

Failure scenario: the coordinator cherry-picks, hits two conflicts, resolves `Jstg.Rep` by hand
under batch pressure, and the resolution is neither reviewed nor re-verified — while the digest,
the 30 gate checks and the 47-document byte-identity result all describe the pre-rebase tip.

Suggested fix: rebase onto `c9f358ae`; add `Kind.VOID`, an interned `public static final Rep VOID`
and `isVoid()` to master's `Rep`; port the `VOID` arm onto master's `r.kind()` switch keeping the
`VEC` arm; replace the three `!=` / `==` rep comparisons with `equals`; re-run `check-abi.sh`, the
digest, the foundation gating test and the corpus comparison on the rebased tip and record all four.
Tests: a `__test_*` row with a `vec:4:int32` argument proving the comparison is by value.

---

### A8R-2 (MEDIUM) — the frozen bridge table mis-states `Int64#` and `Word64#` on 40 rows

`docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md:56-60` — FACT:

```markdown
| W0.5 / GHC surface | Spec `Rep` |
|---|---|
| `Int#`, `Int64#` | `INT` |
| `Word#`, `Word64#`, `Char#` | `WORD` |
| `Int8#`…`Int32#` / `Word8#`…`Word32#` | sized `INT*` / `WORD*` |
```

The sized row stops at 32 bits, so the table says `Int64# -> INT` and `Word64# -> WORD` with no
qualification. The code disagrees.

Confidence: **VERIFIED-BY-EXECUTION**. Dumping every row from the tip's own `Primops.names()` and
joining against `primops/generated/table.tsv`: 40 implemented rows carry `Int64#` or `Word64#`, and
`Spec` gives every one of them `INT64` / `WORD64` —

```
int64ToInt#   table ['Int64#'] -> ['Int#']      spec ('INT64', 'INT')
plusInt64#    table ['Int64#','Int64#'] -> ['Int64#']   spec ('INT64,INT64', 'INT64')
```

With `Int64# -> INT64` and `Word64# -> WORD64` substituted for the table's rows, the comparison is
clean: 240 rows each side, zero names in one and not the other, zero arity disagreements, zero
result-count disagreements, **zero representation disagreements**, and no unmapped GHC token among
the thirteen that appear.

Failure scenario: W1.16 (numeric families) reads §2.1, emits `int` for an `Int64#` position, and
the new exact-rep rule refuses valid output with `expects INT64, got INT`. The first review warned
that tightening the rule makes a wrong declared rep a wrong refusal; the tightening landed and the
document acquired a wrong rep in the same commit.

Suggested fix: split the two rows — `Int#` -> `INT`, `Word#` / `Char#` -> `WORD`, and extend the
sized row to `Int8#…Int64#` / `Word8#…Word64#`. Test: assert the bridge row-by-row in
`CompilerAbiCheck` against `primops/generated/table.tsv` instead of stating it in prose, which
would have caught this and is the same join I ran.

---

### A8R-3 (MEDIUM) — public test hooks on a production class

`jvm/compiler/src/ghcjvm/compiler/Primops.java:197-211` — FACT:

```java
  public static synchronized void putTestSpec(String name, Spec spec) {
    if (!name.startsWith("__test_")) {
      throw new IllegalArgumentException("test Spec name must start with __test_: " + name);
    }
    Objects.requireNonNull(spec, "spec");
    SPECS.put(name, spec);
  }

  /** Removes a Spec previously installed by {@link #putTestSpec}. */
  public static synchronized void removeTestSpec(String name) {
```

Wave-plan section 4 evidence rule (4) and ALWAYS-CHECK (e) say no test hooks in production classes.
These exist solely for `CompilerAbiCheck` — nothing in `jvm/compiler/src` calls either — and they
turn a previously write-once static map into one any caller can mutate at any time.

Confidence: **CONFIRMED-BY-READING**, plus VERIFIED-BY-EXECUTION that they are the mechanism the
gate uses (my own void-lane probe used them, which is how I know the contract works — so I am also
the evidence that they are useful).

Two smaller edges: `putTestSpec` synchronizes on the class but `spec()`, `supported()` and `names()`
read `SPECS` unsynchronized, so the publication is not safe under any future concurrent driver; and
while a stub is installed, `Primops.supported("__test_ref_id#")` is true, so a document naming a
`__test_*` primop would be admitted inside that window. Neither is exploitable in the single-threaded
`Main`, and the `__test_` prefix guard plus the digest filter keep the blast radius small. The
finding is the rule, not the exposure.

Suggested fix: move the registry behind a package-private seam — a package-private
`Primops.withTestSpec(name, spec, Runnable)`, or an overridable `Primops.Table` that the test
constructs — so no `public` mutator ships. `CompilerAbiCheck` is already in package
`ghcjvm.compiler`, so package-private is sufficient and costs nothing. Tests: unchanged.

---

### A8R-4 (MEDIUM) — the void lane is implemented, works, and is pinned by nothing

`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java:115-128` is the whole of the branch's
void-lane coverage — FACT:

```java
  private static void voidStateSlots() {
    Primops.Spec s = new Primops.Spec(
        2, 2,
        List.of(Rep.VOID, Rep.INT),
        List.of(Rep.INT, Rep.VOID),
        (cb, a, r) -> { cb.lload(a[0]); cb.lstore(r[0]); });
    check("spec: void argSlots skips State#", s.argSlots() == 1 && s.arity() == 2, …);
    check("spec: void resultSlots skips State#", s.resultSlots() == 1 && s.results() == 2, …);
```

That exercises `argSlots()` / `resultSlots()` arithmetic on a locally built record. It never calls
the emitter, never reaches Admission, and never reaches `Codegen`. So three new code paths have no
test: the two `continue` branches in `Codegen.primop` (`Codegen.java:1409-1411`, `:1433-1435`), the
`want.isVoid()` arm of `Admission.primopArgLane` (`Admission.java:571-576`), and
`Admission.isVoidBinder` (`:595-600`). This is the exact shape of the old A8-9 finding, which the
branch fixed for the reference lane with `referenceLaneEmitRun` and did not fix for the void lane.

Confidence: **CONFIRMED-BY-READING** for the absence of coverage; **VERIFIED-BY-EXECUTION** that the
paths are correct today. My probe registered `Spec(2, 2, [VOID, INT], [INT, VOID])`, gave the
closure a zero-width parameter, and ran Admission then `Codegen.compile`:

```
argSlots=1 resultSlots=1
admission refusal = null
codegen OK, class bytes=887
emitter called=true argSlots=[2] resultSlots=[4]
```

and the negative direction refuses correctly — an `INT`-rep variable in the void position gives
`primop __test_void_state# argument 0 expects void (State#), got [INT]`.

Failure scenario: W1.10 builds `catch#` on this contract. A later `Codegen` edit — including
W0.8b's mechanical split, which touches every line of `primop` — drops one `continue`, the emitter
receives a slot array of the wrong length, and every gate stays green because nothing drives a void
row. The freeze's §2 then documents a contract the code no longer honours, which is what the first
review refused this WP for.

Suggested fix: the probe above is roughly twenty lines and the branch already has `putTestSpec`;
add it as `voidLaneEmitRun` beside `referenceLaneEmitRun`, asserting the slot-array lengths and the
negative refusal. Tests: (+) the void row admits and code-generates with `argSlots.length == 1`;
(−) a non-void rep in the void position refuses; (−) a `multi` alternative binding the `State#`
result as a non-void binder refuses.

---

### A8R-5 (MEDIUM) — `c8d04ddf` should have been split; no failing-first commit for A8-2 or A8-3

`c8d04ddf` is one commit over nine files, 497 insertions and 91 deletions, and its own message
lists seven distinct changes:

```
PR-3 binder-count and PR-7 exact Rep checks at Admission; Spec VOID/State#
slots; wide narrow* reps; inventory digest; reference-lane stub emit+run;
RC-2 compiler resume contract; W0.8b named as split follow-up.
```

Confidence: **CONFIRMED-BY-READING**. At least six separable architectural concerns, each with its
own regression semantics: the `Jstg.Rep` vocabulary change (A8R-1's conflict lives entirely here and
would have been one small, obvious commit to re-resolve); the two Admission rules; the narrow* rep
correction, which the first review said must land **before** the exact-rep tightening and which is
here bundled *with* it, so the ordering constraint is satisfied but not demonstrated; the digest and
its test hooks; the void lane; and the freeze-document rewrite plus two evidence files.

AGENTS.md rule 2 and wave-plan ALWAYS-CHECK (f) ask for one concern per commit; required workflow
step 9 asks for a regression proven to fail on the parent. The branch records no such proof for
A8-2 or A8-3 — I established both myself (the parent crashes to exit 1 on the A8-2 document; the
parent has no primop lane rule at all, so PR-7 is open there by construction). The three recreated
commits `fe37a932`, `319b88d1`, `88071a3a` are properly shaped; the repair commit is not.

Suggested fix: nothing to redo for its own sake, but the rebase A8R-1 forces is the natural moment
to land it as four or five commits, with the `Jstg.Rep` port isolated so it can be reviewed on its
own. Note that `git diff --check 90cae61d..c8d04ddf` is clean — the first review's trailing-whitespace
item (old A8-12) is fixed.

---

### A8R-6 (LOW) — the recorded module-gate count is 29; the gate emits 30

`coord/REVIEW-QUEUE.md:130` — FACT: `module gate: check-abi.sh 29/29`. Also
`:117` and `:122`.

Confidence: **VERIFIED-BY-EXECUTION**. `java -cp … ghcjvm.compiler.CompilerAbiCheck` on the tip
prints **30** `ok` lines and exits 0. The census by group is eleven inventory checks, six narrow*
checks, two void-slot checks, one positive, two PR-3 count refusals, two multi-binder checks
(refusal plus control), four PR-7 checks and two reference-lane checks.

The thirty are distinct behaviours, not loop padding — the six narrow* checks are six different
rows, and the two controls are genuine positives. I found no check that cannot fail: I broke the
gate three ways in A8-V3 and different subsets went red each time. `check("spec: ABI id", …)`
compares a production constant against a literal in the test, which is the weakest of them, but that
is what an ABI-id pin is. The count discrepancy is a records-accuracy point only; it matters because
the whole verdict protocol runs on those recorded counts.

Suggested fix: correct the READY line, or have `CompilerAbiCheck` print `N checks, N ok` as its last
line so the number cannot be transcribed wrong.

---

### A8R-7 (LOW) — §3 says "exit 3"; a primop refusal is a refused binding at exit 0

`docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md:78-80` — FACT:

```text
Diagnostics own at **Admission** (exit 3 / link refusal path). Codegen keeps
assert-style lane checks and refuses undersized `multi` value lists as
`Codegen.Failure` (defence in depth).
```

Confidence: **VERIFIED-BY-EXECUTION**. Every new refusal I triggered through the real driver is a
*per-binding* refusal: `Main.compileModule` prints `refused <binding>: <message>`, records it in the
manifest, emits a refusing stub, and the process exits **0**:

```
A8-2-two-binders-one-result [base] EXIT=1  (IndexOutOfBoundsException at Codegen.bindAndDispatch)
A8-2-two-binders-one-result [tip]  EXIT=0 :: refused S06Tuple.entry: primop +# multi alternative
                                             has 2 binders, expected 1 results
```

Exit 3 is the document-level path (`Json.Refused | Codegen.Failure | Admission.Inconsistent`
escaping `Main.run`), which a primop rule reaches only when the owning binding is already refused.
"Link refusal path" does cover the observed behaviour, so this is wording, not a defect — but a
W1.1x author reading "exit 3" will write the wrong test assertion, and the reader of a freeze should
not have to reconstruct the exit convention from `Main.java`.

Suggested fix: say plainly that a primop rule refuses the owning binding (process exit 0, refusal in
stderr and the manifest, stub refuses at link/run), and that exit 3 is the document-level and
escalation path.

---

### A8R-8 (LOW) — `check-abi.sh` is a third build path with no owner for its removal

`jvm/compiler/check-abi.sh:1-17` is new and executable (mode 100755, SPDX present). It hardcodes
`--release 25`, the rts/compiler/compiler-test order, and the `$BUILD_ROOT/jvm/<module>` layout —
FACT:

```bash
javac --release 25 -Xlint:all -Werror -d "$BUILD_ROOT/jvm/rts" \
  $(find "$ROOT/jvm/rts/src" -name '*.java' | LC_ALL=C sort)
```

All three are W0.3's, and on master `scripts/jvm_module_build_fast.py` already owns exactly this
invocation for the `compiler-test` module. Freeze §6 lists the script as a "local recipe" and names
no WP to delete it once the Makefile target exists — which it now does on master.

Confidence: **CONFIRMED-BY-READING**.

Failure scenario: W0.3 moves to a different JDK release or build root and `check-abi.sh` silently
keeps building the old way, so the freeze's documented development recipe stops reproducing the
gate it is supposed to reproduce.

Suggested fix: either delete it in the integration commit (master's `compiler-test` supersedes it)
or reduce it to `exec make compiler-test`, and say so in §6.

---

### A8R-9 (LOW) — `alt_type.arity` is parsed and validated by nothing

`jvm/compiler/src/ghcjvm/compiler/Reader.java:304` — FACT:

```java
          case "multi" -> new AltType(t, num(get(at, "arity", "multi"), "arity"), null, null);
```

Confidence: **CONFIRMED-BY-READING**. `grep -rn 'altType()'` across `jvm/compiler/src` finds seven
uses and not one of them reads `arity()` off the alt type. The document's own declared multi arity is never compared with the
alternative's binder count, with the scrutinee's result width, or with `Spec`. The new PR-3 rule
covers the `OpE` scrutinee; the `App` scrutinee is covered by the older continuation-reps rule and
by `Codegen`'s new `need > vals.size()` guard, so there is no live hole I could construct — I tried
both directions on an `App` scrutinee and got a clean exit 3 on parent and tip alike. But a field
that is read and ignored sits directly adjacent to the finding this WP exists to close, and the
freeze does not mention it.

Suggested fix: either refuse `arity != non-void binder count` in the `CaseE` arm, or say in §3 that
`alt_type.arity` is advisory and the binder list is normative. Tests: (−) a `multi` whose declared
arity contradicts its binders.

---

### A8R-10 (LOW, not a defect) — A8-1 closes only in the batch; measured both ways

The tip changes no `Makefile`, by design and correctly — `git diff --name-status 90cae61d..c8d04ddf`
lists no `Makefile`, so the READY note's "drop Makefile hunks at cherry-pick" has nothing to drop.
`W0.3-OBLIGATION-A8-1-compiler-test.md` exists in `coord/` and is copied on-branch, and freeze §6
names W0.3-r3.

Confidence: **VERIFIED-BY-EXECUTION**, in both directions.

In the worktree, at the tip alone:

```
FAIL: test_every_jvm_test_entry_is_named_by_a_makefile_target
AssertionError: Lists differ: ['jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java'] != []
Ran 4 tests ... FAILED (failures=1)
```

With W0.3-r3's `Makefile` dropped onto a scratchpad export of the tip:

```
Ran 4 tests in 0.771s
OK
```

Master's `compiler-test` target runs `CompilerAbiCheck` and is a prerequisite of both `check` and
`gate-jvm` — FACT. So this closes on integration and **must not** be integrated alone.

Observation for the coordinator, not a finding against this branch: the batch integrated the gate
before its subject. `jvm/compiler/test` does not exist on master, and
`scripts/jvm_module_build_fast.py` raises `SystemExit(f"no .java sources under {src_root}")` when a
module has none, so `make compiler-test` — and therefore `make check` — is red on `c9f358ae` until
W0.8-r2 lands. CONFIRMED-BY-READING; I did not run `make`.

---

### A8R-11 (LOW, pre-existing, not this branch's) — the two A8-13 items still reproduce

Recorded only so the coordinator does not re-discover them. `jstg2/fixtures/pos.C3Clos-O0.json`
still exits non-zero on parent and tip alike (the `Codegen.functionVal` NPE), and refusal
diagnostics still render key sets in `HashSet` order. Neither is a regression; both were already
recorded as A8-13. VERIFIED-BY-EXECUTION for the first (it is the one non-zero document in A8R-V1);
CONFIRMED-BY-READING, carried forward, for the second.

---

## Verification I ran

### A8R-V1 — byte identity, parent versus tip, 48 documents

Method: `git archive` both commits' `jvm/` trees into the scratchpad; `javac --release 25
-Xlint:all -Werror` each (both clean, including the tip's test class); run
`ghcjvm.compiler.Main --jar` from each over the same documents; `cmp` the JARs, which are built
sorted with fixed entry times and no manifest and so are byte-comparable.

The first review could only assemble sixteen documents because `.build/corpus-jstg` is stale. I
confirmed the staleness independently — all 32 documents carry the pre-`interface`/`profile` key
set — and then worked around it: I copied them into the scratchpad with a canonical `profile`
block and a placeholder `interface`, re-serialised canonically (sorted keys, no spaces, no trailing
newline), and compiled those. They are the real GHC-captured Goal 0005 corpus (`S01Lit`…`S10Unused`,
`N01Thunk`…`N05Cycle`, at `-O0` and `-O1`), not synthetic inputs; only the two envelope keys are
mine.

| corpus | documents | JARs byte-identical | JARs differing | exit-status changes | non-zero on both |
|---|---|---|---|---|---|
| `jstg2/fixtures/pos.*.json` | 16 | 15 | 0 | 0 | 1 |
| 0005 corpus via `.build/corpus-jstg` | 32 | 32 | 0 | 0 | 0 |
| total | 48 | 47 | 0 | 0 | 1 |

**No behaviour difference detected on any of the 48.** Six of the 32 corpus documents contain a
`multi` alternative, so the new PR-3 rule is traversed rather than vacuous, and the exact-rep
tightening refuses nothing GHC actually emits.

This is a much better sample than the first round and it is still **not** the wave plan's
whole-corpus gate: two envelope keys are mine, the 0006/0007 corpora are absent, and the real
conformance driver was not used. The branch says exactly this in
`oracle/0000/evidence/2026-09-22-w0.8-r2/CORPUS-BYTE-IDENTITY-RESIDUAL.md` and assigns the gate to
W0.8b. That record is honest and I endorse it.

### A8R-V2 — `Spec` against the W0.5 generated table, all 240 rows, now including reps

Method: dump `name / arity / results / argReps / resultReps / argSlots / resultSlots` for every row
from the tip's own `Primops.names()`; join against `primops/generated/table.tsv` on master, keeping
the 240 rows marked `implemented`, under the §2.1 bridge with `Int64#` / `Word64#` corrected per
A8R-2.

| comparison | result |
|---|---|
| rows each side | 240 and 240 |
| names in one and not the other | 0 |
| arity disagreements | 0 |
| result-count disagreements | 0 |
| **representation disagreements** | **0** |
| GHC surface tokens across implemented rows | 13, all mapped |
| unmapped tokens | 0 |

The first review's six `narrow*` disagreements and its eight declared `Char#` losses are both gone:
`narrow*` results are wide, and `Char# -> WORD` is now a written bridge row rather than an
undeclared collapse. `Rep.ADDR` and `Rep.VEC` remain unused by any row, as before.

### A8R-V3 — the digest pin actually fails

Method: copy the tip's `jvm/` into the scratchpad, mutate `Primops.java` three ways, rebuild, run
the gate.

| mutation | `spec: inventory digest` | other checks that went red |
|---|---|---|
| `+#` result rep `INT` -> `INT64` | **FAIL** | `+# resultReps`, and four admission checks |
| add a 241st production row | **FAIL** | `240 production rows` (got 241) |
| `narrow*` arity 1 -> 2 | **FAIL** | all six `narrow*` checks |

Each run printed a `failed: [...]` line and exited 1. The digest is a real pin over
`name|arity|results|argReps|resultReps`. It does **not** cover emitter bytecode — a wrong `ladd`
would not move it — which the freeze states accurately ("name, arity, results, or reps").
`__test_*` rows are excluded from both the digest and the row count, so the gate's own stubs cannot
move the pin; I confirmed that by installing two of them.

### A8R-V4 — PR-3 and PR-7 through the real driver

Five documents built by surgery on a real corpus document (`S06Tuple` at `-O1`), run through both
compilers. Refusal text abridged; the `$trModule` addr refusals are pre-existing on both sides and
elided.

| document | parent | tip |
|---|---|---|
| `case (+# 1 2) of multi { default p q -> 0 }`, `result_reps=[int]` | **EXIT 1**, `IndexOutOfBoundsException` at `Codegen.bindAndDispatch` | refused: `primop +# multi alternative has 2 binders, expected 1 results` |
| `quotRemInt#` (2 results) with 1 binder | admitted, compiled, result silently dropped | refused: `primop quotRemInt# multi alternative has 1 binders, expected 2 results` |
| `quotRemInt#` with 2 binders (control) | compiled | compiled |
| `+#` with 1 binder (control) | compiled | compiled |
| `result_reps=[double]` on `+#` | admitted | refused: `primop +# result 0 expects INT, got DOUBLE` |

Argument lanes, by re-typing an in-scope binder that feeds `+#`:

| lane into `+#` arg 1 | tip |
|---|---|
| `double` | refused: `primop +# argument 1 expects INT, got [DOUBLE]` |
| `float` | refused: `primop +# argument 1 expects INT, got [FLOAT]` |
| `int8` | refused: `primop +# argument 1 expects INT, got [INT8]` |

The parent also exits 3 on those three, but by the *older* continuation-reps rule that my surgery
disturbed, not by a primop lane rule — the parent has no primop lane rule at all, which is why the
tip's diagnostic is both earlier and correctly attributed. The isolated form (a `DOUBLE` local into
`+#` with an untouched continuation) is what `CompilerAbiCheck.refuseDoubleIntoPlus` plants, and it
passes.

Also measured: a `multi` alternative over an **`App`** scrutinee with one binder too many, and one
too few, both give a clean exit 3 on parent and tip. `Codegen`'s new `need > vals.size()` guard is
the backstop there, and it is a `Codegen.Failure`, so it becomes a refusal rather than a crash.

### A8R-V5 — the void lane, end to end

Described in A8R-4. A `__test_*` row `Spec(2, 2, [VOID, INT], [INT, VOID])` admits, code-generates,
and hands the emitter `argSlots=[2] resultSlots=[4]` — one of each, the void positions elided —
while a non-void rep in the void position is refused. The promised contract is real.

### A8R-V6 — RC-2 against W0.7-r2

`GOAL-0024-COMPILER-ABI-FREEZE.md:147-156` — FACT:

```text
**Before a BLOCK-capable primop call, the compiler emits:**
1. All live Haskell state into Fiber registers / the explicit stack (INV-STACK-003)
2. A resume `Info` of kind `RETURN_POINT` (or W0.7 `ReEnter` until option B
   labels land) installed into `f.next`, describing the continuation **after**
   the blocking primop …, **not** the wait-site `FUNCTION` that pushed frames.
3. Then the primop path that may return `Abi.BLOCK` via `Fiber.park`
```

`jvm/rts/src/ghcjvm/rts/Dispatcher.java:140-145` on `agent/grok/w0.7-rts-iface-r2` — FACT:

```java
  static boolean hasResumeNext(Info next) {
    if (next == null || next.code == null) {
      return false;
    }
    return ReEnter.isReEnter(next) || next.kind == Abi.RETURN_POINT;
  }
```

and the BLOCK arm, `:81-87`:

```java
        case Abi.BLOCK -> {
          drainAtSafePoint(f);
          if (f.checking && f.waitToken != null && !hasResumeNext(f.next)) {
            return f.fault("BLOCK after park without ResumePoint in f.next (RC-2)");
          }
```

The two documents agree exactly: the compiler half promises what the RTS half checks, the
disjunction `ReEnter` **or** `RETURN_POINT` matches on both sides, `Abi.RETURN_POINT = 2` exists, and
`Codegen` already emits it for return blocks (`Codegen.java:1568`, `:1795`). W0.7-r2's freeze still
disclaims "compiler resume labels (RC-2 option B)" and W0.8-r2 now claims them, so the gap the first
review found is closed rather than moved. Nothing in the compiler enforces §8's points 2 and 3 —
it is a contract for W1.10, and the document says so.

### Tests executed

| test | command | result |
|---|---|---|
| `CompilerAbiCheck` (tip) | `java -cp … ghcjvm.compiler.CompilerAbiCheck` | **30 checks, 30 ok, exit 0** |
| Java test gating (tip alone) | `timeout 600 nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated -v` in the worktree | **4 tests, 1 FAILED** (A8R-10) |
| Java test gating (tip + W0.3-r3 `Makefile`) | same, scratchpad export | **4 tests, OK** |
| `Goal-0005-Category` order (tip) | `timeout 600 nix develop --command python -m unittest tests.goal0005.test_order` | **7 tests, OK** (214 s) |
| `javac --release 25 -Xlint:all -Werror` | `jvm/rts/src`, `jvm/compiler/src`, `jvm/compiler/test`, tip and base | clean, no warnings, both commits |
| corpus byte identity | A8R-V1 | 48 documents, 47 identical, 0 diffs, 0 exit changes |
| digest mutation | A8R-V3 | 3 mutations, 3 digest failures |
| driver probes | A8R-V4 | 12 runs, parent and tip |
| void lane | A8R-V5 | admit + codegen + emitter slot arrays |
| tip applied to current master | `git apply --check` on a scratchpad export of `c9f358ae` | **2 files fail**; 6 compile errors on the rest |

`make jvm`, `make check`, `make ready` and `make check-report` were **not** run, per the review
contract; I reproduced compilation explicitly in the scratchpad for both commits instead, which the
byte-identity comparison required anyway. `jvm/compiler/check-abi.sh` was not executed in the
worktree because it writes into the repository's `.build`; I ran its exact javac sequence against
scratchpad output directories and then its `java` line, which is the same gate.
`tests/e2e/test_compiler_regressions.py` was not run — it needs the frontend build, which the
contract forbids.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | author and committer exactly `Moritz Angermann <moritz@zw3rk.com>` on all five commits | **PASS** |
| (a) | no `Co-authored-by`, `cursoragent`, "generated by" or tool attribution | **PASS** — grep over all five messages and identities is clean |
| (b) | does not touch `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, `NORMATIVE_DOCS` | **PASS** — ten files; the freeze lives in `docs/architecture/`, matching W0.7's `GOAL-0023-RTS-INTERFACE-FREEZE.md`, and the two new records are under `oracle/0000/evidence/`, not `expected` |
| (c) | SPDX on every new tracked file | **PASS** — `CompilerAbiCheck.java`, `check-abi.sh`, the freeze document and both new records carry it. The committed copy of the first review does not, which is correct: the verdict required it "unchanged", and two of six sampled committed `REVIEW.md` files follow the same no-SPDX convention |
| (d) | every new Java test class run by a target reachable from `check`; no silent skip | **FAIL at this tip alone, PASS in the batch** — A8R-10, measured both ways. Not a skip-green: `CompilerAbiCheck` simply does not run. Master already carries the `compiler-test` target |
| (e) | no test hooks in production classes | **FAIL — A8R-3.** `Primops.putTestSpec` / `removeTestSpec` are public mutators on a production class, used only by the gate |
| (e) | case counts are distinct behaviours, not loop-padded | **PASS** — thirty distinct assertions; the first review's "count moves with the outcome" defect is fixed (`specWordOnlyToday` and its early `return` are gone). Recorded as 29 (A8R-6) |
| (f) | commits small, coherent, buildable, one concern each | **PARTIAL — A8R-5.** The three recreated commits are well shaped; `c8d04ddf` bundles at least six concerns over nine files. I compiled the tip and the base clean; I did not build the three intermediate commits |
| (g) | `Goal-0005-Category:` trailer on commits touching `jvm/rts` or `jvm/compiler` | **PASS** — `none` on all four code/doc commits; `b2fc7647` touches only `oracle/0000/evidence/`, so the rule does not apply. `tests.goal0005.test_order` green, 7 tests |
| (h) | no absolute machine paths or secrets in committed evidence beyond the existing convention | **PASS** — two `/Users/angerman` occurrences, both inside the verbatim first review; six sampled committed reviews carry between 2 and 11. Zero in the freeze document and zero in both new records |
| (i) | stayed inside its allowlist; did no other WP's work | **PARTIAL — A8R-1, A8R-8.** `Primops.Spec`, the `Codegen` ABI core and the `Admission` primop rule are its own. `Jstg.java` is not in its owner list and its previous freeze had explicitly deferred it to W0.9 — which then landed first, which is A8R-1. `jvm/compiler/check-abi.sh` duplicates a build recipe W0.3 owns. It correctly did not touch `Makefile`, `primops/`, `MANIFEST.json` or any oracle expectation |

Extra check asked for: the committed first review is **byte-identical** to the scratch original —
both `6c4361c8ba8da93888942d7e972f349a81ac9bf42be9ad37bd33deeeec26e535`, 664 lines, 37417 bytes,
`diff` empty. The scratch copy was not appended to after the commit.

---

## Summary of findings by severity

| ID | Sev | Where | One line |
|---|---|---|---|
| A8R-1 | HIGH | `Jstg.java:39-51`; `Admission.java:241-244`, `:584-592` | The tip does not apply to current master `c9f358ae`: W0.9-r2 replaced the `Jstg.Rep` enum this branch patched; six `isVoid()` compile errors remain even in the files that do apply, and the new rep rules use reference identity |
| A8R-2 | MEDIUM | freeze `:56-60` | The frozen bridge table says `Int64# -> INT` and `Word64# -> WORD`; the code says `INT64` / `WORD64` on 40 rows |
| A8R-3 | MEDIUM | `Primops.java:197-211` | `putTestSpec` / `removeTestSpec` are public test hooks on a production class (evidence rule 4) |
| A8R-4 | MEDIUM | `CompilerAbiCheck.java:115-128`; `Codegen.java:1409`, `:1433`; `Admission.java:571`, `:595` | The void/`State#` lane works — I proved it — and no test in the branch exercises it |
| A8R-5 | MEDIUM | `c8d04ddf` | One commit, nine files, at least six concerns; no failing-first proof for A8-2 or A8-3 |
| A8R-6 | LOW | `coord/REVIEW-QUEUE.md:130` | Recorded 29/29; the gate emits 30 ok lines |
| A8R-7 | LOW | freeze `:78-80` | "exit 3" where a primop refusal is a refused binding at process exit 0 |
| A8R-8 | LOW | `jvm/compiler/check-abi.sh` | A third build path duplicating W0.3's; no WP named to remove it |
| A8R-9 | LOW | `Reader.java:304` | `alt_type.arity` for `multi` is parsed and validated by nothing |
| A8R-10 | LOW | tip has no `Makefile` | A8-1 closes only with W0.3-r3; verified red alone and green together. Also: master's `compiler-test` leaf is red until this lands |
| A8R-11 | LOW | pre-existing | The two A8-13 items still reproduce on parent and tip alike |

The first round's four blockers (A8-1, A8-2, A8-3, A8-6) are all resolved or properly deferred with
a recorded obligation, and six of the seven MEDIUM items are closed. What remains is a stale base,
one wrong row in the frozen table, and two hygiene items the first consumer can carry.
