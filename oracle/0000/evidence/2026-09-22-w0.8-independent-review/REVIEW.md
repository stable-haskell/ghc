# W0.8 compiler ABI freeze — independent adversarial review

Reviewer: fresh read-only reviewer, prefix A8. Read-only throughout; no repository tree was modified.
Target: WP W0.8, branch `agent/grok/w0.8-compiler-abi`, tip `e082e0b5`, base `9c3bda62`.
Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.8-compiler-abi`.
Probes and both compilers were built under the session scratchpad only.

---

## VERDICT: DO-NOT-INTEGRATE

The three Java commits are, in substance, a good and behaviour-preserving change: `Spec` now
carries per-position representations, `Admission` gained real refusals, and generated class bytes
are unchanged on every corpus document I could compile (A8-V1 below). The reason to refuse this
tip is not the code — it is the **deliverable**. W0.8's product is an interface freeze that nine
Goal 0024 work packages will build against, and the frozen document asserts three guarantees that
execution refutes, promises one contract the code does not implement, and ships a gate that
nothing runs.

**Blocking, must precede integration:**

1. **A8-1 (HIGH)** — `tests/foundation/test_java_test_classes_are_gated` **FAILS on this tip** and
   passes on the parent. `CompilerAbiCheck` is run by no Makefile target. This is
   wave-plan section 4 evidence rule (5) and ALWAYS-CHECK (d), and it is *not* the permitted
   hash-drift red.
2. **A8-2 (HIGH)** — the freeze document's claim that PR-3 is closed "by construction" is false.
   PR-3's exact crash site is still reachable at `Codegen.java:1632`, verified by execution.
3. **A8-3 (HIGH)** — the freeze document's claim that PR-7 is closed "by construction" is false.
   PR-7's *named* scenario (a `Double#` lane fed to `+#`, compiling to `ladd` on raw IEEE bits) is
   still admitted and compiled, verified by execution. The branch's own planted negative tests only
   the `LIFTED` case, which is the one case the rule catches.
4. **A8-6 (MEDIUM)** — `Spec` freezes a void/`State#` slot contract in prose that has **no
   implementation**. W1.10, the first WP that builds on this freeze, cannot use it as frozen.

Items 2–4 are corrections to the normative text and a few lines of Java; they are cheap. I
recommend a new branch (`...-r2`) carrying the same three commits plus a fourth that corrects the
document, tightens the two rules to the strength the document claims (or weakens the document to
the strength the rules have), and implements or removes the void-slot contract.

**Recommendation asked for in CHECK 6 (freeze now, or split first): FREEZE NOW, SPLIT LATER** —
but only once the document is honest. Reasoning in A8-11.

---

## What Goal 0024 WPs can and cannot rely on from this tip

Can rely on (verified):

- `Primops.Spec(arity, results, argReps, resultReps, emitter)` with a validating canonical
  constructor; `argIsRef(i)` / `resultIsRef(i)`; `Primops.names()` in sorted order.
- All 240 registered rows are word-lane, so adding the first reference row cannot disturb an
  existing one (verified: `specWordOnlyToday`, and independently by my own Spec dump).
- Row names and arity/result counts agree **exactly** with the W0.5 generated table: 240 names,
  zero name differences, zero arity or result-count differences (A8-V2).
- Generated class bytes are unchanged versus the parent on every corpus document that compiles
  (A8-V1).
- `Codegen.primop` allocates an `Object` local for a reference position (`m.alloc(true)`, one slot)
  and a `long` local for a word position (two slots), and refuses a literal in a reference
  position. Structurally correct, but see A8-9: entirely unexercised.

Cannot rely on:

- Admission refusing a *representation* mismatch. It refuses only reference-versus-word. `DOUBLE`,
  `FLOAT`, `INT8` and `INT` are mutually interchangeable at every word-lane position (A8-3).
- Admission refusing a malformed result *shape*. Result **count** is checked against `Spec`;
  the unboxed-tuple alternative's binder count is checked nowhere (A8-2).
- `Spec.argSlots()` / `resultSlots()` excluding void positions. They return `arity` / `results`
  verbatim (A8-6).
- Six `narrow*` rows' result representations (A8-5).
- Any frozen interface for the compiler half of RC-2, which W1.10's `catch#`/`raise#` needs. It is
  declared out of scope by **both** W0.7 and W0.8 (A8-10).

---

## Findings

### A8-1 (HIGH) — the new Java test class is gated by nothing; a foundation test goes red

`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java:28` — FACT:

```java
 * W0.8 compiler ABI freeze checks: Spec inventory and Admission PR-3 / PR-7.
 * Driven as a standalone main for the module gate (Makefile owned by W0.3).
 */
public final class CompilerAbiCheck {
```

The branch touches five files and none is the `Makefile`. `grep -n 'compiler-test\|CompilerAbiCheck\|compiler/test' Makefile` returns nothing at the tip — FACT. `make jvm` compiles `jvm/rts/src`,
`jvm/compiler/src` and `jvm/rts/test`; it does not compile `jvm/compiler/test` at all, so even the
class files I ran came from a manual javac invocation by the writer, not from a target.

Confidence: **VERIFIED-BY-EXECUTION**. On the tip:

```
FAIL: test_every_jvm_test_entry_is_named_by_a_makefile_target
AssertionError: Lists differ: ['jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java'] != []
Ran 4 tests ... FAILED (failures=1)
```

On the parent tree (`/Users/angerman/Projects/zw3rk/jvm-ghc`, `9c3bda62`): `Ran 4 tests ... OK`.
So the branch introduces the failure.

Failure scenario: the freeze's entire verification story is 15 checks that no gate runs. A later WP
breaks `Spec` and every gate stays green, which is exactly the I2-1/I3-5 hole that foundation test
exists to close. The "Makefile owned by W0.3" deferral is real (the wave plan makes `Makefile`
single-owner) but W0.3 is itself `DO-NOT-INTEGRATE` right now, and no obligation file for this
exists in `coord/` — there are `W0.3-OBLIGATION-N10-1-bench-gate.md`, `W0.10-OBLIGATION-N10-2-…`
and several HOLD/NOTE files, and nothing recording the W0.8 gating debt. The READY line's notes
field records "residuals Codegen split/D6" and does not mention it either.

Suggested fix: either the coordinator adds the target in the integration commit (a `check-compiler`
or `gate-compiler-abi` unit that compiles `jvm/compiler/test` and runs
`ghcjvm.compiler.CompilerAbiCheck`), or W0.8 writes a `coord/W0.8-OBLIGATION-*.md` and the
coordinator holds this tip until W0.3 lands. Do **not** integrate with the foundation test red:
rule (6) of section 4 forbids excusing a known failure because the chosen gate does not run it.

---

### A8-2 (HIGH) — PR-3 is not closed by construction; the crash site is still live

`docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md:46-51` — FACT:

```markdown
## 3. PR-3 and PR-7 (by construction)

| Finding | Rule |
|---|---|
| PR-3 | `args.size() == spec.arity()` and `resultReps.size() == spec.results()` at Admission |
| PR-7 | For each arg/result *i*, document lane (`isRef`) equals Spec lane |
```

The two Admission checks are real and they work. But PR-3's recorded symptom is not a `resultReps`
length mismatch — it is an uncaught `IndexOutOfBoundsException` at the codegen site that consumes
the delivered values. That site is driven by the **alternative's binder count**, which neither
Admission nor `Codegen` compares against anything.

`jvm/compiler/src/ghcjvm/compiler/Codegen.java:1626-1636` at the tip — FACT:

```java
    if (t.equals("multi")) {
      Alt alt = c.alts().get(c.alts().size() - 1);
      int vi = 0;
      for (Binder b : alt.binders()) {
        Local l = m.bind(b);
        if (l != null) {
          load(vals.get(vi++), cb);
          store(l, cb);
        }
      }
```

`Admission.Check.results` (`Admission.java:583-606`) has `default -> {}`, so an `OpE` scrutinee
never reaches `continuationReps(c)`; the `CaseE` arm (`Admission.java:403-427`) validates each
alternative binder's reps individually and never counts them against the scrutinee.

Confidence: **VERIFIED-BY-EXECUTION**. A document shaped
`case (+# 1 2) of multi { default p q -> p }` with `resultReps = [INT]` — which **satisfies every
W0.8 rule**, since `Spec("+#").results() == 1` — gives, on the tip:

```
== multi alt with 2 binders over a 1-result primop
   admission refusal = null
   UNCHECKED java.lang.IndexOutOfBoundsException: Index 1 out of bounds for length 1
     at ghcjvm.compiler.Codegen.bindAndDispatch(Codegen.java:1632)
     at ghcjvm.compiler.Codegen.deliver(Codegen.java:1450)
     at ghcjvm.compiler.Codegen.primop(Codegen.java:1437)
== control: multi alt with 1 binder
   admission refusal = null
   codegen SUCCEEDED
```

Identical on the parent, so this is a *pre-existing* hole rather than a regression — but the freeze
document claims it is shut, and `Main.run` catches only
`Json.Refused | Codegen.Failure | Admission.Inconsistent`, so an unchecked exception leaves the
normative compiler at **exit 1** instead of the documented exit 3 refusal.

This matters more after the freeze than before it: W0.8's own scope line promises "result shapes
incl. unboxed tuples", and `multi` alternatives over unboxed-tuple primop results are precisely
what W1.10–W1.19 will emit.

Suggested fix: in the `CaseE` arm, when the scrutinee is an `OpE`, refuse unless
`continuationReps(c).size()` equals the flattened `resultReps` width; and make `Codegen`'s `multi`
arm throw a `Codegen.Failure` (recoverable, becomes a refusal) rather than indexing blind.
Tests: (−) the two-binder plant above asserting a *refusal*, proven to fail on `9c3bda62`;
(−) a one-binder alternative over `quotRemInt#` (two results, one consumer); (+) the existing
two-binder `quotRemInt#` positive stays green.

---

### A8-3 (HIGH) — PR-7 is not closed; its named scenario still compiles to `ladd` on IEEE bits

`jvm/compiler/src/ghcjvm/compiler/Admission.java:556-570` — FACT:

```java
      boolean haveRef = have.get(0).isRef();
      for (Rep r : have) {
        if (r.isRef() != haveRef) {
          refuse("primop " + name + " argument " + i + " mixes word and reference lanes");
          return;
        }
      }
      if (haveRef != spec.argIsRef(i)) {
        refuse("primop " + name + " argument " + i + " expects "
            + (spec.argIsRef(i) ? "reference" : "word") + " lane");
      }
```

The rule is two-valued: reference versus word. `Spec` now *carries* the exact representation
(`Rep.DOUBLE` versus `Rep.INT`), and Admission discards it. The research finding PR-7 is a
*representation* agreement finding; its headline sentence is "a `Double#` lane fed to `+#` compiles
to `ladd` on raw IEEE bits" (`docs/research/review-2026-09-21/02-admission-primops.md:50`).

Confidence: **VERIFIED-BY-EXECUTION**, on the tip:

```
== PR-7 named case: DOUBLE-lane local into +#
   refusal = null
   ADMITTED AND COMPILED (ladd on the given lane's bits)
== PR-7 variant: INT8-lane local into +#     refusal = null   ADMITTED AND COMPILED
== PR-7 variant: FLOAT-lane local into +#    refusal = null   ADMITTED AND COMPILED
== control: LIFTED-lane local into +#
   refusal = primop +# argument 0 expects word lane
```

The result side is the same rule and the same gap (`Admission.java:390-395` compares `isRef()`
only), so `resultReps = [DOUBLE]` on `+#` is admitted as well.

Test-genuineness note, which is the sharper half of this finding:
`CompilerAbiCheck.refuseWordPrimopGivenRef` (`:136-147`) plants `Rep.LIFTED` — the single lane
class the rule does catch. No planted negative exercises a word-to-word representation mismatch.
So the branch's gate certifies a strictly weaker property than the frozen document states, and a
reader of §3 would reasonably believe otherwise.

Failure scenario: a JSTG producer bug, or any future non-GHC frontend, feeds a `Double#` lane to
`+#`. The normative admitter accepts it, `ladd` runs on the IEEE bit pattern, and the program
silently computes a wrong number with no diagnostic at any layer. Defence-in-depth only while GHC
is the frontend (INV-COMP-004), which is why HIGH rather than CRITICAL — but the freeze is exactly
the document that tells nine WPs how much defence they have.

Suggested fix: compare `have.get(0)` to `spec.argReps().get(i)` exactly, after fixing A8-5, or
state plainly in §3 that the rule is lane-only and that representation agreement remains open with
its own finding ID. Tests: (−) `DOUBLE` into `+#`; (−) `INT` into `+##`; (−) `DOUBLE` as a
`+#` result rep; (+) the corpus positives stay green.

---

### A8-4 (MEDIUM) — "Spec inventory" is a spot-check, not a pin

`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java:63-84` — FACT:

```java
  private static void specInventory() {
    List<String> names = Primops.names();
    check("spec: at least 240 rows", names.size() >= 240, "got " + names.size());
    check("spec: +# present", Primops.supported("+#"), "missing");
```

The pin is a lower bound on the row count plus three named rows (`+#`, `quotRemInt#`,
`uncheckedIShiftL#`). The remaining rows' arities, result counts and representations are pinned by
nothing. There is no inventory digest and no ABI version constant, although the project has the
precedent: `jvm/rts/src/ghcjvm/rts/Abi.java:14` holds
`public static final String RTS_ABI = "ghc-jvm-rts-0.2-draft";`, which `Linker.java:93-94` enforces
at link time, and `docs/testing/GOAL-0006-FREEZE.md:83` cites it as a frozen surface.

Confidence: **CONFIRMED-BY-READING**.

Failure scenario: W1.16 (numeric families) edits `sized()` and flips `plusInt16#`'s argReps to
`WORD16`. `names.size()` is still 240, `+#` is untouched, all 15 checks stay green, and the freeze
silently moved under W1.11–W1.19, which are running concurrently by design.

Suggested fix: add a digest over the sorted `name|arity|results|argReps|resultReps` rendering — I
produced exactly that rendering for A8-V2, so the code is a few lines — and assert it equals a
constant recorded in the freeze document, with a comment saying that changing it is an ABI change
requiring a document revision. That converts §2 from prose into a pin.

---

### A8-5 (MEDIUM) — six `narrow*` rows freeze a result representation GHC does not have

`jvm/compiler/src/ghcjvm/compiler/Primops.java:388-390` — FACT:

```java
    if (bits < 64) {
      unary("narrow" + bits + base + "#", wide, t, narrowed(cb -> {}, bits, signed));
    }
```

`wide` is `Rep.INT`/`Rep.WORD` and `t` is `sizedRep(bits, signed)`, so `Spec("narrow8Int#")` has
`resultReps = [INT8]`. The pinned GHC table disagrees —
`.cache/ghc-native/src/compiler/GHC/Builtin/primops.txt.pp:1097`:

```
primop   Narrow8IntOp      "narrow8Int#"      GenPrimOp   Int# -> Int#
```

Confidence: **VERIFIED-BY-EXECUTION** for the extraction (my Spec dump against
`primops/generated/table.tsv` at `bb08f9a5`), **CONFIRMED-BY-READING** for GHC. All six rows:

| row | W0.5 table / GHC | W0.8 `Spec` |
|---|---|---|
| `narrow8Int#` | `Int# -> Int#` | `[INT] -> [INT8]` |
| `narrow16Int#` | `Int# -> Int#` | `[INT] -> [INT16]` |
| `narrow32Int#` | `Int# -> Int#` | `[INT] -> [INT32]` |
| `narrow8Word#` | `Word# -> Word#` | `[WORD] -> [WORD8]` |
| `narrow16Word#` | `Word# -> Word#` | `[WORD] -> [WORD16]` |
| `narrow32Word#` | `Word# -> Word#` | `[WORD] -> [WORD32]` |

These are the only six representation disagreements between the two tables once `Char#` is mapped
to `WORD` (A8-8). Harmless *today*, precisely because A8-3 leaves the check at `isRef()` and both
`INT` and `INT8` are non-reference. It becomes a wrong refusal of valid GHC output the moment
anyone tightens the rule the way A8-3 asks — the two findings must be fixed in that order.

Suggested fix: `unary("narrow" + bits + base + "#", wide, wide, narrowed(...))`; the emitter is
unchanged, only the declared result rep moves. Tests: assert these six rows' reps against the W0.5
table row-by-row rather than by eye.

---

### A8-6 (MEDIUM) — the void/`State#` slot contract is frozen in prose and absent from the code

`docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md:33-38` — FACT:

```text
Spec(arity, results, argReps, resultReps, emitter)
  arity / results     include future zero-width (State#) positions
  argReps / resultReps length == arity / results; Rep.isRef() ⇒ reference lane
  Emitter             receives only non-void slots, left to right
```

The implementation of "receives only non-void slots" is
`jvm/compiler/src/ghcjvm/compiler/Primops.java:88-96` — FACT:

```java
    /** Non-void argument count (equals {@link #arity()} until void positions exist). */
    public int argSlots() {
      return arity;
    }

    /** Non-void result count (equals {@link #results()} until void positions exist). */
    public int resultSlots() {
      return results;
    }
```

and `Codegen.java:1404-1420`, whose `ai` counter is written as though it skipped voids but never
does — there is no branch on a void rep anywhere in the method, only the comment
`// Future void Spec positions skip a slot; today's table has none.`

Confidence: **CONFIRMED-BY-READING**. `Jstg.Rep` (`Jstg.java:39-45`) has no void member, and §2 of
the freeze forbids adding one ("Do **not** add `VOID` to `Jstg.Rep` here; W0.9 may name it"), so
the contract is not merely unimplemented — it is currently *unrepresentable*.

Failure scenario: W1.10 is the first consumer and needs `catch# :: (State# RealWorld -> …) -> …`
with a `State#` position. It finds `argSlots() == arity`, so it must change `Spec` — a
single-owner file, frozen, held by no one during Wave 1 — before it can emit anything. The freeze
therefore does not freeze the one thing its first dependant needs, and W0.9 (which may name `VOID`)
is itself `DO-NOT-INTEGRATE`.

Suggested fix: pick one. Either (a) implement it now — a void predicate on `Rep` or a sentinel, a
real skip in both loops, and a planted row with a void position proving `argSlots() < arity` and
that the emitter sees the shorter array; or (b) delete `argSlots()`/`resultSlots()` and the
"receives only non-void slots" line, and state that void positions are W0.9/W1.10's to design. (b)
is honest and cheap; (a) is better but needs `VOID`, which §2 defers. Shipping the prose without
either is the one option that misleads.

---

### A8-7 (MEDIUM) — a gate check that the freeze's own downstream section requires to be deleted

`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java:86-103` asserts every registered row is
word-lane. `docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md:90-91` — FACT:

```markdown
Goal 0024 W1.10+ may add Spec rows with reference and zero-width positions and
emitters that use `aload`/`astore`. Admission and `primop` already read Spec
lanes; no second table.
```

The first reference-lane row makes `specWordOnlyToday` fail. W1.10 will then edit a check in a
freeze gate after observing it fail, which is the shape INV-TEST-003 exists to catch, and the
reviewer of W1.10 has nothing authorising it.

Confidence: **CONFIRMED-BY-READING**.

Note also that the method `return`s inside the loop on the first offending row, so the trailing
`check("spec: all current rows are word-lane", true, "")` is skipped on failure and the suite
reports fourteen checks instead of fifteen. Minor, but a case count that moves with the outcome is
awkward for a gate.

Suggested fix: rename the check to what it actually pins — "no row's lane changed without a
document revision" — and fold it into the A8-4 digest, which then covers reference rows by
construction. Failing that, state in §7 that W1.10 is pre-authorised to replace this specific check
and that the replacement must still pin the pre-existing 240 rows as word-lane.

---

### A8-8 (MEDIUM) — no stated bridge from the W0.5 generated table to `Spec`

The wave plan's W0.5 says the generated table is what "`Admission` and `Primops` read". The freeze
document's §7 says "no second table", which reads as a commitment, but no section states the
mapping or the path to generation. The two vocabularies are not the same kind of thing — FACT,
measured at `bb08f9a5` and on this tip:

- W0.5 `primops/generated/table.tsv` uses GHC surface type names. Across the 240 implemented rows
  the vocabulary is thirteen tokens: `Char# Double# Float# Int# Int16# Int32# Int64# Int8# Word#
  Word16# Word32# Word64# Word8#`. Across all 585 rows it is 66 tokens and not yet normalised —
  several entries are fragments of multi-line signatures such as
  `(((State# RealWorld -> (# State# RealWorld`.
- W0.8 `Spec` uses `Jstg.Rep`, seventeen members, of which `LIFTED`/`UNLIFTED`/`BOXED` are the
  reference kinds and `ADDR`/`VEC` are unused by any current row.

So the map is many-to-one and lossy. `Char#` is the declared loss
(`GOAL-0024-COMPILER-ABI-FREEZE.md:44`: "Char# is Spec-classified as `WORD` (no separate Char
Rep)"), affecting eight rows: `chr# ord# eqChar# neChar# ltChar# leChar# gtChar# geChar#`. That one
is defensible — real JSTG documents carry `Jstg.Rep`, which has no `CHAR`, so `WORD` is what a
document can actually say. The undeclared losses are ahead: W0.5 distinguishes `Array# a`,
`MutVar# s a`, `MVar# s a`, `TVar# s a`, `ThreadId#`, `StablePtr#`, `Weak#`, `ByteArray#` and
`State# RealWorld`, and `Spec` will collapse every one of them into one of three reference kinds.

Confidence: **VERIFIED-BY-EXECUTION** for both vocabularies and the row-level comparison.

Answering CHECK 1's question directly: the freeze is **name- and arity-compatible** with the W0.5
table (A8-V2: zero name differences, zero arity or result-count differences across all 240 rows) and
**not rep-vocabulary-compatible**. That is fine as a design — one table generates, the other is the
compiler's internal lane view — but it needs to be written down, or Goal 0024 does get two tables,
which is the thing §7 says it will not.

Suggested fix: add a section giving the `GHC type name -> Jstg.Rep` map, naming `Char#` and the
reference collapse as intentional, and saying which WP writes the generator that emits `Spec` rows
from `primops/generated/table.jsonl`, and whether the reference kind comes from the table or from a
hand-maintained side list.

---

### A8-9 (MEDIUM) — the reference lane is dead, untested code that six WPs depend on

`Codegen.java:1416-1432` is the new lane-aware path. `specWordOnlyToday` proves no registered row
has a reference position, so `spec.argIsRef(i)` and `spec.resultIsRef(i)` return `false` for every
call made anywhere today — FACT, and I confirmed it independently from my Spec dump. Therefore
`m.alloc(true)`, the `"has no reference local"` failure, and any `aload`/`astore` emitter path have
**never executed**.

Confidence: **CONFIRMED-BY-READING** plus **VERIFIED-BY-EXECUTION** of the premise (no reference
rows exist).

I read the path closely and found no defect in it: `Method.alloc(true)` takes one slot versus two
(`Codegen.java:244-248`), `Val.ref()` derives from `Local.ref()` (`:273-277`), so a reference result
delivers as a reference, and a literal in a reference position is refused rather than silently
stored. That is the right shape. But "looks right, never ran" is a poor foundation for
W1.11–W1.19 running in parallel, and the freeze document does not say the path is unexercised.

Suggested fix: register one test-only reference row, or better, land W1.10's first real row inside
this WP so the freeze ships with its reference lane exercised end to end — that is the strongest
argument for widening W0.8 slightly rather than freezing a promise. At minimum, say in §7 that the
reference path has no executing test and that W1.10 owns the first one.

---

### A8-10 (MEDIUM) — RC-2's compiler half is out of scope in both freezes

`GOAL-0024-COMPILER-ABI-FREEZE.md:26-27` — FACT: "**Out of scope:** … RC-2 `ResumePoint` (W0.7)".
W0.7's freeze document, `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md:20` at
`agent/grok/w0.7-rts-iface-r2` — FACT: its out-of-scope line reads "… Scheduler inbox apply;
**compiler resume labels (RC-2 option B)**; oracle edits."

So W0.8 points at W0.7 for RC-2 and W0.7 excludes the compiler side of it. The wave plan makes
W1.10 (`catch#`, `raise#`, `raiseIO#`, mask) depend on both, and a `catch#` that can block needs
`State#` threading (A8-6) and a compiler resume label together.

Confidence: **CONFIRMED-BY-READING** of both documents.

Answering CHECK 5's last question: **no**, the freeze does not reference the W0.7 freeze for the
`State#`/`BLOCK` interplay. It names W0.7 once, to disclaim.

Suggested fix: one paragraph naming which WP owns the compiler-side resume descriptor and what
`Spec` will need from it, or an `OPERATOR-QUESTIONS.md` entry if that is a genuine fork. Cross-link
the two freeze documents by path either way — they are in the same directory and are meant to be
read together.

---

### A8-11 (LOW) — the residuals are recorded loosely; recommendation on split ordering

`GOAL-0024-COMPILER-ABI-FREEZE.md:27-29` calls the split a "tracked residual" and §5 marks D6
"**placement only**" with the numeric envelope "still **OPEN**". Neither names a follow-up WP id.
The READY line says only "residuals Codegen split/D6". `coord/` has obligation files for W0.3 and
W0.10 and none for W0.8.

Confidence: **CONFIRMED-BY-READING**.

CHECK 6 also asks whether the document says what Goal 0024 WPs may touch in `Codegen.java` while
the split is pending. It does, and this is the branch's best section: §4 assigns `primop`,
`argVal`/`staticVal`, load/store, `writeArgs`/`writeResults`, `repOf` and the `deliver` entry to
**Values**, and `call`, `returnBlock`, `enterReturnBlock`, `enterThenCase` and frame push/pop to
**Frames**, both coordinator-owned, with "must not invent a second primop Spec or a second
register-lane policy" binding the other planned files. For six WPs sharing one 2434-line file
that is the right instrument, and it is more useful than the split would be on its own.

**Recommendation: freeze now, split later.** Three reasons. First, the split's gate is
byte-identical class output on the whole corpus, and I could only assemble sixteen compilable
documents (A8-V1) — the corpus needed to *pass* that gate honestly does not exist in a runnable
state on this machine today, so ordering the split first blocks Wave 1 behind corpus work.
Second, §4's ownership table already buys most of the conflict avoidance the split was for, at a
fraction of the risk. Third, the split touches every line of the file W1.10–W1.19 are about to
edit; doing it *after* the first family lands means rebasing one mechanical refactor onto real
work rather than rebasing nine WPs onto a refactor.

Suggested fix: give the residual a WP id in `state/goal-state.json`'s `work_packages` graph
(coordinator-owned), record the D6 numeric envelope as an operator question or a
`RESOURCE-BUDGETS.md` row owned by a named WP, and cite both ids in §5 and §1.

---

### A8-12 (LOW) — document defects

- `GOAL-0024-COMPILER-ABI-FREEZE.md:8` has trailing whitespace; `git diff --check 9c3bda62..e082e0b5`
  reports it as the branch's only whitespace error — FACT.
- `:27-28` says "mechanical **nine**-file `Codegen` split". The wave plan's W0.8 entry names ten:
  `CodegenTypes, Names, ClassEmit, Manifest, FreeVars, Frames, Calls, Closures, Cases, Values` —
  FACT. A frozen document should not miscount the thing it defers.
- `:9` cites `coord/drafts/W0.8-compiler-abi/`, a path outside the repository. Harmless — the
  existing convention does this — but it means a reader of the tracked tree cannot follow the
  citation.

Confidence: **CONFIRMED-BY-READING**.

---

### A8-13 (LOW, pre-existing, not this branch's) — two observations from the corpus run

Recorded because the coordinator will want them, and flagged clearly as **not regressions**: both
reproduce identically on `9c3bda62`.

1. `jstg2/fixtures/pos.C3Clos-O0.json`, a tracked positive fixture, crashes the normative compiler:
   `NullPointerException` at `Codegen.functionVal(Codegen.java:1065)` via `argVal` → `oversatCall`,
   leaving **exit 1** rather than a refusal. Same failure mode as A8-2 and the same escape from
   `Main.run`'s catch clause.
2. A refusal diagnostic renders a key set in `HashSet` iteration order, so the same input produces
   different stderr on different runs:
   `keys [...] are not [module, externals, format, …]` versus
   `are not [module, requires, opt_flags, …]` for one document across two runs. Non-reproducible
   diagnostics are awkward for a differential harness.

Confidence: **VERIFIED-BY-EXECUTION** for both.

---

## Verification I ran

### A8-V1 — byte-identity of generated classes, parent versus tip

The wave plan's gate for the `Codegen` split is byte-identical class output on the whole corpus.
The branch **recorded no such comparison** — there is no evidence directory, and the READY line
claims only `CompilerAbiCheck 15/15 + javac -Werror = OK`. So I ran it.

Method: `git archive` both commits' `jvm/` trees into the scratchpad; `javac --release 25
-Xlint:all -Werror` each (both clean, and the tip's new test class compiles clean too); run
`ghcjvm.compiler.Main --jar` from each over the same documents; `cmp` the JARs, which are built
sorted with fixed entry times and no manifest and so are byte-comparable.

Corpus: the sixteen GHC-captured positive documents in `jstg2/fixtures/pos.*.json`.

| result | count |
|---|---|
| JARs byte-identical | 15 |
| JARs differing | 0 |
| exit status differing between parent and tip | 0 |
| non-zero on both (A8-13 item 1) | 1 |

**No behaviour difference detected.** This supports the branch's behaviour-preservation claim for
the rows and shapes those documents cover.

Honest limits, which the coordinator should weigh rather than treat this as the gate discharged:
sixteen documents is well short of "the whole corpus", and short of the twenty this review was
asked for. I tried `.build/corpus-jstg/` (32 documents, 30 programs) and **every one is stale** —
they carry the pre-`interface`/`profile` key set and are refused at the document level by parent and
tip alike:

```
document: keys [bindings, constructors, externals, format, module, opt, opt_flags,
producer, requires, tycons, version] are not [module, externals, format, producer,
constructors, bindings, interface, opt, profile, version, tycons, opt_flags, requires]
```

`oracle/0005/corpus` holds Haskell sources (`Main.hs`, `ARGS`, `EXPECT`), not JSTG, so a real
whole-corpus comparison needs the frontend build, which this review is not permitted to run. **The
whole-corpus byte-identity gate named in the wave plan remains undischarged**, and it should be run
by the coordinator before the split WP, not merely before this one.

### A8-V2 — `Spec` against the W0.5 generated table, all 240 rows

Method: dump `name / arity / results / argReps / resultReps` for every row from the tip's own
`Primops.names()`; join against `primops/implemented-specs.tsv` and
`primops/generated/table.tsv` at `bb08f9a5`.

| comparison | result |
|---|---|
| rows in each | 240 in `Spec`, 240 marked `implemented` in the W0.5 table |
| names present in one and not the other | 0 |
| arity or result-count disagreements | 0 |
| representation disagreements, `Char#` mapped to `WORD` | 6, all `narrow*` (A8-5) |
| rows where W0.5 uses a rep `Jstg.Rep` lacks | 8, all `Char#` (A8-8, declared) |

### A8-V3 — reachability probes

Two scratchpad probes built against the tip's compiled classes, described in A8-2 and A8-3, each
with a passing control. Both were also run against the parent to establish that A8-2 is a
pre-existing hole rather than a regression.

### Tests executed

| test | command | result |
|---|---|---|
| `CompilerAbiCheck` (tip) | `java -cp … ghcjvm.compiler.CompilerAbiCheck` | **15 checks, 15 ok, exit 0** |
| Java test gating (tip) | `timeout 300 nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated -v` | **4 tests, 1 FAILED** (A8-1) |
| Java test gating (parent) | same, in the main tree at `9c3bda62` | 4 tests, OK |
| `Goal-0005-Category` order (tip) | `timeout 300 nix develop --command python -m unittest tests.goal0005.test_order` | 6 tests, OK |
| `javac --release 25 -Xlint:all -Werror` | `jvm/rts/src`, `jvm/compiler/src`, `jvm/compiler/test`, both commits | clean, no warnings |

`make jvm` was not run as a target: the worktree already carried current `.build/jvm` classes, and
I reproduced the same compilation explicitly in the scratchpad for both commits, which the
byte-identity comparison required anyway. `tests/e2e/test_compiler_regressions.py` was not run —
it needs the frontend build, which the review contract forbids. `make check` / `make ready` /
`make check-report` were not run, per the review contract.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | author and committer exactly `Moritz Angermann <moritz@zw3rk.com>` on all three commits | **PASS** |
| (a) | no `Co-authored-by`, `cursoragent`, "generated by" or tool attribution | **PASS** |
| (b) | does not touch `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, `NORMATIVE_DOCS` | **PASS** — five files only; the freeze document is `docs/architecture/`, which is the established home for an interface freeze (W0.7 uses `docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md`), not the single-owner `docs/testing/*FREEZE*` |
| (c) | SPDX on every new tracked file | **PASS** — `// SPDX-License-Identifier: Apache-2.0` on `CompilerAbiCheck.java`, `<!-- … -->` on the freeze document. (The `docs/research` convention carries no SPDX comment, so `docs/architecture` carrying one is stricter, not looser.) |
| (d) | every new Java test class run by a target reachable from `check`; no silent skip | **FAIL — A8-1.** `CompilerAbiCheck` is named by no target and is not even compiled by one. It does not skip-green; it simply never runs |
| (e) | no test hooks in production classes | **PASS** — `Primops.names()` is the only new public surface and is an ordinary deterministic accessor, used by the freeze checks and suitable for the A8-4 digest |
| (e) | case counts are distinct behaviours, not loop-padded | **PASS with a caveat** — the fifteen checks are distinct assertions; A8-7 notes one is skipped when it fails, so the count moves with the outcome |
| (f) | commits small, coherent, buildable, one concern each | **PASS** — Spec annotation / rule enforcement / document plus gate. I compiled the tip and the base; `9c3bda62` and `e082e0b5` both build clean. I did not build the two intermediate commits |
| (g) | `Goal-0005-Category:` trailer on commits touching `jvm/rts` or `jvm/compiler` | **PASS** — `none` on all three; `tests.goal0005.test_order` green |
| (h) | no absolute machine paths or secrets in committed evidence | **PASS** in the tracked diff. A8-12 notes the freeze document cites the out-of-tree `coord/drafts/…` path, per existing convention |
| (i) | stayed inside its allowlist; did no other WP's work | **PASS** — `Primops.java` `Spec`, the `Codegen` ABI core, the `Admission` primop rule, plus its own freeze document and test. It correctly did **not** touch the `Makefile` (W0.3), `Jstg.Rep` (W0.9) or `primops/` (W0.5) — the restraint that causes A8-1 and A8-6 is itself correct behaviour |

---

## Summary of findings by severity

| ID | Sev | Where | One line |
|---|---|---|---|
| A8-1 | HIGH | `jvm/compiler/test/…/CompilerAbiCheck.java:28`; `Makefile` | No gate runs the freeze's 15 checks; a foundation test goes red on the tip and is green on the parent |
| A8-2 | HIGH | `Codegen.java:1632`; freeze `:46-51` | PR-3 not closed; the crash site is reachable through a document that satisfies every W0.8 rule |
| A8-3 | HIGH | `Admission.java:556-570`; freeze `:46-51` | PR-7 not closed; `Double#` into `+#` still compiles to `ladd` on IEEE bits, and the planted negative tests only the case that works |
| A8-4 | MEDIUM | `CompilerAbiCheck.java:63-84` | "Spec inventory" is a lower bound plus three rows, not a pin; no digest, no ABI constant |
| A8-5 | MEDIUM | `Primops.java:388-390` | Six `narrow*` rows declare a result rep GHC does not have |
| A8-6 | MEDIUM | `Primops.java:88-96`; freeze `:33-38` | The void/`State#` slot contract is prose only; `argSlots()` returns `arity` |
| A8-7 | MEDIUM | `CompilerAbiCheck.java:86-103`; freeze `:90-91` | A gate check the freeze's own §7 requires W1.10 to delete |
| A8-8 | MEDIUM | freeze `:40-44`, `:88-92` | No stated bridge from the W0.5 generated table's vocabulary to `Jstg.Rep` |
| A8-9 | MEDIUM | `Codegen.java:1416-1432` | The reference lane has never executed and the freeze does not say so |
| A8-10 | MEDIUM | freeze `:26-27` | RC-2's compiler half is out of scope in both W0.7 and W0.8; W1.10 needs it |
| A8-11 | LOW | freeze `:27-29`, §5 | Residuals recorded without WP ids; recommendation: freeze now, split later |
| A8-12 | LOW | freeze `:8`, `:27-28`, `:9` | Trailing whitespace; "nine-file" where the wave plan names ten; out-of-tree citation |
| A8-13 | LOW | `Codegen.java:1065`; `Reader`/`Json` | Pre-existing, not this branch: a tracked positive fixture NPEs to exit 1; a refusal message renders in `HashSet` order |

No CRITICAL findings. The branch is clean on every metadata and scope check except (d).
