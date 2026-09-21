<!-- SPDX-License-Identifier: Apache-2.0 -->
# Read-only adversarial review — Java JSTG→classfile code generator

Scope: `jvm/compiler/src/ghcjvm/compiler/{Codegen,LocalFunctions,Jstg,Reader,Main}.java`,
read against `jvm/rts/src/ghcjvm/rts/{Abi,Code,Info,Dispatcher,Apply,Fiber,Pap}.java`,
ADR 0011/0012/0013, `docs/spec/JSTG-V2.md`, `docs/architecture/GOAL-0022-INTERFACE-MAP.md`
and the open findings of `docs/research/CODEBASE-REVIEW-2026-09-15.md`.
Tree state: `master` at `4b33af2d`. Nothing in the repository was modified.
Every claim below is labelled FACT (quoted code or observed output), INFERENCE or HYPOTHESIS.

## (a) What the component is, and how mature it is

1. `Codegen` lowers one JSTG v2 module document to one `final class … extends ghcjvm.rts.Code`
   plus a canonical-JSON link manifest, using the JDK 25 Class-File API only (ADR 0011).
2. Every top-level function, thunk/CAF, join point, local known function, let-bound thunk,
   let-bound function value, return point and shared case continuation becomes a numbered
   *block*: a private `int b<label>(Fiber)` method, selected by a `tableswitch` in `run`.
3. No block ever calls another block's method: transfers are status returns (`CONTINUE`,
   `RETURN`, `YIELD`, `ENTER`) through `Dispatcher.run`, so the Java stack depth is a
   constant (ADR 0012 §4, INV-STACK-001/004). This is structurally true in the emitted code.
4. Continuations are data (`Tail` / `Scrut` / `ToBlock`), which makes a continuation's live
   set computable; a non-tail call pushes exactly that set as an explicit frame.
5. Frame discipline is consistent end to end: push words, then refs, then the return `Info`
   (`call` 1272-1290); pop in exact reverse (`returnBlock` 1744-1765); `Info.wordSlots/refSlots`
   match what `Code.unwind` and `Fiber.snapAndPop` consume. FACT, by reading both sides.
6. Per-binding refusal with a retry loop (`Main.compileModule` 184-199) implements ADR 0012 §8:
   one refused binding does not refuse the module.
7. Determinism is taken seriously: every table is a `LinkedHashMap`, every free-variable set is
   sorted through a `TreeSet` keyed on the canonical identity, and the manifest sorts `refs`
   before rendering. I found no `HashMap` iteration reaching output. FACT.
8. Maturity: **good for the corpus it was built against, brittle outside it.** The ABI core
   (frames, registers, live extent, fuel, literals, NaN/-0.0 matching, lane widths) is careful
   and correct as far as I could check it. The *edges* are not: one very common Haskell shape
   emits an unverifiable class (CG-1), and JVM structural limits are neither bounded nor tested,
   contrary to an explicit ADR 0011 §5 obligation (CG-2).
9. Structure: 2434 lines in one file against the ~1000-line project guideline, with eight
   distinct concerns interleaved. A concrete split is proposed in (d).
10. Two findings of the 2026-09-15 review are still open as written there (M-compiler-1 → CG-4,
    L-compiler-8 → CG-5); L-compiler-3 is effectively closed by spec rule V6.4 (see CG-9).

## (b) Findings

| ID | Severity | Where | Claim | Confidence |
|---|---|---|---|---|
| CG-1 | CRITICAL | `Codegen.java:774-776, 861-879` | A recursive let-bound escaping closure emits `aload` of a local stored only later; the class fails JVM verification and the whole program fails to load, while the compiler exits 0 | VERIFIED-BY-EXECUTION |
| CG-2 | HIGH | `Codegen.java:304-313, 362-398, 409-427` | No bound on method size / constant-pool size / block count, no sharding; the resulting failure has no owner, so one oversized module aborts the whole compilation | VERIFIED-BY-EXECUTION (mechanism) + CONFIRMED-BY-READING (handling) |
| CG-3 | MEDIUM | `Codegen.java:306-307, 2105-2118` | `catch (IllegalArgumentException …)` swallows `NumberFormatException` from `literal()` and reports a module-wide "class emission failed" instead of refusing the binding | VERIFIED-BY-EXECUTION |
| CG-4 | MEDIUM | `Reader.java:213, 268`; `Main.java:74-84` | Malformed hex in a `string` item throws an uncaught `NumberFormatException`: stack trace, exit 1, outside the documented 0/2/3/4 contract | VERIFIED-BY-EXECUTION |
| CG-5 | MEDIUM | `Codegen.java:169-175` | A unit id containing `.` makes `ClassDesc.ofInternalName` throw `IllegalArgumentException` from the constructor, outside every catch → exit 1 | VERIFIED-BY-EXECUTION (mechanism); reachability INFERENCE |
| CG-6 | MEDIUM | `Codegen.java:1624-1647` | `alg` dispatch is a linear `lcmp`/`ifne` chain with every alternative inlined; a wide `case` is O(n) at run time and blows the 64 KiB method limit (CG-2) | CONFIRMED-BY-READING |
| CG-7 | LOW | `Reader.java:282-288` | Spec V6.2 ("a reader refuses a non-empty `arg_reps`") is not implemented; `ConE.argReps` is parsed and never read | CONFIRMED-BY-READING |
| CG-8 | LOW | `Codegen.java:2120-2129, 2172-2191` | `allocate` and `readFields` both assume argument/binder count equals `field_reps` length, never checked; a mismatch silently picks a different `Con` shape or throws `IndexOutOfBoundsException` | CONFIRMED-BY-READING |
| CG-9 | LOW | `Codegen.java:1576-1588, 2225-2237` | A `multi` case with an empty `alts` throws `IndexOutOfBoundsException` (uncaught RuntimeException) rather than refusing | CONFIRMED-BY-READING |
| CG-10 | LOW | `Codegen.java:1730-1737, 1511-1519` | Return blocks never `capacity()`-check their result lanes; a >32-value continuation emits `f.w[32…]` reads instead of a compile-time refusal | CONFIRMED-BY-READING |
| CG-11 | LOW | `Codegen.java:1785-1808, 247-253` | Zero-width locals are filtered in `localThunks`/`liftedLocals` but not in `freeCont`/`repOf`; an inconsistency that can refuse a binding with "local … is not in scope" | CONFIRMED-BY-READING (reachability HYPOTHESIS) |
| CG-12 | LOW | `Codegen.java:491-502, 683-687, 787-790` | Fixed emission order (functions → thunks → function values → constructors) refuses a mixed recursive `let` group whose thunk names a sibling function value | CONFIRMED-BY-READING |
| CG-13 | LOW | `Admission.java:92-112`; `Codegen.java:2028` | Per-lookup linear scans (`top()`, `imports.indexOf`) and whole-module re-emission per refused binding: compile cost grows superlinearly in module size | CONFIRMED-BY-READING (no measurement, no performance claim) |
| CG-14 | LOW | `Codegen.java:333-335, 2079` | Dead code: the `failures.isEmpty()` guard cannot fire, `staticVal`'s `id.isLocal()` branch is unreachable, `ConE.argReps` unused | CONFIRMED-BY-READING |

---

### CG-1 (CRITICAL) — a recursive escaping closure emits an unverifiable class

`Codegen.java:774-776` binds the slot, and the `Pap` payload at `861-879` **reads** it before
the `astore` that defines it:

```java
    for (Bind b : funs) {
      BlockSpec spec = newBlock(Abi.FUNCTION, b.binder().id().pretty());
      Local slot = m.bind(b.binder());          // slot allocated, never stored yet
      plans.add(new FunPlan(b, spec, slot, List.of()));
    }
    …
      for (int i = 0; i < refs.size(); i++) {
        cb.dup();
        cb.ldc(i);
        cb.aload(envLocals.get(refs.get(i).key()).slot());   // self-reference: undefined local
        cb.aastore();
      }
      …
      cb.invokespecial(CD_PAP, "<init>", MT_PAP_INIT);
      cb.astore(p.slot().slot());                            // defined only here
```

`localThunks` (692-699) solves exactly this problem for thunks by allocating the `Thunk`
first and filling its environment afterwards (`setEnv`). `localFunValues` has no such
two-phase form, and `Admission` admits the shape: `Admission.java:428-430` accepts a
`let rec` binding of `isFunValueShape`, and `:437` evaluates its right-hand side in the
recursive environment.

**Failure scenario (executed).** Source:

```haskell
entry n = let go k = case k of { 0# -> n ; _ -> go (k -# 1#) } in apply1 go n
```

`go` is self-recursive and also passed as a value, so `LocalFunctions` drops it from the known
set and it becomes a heap `Pap`. The frontend emits (FACT, from the generated document)
`binder: go, rhs closure, update reentrant, free [go, n], args [k]` inside `"rec": true`.
The compiler then reports success:

```
$ java -cp …compiler.jar:…rts.jar ghcjvm.compiler.Main --jar program.jar R3RecFun.jstg.json
(only the usual $trModule Addr# refusals)            exit 0
```

and the emitted method reads local 4 at bci 41 and writes it at bci 65 (FACT, `javap -c`):

```
   41: aload         4
   …
   62: invokespecial #48   // ghcjvm/rts/Pap."<init>":(…)V
   65: astore        4
```

Running it:

```
$ java -cp …rts.jar ghcjvm.rts.Main program.jar R3RecFun.entry 3
ghc-jvm: load failed: hs/main/R3RecFun: fails verification: Bad local variable type
  in hs/main/R3RecFun::b1(Fiber) @41 (reference_check is not assignable from bogus_type)
exit 5
```

Reproduced identically at `-O0` and `-O1`. The whole program is unloadable, not just the one
binding — and the diagnostic names a JVM local, not a Haskell binding. Even if the verifier
accepted it, the semantics would be wrong: the `Pap` would capture whatever the slot held
instead of tying the knot. A mutually recursive group has the same defect (plan *i* reads the
slot of plan *j>i*).

**Suggested fix.** Give `localFunValues` the two-phase shape `localThunks` already uses:
add a mutable-payload constructor path (e.g. `Pap.withEnv(Info fun, int arityLeft)` +
`setEnv(long[], Object[], byte[])`, published before any consumer under ADR 0013 §1
confinement, with the final-field freeze argument restated in the ADR), allocate every
`Pap` of the group, `astore` each slot, then fill the payloads. If that is judged too large
for this goal, the *minimum* correct behaviour is an explicit per-binding refusal:
in `localFunValues`, if any `p.free()` names a binder of the same `let` group, throw
`Failure("recursive function value " + id, owner)` — the analogue of
`Admission.java:420-422`'s "recursive let-bound constructors" refusal. Silently emitting an
unverifiable class violates INV-TEST-002 and ADR 0012 §8.

**Regression tests.**
- Failing case (−): `tests/e2e/fixtures/<review>/R3RecFun/R3RecFun.hs` as above; assert the
  compiler exits 0 **and** the launcher exits 0 with the native oracle's output, at `-O0` and
  `-O1`. With the minimal fix instead, assert compiler exit 0 with a per-binding refusal naming
  `entry` and launcher exit 3 "link refused", never exit 5 "fails verification".
- Adjacent positive (+): the same module with `go` non-recursive
  (`let go k = k +# n in apply1 go n`) must still compile, verify and produce the oracle's
  answer — this is today's `N02Lambda` shape and guards against over-refusal.
- Add a bytecode-level guard: a test that loads every class of every corpus JAR through the
  checked loader and fails on any verification error, so the class of defect cannot recur
  silently.

---

### CG-2 (HIGH) — no JVM structural limits are enforced, and the failure is module-wide

`Codegen.compile` turns every `IllegalArgumentException` from the Class-File API into an
**ownerless** `Failure` (`Codegen.java:304-313`):

```java
    try {
      return ClassFile.of().build(thisClass, this::buildClass);
    } catch (IllegalArgumentException | IllegalStateException e) {
      throw new Failure(className + ": class emission failed: " + e.getMessage());
    } catch (RuntimeException e) {
      if (e.getCause() instanceof Failure f) {
        throw f;
      }
      throw e;
    }
```

and `Main.compileModule:189-193` rethrows any ownerless failure, which propagates out of the
loop over *all* modules in `Main.compile:118-125` — so one module aborts the whole program
compile with exit 3.

Three unbounded quantities reach a hard JVM limit:

- `<init>` emits the whole `Info` table inline: **22 bytes per block measured** on the
  generated `R3RecFun` (`javap -c`: block entries at bci 25→47→69→91), rising toward ~38 bytes
  once constant-pool indices pass 255 and `ldc_w` is required. INFERENCE: the 64 KiB method
  limit is reached somewhere around 1 700–3 000 blocks.
- `run` costs 4 bytes of `tableswitch` plus a 6-byte case body per block (FACT, `javap -c`),
  ~6 500 blocks to the limit.
- A single block method holds a whole function body between non-tail calls; one wide `case`
  (CG-6) can exceed 64 KiB on its own.

Blocks are created per top-level binding, per join point, per local function, per let-bound
thunk, per function value, per non-tail call and per shared case continuation, so a few hundred
ordinary top-level bindings suffice. ADR 0012 §1 anticipates this ("When size limits require it,
the module also has shard classes"); `grep -rni shard jvm/` finds only the comment in
`Code.java:5` — **sharding is not implemented**. ADR 0011 §5 requires the Java compiler to
re-establish "method size, constant-pool limits, deterministic refusal of oversized forms"
with its own tests; `grep -rn "65535\|Code length" jvm/ tests/` finds none.

**Failure scenario (mechanism executed).** A probe against the same JDK 25 Class-File API:

```
3 huge-method: java.lang.IllegalArgumentException: Code length 159750 is outside the allowed range in m()void
4 huge-cp:     java.lang.IllegalArgumentException: 160046 is not a valid index. Entry: Code
```

Both are `IllegalArgumentException`, both are caught by the block above, both become
`hs/main/M: class emission failed: …` with `owner() == null`, and the compilation of every
module in the program then fails with exit 3 and a message that names no binding.

**Suggested fix (three independent steps).**
1. *Attribute the failure.* Keep a "current block" field updated in the `buildClass` loop
   (`Codegen.java:325-332` already sets `owner = b.owner`) and re-throw the IAE as
   `new Failure(msg, owner)` when the message names a `b<label>` method, so an oversized
   function refuses one binding and the module still links (ADR 0012 §8).
2. *Bound the per-block method.* Refuse a binding whose block exceeds a configured byte budget
   (profile-recorded), deterministically, before the API throws.
3. *Shard the class tables.* Split `<init>`/`run` across `Code` shard classes as ADR 0012 §1
   describes once the block count passes a recorded threshold; a shard boundary is already
   specified as a tail transfer, so no lowering change is needed.

**Regression tests.**
- Failing case (−): a generated JSTG document (or a generated `.hs`) with enough blocks to pass
  the `<init>` limit; assert a deterministic, *named* refusal or a sharded JAR — never
  "class emission failed" and never a non-zero exit for the other modules of the program.
- Adjacent positive (+): the same generator at half that size must compile, link and run, and
  the JAR must be byte-identical across two runs (determinism must survive sharding).

---

### CG-3 (MEDIUM) — a malformed literal is reported as a class-emission failure, module-wide

`NumberFormatException extends IllegalArgumentException`, so the catch quoted in CG-2 also
catches the parse failures of `Codegen.literal` (`Codegen.java:2105-2118`):

```java
  static Val literal(Lit l) throws Failure {
    return switch (l.kind()) {
      case "number" -> switch (l.type()) {
        case "int", "int8", "int16", "int32", "int64" -> new Val(null, Long.parseLong(l.value()));
        case "word", "word8", "word16", "word32", "word64" -> new Val(null, Long.parseUnsignedLong(l.value()));
```

Neither `Reader` nor `Admission` checks spec rule V7.2 ("a `value` fits its `type`").

**Failure scenario (executed).** Taking the document produced above and replacing one
`{"l":"number","type":"int","value":"1"}` with `"value":"99999999999999999999"`:

```
ghc-jvm-compiler: hs/main/R3RecFun: class emission failed: For input string: "99999999999999999999"
exit 3
```

The message blames class emission for a document defect, and because the `Failure` has no
owner the whole compilation stops instead of refusing that one binding.

**Suggested fix.** Check the range in `Admission.Check.lit` (which already switches on
`l.type()`) and refuse with an owner; narrow `Codegen`'s catch so a `NumberFormatException`
is never reported as "class emission failed".

**Regression tests.** (−) a fixture document with an out-of-range `int` literal must yield
exit 3 with a message naming the binding and the rule, and the other modules of the program
must still be emitted; (+) `int` at exactly `-9223372036854775808` and `word64` at
`18446744073709551615` must still compile and run.

---

### CG-4 (MEDIUM) — uncaught exception on malformed hex, outside the documented exit contract

`Reader.java:213` and `:268` call `HexFormat.of().parseHex(...)`, which throws a bare
`NumberFormatException`; `Main.run` (`Main.java:74-84`) catches only
`Json.Refused | Codegen.Failure | Admission.Inconsistent`, `IOException` and
`StackOverflowError`, against the contract documented at `Main.java:40-43`
("0 success; 2 usage; 3 …; 4 an I/O error").

**Failure scenario (executed).** Corrupting two hex digits of a `string` item's `bytes`:

```
Exception in thread "main" java.lang.NumberFormatException: not a hexadecimal digit: "z" = 122
	at java.base/java.util.HexFormat.fromHexDigit(HexFormat.java:905)
	…
```

This is M-compiler-1 of the 2026-09-15 review, unchanged. The normal driver is shielded by the
`jstg2` validator (`scripts/ghc_jvm.py`), but `Main`'s own documentation advertises standalone
use.

**Suggested fix.** Wrap both `parseHex` calls (and any other `java.base` parse in `Reader`) so
they raise `Json.Refused` with the rule name (V5.1 / V7.2). **Regression tests.** (−) a fixture
with an odd-length `bytes` string → exit 3 and a named refusal; (+) a well-formed `string` item
still reads and is refused per-binding by admission as today.

---

### CG-5 (MEDIUM) — class names are built from the unit id without sanitisation

```java
  static String classNameOf(String unit, String module) {
    return "hs/" + unit + "/" + module.replace('.', '/');
  }
```
(`Codegen.java:173-175`, used at `:169-170` by the constructor, which runs in
`Main.compileModule:185` outside every catch.)

Only the *module* part has its dots replaced. A `.` is illegal in a JVM internal name, and
`ClassDesc.ofInternalName` enforces it (executed):

```
2 dotted-unit: java.lang.IllegalArgumentException: Invalid class name: hs/base-4.20.0.0/Data/Map
```

Reachability today is limited: V2.2 makes the unit `main` for the program being compiled and
cross-unit references are refused (`Admission.java:338-350`), so this is a future-facing crash
rather than a live one (INFERENCE). Note that macOS case-insensitivity is *not* a hazard here:
classes are written as JAR entries, never as files (`Main.writeJar:206-223`). FACT.

**Suggested fix.** One `Names.classNameOf` that escapes every character illegal in a JVM
internal name (`. ; [ /`) with a reversible scheme, is injective (so two unit ids cannot collide),
and is shared with the RTS `Loader`/`Linker`; refuse an over-long name explicitly.
**Regression tests.** (−) a document whose unit is `pkg-1.0.0-abcd` must compile to a legal,
loadable class name, not crash; (+) unit `main` keeps its current class name exactly, so the
existing JAR layout and manifests do not move.

---

### CG-6 (MEDIUM) — algebraic dispatch is a linear compare chain, inlined per alternative

```java
        for (Alt a : alts) {
          Constructor con = doc.constructors().get(a.con().key());
          cons.computeIfAbsent(a.con().key(), x -> cons.size());
          Label next = cb.newLabel();
          cb.lload(tag.slot());
          cb.ldc((long) con.tag());
          cb.lcmp();
          cb.ifne(next);
          readFields(scrut, con, a.binders(), m);
          expr(a.rhs(), outer, m);
          cb.labelBinding(next);
        }
```
(`Codegen.java:1632-1645`.) Tags are dense 1..n by spec V9.2, so this is exactly the shape a
`tableswitch` exists for. Two consequences: dispatch is O(number of constructors) at run time,
and each alternative's whole right-hand side is inlined into the same method, which is the main
driver of the 64 KiB ceiling in CG-2. The `prim` path (`:1614-1623`) has the same shape, where a
literal `case` over many values is common in generated code.

No performance claim is made here; the *size* consequence is the correctness-relevant part.
**Suggested fix.** Emit `tableswitch` on `Info.tag` for `alg` (and `lookupswitch` for `prim`
when the alternatives are dense enough), and give each alternative body its own block once the
count passes a threshold. **Regression tests.** (−) a data type with enough constructors that the
current chain exceeds the method limit must compile and run; (+) a two-constructor `case` must
produce the same answer as the oracle and must not regress the existing `S07Data` expected output.

---

### CG-7 (LOW) — spec V6.2 is not enforced and `arg_reps` is dead

`Reader.java:282-288` parses `arg_reps` into `ConE.argReps`, which nothing reads
(`grep -rn argReps jvm/compiler/src` shows only the parse, the record field, and two unrelated
uses). V6.2 says: "A reader refuses a non-empty `arg_reps`." `Codegen.conApp:1341-1344` relies
on that refusal in a comment ("arg_reps is always empty in codegen-input STG (spec V6.2), so
each argument's own lane decides") while the compiler never checks it. If a future GHC populated
the field, the compiler would silently lane-assign by the argument instead of by the stated
representation. **Fix:** refuse a non-empty `arg_reps` in `Reader`, and delete the field.
**Tests:** (−) a fixture with a non-empty `arg_reps` → exit 3 naming V6.2; (+) the empty form
still compiles.

---

### CG-8 (LOW) — constructor arity is assumed, never checked

`allocate` splits lanes by indexing the *descriptor* with the *argument* index
(`Codegen.java:2125-2129`):

```java
    for (int i = 0; i < args.size(); i++) {
      Val v = argVal(args.get(i), m);
      Rep r = con.fieldReps().get(i);
      (r.isRef() ? refs : words).add(v);
    }
```

while `readFields:2174-2191` derives the shape from the *whole* `fieldReps` list and indexes it
by binder position. If `args.size() < fieldReps.size()`, `Con.shape` differs between the
allocation site and the read site — a silent wrong-shape/wrong-field read; if it is larger, the
`get(i)` throws `IndexOutOfBoundsException`, an uncaught RuntimeException. V9.1 deliberately
leaves `rep_arity` unrelated to `field_reps` length, and neither `Reader` nor `Admission` checks
either against the number of arguments or binders. `rep_arity` is read only by `Admission.agree`.
**Fix:** check `args.size() == fieldReps.size()` in `Admission.Check.con` (and the same for
`data` alternative binders), refusing with an owner. **Tests:** (−) a document whose `con`
application has one argument fewer than `field_reps` → named refusal, not a wrong value; (+) a
two-field constructor round-trips allocate→case→field read.

---

### CG-9 (LOW) — an empty `multi` alternative list crashes instead of refusing

`Codegen.java:1577` and `:2228` both do `c.alts().get(c.alts().size() - 1)` with no emptiness
check; `Admission` admits any `alts`. Spec V6.4 requires `alts` non-empty, and the compiler's
own reader does not enforce it, so a compiler-CLI input can reach an `IndexOutOfBoundsException`
that escapes `guarded` (which catches only `Failure`) and exits 1. Note that V6.4 also settles
the review's L-compiler-3: "if present [the default] it is the first", so `Codegen`'s *last*
alternative and `Admission.continuationReps`'s *first data* alternative agree on conforming
documents. **Fix:** refuse an empty `alts` in `Reader` (V6.4) and assert the `multi` alternative
is `data` in `bindAndDispatch` as `valueReps` already does. **Tests:** (−) fixture with
`"alts":[]` → exit 3 naming V6.4; (+) a one-alternative unboxed-tuple case still compiles.

---

### CG-10 (LOW) — return blocks do not capacity-check their result lanes

`returnBlock:1730-1737` and `enterReturnBlock:1511-1519` set `wordArgs`/`refArgs` from
`laneCountsOfReps(results)` and never call `capacity(...)`, unlike `let` (`:549`),
`localThunks` (`:712`), `localFunValues` (`:812`) and `materialize` (`:1704`). A continuation
taking more than `Abi.REGISTER_CAPACITY` values per lane — a very wide unboxed tuple — emits
`loadW(cb, 32…)`, i.e. `f.w[32]` on a 32-element array. The write side does refuse
(`writeArgs:1980, 1989`), and for a cross-module callee the linker's representation check
catches it, so this is defence in depth rather than a live miscompile (INFERENCE).
**Fix:** call `capacity(resultLanes, "return to " + describe(k))` in both. **Tests:** (−) a
33-value unboxed-tuple continuation → named refusal, not `ArrayIndexOutOfBoundsException` at run
time; (+) a 32-value one still compiles and runs.

---

### CG-11 (LOW) — zero-width locals are filtered inconsistently

`Method.bind:234-245` records a zero-width binder in `zeroWidth` and returns `null`.
`localThunks:680-682` and `liftedLocals:884-893` skip such variables explicitly; `freeCont`
(`:1785-1808`, via `argInto:1903-1907`) and `repOf:2243-2249` do not, and both resolve through
`Method.local`, which throws `Failure("local … is not in scope in this block")`. A zero-width
variable appearing as an argument inside a case alternative would therefore refuse the enclosing
top-level binding. Whether unarisation can leave such an atom is a HYPOTHESIS I did not settle.
**Fix:** filter `m.zeroWidth` in `freeInto`/`argInto` once, so every consumer agrees.
**Tests:** (−) a document with a zero-width binder used as an argument → compiles, or is refused
with a message that names the real reason; (+) an ordinary `State#`-free body is unaffected.

---

### CG-12 (LOW) — fixed emission order over-refuses mixed recursive `let` groups

`let:491-502` runs `localFunctions`, then `localThunks`, then `localFunValues`, then constructor
bindings. `localThunks:683-685` refuses a free variable not yet in `m.locals`, so a `let rec`
group whose thunk captures a sibling *function value* (bound one pass later) is refused with
"free variable … of thunk … is not in scope" — a message that describes the compiler's pass
order, not the program. The constructor loop has the same property, and its recursive case is
already refused up front (`Admission.java:420-422`). **Fix:** bind every binder of the group
first (as `localThunks` already does internally), then emit the payload fills in one pass —
the same restructuring CG-1 needs. **Tests:** (−) `let rec {t = <thunk using f>; f = \x -> …}`
compiles and runs; (+) the existing single-kind recursive groups keep working.

---

### CG-13 (LOW) — compile-time cost grows superlinearly in module size

Structural facts, no measurement and no performance claim (the project rule is to instrument
before optimising, and ADR 0011 makes no performance claim):
`Admission.top(Ident)` scans every binding of the module on each call (`Admission.java:92-112`)
and is called from `Codegen.app`, `argVal`, `staticVal` and `manifest`;
`importLoad` builds a fresh `ArrayList` of the import keys per call site
(`Codegen.java:2028`); `LocalFunctions.of` is computed once in `Admission` and again in
`Codegen.entryBlock:450`; and `Main.compileModule:184-199` re-emits the entire module once per
refused binding. If compile time ever becomes a question, instrument these four first.

---

### CG-14 (LOW) — dead code

`buildClass:333-335` checks `!failures.isEmpty()` after the loop, but `guarded:1921-1929`
already rethrows immediately, so the branch cannot run; `staticVal:2079`'s `id.isLocal()` test
is unreachable because `app`/`argVal` handle locals before calling it; `ConE.argReps` (CG-7) is
never read. Removing them removes three ways to misread the control flow.

---

## (c) Test-coverage gaps

1. **No recursive escaping closure anywhere in the corpus.** `oracle/0006/corpus` has 102
   programs in 13 families (`L01Bottom/Seq/Share`, `L02Partial`, `N01Caf/LazyArgs/LazyField/
   Stream`, `N02Lambda/Partial/RecursiveApply/Stored`); `N02Lambda` is a *non-recursive*
   lambda with a free variable and `N02RecursiveApply` passes a *top-level* function. The
   `let rec` + escaping-`Pap` combination that CG-1 breaks is untested at every level. This is
   the single most valuable corpus addition.
2. **No bytecode-verification gate.** Nothing loads every generated class and asserts it
   verifies; CG-1 shipped because success is measured by the compiler's exit status. A cheap
   whole-corpus "every class in the JAR passes the checked loader" test would have caught it.
3. **No structural-limit tests at all**, contrary to ADR 0011 §5's explicit obligation
   (method size, constant-pool limits, deterministic refusal of oversized forms). No sharding
   test either, although ADR 0012 §1 specifies shard classes.
4. **No negative tests for the compiler's own reader.** The hand-written fixtures under
   `tests/e2e/fixtures` are `ac13` and `review-1215` only; every malformed-document path
   (CG-3, CG-4, CG-7, CG-8, CG-9) is covered only by the independent `jstg2` validator, which
   the compiler's documented standalone mode bypasses. Each of these rules needs one refusal
   fixture driven through `ghcjvm.compiler.Main` directly.
5. **No wide-`case` or many-constructor program** in the corpus, so CG-6's size and dispatch
   behaviour is unexercised.
6. **No mixed recursive `let` group** (thunk + function value + constructor in one `rec`),
   so CG-12's over-refusal is unexercised.

## (d) Proposed split of `Codegen.java` (2434 lines → 9 files)

Shared seam: a package-private `Ctx` interface exposing what all lowering files need
(`newBlock`, `infoLoad`, `importLoad`, `owner`/`fail`, `thisClass`, `doc`, `admission`,
the four tables) plus the existing `Method`, `Local`, `Val`, `Cont` types moved to their own
files. Nothing below changes emitted bytes; each step is a pure move plus the `Ctx` plumbing.

| File | Content (current lines) | ~LoC | Depends on |
|---|---|---|---|
| `CodegenTypes.java` | `Local`, `Val`, `Cont`/`Tail`/`Scrut`/`ToBlock`, `Join`, `LocalFn`, `Method`, `Counter`, `Failure` (104-261, 1947-1960) | 180 | — |
| `Names.java` | `classNameOf` + escaping (CG-5), `describe`, `isConWorker` (173-175, 2285-2291, 2430-2433) | 90 | — |
| `ClassEmit.java` | `compile`, `buildClass`, `constructor`, `run`, `info`, `BlockSpec`, `newBlock`, `infoLoad`, `importLoad`, **sharding + size budget (CG-2)** (269-440, 2011-2035) | 300 | `CodegenTypes` |
| `Manifest.java` | `manifest`, `StaticDef`, `staticDef`, `parse`, `repNames` (2293-2427) | 160 | tables record |
| `FreeVars.java` | `freeCont`, `freeExpr`, `freeInto`, `argInto`, `use` (1782-1913) | 150 | `CodegenTypes` |
| `Frames.java` | the frame ABI in one place: `call`, `returnBlock`, `enterReturnBlock`, `enterThenCase`, `pushApplyFrames`, reserve/push/pop sequences (1090-1133, 1206-1295, 1465-1558, 1729-1780) | 330 | `FreeVars`, `Values` |
| `Calls.java` | `app`, `localCall`, `oversatCall`, `oversatLocalCall`, `genericApply`, `functionVal`, `undersatPap`, `selfTailCall`, `transfer`, `backedge`, `continueOrYield`, `tickFuel` (896-1204, 1301-1337, 1404-1454) | 420 | `Frames`, `Values` |
| `Closures.java` | `let`, `localFunctions`, `localThunks`, `localFunValues`, `liftedLocals` (491-894) | 340 | `Frames`, `Values` (**CG-1, CG-12 live here**) |
| `Cases.java` | `bindAndDispatch`, `materialize`, `compareLiteral`, `otherwise`, `readFields`, `valueReps` (1456-1727, 2172-2241) | 300 | `Frames`, `Values` |
| `Values.java` | `literal`, `allocate`, `argVal`, `staticVal`, `load`/`store`, `writeArgs`/`writeResults`, `loadParam`/`loadW`/`loadTakeR`, `laneCounts*`, `capacity`, `repOf`, `shapeClass` (1339-1356, 1975-2170, 2243-2283) | 280 | `CodegenTypes` |

Parallelism: **`Manifest`, `Names`, `FreeVars` and `ClassEmit` are independent of each other and
of the lowering files** — four agents can work on them at once (CG-2/CG-5/CG-7/CG-14 land there).
`Values` and `Frames` are the ABI core and should have **one** owner, because a change to lane
assignment or push order must move both together; freeze them first. Once frozen,
`Closures` (CG-1, CG-12), `Cases` (CG-6, CG-9) and `Calls` are three disjoint work packages.
Per the project's multi-agent policy this means at most two write agents plus a reviewer at a
time, with `Values`/`Frames` owned by the coordinator.

## (e) Open questions

1. Is a two-phase `Pap` (allocate, then fill the payload) acceptable under ADR 0013 §1, which
   currently rests on "PAP payload — final fields — safe publication"? Under single-thread
   confinement the fill is trivially safe, but the ADR's row should be re-derived rather than
   quietly weakened (INV-RTS-004). This is the design decision CG-1 needs.
2. Should CG-1 land as a refusal now (small, safe, honest) with the knot deferred to a named
   goal, or as the full fix? A refusal makes `let rec go = … in f go` unsupported, which is a
   wide class of real programs — that trade-off is an operator decision, not mine.
3. What is the intended module-size envelope? Without a stated target, the sharding threshold in
   CG-2 has no number to aim at, and there is no budget in `docs/operations/RESOURCE-BUDGETS.md`
   for blocks-per-module.
4. Can unarisation leave a zero-width atom in an argument position (CG-11)? Answering it decides
   whether the inconsistent filtering is a live over-refusal or only dead defence.
5. `Pap.ofFunction` computes `arityLeft = fun.wordArgs + fun.refArgs`; a FUNCTION `Info` with
   zero lanes (all arguments zero-width) would make `Pap.applyWord` throw
   `IllegalStateException` out of the dispatcher rather than fault. I could not rule the shape
   in or out, and `Admission` only refuses an *empty* argument list, not an all-void one.
6. Are the four `$trModule` refusals on every module (`Addr#` string literals) expected to remain
   for the whole of Goal 0011, or does a later goal make `Addr#` admissible? Every diagnostic
   run is noisy with them, which trains readers to ignore refusal lines — the same habit that
   let CG-1's silent success pass.

## Evidence

Commands run (all read-only; reproducers under this scratch directory only):

- `javac Probe.java && java Probe` — Class-File API behaviour: uninitialised local builds but
  fails verification; dotted internal name rejected; >64 KiB method and >65535 constant-pool
  entries both raise `IllegalArgumentException`.
- `.build/frontend/bin/ghc-jvm-frontend --jstg-out … -O0|-O1 -no-link R3RecFun.hs` — produced the
  recursive-closure document (free list `[go, n]` inside `"rec": true`).
- `java … ghcjvm.compiler.Main --jar program.jar R3RecFun.jstg.json` — exit 0.
- `javap -p -c hs/main/R3RecFun.class` — `aload 4` @41 before `astore 4` @65; `<init>` 22 bytes
  per block; `run` 10 bytes per block.
- `java … ghcjvm.rts.Main program.jar R3RecFun.entry 3` — `fails verification: Bad local
  variable type … @41`, exit 5.
- Two edited copies of that document — out-of-range `int` literal → exit 3 "class emission
  failed: For input string"; bad hex in `bytes` → uncaught `NumberFormatException`.
