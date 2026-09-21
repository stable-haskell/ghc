# Adversarial source review 02 — Admission.java / Primops.java

Read-only review, 2026-09-21, repository `/Users/angerman/Projects/zw3rk/jvm-ghc` at branch
`master`, tip `4b33af2d`. No repository file was created, edited or deleted. All harness
code lives under the scratch directory.

Every claim below is labelled **FACT** (quoted code or observed output),
**INFERENCE** (derived from facts) or **HYPOTHESIS** (unverified).

---

## (a) Component and maturity — 10 lines

1. `Primops.java` (519 lines) is a static `Map<String, Spec>` of 240 primops, every one a
   pure arithmetic / comparison / conversion op on 64-bit word lanes. FACT.
2. It calls into **no** RTS class — only `java.lang.{Long,Double,Float,Math}`. FACT
   (`grep` of the file; `ClassDesc` constants at `Primops.java:48-55`).
3. `Admission.java` (692 lines) is a fail-closed per-binding gate: every `switch` over a
   document-supplied string has an explicit allow-list and a `default -> refuse`. FACT.
4. Admission's primop rule is one line of delegation (`Primops.supported`), so
   **admitted == implemented by construction**: neither an admitted-but-unimplemented nor
   an implemented-but-unadmitted primop can exist. FACT (`Admission.java:377-379`).
5. Cross-reference against the pinned GHC 9.14 `primops.txt.pp`: all 240 names are real
   GHC primops, and all 240 agree with GHC on arity **and** result count. **0 mismatches.** FACT.
6. I compiled the real emitters into real classfiles and ran them against an independent
   `BigInteger`/IEEE model: **240/240 primops, ~2.15 M value cases, 0 divergences.** FACT.
7. The arithmetic core is therefore mature and, on the defined domain, correct — this is
   the strongest verified component I have measured in this tree.
8. What is immature is the *edge* policy (GHC-undefined domains are undocumented and one
   of them throws a Java exception through the Haskell stack) and *coverage*: 116 of 240
   primops have no corpus program at all. FACT.
9. The surface is ~41 % of GHC's: **345 of 585 primop declarations remain**, and every
   state-token family (arrays, MVar, STM, MutVar, exceptions, Addr#) is at zero, although
   the RTS classes for them already exist. FACT.
10. Maturity verdict: **arithmetic primops — production-grade; primop *surface* and edge
    policy — early; admission — sound in practice, with four defence-in-depth gaps.**

---

## (b) Findings

| ID | Sev | File:line | Claim | Confidence |
|---|---|---|---|---|
| PR-1 | MEDIUM | `Primops.java:455-460` | `double2Int#` saturates (JVM `d2l`) where GHC/x86 yields `INT64_MIN`; silent wrong answer, still not recorded as target-defined | VERIFIED-BY-EXECUTION (JVM side) |
| PR-2 | MEDIUM | `Primops.java:354-355,283-293,388-389,405-414` | integer `quot`/`rem` by zero throws a Java `ArithmeticException` that unwinds the **Java** stack, bypassing the explicit Haskell stack, and `Dispatcher`/`Scheduler` do not catch it | VERIFIED-BY-EXECUTION |
| PR-3 | MEDIUM | `Admission.java:373-384` | admission checks neither primop arity nor result count; arity is caught late by codegen, result count is caught **nowhere** and can reach an uncaught `IndexOutOfBoundsException` (exit 1) | CONFIRMED-BY-READING |
| PR-4 | LOW | `Codegen.java:2106-2117`, `Admission.java:301-312` | the normative Java compiler *assumes* sized literals are canonical; the range check exists only in the non-normative Python validator | CONFIRMED-BY-READING |
| PR-5 | LOW | `Codegen.java:2114` | `Float#` literal bits parsed with the **signed** parser while the adjacent `Double#` case uses the unsigned one | CONFIRMED-BY-READING |
| PR-6 | LOW | `Admission.java:233-237` | `ccs` is refused by equality (`fail-open` shape) rather than by allow-list, unlike every other string switch in the file | CONFIRMED-BY-READING |
| PR-7 | LOW | `Admission.java:381-383`, `Codegen.java:1364-1378` | no agreement check between a primop's operand lanes and the primop's GHC operand types; a `Double#` lane fed to `+#` compiles to `ladd` on raw IEEE bits | CONFIRMED-BY-READING |
| PR-8 | LOW | `Primops.java:24-27`, `profiles/` | the class comment is still the only written record of the GHC-undefined edges; `profiles/` has no `target_defined` section (BRIEF B option 4 / `CODEBASE-REVIEW-2026-09-15` L-compiler-4 remain open) | CONFIRMED-BY-READING |
| PR-9 | INFO | `jvm/rts/src/ghcjvm/rts/{HsArray,ByteArray,MutVar,StableTable,BoundThread}.java` | five RTS classes have **zero** references from `jvm/rts/src` — they are reachable only from the hand-written RTS self-check harnesses, because no primop exposes them | CONFIRMED-BY-READING |

### PR-1 (MEDIUM) — `double2Int#` saturates where GHC truncates-to-indefinite

`jvm/compiler/src/ghcjvm/compiler/Primops.java:455-460` — FACT:

```java
    SPECS.put("double2Int#", new Spec(1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.d2l();
      cb.lstore(r[0]);
    }));
```

Observed (running the emitted bytecode, VERIFIED-BY-EXECUTION):

```
  NaN                  -> 0
  Infinity             -> 9223372036854775807
  1.0E30               -> 9223372036854775807
  -1.0E30              -> -9223372036854775808
  3.7                  -> 3          (agrees with GHC)
```

GHC lowers this op to `MO_FS_Truncate W64 W64`
(`.cache/ghc-native/src/compiler/GHC/Builtin/primops.txt.pp:1171`;
`GHC/StgToCmm/Prim.hs:1570`), and the x86 NCG lowers `MO_FS_Truncate` through
`coerceFP2Int` (`GHC/CmmToAsm/X86/CodeGen.hs:1056`) — FACT. `cvttsd2si` returns the
"integer indefinite value" `0x8000000000000000` on an invalid conversion — INFERENCE
(x86 semantics, not read from this tree).

Failure scenario: `double2Int# (0.0## /## 0.0##)` — native GHC `-9223372036854775808`,
this backend `0`. `double2Int# 1.0e30##` — native `-9223372036854775808`, this backend
`9223372036854775807`. Both are *silent* wrong answers, not faults.

GHC documents the out-of-range domain as undefined
(`primops.txt.pp:1172-1174`: "Results are undefined if the truncation … yields a value
outside the range of `Int#`"), so this is legitimately target-defined behaviour — but
`INV-COMP-003` and `COMPATIBILITY-CONTRACT.md:92` require target-defined behaviour to be
*declared*, and nothing declares it.

*Suggested fix:* keep `d2l` (it is deterministic on `jdk-25`/`jvm64`, which is what the
brief's option 4 wants) and add the row to a `target_defined` section of
`profiles/initial-profile.json`. Add the same row for `float2Int#` before it is
implemented in Goal 0013.

*Regression tests:* (−) a differential program computing `double2Int#` of a NaN and of
`1e30##`, classified as a *declared* target-defined divergence per `ORACLE-POLICY.md:57`
— it must **not** go into the positive byte-comparison corpus; (+) `P02`-style positive
tests for `double2Int#` on in-range values including `-0.5`, `0.5`, `2^62`, `-2^62`,
which are currently absent from the corpus.

### PR-2 (MEDIUM) — division by zero escapes as a Java exception through the Haskell stack

`jvm/compiler/src/ghcjvm/compiler/Primops.java:354-355` — FACT:

```java
    binary("quotInt#", CodeBuilder::ldiv);
    binary("remInt#", CodeBuilder::lrem);
```

and the unsigned forms at `:388-389` (`Long.divideUnsigned` / `remainderUnsigned`), the
two-result forms at `:373-382` and `:405-414`, and every sized form at `:283-293`.

Observed (VERIFIED-BY-EXECUTION):

```
  quotInt#    a=7 b=0                 -> THROWS java.lang.ArithmeticException: / by zero
  quotWord#   a=7 b=0                 -> THROWS java.lang.ArithmeticException: / by zero
  quotRemInt# a=7 b=0                 -> THROWS java.lang.ArithmeticException: / by zero
  quotInt#    a=Long.MIN_VALUE b=-1   -> [-9223372036854775808]   (x86 GHC traps; INFERENCE)
  remInt#     a=Long.MIN_VALUE b=-1   -> [0]
  quotInt8#   a=-128 b=-1             -> [-128]
```

Today the exception is absorbed by the launcher — `jvm/rts/src/ghcjvm/rts/Main.java:108-111`
— FACT:

```java
    } catch (RuntimeException | Error e) {
      System.err.println("ghc-jvm: fault: " + e);
      return Abi.EXIT_FAULT;
    }
```

so a corpus program divides by zero and gets exit 4. That is tolerable *now*. It is a
trap for Goal 0013 for two independent reasons:

* `Dispatcher.run` has **no** `try` (`jvm/rts/src/ghcjvm/rts/Dispatcher.java:19-105`), and
  `Scheduler.step` calls it bare (`jvm/rts/src/ghcjvm/rts/Scheduler.java:124`,
  `int st = Dispatcher.run(f);`) — FACT. Once compiled code runs under the scheduler, one
  faulting fiber takes down the whole capability loop, not just itself.
* A Java exception thrown mid-block unwinds Java frames past every `CatchFrame`,
  `MaskFrame` and `UnderflowFrame` on the explicit Haskell stack without running the
  Haskell unwinder (`Fiber`/`AsyncUnwind`). That contradicts the spirit of INV-STACK-002
  and INV-STACK-003 once `catch#`/`mask` land — INFERENCE.

Note also that GHC has a dedicated primop for this — `raiseDivZero#`
(`primops.txt.pp`, section "Exceptions") — which `base`'s `div`/`quot` wrappers reach
*before* the primop, so ordinary Haskell `div 1 0` never hits `quotInt# _ 0#`. Only a
direct primop use does. That is why this is MEDIUM and not HIGH.

*Suggested fix:* emit an explicit `ifeq` on the divisor that calls `Fiber.fault` (and,
after Goal 0013's exception slice, `raiseDivZero#`), so the failure is an RTS fault on
the explicit stack rather than a host exception; and wrap `Dispatcher.run` in
`Scheduler.step` with the same `RuntimeException | Error -> f.fault(...)` handling that
`rts/Main.java:108` already performs.

*Regression tests:* (−) an RTS-level test that a `quotInt# x 0#` block yields `Abi.FAULT`
with a stable diagnostic and leaves the scheduler runnable; (+) a test that `quotInt#`
with a non-zero divisor still returns through the normal path; plus a
`minBound quot (-1)` row in the target-defined table (PR-8).

### PR-3 (MEDIUM) — admission checks neither primop arity nor result count

`jvm/compiler/src/ghcjvm/compiler/Admission.java:373-384` — FACT:

```java
        case OpE op -> {
          if (!op.op().k().equals("primop")) {
            refuse(op.op().k() + " operation " + op.op().name());
          }
          if (!Primops.supported(op.op().name())) {
            refuse("primop " + op.op().name() + " is not supported");
          }
          reps(op.resultReps(), "result");
          for (Arg a : op.args()) {
            arg(a, env);
          }
        }
```

`op.args().size()` is never compared with `Primops.spec(name).arity()`, and
`op.resultReps().size()` is never compared with `.results()`.

Arity is caught late, in codegen (`Codegen.java:1358-1363`) — FACT:

```java
  private void primop(OpE op, Cont k, Method m) throws Failure {
    Primops.Spec spec = Primops.spec(op.op().name());
    List<Arg> args = op.args();
    if (args.size() != spec.arity()) {
      throw new Failure("primop " + op.op().name() + " with " + args.size() + " arguments");
    }
```

and `Main.compileModule` converts an owned `Failure` into a binding refusal
(`Main.java:189-197`), so arity degrades to a *late* refusal with a diagnostic that
differs from an admission refusal. INV-TEST-002-style diagnostic stability is therefore
split across two passes for the same class of defect.

Result count has no check at all. `Codegen.primop` allocates `spec.results()` slots
(`:1379-1385`) and hands them to `deliver`, and the `multi` continuation then does
(`Codegen.java:1576-1585`) — FACT:

```java
    if (t.equals("multi")) {
      Alt alt = c.alts().get(c.alts().size() - 1);
      int vi = 0;
      for (Binder b : alt.binders()) {
        Local l = m.bind(b);
        if (l != null) {
          load(vals.get(vi++), cb);
```

A document declaring `quotRemInt#` with one `result_reps` entry and one alt binder
silently **drops** the remainder; a document declaring three binders raises
`IndexOutOfBoundsException`, which `Codegen.compile`'s handler explicitly rethrows
(`Codegen.java:308-312`, the cause is not a `Failure`) and `Main.run` does not catch
(`Main.java:74`) — exit 1 with a stack trace, outside the documented 0/2/3/4/5 contract.
This is the same class as `CODEBASE-REVIEW-2026-09-15` M-compiler-1, which is still open.

Reachability: `jstg2/validate.py` has no primop name/arity/type table (FACT — no such
table exists in the file), so a malformed or adversarial document is not stopped there
either. A document produced by the pinned GHC hook is well-formed, so this is
defence-in-depth — but ADR 0011 makes the Java compiler the normative admitter.

*Suggested fix:* fold arity and result count into `Admission` by reading them from the
same `Spec` codegen uses; better, extend `Spec` to carry the GHC operand/result
representations (see (d)) and check them there, which closes PR-3 and PR-7 together.

*Regression tests:* (−) negative JSTG fixtures `N*PrimopArity` and `N*PrimopResults`
(one too few and one too many of each) asserting a **refusal**, not exit 1; (+) the
existing `P11QuotRem` positive stays green.

### PR-4 (LOW) — sized-literal canonicality is assumed, not checked, by the normative compiler

`jvm/compiler/src/ghcjvm/compiler/Codegen.java:2106-2117` — FACT:

```java
  static Val literal(Lit l) throws Failure {
    return switch (l.kind()) {
      case "number" -> switch (l.type()) {
        // Sized values are canonical (Primops); a document's value is in range for its type.
        case "int", "int8", "int16", "int32", "int64" -> new Val(null, Long.parseLong(l.value()));
        case "word", "word8", "word16", "word32", "word64" -> new Val(null, Long.parseUnsignedLong(l.value()));
        default -> throw new Failure("literal type " + l.type());
      };
```

`Admission.lit` (`:301-312`) checks only the *type name*, never the value. The range
check lives in `jstg2/validate.py:606-615` (`RANGES` at `:410-421`) — FACT — which is the
Python validator, not the normative Java compiler, and `Main.java:29-31` documents
standalone use of the compiler.

Failure scenario: a document with `{"l":"number","type":"word8","value":"256"}` produces
the non-canonical lane `256`; `eqWord8# x 0##Word8` on a value that narrowing would have
made `0` then answers `0` instead of `1`, and `narrow8Word#` of it answers `0` while the
literal itself is `256` — an inconsistency the whole `sized()` canonical-form contract
(`Primops.java:28-33`) depends on. A `word8` literal of `"-1"` instead throws
`NumberFormatException` from `Long.parseUnsignedLong` → uncaught → exit 1.

*Suggested fix:* move the `RANGES` check into `Admission.lit` (six lines), so the Java
compiler is self-sufficient, and keep the Python check as the second line.

*Regression tests:* (−) `jstg2` fixtures for out-of-range `word8`/`int8` values driven
through the **Java** compiler asserting a typed refusal; (+) boundary literals
`-128/127` (`int8`), `0/255` (`word8`) compile and round-trip.

### PR-5 (LOW) — `Float#` literal bits parsed with the signed parser

`jvm/compiler/src/ghcjvm/compiler/Codegen.java:2113-2115` — FACT:

```java
      case "char" -> new Val(null, Long.parseLong(l.value()));
      case "float" -> new Val(null, Long.parseLong(l.bits(), 16));
      case "double" -> new Val(null, Long.parseUnsignedLong(l.bits(), 16));
```

The schema pins `float` bits to exactly 8 lowercase hex digits
(`schemas/jstg-v2.schema.json:355`), so `parseLong` is safe today — FACT. It is
gratuitously asymmetric with the `double` line and becomes a crash (exit 1) the moment a
producer zero-pads or sign-extends the field to 16 digits. Fix: use
`Long.parseUnsignedLong` for both, and have the Java `Reader` enforce the 8/16-digit
shape it already relies on.

*Regression tests:* (−) a fixture with 16-digit `float` bits asserting a refusal rather
than a crash; (+) a `-1.0#` float literal (`bits: "bf800000"`) round-trip, which
`P04FloatLitCase` partly covers.

### PR-6 (LOW) — `ccs` is refused by equality rather than by allow-list

`jvm/compiler/src/ghcjvm/compiler/Admission.java:233-237` — FACT:

```java
    void ccs(String ccs) throws Refusal {
      if (ccs.equals("singleton")) {
        refuse("profiling cost-centre stack");
      }
    }
```

Every other document-string switch in the file is an allow-list with
`default -> refuse` (`reps` `:239-247`, `lit` `:301-312`, alt types `:388-391`). This one
is the single fail-open shape. The schema enum is
`{current, dont-care, caf, singleton}` (`schemas/jstg-v2.schema.json`) — FACT — so nothing
is wrong today; it is a style inconsistency that would silently admit a future `ccs`
value with real semantics. Already logged as `CODEBASE-REVIEW-2026-09-15` L-compiler-9
and still open. Fix: `switch (ccs) { case "current", "dont-care", "caf" -> {} default -> refuse(...); }`.

### PR-7 (LOW) — no representation agreement for primop operands

`Admission.java:381-383` calls `arg(a, env)`, which only checks that the identity is
bound (`:526-531`); `Codegen.primop` only refuses a reference lane
(`Codegen.java:1367-1369`) — FACT:

```java
      Val v = argVal(args.get(i), m);
      if (v.ref()) {
        throw new Failure("primop " + op.op().name() + " given a reference");
      }
```

So a document that passes a `Double#` lane to `+#` emits `ladd` on raw IEEE bits, and one
that passes a non-canonical `Int#` to `eqWord8#` compares un-narrowed words. The
information needed is already present: `Check.localReps` and `Check.argReps`
(`Admission.java:513-524`) are used for exactly this purpose on known calls
(`Admission.java:640-648`), and the operand types are available from
`primops.txt.pp`. Same class as `CODEBASE-REVIEW-2026-09-15` L-compiler-2 (which covers
local-function results). Defence-in-depth only, because GHC-produced STG is type-correct.

*Regression tests:* (−) a fixture passing a `double` lane to `+#` asserting a refusal;
(+) existing `P02` programs stay green.

### PR-8 (LOW) — the undefined-edge policy still lives only in a class comment

`jvm/compiler/src/ghcjvm/compiler/Primops.java:24-27` — FACT:

```java
 * <p>Every argument and result is a word-lane value in a {@code long} local
 * slot. {@code Double#} values are raw IEEE-754 bits; an emitter converts at
 * its boundary. Comparisons yield {@code Int#} 1 or 0. Division by zero is
 * not defined by GHC for these primops and is not handled here.
```

`docs/research/OPERATOR-DECISION-BRIEFS-2026-09-16.md:41` recommends "Option 4 with 2
folded in — add a `target_defined` section to the profile … one row per primop family".
`grep -rn "target_defined" profiles/` returns nothing — FACT — so the brief's decision is
still unimplemented and `CODEBASE-REVIEW-2026-09-15` L-compiler-4 is still open.

I measured the exact rows that are owed (VERIFIED-BY-EXECUTION):

| edge | this backend | native GHC / x86 |
|---|---|---|
| `quotInt#`/`remInt#`/`quot*Word*` by 0 | `ArithmeticException` → fault, exit 4 | SIGFPE |
| `quotInt# minBound (-1)` | `minBound` | traps (INFERENCE) |
| `remInt# minBound (-1)` | `0` | traps (INFERENCE) |
| `quotInt8# (-128) (-1)` | `-128` | traps (INFERENCE) |
| `double2Int#` NaN / out of range | `0` / saturates | `INT64_MIN` (INFERENCE) |
| `uncheckedIShiftL# 1# 64#` | `1` (count mod 64) | `0` on x86-64 (INFERENCE) |
| `uncheckedIShiftL# 1# 65#` | `2` | — |
| `uncheckedShiftLInt8# 1#Int8 8#` | `0` (mod-64 **then** narrow) | `1` on x86 (`shl r8` masks the count to 5 bits) (INFERENCE) |
| `uncheckedIShiftL# 1# (-1#)` | `minBound` | — |
| `chr# (-1#)` | `-1`, and `ltChar# (chr# (-1#)) 'd'#` = `0` | `Char#` is a full word in GHC too (`ChrOp -> opNop`, `Prim.hs:1162`) — FACT |
| sNaN payload through `+##` | `7ff0…01` → `7ff8…01` (quieted, payload kept) | same on SSE (INFERENCE) |

The brief's proposed wording "shift counts mod 64 (mod-64-before-narrow for sized)"
matches what I measured exactly.

---

## (c) Primop cross-reference table (admitted / implemented / tested)

*Method.* Implemented names and their `(arity, results)` were read out of the real
`Primops.SPECS` map by reflection after compiling `Primops.java` with the pinned JDK 25.
GHC names, arities and result counts were parsed from the pinned
`.cache/ghc-native/src/compiler/GHC/Builtin/primops.txt.pp`
(`sources/manifest.json` profile `stable-ghc-9.14`). Corpus coverage is a source-level
scan of 241 `.hs` modules under `oracle/{0002,0005,0006,0022}` with Haskell pragmas and
comments stripped; it is a **lower bound**, because GHC's optimiser can synthesise
primops (e.g. `narrow8Int#`) that never appear in the source.

*Headline numbers (FACT):*

| axis | value |
|---|---|
| primops implemented in `Primops.SPECS` | **240** |
| admitted by `Admission` | **240** (identical set, by construction) |
| admitted-but-unimplemented | **0** |
| implemented-but-unadmitted | **0** |
| implemented names that are not GHC 9.14 primops | **0** |
| arity mismatches vs `primops.txt.pp` | **0** |
| result-count mismatches vs `primops.txt.pp` | **0** |
| verified by executing the emitted bytecode | **240 / 240**, ~2 147 000 value cases, **0 divergences** |
| with at least one corpus program | **124 / 240** |
| with **no** corpus program | **116 / 240** |

The 116 untested primops, by family:

* **comparisons of sized types (60)** — every `eq/ne/lt/le/gt/ge` of `Int8/16/32/64#` and
  `Word/Word8/16/32/64#` that is not touched by `P03SignedSweep`/`P03UnsignedSweep`,
  plus `eqWord# neWord# ltWord# leWord# gtWord# geWord#` (the plain `Word#` orderings —
  the only place `Long.compareUnsigned` is exercised for `Word#` — are entirely untested
  at source level).
* **all six narrowings (6)** — `narrow8Int# narrow16Int# narrow32Int# narrow8Word#
  narrow16Word# narrow32Word#`.
* **both multi-result primops (2)** — `quotRemInt#`, `quotRemWord#`; the `multi`
  continuation path of PR-3 is therefore untested from Haskell.
* **all four `Int64#`/`Word64#` shifts (4)** — `uncheckedIShiftL64# uncheckedIShiftRA64#
  uncheckedShiftL64# uncheckedShiftRL64#`.
* **bit-pattern conversions (5)** — `int16ToWord16# int32ToWord32# int64ToWord64#
  word16ToInt16# word64ToInt64# word8ToInt8#`.
* **`-##` (Double# subtraction), `gtFloat#`, `leFloat#`.**
* the remaining ~36 sized arithmetic/bitwise ops.

The full 240-row table (primop, implemented arity/results, GHC arity/results, agreement,
execution result, naming corpus programs) is in the companion file
`xref-table.md` in this directory; it is 262 lines and is not inlined here.

### Cross-reference of a different kind: RTS classes with no primop

`Primops.java` references **no** `ghcjvm.rts` class. Consequently (FACT, from
`grep -rl` over `jvm/rts/src` excluding each class's own file):

| RTS class | refs from `jvm/rts/src` | refs from `jvm/rts/test` |
|---|---|---|
| `HsArray` | 0 | 1 |
| `ByteArray` | 0 | 1 |
| `MutVar` | 0 | 1 |
| `StableTable` | 0 | 1 |
| `BoundThread` | 0 | 1 |
| `MVar` | 2 | 1 |
| `Stm` / `StmTxn` / `TVar` | 2 / 4 / 3 | 2 / 1 / 2 |

INFERENCE: the Goal 0007–0011 RTS capabilities are validated only by hand-written Java
self-check harnesses, never by compiled Haskell, because no primop reaches them. That is
consistent with those goals' scope, and it is the single largest gap between "the RTS can
do X" and "a Haskell program can do X".

---

## (d) Remaining primop surface for Goal 0013, and how to shard it

`primops.txt.pp` at the pinned revision declares **585 primops** (582 distinct names).
240 are implemented; **345 declarations remain** (FACT). A handful of wired-in primops
(`seq#` among them) are declared elsewhere and are not in this count.

| GHC section | total | impl | left | slice |
|---|---|---|---|---|
| Byte Arrays | 40 | 0 | 40 | J2 |
| Word# | 58 | 19 | 39 | A + B |
| SIMD Vectors | 30 | 0 | 30 | — out of scope |
| Addr# | 27 | 0 | 27 | J4 |
| Float# | 37 | 14 | 23 | D |
| Double# | 38 | 16 | 22 | D + E |
| Small Arrays | 17 | 0 | 17 | J3 |
| Prefetch | 16 | 0 | 16 | — (legal as no-ops) |
| Arrays | 15 | 0 | 15 | J1 |
| Concurrency primitives | 11 | 0 | 11 | H |
| Compact normal form | 11 | 0 | 11 | — out of scope |
| Exceptions | 10 | 0 | 10 | K |
| Fused multiply-add | 8 | 0 | 8 | E |
| STM-accessible Mutable Variables | 8 | 0 | 8 | I |
| Synchronized Mutable Variables (MVar) | 8 | 0 | 8 | H |
| Mutable variables | 7 | 0 | 7 | G |
| Bytecode operations | 7 | 0 | 7 | — out of scope |
| Weak pointers | 6 | 0 | 6 | K |
| Stable pointers and names | 5 | 0 | 5 | K |
| Etc (trace/alloc counters) | 5 | 0 | 5 | — out of scope |
| Int# | 30 | 26 | 4 | A |
| Parallelism | 4 | 0 | 4 | — out of scope |
| Continuations / Delay-wait / Tag-to-enum / Misc | 12 | 0 | 12 | K (tagToEnum only) |
| Int8/16/32#, Word8/16/32# | 120 | 114 | 6 | C |
| remaining singletons (`reallyUnsafePtrEquality#`, `keepAlive#`, call stacks, IPE) | 4 | 0 | 4 | G / K |
| **Char#, Int64#, Word64#, Narrowings** | **51** | **51** | **0** | complete |

### Proposed sharding

The **serialisation point** is that `Primops.Spec` today is
`record Spec(int arity, int results, Emitter emitter)` (`Primops.java:44`) and
`Codegen.primop` refuses any reference-lane argument (`Codegen.java:1367`). Every
state-token family therefore needs one shared ABI change first. Per
`AGENTS.md` ("If two agents need the same file, serialize the work or have the
coordinator own that file"), that change must be coordinator-owned and land alone.

**Phase 1 — no ABI change, fully parallel, 4 independent write slices:**

| slice | primops | n | notes |
|---|---|---|---|
| **A** overflow & wide integer | `addIntC# subIntC# addWordC# subWordC# plusWord2# timesWord2# timesInt2# quotRemWord2# mulIntMayOflo#` | 9 | multi-result already works (`quotRemInt#`); `Math.multiplyHigh`/`unsignedMultiplyHigh` cover the wide products |
| **B** bit manipulation | `popCnt{,8,16,32,64}# clz…# ctz…# byteSwap…# bitReverse…# pdep…# pext…#` | 35 | `Long.bitCount`/`numberOfLeadingZeros`/`numberOfTrailingZeros`/`reverse`/`reverseBytes`; only `pdep`/`pext` need loops |
| **C** sized quotRem | `quotRemInt8/16/32# quotRemWord8/16/32#` | 6 | a six-line extension of `sized()` (`Primops.java:275-347`) |
| **D/E** floating point | `minDouble# maxDouble# double2Float# float2Double# float2Int# sqrtFloat# powerFloat# **##`, the 18 transcendentals × 2 widths, FMA × 8, `decodeDouble_2Int# decodeDouble_Int64# decodeFloat_Int#` | ~50 | **blocked on an ADR** — see open question 1 |

Phase 1 is 100 primops, ~29 % of what remains, with zero shared-file conflicts if each
slice writes its own `Primops<Family>.java` registering into one registry (which also
keeps every file under the ~1000-line guidance).

**Phase 2 — coordinator-owned ABI slice F:** extend `Spec` to carry the GHC operand and
result *representations* (not just counts), teach `Codegen.primop` to accept reference
and zero-width (`State#`) lanes, and teach `Admission` to check operand reps. This one
change closes PR-3 and PR-7 as a side effect.

**Phase 3 — after F, parallel again:**

| slice | primops | n | RTS class that already exists |
|---|---|---|---|
| **G** MutVar + pointer identity + lifetime | 7 + `reallyUnsafePtrEquality# keepAlive# touch#` | 10 | `MutVar.java` |
| **H** MVar + concurrency | 8 + 11 | 19 | `MVar.java`, `Scheduler.java`, `Fiber.java` |
| **I** STM | 8 | 8 | `Stm.java`, `StmTxn.java`, `TVar.java` |
| **J** arrays & addresses (itself 4 sub-slices J1–J4) | 15 + 17 + 40 + 27 | 99 | `HsArray.java`, `ByteArray.java`, `Addr.java` |
| **K** exceptions, tags, weak, stable | 10 + 3 + 6 + 5 | 24 | `CatchFrame.java`, `MaskFrame.java`, `AsyncUnwind.java`, `StableTable.java` |

**Table-driven design recommendation.** Generate a checked-in resource from
`primops.txt.pp` — one row per primop: name, operand reps, result reps, `CanFail`/`effect`
flags, and a `target_defined` marker — and make it the *single* source of truth that
`Admission`, `Primops` and the differential test generator all read. Two of this review's
findings (PR-3, PR-7) and the missing `target_defined` table (PR-8) collapse into that one
artefact, and each slice then contributes only emitters, not a second copy of the arity
table.

**Test-harness recommendation.** The harness I built for this review (compile the real
`Emitter` into a real classfile, run it against a `BigInteger`/IEEE model over ~2 M values)
found the 240 existing primops clean in about 40 seconds of wall clock. It should become a
`make` target so every Goal 0013 slice lands with an executable differential check rather
than relying on the corpus alone — which today misses 116 of 240 primops.

---

## (e) Open questions

1. **libm fidelity (blocks slice D).** GHC calls the platform `libm` for
   `sinDouble#`, `expDouble#`, `**##` and friends; results are not bit-reproducible
   across platforms. `java.lang.Math` allows 1 ulp and semi-monotonicity;
   `StrictMath` is fdlibm-exact but not libm-exact. Today the corpus *refuses* these
   (`N03Sin`, `N07Power`, `N07Sin` are negative entries — FACT). Does Goal 0013 admit them
   with a declared target-defined tolerance, or stay refused? This needs an ADR before any
   code, because it decides whether the differential oracle stays byte-exact.
2. **Does `target_defined` land before or after Goal 0013?** Goal 0013 adds roughly 35 more
   GHC-undefined edges (`pdep`/`pext` on out-of-range, `float2Int#`, `clz`/`ctz` of 0 —
   which GHC *does* define as the width, sized shifts). Adding the profile section after
   the fact means re-deriving them from code rather than from decisions.
3. **Should division by zero become a Haskell-level fault?** GHC has `raiseDivZero#`.
   Making the compiler emit an explicit zero test that reaches the explicit stack would
   remove PR-2's INV-STACK tension before `catch#` lands — but it costs a branch per
   division and needs a measurement, not an assumption (global rule: instrument first).
4. **Is `Char#` intended to be a full 64-bit lane?** `chr# (-1#)` currently produces a
   negative lane that `ltChar#` sorts above every code point. GHC's `ChrOp -> opNop`
   (`Prim.hs:1162`) matches, and `jstg2` bounds only *literal* char values to `0x10FFFF`
   (`validate.py:617`) — so the two agree today, but nothing states it as a decision.
5. **Should the Java `Reader`/`Admission` enforce V7.2 literal ranges?** Today the
   normative compiler trusts a non-normative Python validator (PR-4). If the answer is
   "no", the Java compiler's documented standalone mode (`Main.java:29-31`) should say so.
6. **Diagnostic stability across the admission/codegen boundary.** Arity failures are
   reported by codegen with a different message shape than admission refusals (PR-3).
   Which text is the frozen one for the negative corpus?

---

## Method and reproduction

Harness (scratch only, nothing written into the repository):

```
scratchpad/harness/Gen.java    # compiles Primops.Spec.emitter into a real classfile,
                               # loads it, exposes run(name, a, b) -> long[]
scratchpad/harness/Ref.java    # canonical-form encode/decode per GHC type
scratchpad/harness/Check.java  # BigInteger model for 218 integer primops
scratchpad/harness/FCheck.java # IEEE model for the 22 Double#/Float# primops
scratchpad/harness/Edge.java   # characterisation of the GHC-undefined edges
scratchpad/parse.py            # parses primops.txt.pp into name/arity/results/signature
```

Commands and outcomes:

```
javac -d cls jvm/compiler/src/ghcjvm/compiler/Primops.java     -> rc 0
java -cp cls Dump                                              -> 240 specs
python3 parse.py                                               -> 580 GHC signatures
java -cp cls Check ghc-sigs.tsv impl-primops.tsv
    -> checked=218 skipped=22 value-cases=1183537 failures=0
java -cp cls FCheck
    -> float/double cases=963739 failures=0
java -cp cls Edge                                              -> edge characterisation above
```

JDK: `temurin-bin-25.0.3` on PATH (the flake's pinned JDK 25). `make check` / `make ready`
were **not** run (read-only review, heavy targets excluded by the brief).
