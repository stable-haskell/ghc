# W1.20 "rts-link hardening" review (prefix L20)

Target: branch `agent/grok/w1.20-rts-link`, tip 9cc7ae93, base 5e73923e,
worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.20-rts-link`.
Reviewer: fresh read-only adversarial review, 2026-09-22. One commit, 5 files.
Nothing in any repository tree was modified; probes live only in the scratchpad.

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS.** The substance is sound: RC-9's two named sites
and RC-10 are fixed and verified failing-first (by me, on the parent), RC-16 is
enforced against the naming the compiler already emits (not a rename; allowlists
untouched), and the 13 new checks are distinct behaviours. Two items must precede
integration; the rest are follow-ups.

Must precede integration:

1. **L20-1** — the commit has no `Goal-0005-Category:` trailer although it touches
   `jvm/rts/...`; `tests/goal0005/test_order.py` fails such a commit and `make check`
   runs it. Amend the message with `Goal-0005-Category: none` (wave plan §4).
2. **L20-2** — the branch's own Javadoc claim "link-time host failures never escape
   as an undocumented exit 1" is false: a `LinkageError` thrown by `defineClass` in
   `Linker.instance` escapes `Main.run` (VERIFIED-BY-EXECUTION with two hostile
   jars). One-line fix plus two negative checks; it is the very defect class the WP
   exists to close, so it should land in this slice (or the Javadoc claim must be
   withdrawn and a follow-up WP opened).

Follow-ups (may land after integration): L20-3 (RC-18 scope creep and exit-contract
change without a test), L20-4 (residual unchecked exceptions on missing manifest
fields only reach the blanket catch), L20-5 (duplicate module manifests are not
refused; winner is hash-order dependent), L20-6 (no failing-first evidence recorded
by the branch), L20-7 (deep-chain predicate is loose), L20-8 (temp dirs leaked),
L20-9 (RC-16 contract undocumented; RTS duplicates `classNameOf`).

## Findings

### L20-1 (HIGH, process gate) — no `Goal-0005-Category:` trailer on a `jvm/rts` commit

File: commit 9cc7ae93 message. Verbatim body (`git show -s --format=%B`):

```
Harden rts-link against malformed manifests and deep import graphs.

Map jar-provided representation and word parse failures to Linker.Refused,
walk plan/instance with an explicit module stack, require hs/<unit>/<module>
class names, and keep Main's link path on the documented 3/5 exit contract.
```

Rule: `tests/goal0005/test_order.py:32-37,97-101` — `LOWERING = ("jvm/", ...)`,
`if not trailers: failures.append(f"{sha}: changes {path} without a Goal-0005-Category trailer")`.
Wave plan §4 repeats it. Scenario: after integration `make goal0005-tests` (in
`check`) fails on this commit. Confidence: VERIFIED-BY-EXECUTION — the test module's own
regex and `LOWERING` tuple applied to commit 9cc7ae93 report
`FAIL: changes jvm/rts/src/ghcjvm/rts/Linker.java without a Goal-0005-Category trailer`
(lowering paths: Linker, Loader, Main, SelfCheck; trailers: none).
Fix: amend the message with `Goal-0005-Category: none` before integration.

### L20-2 (HIGH) — `LinkageError` from `defineClass` still escapes `Main.run` as exit 1

File: `jvm/rts/src/ghcjvm/rts/Main.java:80-97` at the tip:

```java
    } catch (Loader.Rejected | Json.Refused | IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    } catch (StackOverflowError e) {
      ...
      return Abi.EXIT_LOAD;
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return Abi.EXIT_LOAD;
    }
```

and `Loader.java:100` `return defineClass(binary, bytes, 0, bytes.length);` with no
catch. `Loader.check` verifies with the Class-File API, which does not check
superclass finality or superclass existence; HotSpot does, at `defineClass`.
Scenario (VERIFIED-BY-EXECUTION, scratchpad probe against the tip's classes):

- module class `hs/main/A` with superclass `java/lang/String` (an allowlisted name):
  `Main.run` threw `java.lang.IncompatibleClassChangeError: class hs.main.A cannot
  inherit from final class java.lang.String` -> JVM exit 1 with a stack trace.
- module class with superclass `hs/main/A$Base` (own-namespace prefix, absent from
  the jar): `Main.run` threw `java.lang.NoClassDefFoundError: hs/main/A$Base`.

Both contradict the new Javadoc at `Main.java:29-30` ("Manifest and link-time host
failures never escape as an undocumented exit 1 (RC-9/RC-10): they map to 3 or 5")
and the Linker Javadoc "A generated class's constructor therefore never runs for a
program that is refused" (in a chain, dependencies are already constructed when the
importing module's `defineClass` fails). Confidence: VERIFIED-BY-EXECUTION.
Fix: (a) in `Loader.check`, require the superclass to be exactly `ghcjvm/rts/Code`
(the only superclass `Codegen.java:329` emits); (b) wrap `defineClass` in
`Loader.load` with `catch (LinkageError e) -> Rejected`; (c) add `LinkageError` to
the link-phase catch in `Main.run` as the backstop. Tests: two negative SelfCheck
cases (final superclass; absent own-namespace superclass) expecting `rejected:` and
exit 5, plus the existing well-formed control.

### L20-3 (MEDIUM, scope) — RC-18 rethrow changes the run-time exit contract, outside the WP, untested

File: `jvm/rts/src/ghcjvm/rts/Main.java:120-122`:

```java
    } catch (VirtualMachineError | LinkageError e) {
      // OOM / LinkageError are not Haskell faults (RC-18).
      throw e;
```

The parent mapped every `Error` at run time to exit 4; now `OutOfMemoryError` and
`LinkageError` propagate out of `main` -> JVM exit 1. RC-18 is not in the W1.20
definition (wave plan line 290: "RC-9, RC-10, RC-16, exit contract, malformed
manifest tests"). The contract text at `Main.java:27-28` still lists 0/2/3/4/5, so
exit 1 is now a documented-in-prose but unnumbered outcome. No test exercises exit
4 or the rethrow; `mainExitContract` covers 0/2/3/5 only. Confidence:
CONFIRMED-BY-READING. Fix: either revert this hunk for this slice, or keep it and
(i) record the decision in the exit-contract text (Abi/Main) as a numbered outcome,
(ii) add an exit-4 case and a rethrow case to `mainExitContract`.

### L20-4 (MEDIUM) — missing manifest fields still surface as Java exceptions, caught only by the blanket backstop

Files: `Linker.java:264-265`:

```java
          if (!im.get("arity").equals(target.entry().get("arity")) || !im.get("arg_reps").equals(target.entry().get("arg_reps"))) {
```

and every `key(x.get("id"))`/`key(def.get("con"))`/`key(am.get("static"))` site
(`Linker.java:127,131,199,237,278,281,388,440`): `Json.render(null)` throws
`IllegalArgumentException("not a canonical JSON value: null")` (`Json.java:141-142`).
VERIFIED-BY-EXECUTION on the tip: an import without `arity` gives
`ghc-jvm: load failed: java.lang.NullPointerException: Cannot invoke "Object.equals(Object)" ...`
exit 5; a binding without `id` gives `load failed: java.lang.IllegalArgumentException:
not a canonical JSON value: null` exit 5. Exit code is documented, but the message
names no field and the same catch would relabel a genuine Linker bug as "a class or
manifest failed its checks" (exit 5) with the stack trace discarded. In-process
callers of `Linker.link` (SelfCheck, future drivers) still get unchecked exceptions.
Fix: a `Json.field(map, name, what)` accessor that refuses a missing key, used at
these sites; keep the backstop but print the stack trace to stderr so a real bug is
not silent. Tests: one negative case per missing field (`id`, `arity`, `arg_reps`,
`con`, `static`) expecting `refused:` naming the field.

### L20-5 (MEDIUM) — duplicate module manifests are not refused; the winner is hash-order dependent

File: `Linker.java:119-120`:

```java
        String module = Json.str(m.get("module"), "module");
        manifests.put(module, m);
```

and `Linker.java:127` `bindings.put(key(bm.get("id")), ...)`, both last-wins over
`files.entrySet()` of a `HashMap` (`Main.readJar`). VERIFIED-BY-EXECUTION: a jar
with `hs/main/A.link.json` (well-formed) and `zz/A.link.json` (same module, entry
arity 2) linked or was refused depending only on which entry name the map iterated
last (variant 0 refused, variant 1 linked, with the contents swapped). A hostile jar
can therefore shadow a module's manifest silently; this is the "duplicate symbols"
case of the malformed-manifest family and the sibling of RC-20 (last-wins entry).
Pre-existing, not introduced here, but W1.20 owns "malformed manifest tests".
Fix: refuse a second manifest for the same module and a second binding for the
same id. Tests: duplicate-module and duplicate-binding jars expecting `refused:`.

### L20-6 (MEDIUM, evidence) — no failing-first evidence recorded by the branch

Nothing in the commit message, no evidence file, no note names the parent or the
observed failures. Wave plan §4: "Failing-first regression for every defect, from
the recorded parent commit". I reproduced it myself: the tip's `SelfCheck.java`
compiled against the parent's `jvm/rts/src` (5e73923e) reports

```
FAIL linker: unknown representation is refused (RC-9): rte: java.lang.IllegalArgumentException: representation NOT-A-REP
FAIL linker: malformed static word is refused (RC-9): rte: java.lang.NumberFormatException: For input string: "not-a-number"
FAIL linker: static_def with unknown constructor is refused (RC-9): linked
FAIL linker: module class outside unit/module namespace is refused (RC-16): linked
FAIL linker: deep module import chain does not overflow (RC-10): soe
Exception in thread "main" java.lang.IllegalArgumentException: representation NOT-A-REP
	at ghcjvm.rts.Linker.repCode(Linker.java:373) ... at ghcjvm.rts.Main.run(Main.java:77)
```

(33 ok, then the exit-contract check crashed the run — the RC-9 exit-1 escape
itself). Confidence: VERIFIED-BY-EXECUTION. Fix: record this (or the author's own
run) in the commit message or the WP's evidence note.

### L20-7 (LOW) — deep-chain predicate accepts any typed refusal

File: `jvm/rts/test/ghcjvm/rts/SelfCheck.java:391-393`:

```java
    String deep = linkerCaught(importChain(50_000), "M0", "entry");
    check("linker: deep module import chain does not overflow (RC-10)", !deep.equals("soe") && !deep.startsWith("rte:"), deep);
```

Any `refused:`/`rejected:`/`json:` outcome passes, so a regression that refuses the
chain early for an unrelated reason would still be green. On the tip the chain
actually links (VERIFIED-BY-EXECUTION: probe printed `P1 deep 50000: linked`). Fix:
`deep.equals("linked")`. Also note the cost: SelfCheck user CPU went from about 4 s
(master build) to about 16 s on the tip; the e2e test took 27 s under `-Xmx1g`.
Acceptable, but the depth could be the review's verified 20,000 if it grows.

### L20-8 (LOW, hygiene) — `mainExitContract` leaks temp directories

File: `SelfCheck.java:441-452` `Files.createTempDirectory("ghc-jvm-linkcheck-")`
three times per run, never deleted. Observed paths under `$TMPDIR` after each run.
Fix: delete the directory in a `finally`, or build one directory and remove it at
the end of `mainExitContract`.

### L20-9 (LOW, contract) — RC-16 rule is enforced but not written down; RTS duplicates `classNameOf`

`Linker.java:478-481` `modulePrefix` re-implements `Codegen.java:184-185`
`classNameOf`, and the `unit` manifest field becomes mandatory
(`Linker.java:266`). ADR 0012 §8 and the link-manifest description do not mention
`unit`, `class`, or the `hs/<unit>/<module>` rule. W0.8 owns `Codegen`'s ABI core
(D6 sharding in `ClassEmit`); a change there now silently breaks linking unless the
RTS copy moves in step. Not a scope violation (RC-16 is in the WP definition; no
rename; `RTS_ALLOWLIST`/`JAVA_ALLOWLIST` byte-identical), but the coupling needs a
sentence in the W0.8 ABI freeze document and a compiler-side test that the emitted
manifest links under this rule. Note also a small widening: `instance` now passes
the module prefix (not the class name) as the reference prefix, so a future
`hs/u/M$X` may name `hs/u/M$Y`; consistent with the intended sharding.

### Not findings (checked, clean)

- RC-9 named sites: `repCode` -> `Refused` (`Linker.java:453-467`), `parseWord`
  (`:470-476`), plus new null guards in `enter` (`:427,443`). The grep for
  `parseLong|parseInt|valueOf|charAt|substring|get(` over Linker/Loader found no
  other parse on untrusted text; remaining `get(` sites are covered by L20-4.
- RC-10: both walks are explicit-stack (`plan` `:215-291`, `instance` `:298-341`);
  cycle detection via `planning` preserved and tested (two-module cycle refused);
  I traced diamond, duplicate-import and self-import cases by reading: correct.
  No numeric bound needed (memory-bounded by the jar); `Json.MAX_MANIFEST_DEPTH`
  still bounds JSON nesting.
- Hostile entries: `../../../etc/passwd.class` and `/abs/x.link.json` in a jar —
  the first is ignored (never a planned class name), the second is refused by
  `Json` before any class is defined; the loader never touches the filesystem.
  Superclass `ghcjvm/rts/Main` is rejected by the unchanged allowlist. A class
  with major version 99 is rejected at parse. All VERIFIED-BY-EXECUTION.
- Plan-before-instance invariant retained (`every link check finishes before any
  class is instantiated` still ok); class verification (Class-File API) still runs
  in `plan` before any `defineClass`.
- The 76 deleted lines are the recursive `plan`/`instance` bodies, the old `Plan`
  record, the two RC-9 throw sites and one Javadoc sentence; every prior check
  (no manifest, cycle, not-a-function, arity/reps mismatch, statics, constructors,
  verify) survives in the iterative form. `EXPECTED_CHECKS` 55 -> 68 matches the
  13 new checks; no existing check was weakened or removed.
- RC-19 and RC-22 are untouched, as expected: they are not in the W1.20 definition.

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author/committer, attribution | PASS — `Moritz Angermann <moritz@zw3rk.com>` for both; no attribution strings in the message |
| (b) protected paths | PASS — only `Linker.java`, `Loader.java`, `Main.java`, `SelfCheck.java`, `tests/e2e/test_runtime.py`; no MANIFEST.json/SHA256SUMS/goals/state/adr/freeze/AC-STATUS/expected/allowlist touched |
| (c) SPDX on new files | PASS (vacuous) — no new tracked files; all five modified files already carry SPDX |
| (d) tests gated from `check` | PASS — SelfCheck is run by `tests/e2e/test_runtime.py` (`e2e` in `check`); it asserts the build products exist rather than skipping; `test_java_test_classes_are_gated` 4/4 ok |
| (e) no test hooks; distinct cases | PASS — no new hooks (`Main.run` and `Loader.check` were already package/public for tests); 13 checks are 13 behaviours, no loop padding |
| (f) small, coherent, buildable | PASS — one commit, `make jvm` clean under `-Werror`; `git diff --check` clean |
| (g) `Goal-0005-Category:` trailer | **FAIL** — absent (L20-1) |
| (h) machine paths/secrets | PASS — none committed |
| (i) inside WP scope | PARTIAL — RC-9/10/16/exit contract/tests are in scope; the RC-18 hunk is not (L20-3). No single-owner file (`Abi.java`, `Fiber.java`, …) touched; `git diff 5e73923e HEAD --stat -- jvm/compiler jvm/rts/src/ghcjvm/rts/Abi.java jvm/rts/src/ghcjvm/rts/Loader.java` shows only `Loader.java` (17 insertions, 3 deletions) |

## Tests run

All from the worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.20-rts-link` unless noted.

- `timeout 600 nix develop --command bash -c 'make jvm'` — built, no warnings.
- `timeout 120 nix develop --command java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.SelfCheck` — exit 0, 68 `ok` lines
  (8 new `linker:` incl. 3 controls, 5 new `main:` exit-contract checks). Stderr carries the expected
  `ghc-jvm: link refused: ...` lines from in-process `Main.run`.
- `timeout 300 nix develop --command python -m unittest tests.e2e.test_runtime -v` — 1 test ok (27 s).
- `timeout 300 nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated -v` — 4 tests ok.
- Failing-first (scratchpad, `w120-parent/`): parent `jvm/rts/src` at 5e73923e + tip `SelfCheck.java`, compiled with
  `javac --release 25`; run: exit 1, 33 ok, 5 FAIL lines quoted in L20-6, then an uncaught `IllegalArgumentException`
  from `Main.run`.
- Hostile probes (scratchpad `w120-probe/ghcjvm/rts/Probe.java`, compiled against the tip's `.build/jvm/rts`), results:
  P0 control linked; P1 50,000-chain linked; P2 import without `arity` -> NPE / exit 5; P3 binding without `id` -> IAE / exit 5;
  P4 superclass `java/lang/String` -> `IncompatibleClassChangeError` escapes `Main.run`; P6 absent `hs/main/A$Base` superclass ->
  `NoClassDefFoundError` escapes `Main.run`; P7 duplicate module manifest -> order-dependent link/refuse; P8 superclass
  `ghcjvm/rts/Main` -> rejected; P9 traversal/absolute entry names -> ignored / `Json` refused; P10 major version 99 -> rejected.
  P5 (unit `../..`) could not be built by the probe (`ClassDesc.ofInternalName` rejects it) — untested, HYPOTHESIS only.
- `timeout 300 nix develop --command python -m unittest tests.goal0005.test_order -v` — the seven synthetic-repo controls
  passed; `test_this_repository_meets_the_order_rule` was killed by the 300 s timeout (it `git show`s every commit since
  the freeze), so I applied the module's `TRAILER` regex and `LOWERING` tuple to commit 9cc7ae93 alone: it fails the rule
  (quoted in L20-1).

## Labels

FACT: everything under "Tests run", the ALWAYS-CHECK table, the quoted code, the compiler's `classNameOf`/`unit` emission.
INFERENCE: L20-9's coupling risk; the plan/instance walk correctness for diamonds/self-import (traced by reading, not executed).
HYPOTHESIS: P5 (`unit` containing path segments reaching `defineClass` with an illegal name) — not demonstrated.
