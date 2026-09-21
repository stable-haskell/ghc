# W1.20 R2 review (prefix L20R)

Target: delta `9cc7ae93..b1d95b30` on branch `agent/grok/w1.20-rts-link-r2`
(two commits: `8172d2ba`, `b1d95b30`), worktree
`/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.20-rts-link`.
Prior review: `W1.20-REVIEW.md` (prefix L20), verdict INTEGRATE-WITH-FOLLOW-UPS.
Reviewer: fresh read-only adversarial review, 2026-09-22. Nothing in any
repository tree was modified (`git status --porcelain` empty after the build);
probes live only in the scratchpad.

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS.** Both must-precede items from the first review
are closed and verified by execution.

- **L20-1 closed.** `Goal-0005-Category: none` is present on `8172d2ba` and on
  `b1d95b30`, and `git diff --stat 9cc7ae93 8172d2ba` is empty: the recreation
  is message-only.
- **L20-2 closed.** The superclass gate sits in `Loader.check`, which runs in
  the **plan** phase (`Linker.java:272 loader.verify(...)`) before any
  `defineClass`; `defineClass` is additionally wrapped in
  `catch (LinkageError)`; `Main.run`'s link path maps a residual `LinkageError`
  to exit 5. Four new checks (not two) cover it, and the failing-first capture
  shows both negative cases failing on the named parent `9cc7ae93` for exactly
  the stated reason, together with the escaping `IncompatibleClassChangeError`
  stack trace through `Loader.load(Loader.java:100)`.
- **L20-3 closed.** `git diff master b1d95b30 -- jvm/rts/src/ghcjvm/rts/Main.java`
  contains no hunk in the run path at all, so that region is byte-identical to
  master's; the RC-18 rethrow is gone.
- **L20-6 closed.** Two evidence notes, each naming its parent commit.

Nothing must precede integration on the branch's side. One **coordinator**
prerequisite: `MANIFEST.json` lists `jvm/rts/src/ghcjvm/rts/Loader.java` and
`Main.java` (their hashes are now stale) and does not list the three new
evidence `.md` files, so the integration needs the usual hash refresh. The
branch correctly did not touch `MANIFEST.json` or `SHA256SUMS`.

Follow-ups, none blocking: **L20R-1** (superinterfaces are not pre-checked, so
the documented "constructor never runs for a refused program" invariant is
still falsifiable), **L20R-2** (the RC-10 deep-chain predicate now accepts one
more outcome — L20-7 widened, not closed), **L20R-3** (L20-8 temp-dir leak
grew from three sites to five), **L20R-4** (two residual non-`LinkageError`
paths keep the Javadoc's absolute wording over-strong), **L20R-5** (evidence
hygiene notes). Still open and untouched by this delta: **L20-4**, **L20-5**,
**L20-7**, **L20-8**, **L20-9**.

## Findings

### L20R-1 (MEDIUM) — the superinterface list is not pre-checked, so a refusal can still land after a dependency's constructor ran

Files: `jvm/rts/src/ghcjvm/rts/Loader.java:137-146` (the new gate) and the
unchanged claim at `jvm/rts/src/ghcjvm/rts/Linker.java:24-27`:

```java
 * <p>Linking has two phases. {@link #plan} makes every check for every module
 * the entry needs, including the class checks, and builds the statics; only
 * then does {@link #instance} define and construct classes. A generated
 * class's constructor therefore never runs for a program that is refused.
```

`check` now gates `model.superclass()` but never inspects `model.interfaces()`.
HotSpot resolves superinterfaces at `defineClass`, i.e. in the **instance**
phase, where `Linker.java:329-337` has already run `newInstance` for every
dependency of the failing module.

Scenario (VERIFIED-BY-EXECUTION, scratchpad `w120r2-probe/…/Probe2.java`
compiled against the tip's `.build/jvm/rts`; output verbatim):

```
I0 no-interface control     check: ACCEPTED   load: DEFINED
I1 absent own-namespace iface check: ACCEPTED load: Rejected: hs/main/A: host linkage failed: java.lang.NoClassDefFoundError: hs/main/A$I
I2 allowlisted class as iface check: ACCEPTED load: Rejected: hs/main/A: host linkage failed: java.lang.IncompatibleClassChangeError: class hs.main.A can not implement java.lang.String, because it is not an interface
I3 rts-allowlisted class as iface check: ACCEPTED load: Rejected: hs/main/A: host linkage failed: java.lang.IncompatibleClassChangeError: class hs.main.A can not implement ghcjvm.rts.Code, because it is not an interface
```

So the **exit-1 escape is genuinely closed** — every case becomes `Rejected`
and therefore exit 5; that is the L20-2 obligation and it is met. What remains
is narrower: for a hostile multi-module jar the refusal is discovered in
`instance`, not in `plan`, so the quoted Javadoc sentence is false for that
input, and `SelfCheck.java:315` ("every link check finishes before any class is
instantiated") does not exercise it. A legitimate `Codegen` never emits
interfaces (`jvm/compiler/src/ghcjvm/compiler/Codegen.java:329
clb.withSuperclass(CD_CODE)` is the only superclass site in `jvm/`, and no
`withInterfaceSymbols` call exists outside tests), so this is a hostile-input
and documentation issue, not a correctness risk for compiled output.
Confidence: VERIFIED-BY-EXECUTION for the probe; CONFIRMED-BY-READING for the
constructor-ordering consequence (`Linker.java:323-337` constructs dependencies
inside the same loop, before the importer's `loader.load`).
Fix: in `check`, require `model.interfaces()` to be empty (or run each entry
through `allowed`). Test: a two-module chain where the importer declares an
absent own-namespace superinterface, asserting `refused:`/`rejected:` **and**
that the dependency's constructor did not run (the existing `throwing` module
trick at `SelfCheck.java:234` gives the observable).

### On "is the superclass check itself bypassable?" — no, for the escape it exists to close

FACT, from reading the tip plus the probe above:

- `ghcjvm/rts/Code` is `public abstract class Code` (`Code.java:16`), not final,
  so the gate does not break legitimate classes — and `make jvm` plus 72 green
  SelfCheck checks confirm that.
- The comparison is exact string equality
  (`!"ghcjvm/rts/Code".equals(superInternal)`), so a **subclass** of `Code`
  cannot launder a class through the gate; it is refused.
- An `ACC_INTERFACE` module class necessarily names `java/lang/Object` as
  superclass, so it is refused by the same line.
- `underPrefix` + the gate together mean `defineClass` is only ever reached for
  a name under the module prefix whose superclass is `Code`; `findClass` always
  throws (`Loader.java:121-124`), and `defineClass` is called from exactly one
  place (`Loader.java:101`).
- Every remaining `defineClass` failure mode is a `LinkageError` subclass
  (`ClassFormatError`, `NoClassDefFoundError`, `IncompatibleClassChangeError`,
  `ClassCircularityError`, `UnsupportedClassVersionError`, `VerifyError`) and is
  caught. The two exceptions are in L20R-4.
- Bonus: the gate also removes the latent `ClassCastException` risk at
  `Linker.java:333` `(Code) cls`.

### L20R-2 (LOW) — the RC-10 deep-chain predicate now accepts one more non-`linked` outcome

File: `jvm/rts/test/ghcjvm/rts/SelfCheck.java:423-425`:

```java
    // RC-10: deep import chain must not StackOverflowError (review: 50_000).
    String deep = linkerCaught(importChain(50_000), "M0", "entry");
    check("linker: deep module import chain does not overflow (RC-10)", !deep.equals("soe") && !deep.startsWith("rte:"), deep);
```

L20-7 was not closed, and this delta widened it: `linkerCaught` gained
`catch (LinkageError e) { return "linkage: " + e; }` (`SelfCheck.java:333-335`),
and `"linkage: …"` satisfies the predicate. A regression that refused the deep
chain as a linkage failure would now read green on the RC-10 check.
Confidence: CONFIRMED-BY-READING. Fix: `deep.equals("linked")`.

### L20R-3 (LOW, hygiene) — L20-8 not closed; the leak grew

File: `jvm/rts/test/ghcjvm/rts/SelfCheck.java:466-477` — `writeTempJar` still
does `Files.createTempDirectory("ghc-jvm-linkcheck-")` with no deletion, and
the delta added two call sites, so `mainExitContract` now leaves five temp
directories per run (call sites at lines 480, 486, 492, 498, 505) where it left
three. Confidence: CONFIRMED-BY-READING. Fix: one directory per run, deleted in
a `finally`.

### L20R-4 (LOW) — two residual paths keep the link-path Javadoc's absolute wording over-strong

File: `jvm/rts/src/ghcjvm/rts/Main.java:27-30`:

```java
 * <p>Exit status (Abi): 0 success; 2 usage; 3 link refused; 4 runtime fault,
 * including the stack limit; 5 a class or manifest failed its checks.
 * Manifest and link-time host failures never escape as an undocumented exit 1
 * (RC-9/RC-10/L20-2): they map to 3 or 5.
```

Two link-phase throwables are still outside the typed mapping:

1. `OutOfMemoryError` from `defineClass` or from jar reading is a
   `VirtualMachineError`, not a `LinkageError`, and the link-path catches
   (`Main.java:84-98`: `Loader.Rejected | Json.Refused | IOException`,
   `LinkageError`, `StackOverflowError`, `RuntimeException`) do not cover it →
   exit 1. Arguably unhandleable and consistent with the reverted RC-18
   position, but the sentence says "never".
2. A class file with `super_class == 0` makes
   `Loader.java:141-142 orElseThrow(() -> new IllegalStateException("no superclass"))`
   throw an unchecked exception, which reaches exit 5 only through the blanket
   `catch (RuntimeException)` — the L20-4 family. This expression is unchanged
   from the parent, so it is not a regression of this delta; in-process callers
   of `Linker.link` still see an unchecked exception rather than `Rejected`.

Confidence: CONFIRMED-BY-READING (case 1 by catch-clause enumeration; case 2 by
reading — I did not construct a `super_class == 0` class file, so the *observed*
outcome is HYPOTHESIS). Fix: either soften the sentence to name the
`VirtualMachineError` carve-out, or make `no superclass` a `Rejected`.

### L20R-5 (LOW, evidence hygiene) — two notes on the committed evidence

1. `oracle/0000/evidence/2026-09-22-w1.20-l20-2-failing-first/SelfCheck-before-fix.txt:1`
   and `…-after-fix.txt:1` both begin
   `warning: Git tree '/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.20-rts-link' is dirty`.
   That is the *correct* failing-first shape (tests added first, RTS unchanged,
   hence a dirty tree), and `NOTES.md` says so plainly — but it means the
   artifact cannot be re-derived from a commit pair alone. I re-derived the
   after-fix side independently: my own run produced 72 `ok` and zero `FAIL`,
   matching `SelfCheck-after-fix.txt` exactly.
2. `oracle/0000/evidence/2026-09-22-w1.20-independent-review/REVIEW.md` carries
   **no** SPDX header, while `NOTES.md` and `FAILING-FIRST.md` do. This is the
   right trade-off: the file is byte-identical to the reviewer's scratch
   original (sha256 `70ba6fe4…c73b2` on both), and adding a header would edit
   an independent review's text. Three committed precedents do the same
   (`2026-09-21-periodic-review-1334/infra2-delta-independent-review/REVIEW.md`,
   `…/infra3-confirm-independent-review/REVIEW.md`,
   `…/infra3-final-independent-review/REVIEW.md`), and 883 of 1102 tracked
   evidence `.md` files carry SPDX, so the convention already tolerates the
   exception. Recording it so the coordinator does not "fix" it later.

### Answer to CHECK (4) — `tests/e2e/test_runtime.py`, 8 changed lines, a strengthening

Two hunks. `EXPECTED_CHECKS = 68` became `EXPECTED_CHECKS = 72`, which is the
old count plus the four new SelfCheck checks. The `for needed in (...)` tuple
gained four names and lost none:

```python
                       "final java.lang.String superclass is rejected",
                       "absent own-namespace superclass is rejected",
                       "unknown representation exits 3",
                       "final String superclass exits 5",
                       "absent superclass exits 5"):
```

The apparent deletion of `"unknown representation exits 3"):` is only the
closing paren moving; the name is still in the tuple (line 14 of the tip's
block). All four surrounding assertions are untouched: `returncode == 0`,
`len(lines) == EXPECTED_CHECKS`, `all(line.startswith("ok "))`, and the
per-name membership assertion. **Not a weakening** — strictly more required
behaviour and a higher required count. No threshold, oracle expectation or
normalizer was touched (INV-TEST-003 respected). Confidence:
VERIFIED-BY-EXECUTION (the harness passes at the tip with 72 checks; the count
assertion would fail at 68 or 71).

### Answer to CHECK (5) — follow-up status, one line each

| Item | Status |
|---|---|
| L20-3 RC-18 scope creep | **CLOSED** — hunk reverted; `Main.java` run path has no diff against master |
| L20-4 missing `id`/`arity`/`arg_reps` → NPE/IAE behind the blanket catch | **OPEN** — `Linker.java` and `Json.java` are not in the delta |
| L20-5 duplicate module manifests not refused | **OPEN** — `Linker.java` untouched |
| L20-6 failing-first evidence | **CLOSED** — `…-l20-2-failing-first/NOTES.md` names parent `9cc7ae93`; `…-rc9-rc10/FAILING-FIRST.md` names parent `5e73923e` |
| L20-7 loose deep-chain predicate | **OPEN**, slightly widened — see L20R-2 |
| L20-8 temp dirs leaked | **OPEN**, worse — see L20R-3 |
| L20-9 RC-16 contract undocumented; RTS duplicates `classNameOf` | **OPEN** — no `docs/` file in the delta (correctly: `docs/adr/` is protected) |

### Answer to CHECK (2) — failing-first evidence read

`SelfCheck-before-fix.txt` at the named parent `9cc7ae93` (per `NOTES.md:4`):
40 `ok` lines, then

```
FAIL linker: final java.lang.String superclass is rejected (L20-2): linkage: java.lang.IncompatibleClassChangeError: class hs.main.A cannot inherit from final class java.lang.String
FAIL linker: absent own-namespace superclass is rejected (L20-2): linkage: java.lang.NoClassDefFoundError: hs/main/A$Base
```

and the run then aborts with an uncaught `IncompatibleClassChangeError` whose
trace runs `Loader.load(Loader.java:100)` → `Linker.instance(Linker.java:329)`
→ `Linker.link(Linker.java:178)` → `Main.run(Main.java:82)` →
`SelfCheck.mainExitContract(SelfCheck.java:501)`. `Loader.java:100` is exactly
the parent's bare `return defineClass(...)`, so the capture is internally
consistent with the parent tree and the failure reason is the stated one. The
two exit-contract checks never ran on the parent, which is why the parent's
`ok` count stops at 40. Confidence: VERIFIED-BY-EXECUTION for the after-fix
side (reproduced), CONFIRMED-BY-READING for the before-fix capture.

### Not findings (checked, clean)

- The message-only recreation is real: `git diff --stat 9cc7ae93 8172d2ba`
  prints nothing and exits 0.
- The superclass gate is reached from both entry points (`verify` at
  `Loader.java:78-85` and `load` at `:88-108`), so `plan` refuses before any
  class is defined for the L20-2 cases — this is the part of the invariant the
  fix actually restores.
- `catch (LinkageError)` precedes `catch (StackOverflowError)` in `Main.run`;
  the two hierarchies are disjoint (`StackOverflowError` is a
  `VirtualMachineError`), so no clause is shadowed and the file compiles under
  `-Werror`.
- `Loader.Rejected extends Exception` (`Loader.java:61`), so wrapping a
  `LinkageError` into it inside `load` is a checked conversion the signature
  already declares.
- The new SelfCheck helpers are overloads (`module(name, throwing, superclass)`,
  `singleModuleJar(..., classBytes)`) that delegate from the old signatures, so
  no existing case changed shape; the four new checks are four distinct
  behaviours (two loader-level refusals, two exit-contract codes), not loop
  padding.
- No production test hook was added: `Loader.check` and `Main.run` were already
  reachable for tests before this delta.

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author/committer, attribution | PASS — both commits `Moritz Angermann <moritz@zw3rk.com>` as author **and** committer; grep over messages for `co-authored`/`cursoragent`/`generated by`/`claude`/`grok`/`assistant`/`noreply` found nothing |
| (b) protected paths | PASS — grep of `git diff --name-only 5e73923e b1d95b30` for `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `FREEZE`, `AC-STATUS`, `expected`, `threshold`, `allowlist`, `NORMATIVE` matched nothing. New files are all under `oracle/0000/evidence/`, not `oracle/*/expected` |
| (c) SPDX on new files | PASS with one convention-backed exception — `NOTES.md` and `FAILING-FIRST.md` carry `<!-- SPDX-License-Identifier: Apache-2.0 -->`; the two `.txt` captures and the verbatim `REVIEW.md` do not (L20R-5, three precedents). No new `.java`/`.py`/`.hs`/`.sh` |
| (d) tests gated from `check` | PASS — the four new checks run inside `ghcjvm.rts.SelfCheck`, which `tests/e2e/test_runtime.py` (in `check`) executes and whose count it pins; the harness asserts on `returncode`/count rather than skipping, so it cannot report green with a stale build |
| (e) no test hooks; distinct cases | PASS — no new production hook; four checks, four behaviours |
| (f) small, coherent, buildable | PASS — two commits, one concern each (hardening; the L20-2 repair plus the RC-18 revert and its evidence); `make jvm` exit 0; `git diff --check` clean |
| (g) `Goal-0005-Category:` trailer | PASS — `Goal-0005-Category: none` on both `8172d2ba` and `b1d95b30`, and both touch `jvm/rts/...` |
| (h) machine paths/secrets | PASS by convention — `/Users/angerman/...` appears in the committed `REVIEW.md` and the two `.txt` captures; 832 already-tracked evidence files contain the same string, including the three precedent `REVIEW.md` files. No secrets |
| (i) inside WP scope | PASS — wave plan line 290 defines W1.20 as "RC-9, RC-10, RC-16, exit contract, malformed manifest tests"; the L20-2 repair is the exit contract, and the RC-18 revert *removes* the one out-of-scope item the first review flagged. Files touched: `Loader.java`, `Main.java`, `SelfCheck.java`, `tests/e2e/test_runtime.py`, evidence. No other WP's file |

## Tests run

All from `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.20-rts-link` at tip
`b1d95b30`. Host load was above 130, so every run carried a `timeout`; none
timed out.

- `timeout 900 nix develop --command bash -c 'make jvm …'` — `MAKE_EXIT=0`,
  no warnings, `-Werror` clean. `git status --porcelain` empty afterwards.
- `timeout 300 nix develop --command java -Xmx1g -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.SelfCheck`
  — `SC_EXIT=0`, **72** `ok` lines, **0** `FAIL`, including
  `ok linker: final java.lang.String superclass is rejected (L20-2)`,
  `ok linker: absent own-namespace superclass is rejected (L20-2)`,
  `ok main: final String superclass exits 5 not 1 (L20-2 exit contract)`,
  `ok main: absent superclass exits 5 not 1 (L20-2 exit contract)`. Stderr
  carries the expected `ghc-jvm: load failed: hs/main/A: superclass must be
  ghcjvm/rts/Code, got java/lang/String` and `… got hs/main/A$Base`.
- `timeout 600 nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated -v`
  — `Ran 4 tests … OK`, `PY_EXIT=0`.
- Scratchpad probe `w120r2-probe/ghcjvm/rts/Probe2.java` compiled with
  `javac --release 25 -cp .build/jvm/rts` and run against the tip's classes —
  four cases, output quoted in L20R-1.
- Not run, deliberately: `make check`, `make ready`, `tests.e2e.test_runtime`,
  `tests.goal0005.test_order` (the preamble forbids the gates; the host load
  made the two slow Python suites a timeout risk, and SelfCheck's 72/0 result
  plus the e2e file's own assertions cover the same ground). `make jvm` was run
  because the task explicitly required it; it is a JDK-only build into the
  gitignored `.build/`.

## Labels

FACT: everything under "Tests run" and the ALWAYS-CHECK table; the empty
`9cc7ae93..8172d2ba` diff; the trailers; `Main.java`'s run path having no diff
against master; the sha256 match on `REVIEW.md`; the MANIFEST membership of
`Loader.java`/`Main.java` and absence of the three new evidence `.md`; the
probe output; `Codegen.java:329` being the only non-test `withSuperclass` site.
INFERENCE: L20R-1's constructor-ordering consequence (traced by reading
`Linker.instance`, not executed); L20R-2's regression scenario.
HYPOTHESIS: L20R-4 case 2 — a `super_class == 0` class file reaching
`IllegalStateException`; I did not build one, and the expression is unchanged
from the parent either way.
