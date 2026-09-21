# Independent review — W1.10 second attempt (`agent/grok/w1.10-state-ref-r2`, tip `7f5007ec`)

Base `8de228fd` (master). Worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.10-state-ref-r2`, clean, HEAD = `7f5007ec135bd2f837aee2df5bb5961aad635de4` (FACT, verified). The review ran from a `git archive 7f5007ec` export in the session scratch directory; no repository tree was modified.

---

## VERDICT

**DO-NOT-INTEGRATE.**

One blocking reason, verified by execution:

- **X10R-1 (CRITICAL).** `make primops-check` — a leaf of `check` — **fails at this tip**. `scripts/check_primops.py` refuses (`expected 240 implemented specs, found 247`) and `tests/primops` reports 2 failures of 10. The same gate passes on master. Underneath the count pin sit two further refusals that the count pin currently hides: the three `mask*` Spec rows **disagree with the generated primop table** (`table=(1, 1) Primops.java=(2, 2)`), and `primops/generated/table.jsonl` was never regenerated, so all seven new names carry `implemented flag false in table`.

X10R-1 is not a cosmetic pin bump. The W0.5 mapping gate **is** the table cross-check the verdict for `7cd49207` asked for ("a hand-typed Spec row that disagrees with the table must be impossible"), and the three mask rows fail it. The branch did not reconcile them; it added a *new* test (`CompilerAbiCheck.exceptionFamilyMatchesTable`) that hard-codes the very numbers it claims to verify (X10R-2), so the disagreement is invisible to the branch's own evidence.

A second finding must be resolved with it, because it decides *how* X10R-1 is fixed: **X10R-2 (HIGH)** — the advertised TABLE cross-check does not read the table's shape at all.

Everything the r2 task listed as a MUST-fix other than these is genuinely fixed, and much of it is strong work. The mask arity is right at the STG level, the Abi constants are right against the pinned GHC source, the corpus is ordered first and observing, the transcripts are honest, and — for the first time in this work package — there is real, gated, executed JVM evidence. See "What holds" below; a third attempt should keep all of it.

### Follow-ups that need not precede integration (but must be recorded)

| ID | What |
|---|---|
| X10R-3 | Remove the `Admission(program, supportedOverride)` test-injection seam from the production class |
| X10R-4 | State plainly that the native and JVM sides run **different sources** sharing one expected value |
| X10R-5 | Handler-runs-masked divergence (GHC `Exception.cmm`) — W1.6's, but unstated here |
| X10R-6 | `catch#` around a `BLOCK`-capable call (W0.7 `ResumePoint`) — neither refused nor stated |
| X10R-7 | D6 `requireMethodCode` call sites pass constants; only `requireMethodCount` is a live check |
| X10R-8..13 | Low-severity items below |

---

## What holds (verified, keep it in r3)

All labelled FACT / VERIFIED-BY-EXECUTION.

1. **The eight expected files reproduce byte-for-byte from the pinned oracle GHC.** I re-ran `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc --make <level> -outputdir out -o prog Main.hs` on all four sources at `-O0` and `-O1` in a scratch tree and ran each binary with argv `0`:

   | case | level | build rc | run rc | output | expected | |
   |---|---|---|---|---|---|---|
   | CatchEvaluate | -O0 / -O1 | 0 / 0 | 0 / 0 | `1` | `1` | SAME |
   | CatchThrowIO | -O0 / -O1 | 0 / 0 | 0 / 0 | `1` | `1` | SAME |
   | CatchNested | -O0 / -O1 | 0 / 0 | 0 / 0 | `2` | `2` | SAME |
   | CatchMask | -O0 / -O1 | 0 / 0 | 0 / 0 | `210` | `210` | SAME |

2. **C6D-2 is fixed.** Transcripts now carry the real oracle argv and the real run exit code. `conformance/exception/CatchMask/transcripts/CatchMask-O1.json` records `"command": ["/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc", "--make", "-O1", "-outputdir", "out", "-o", "prog", "Main.hs"]`, `"exit_code": 0`, `"ghc"` equal to `binary_path` in `artifacts/native-ghc/manifest.json`, and `"oracle_manifest_sha256": "7a5ff5a61ab6d5123c4a0e8bfcc3511b61695e9fdd311eef54c918ee2c2c3043"` — which I recomputed from `artifacts/native-ghc/manifest.json` and it matches. The per-file `sha256` matches the frozen bytes (`4355a46b…` is `sha256("1\n")`). `write_transcript` now *refuses* the old fabricated literal, with a control test.

3. **The corpus observes what it claims, and the observation is in stdout.**
   - `CatchEvaluate/Main.hs`: `catch (evaluate (error "w1.10-evaluate-boom" :: Int) >> pure (0 :: Int)) (\(_ :: SomeException) -> pure (1 :: Int))` — prints `1`, so the handler *was* taken on a pure `error` under `evaluate`. (The first attempt's `CatchPure` never took the handler; fixed.)
   - `CatchThrowIO/Main.hs`: same shape with `throwIO (ErrorCall "w1.10-throwIO")` — prints `1`.
   - `CatchNested/Main.hs`: inner handler does `throwIO e`, outer recovers — prints `2`, so the rethrow really reached the outer handler (a non-rethrowing inner handler would print `1`).
   - `CatchMask/Main.hs`: `a <- maskInt <$> getMaskingState; b <- mask_ …; c <- uninterruptibleMask_ …; d <- …; print (a * 1000 + b * 100 + c * 10 + d)` — prints `210`, i.e. unmasked / interruptible(2) / uninterruptible(1) / unmasked. The masking state is *in the output*, and the fingerprint is sensitive to a wrong encoding in any of the four positions. Every `TEST.toml` declares `opt_levels = ["-O0", "-O1"]`; no silent `-O1` gap.

4. **Census: four distinct shapes.** `--census --features exception` prints `total_cases=4 total_shapes=4`. `conformance_lib.structural_shape` hashes the literal-stripped, module-normalised, integer-normalised *non-`Main.hs`* source, so the count is over the four JVM entry modules, which are distinct by inspection (`raise#` vs `raiseIO#` vs nested `catch#` vs `mask*`/`getMaskingState#`). It is a normalised-source hash, not a semantic shape — but it is W0.6's established TI-4 census and here the four are genuinely different programs.

5. **Corpus commit precedes the lowering commits**, in the required order `5904a14e → c3f6ad4d → 20efaae3 → 7f5007ec` (FACT, `git log`).

6. **The Abi masking constants are now correct against the pinned GHC source.** `.cache/ghc-native/src/rts/Exception.cmm` `stg_getMaskingStatezh`: "returns: 0 == unmasked, 1 == masked, non-interruptible, 2 == masked, interruptible"; `.cache/ghc-native/src/libraries/ghc-internal/src/GHC/Internal/IO.hs` `getMaskingState`: `0# -> Unmasked; 1# -> MaskedUninterruptible; _ -> MaskedInterruptible`. `Abi.MASKED_UNINTERRUPTIBLE = 1`, `Abi.MASKED_INTERRUPTIBLE = 2` (X10-4 closed). `AsyncHarness` now aliases `Abi` rather than duplicating literals. I grepped every reader of `Fiber.mask` in `jvm/rts/src`: `AsyncHarness.maskAllows`, `Dispatcher.pollAsync`, `CatchFrame.unwind`, `MaskFrame.run/unwind` — **no production comparison assumes the old encoding**; `maskAllows` uses the symbolic names throughout. `Codegen.emitMask` maps `maskAsyncExceptions# → MASKED_INTERRUPTIBLE`, `maskUninterruptible# → MASKED_UNINTERRUPTIBLE`, `unmaskAsyncExceptions# → UNMASKED`, which matches the `TSO_BLOCKEX`/`TSO_INTERRUPTIBLE` arithmetic in `stg_getMaskingStatezh`. `CatchMask` is the case that proves it end to end.

7. **DIFFERENTIAL EVIDENCE EXISTS AND IS GATED — and it runs green.** I built the tip's RTS and compiler with host javac into a scratch `BUILD_ROOT` (`make jvm-fast`), copied the main tree's `.build/frontend` in read-only, and ran the runner's new mode:

   ```
   exception/CatchEvaluate -O0: same (1)      exception/CatchEvaluate -O1: same (1)
   exception/CatchMask     -O0: same (210)    exception/CatchMask     -O1: same (210)
   exception/CatchNested   -O0: same (2)      exception/CatchNested   -O1: same (2)
   exception/CatchThrowIO  -O0: same (1)      exception/CatchThrowIO  -O1: same (1)
   ```

   Eight of eight. The programs compiled through frontend → jstg2 → the tip's compiler → link check, and ran under `jvm_sandbox`. `catch#`, `raise#`, `raiseIO#`, `maskAsyncExceptions#`, `maskUninterruptible#` and `getMaskingState#` therefore have executed JVM evidence for the first time. Goal 0007's debt is **substantially paid** — with the qualification in X10R-4.

8. **The gate really runs it, and it cannot skip silently.** `Makefile:123-130`:

   ```make
   conformance-check: ## Conformance harness + exception validate/census/native/JVM (W1.10-r2)
   	@$(PYTHON) -m unittest discover -s tests/conformance -v
   	@$(PYTHON) scripts/run_conformance.py --validate --features exception --no-adapters
   	@$(PYTHON) scripts/run_conformance.py --census --features exception --no-adapters
   	@$(PYTHON) scripts/run_conformance.py --check-native --features exception --no-adapters --jobs 2
   	@test -f "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar" -a -f "$(BUILD_ROOT)/jvm/ghc-jvm-rts.jar" -a -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend" || \
   	  (echo "conformance-check: missing frontend/jars under BUILD_ROOT=$(BUILD_ROOT); run make frontend jvm" >&2; exit 1)
   	@$(PYTHON) scripts/run_conformance.py --check-jvm --features exception --no-adapters --jobs 1
   ```

   `conformance-check` is in `CHECKS` and in the literal `check` prerequisite list. The missing-build-product case **exits 1**, it does not skip green (ALWAYS-CHECK (d) satisfied). `cmd_check_jvm` refuses an empty selection, refuses any case without `jvm_entry` (it does not skip it), raises on a build or run failure and counts it as a failure, and compares to a missing expected file as `DIFFERENT` — **there is no fall-back to native and no silent skip**. It never writes expected files; `--capture` is a separate, mutually exclusive mode. It reuses `procgroup` (via `ghc_jvm.build`) and `jvm_sandbox` (via `ghc_jvm.launch`) with `timeout=case.timeout_s`, `cpu_seconds=4 * case.timeout_s` and a `readable` allowlist.

9. **Real `mask_`-shaped STG is admitted.** `CompilerAbiCheck` feeds `maskAsyncExceptions# [act, s]` (with `s` carrying empty reps, the frontend's void `State#`) through `Admission` and it is admitted — `ok admit: maskAsyncExceptions# GHC shape`. The first attempt refused exactly this. X10-1's *symptom* is closed.

10. **A8T-2 is now behavioural.** `a8t2ForeignDoesNotCallPrimopsSpec` constructs a `foreign` `OpE` with `ffi` injected as supported and asserts no `unsupported primop` throw. `Primops.spec` throws `IllegalArgumentException("unsupported primop " + name)`, and on the unfixed parent the call sat *after* the switch for every `Op` kind, so the test genuinely fails there (CONFIRMED-BY-READING). A source-structure grep is retained only as a secondary check.

11. **Metadata and scope are clean on the protected-path axis.** No `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, threshold, allowlist or NORMATIVE_DOCS touch. Author and committer are exactly `Moritz Angermann <moritz@zw3rk.com>` on all four commits, with no tool attribution.

12. **X10-3 handled exactly as the governor directed.** The branch did **not** re-pin `tests/foundation/test_normative_documents_frozen.py` and did not edit `docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md`; it recorded the request in `oracle/0000/evidence/2026-09-23-w1.10-r2/FREEZE-NOTES.md`: *"This WP does **not** re-pin … If the freeze document is amended on integrate, the governor updates that pin under A8-7."* Correct. **Integration obligation:** that document is now stale — line 48 still says `Primops.SPEC_ABI = "ghc-jvm-spec-w0.8"` and lines 24/133 still say "240 word-lane rows", while `Primops.java` says `ghc-jvm-spec-w1.10` and 247 rows. The governor must amend it and re-pin `316386546d2dd72d` in the integration commit.

13. **X10-2 closed.** `20efaae3` (touches `jvm/rts`) and `7f5007ec` (touches `jvm/compiler`) each carry `Goal-0005-Category: none`. `5904a14e` (Makefile, `scripts/run_conformance.py`, `scripts/conformance_lib.py`, `tests/conformance/`) and `c3f6ad4d` (`conformance/exception/`) touch no path in `test_order.LOWERING`, so no trailer is required for them. `tests/goal0005/test_order.py` runs **7/7 OK** at the tip.

14. **Ownership of the runner change is recorded.** `coord/REVIEW-QUEUE.md:304` (the READY line) and the r2 task manifest `coord/tasks/W1.10-state-ref-r2.md` both authorise it: *"Add JVM execution mode to `scripts/run_conformance.py` (coordinate with W0.6 owner, or land as first r2 commit with W0.6 awareness)"*, and it **is** the first r2 commit. C6D-2 was an open W0.6 must-precede-first-use item and this commit discharges it.

---

## Findings

### X10R-1 — CRITICAL — `make primops-check` fails at the tip; three `mask*` Spec rows contradict the generated table

**Confidence: VERIFIED-BY-EXECUTION.**

`primops/implemented-names.txt` and `primops/implemented-specs.tsv` at `7f5007ec` gained seven rows (240 + 7 = 247):

```tsv
catch#	3	2
getMaskingState#	1	2
maskAsyncExceptions#	2	2
maskUninterruptible#	2	2
raise#	1	1
raiseIO#	2	2
unmaskAsyncExceptions#	2	2
```

`scripts/check_primops.py:56-57` pins the count:

```python
    if len(out) != 240:
        die(f"expected 240 implemented specs, found {len(out)}")
```

Run in the worktree under `nix develop`:

```
$ python -m unittest discover -s tests/primops        → Ran 10 tests … FAILED (failures=2)
    FAIL: test_module_gate            AssertionError: check_primops: expected 240 implemented specs, found 247
    FAIL: test_tmpdir_sibling_prefix_is_not_inside_tree   AssertionError: 1 != 0
$ python scripts/check_primops.py                     → check_primops: expected 240 implemented specs, found 247   (rc 1)
```

The same command on master returns `check_primops: 240 implemented names map exactly (arity/results match Primops.java)` (rc 0), so this is caused by the branch (failing-first established on the parent).

The count pin is not the whole defect; it *hides* the rest. In a scratch export I bumped the three `240` pins (`scripts/check_primops.py:56`, `scripts/generate_primops.py:891`, `:1222`) and re-ran `--mapping-only`:

```
check_primops: arity/mapping mismatches:
  catch#: implemented flag false in table
  getMaskingState#: implemented flag false in table
  maskAsyncExceptions#: table=(1, 1) Primops.java=(2, 2) sig=(State# RealWorld -> (# State# RealWorld, a_reppoly #)) -> (State# RealWorld -> (# State# RealWorld, a_reppoly #))
  maskAsyncExceptions#: implemented flag false in table
  maskUninterruptible#: table=(1, 1) Primops.java=(2, 2) sig=…
  maskUninterruptible#: implemented flag false in table
  raise#: implemented flag false in table
  raiseIO#: implemented flag false in table
  unmaskAsyncExceptions#: table=(1, 1) Primops.java=(2, 2) sig=…
  unmaskAsyncExceptions#: implemented flag false in table
```

Two distinct problems:

(a) `primops/generated/table.jsonl` still carries `"implemented":false` for all seven names. It is a generated, committed artifact and was not regenerated.

(b) `check_primops.check_mapping` (`scripts/check_primops.py:85`) compares `got = (len(row["operand_reps"]), len(row["result_reps"]))` from the table against the tsv. For the three `mask*` rows the table says `(1, 1)` — GHC's *declared, curried* type `(State# RealWorld -> (# State# RealWorld, a #)) -> (State# RealWorld -> (# State# RealWorld, a #))` — while `Primops.java` correctly uses the **STG-saturated** shape `(2, 2)`. By contrast `catch#` `(3, 2)`, `raise#` `(1, 1)`, `raiseIO#` `(2, 2)` and `getMaskingState#` `(1, 2)` agree with the table directly.

**Failure scenario.** `make check` (and `make ready`) fail at `primops-check` today. Once the count pins are bumped without more, they still fail at the mapping gate. This is the exact invariant the `7cd49207` verdict demanded be made impossible to violate, and it is violated — in the opposite direction from the first attempt: the Spec is now right for STG and the *table mapping rule* has no room for it.

**Suggested fix.** Decide the saturation rule explicitly and encode it once, in `scripts/check_primops.py` (W0.5's file — coordinate ownership), e.g. a declared per-name "STG saturation" delta with a comment citing `primops.txt.pp` and the GHC STG dump, so that `Primops.java`'s `(2, 2)` is *derived* from the table row plus the rule rather than typed twice. Then: regenerate `table.jsonl` so `implemented` is true for the seven names, bump all three `240` pins to 247, and add a control test that a hand-edited `implemented-specs.tsv` row disagreeing with `table + rule` makes `check_primops.py` exit non-zero. `make primops-check` must be in the branch's own module-gate set before the next READY.

**Process note.** The READY line (`coord/REVIEW-QUEUE.md:304`) reports `module gate: compiler-test OK; goal0005 test_order OK; conformance-check OK (exception validate+census+check-native+check-jvm 8/8)`. Each of those is true (I reproduced them). `primops-check` was simply never run, though the branch edited two W0.5-owned files that the gate consumes.

---

### X10R-2 — HIGH — the advertised "TABLE cross-check" never reads the table's shape

**Confidence: VERIFIED-BY-EXECUTION.**

`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java:443-466`:

```java
      Map<String, int[]> expect = new HashMap<>();
      // Saturated STG shapes (State# void counted): from TABLE type_sig + GHC dump.
      expect.put("catch#", new int[] {3, 2});
      …
      expect.put("maskAsyncExceptions#", new int[] {2, 2});
      …
      for (String line : Files.readAllLines(table, StandardCharsets.UTF_8)) {
        …
          if (line.contains("\"name\":\"" + name + "\"")) {
            seen.add(name);
            Primops.Spec s = Primops.spec(name);
            int[] want = expect.get(name);
            check("table×Spec: " + name + " arity", s.arity() == want[0], …);
```

The table file is opened only to confirm that the *name* occurs in it. Every asserted number is a hard-coded literal in the test. So the test compares one hand-typed source against another hand-typed source.

**Proof.** In a scratch copy I rewrote the `maskAsyncExceptions#` row in `primops/generated/table.jsonl` to `"operand_reps":["Int#","Int#","Int#","Int#","Int#"],"result_reps":["Int#",…×7]` and re-ran `CompilerAbiCheck` with the same class files:

```
ok table×Spec: maskAsyncExceptions# arity
ok table×Spec: maskAsyncExceptions# results
ok table×Spec: all exception names present in TABLE
```

All green against a table row that now claims five operands and seven results.

The converse mutation (Spec row back to `new Spec(1, 1, …)`, rebuilt) *is* caught — but by the hand-typed `check("spec: maskAsyncExceptions# arity 2", …)` assertions and by the inventory digest, not by anything derived from the table:

```
FAIL spec: inventory digest: got 8f11b70147a5d080df1e63eadae1d438e91c0dd714458ba17fd2f465924809cd
FAIL spec: maskAsyncExceptions# arity 2: arity 1
FAIL spec: maskAsyncExceptions# results 2: results 1
```

The claims made for this test are therefore not accurate. `FREEZE-NOTES.md`: *"Cross-check: `CompilerAbiCheck.exceptionFamilyMatchesTable` fails if Spec drifts from the saturated STG shape derived from `primops/generated/table.jsonl`."* Commit `7f5007ec`: *"Register exception-family Spec from TABLE-saturated STG shapes … TABLE cross-check"*. Nothing is derived from the table. INV-TEST-002 asks that facts and claims be labelled distinctly; this is a claim stated as a fact.

**Fix.** Fold this into X10R-1: derive the expected `(arity, results)` from `len(operand_reps)` / `len(result_reps)` plus the explicit saturation rule, and keep the control mutation as a test.

---

### X10R-3 — MEDIUM — test-injection seam added to the production class `Admission`

**Confidence: CONFIRMED-BY-READING.** `jvm/compiler/src/ghcjvm/compiler/Admission.java:64-83`:

```java
  /**
   * Optional test/injection override of {@link Features#SUPPORTED}. Null means
   * use the production set. Used for behavioural A8T-2 without a production hook.
   */
  private final Set<String> supportedOverride;
  …
  /** Package-visible for compiler tests that inject a temporary feature set. */
  Admission(Map<String, Doc> program, Set<String> supportedOverride) {
```

The pre-review of `1a9ace57` rejected `Features.testSupportedOverride` as a production hook and it was removed. This is the same intent in a milder form: a field and constructor in a production class that exist only so `CompilerAbiCheck` can inject `Set.of("ffi")`. It is better than the static mutable version (no global state, no ordering hazard) but it is still a test seam in production code, which wave-plan §4 evidence rule (4) and ALWAYS-CHECK (e) forbid.

**Fix.** Make `Features` the injection point with a proper constructor-injected policy object used by production too, or drive A8T-2 through a JSTG document that declares `ffi` in `requires` so `needFeature` takes the production path. Either removes the seam without losing the behavioural test.

---

### X10R-4 — MEDIUM — the "differential" compares two different programs that share one expected value

**Confidence: VERIFIED-BY-EXECUTION (the mechanism), CONFIRMED-BY-READING (the consequence).**

Each case has two sources. The oracle compiles `Main.hs` (real `Control.Exception`); the JVM compiles everything *except* `Main.hs` (`conformance_lib.Case.jvm_hs_sources`) and runs the `jvm_entry` `Int#` function. `conformance/exception/CatchEvaluate/CatchEvaluate.hs`:

```haskell
boom :: State# RealWorld -> (# State# RealWorld, Int #)
boom s = raise# (I# 0#)

handler :: b -> State# RealWorld -> (# State# RealWorld, Int #)
handler _ s = (# s, I# 1# #)

entry :: Int# -> Int#
entry _ = case runRW# (\s -> catch# boom handler s) of
  (# _, I# r #) -> r
```

versus `Main.hs`'s `catch (evaluate (error …)) (\(_ :: SomeException) -> pure 1)`. Both yield `1`, and `cmd_check_jvm` compares the JVM stdout to `expected/CatchEvaluate-O0.out`, the file the *native* program produced.

This is a reasonable and honest bridge while there is no `base` on the JVM (real `Control.Exception` needs W3.2/W3.4a), and the JVM programs do exercise the right primops. But it is **not** a native-GHC differential of the same source: the agreement is arranged by choosing the JVM entry's return value to equal the native program's printed value. A semantic change on either side alone would not be caught by the other. The branch never says this; `FREEZE-NOTES.md`, the commit messages and the READY line all present it as differential evidence.

**Fix.** One paragraph in the evidence directory naming the limitation, and a `TEST.toml` comment on `jvm_entry`. When Goal 0024's sign-off claims Goal 0007's debt paid, the claim must carry this qualification.

---

### X10R-5 — MEDIUM — the handler does not run masked, and the branch does not say so

**Confidence: CONFIRMED-BY-READING.** `jvm/rts/src/ghcjvm/rts/CatchFrame.java:36-45` (untouched by this branch):

```java
  public int unwind(Fiber f) {
    f.popR();
    Info handler = (Info) f.popR();
    f.mask = (int) f.popW();
```

GHC restores nothing of the sort. `.cache/ghc-native/src/rts/Exception.cmm`, in `stg_raisezh`:

```
      /* Ensure that async exceptions are masked when running the handler.
       …
      if ((flags & (TSO_BLOCKEX | TSO_INTERRUPTIBLE)) != TSO_BLOCKEX) {
        StgTSO_flags(CurrentTSO) = %lobits32(flags | TSO_BLOCKEX | TSO_INTERRUPTIBLE);
```

So a handler entered from an unmasked `catch` runs at `MaskedInterruptible` (2) in GHC and at `Unmasked` (0) here.

`Fiber.mask` semantics belong to W1.6 (wave plan: *"W1.6 throwTo, masks, async unwind … handler runs masked CC-9/RC-8"*), so not implementing it here is correct. **Not stating it is not.** I grepped `oracle/0000/evidence/2026-09-23-w1.10-r2/` and `Codegen.java` for any note about the handler's masking state: nothing. Meanwhile this WP just took ownership of the masking encoding and shipped a case that prints `getMaskingState`, which is exactly where a reader would expect the divergence to be recorded.

**Fix.** Record it in `FREEZE-NOTES.md` naming W1.6 as owner, and add the corpus case now (a `catch#` whose handler prints `getMaskingState#`) as a **known-divergent** case held out of the gate until W1.6 lands, or as a W1.6 deliverable in the coordination note.

---

### X10R-6 — MEDIUM — `catch#` around a `BLOCK`-capable call: neither refused nor stated

**Confidence: CONFIRMED-BY-READING (the absence).** The `7cd49207` review asked that a `catch` around a `BLOCK`-capable call still be refused loudly, with the W0.7 `ResumePoint` interplay stated. `Codegen.emitCatch` pushes the `CatchFrame` and tail-enters `io` via `enterNullary`; there is no refusal, no `ResumePoint` reasoning, and no mention of `BLOCK` or `ResumePoint` anywhere in the branch's evidence or commit messages.

Architecturally the explicit stack should survive a block/resume (INV-STACK-002), and nothing in the corpus blocks, so I have **no evidence of a defect** — this is an unstated gap, not a proven bug. But W1.11..W1.19 will build on this emission path and need to know whether a blocking call under `catch#` is supported, refused, or untested.

**Fix.** State the status in the evidence directory, and add a negative admission case if the answer is "refused".

---

### X10R-7 — MEDIUM/LOW — D6: only `requireMethodCount` is a live check; the code-length check can never fire

**Confidence: CONFIRMED-BY-READING.** `Codegen.java` calls `ClassLimits.requireMethodCode` at four sites, each with a compile-time constant: `64` (control-effect rows), `192` (`emitMask`), `256` (`emitCatch`), and `32 + argSlots.length * 8 + resultSlots.length * 8` (ordinary rows). None can reach `METHOD_CODE_MAX = 65535`. `requirePool` runs *after* `ClassFile.build`, reading the `u2` at offset 8, so it compares a value that cannot exceed 65535 against 65535 — the unsatisfiable comparison the previous review named. Only `requireMethodCount(ownerPretty, blocks.size() + 3)` is a genuine pre-check.

`D6-STATUS.md` is honest about the pool and explicitly refuses to claim a fake gate — good. But it says "**Done:** `ClassLimits.requireMethodCode` and `requireMethodCount` refuse … when called with an oversize estimate. Method-count is wired on the `Codegen` emission path", which leaves a reader to infer, rather than read, that the code-length check is not wired to any real estimate. `CompilerAbiCheck.sizeLimitPreCheck` tests `ClassLimits` directly with a large integer; there is no oversized synthetic module.

**Fix.** Either add the sentence "`requireMethodCode` is called only with constant estimates today; no real code-length estimate exists yet" to `D6-STATUS.md`, or implement the estimate and add the oversized-synthetic-module refusal with the owning binding named.

---

### X10R-8 — LOW — `CompilerAbiCheck` aborts on Spec drift instead of reporting and continuing

**Confidence: VERIFIED-BY-EXECUTION.** With `maskAsyncExceptions#` mutated to arity 1:

```
Exception in thread "main" java.lang.IndexOutOfBoundsException: Index: 1 Size: 1
	at ghcjvm.compiler.CompilerAbiCheck.exceptionFamilySpecs(CompilerAbiCheck.java:387)
```

`mask.argReps().get(1)` / `mask.resultIsRef(1)` are read without a size guard. The gate still exits non-zero, so nothing passes wrongly, but the run stops before `exceptionFamilyMatchesTable` and `sizeLimitPreCheck`, hiding the rest of the damage from the operator.

**Fix.** Guard the index reads, or wrap each family check in a try/catch that records a failure.

---

### X10R-9 — LOW — dead `BUILD_ROOT` line in `jvm_capture_bytes`

**Confidence: CONFIRMED-BY-READING.** `scripts/run_conformance.py`:

```python
        # Ensure ghc_jvm sees this worktree's BUILD_ROOT.
        os.environ.setdefault("BUILD_ROOT", str(ROOT / ".build"))
        rc = ghc_jvm.build(ns)
```

`ghc_jvm.FRONTEND`, `COMPILER_JAR` and `RTS_JAR` are module-level constants bound from `_build_root()` at import time, and `import ghc_jvm` happens at the top of `run_conformance.py`. The assignment cannot affect them. It is also redundant: `Makefile:9` has `export BUILD_ROOT`. Harmless today, misleading tomorrow — a reader will believe `--check-jvm` self-configures `BUILD_ROOT` when it does not.

**Fix.** Delete the line, or resolve the tool paths through `ghc_jvm._build_root()` at call time.

---

### X10R-10 — LOW — mask primops emit a `catch#` fault message

**Confidence: CONFIRMED-BY-READING.** `Codegen.enterNullary` is shared by `emitCatch` and `emitMask` but hard-codes `"catch# io is not a function value"` and `"catch# io PAP is not saturated"`. A malformed `maskUninterruptible#` action faults with a diagnostic naming `catch#`.

**Fix.** Pass the primop name into `enterNullary`.

---

### X10R-11 — LOW — three files outside the task allowlist

**Confidence: CONFIRMED-BY-READING.** `coord/tasks/W1.10-state-ref-r2.md` allows `jvm/compiler/**`, `scripts/run_conformance.py`, `conformance/exception/**`, `tests/conformance/**`, the `Makefile` `conformance-check` leaf, `jvm/rts` for `MASKED_*` only, and evidence under `oracle/0000/evidence/2026-09-23-w1.10-*/`. The branch also changed:

- `scripts/conformance_lib.py` (the `jvm_entry` field and `jvm_hs_sources`) — W0.6's file; defensible as part of the JVM mode, but not listed;
- `primops/implemented-names.txt` and `primops/implemented-specs.tsv` — W0.5's files, and the direct cause of X10R-1.

The `jvm/rts` diff *is* minimal and `MASKED_*`-only, as required. No denylist path was touched.

**Fix.** Name the extra files in the r3 manifest, and run `make primops-check` as part of the module gate whenever `primops/` is touched.

---

### X10R-12 — LOW — stale assertion label after the constant swap

**Confidence: CONFIRMED-BY-READING.** `jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java:735-741` sets `f.mask = AsyncHarness.MASKED_UNINTERRUPTIBLE` (now 1) and labels the check `"defer-mask: mask=2 does not raise deferred"`. `SelfCheck.java:702` and `:712` set `caught.mask = 1` / `masked.mask = 1` as bare literals, which silently changed meaning from interruptible to uninterruptible. The behaviour under test (frame restores the saved word) is unaffected, but the labels now lie.

**Fix.** Update the label; replace the bare `1`s with the symbolic constants.

---

### X10R-13 — LOW — the READY line's gate list is incomplete

**Confidence: VERIFIED-BY-EXECUTION.** `coord/REVIEW-QUEUE.md:304` lists `compiler-test`, `test_order` and `conformance-check`. All three pass (I reproduced each). `primops-check` is absent and fails (X10R-1). A module gate list should cover every gate the branch's own diff can break.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | Author **and** committer `Moritz Angermann <moritz@zw3rk.com>` on all four commits; no `Co-authored-by` / `cursoragent` / "generated by" / tool attribution in any message | **PASS** |
| (b) | No `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists or NORMATIVE_DOCS touched | **PASS** (the 0024 freeze pin was deliberately left to the governor and the request recorded — X10-3 satisfied) |
| (c) | SPDX on every new tracked source: `ClassLimits.java`, all eight `.hs`, four `TEST.toml`, `D6-STATUS.md`, `FREEZE-NOTES.md` (`<!-- SPDX-License-Identifier: Apache-2.0 -->`). `expected/*.out` and `transcripts/*.json` carry none, matching the existing `conformance/harness` convention | **PASS** |
| (d) | Every new test module/class reachable from `check`; no silent skip | **PASS** — `conformance-check` and `compiler-test` are both in the literal `check` list; the missing-build-product branch of `conformance-check` exits 1 |
| (e) | No test hooks in production classes | **FAIL** — X10R-3 (`Admission(program, supportedOverride)`) |
| (f) | Small, coherent, buildable, one concern each | **FAIL on buildable** — the tip does not pass `make primops-check` (X10R-1). The four commits are otherwise well separated and in the required order |
| (g) | `Goal-0005-Category:` trailer on every `jvm/rts` / `jvm/compiler` commit | **PASS** — both such commits carry `none`; `test_order` 7/7 |
| (h) | No absolute machine paths or secrets in committed evidence beyond convention | **PASS** — the `/nix/store/…` oracle path in transcripts is the existing, required provenance convention and matches `artifacts/native-ghc/manifest.json` |
| (i) | Stayed inside the file allowlist; did not do another WP's work | **PARTIAL** — X10R-11 (three files outside the manifest) |

Additional: the first-attempt review is committed at `oracle/0000/evidence/2026-09-23-w1.10-independent-review/REVIEW.md` and is **byte-identical** to the scratch original (`diff` clean). It arrived on master in `8de228fd`, not in this branch, which is correct.

---

## Tests and commands I ran

All read-only with respect to every repository tree; builds and mutations went to the session scratch directory.

| Command | Result |
|---|---|
| oracle GHC re-capture, 4 cases × 2 levels, build + run in scratch | **8/8 byte-identical** to the frozen expected files; all build rc 0, run rc 0 |
| `shasum -a 256 artifacts/native-ghc/manifest.json` | `7a5ff5a6…` — matches every transcript's `oracle_manifest_sha256` |
| `make jvm-fast BUILD_ROOT=<scratch>` on the tip export (host javac) | ok (rts, compiler, rts-test) |
| `run_conformance.py --check-jvm --features exception --no-adapters --jobs 1` | **8/8 `same`** (`1`, `1`, `210`, `210`, `2`, `2`, `1`, `1`) |
| `run_conformance.py --validate --features exception --no-adapters` | `validated 4 cases`, rc 0 |
| `run_conformance.py --census --features exception --no-adapters` | `total_cases=4 total_shapes=4`, rc 0 |
| `python -m unittest discover -s tests/conformance -v` (worktree) | **Ran 32 tests — OK** |
| `python -m unittest discover -s tests/goal0005 -p test_order.py -v` (worktree) | **Ran 7 tests — OK** |
| `java … ghcjvm.compiler.CompilerAbiCheck` on the tip | **79 `ok`, 0 failures, exit 0** |
| `python -m unittest discover -s tests/primops` (worktree) | **Ran 10 tests — FAILED (failures=2)** |
| `python scripts/check_primops.py` (worktree) | **rc 1** — `expected 240 implemented specs, found 247` |
| `python scripts/check_primops.py --mapping-only` (main tree, master) | **rc 0** — control: the gate is green on the parent |
| mutation: `table.jsonl` `maskAsyncExceptions#` → 5 operands / 7 results, rerun `CompilerAbiCheck` | all `table×Spec` checks **still green** (proves X10R-2) |
| mutation: `Primops.java` `maskAsyncExceptions#` → `Spec(1, 1, …)`, rebuilt, rerun | fails — 3 FAILs then an uncaught `IndexOutOfBoundsException` (X10R-8) |
| mutation: three `240` pins bumped to 247, `check_primops --mapping-only` | 10 mismatches: 3 mask arity, 7 `implemented flag false` (X10R-1) |

I did not run `make check`, `make ready`, `make check-report`, `make clean`, or any Nix or GHC *build* of the project; the oracle GHC invocations used the already-realised pinned store path on four ~14-line programs, and the Java builds were host `javac` into the scratch directory.

---

## What W1.11..W1.19 may rely on

**May rely on:**

- The `State#` / `VOID` lane contract in `Primops.Spec` and its `argSlots()` / `resultSlots()` elision, and the `Admission` rule that the frontend elides `VOID` from `result_reps` while `Spec` counts it (`op.resultReps().size() == spec.resultSlots()`). This is now exercised by seven real rows and by executed programs.
- The `realWorld#` / zero-width-external admission rule (`External` with empty `reps()` is not a linkable value).
- `Primops.argRepPoly` / `resultRepPoly` as the levity/rep-polymorphic escape hatch, with void-vs-non-void still enforced.
- The `catch#` / `raise#` / `raiseIO#` frame shapes: `CatchFrame` + trampoline + pop-catch, `HsException` never a `Throwable`, unwinding through the explicit stack. Verified by four programs at two levels, including a nested rethrow.
- The `Abi` masking encoding (0 / 1 uninterruptible / 2 interruptible) and `MaskFrame` push/restore.
- `run_conformance.py --check-jvm` plus `jvm_entry` in `TEST.toml` as the pattern for every family corpus — this is the piece each of W1.11..W1.19 needs, and it works. Use `conformance/exception/` as the template.

**May NOT rely on:**

- `primops/implemented-specs.tsv` ↔ `table.jsonl` agreement, or on `make primops-check` being green, until X10R-1 is fixed. Any WP adding primop rows will hit the same wall; the saturation rule must be settled first.
- `CompilerAbiCheck.exceptionFamilyMatchesTable` as a table cross-check (X10R-2).
- The handler's masking state after `catch#` (X10R-5 — W1.6's).
- `catch#` around a blocking call (X10R-6 — untested, unstated).
- Any D6 constant-pool or method-code-length pre-check (X10R-7).

**Recommendation for r3.** The four commits should be kept almost entirely. The work needed is: settle the STG-saturation rule against the generated table and make `make primops-check` green with a real derivation and a control mutation (X10R-1 + X10R-2); remove the `Admission` seam (X10R-3); and add the three short statements (X10R-4, X10R-5, X10R-6). That is a small, well-bounded fifth commit plus one edit to `Primops`/`check_primops`, not another rewrite.

---
---

# W1.10-r3 delta review

Branch `agent/grok/w1.10-state-ref-r3`, tip `c66df5c00ccc7829a4136cab64350283f6bb835f`, base `7f5007ec` (the r2 tip reviewed above). Worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.10-state-ref-r3`, clean (FACT). Reviewed from a `git archive c66df5c0` export; no repository tree modified.

The coordinator described three commits; the range `7f5007ec..c66df5c0` contains **four**. The extra one is `a361b54c`, which adds `oracle/0000/evidence/2026-09-23-w1.10-r2-independent-review/REVIEW.md`. I diffed it against my r2 report: **byte-identical** (FACT). No objection — just noting the count.

## VERDICT (delta)

**INTEGRATE-WITH-FOLLOW-UPS.**

Six of my seven r2 findings are genuinely closed, five of them verified by execution including the control mutations I asked for. The blocking X10R-1 and X10R-2 are fixed properly — with a single named rule, not a patch — and the r2 evidence (`--check-jvm` 8/8, oracle reproduction, `test_order`, `CompilerAbiCheck`) all still holds at the new tip.

One item must precede integration, and it is a re-regression of a named verdict item rather than new damage:

- **X10R3-A (MEDIUM, must precede).** Removing the `Admission` injection seam (correctly) also removed the A8T-2 *proof*. I re-introduced the pre-W1.10 defect in a scratch export and the entire `CompilerAbiCheck` suite stayed **green**, all three A8T-2 checks included. The test's javadoc still says "Behavioural — not a source grep". The fix is a few lines.

Everything else is follow-up: X10R3-B (the "refused" wording for `catch#`/BLOCK overstates what the code does), X10R3-C (the saturation rule now has two independent implementations with nothing binding them), X10R3-D (the X10R-4 note reached one of four `TEST.toml` files).

The pre-existing governor obligation from the r2 review stands unchanged: amend `docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md` (still `ghc-jvm-spec-w0.8`, still "240 rows") and re-pin `316386546d2dd72d` in the integration commit under A8-7. The branch again correctly left it alone and says so.

## Finding-by-finding

### X10R-1 — CLOSED. VERIFIED-BY-EXECUTION.

The saturation rule is stated **once**, in `scripts/generate_primops.py:stg_call_arity`:

```python
    """W1.10 / X10R-1 saturation rule — single definition.

    ``primops.txt.pp`` / ``table.jsonl`` store *declared type* arity. Some
    exception-family rows (``maskAsyncExceptions#`` and siblings) declare a
    result that is itself ``State# s -> (# State# s, a #)``. GHC STG saturates
    that application at the call site:

    - call arity = type arity + one ``State#``
    - call results = flattened unboxed-tuple result of that function

    ``Primops.Spec`` and ``implemented-specs.tsv`` record the saturated STG
    call shape. Both levels are correct; this rule is the only reconciliation
    used by ``scripts/check_primops.py`` and the compiler TABLE×Spec gate.
```

`check_primops.check_mapping` applies it instead of comparing raw type arity, and reports both numbers on failure (`table+rule={got} (type={type_got}) Primops.java={specs[name]}`). The three hard-coded `240`s are replaced by `gen.IMPLEMENTED_COUNT = 247`.

In the worktree under `nix develop`:

```
$ python scripts/check_primops.py
check_primops: 247 implemented names map exactly (table+saturation-rule arity/results match Primops.java)
check_primops: byte-identical regeneration OK (8 artefacts)
check_primops: PASS                                          (rc 0)
$ python -m unittest discover -s tests/primops -v
Ran 10 tests — OK
```

So: the gate is green, the `implemented` flags for the seven exception names are true in `table.jsonl` (the `flagged != names` check would `die` otherwise, and it does not), and **byte-identical regeneration from the pinned `primops.txt.pp` still holds for all 8 artefacts** — the regenerated `table.jsonl`, `table.tsv`, `doc-rows.md`, `table.meta.json`, the two stub trees and the test skeletons are reproducible, not hand-edited.

The rule is applied globally, not only to the exception family, and it is narrow by construction: it fires only when there is exactly one result, that result unwraps to a function, and that function takes exactly one `State#` argument. All 247 names map, so it mis-transforms nothing today. One inherent caveat, informational: a future primop that declares a `State# -> R` result but is *not* saturated in `Spec` would be wrongly required to saturate. The docstring is explicit enough that a future WP will see it.

### X10R-2 — CLOSED. VERIFIED-BY-EXECUTION (both directions).

`CompilerAbiCheck.exceptionFamilyMatchesTable` no longer carries a `Map<String, int[]> expect`. It parses `operand_reps` / `result_reps` out of each table line and runs a Java port of the rule (`stgCallArity`, with `unwrapParens` / `splitTopArrows` / `explodeResult` / `splitUnboxedTuple`).

**Control mutation, table side** — I repeated exactly the mutation that stayed green on r2: `maskAsyncExceptions#` rewritten to 5 `operand_reps` / 7 `result_reps` in a scratch export. Both gates now go **RED**:

```
FAIL table×Spec: maskAsyncExceptions# arity: spec=2 table+rule=5 typeOps=5
FAIL table×Spec: maskAsyncExceptions# results: spec=2 table+rule=7 typeRes=7
failed: [table×Spec: maskAsyncExceptions# arity, table×Spec: maskAsyncExceptions# results]
JAVA_RC=1

check_primops: arity/mapping mismatches:
  maskAsyncExceptions#: table+rule=(5, 7) (type=(5, 7)) Primops.java=(2, 2) sig=…
```

**Control mutation, Spec side** — the r2 experiment (`Spec(1, 1, …)`, rebuilt) already showed RED, and the new guard also fixes the r2 crash: `shapeOk` now checks `mask.argReps().size() >= 2 && mask.resultReps().size() >= 2` before indexing, so **X10R-8 is closed as a side effect** — a short Spec row now reports a failure instead of throwing `IndexOutOfBoundsException` and aborting the run.

The branch also records the control in `oracle/0000/evidence/2026-09-23-w1.10-r3/MUTATION-X10R-2.md`, with the script, the observed `rc 1`, the observed message (`table+rule=(6, 2) (type=(5, 1))` — a different mutation from mine, and the arithmetic is right: 5 declared operands + 1 `State#` = 6) and the `rc 0` after restore. That is the shape evidence should take.

At the tip, unmutated: `CompilerAbiCheck` → **79 `ok`, 0 failures, exit 0**.

### X10R-3 — CLOSED (grep). CONFIRMED-BY-READING.

`grep -rn "supportedOverride" jvm/` at `c66df5c0`: **no match**. `Admission` is back to a single public constructor and `needFeature` calls `Features.isSupported(feature)` directly. No production field, no package-private constructor, no static hook.

### X10R3-A — NEW — MEDIUM — removing the seam removed the A8T-2 proof; the test now passes on the defect

**Confidence: VERIFIED-BY-EXECUTION. Must precede integration.**

`Features.SUPPORTED = Set.of()` — empty. So `needFeature("ffi", "foreign operation " + op.op().name())` **always refuses**, and it refuses *before* anything else in the `OpE` arm can run. The r3 test asserts only that a refusal arrives and mentions `foreign` or `ffi`:

```java
      Verdict v = new Admission(Map.of("M", doc)).admitBind(doc, bind);
      check("A8T-2: foreign does not throw Primops.spec",
          v.refusal() != null
              && (v.refusal().contains("foreign") || v.refusal().contains("ffi")),
          "refusal=" + v.refusal());
```

That assertion holds whether or not the defect is present. I proved it: in a scratch export I re-introduced the pre-W1.10 defect shape — a bare `Primops.spec(op.op().name());` immediately after the inner `switch` inside `case OpE op ->`, i.e. Spec consulted for every `Op` kind — rebuilt the compiler and the test, and ran the gate:

```
MUTANT_RC=0
ok A8T-2: foreign does not throw Primops.spec
ok A8T-2: OpE arm located
ok A8T-2: Primops.spec only after case primop
--- non-ok ---            (empty: the whole suite is green)
```

The structural backup misses it too, because it only looks at the **first** occurrence:

```java
      int primopCase = region.indexOf("case \"primop\"");
      int firstSpec = region.indexOf("Primops.spec(");
      check("A8T-2: Primops.spec only after case primop",
          firstSpec > primopCase, …);
```

A second, later call is invisible to `indexOf`.

The `7cd49207` verdict named this precisely: *"A8T-2 'proof' is a source grep that also passes on the unfixed parent: replace with a behavioural test."* r2 satisfied it with the injection; r3 removed the injection for X10R-3 and did not re-establish the proof. The javadoc at `CompilerAbiCheck.java:289` still claims `Behavioural — not a source grep`, which is now false — an INV-TEST-002 labelling problem, not just a weak test.

**Failure scenario.** When W2.6 or W0.9 flips `ffi` into `Features.SUPPORTED`, a regression that consults `Primops.spec` for a `foreign` op throws `IllegalArgumentException("unsupported primop malloc")` out of `Admission` — an unchecked crash instead of a refusal — and no gate catches it.

**Fix (small).** Both parts, together:
1. Make the structural check **total**: scan every occurrence of `Primops.spec(` in the `OpE` region and require each to lie inside the `case "primop"` block (a loop over `indexOf(…, from)`, not one `indexOf`). That alone turns the mutant red.
2. Correct the javadoc to state the truth: the behavioural arm currently only exercises the ffi *refusal* path, and a behavioural proof of the Spec-consultation defect is impossible while `Features.SUPPORTED` is empty; it becomes possible when `ffi` is supported, at which point the injection-free behavioural assertion should be restored.

Optionally record the "make it behavioural again when `ffi` lands" obligation against W2.6.

### X10R-4 — CLOSED, with a small gap (X10R3-D). CONFIRMED-BY-READING.

`oracle/0000/evidence/2026-09-23-w1.10-r3/FREEZE-NOTES.md`:

> Each `conformance/exception/*` case compiles **two different Haskell sources** that share one `expected/*.out` value … They agree by construction on the printed `Int` while there is no `base` on the JVM. This is an honest bridge, not a same-source native-GHC differential. A semantic change on one side alone is not caught by the other.

Accurate, and it names `conformance_lib.Case.jvm_hs_sources` so a reader can verify it. This is exactly the qualification Goal 0024's sign-off will need.

### X10R-5 — CLOSED. CONFIRMED-BY-READING (and checked against the pinned source).

> GHC (`stg_raisezh`) enters a catch handler with async exceptions masked (`MaskedInterruptible`). This RTS restores the pre-catch `Fiber.mask` on `CatchFrame.unwind` and does **not** force handler-masked. Stated divergence until W1.6 (`throwTo`, masks, async unwind / CC-9/RC-8).

Correct against `.cache/ghc-native/src/rts/Exception.cmm` and against `CatchFrame.java:36-39`, and correctly assigned to W1.6.

### X10R-6 — statement present, but one word overstates it → X10R3-B

**Confidence: VERIFIED-BY-EXECUTION (the absence of a refusal).**

> A `catch#` whose `io` performs a BLOCK-capable RTS transition (MVar/STM/NIO park, etc.) is **out of scope and refused** for W1.10 …

The substance is right and the warning to W1.11+ is exactly what I asked for. But **"refused" names a mechanism that does not exist**: `grep -rn "BLOCK\|ResumePoint" jvm/compiler/src/ghcjvm/compiler/Admission.java` returns nothing, and `Codegen.emitCatch` has no such check. What is true today is weaker and incidental: no BLOCK-capable primop is in the Spec inventory at all, so none can appear under `catch#`. The moment W1.17 adds `takeMVar#` or W1.19 adds `delay#`, nothing will refuse it under `catch#` — and a reader of this note will believe something does.

**Fix (X10R3-B, follow-up).** Either add the explicit Admission refusal the word promises (refuse `catch#` whose `io` is or may reach a BLOCK-capable primop, with a named diagnostic), or reword to "not supported and not tested; nothing currently refuses it, because no BLOCK-capable primop is admitted yet — W1.17/W1.19 must add the refusal or the interplay proof before admitting one", and register it as an obligation against W1.17/W1.19.

### X10R-7 — CLOSED. CONFIRMED-BY-READING.

`D6-STATUS.md` now records both gaps explicitly, including the one I raised:

> 2. **Method code-length estimate.** `requireMethodCode` is called only with compile-time constant budgets today (`64` / `192` / `256` / slot formula). None can reach `METHOD_CODE_MAX = 65535`. No real per-method code-length estimate exists yet; `CompilerAbiCheck.sizeLimitPreCheck` exercises `ClassLimits` directly with a large integer, not an oversized synthetic module.

and closes with *"No fake 'pool > 65535 after build' or 'code length hits 65535 via constant' gate is claimed."* D6 is recorded as partially done, honestly, which is what the `7cd49207` verdict allowed.

### X10R-8 — CLOSED as a side effect (the `shapeOk` size guard, above).

### X10R-9, X10R-10, X10R-12, X10R-13 — still open, unchanged, all LOW.

The dead `os.environ.setdefault("BUILD_ROOT", …)`, the `catch#`-named fault strings in `enterNullary`, the stale `"defer-mask: mask=2"` label and bare `mask = 1` literals, and the READY-line gate list. None blocks.

### X10R-11 — improved. `primops/` edits are now accompanied by the gate that validates them, and `make primops-check` is green. The r3 manifest should still list `scripts/conformance_lib.py`, `scripts/generate_primops.py`, `scripts/check_primops.py` and `tests/primops/` explicitly, since two of those are W0.5-owned.

## New findings introduced by the delta

| ID | Sev | What |
|---|---|---|
| X10R3-A | MEDIUM | A8T-2 is no longer a proof — passes on the re-introduced defect (verified); javadoc claim false. **Must precede integration.** |
| X10R3-B | LOW/MED | `catch#`/BLOCK note says "refused"; nothing refuses it. Reword or implement. |
| X10R3-C | LOW | The saturation rule now has **two** implementations — `generate_primops.stg_call_arity` (Python) and `CompilerAbiCheck.stgCallArity` (Java, ~140 lines of hand-rolled parsing incl. a JSON-array reader). Its own docstring says it is "the only reconciliation". Nothing binds the two; they can drift, and the Java copy re-parses `table.jsonl` by hand. Suggest a shared fixture: a small committed JSON of `(name, ops, res) → (arity, results)` produced by the Python rule and asserted by both, or have the Java side read the already-derived `implemented-specs.tsv` and let `check_primops.py` remain the single derivation. |
| X10R3-D | LOW | The X10R-4 note was added to `conformance/exception/CatchEvaluate/TEST.toml` only; `CatchThrowIO`, `CatchNested` and `CatchMask` carry no such comment (`grep -l "X10R-4" conformance/exception/*/TEST.toml` → one file). Copy it to the other three. |

Nothing else new: no protected path touched by the delta (`primops/**`, `scripts/**`, `tests/primops/**`, `jvm/compiler/**`, `conformance/exception/**`, `oracle/0000/evidence/**` only); no `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, `oracle/*/expected`, threshold, allowlist or NORMATIVE_DOCS change.

## ALWAYS-CHECK, delta

| # | Check | Result |
|---|---|---|
| (a) | Author and committer `Moritz Angermann <moritz@zw3rk.com>` on all four commits; no tool attribution | **PASS** |
| (b) | No protected path | **PASS** (0024 freeze pin again correctly left to the governor, and restated in `FREEZE-NOTES.md`) |
| (c) | SPDX on the three new `.md` evidence files (`<!-- SPDX-License-Identifier: Apache-2.0 -->`) | **PASS** |
| (d) | New/changed tests reachable from `check`; no silent skip | **PASS** — `primops-check`, `compiler-test`, `conformance-check` all leaves of `check`; `test_java_test_classes_are_gated` 4/4 OK |
| (e) | No test hooks in production classes | **PASS** — the seam is gone (X10R-3) |
| (f) | Small, coherent, buildable, one concern each | **PASS** — and unlike r2 the tip now passes `primops-check` |
| (g) | `Goal-0005-Category:` trailer on `jvm/rts` / `jvm/compiler` commits | **PASS** — `8cfaa136` carries `none`; the other three touch no `test_order.LOWERING` path; `test_order` **7/7 OK** |
| (h) | No absolute machine paths or secrets beyond convention | **PASS** (`/tmp/w1.10-r3-table.jsonl.bak` in the mutation doc is a documented scratch path, not machine-specific) |
| (i) | Inside the allowlist | **PARTIAL** — X10R-11, now well-justified |

## Tests run for the delta

| Command | Result |
|---|---|
| `python scripts/check_primops.py` (worktree) | **rc 0** — `247 implemented names map exactly (table+saturation-rule …)`, `byte-identical regeneration OK (8 artefacts)`, `PASS` |
| `python -m unittest discover -s tests/primops -v` | **Ran 10 — OK** |
| `java … CompilerAbiCheck` at the tip | **79 `ok`, 0 failures, exit 0** |
| mutation: `table.jsonl` `maskAsyncExceptions#` → 5 ops / 7 res | **RED** in both gates (was green on r2) — X10R-2 closed |
| mutation: bare `Primops.spec(op.op().name())` after the `OpE` switch | **suite stays green, exit 0** — X10R3-A |
| `run_conformance.py --check-jvm --features exception --no-adapters --jobs 1` | **8/8 `same`, rc 0** — the r2 result still holds at `c66df5c0` |
| `run_conformance.py --validate` / `--census --features exception` | `validated 4 cases`; `total_cases=4 total_shapes=4` |
| `python -m unittest discover -s tests/goal0005 -p test_order.py` | **Ran 7 — OK** |
| `python -m unittest discover -s tests/foundation -p "*java_test*" -v` | **Ran 4 — OK** |
| `diff` committed r2 review vs my original | **byte-identical** |

I did not run `make check`, `make ready`, `make check-report`, `make clean`, or any Nix/GHC build of the project; Java builds were host `javac` into the scratch directory and all mutations were applied to scratch exports only.

## What W1.11..W1.19 may now rely on

Everything listed at the end of the r2 review, **plus**:

- `make primops-check` green with 247 rows, and the **stated saturation rule** as the single reconciliation between declared table arity and `Spec` call arity. A family adding primops now knows exactly what to do: add the name to `implemented-names.txt` / `implemented-specs.tsv` with the *saturated* shape, bump `generate_primops.IMPLEMENTED_COUNT`, regenerate, and the gate derives the rest.
- A table×Spec cross-check that actually goes red — usable as the template for every later family.
- The three honest statements in `oracle/0000/evidence/2026-09-23-w1.10-r3/FREEZE-NOTES.md` (bridge, handler mask, BLOCK), subject to the X10R3-B rewording.

Still **not** to be relied on: the handler's masking state after `catch#` (W1.6), a blocking call under `catch#` (W1.17/W1.19 must add the refusal or the proof — X10R3-B), any D6 pool or code-length pre-check, and A8T-2 as a regression guard until X10R3-A lands.
