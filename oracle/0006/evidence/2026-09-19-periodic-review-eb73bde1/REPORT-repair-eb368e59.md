<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial re-review — periodic-review HIGH repairs `af4fa09e..eb368e59`

| Field | Value |
|---|---|
| Role | Fresh read-only adversarial reviewer |
| Pin | `eb368e591d78cba46ac55a58f954124b4f01775d` (HEAD; not ahead of the requested tip) |
| Range | `af4fa09e176e4f893741727da38d25b7c6efa01c..eb368e59` (3 commits) |
| Prior | `oracle/0006/evidence/2026-09-19-periodic-review-af4fa09e/REPORT.md` |
| Method | Static reading of the repair diff and HEAD sources. No patch. No GHC rebuild. LitmusCheck/SelfCheck not re-executed (classes not rebuilt). |
| Date | 2026-09-19 |

## Verdict

**Fit to tag as `review-*` on HEAD: no.**

| Severity remaining | Count |
|---|---|
| CRITICAL | 0 |
| HIGH | 3 |

The three remaining HIGHs are: the black-hole park decision is still not atomic with wakeup (prior H1, partial); non-tail multi-argument unknown apply buries `ApplyFrame`s under the continuation (new, in the H2/M3 repair); `L01Bottom01` does not keep a reachable bottom (prior H5, partial). Governor decides. This report does not mark Goal 0006 accepted.

## Prior-item status

| ID | Status | HEAD evidence |
|---|---|---|
| H1 waiter CAS | **PARTIAL** | List update is CAS (`Thunk.java:195–206`). `blockedOn = this` is still after the acquire recheck (`Thunk.java:208–222`). L3 “concurrent” joins both enters before `publish` (`LitmusCheck.java:255–267`). |
| H2 APPLY frames | **PARTIAL** | `ApplyFrame` exists (`ApplyFrame.java:12–41`). Known top-level oversat pushes the return frame then surplus frames (`Codegen.java:1092–1127`). Non-tail unknown multi-arg pushes surplus frames first (`Codegen.java:1187–1237`). Non-tail local oversat still throws (`Codegen.java:1138–1139`). |
| H3 ENTER-before-apply | **CLOSED** | `Apply.applyWord`/`applyRef` enter a `Thunk` before apply (`Apply.java:18–20`, `31–33`, `44–62`). `genericApply` calls those methods (`Codegen.java:1196–1199`). |
| H4 `CafRegistry.RUNTIME` | **CLOSED** | Module `<init>` `getstatic`s `CafRegistry.RUNTIME`, `putIfAbsent`, stores the resident (`Codegen.java:379–397`). Linker still leaves CAF statics null (`Linker.java:270–272`). Allowlisted (`Loader.java:46`). |
| H5 seq/bottom corpus | **PARTIAL** | 102 programs (52 `L01`, 50 `L02`). `L01Seq01` is a case-force stand-in (`L01Seq01.hs:10–11`), ARGS `3`, expected `12`. `L01Bottom01` defines `bot = bot` but exports and uses only `entry` (`L01Bottom01.hs:4–16`). |
| H6 L5 plant(b) | **CLOSED** | Builds a class with `<clinit>` and requires `Loader.Rejected` whose message contains `<clinit>` (`LitmusCheck.java:426–458`; reject site `Loader.java:118–120`). `EXPECTED_LINES = 12` (`test_litmus.py:20`). |
| M1 freeze Revision 4 | **CLOSED** | One heading (`GOAL-0005-FREEZE.md:500`). Kept text sets the §7.3 floor to 26 (`:516–517`). Normalized sha256 prefix `91527fbc78717045` matches `test_normative_documents_frozen.py`. |
| M4 Round A docstring | **CLOSED** | Docstring says a program function passed as a value is not reported (`test_round_a_instruments.py:19–20`). Test expects `[]` (`:223–225`). |

## Fact / inference legend

- **Fact:** observed in the tree at `eb368e59`.
- **Inference:** causal claim beyond the artifact. No new thread microbench was run.

---

## Findings still open

### H1 — Park still loses the wakeup after the list CAS (HIGH, prior H1 PARTIAL)

| | |
|---|---|
| **Severity** | HIGH |
| **Criterion** | ADR 0013 §3 L3 “no lost wakeup”; register vs complete |
| **Location** | `jvm/rts/src/ghcjvm/rts/Thunk.java:93–103` and `:195–222` |
| **Reproduced** | no (static). The new L3 loop cannot hit this window. |

**Fact:** `parkWaiter` CAS-installs the waiter, then `STATE.getAcquire`. Only if that read is still `BLACKHOLE` does it assign `f.blockedOn = this` and return `BLOCK` (`Thunk.java:208–222`). `publish` release-stores `INDIRECTION`, `getAndSet`s the waiter list to null, and sets each waiter’s `blockedOn` to null (`Thunk.java:93–102`). Those two `blockedOn` writes are not ordered against each other.

**Fact:** The added “L3 concurrent” loop starts two `enter` threads, `join`s both, and only then calls `publish` (`LitmusCheck.java:255–267`). `Thread.join` happens-before `publish`, so both parks have already stored `blockedOn` before the drain. That closes the old lost-list race (two registers overwriting one `setRelease`). It does not interleave `publish` with the post-CAS recheck.

**Inference:** Interleaving “CAS succeeded, `getAcquire` saw `BLACKHOLE`, then `publish` drained and cleared `blockedOn`, then the waiter stores `blockedOn = this`” leaves the fiber blocked with no second wake. ADR 0013’s allowed race is exactly register versus complete. The list CAS is necessary and not sufficient.

Smallest check: a third thread calls `publish` after the waiter is on the list and before `blockedOn` is stored (hook between `Thunk.java:208` and `:221`), then assert `blockedOn == null`. Do not treat the current join-then-publish loop as that check.

---

### N1 — Non-tail unknown multi-arg apply runs the continuation before APPLY frames (HIGH, new; keeps H2 PARTIAL)

| | |
|---|---|
| **Severity** | HIGH |
| **Criterion** | ADR 0013 §4 APPLY on the explicit stack; argument order; prior M3 was fail-closed |
| **Location** | `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1183–1246` versus `:1092–1127` |
| **Reproduced** | no (static). Introduced in `d9aa61d6`. |

**Fact:** `oversatCall` pushes the non-tail return frame, then `pushApplyFrames` (`Codegen.java:1092–1127`). On return the surplus `ApplyFrame` is on top, so it runs before the continuation. That order is right.

**Fact:** `genericApply` calls `pushApplyFrames` for `args[1…]` **before** the tail test (`Codegen.java:1187–1188`). The non-tail arm then pushes the return continuation and only then calls `Apply` (`:1204–1246`). The continuation frame is above the surplus `ApplyFrame`s.

**Fact:** The return block pops its own Info and saved slots and reads the call result from registers (`Codegen.java:1736–1758`). It does not run frames buried under it.

**Inference:** A non-tail unknown call `f a b` (admitted for `VALUE` / `FUN_VALUE` / `THUNK` with no arity cap, `Admission.java:612–617`) binds the continuation to `f a` and leaves `b` on the stack for a later, unrelated return. Before this commit, `genericApply` threw `multi-argument unknown apply reached code generation`. The repair turns that refusal into a wrong stack. Tail unknown multi-arg is ordered correctly (frames pushed, then `Apply`, `ireturn`).

Smallest check: a non-tail JSTG app of a local function value to two word args whose continuation adds one; expect the sum of both applications, not the one-arg result. Known top-level `oversatCall` is not this path.

Residual (not this HIGH): non-tail oversaturated **local known** calls still throw (`Codegen.java:1138–1139`) after Admission stopped refusing them (`Admission.java:610–611`). Fail-closed, not silent.

---

### H5 — `L01Bottom01` does not classify bottom (HIGH, prior H5 PARTIAL)

| | |
|---|---|
| **Severity** | HIGH |
| **Criterion** | Goal 0006 AC and freeze §7.1: ≥100 cases including `seq`/bottom where safely observable |
| **Location** | `oracle/0006/corpus/L01Bottom01/L01Bottom01.hs:4–16`; `Main.hs` calls only `entry` |
| **Reproduced** | yes for the source shape (no JSTG dump; no GHC rebuild) |

**Fact:** The module exports only `entry`. `bot = bot` is not referenced. `entry n = n +# 1#`. ARGS is `5`; both expected files are `6`, which is `n + 1` whether or not `bot` exists.

**Inference:** GHC drops an unexported, unreferenced binding before STG (NOINLINE does not retain dead code). A compiler that rejects or diverges on a real bottom CAF still matches this oracle. The program does not observe bottom.

**Fact (seq half, not a reopen by itself):** `L01Seq01` is `case (let x = n *# 2# in x) of x' -> x' +# x'` (`L01Seq01.hs:10–11`), ARGS `3`, expected `12`. There is no `seq` token. Under `NoImplicitPrelude` and `Int#`, case-force is the subset’s seq. That half is a real positive. It does not carry the bottom obligation.

Corpus size is no longer the defect: 52 `L01` + 50 `L02` = 102.

---

## Closed items (evidence only)

### H3 — ENTER-before-apply

**Fact:** A `Thunk` target no longer hits `asPap`. `enterThenApplyWord` / `enterThenApplyRef` reserve, push the argument and `ApplyFrame`, set `r[0]` to the thunk, and return `ENTER` (`Apply.java:44–62`). The dispatcher enters on `r[0]` (`Dispatcher.java:39–42`). `SelfCheck` asserts that status (`SelfCheck.java:458–461`) and does not run the frame to a result; the runtime path is still present.

**Residual (pre-existing, not H3’s local input):** Admission still refuses a **top-level** thunk applied to any argument (`Admission.java:654–656`). Locals of kind `THUNK` go through `genericApply` → `Apply`. That was the reproduced H3 input.

### H4 — `CafRegistry.RUNTIME` wiring

**Fact:** For each CAF label whose static index exists, `<init>` does `aload` statics, `ldc` index, `getstatic CafRegistry.RUNTIME`, `ldc` `module + "." + key`, `new Thunk` from `infos[label]`, `putIfAbsent`, `aastore` of the resident (`Codegen.java:379–397`). Stack shape matches `(Object[], int, Object) → aastore`. Linker CAF slots stay null so this fill is the cell (`Linker.java:270–272`).

**Residual:** L5’s single-eval loop still builds `new CafRegistry()` (`LitmusCheck.java:365–368`), not `RUNTIME`, and does not execute a generated constructor. The production wiring no longer depends on that loop. `CELLS_VH` is still only used by `resetForTest` (prior L1, not reopened).

### H6 — L5 plant(b)

**Fact:** Plant (b) emits `LitmusClinitCaf` with a `<clinit>` method and calls `Loader.check`. Success is a `Rejected` whose message contains `<clinit>` (`LitmusCheck.java:426–458`). `Loader.check` rejects that method name after verification (`Loader.java:118–120`). The e2e substring `"L5 plant:"` matches plant (a) (`ok L5 plant: split-key…`) and not `"L5 plant(b):"`, but `EXPECTED_LINES = 12` includes the extra ok line (`test_litmus.py:20–41`). Removing the Loader call while keeping twelve ok lines would still pass the substring list; the implementation itself is no longer a no-op.

### M1 — Revision 4 dedupe

**Fact:** `git diff` deletes the first Revision 4 block (the one that kept “30's spirit via ≥29”). One heading remains at `GOAL-0005-FREEZE.md:500`. Item 2 revises the §7.3 floor from 30 to 26 and the live negative count to 29 (`:515–517`). Pin `91527fbc78717045` equals `sha256(_normalise(freeze))[:16]`.

### M4 — Round A docstring

**Fact:** Line 20 now says the function-as-value case is not reported, matching `test_a_function_used_as_a_value_is_not_reported` (`:223–225`).

---

## What the three commits actually change

```
eb368e59 Re-pin handoff hashes after APPLY/seq corpus repairs.
d9aa61d6 Land APPLY frames, CAF registry wiring, and seq/bottom corpus.
71aebb07 Fix BH waiter CAS and L5 clinit plant from periodic review.
```

`71aebb07` is the waiter CAS, the join-then-publish L3 loop, and plant(b). `d9aa61d6` is `ApplyFrame`, ENTER-before-apply, `CafRegistry.RUNTIME`, the two corpus programs, and the Revision 4 deletion. `eb368e59` is `MANIFEST.json` / `SHA256SUMS` only.

## Not covered

- `make jvm`, `SelfCheck`, `LitmusCheck`, `make check`, `make ready` (not run)
- Native GHC capture of `L01Seq01` / `L01Bottom01` (expected bytes match the obvious arithmetic; not re-captured here)
- JSTG dumps proving `bot` is absent after the frontend (inferred from the export list and the lack of a use)
- Whether any current corpus program lowers to non-tail multi-arg unknown apply (N1 is still a wrong lowering of an admitted form)
- jcstress; multi-capability scheduler; Goals 0008/0009

## Recommendation to governor

Do **not** place `review-*` on `eb368e59` while these remain:

1. Decide park vs `publish` in one protocol step (set the park mark before enqueue, or recheck after storing `blockedOn`, and do not let the waiter’s store overwrite a completed drain). Extend L3 so `publish` overlaps `enter`, not only after `join`.
2. In `genericApply`, push the non-tail return frame before surplus `ApplyFrame`s (same order as `oversatCall`), or refuse multi-arg unknown apply again until that order is tested.
3. Replace `L01Bottom01` with a bottom that stays reachable and unentered (or an explicit freeze revision that says this shape does not count).

End of report.
