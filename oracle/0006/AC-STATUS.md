<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0006 — acceptance status

**This file is authoritative** over every other document in this goal. A row is
not satisfied by source presence or by an agent's report. Freeze:
`docs/testing/GOAL-0006-FREEZE.md` (pin `406525eb14ab371c`). Memory order:
ADR 0013, accepted 2026-09-18 by the operator. Activated at `c57a339d`.

**The goal is complete**: every criterion below is met at the signing pin
`184075da` (tree `7ee1261507cfcca3505db3c12c0ed4b821ca1a7d`). The green gate
is `oracle/0006/evidence/2026-09-19-completion-gate/make-ready.log`
(`GATE_DONE exit=0`). The commit carrying the completion record is the child
of that pin and does not itself re-run the gate.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | Lazy expressions evaluate only when entered; results are shared | **met** | Thunk states UNEVALUATED / BLACKHOLE / INDIRECTION (`jvm/rts/src/ghcjvm/rts/Thunk.java`). Corpus category `L01` (N01Caf, N01LazyArgs, N01LazyField, N01Stream, L01Share01–46, L01Seq01, L01Bottom01) matches native stdout at `-O0` and `-O1` in `tests/goal0006/test_corpus_differential.py`. |
| 2 | Repeated force by deterministic contenders evaluates the body once | **met** | Waiter-list CAS (`WAITERS.compareAndSet`) and a second `STATE.getAcquire` after `blockedOn` is published, so a publish cannot leave a waiter parked. Litmus L3 prints `ok L3 waiter/owner` and `ok L3 concurrent` (`tests/e2e/test_litmus.py`, `EXPECTED_LINES = 12`, seed `0x00060013`, N=1000). |
| 3 | PAP under/oversaturation preserves argument order and matches native cases | **met** for the corpus and the APPLY path | `ApplyFrame` (`word` / `ref`) pushes surplus arguments; a thunk target returns `ENTER` before apply (`Apply.enterThenApplyWord/Ref`). Category `L02` (N02Partial, N02Lambda, N02Stored, N02RecursiveApply, L02Partial01–46) matches native at both levels. Declared bound: a non-tail oversaturated call of a local known function still fails closed (`Failure: non-tail oversaturated local call`). |
| 4 | Recursive/cyclic closures and black holes do not overflow the host stack or wedge | **met** | Black-hole waiters park on the RTS waiter list, not on the Java stack. L4 owner-death and L3 concurrent are in the same litmus run. N02RecursiveApply is in the differential corpus. |
| 5 | Every thunk / black-hole / indirection / CAF transition has positive and injected-failure coverage | **met** within the declared bound | Positive path: SelfCheck (`tests/e2e/test_runtime.py`, `EXPECTED_CHECKS = 41`) includes the ApplyFrame allowlist and apply-of-thunk ENTER check. Injected failures: litmus plants for L1–L5, including L5 `Loader.Rejected` on a planted `<clinit>`. Declared bound: selector-thunk shortening (ADR 0013 L6) is not a separate implementation; CAF evaluation failure is black-hole park, not a distinct poison/retry state. |
| 6 | CAF state survives module loading without `<clinit>` as evaluation or poison | **met** | Codegen emits `getstatic CafRegistry.RUNTIME` and `putIfAbsent`. `Loader` allowlists `CafRegistry` and rejects `<clinit>` (L5 plant). |
| 7 | Acquire/release/CAS choices are documented and pass litmus review | **met** | ADR 0013. Litmus L1–L5 in the green `make check` inside the ready log (e2e `Ran 56 tests in 88.698s`, `OK`). |
| 8 | At least 100 lazy/application differential cases, including seq/bottom where observable | **met** | 102 programs under `oracle/0006/corpus/` (46 `L01Share`, 46 `L02Partial`, 4 former N01, 4 former N02, `L01Seq01`, `L01Bottom01`). Ready log: `test_at_least_one_hundred_programs` ok, `test_every_program_matches_expected_at_both_levels` ok, `Ran 2 tests in 169.345s`. `L01Bottom01` keeps a bottom CAF reachable from a dead `case` branch and does not enter it on the success path. |
| 9 | No unresolved critical/high update, sharing, JMM, apply, or CAF finding | **met** | Periodic review at `af4fa09e`: 0 CRITICAL, 6 HIGH, not fit to tag (`oracle/0006/evidence/2026-09-19-periodic-review-af4fa09e/`). Repairs through `eb73bde1`. Re-review disposition: `oracle/0006/evidence/2026-09-19-periodic-review-eb73bde1/`. Tag `review-1334`. Ready log at the signing pin: `commits since review: 1`, `review gate not yet due`. |

## Gate

`make ready` at `184075da`, non-login `nix develop --offline --command bash -c`, log cited above. Ends `ready: scaffold gates and spike gates passed` and `GATE_DONE exit=0`. Resources at the end of that log: 32.0 GiB physical, 672.5 GiB filesystem free.

The first ready attempt used a login shell and resolved `clang` to `/usr/bin/clang`, which mismatched the frozen FFI toolchain path. That log is not the signing evidence. The rerun is.

## Declared bounds

- Non-tail oversaturated calls of local known functions fail closed.
- `L01Bottom01` does not enter bottom on the success path.
- CAF failure is black-hole park, not a separate poison or retry policy.
- L5's loop uses a fresh `CafRegistry`; the production path is `CafRegistry.RUNTIME` plus codegen.
- Multi-capability scheduling is Goal 0009. Productionizing UPDATE/APPLY on the segmented stack is Goal 0007.
