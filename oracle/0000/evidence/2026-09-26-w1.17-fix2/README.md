<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.17-FIX2 — MF17-1..MF17-3 (after DNI `6c314cef`)

Branch `agent/grok/w1.17-mvar-fix`, base tip `6c314cef` (parent `4ecc6de3`
series unmoved). Closes operator MF17-1..3.

## MF17-1 — CM secondary hunks removed; RTS mutants RED

**FACT (prior tip false evidence):** `takers-LIFO`, `readers-FIFO`, and
`value-hand-off` under `conformance/mutants/mvar/` carried a second hunk
(invert `isEmpty` / tryTake flag). That hunk alone made
`conformance-mutation-check` report RED-ok; the named order/hand-off mutations
survived `--check-jvm` (16/16 same). The prior claim
`oracle/0000/evidence/2026-09-26-w1.17-mvar-fix/README.md` that CM killed
those three is **withdrawn**.

**This tip:**

- CM keeps only `invert-isempty` and `tryTake-empty` (`MIN=2`).
- Pure named mutants live under `scripts/rts_mutations/` with
  OwnershipCheck FAIL needles; `scripts/rts_mutation_check.py` allowlist widened.
- `rts-mutation-check --only` → all three **RED-ok**:

```
### mutation takers-LIFO -> rc=1 RED-ok
FAIL taker-fifo: older got A (FIFO): got B

### mutation readers-FIFO -> rc=1 RED-ok
FAIL reader-order: newer posted before older (LIFO; red on FIFO): order=[1, 2]

### mutation value-hand-off -> rc=1 RED-ok
FAIL hand-off: taker saw H: got null
```

Logs: `takers-LIFO.log`, `readers-FIFO.log`, `value-hand-off.log` (+ `.rc`).
CM remaining: `conformance-mutation-mvar.log` → 2 mutants RED-ok.

## MF17-2 — AR-6 exact equality wording

`docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md` W1.17 clause now states
AR-6 requires exact equality and is RED until governor serialises `primops/**`
(and re-pins NORMATIVE digests) at integrate. No MVar debt list.

`tests.foundation.test_normative_documents_frozen` is **RED** by design:

```
GOAL-0024-COMPILER-ABI-FREEZE.md: frozen 9ec6fed12ab7b268, now 1dc5873a8bd62338
```

Governor re-pins at integrate (not this tip).

## MF17-3 — `MVarBlockCont` real corpus case

`conformance/mvar/MVarBlockCont/` now has `TEST.toml`, `Main.hs`, expected and
transcripts at **-O0 and -O1**, `jvm_entry = MVarBlockCont.entry`. Native Main
covers block+resume after **take**, **read**, and **put** (forkIO barriers).
Fingerprint `105106085`.

**jvm_entry explain:** fork# is not lowered; the single-threaded entry matches
the fingerprint on the non-blocking primop path. True park+wake+resume remains
`CompilerAbiCheck.mVarBlockingNonTailResume` (registered-fiber harness).

```
mvar/MVarBlockCont -O0: same (105106085)
mvar/MVarBlockCont -O1: same (105106085)
--check-jvm mvar → 14/14 same
--check-native mvar → 14/14 same
validated 7 cases
```

## Gates

| Gate | Result |
|---|---|
| OwnershipCheck | ownership-ok 32 |
| rts-mutation three MVar | RED-ok ×3 |
| check-jvm mvar | 14/14 same |
| check-native mvar | 14/14 same |
| CM mvar (MIN=2) | 2 RED-ok |
| normative freeze | RED (governor re-pin) |

## Follow-ups (unchanged)

MF17-4 frameless Spec emitters; MF17-5 stale AR-6 skip; MF17-6 commit split.
No push; no self-integrate; no MANIFEST/SHA256SUMS.
