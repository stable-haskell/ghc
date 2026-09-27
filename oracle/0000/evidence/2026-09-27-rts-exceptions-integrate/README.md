<!-- SPDX-License-Identifier: Apache-2.0 -->
# RTS-exceptions INTEGRATE record

## Verdict

`coord/verdicts/HELLO-rts-exceptions-fix-3c799edc.md`: INTEGRATE tip
`3c799edc` with `aa9209c8` and `49ed9cf4`. Cherry-picked onto master
`ee400bd0` (H1 and Goal 0005 revision 8 already there). The reviewed
worktree was not moved.

## What landed

| SHA | Was | Subject |
|---|---|---|
| `f0008970` | `fea39069` | Admit +RTS -K as a conformance stack limit. |
| `3f2d7c84` | `200a4df0` | Add probes for caught stack overflow and empty STM retry. |
| `eb4d8312` | `aa9209c8` | Deliver RTS-raised exceptions as Haskell values. |
| `9f1591fc` | `49ed9cf4` | Re-pin the compatibility contract after admitting -K. |
| `a24d0d97` | `99001d21` | Name RTS exception stand-ins as placeholders. |
| `5ab65393` | `3c799edc` | Refuse plain -K and record the operator's size acceptance. |

`Main.java` keeps both the H1 `--io` entry and `TopHandler`. The freeze
pins on this tip are ADR 0015 `31afcee7f0868adc`, the compatibility
contract `36273a8fe5df09c7`, and Goal 0005 `5d6801e938b3bd03`.

CP-2 is not met. RX-2, RX-3, RX-4, and RX-6 are not in this batch.

## Gates (quoted, tip `5ab65393`)

`nix develop --offline --command python3 scripts/run_conformance.py --check-jvm --features exception --no-adapters --jobs 1` exit 0:

```
exception/CatchStackOverflow -O0: same (7)
exception/CatchStackOverflow -O1: same (7)
exception/CatchStackOverflowIgn -O0: same (9)
exception/CatchStackOverflowIgn -O1: same (9)
exception/CatchStmEmpty -O0: same (7)
exception/CatchStmEmpty -O1: same (7)
```

The other exception cases (`CatchEvaluate`, `CatchFv`, `CatchMask`,
`CatchNested`, `CatchPayload`, `CatchThrowIO`, `N05Catch`, `N05Masking`,
`N05MaskingObserve`) were `same` at `-O0` and `-O1`. `CHECKJVM_EXIT:0`.

```
java -cp "$BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/rts-test" ghcjvm.rts.SelfCheck
SELFCHECK_EXIT:0
ok overflow: seq observes the stackOverflow placeholder at WHNF
ok stm-empty: seq observes the blockedIndefinitelyOnSTM placeholder at WHNF
ok uncaught user payload exits 1, not fault 4
ok genuine RTS fault stays exit 4
```

```
python3 -m unittest discover -s tests/conformance -v
Ran 66 tests in 15.762s
OK
CONFORMANCE_EXIT:0
```

```
python3 -m unittest tests.foundation.test_normative_documents_frozen.NormativeDocumentTests.test_every_normative_document_is_frozen tests.foundation.test_normative_documents_frozen.NormativeDocumentTests.test_the_frozen_set_IS_the_derived_set
Ran 2 tests in 0.303s
OK
```
