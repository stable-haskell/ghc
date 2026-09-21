<!-- SPDX-License-Identifier: Apache-2.0 -->
# W0.9-r2 repair — failing-first / green evidence

## J9R-1 (vec count overflow)

Reproducer (from independent review): inject `vec:2147483648:int32` into
`pos.C1Prim-O1.json`.

| tip | Reader | Main |
|---|---|---|
| parent `1260b556` | accept (`Rep.VEC`) | exit 0, per-binding refusal |
| broken `3c2a072b` / `30755b50` | `NumberFormatException` | **exit 1** + stack trace |
| this repair | `Refused("V8.1: vec count out of range: …")` | exit 3 |

Harness `j9r1VecCountOverflow` asserts typed `Refused` containing `V8.1` for
`2147483648` and a 20-digit count, and boundary `2147483647` reads then
admission-refuses per binding.

## J9R-3 (FE-3)

`Admission.admitBind` stores `Features.unsupportedDeclared(doc.requires())` on
`Check` and routes feature constructs through `needFeature` (consults
`Features.SUPPORTED`). `SUPPORTED` remains the closed implemented set (`Set.of()`
until a later goal wires constructs). `UNSUPPORTED_CONSTRUCT` is total over
`KNOWN \ SUPPORTED`.

**FE-3 claim status:** negotiation path live (unknown → V2.4; known-unsupported
→ per-binding via Features). Do **not** claim every JSTG feature is implemented.

## J9R-2

See `J9R-2-WIRING.md` in this directory.

## J9R-4

`readerValidatorAgreement` runs a real `jstg2.validate` batch over all fixtures
(skipping `INDEX.json` / `PROVENANCE.json`). Validator-clean ⇒ Reader accept;
FE-2/3/5 in-scope negatives ⇒ REFUSE/REFUSE; out-of-scope canary
`V2.4.neg.requires-unsorted.json` ⇒ validator REFUSE / Reader ACCEPT.

## Gate

```text
nix develop --command bash -c 'make jvm && python3 -m unittest discover -s tests/jstg_reader -v'
→ Ran 1 test … OK (after rebuild)
```
