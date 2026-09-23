<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.1-r3-gate INTEGRATE record

**VERDICT:** `coord/verdicts/W1.1-r3-gate-82005431.md` —
`INTEGRATE-WITH-FOLLOW-UPS for tip 82005431`.

**Integration tip (after rebase onto PG-1 master `1c29b9e1`):** `97da0615`
(8 commits; content of `82005431` + `.PHONY` keep-both:
`conformance-mutation-check` / `array-mutation-check` /
`rts-wait-litmus` / `check-rts-conc` / `w1.1-r3-evidence` /
`w1.1-r3-mutation-check`).

**PG-1 first:** landed on master as `4cea8bca`+`1c29b9e1` before this integrate.

## Quoted gate (`make rts-wait-litmus` at `97da0615`)

```
exploration: DEFERRED to W1.1-explore — no exploration self-check; not claiming digests/K
ok HarnessSeamDriver gate layer2
ok rc4 plant 1/400 mutant-detected
ok rc4 correct path 0/400
rc4 correct p_hat(plant)=0.0025 FN-bound<=(1-p_hat)^n=3.674e-01
ok rc4 plain 50/400
ok rc4 global-lock control masked=400/400
Ran 9 tests in 0.719s
OK
GATE_RC=0
```

Full log: `rts-wait-litmus.out` / `gate.out` in this directory.

## Follow-ups before W1.1 complete (do not drop)

- **HG-1:** assert FN bound on correct arm (not only print; unavailable in many runs)
- **HG-3:** M10 release→plain residual needs a **mechanism**, not only measurement
- **HR-4:** reader-order gap (M5 GREEN residual)

Also HG-5 and HG-2/4/6/7/8, HR-6..HR-8, HR-11, HR-12 per verdict.
