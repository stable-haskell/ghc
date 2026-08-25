<!-- SPDX-License-Identifier: Apache-2.0 -->
# 111800Z standing-auth wire 11 — infrastructure-invalid (supervision breach)

**Not semantically valid.** Do not treat build outcome or hand-edited
`launch-verification.json` as evidence.

| Field | Value |
|-------|--------|
| Parent | `c7b6c19` (103500Z semantic; unevaluated) |
| Helper (intended) | `a8dcd96f…` |
| Drv (untrusted) | `y1rarskz29hr0yqrxw97ry4m7sy97a6l-ghc-jvm-native-oracle-9.14.drv` |
| Launch | 2026-08-25T01:53:38Z |

## Supervision breach (FACT)

| Check | Observed |
|-------|----------|
| `supervise.pid` | 95229 (stale) |
| Supervisor alive post-launch | **no** |
| Nix child 95231 alive post-launch | **no** |
| `wrapper.log` / `supervise.stdout` | 469 bytes each; **launch + child_started only** |
| Heartbeat lines | **none** |
| `done exit=` footer | **none** |
| `launch-verification.json` | **hand-promoted** `ok: true` with `note` field; **invalid** |

Launch was backgrounded outside the supervised foreground contract; the
supervisor did not remain alive through the heartbeat window.

## Untrusted diagnostic outcome (FACT, not wire evidence)

`nix-build.stderr.log` (123305 bytes) records an **orphan** nix build that
continued after supervision was lost. It failed at stage2 `libffi-clib` with
`ar: … prep_cif.o: No such file or directory` — **not** the intended 103500Z
hpc-bin falsifier. **Do not** use this log to evaluate 103500Z.

## Semantic wiring (FACT at launch)

Live `flake.nix` has **no** `native-ghc-capture-*` attr. `nix/native-ghc.nix`
has **no** `optpCaptureBuild` / `GHC_JVM_OPTP_CAPTURE`. Recipe was semantic
`.#native-ghc` only.

## Remediation recorded

- Harden `scripts/verify_supervisor_launch.py` audit (forbidden keys, heartbeat,
  done footer).
- Regression tests in `tests/provenance/test_supervisor_launch_verification.py`.
- Mandatory `review-246` window reassessment (51 commits); **no further wires**
  until operator places `review-296` tag.
