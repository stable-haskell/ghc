<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CAPTURE-ENABLEMENT — adversarial review

Read-only isolated review of sandbox capture enablement proposal
(`420000Z`, **not wired**).

- Live `nix/native-ghc.nix`: SHA-256 `33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae`
- Proposed `proposed_native_ghc.nix`: SHA-256 `e9e2ad48070fbc9a142735c071244a69b935842b6f67ad5c4e0c660867d6e958`
- Helper already wired: `nix/optp_out_stable.py` SHA-256 `9446361ef14993f42492b6dab1417aa0dc6d243e06c580c538a1a0e2fc985c99` (`efee423`)

Base commit `b093e0c` (enablement proposal committed). Capture build **not started**.

## VERDICT

**MAY wire enablement** — copy
`oracle/0001/evidence/2026-08-22T420000Z-0020-p-det-optp-stage2-capture-enablement/proposed_native_ghc.nix`
over `nix/native-ghc.nix` and insert
`proposed_flake_packages.fragment` after existing `.#native-ghc` output only.

`may_wire=true`. `children_active=false`.

## MAY scope

- `optpCaptureBuild ? false` param; `optpCaptureEnv` let; buildPhase conditional export; Cabal shim heredoc export; `passthru.optpCaptureBuild`.
- Flake: add `.#native-ghc-capture` with `optpCaptureBuild = true` only; existing `.#native-ghc` callPackage block unchanged.
- One supervised **NEW-drv** capture build after wire:
  `nix build .#native-ghc-capture --offline`
- **Remove enablement** (revert param/exports + flake fragment; helper hook may remain env-gated default-off) before semantic fix MAY or AC6.
- No `--rebuild` of failed drv `zw70mjmv` until capture succeeds and separate semantic MAY.

## MUST NOT

- Rely on supervisor/host `--impure` env or ephemeral builder env without derivation-internal export.
- Edit `nix/optp_out_stable.py`, `nix/cabal-e1-storedir-wrapper.py`, or unconditional helper capture in this slice.
- Leave `.#native-ghc-capture` wired or default-on capture for AC6 / routine builds.
- Semantic fix from capture shape without fresh proposal+MAY.
- `--rebuild zw70mjmv`, E6, E7, Goal 0020 completion, AC6, `oracle/expected/0001` change, push.
- GC incomplete out `m75zq7di` / `izarymsg` or discard DX1 evidence.
- Start capture build before enablement wire MAY is integrated.

## CHECK summary

| # | Question | Result |
|---|----------|--------|
| 1 | Diff bounded (param + exports + passthru; flake fragment only)? | YES — 24-line unified diff vs live; no wrap/helper edit. |
| 2 | Sandbox reachability to e4-host-ghc helper? | YES — buildPhase export + Cabal shim export; subprocess env inheritance to `optp_out_stable.py`. |
| 3 | Default-off / `.#native-ghc` flake block unchanged? | YES — flake `native-ghc` call unchanged; `optpCaptureBuild` defaults false; empty export when false (drv hash will change vs pre-wire live; capture stays off). |
| 4 | Security (no raw argv in nix; helper-gated redacted line)? | YES — nix only sets env flag; capture remains helper `OptPArgvCapture` on OptPOutStableError when env=1. |
| 5 | MAP + removal before AC6? | YES — one supervised `.#native-ghc-capture`; revert enablement before semantic/AC6. |
| 6 | MUST NOT preserved? | YES — no E6/E7/completion/oracle change; preserve m75zq7di/izarymsg/DX1. |
| 7 | Falsifier documented? | YES — absent `OptPArgvCapture v1` in hp2ps/unlit logs falsifies propagation hypothesis. |

## Falsifiers (post-wire capture build)

- Supervised `.#native-ghc-capture` build fails hp2ps/unlit configure without `OptPArgvCapture v1` in package log.
- Capture shows only synthetic 2-token shape (`modes=none n=2`) without Cabal tokens such as `-outputdir`.

## Protected

Incomplete outs:

- `/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14`
- `/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`

Failed first realization drv: `zw70mjmv…` (do not `--rebuild` until capture + semantic MAY).
