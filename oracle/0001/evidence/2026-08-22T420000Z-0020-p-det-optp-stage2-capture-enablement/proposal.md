<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CAPTURE-ENABLEMENT — proposal (not wired)

## Problem (FACT)

Helper `9446361e` wired at `410000Z` gates capture on `GHC_JVM_OPTP_CAPTURE=1`.
Read-only inspection: **no** existing derivation path exports that variable inside
the Nix sandbox. Host `GHC_JVM_OPTP_CAPTURE=1 nix build --impure` does **not**
propagate arbitrary host env into builders. Supervisor subprocess env is
insufficient.

## Hypothesis (falsifiable)

A bounded derivation parameter `optpCaptureBuild ? false` on `native-ghc.nix`,
plus flake output `.#native-ghc-capture` with `optpCaptureBuild = true`, will
export `GHC_JVM_OPTP_CAPTURE=1` in `buildPhase` and the generated Cabal wrapper
heredoc so `e4-host-ghc/bin/ghc` → helper sees env=1 during hp2ps/unlit
configure on **one** supervised NEW-drv build.

Falsifier: capture build completes hp2ps configure failure without
`OptPArgvCapture v1` in package logs (would implicate propagation path, not
argv shape).

## MAP (bounded; not wired)

1. Copy `proposed_native_ghc.nix` over `nix/native-ghc.nix` (adds
   `optpCaptureBuild ? false` only; default off).
2. Insert `proposed_flake_packages.fragment` after existing `native-ghc` output
   (adds `.#native-ghc-capture` only; `.#native-ghc` unchanged).
3. One supervised `nix build .#native-ghc-capture --offline` (NEW drv; not
   `--rebuild zw70mjmv`).
4. Extract `OptPArgvCapture` from hp2ps/unlit logs.
5. **Remove enablement** (revert flake fragment + param; helper capture hook may
   remain env-gated default-off) before semantic fix MAY or AC6.

## Rejected alternative

Unconditional error-only capture in helper (always print `OptPArgvCapture` on
`OptPOutStableError`) would reach sandbox without nix edit but would affect
**every** `.#native-ghc` build until reverted — violates “capture removed before
semantic/AC6” and broadens logging on the default oracle drv.

## MUST NOT

- Rely on supervisor/host `--impure` env for capture
- Leave `.#native-ghc-capture` or default-on capture for AC6
- Semantic fix from capture shape without fresh MAY
- `--rebuild zw70mjmv`, E6/E7, Goal completion, oracle change, push
- Edit `nix/cabal-e1-storedir-wrapper.py` or `nix/optp_out_stable.py` in this slice

## Live diff summary

- `optpCaptureBuild ? false` param; `optpCaptureEnv` let binding
- `export GHC_JVM_OPTP_CAPTURE=1` in buildPhase when true
- Cabal wrapper heredoc: `export GHC_JVM_OPTP_CAPTURE=${optpCaptureEnv}`
- `passthru.optpCaptureBuild` for tests
- Flake: `native-ghc-capture` output only

## Tests

`tests/provenance/test_optp_stage2_capture_enablement.py` — live fail-first;
proposed enables sandbox export when `optpCaptureBuild=true` only.
