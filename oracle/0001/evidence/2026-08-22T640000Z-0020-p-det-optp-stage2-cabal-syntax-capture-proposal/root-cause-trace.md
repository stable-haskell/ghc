<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX — root-cause trace (630000Z wire)

Read-only trace from `630000Z` nix-build.log, live helper `de900dd4`, and
stable-ghc-9.14 / stable-haskell CI recipe (flake-locked SRPs, E1–E5 wrappers).

## FACT (630000Z first realization after install abi-hash wire)

| Item | Value |
|------|--------|
| drv | `idk3w4z8231qfx54jqmadzl5qls1ry9a-ghc-jvm-native-oracle-9.14.drv` |
| incomplete out | `m9cw7y7sjn623jcw4flkmpq5ql0a7hnj-ghc-jvm-native-oracle-9.14` |
| capture env | off |

| Package (stage2 host) | Result |
|-----------------------|--------|
| hp2ps / unlit | Completed |
| base-4.22.0.0 | **Completed** (install) |
| Cabal-syntax-3.17.0.0 | **Failed** `[Cabal-7125]` exit 2 |

Failure context in nix-build.log (FACT):

- `Starting Cabal-syntax-3.17.0.0 (lib)` concurrent with `process-1.6.29.0`
  configure (stage2 host rebuild wave).
- `Building Cabal-syntax-3.17.0.0 (lib)` then Cabal reports `[Cabal-7125]`
  without preceding `OptPOutStableError` or `OptPArgvCapture` lines.
- Earlier stage1/boot passes also show `Completed Cabal-syntax-3.17.0.0 (lib)` —
  failure is on **host** rebuild, not first boot compile.

## FACT (log negatives)

- No `OptPArgvCapture v1` line anywhere in retained `630000Z/nix-build.log`.
- No `OptPOutStableError` in retained log.
- No redacted argv shape for Cabal-syntax failure.

## FACT (CI recipe — unchanged live)

- Host `ghc` → `optp_out_stable.py` → real GHC (`de900dd4`, revision 12).
- Capture gated by `GHC_JVM_OPTP_CAPTURE=1` in helper (`capture_on_error_enabled`).
- Live `native-ghc.nix` / `flake.nix` lack `optpCaptureBuild` / `native-ghc-capture`.

## UNKNOWN

- Whether Cabal-syntax failure is wrapper-mediated or a non-OptP GHC/Cabal fault.
- Exact wrapped `ghc` argv at failure (requires capture enablement).
- Cabal-7125 sub-reason text beyond generic “build process terminated exit 2”
  in retained nix log tail.

## INFERENCE (not capture-blocking)

Cabal-7125 often wraps a subprocess exit 2; capture enablement is the bounded
next step to learn whether `OptPArgvCapture` fires. If falsifier holds (no
capture line), failure may be outside P-DET-OPTP scope.

## Rejected basis

- Reuse 600000Z install `--abi-hash` argv for Cabal-syntax semantic fix
- Infer `--make` / `--abi-hash` / module-leftover shapes without capture
- Host `--impure` capture env (420000Z FACT: insufficient vs in-sandbox export)
