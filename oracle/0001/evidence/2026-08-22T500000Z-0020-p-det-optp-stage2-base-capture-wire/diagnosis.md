<!-- SPDX-License-Identifier: Apache-2.0 -->
# Base capture realization diagnosis (500000Z)

## Verified outcome

Supervised `.#native-ghc-capture --offline` NEW-drv from corrected tip
`4c79fd6` (drv `d609zj7n…`) failed at stage2 `host:base-4.22.0.0` (builder
exit 2; nix exit 1). **Capture target achieved:** incomplete out
`fn83yaj…` contains `OptPArgvCapture v1` for base.

## Package progression (fn83yaj… stage2 logs)

| Package | Result | OptP note |
|---------|--------|-----------|
| hp2ps-0.1-hp2ps | Completed | no OptPOutStableError (MAKE wire holds) |
| unlit-0.1-unlit | Completed | no OptPOutStableError (MAKE wire holds) |
| base-4.22.0.0 | Failed | OptPOutStableError + OptPArgvCapture |

## Base OptPArgvCapture shape (fact)

```
OptPArgvCapture v1 modes=--make leftover=241 rsp=1 n=40 err=missing-source
```

Distinct from hp2ps/unlit capture (`leftover=18`, `err=no-primary-source`).
Not a basis for generalizing the MAKE probe (`is_cabal_make_optp_probe`).

## Inference

Base stage2 Cabal `--make` invokes GHC with a long argv tail the stable
wrapper rejects as `missing-source` (241 bytes leftover after mode scan).
Separate bounded base semantic proposal required before any wire.

## Post-capture hygiene

Temporary capture enablement removed from live `nix/native-ghc.nix` and
`flake.nix` (restored `33b3e1f4…`). Wired snapshot preserved in
`wired_native_ghc.nix`.
