<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-MAKE wire — diagnosis

## Wire (FACT)

- Live helper `nix/optp_out_stable.py` = proposal `40d54cf3…` (460000Z MAY).
- Pre-wire `prev_optp_out_stable.py` = `9446361e…`.
- `nix/native-ghc.nix` unchanged; capture enablement removed; `GHC_JVM_OPTP_CAPTURE` off.

## First realization (FAILED — new failure site)

| Field | Value |
|-------|-------|
| drv | `vbnyvfq6wrkiv18913jyccvlgyp5vakp-ghc-jvm-native-oracle-9.14.drv` |
| drv hash | `sha256:1ni8n6sv2bvckiihhh6a0q5bn7vxlzqal57zd1v7srsbk4a9n163` |
| incomplete out | `/nix/store/0c76rq9sh3xm9qbmgwyyby8m4xdrgbwa-ghc-jvm-native-oracle-9.14` |
| wall | ~1304s |
| exit | nix 1 / builder 2 |
| no out-link | yes |

**RESULT:** stage2 **hp2ps-0.1** and **unlit-0.1** both **Completed** (no
`OptPOutStableError`). Semantic fix **not falsified** for the captured `--make`
class. Terminal failure: **Cabal-7125** on `host:base-4.22.0.0` (exit 2).
**base** package log (`captured/0c76rq9/stage2-cabal-logs/base-4.22.0.0.log`):
Configuring → bare **`OptPOutStableError`** (capture off; no shape line).
hp2ps/unlit logs show full configure/build/install success.

No `--rebuild`. Preserve incomplete out `0c76rq9…` plus `m75zq7di`, `hr4ymp0`,
`izarymsg`, DX1. Next: bounded **base** argv capture proposal (`480000Z`) +
fresh MAY before re-enabling capture.
