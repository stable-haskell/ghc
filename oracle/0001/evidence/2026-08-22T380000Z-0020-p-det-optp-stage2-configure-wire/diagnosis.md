<!-- SPDX-License-Identifier: Apache-2.0 -->
# First realization FAILED (P-DET-OPTP-STAGE2-CONFIGURE)

Supervised first realization from corrected tip `0d72221` / wire `6f81484`.

## RESULT

| Field | Value |
|-------|-------|
| drv | `zw70mjmvb66g87qq11jyp8xkilvz0ywb-ghc-jvm-native-oracle-9.14` |
| drv hash | `sha256:03ff5ai6mb811kfrjqkqarw4gfmh922r8h97bgjc32qcmpnxs5id` |
| nix-build.log SHA-256 | `8ab77fc1131d71f0e63c2683835f158ab3e6feea3a053db737cd624acbcb8226` |
| Incomplete out | `/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14` |
| Wall | 2386.5 s (~39.8 min) |
| Exit | supervise 1 / nix builder 2 |
| Out-link | absent |
| Terminal | Cabal-7125: `exe:hp2ps` + `exe:unlit` exit 2 at stage2 |
| Aggregated log | `processArgs=0`, `OptPOutStableError=0`, `no-primary-source=0` |
| Peak RSS | ~306 MiB (supervisor heartbeat) |

## FACT

Same terminal class as pre-CONFIGURE lifecycle wire (`2i7nbiyx`/`izarymsg`):
stage2 hp2ps+unlit configure failure. No `processArgs` regression in aggregated
log. OptP stderr strings not surfaced in `-L` aggregate — package logs need
forensics (next bounded slice).

## MUST NOT (standing)

No `--rebuild`. No E6/E7. No Goal 0020 completion. Preserve `izarymsg` and
this incomplete out `m75zq7di`. DX1 untracked preserved.

## Logs

- `nix-build.log` — full supervised capture
- `wrapper.log` — heartbeats + done line
