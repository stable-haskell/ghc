<!-- SPDX-License-Identifier: Apache-2.0 -->
# First realization FAILED (P-DET-OPTP-STAGE2-CONFIGURE)

Supervised first realization from corrected tip `74a45b5` / wire `18b4ba8`.
Helper rev 9 (`857208aa…`) confirmed in incomplete out `m75zq7di`.

## RESULT

| Field | Value |
|-------|-------|
| drv | `zw70mjmvb66g87qq11jyp8xkilvz0ywb-ghc-jvm-native-oracle-9.14` |
| drv hash | `sha256:03ff5ai6mb811kfrjqkqarw4gfmh922r8h97bgjc32qcmpnxs5id` |
| Incomplete out | `/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14` |
| nix-build.log SHA-256 | `8ab77fc1131d71f0e63c2683835f158ab3e6feea3a053db737cd624acbcb8226` |
| Wall | 2386.5 s (~39.8 min) |
| Exit | supervise 1 / nix builder 2 |
| Out-link | absent |
| `--rebuild` | not run |

## Terminal (aggregated)

```
Error: [Cabal-7125]
Failed to build exe:hp2ps from host:hp2ps-0.1-hp2ps. The build process terminated with exit code 2
Failed to build exe:unlit from host:unlit-0.1-unlit. The build process terminated with exit code 2
make: *** [Makefile:728: stage2] Error 1
```

See `captured/cabal-7125-hp2ps-unlit.txt`, `captured/cabal-7125-terminal-tail.txt`.

## Aggregated vs package logs

| pattern | `nix-build.log` | hp2ps package log | unlit package log |
|---------|----------------:|------------------:|------------------:|
| processArgs | 0 | — | — |
| panic | 0 | — | — |
| OptPOutStableError | 0 | 1 (bare) | 1 (bare) |
| OptPArgvShape | 0 | — | — |
| Cabal-7125 | 2 | — | — |

**FACT:** OptP failure banner appears only in per-package cabal logs under
`stage2/logs/`, not in `-L` aggregate (same visibility class as `2i7nbiyx`/`izarymsg`).

### Package log text (exact)

`captured/stage2-cabal-logs/hp2ps-0.1-hp2ps.log` and `unlit-0.1-unlit.log`:

```
Configuring executable 'hp2ps' for hp2ps-0.1...
OptPOutStableError
```

(no `err=no-primary-source` line; bare exception class name only)

## Classification

| Claim | Verdict |
|-------|---------|
| processArgs regression | **NO** (aggregated 0) |
| rev 9 eliminated OptP on actual configure | **NO** (FACT: bare OptPOutStableError) |
| rev 9 matched synthetic wrap-probe basis | **FALSIFIED** (360000Z probe: `err=no-primary-source`; actual: bare banner) |
| STAGE2-CONFIGURE hypothesis satisfied | **NO** |

**INFERENCE:** The cwd-only shadow transform for synthetic optP-only argv did not
cover the **actual** Cabal configure invocation shape. Next work must capture
that invocation forensically — **MUST NOT** broaden from the synthetic probe alone.

## Captured from incomplete out (preserved)

- `captured/stage2-cabal-logs/hp2ps-0.1-hp2ps.log`
- `captured/stage2-cabal-logs/unlit-0.1-unlit.log`
- `captured/incomplete-out-logs/hp2ps-0.1-hp2ps`
- `captured/incomplete-out-logs/unlit-0.1-unlit`

## MUST NOT (standing)

No `--rebuild`. No E6/E7. No Goal 0020 completion. Preserve `m75zq7di`,
`izarymsg`, DX1 untracked. No push.

## Next permitted

Bounded **P-DET-OPTP-STAGE2-ACTUAL-INVOCATION** capture/forensic slice → fresh
proposal → isolated MAY. No live helper edit before MAY.

## Logs

- `nix-build.log` — full supervised capture
- `wrapper.log` — heartbeats + done
- `aborted-preflight.md` — prior ~33s kill (not this realization)
- `measurements.json`, `diagnosis/verified-facts.txt`
