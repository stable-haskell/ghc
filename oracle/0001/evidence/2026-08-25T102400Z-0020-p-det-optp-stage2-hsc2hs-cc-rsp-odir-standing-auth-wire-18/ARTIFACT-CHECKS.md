<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire 18 artifact checks (102400Z / recorded 110000Z)

Read-only checks after `done exit=0`. **One successful realization** of
`native-ghc` under Revision 41. **Not** reproducibility proof. **Not** Goal
0020 completion. `artifacts/native-ghc/manifest.json` was **not** rebound.

## Supervision (preserve)

| Record | Interpretation |
|--------|----------------|
| `launch-verification.json` | `ok: true` — valid live launch (supervisor parent of nix; heartbeat; child_started) |
| `wrapper.log` / `supervise.stdout` | `done exit=0 stop=None wall=1880.3s` |
| `launch-verification-complete.json` | `ok: false` / `supervisor_not_alive` — **expected** after exit; does **not** overwrite or invalidate launch evidence |

## Store identity

| Field | Value |
|-------|--------|
| Out | `/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14` |
| Out-link | `.cache/native-ghc-standing-auth-wire-18` → same |
| Drv | `/nix/store/4wma2186y8iigv06dwscv0a2xld4587n-ghc-jvm-native-oracle-9.14.drv` |
| `nix-store -q --hash` | `sha256:1ppavbj533acx7bawvfyk6nsxqa5jxxxmgi3f60a65prxpdzhz5k` |
| Drv file SHA-256 | `91688866b167e5f84bb3987a2656194b18a5a6e4ce49c586221c0ca2ed793c18` |
| NAR closure bytes | `10541356944` |
| References / referrers | 44 / 1 |

## Binaries / smoke

| Check | Result |
|-------|--------|
| `$out/bin/ghc` executable | yes |
| `ghc --numeric-version` | `9.14` |
| `ghc --version` | Stable Haskell Edition 9.14 |
| `$out/bin/ghc` SHA-256 | `d48ea7725e436d3e66f6854d10206024fc43154f0c406e8cb9bfef31fa2c8a7f` |
| Real `hsc2hs` (stage1 host) | present; `hsc2hs version 0.68.10` |
| Compile smoke `putStrLn "wire18-ok"` | stdout `wire18-ok` |
| `e4-host-ghc/bin/optp_out_stable.py` | SHA `84af39af…` matches live Rev41 |

`make oracle-smoke` / `make native-ghc-provenance` remain fail-closed on the
**prior** committed placeholder/stale manifest (`fwm0rr1nq…`); that is
intentional until a deliberate bind + second matching realization.

## No hidden failure

Stderr contains `buildPhase completed` and `fixupPhase completed`. No
`OptPOutStableError`, no `error: build of`, no Cabal-7125 terminal failure.

## Next reproducibility criterion (explicit)

Before wire 19 / AC6 / Goal completion: a **second** supervised offline
realization of the **same** drv/output identity must match
`nix_output_hash` and/or `binary_sha256` recorded in `measurements.json`.
Do not treat this single success as provenance completion.
