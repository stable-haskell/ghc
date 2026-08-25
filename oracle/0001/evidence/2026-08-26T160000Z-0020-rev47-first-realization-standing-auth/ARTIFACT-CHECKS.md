<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev47 artifact checks (160000Z / recorded 231800Z)

Read-only checks after `done exit=0`. **One successful realization** of
`native-ghc` under Revision 47. **Not** reproducibility proof. **Not** Goal
0020 completion. `artifacts/native-ghc/manifest.json` was **not** rebound.

## Supervision (preserve)

| Record | Interpretation |
|--------|----------------|
| `launch-verification.json` | `ok: true` — valid live launch |
| `wrapper.log` / `supervise.stdout` | `done exit=0 stop=None wall=2241.7s` |
| `launch-verification-complete.json` | `ok: false` / `supervisor_not_alive` — **expected** after exit |

## Store identity

| Field | Value |
|-------|--------|
| Out | `/nix/store/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14` |
| Out-link | `.cache/native-ghc-standing-auth-rev47-first` → same |
| Drv | `/nix/store/4q5aj1ps08fs65r8pgq6d52lf8jsgjzc-ghc-jvm-native-oracle-9.14.drv` |
| `nix-store -q --hash` | `sha256:172nmfw9l2s3sz7yl1ana46s8zvb4slrj3s2hc2pl9qj9dqjrpxw` |
| Drv file SHA-256 | `88d2eb0c229caf1a13c071792649aff7101ad6a84efd84496f10a4fe3adb47f4` |
| NAR closure bytes | `6744483168` |
| References / referrers | 44 / 1 |
| `nix-store --check-validity` | pass |

## Binaries / smoke

| Check | Result |
|-------|--------|
| `$out/bin/ghc` executable | yes |
| `ghc --numeric-version` | `9.14` |
| `ghc --version` | Stable Haskell Edition 9.14 |
| `$out/bin/ghc` SHA-256 | `87f81d5627f8af89a2e0fb6a9a35b8302440b73095496ec3558d6d20edafa10c` |
| Real `hsc2hs` (stage1 host) | present; `hsc2hs version 0.68.10` |
| Compile smoke with stage2 host `package.conf.d` | stdout `rev47-ok` |
| `e4-host-ghc/bin/optp_out_stable.py` | SHA `799e680d…` matches live Rev47 |

`make native-ghc-provenance` passes manifest **contract** tests; manifest still
points elsewhere (intentional). `make oracle-smoke` fails fail-closed until
deliberate bind + reproducibility proof.

## Production clearance (log + out)

| Class | Cleared |
|-------|---------|
| Rev43 `build/include` | yes |
| Rev44 `build/lib/include` | yes |
| Rev45 `stage2/src/.../lib/include` | yes |
| Rev46 package dist `build/` `.h` | yes (`HsDirectoryConfig.h`) |
| Rev47 package dist `build/` `*.hs-incl` | yes (20 at real `ghc-9.14/build/`) |
| `host:ghc-9.14` | Completed |
| `ghc-bin-9.14` | Completed |
| `haddock-2.33.0` | Completed |

## Warnings (not hidden)

Stderr contains **100** `warning:` lines (configure macros, cabal index-state,
libffi CFLAGS, package description). No `builder failed`, no
`OptPOutStableError`, no `error: build of`, no `may not be deterministic`.

## Next reproducibility criterion

Before AC6 / Goal completion: **one** supervised offline same-drv
`nix-build --check` authorized by 163500Z review; compare per wire-19
protocol. **Not wire 20.**
