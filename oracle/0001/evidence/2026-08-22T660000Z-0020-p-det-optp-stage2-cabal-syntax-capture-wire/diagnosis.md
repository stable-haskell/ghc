<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-syntax capture realization (660000Z)

## Verified outcome (FACT)

Supervised `.#native-ghc-capture --offline` NEW-drv `s4wx9swh…` (~1974s;
nix exit 1) reached stage2 **host** `Cabal-syntax-3.17.0.0` after
`base-4.22.0.0` Completed. Incomplete out `bql5hykw…`. **Capture target
achieved** in package log (not parent `nix-build.log`).

```
OptPOutStableError
OptPArgvCapture v1 modes=--make leftover=140 rsp=1 n=40 err=other
: -package-env<path> --make -fbuilding-cabal-package -O -outputdir <path>
  … -optP-include -optP<macros> … -package-id <truncated>
```

## Package progression (stage2 host)

| Package | Result |
|---------|--------|
| base-4.22.0.0 | Completed |
| Cabal-syntax-3.17.0.0 | Failed `[Cabal-7125]` exit 2 |

## Distinction from prior captures (FACT)

| Capture | Site | modes | leftover | rsp | err |
|---------|------|-------|----------|-----|-----|
| fn83yaj configure | configure | `--make` | 241 | 0 | missing-source |
| m2rny7q1 base install | install | `--abi-hash` | 236 | 0 | missing-source |
| **bql5hykw Cabal-syntax** | **stage2 host configure/make** | **`--make`** | **140** | **1** | **other** |

## Log routing (FACT / INFERENCE)

- **FACT:** Parent `nix-build.log` has zero `OptPArgvCapture` /
  `OptPOutStableError` lines.
- **FACT:** `stage2/logs/host/.../Cabal-syntax-3.17.0.0` contains both lines.
- **INFERENCE:** Cabal package logs are the authoritative capture site for
  this failure; parent nix tee alone is insufficient.

## Diagnosis status

**Verified:** stage2 host Cabal-syntax failure is a `--make` Cabal package
build invocation with `err=other` (140-byte leftover, rsp file present), not
the wired `is_cabal_library_abi_hash_install_optp_probe` path and not
`missing-source`.

**Not yet known:** which argv tail bytes the stable wrapper rejects for this
`--make` probe with `err=other`; whether a bounded semantic rule exists
without guessing. Requires separate proposal + MAY.

## Hygiene

Temporary capture enablement removed from live `nix/native-ghc.nix` and
`flake.nix` (restored `33b3e1f4…` / `da4f6fc3…`). Helper `de900dd4…`
unchanged. Wired snapshot in `wired_native_ghc.nix`.

## Unknowns

- Full untruncated argv tail (`-package-id <truncated>` in capture line).
- Whether `rsp=1` indicates a response-file expansion path distinct from
  fn83yaj configure capture.

## Preserved outputs

- `nix-build.log`, `wrapper.log`, `supervise_nix_build.py`
- `captured/cabal-syntax-optp-argv-capture.txt`
- `captured/bql5hykw/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0`
- Incomplete store out `bql5hykw…` (not rebuilt)
