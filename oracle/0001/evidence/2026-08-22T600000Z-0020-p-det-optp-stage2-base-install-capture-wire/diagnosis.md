<!-- SPDX-License-Identifier: Apache-2.0 -->
# Base install-step capture realization (600000Z)

## Verified outcome (FACT)

Supervised `.#native-ghc-capture --offline` NEW-drv `m5m5l0wn…` (~1994s;
nix exit 1) reached base **install** after 241/241 modules compiled.
Incomplete out `m2rny7q1…`. **Capture target achieved.**

```
OptPArgvCapture v1 modes=--abi-hash leftover=236 rsp=0 n=40 err=missing-source
: -package-env<path> --abi-hash -fbuilding-cabal-package -O -outputdir <path>
```

## Package progression

| Package | Result |
|---------|--------|
| hp2ps-0.1-hp2ps | Completed |
| unlit-0.1-unlit | Completed |
| base-4.22.0.0 | Failed at **Installing library** (after 241 modules) |

## Distinction from prior captures (FACT)

| Capture | Site | modes | leftover | err |
|---------|------|-------|----------|-----|
| fn83yaj configure | configure | `--make` | 241 | missing-source |
| pgcg3a3n (no capture) | install | unknown | — | bare OptPOutStableError |
| **m2rny7q1 install** | **install** | **`--abi-hash`** | **236** | **missing-source** |

Configure-time `--make` argv (fn83yaj) is **not** the failing install invocation.

## Diagnosis status

**Verified:** install-step failure is an `--abi-hash` Cabal package build
invocation with `missing-source` (236-byte leftover), not the wired
`is_cabal_library_make_optp_probe` path.

**Not yet known:** which argv tail bytes the stable wrapper rejects for
`--abi-hash` install probes; whether a bounded install-step semantic rule
exists without guessing. Requires separate proposal + MAY.

## Hygiene

Temporary capture enablement removed from live `nix/native-ghc.nix` and
`flake.nix` (restored `33b3e1f4…` / `da4f6fc3…`). Wired snapshot in
`wired_native_ghc.nix`.
