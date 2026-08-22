<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE-INSTALL-ABI-HASH — root-cause trace (600000Z capture)

Read-only trace from incomplete out `m2rny7q1…`, live helper `8c4fb4f1`, and
helper/GHC source semantics.

## FACT (preserved capture)

From `600000Z/.../captured/base-install-optp-argv-capture.txt` and
`nix-build.log` (truncated shape tail):

```
OptPArgvCapture v1 modes=--abi-hash leftover=236 rsp=0 n=40 err=missing-source
: -package-env<path> --abi-hash -fbuilding-cabal-package -O -outputdir <path>
… -package-id <id> -XHaskell2010 -XNoImplicitPrelude <mod> <truncated>
```

| Package (m2rny7q1) | OptP |
|--------------------|------|
| hp2ps-0.1-hp2ps | Completed |
| unlit-0.1-unlit | Completed |
| base-4.22.0.0 | `OptPOutStableError` + capture above at **Installing library** |

Macros path under incomplete out:
`stage2/build/host/aarch64-apple-darwin/base-4.22.0.0/build/autogen/cabal_macros.h`

## FACT (probe classification on live helper)

| Predicate | install argv | configure `--make` argv |
|-----------|--------------|-------------------------|
| `is_pure_query_passthrough` | false (module leftovers) | false |
| `is_cabal_library_make_optp_probe` | false (no `--make`) | true |
| `is_cabal_make_optp_probe` | false (no `-no-hs-main`) | false |
| `is_cabal_library_abi_hash_install_optp_probe` | **absent on live** | false |

## FACT (missing-source chain in helper)

Live `transform()` with `$out` `-optP` macros and install capture class:

1. Not pure-query passthrough (`--abi-hash` + bare module tokens).
2. `is_cabal_library_make_optp_probe` → **false** (`--make` absent).
3. `identify_source_dirs(expanded, cwd, out)`:
   - `consume_dyn_flags` leaves **module name tokens** in leftovers.
   - `partition_args` keeps tokens matching `looks_like_an_input`.
   - `guess_target_file(mod, import_paths, cwd)` → `resolve_via_finder`.
   - **Zero hits** → `OptPOutStableError("missing source")` → `err=missing-source`.

## FACT (GHC query semantics — stable-ghc-9.14 / 2c2ebfa8)

`DoAbiHash` is in `QUERY_PASSTHROUGH_TOKENS` only when **no** source-like leftovers
remain after flag parsing (`is_pure_query_passthrough`). Mixed `--abi-hash` +
module targets is not a pure query; GHC may still open `-optP-include` paths
relative to cwd during the install invocation.

## INFERENCE

Cwd-only shadow (same as library `--make` probe) is sufficient: install step needs
`-optP` macro lookup, not `resolve_via_finder` success on 236 module leftovers.

## UNKNOWN

- Full verbatim 40-token expanded argv (shape truncated at `MAX_SHAPE_TOKENS`).
- Whether non-base library packages use identical install `--abi-hash` token set
  without `-XNoImplicitPrelude` (probe requires it per capture tail).
