<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE — root-cause trace (capture prerequisite)

Read-only trace from incomplete out `0c76rq9` (`470000Z` first realization),
live helper `40d54cf3`, and helper source.

## FACT (preserved package logs)

Copied from
`/nix/store/0c76rq9…/stage2/logs/host/aarch64-apple-darwin/`:

| Log | Outcome |
|-----|---------|
| `hp2ps-0.1-hp2ps.log` | Configuring → Building → Installing (complete) |
| `unlit-0.1-unlit.log` | Configuring → Building → Installing (complete) |
| `base-4.22.0.0.log` | Configuring → **`OptPOutStableError`** (bare; capture off) |

## FACT (MAKE probe classification)

`is_cabal_make_optp_probe` requires `--make`, `-no-hs-main`, and verified `$out`
`-optP` macros. hp2ps/unlit stage2 exe builds matched (440000Z capture class);
base is a **library** configure/build path and is **outside** that predicate on
live helper.

## INFERENCE (why base still fails)

1. base configure invokes wrapped `ghc` with `$out` `-optP` macros (autogen
   `cabal_macros.h` present under `base-4.22.0.0/build/autogen/`).
2. `is_cabal_make_optp_probe` → **false** for base argv class.
3. `transform()` → `identify_source_dirs` (or other fail-closed path).
4. Helper prints bare `OptPOutStableError` to stderr (no `OptPArgvCapture` —
   `GHC_JVM_OPTP_CAPTURE` unset).

Exact argv tokens **unknown** until bounded capture enablement + NEW-drv build.

## Rejected basis

- Generalize `is_cabal_make_optp_probe` to cover base (violates bounded MAKE fix)
- hp2ps/unlit `modes=--make leftover=18/1` shapes as base semantic basis
- Synthetic optP-only configure probe (`modes=none n=2`)

## Bounded next step (proposal only)

Re-enable `420000Z` capture enablement for **one** supervised `.#native-ghc-capture`
NEW-drv build on helper `40d54cf3`; extract base `OptPArgvCapture`; remove
enablement before base semantic MAY.
