<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-MAKE — root-cause trace

Read-only trace from preserved capture (`440000Z`), incomplete outs
(`hr4ymp0`, `m75zq7di`), and live helper `9446361e`.

## FACT (captured shapes)

| Package | modes | leftover | rsp | n | err |
|---------|-------|----------|-----|---|-----|
| hp2ps | `--make` | 18 | 1 | 40 | `no-primary-source` |
| unlit | `--make` | 1 | 1 | 40 | `no-primary-source` |

Both include `-optP-include -optP<macros>`, `-no-hs-main`, `-outputdir`,
`-package-db`, multiple `-i`/`-I`, and Cabal stage2 flags. **Not** the
falsified synthetic probe (`modes=none leftover=0 n=2`).

## FACT (probe classification on live helper)

| Probe | hp2ps capture class | unlit capture class |
|-------|---------------------|---------------------|
| `is_configure_optp_only_probe` | **false** (non-optP tokens) | **false** |
| `is_pure_query_passthrough` | false | false |

rev 9 configure branch **does not apply**. `transform()` calls
`identify_source_dirs`.

## INFERENCE (why `no-primary-source`)

1. `consume_dyn_flags` leaves Cabal `-no-hs-main`, `-XHaskell2010`, etc. in
   leftovers alongside any bare tokens.
2. `partition_args` treats dash-prefixed tokens as inputs because
   `looks_like_an_input` returns true for `m.startswith("-")`.
3. `identify_source_dirs` **skips** every dash-prefixed token except `-`.
4. At Cabal **Configuring** time, bare module/file sources may be absent or
   not yet materialized; skipped flags leave `had_named=False`.
5. Lines 874–875 raise `no primary source directory` → capture
   `err=no-primary-source`.

Synthetic replay (writable temp, no rsp): argv with only
`--make -optP… -no-hs-main` and dash leftovers → **no-primary-source** on live.
Use glued `-iPATH` tokens (rsp-style) so `-i` OPTPREFIX does not leave bare
import paths in leftovers; separate `-i` + path replays **not-source** instead.
Argv with existing `$out/.../*.hs` paths → identify proceeds (writable check
separate).

## INFERENCE (not missing-source on capture)

Capture records `no-primary-source`, not `missing-source` / `not-source` —
consistent with `had_named=False` at configure instant, not failed
`guess_target_file` on a bare path.

## Rejected prior basis

- STAGE2-CONFIGURE rev 9 optP-only probe (360000Z synthetic `modes=none n=2`)
- Host/supervisor env capture without derivation export

## Bounded semantic fix (proposal)

Add `is_cabal_make_optp_probe`: `--make` + `-no-hs-main` + verified `$out`
`-optP` macros; forbid `-c`/`-E`/query modes. Use same cwd-only shadow branch
as configure probe (360000Z CPP `-include` semantics). **Not** QUERY broaden.
**Not** unconditional capture.

See `proposal.md`, `proposed_optp_out_stable.py` (`40d54cf3…`).
