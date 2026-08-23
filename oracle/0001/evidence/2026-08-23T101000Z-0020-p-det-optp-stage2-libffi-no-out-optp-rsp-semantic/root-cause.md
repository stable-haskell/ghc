<!-- SPDX-License-Identifier: Apache-2.0 -->
# Root cause: no_out_optp rsp vs approved-shadow gate (FACT)

Source: `100000Z` capture (`42549c4c…`) + static review of `ef999da9…`
`ghc_argv_after_transform` / `approved_shadow_relative_optp`.

## Captured class (FACT)

| Field | Value |
|-------|-------|
| branch | `no_out_optp` order=0 |
| modes | `-c` |
| rsp | 1 |
| `source_dirs_n` | 0 |
| `-optP` `$out` | none |
| failure site | `ghc_argv_after_transform_rsp` |
| gate | `dest_not_under_approved_shadow` |

## Mechanism (FACT)

`d1cc1226` unified rsp rewrite through `approved_shadow_relative_optp`, which
requires `dest_under_approved_shadow(dest, source_dirs)`. With `source_dirs=[]`
(no `-optP` `$out` rewrite), **every** dest fails the first gate — including the
helper's own `cwd/.p-det-optp-out-stable/ghc.*.rsp` materialization.

`writable_rsp_root([], cwd, roots)` correctly selects writable `cwd`; rsp bytes
are written; failure is **only** the shadow-relative rel gate misapplied to a
non-`-optP` rsp class.

## Not this class (FACT)

- H2010 Cabal-syntax `--make` with `h2010_probe=1` and non-empty `source_dirs`
- `-optP` `$out` materialization under approved source-dir shadow
- Pure query passthrough (`is_pure_query_passthrough`)

## Smallest fix (INFERENCE → proposal)

When `source_dirs` is empty at rsp rewrite time, dispatch to
`cwd_local_rsp_relative_optp`: dest must be `is_unique_rsp_path` under
`cwd/SHADOW_DIRNAME`, within `roots`, with store-hash-free rel and bind check.
Non-empty `source_dirs` unchanged (`approved_shadow_relative_optp`).

## H2010 falsifier (FACT)

Stage2 host Cabal-syntax log absent in `4jzinf6…` incomplete out; falsifier
**unevaluated**.
