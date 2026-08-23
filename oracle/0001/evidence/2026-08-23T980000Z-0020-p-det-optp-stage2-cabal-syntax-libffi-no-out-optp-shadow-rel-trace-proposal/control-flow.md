<!-- SPDX-License-Identifier: Apache-2.0 -->
# Stage2 libffi no_out_optp → shadow-rel escape control flow (FACT)

Source: committed `970000Z` capture extract + static review of `0b4fe54e…`
`ghc_argv_after_transform` / `approved_shadow_relative_optp`. No runtime
speculation.

## Captured invocation class (FACT, `3a0acac…`)

| Field | Value |
|-------|-------|
| modes | `-c` |
| rsp | 1 (`OptPRspCapture v1`) |
| transform branch | `no_out_optp` order=0 |
| exc | `shadow relative path escapes cwd` |
| `-optP` `$out` files | **none** (branch name) |

## Wrapper control flow (FACT)

```
main()
  ghc_argv_after_transform(user, out, cwd, had_response_file=True)
    transform() → branch no_out_optp
      collect_out_optp_files(expanded, out) == []
      source_dirs = []          ← empty
      rewritten = expanded      ← no -optP rewrite
    writable_rsp_root([], cwd, roots)  → cwd if W_OK else raise
    unique_rsp_path(rsp_root) → …/cwd/.p-det-optp-out-stable/ghc.*.rsp
    approved_shadow_relative_optp(rsp, cwd, [], roots)
      dest_under_approved_shadow(dest, []) → False
      raise OptPOutStableError("shadow relative path escapes cwd")
```

`approved_shadow_relative_optp` has five rejection gates; with `source_dirs=[]`
the **first** gate (`dest_not_under_approved_shadow`) fails before roots/rel
checks.

## Missing discriminator (FACT)

`970000Z` `OptPLibffiTrace` records `branch=no_out_optp` but not:

- failure **site** (`ghc_argv_after_transform_rsp` vs `-optP` rewrite)
- `approved_shadow_relative_optp` **gate** id
- `source_dirs_n=0`

`OptPPathTrace` buffer was empty (no `materialize_one` on this path).

## H2010 falsifier (FACT)

Unchanged: stage2 host Cabal-syntax log absent; falsifier unevaluated.
