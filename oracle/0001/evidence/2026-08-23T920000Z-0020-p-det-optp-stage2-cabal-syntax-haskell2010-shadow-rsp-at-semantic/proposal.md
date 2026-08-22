<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 shadow-rsp @ acceptance proposal (920000Z, not wired)

## Gap (FACT, 910000Z review)

`900000Z` `main()` rejects any `@` token not starting with `@.p-det-optp-out-stable`.
Sibling-shadow H2010 emits `@../../…/build/.p-det-optp-out-stable/ghc.*.rsp` →
`original response file would be forwarded` even after rsp is created under
writable `shadow_root`.

## Smallest fix (Revision 21)

| Function | Role |
|----------|------|
| `approved_shadow_relative_at_token` | Shared validator: exact `expected_dest_real` from this invocation; reuses `approved_shadow_relative_optp` + `is_unique_rsp_path` + regular-file check |
| `assert_no_foreign_rsp_forward` | `main()` gate: exactly one `@` and one created `ghc.*.rsp`; validate binding |
| `ghc_argv_after_transform` | Returns `(argv, source_dirs)`; self-validates `@` before return |

Rejects: arbitrary traversal, absolute/cross-root, symlink dest, stale/foreign rsp,
non-`ghc.*` names, store-hash components, missing files, tokens not from this transform.

## Combined stack (wire scope when authorized)

`47d14740` shadow-relative `-optP` + `838c2902` shadow rsp placement + `d1cc1226` `@` acceptance.

## Falsifier

Host Cabal-syntax compiles modules; no `OptPOutStableError`; `-optP` and `@` resolve
under approved shadow subtree.

## MUST NOT

Wire before fresh `930000Z` MAY; prior `910000Z` MAY alone; capture on wire; push.
