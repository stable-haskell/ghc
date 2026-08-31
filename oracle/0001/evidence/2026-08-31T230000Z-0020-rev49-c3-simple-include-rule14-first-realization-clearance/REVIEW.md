<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 230000Z Goal 0020 Rule-14 first-realization clearance (post-ccb6551)

## Ask

Decide whether to open `build_permitted`, `retry_permitted`, and
`rule14_permitted` for **exactly one** Goal 0020 production attempt after
HEAD `ccb655165d6bf59bdeb97162966cded3839b242d`, using the committed minimal
`$out/include` materialize fix.

Critical bound: the fix changes the derivation. `nix-build r85x55a0… --check`
does **not** evaluate the committed fix. The only attempt that uses the fix
is a **first realization** of NEW drv
`/nix/store/rjvmwlzf7cmcp0vkvjpvmmf03v25k644-ghc-jvm-native-oracle-9.14.drv`
(e.g. `nix build .#native-ghc` under Rule-14 caps).

Keep `ac6=false` and `push=false` always. Do not authorize `--check` of the
old drv as “using the fix,” broadened materialize, force-push, or AC edits.

## Independent checks (this review)

| Check | Result |
| --- | --- |
| HEAD | `ccb6551` — author/committer `Moritz Angermann <moritz@zw3rk.com>`; no Co-authored-by / generated-by / Cursor trailers |
| Commit content | Exact `$out/include` materialize via existing `materialize_include_tree` (220000Z ACCEPT-WITH-ERRATA) |
| Live `optp_out_stable.py` SHA256 | `fce016347af7b97e287c21b352f67c3b1c383095e56aab2f7d325c385c64b8c2` ≠ 110000Z `7057f63e…` |
| Flake eval `.#native-ghc` | NEW drv `rjvmwlzf7c…`; NEW out `6i4sqadh…` **absent** |
| OLD baseline | drv `r85x55a0…` / out `hm27f8b1…` present; OLD embeds different optp store path `dls9binq…` |
| Post-commit gates | `/tmp/ghc-jvm-post-ccb6551-gates/` `make check` + `make ready` green (EXIT 0 text present) |
| Review gate | `review-546`; 36 commits since; not due |
| Concurrent native-oracle builds | none observed |
| Prior 220000Z permissions | `build`/`retry`/`rule14` left false until post-commit clearance (this package) |

## Verdict

**ACCEPT-WITH-ERRATA** — open all three permission bits for **one** supervised
first realization of NEW drv `rjvmwlzf7c…` only.

- `build_permitted`: **true**
- `retry_permitted`: **true**
- `rule14_permitted`: **true**
- `launch_permitted`: **true**
- `ac6`: **false**
- `push`: **false**

AGENTS.md Rule-14 standing operator authorization exists but does **not**
override the need for this fresh clearance; this review supplies it.

## Errata (non-blocking for this one attempt)

1. **F2 package-db residual remains open** (220000Z): exact `$out/include`
   materialize does not cure package-db / non-`$out` absolute `-I` UsageFile
   instances. First realization must not claim that class closed.
2. Working tree may show dirty `docs/progress/index.html` and untracked
   historical evidence dirs; neither is a `native-ghc.nix` input. Do not treat
   dirty-tree path-info warnings as AC6 or as nix-input drift of the NEW drv.
3. First-realization success alone is **not** reproducibility / AC6; same-drv
   `--check` of the NEW drv (when out exists) requires a **separate** package
   and clearance. Never use OLD `r85x55a0 --check` as evaluation of this fix.
