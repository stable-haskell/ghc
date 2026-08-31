<!-- SPDX-License-Identifier: Apache-2.0 -->
# FS1 option-(a) implement (019000Z)

Minimal production edit authorized by
`2026-09-01T018000Z-0020-rev49-c3-fs1-source-argv-tdd-implement-review`
(`implementation_permitted=true`, option **(a)** only).

## Change

`nix/optp_out_stable.py` (live helper SHA
`e4110479771feb5855eec7612e8a4403df0ee1937b6c6ad40d5398f5c5d44715`):

- `stabilize_out_rooted_haskell_sources`: `$out`-rooted absolute
  `.hs`/`.lhs`/`.hsig` → relative basename; `exec_cwd` = unique module dir.
- `rebase_relative_path_args`: retarget relative path-valued flags when
  `exec_cwd` switches (keeps FS2 relative SHADOW `-I`/`-optP` resolving).
- Wired after FS2 stabilize in `transform` and again after shadow
  re-absolutize in `ghc_argv_after_transform` (second site keeps package
  `cwd`; FS1 may set `exec_cwd` to the module dir).

## Compose repair (post-019500Z REJECT)

019500Z rejected the first WT: rebase + `abs_base=exec_cwd` destroyed FS2
relative SHADOW `-I`/`-optP`. Repair: keep second absolutize on package
`cwd`; do not rebase `SHADOW_DIRNAME/...` tokens; `ensure_shadow_link_at`
so module `exec_cwd` still resolves them; add full-path composition
regression in 017.

## Bound

- Option **(a)** only — option (b) stable abs prefix not applied.
- Preserve: bare-filename early-return; non-`$out` absolute Haskell sources;
  `-package-db`; FS2 `-I` SHADOW; Cabal/find-module cases.
- No Rule-14 / Nix oracle build / AC6 / push from this package alone.

## Tests

- Parent failing-first retained (`46397aa`) in 017.
- 017 pre-FS1 gap tests → ordinary post-fix greens.
- 015 aspirational `expectedFailure` markers removed → post-fix greens.
- FS2 / simple-include preserve suite green.

## Gates

- Narrow unittest: OK (37).
- `make check`: OK.
- `make ready`: OK.
- `native-ghc-recipe`: ambient red identical to tip `9ab6499` (LIVE SHA pin
  drift + tracked AUTHORIZED + shadow 3-tuple unpack); FS1 modules green
  inside the collection. See `serial-gates/native-ghc-recipe-ambient-note.txt`.
