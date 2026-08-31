<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 019000Z FS1 option-(a) implement → fix permission

**Subject:** uncommitted WT vs `9ab6499`  
(`nix/optp_out_stable.py`, 015/017 provenance tests)  
**Implement package:** `2026-09-01T019000Z-0020-rev49-c3-fs1-source-argv-option-a-implement`  
**Authorizing review:** `2026-09-01T018000Z-0020-rev49-c3-fs1-source-argv-tdd-implement-review`  
**This package:** `2026-09-01T019500Z-0020-rev49-c3-fs1-source-argv-option-a-fix-review`  
**Author:** Moritz Angermann <moritz@zw3rk.com>

## Verdict

**REJECT** — do not commit this production working tree.

Option-(a) basename + `exec_cwd=module_dir` is present and dual-site
Haskell-source tests are green, but the change **regresses FS2 relative
SHADOW `-I`/`-optP` under realistic `$out` optP+include composition**, and
alters the second-site absolutize base beyond the 018 `minimal_permitted_edit`
(apply stabilize *after* re-absolutize against package `cwd`).

`fix_permitted=false`. Rule-14 / build / retry / AC6 / push remain
**false**. `within_018_bound=false`.

## Findings

### [P0] FS1 rebase + abs_base second absolutize destroys FS2 relative SHADOW -I

**Path:** `nix/optp_out_stable.py` (`rebase_relative_path_args` /
`stabilize_out_rooted_haskell_sources` ≈3560–3682; `ghc_argv_after_transform`
≈4051–4058)

Parent tip on argv with `$out`-rooted `.hs` + `-optP$out/include/...` +
`-I$out/include` yields fingerprint-stable relative SHADOW tokens and
`exec_cwd=None` when `rel_base==cwd`:

- `-optP.p-det-optp-out-stable/include/x.h`
- `-I.p-det-optp-out-stable/include`

Working-tree HEAD on the same argv yields:

- `PathSens.hs` with `exec_cwd=$out/lib` (option a — desired for FS1)
- `-optP../../pkg/.p-det-optp-out-stable/include/x.h` (SHADOW prefix lost)
- `-I/abs/.../pkg/.p-det-optp-out-stable/include` (**absolute**; SHADOW
  prefix lost; second absolutize joined the rebased `../` form against
  `abs_base=exec_cwd`)

`absolutize_non_optp_path_args` only preserves values that are exactly
`SHADOW_DIRNAME` or `SHADOW_DIRNAME/...`. Rebase converts those into
`../../pkg/SHADOW/...`, so the second-site pass re-absolutizes `-I` and
regresses the FS2 must-preserve from 018 / 015 design (“FS1 must not
regress FS2”).

Existing 015/017 FS2 preserve tests call
`stabilize_out_rooted_includes_and_outdirs` **in isolation** and therefore
stayed green while the full `ghc_argv_after_transform` compose path broke.

### [P1] Second-site absolutize base changed from package cwd to exec_cwd

**Path:** `nix/optp_out_stable.py` ≈4051–4055

Parent (`9ab6499` ≈3891–3892):

```text
if shadow_exec:
    argv_out = absolutize_non_optp_path_args(result.argv, cwd)
```

HEAD:

```text
abs_base = exec_cwd if exec_cwd is not None else cwd
if shadow_exec:
    argv_out = absolutize_non_optp_path_args(argv_out, abs_base)
```

018 authorized applying FS1 stabilize *after* the existing shadow
re-absolutize, not rewriting that site’s resolution base. Parent comments
state relatives must still resolve from the **original package cwd** when
`exec_cwd` is a shadow root. Switching to `exec_cwd` is a broader contract
change and is what re-absolutizes the rebased non-SHADOW-prefixed `-I`.

### [P2] Composition gap in preserve suite

**Path:** `tests/provenance/test_optp_fs1_source_argv_tdd_017000Z.py`
(`Fs1InvariantPreserveTests.test_fs2_include_still_relative_shadow`);
015 `Fs2PreserveTests`

No full-path test asserts that after option-(a), `-I`/`-optP` tokens that
FS2 rewrote to relative `SHADOW_DIRNAME/...` remain relative SHADOW (not
absolute, not `../`-escaped forms that lose the absolutize early-preserve).

## Bound checks (verified)

| # | Check | Result |
| --- | --- | --- |
| 1 | `$out` abs `.hs`/`.lhs`/`.hsig` → basename + `exec_cwd`=module dir | **PASS** (unit path) |
| 2 | Survives both absolutize sites | **PASS** for `.hs` tokens |
| 3 | Bare-filename early-return preserved | **PASS** |
| 4 | Non-`$out` absolute Haskell sources preserved | **PASS** (absolutize/unit path) |
| 5 | `-package-db` preserved | **PASS** |
| 6 | FS2 `-I` SHADOW behavior preserved | **FAIL** (full compose) |
| 7 | Cabal/find-module cases preserved | **PASS** (017 GHC arms) |
| 8 | Parent `46397aa` failing-first retained | **PASS** |
| 9 | expectedFailure removed; gap tests ordinary green | **PASS** (not weakened invariants themselves) |
| 10 | No option (b); no broader production change | **FAIL** (`abs_base` + destructive rebase) |

## Ambient (non-blocking; not introduced by this change)

- `native-ghc-recipe` red on tip `9ab6499` for LIVE SHA pin drift / tracked
  AUTHORIZED / shadow 3-tuple unpack; FS1 WT identical failure set
  (019000Z note).
- `make check` / `make ready` green after `make hashes` (019000Z logs).
- H1 live closure / AC6 remain false.
- Empty 017 option-a/relative control logs (018 errata) unchanged.

## Decisions

| Question | Decision |
| --- | --- |
| verdict | **REJECT** |
| fix_permitted (commit this WT?) | **false** |
| within_018_bound | **false** |
| option_b / FS2 rewrite / live closure | **false** |
| rule14 / build / retry / ac6 / push | **false** |

## Next permitted action

Repair FS1↔FS2 composition so relative `SHADOW_DIRNAME` `-I`/`-optP` survive
basename/`exec_cwd` option-(a) through both sites (do not keep the
`abs_base=exec_cwd` second-absolutize rewrite unless a fresh review
authorizes it); add a full-path FS1+FS2 composition regression; do not
commit or Rule-14 from this tree.
