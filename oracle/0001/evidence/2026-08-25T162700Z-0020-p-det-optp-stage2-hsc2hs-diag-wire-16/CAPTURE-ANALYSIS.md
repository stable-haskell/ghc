<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire 16 capture analysis (diagnostic evidence)

Diagnostic wire 16 produced exact OptP hsc2hs traces. This is **not** a
semantic validation of Revisions 36–38. Hashes below are of preserved copies
under `captured/` (byte-identical to
`/nix/store/vf3s0kqn…/hsc2hs-diag/`).

## Artifacts

| File | SHA-256 |
|------|---------|
| `hsc2hs-diag-35497-1787645792323796000-9e6b9f27.json` | `6c7dc6cb587096eccebab249f48041dad558ca7caa6821546ae0c0ff6fd86ccd` |
| `hsc2hs-diag-35497-1787645792318236000-57b1e365.rsp.fail` | `5cf6f2297cc1620a8f0280fd64704a6c02f7c348bc56f031f6bd33617c753ee9` |

Incomplete out:
`/nix/store/vf3s0kqnmcq5gq8wyhx5n40bivz274w8-ghc-jvm-native-oracle-9.14`

Supervision: `done exit=1` wall≈2254s; helper `304a7447…`; parent `737c3a7`.

## FACT — production fields (from JSON)

| Field | Value |
|-------|--------|
| `schema` | `OptPHsc2hsDiag v1` |
| `initial_cwd` | `/nix/store/6qyyjmklz3yi5d4yga0p4a07mp2870i1-source` |
| `branch` / `order` | `h2010_library_make` / `4` |
| `source_dirs` | `[…/hsc2hs-tmp]` only (not package `src`) |
| `exec_cwd` | `…/hsc2hs-tmp` |
| `ghc_returncode` | `1` |
| `orig_rsp_sha256` | `ab6d87fbe8c7fe005e7359de1285f06be330e2830b279914c371482adc0b3a62` |
| `rewritten_rsp_sha256` | `5cf6f229…` (= `.rsp.fail`) |
| Module build flag | `-no-link` (not `-no-hs-main`) |

### Ordered `-i` (input classification)

1. `bare_reset` `-i`
2. `attached` `-isrc/` ← **trailing slash**
3. `attached` `-i…/hsc2hs-tmp`
4. `attached` `-i…/autogen`
5. `attached` `-i…/global-autogen`

### Transformed rsp (relevant)

Preserves `-i` then relative `-isrc/`. Absolutizes `src/Main.hs` to
`…-source/src/Main.hs`. Leaves bare module tokens `C`, `Common`, … unchanged.
Absolute `-i` build/autogen paths unchanged.

## FACT — filesystem

- `initial_cwd/src` exists (`C.hs`, `Main.hs`, …).
- `exec_cwd/src` does **not** exist (`hsc2hs-tmp` only has `.p-det-optp-out-stable`).

## FACT — GHC failure (stderr excerpt)

Configure of `host:hsc2hs` reports GHC-82272 for modules `C`, `Common`,
`CrossCodegen`, `DirectCodegen`, `Flags`, `HSCParser`, `ATTParser`,
`UtilsCodegen`, `Compat.ResponseFile`, `Compat.TempFile`. Not for
`Paths_hsc2hs` (covered by absolute `-i` autogen). See
`hsc2hs-ghc-82272-excerpt.txt`.

## FACT — offline replay of live `absolutize_non_optp_path_args`

On the captured expanded argv with `cwd=initial_cwd`:

- Output retains `-i` + `-isrc/` (relative). Matches `.rsp.fail`.
- If bare `-i` is removed first, `-isrc/` becomes
  `-i/nix/store/6qyyjmkl…-source/src`.
- If input uses `-isrc` (no slash) **with** bare `-i`, shorthand path
  accidentally emits `-i…/src` (same as 161600Z offline Cabal-shape check).

`argv_import_paths` sees `src/` (not `src`). `discover_hs_source_dir(…, "src")`
from `initial_cwd` returns `…-source/src` when asked — but that path is never
applied to the consumed `-isrc/` token.

## Comparison to 161600Z review

| Claim | Wire 16 |
|-------|---------|
| Cabal cwd = package source root | **Confirmed** (`initial_cwd`) |
| Bare `-i` then attached `-isrc`… | **Confirmed**; production token is `-isrc/` |
| `-no-link` | **Confirmed** |
| Rev37/38 semantic no-ops on Cabal shape | **Confirmed** for discover; they do not change this bare-`-i`/`-isrc/` outcome |
| Exact production argv uncaptured | **Superseded** — captured |
| Bare-`-i` consume not claimed as 82272 cause | **Superseded** — see verified cause below |

161600Z offline check used `-isrc` **without** trailing slash, so bare-`-i`
consume still hit `_I_INCLUDE_SHORTHAND_DIRS["-isrc"]` and absolutized. That
replay did **not** match production `-isrc/`.

## Smallest verified cause (no speculation)

`h2010_library_make` sets `exec_cwd` to writable `hsc2hs-tmp`.
`absolutize_non_optp_path_args` treats bare `-i` as a separate flag that
**consumes** the following `-isrc/` token; because `-isrc/` is not a
recognized shorthand and `abs_val` leaves leading-dash values unchanged, the
rewritten rsp still carries **relative** `-isrc/`. After the chdir to
`hsc2hs-tmp`, GHC resolves that path as `hsc2hs-tmp/src/`, which does not
exist, so bare module names fail with GHC-82272 while absolute
`…/src/Main.hs` and absolute `-i` autogen/tmp paths remain usable.

Not claimed as the cause: further `discover_hs_source_dir` revisions (Rev37/38
class). Discover is not the seam that leaves `-isrc/` relative on this argv.

## Decision

1. Record this analysis; preserve capture bytes.
2. Add characterization / fail-first tests for the Cabal-rendered
   bare-`-i` + `-isrc/` seam **before** any fix.
3. **Do not** start wire 17 in this slice.
4. **Do not** apply the bare-`-i` fix until those tests land and the fix is
   an explicit next slice.
5. No Revision 39 discover work.
