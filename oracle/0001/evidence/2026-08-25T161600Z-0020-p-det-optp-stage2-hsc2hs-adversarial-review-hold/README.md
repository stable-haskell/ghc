<!-- SPDX-License-Identifier: Apache-2.0 -->
# 161600Z — Adversarial review result + Goal 0020 decision (hsc2hs hold)

Fresh read-only adversarial review after Revisions 37 and 38 were both
production-falsified on the same `host:hsc2hs` GHC-82272 class (wires 14–15).

This directory records the review outcome and governor decision. It is not an
oracle, not an expected-result freeze, and not a helper wire.

## Scope reviewed

| Item | Value |
|------|--------|
| Parent evidence | 155200Z wire-15 post / interface map; 143500Z; 131500Z |
| Production outs | `794y7zb9…` (wire 15), `yjjfbykk…` (wire 14), `w1z4x3mw…` (wire 13) |
| Live helper | `dad2c192…` (Revision 38) at `6037bab` / prior `0be3306` |
| Cabal source pin | `.cache/ghc-native/.../Cabal-3.17.0.1/.../Program/GHC.hs` |

## Verified findings (FACT / VERIFIED)

1. **Cabal sets initial GHC cwd to the local hsc2hs package source root**, via
   `useWorkingDir` / `setupWorkingDir` / `mbWorkDirLBI` /
   `programInvocationCwd` in `ghcInvocation` — **not** `hsc2hs-tmp`.
   Cite: `Distribution.Simple.Program.GHC.ghcInvocation` →
   `programInvocationCwd mbWorkDir … (renderGhcOptions …)`.

2. **Cabal renders import paths as:** bare `-i` when
   `ghcOptSourcePathClear`, then attached `-i` ++ dir for each
   `ghcOptSourcePath` entry (`renderGhcOptions` lines ~850–851). For hsc2hs
   that is the shape: bare `-i` (reset), then attached `-isrc`,
   `-i<build-target>`, `-i<autogen>`.

3. **Production module build uses `-no-link`** (`ghcOptNoLink`), not the
   `-no-hs-main` token manufactured by Rev37/38 offline tests.

4. **Rev37/38 tests manufacture separate `-i` values** (and often relative
   `*-source/src` or bare `*-source` roots) that are **not** the
   Cabal-rendered source-backed attached sequence above.

5. **Offline check (this evidence):** on the Cabal-rendered source-backed
   shape with cwd = `/nix/store/6qyyjmkl…-source`, Revisions 36, 37, and 38
   `absolutize_non_optp_path_args` produce the **same** relevant `-i` output.
   Therefore Rev37/38 were **semantic no-ops** on that shape.

6. **Still uncaptured in production:** exact expanded input argv, transformed
   output argv, branch/order, `source_dirs`, `exec_cwd`, and final ordered
   `-i` sequence (bare-reset vs attached classification). Capture remains off
   on the semantic path.

## Independent bug (do **not** claim causes GHC-82272)

`absolutize_non_optp_path_args` treats bare `-i` as a separate flag that
**consumes the following argv token as its value**. On Cabal’s render
(`-i`, `-isrc`, …) this consumes `-isrc` instead of preserving bare reset
then processing attached `-isrc`.

- Fix **separately**, with Cabal-rendered positive/boundary characterization.
- **Do not** claim this bug causes production GHC-82272.
- **Do not** fold this into another `discover_hs_source_dir` revision.

### Errata (wire 16 capture — 170000Z)

**Superseded** by
`2026-08-25T162700Z-0020-p-det-optp-stage2-hsc2hs-diag-wire-16/CAPTURE-ANALYSIS.md`
without erasing the pre-trace hold above.

Production token is attached **`-isrc/`** (trailing slash). Offline 161600Z
Cabal-shape check used **`-isrc`** (no slash), which still hits the
`-isrc` shorthand map when consumed and therefore did not reproduce the
production failure. With the exact capture, bare-`-i` consume of `-isrc/`
plus `h2010_library_make` `exec_cwd=hsc2hs-tmp` is the **smallest verified
cause** of the observed GHC-82272. Discover revisions remain non-causal.

## Package-only diagnostic attempt (161600Z)

First attempt: preserved package-only hsc2hs Cabal/Setup replay with high
verbosity to expose `GHC response file arguments:`
(`runGHCWithResponseFile` → `infoNoWrap`).

| Result | Detail |
|--------|--------|
| Status | **Not achieved** |
| Reason | Incomplete-out package tree is nixbld-owned / read-only; copy of
  `hsc2hs-0.68.10-hsc2hs` failed on nested OptP marker paths (`Permission
  denied`). No stage2 `cabal` binary in the incomplete out; host
  `cabal-install-3.17.0.1` alone cannot reconstitute the full stage2
  project/`setup-config` context without a broader rebuild. |
| Full native build | **Not run** (forbidden under hold) |

Fallback (authorized only after this hold’s next diagnostic step is chosen):
opt-in diagnostic capture **scoped to hsc2hs**, recording: initial cwd,
branch/order, exact expanded input, `source_dirs`, transformed output,
`exec_cwd`, original/rewritten rsp hashes, ordered bare-reset vs attached
`-i` classification, real GHC return code, and preserve rewritten rsp on
failure.

## Governor decision

1. **Do not** make another source-discovery helper fix (no Revision 39
   discover work).
2. **Do not** launch wire 16.
3. **Keep adversarial hold** until an exact production trace exists.
4. Correct invalid production claims in 131500Z / 143500Z docs **without
   erasing provenance** (add superseding errata).
5. Update Goal 0020 completion record + progress HTML to the hold + next
   diagnostic.
6. Independent bare `-i` consume bug: characterize/fix in a **separate**
   slice later; not claimed as the GHC-82272 cause.

## Related paths

- Prior hold: `2026-08-25T155200Z-…-wire-15-post/`
- Wire 15: `2026-08-25T144500Z-…-standing-auth-wire-15/`
- Cabal cite: `.cache/ghc-native/src/_build/stage2/src/Cabal-3.17.0.1/src/Distribution/Simple/Program/GHC.hs`
