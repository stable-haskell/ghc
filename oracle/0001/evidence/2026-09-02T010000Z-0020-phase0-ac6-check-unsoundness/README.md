<!-- SPDX-License-Identifier: Apache-2.0 -->
# Phase 0: same-drv `nix-build --check` is an unsound AC6 instrument (aarch64-darwin)

Adopts, into `oracle/0001/evidence/`, the diagnostic results produced under
`agent-scratch/2026-09-02-phase0-selfref/` and
`agent-scratch/2026-09-02-phase0-usagefile/` while executing
`agent-scratch/2026-09-02-reproducibility-recovery-plan/PLAN.md` §4
"Phase 0 — Prove the mechanism on a 5-second proxy". Those `agent-scratch/`
originals (including their `CONCLUSION.json`, with `errata` sections closed
by an independent reviewer) are left in place unchanged; this package
**copies**, it does not move-and-delete, per this commit's adoption brief.

The corresponding Nix fixtures are committed at `nix/phase0-selfref-probe.nix`
(probes A-D below) and `nix/phase0-usagefile-probe.nix` (probe E below),
following the `nix/d9c-attribution-probe-stimulus.nix` pattern: small,
self-contained, evaluable directly (`nix eval --impure -f nix/phase0-*.nix
<attr>.drvPath`), rev-pinned to the historical commit
(`cd042a5e8ca24b0887111306800996e7c655f915`) they were run against rather
than a moving `HEAD`. `tests/provenance/test_phase0_ac6_check_unsoundness_recipe.py`
pins both the fixture recipe text and the four results recorded below so
neither can silently drift.

One deliberate departure from the `d9c-attribution-probe-stimulus.nix`
pattern: that fixture is wired into `flake.nix`
(`d9c-attribution-probe-stimulus = pkgs.callPackage ./nix/d9c-attribution-probe-stimulus.nix { };`).
These two fixtures are **not** added to `flake.nix`. `flake.nix` is also
where `packages.<system>.native-ghc` is defined, and this commit's hard gate
is that adopting this evidence must not change `native-ghc.drvPath`; leaving
`flake.nix` untouched removes that risk by construction rather than relying
on an argument that an unrelated sibling attribute is inert. The fixtures
stay fully self-contained and evaluable without it (`nix eval --impure -f
nix/phase0-*.nix <attr>`), which is the property that actually matters for
"keep them evaluable and self-contained."

## Package layout

One package, two subdirectories — `selfref/` and `usagefile/` — matching the
two `agent-scratch/` source directories one-for-one (they were produced by
two separate concurrent agents covering disjoint probes of the same PLAN.md
§4 Phase 0 experiment: `selfref/` = probes A-D over the `selfref` and
`selfref-nonce` fixtures; `usagefile/` = probe E over the `ghc-usagefile`
fixture). Splitting into two top-level packages was considered and rejected:
the four results below are one finding (AC6's same-drv `--check` clause is
unsound on this host), and a reader needs both subdirectories side by side to
see that the `selfref` mechanism and the `ghc-usagefile`/GHC-specific
mechanism are the same Nix-level cause manifesting in two different file
formats. Each subdirectory keeps its source `CONCLUSION.json` verbatim (own
FACT/INFERENCE/HYPOTHESIS labels per `INV-TEST-002`) plus its own `logs/` and
`evidence/` (raw captured artifacts, including the `.check`-build `M.hi`
binaries that a Nix GC could otherwise reclaim before being read).

Gate evidence for this commit (`make check` / `make ready` after `make
hashes`) is a separate package,
`oracle/0001/evidence/2026-09-02T020000Z-0020-phase0-adoption-post-hash-nix-gates/`,
following the `2026-09-01T057000Z-0020-rev49-post-hash-nix-gates` precedent —
gate logs for a staged commit are a distinct artifact from the diagnostic
finding itself and that precedent already establishes the convention of
keeping them apart.

## The four results (`INV-TEST-002` labels)

All four are **FACT**: each is a value read directly from a command's stdout,
a store query, or a file's bytes, captured in the `logs/`/`evidence/`
subdirectories cited, independently reproduced in most cases a second time
by the errata-closure reviewer (see each source `CONCLUSION.json`'s
`errata` block). None is re-run by this adoption; see PLAN.md's Phase 0
"Authorization" clause and this commit's brief ("already independently
verified — do not re-run the builds").

1. **`selfref`: A ≡ C at the same store path.** First realization (A) and
   delete-and-rebuild (C) both land at
   `/nix/store/68lbxarcpxlkd481x5fjap54pacdman8-selfref-hash-probe` with
   identical `narHash sha256-U1Fez6itMvr9Q9y9gCMWijz+TymTGdrM27U4EgtqGjg=`
   (byte-for-byte reproduction; `selfref/CONCLUSION.json`
   `probe_C_delete_and_rebuild_selfref.A_equals_C`). Same-drv `nix-build
   --check` on that path (B) instead **fails**, `exit 1`, `"...may not be
   deterministic..."`, with `.check/path.sha256` =
   `17328a67d536bc0a6255d7a860a48a73c785023eb1e413c72524abd9873f33aa` — the
   sha256 of the **scratch**
   path's bytes, not the canonical path Nix rewrote `path.txt` to after the
   build. This stale value was recomputed three independent ways and all
   three agree: (i) the builder's own `sha256sum` inside the sandbox
   (`selfref/logs/B4-check-path.sha256.content.txt`); (ii) `sha256sum` of
   the (canonical, post-rewrite) `path.txt` bytes on disk, which differs from
   (i) — the mismatch signature itself
   (`selfref/logs/B5-sha256sum-of-check-pathtxt.txt`); (iii) an independent
   forward computation of Nix's own scratch-path formula
   (`makeStorePath("rewrite:<drv>:<declared-out>", ...)`, replicated from
   this repo's own `nix/tool_paths_out_normalize.py::make_fallback_scratch`)
   against the recorded `.drv` and declared-out paths, which reproduces both
   the scratch path
   (`/nix/store/9kj72lmy9dx9r648pmhi69g0rwn7jxhd-selfref-hash-probe`) and its
   sha256 exactly (`selfref/CONCLUSION.json`
   `errata.S3_independent_scratch_path_recomputation`;
   `selfref/evidence/S3-recompute-scratch-path.py` +
   `S3-recompute-scratch-path.out`).

2. **`selfref-nonce`: A vs C differ in `nonce.txt` only.** Same three files
   (`path.txt`, `path.sha256`, `nonce.txt`) both realizations; `path.txt` and
   `path.sha256` are byte-identical across A and C (same canonical path, same
   hash of it); only `nonce.txt` (`$NIX_BUILD_TOP`, a fresh
   `/nix/var/nix/builds/nix-<pid>-<rand>` per realization) differs
   (`selfref/CONCLUSION.json`
   `probe_D_selfref_nonce_delete_and_rebuild.files_differing_A_vs_C`). This
   is the trivial proxy for the "build-dir
   nonce residue" class PLAN.md §3.2 already measured directly in the
   protected native-GHC oracle output (152 files under `stage1/`+`stage2/`,
   0 elsewhere).

3. **`ghc-usagefile`: E1 ≡ E3 byte-identical; under `--check` (E2) seven of
   nine printed `--show-iface` hash fields still agree.** First realization
   (E1) and delete-and-rebuild (E3) produce byte-identical `M.hi`
   (`sha256 7b53f7c412cc41a94603b99b4a25f9bef5518af093801e62f8c867917815765d`,
   `narHash` equal) and byte-identical `M.hi.txt`
   (`usagefile/CONCLUSION.json` `E3_delete_and_rebuild.byte_identical`).
   Same-drv `--check` (E2) instead fails (`exit 1`, the same
   `"...may not be deterministic..."` signature) and its `M.hi` differs from
   E1's in exactly two of the nine `--show-iface` hash fields — **interface
   hash** and **flag hash** — while ABI hash, export-list hash, orphan hash,
   opt hash, hpc hash, plugin hash, and src hash are all equal
   (`usagefile/CONCLUSION.json` `E2_check.field_by_field_vs_E1`). The
   `addDependentFile` `UsageFile` token embedded in the `.check` build's
   `M.hi` is already the *canonical* path (Nix's post-build rewrite ran
   before the `.check` output was read), yet the *stored* interface hash
   still differs from E1's — proof the stored hash reflects what GHC computed
   over the pre-rewrite scratch bytes, not the visible post-rewrite content
   (`usagefile/CONCLUSION.json` `E2_check.check_interface_self_inconsistent`).

4. **Flag-hash channel, precisely.** The probe's `-I$out/include` flag leaks
   `$out` into `mi_flag_hash` via `ifaceCppOptions.ifaceCppIncludes`
   (`compiler/GHC/Iface/Recomp/Flags.hs:56-62`, the `cpp = IfaceCppOptions
   { ifaceCppIncludes = map normalise $ flattenIncludes
   includePathsMinusImplicit, ... }` block, folded into the fingerprinted
   `IfaceDynFlags` record at `:99-100`), **not** `ifacePaths`
   (`compiler/GHC/Iface/Flags.hs:35`), which this probe's build always sets
   to the constant `[hcSuf]` (`compiler/GHC/Iface/Recomp/Flags.hs:84`,
   `-- Note [path flags and recompilation] / paths = [ hcSuf ]`) — unrelated
   to `-I` and identical whether the build lands at the canonical or the
   scratch path. `-odir`/`-hidir` are deliberately excluded from the flag
   fingerprint altogether, by the same `Note [path flags and recompilation]`
   at `Flags.hs:138-165` ("*If GHC decides that it does not need to
   recompile, then it must have found an up-to-date .hi file and .o file.
   There is no point recording these flags...*"). Both citations were
   independently re-checked against the pinned `ghc-src`
   (`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`, rev
   `2c2ebfa8a18a017f023d3681efc98e6731281abd`) by this adoption, not merely
   copied from `usagefile/CONCLUSION.json`
   `errata.U1_ifacePaths_attribution_correction` (which independently
   corrected an earlier, wrong attribution to `ifacePaths` — preserved there
   unmodified per that package's additive-errata policy).
   `usagefile/CONCLUSION.json` `errata.U4_matches_199_seed_signature_dual_reading`
   records that this is a **superset**, not a contradiction, of the
   199-file `usagefile_out_selfref_nix_scratch_to_canonical_remap` seed class
   already characterized in
   `oracle/0001/evidence/2026-08-31T253000Z-0020-rev49-c3-simple-include-stage2-seed-census/`:
   the live build's own `-I`/`-odir`/`-hidir` stabilization step already
   closes the flag-hash channel this bare probe leaves open, by construction,
   leaving only the interface-hash/`UsageFile` channel — which cannot be
   closed the same way, because `addDependentFile` paths are recorded from
   inside GHC's own CPP dependent-file tracking, not from the driver's flag
   list.

## The required fact: same-drv `--check` is an unsound AC6 instrument here

**FACT.** On this host (Nix 2.35.2, `aarch64-darwin`, `sandbox = false`),
`nix-build --check` / `nix build --rebuild` against a derivation whose output
already exists and is registered valid is **not** a repeat of the original
build. It is a *different* build, at a *different, ephemeral store path*,
whose result is then diffed against the original — and for any derivation
that writes `$out`-bearing bytes into a file **and separately hashes those
same bytes** (a self-referential output), the diff is manufactured: the
comparison is guaranteed to disagree even when the build is, in every other
sense, perfectly deterministic.

**Mechanism**, cited from Nix 2.35.2
`src/libstore/unix/build/derivation-builder.cc` (PLAN.md §2, FACT, source
citations independently corroborated by this repo's own tracked replica of
the scratch-path formula, `nix/tool_paths_out_normalize.py`, and by result 1
above's three-way S3 recomputation):

- **Scratch path from `makeFallbackPath`.** For `buildMode == bmCheck`
  (`--check`/`--rebuild`) against an output that is `known`, `isPresent()`,
  and `isValid()`, `derivation-builder.cc:417-430` selects `scratchPath =
  makeFallbackPath(status.known->path)` whenever `needsHashRewrite()` is
  true — which it is on Darwin, because Darwin has no sandbox chroot builder
  to hold `$out` at a constant build-time path
  (`chroot-derivation-builder.cc:7-25` defines the chroot override that
  fixes the build directory at the constant `sandbox-build-dir` = `/build`;
  `darwin/build/darwin-derivation-builder.hh:7` defines no such override, and
  this host also runs with `sandbox = false`, which forecloses the chroot
  path entirely). The build therefore actually executes with `$out` bound to
  a fresh, per-invocation store path distinct from the derivation's declared
  output path. (Separately, `derivation-builder.cc:1131`, `bool wanted =
  buildMode == bmCheck || !(initialInfo.known && initialInfo.known->isValid())`,
  is why a `--check` build proceeds — and re-derives the same scratch path —
  even though a valid output already exists: an ordinary build would simply
  skip building at all in that case.)
- **Post-build blind hash-part rewrite.** After the build finishes, Nix
  rewrites every occurrence of the scratch path's *hash part* to the
  canonical output's hash part, byte-for-byte, across the output tree:
  `derivation-builder.cc:1260-1261`, `if (*scratchPath != finalStorePath)
  outputRewrites[scratchPath->hashPart()] = finalStorePath.hashPart();`. This
  is a pure text substitution over already-written bytes. It has no way to
  know that some of those bytes are themselves *the hash of* other
  `$out`-bearing bytes computed earlier in the same build (our `path.sha256`;
  GHC's `mi_iface_hash`/`mi_flag_hash`, serialized as
  `Binary Fingerprint`/`Binary Word64` ULEB128 fields,
  `compiler/GHC/Utils/Binary.hs:894-896,1864-1866`) — it rewrites the path
  text wherever it appears, but cannot and does not recompute any hash that
  was already taken over the pre-rewrite bytes.
- **Stale hashes computed over scratch bytes.** The result is that any file
  written during the build that (a) hashes bytes containing `$out` and (b)
  is not itself further rewritten by that same hash-recomputation is left
  holding a hash that was correct *at build time*, over the *scratch* path,
  and is now *stale* relative to the (separately rewritten) canonical-path
  text sitting next to it in the same output. `nix-build --check` then
  compares the resulting NAR hash of this internally-inconsistent scratch
  build against the registered NAR hash of the original canonical build
  (`derivation-builder.cc:1546`) and reports `"may not be deterministic"` —
  even though nothing about the *build process* was nondeterministic; the
  instrument itself manufactured the disagreement by construction. (The
  `.check` output is also never registered in the Nix database —
  `derivation-builder.cc:1633`, `if (buildMode == bmCheck) return {};` —
  so nothing about this failure is even persisted for later inspection
  without deliberately preserving it, as this package's `logs/`/`evidence/`
  do.)

**Reconciling past `--check` mismatches with a future clean pass.** PLAN.md
§0 (DECISION) states, as its own FACT/INFERENCE, that "one realization
(~40-75 min) answers the question the last eleven same-drv `--check` runs
could not" — i.e. the project's own prior count of same-drv `--check`
mismatches recorded against the protected native-GHC oracle is eleven. This
package does not re-derive or re-verify that count (it is PLAN.md's claim,
not independently re-enumerated here); it establishes *why* every one of
those runs, whatever the exact count, is expected to disagree regardless of
whether the underlying build is in fact fully deterministic, for as long as
the oracle's output contains any self-referential `$out`-bearing hash. A
representative, non-exhaustive sample of such packages, each independently
confirmed present in this repository's evidence tree by this adoption:
`oracle/0001/evidence/2026-08-25T112500Z-0020-p-det-optp-stage2-native-ghc-check-rebuild-standing-auth-wire-19/`,
`.../2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth/`,
`.../2026-08-29T093500Z-0020-rev49-same-drv-check-rebuild-standing-auth-package/`,
`.../2026-08-30T033000Z-0020-rev49-host-cg-same-drv-residual-hi-characterization/`,
`.../2026-08-30T104000Z-0020-rev49-paths-placeholder-cabal-only-same-drv-check-package/`,
`.../2026-08-30T104500Z-0020-rev49-paths-placeholder-cabal-only-same-drv-nix-build-check-package/`,
`.../2026-08-30T170000Z-0020-rev49-tool-paths-t1-discovery-same-drv-nix-build-check-package/`.
PLAN.md §2's own INFERENCE bullet independently names nine same-drv-check
evidence timestamps that "ran this branch" (scratch-path `bmCheck`, i.e. the
mechanism above): `112500Z, 104500Z, 151800Z, 170000Z, 211000Z, 110000Z,
241000Z, 033000Z, 093500Z` — a list this package likewise does not claim to
be exhaustive or to total exactly eleven; it is quoted here only as PLAN.md's
own supporting citation for the same claim. What this package does establish
directly (results 1-4 above) is the *mechanism*, on a trivial, fully
inspectable proxy: every same-drv `--check` failure of this shape is
manufactured by the instrument, not evidence of nondeterminism in the build.
A future **delete-and-rebuild** pass (this package's probes C/D/E3; PLAN.md
Phase 1) is not a repeat of that same unsound comparison: it builds at the
canonical path both times (`derivation-builder.cc:421-423`, no `scratchPath`
distinct from `finalStorePath`, no `outputRewrites`, no `RewritingSink`
pass), so a clean pass under delete-and-rebuild is evidence
delete-and-rebuild's own instrument does not manufacture, and is not in
tension with — nor explained away by — any number of prior same-drv
`--check` failures. A reader comparing a same-drv `--check` mismatch history
against a future clean delete-and-rebuild pass should read the two as
measuring different things with different soundness properties, not as a
contradiction requiring further investigation.

## Scope and non-claims

- **Not** a Goal 0020 supervised capture retry (Rule 14 does not apply to
  this bounded diagnostic; PLAN.md Phase 0 "Authorization").
- **Not** a rebuild, delete, or any other mutation of the protected
  native-GHC oracle derivation
  `/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv`
  or its outputs. Every `nix store delete` in the adopted source runs
  (`selfref/CONCLUSION.json` `guardrail_compliance`,
  `usagefile/CONCLUSION.json` `guardrails_observed`) is preceded by an
  explicit basename guard excluding `ghc-jvm-native-oracle`, and neither
  agent ever referenced the oracle `.drv`/output path.
- **Not** a claim that every remaining full-NAR difference on the protected
  oracle is explained; PLAN.md §3.2 already scopes the residual
  nonce/ABI-propagation classes this Phase-0 proxy does not itself measure.
- Both source packages' `CONCLUSION.json` carry an `errata` block closed by
  an independent reviewer (`reviewer_verdict: "ACCEPT-WITH-ERRATA"`,
  `errata_closed_utc: "2026-09-02T04:23:00Z"`) under an additive-only policy:
  no original field was deleted or silently overwritten, every correction is
  recorded alongside the claim it corrects with its reasoning. This README
  cites the corrected (errata) values where the two differ (result 4 above);
  the original, superseded claims remain on record in each
  `CONCLUSION.json` for provenance.
