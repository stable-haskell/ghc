<!-- SPDX-License-Identifier: Apache-2.0 -->
# S0 prep queue B — target artifact (SOURCE ONLY, UNRUN)

Goal 0031 S0 preparation: reuse the existing export derivation
(`nix/ghc-internal-artefact.nix`) for a fresh hosted target closure.

- Scope: this directory only. New files, no compilation, no service or
  runtime implementation, no qualification claim, no S0 completion, no
  activation of Goals 0013/0030.
- Read-only inputs actually inspected for this prep:
  `nix/ghc-internal-artefact.nix` (full), the `prepare-demo-stage`
  recipe in `Makefile`, `parseBootIndex` in
  `native-hs/installed-resources/InstalledResources.hs`, and the Goal
  0031 S0 plan/candidate sections in
  `goals/0031-jvm-hosted-base-profile-and-managed-services.md`.
- Nix/Makefile wiring is Muse-owned and is NOT in this directory.
- The ADR 0015 scoped decision stays a prerequisite of any overlay
  application; no ghc-internal overlay is applied here.

## Files

- [parameterization.md](parameterization.md) — exact fields to
  parameterize, retained `.hi`/`.o`/native-resource strategy, actual
  matching `ghc-pkg` registration approach, private TARGET package DB
  layout, unit-closure binding design, hosted/native separation.
- [retention-fixture-spec.md](retention-fixture-spec.md) —
  machine-checkable retention fixture spec (predicates only; the
  fixture runner is Muse-owned shared wiring, not here).
