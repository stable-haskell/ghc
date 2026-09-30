# SPDX-License-Identifier: Apache-2.0

# Goal 0026: ghc-internal artefact two-build gate

Pre-X0 slice. `nix/ghc-internal-artefact.nix` shells the per-GHC-pin ×
platform artefact (empty `jstg/` + `classes/` trees,
`manifests/artefact.json`); this directory verifies it builds offline
and deterministically.

## Wiring

- `two_build_gate.py` — heavy gate. Builds the derivation twice from the
  same pinned inputs (flake.lock ghc-src rev × current platform) with
  `nix build --offline` (second pass adds `--rebuild`), then compares
  store paths, NAR hashes, and an independent recursive tree hash, and
  checks the artefact manifest contents. `--self-test` builds a
  deliberately nondeterministic probe twice and requires a mismatch, so
  the comparator is proven non-vacuous.
- `test_nix_artefact.py` — fast static suite (no nix build): SPDX,
  offline-only identifiers, ghcPin assertion, shell markers, no `src`
  pre-X0, measured budget line, gate wiring. Run with
  `python3 -m unittest discover -s tests/nix-artefact -v`.

## Commands

```sh
# fast suite
python3 -m unittest discover -s tests/nix-artefact -v
# determinism gate (writes tests/nix-artefact/build{1,2}.out-link receipts)
timeout 600 python3 tests/nix-artefact/two_build_gate.py --evidence /tmp/nix-artefact-evidence.json
# comparator red-team
timeout 600 python3 tests/nix-artefact/two_build_gate.py --self-test
```

`build1.out-link` / `build2.out-link` receipts hold the two store paths
for inspection; they are untracked gate receipts, not committed.

## Governor wiring (integration-time, not this slice)

- flake output: `ghc-internal-artefact = pkgs.callPackage
  ./nix/ghc-internal-artefact.nix { ghcPin = ghc-src.rev; };`
- Makefile target running the fast suite plus the gate with quoted
  evidence. Both need governor approval: `flake.nix` and `Makefile` are
  outside this slice's allowlist.

## X0 note

No library JSTG is packaged here. The packaging slice fills `jstg/` and
`classes/` after X0 lands; until then the derivation asserts no `src`
(see `test_no_src_packaging_pre_x0`).
