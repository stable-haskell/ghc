# SPDX-License-Identifier: Apache-2.0

# Goal 0026: ghc-internal artefact two-build gate

NX-5 core slice. `nix/ghc-internal-artefact.nix` runs a real GHC build:
the pinned frontend compiles every installed ghc-internal module at the
traced XU-3 flag set into `jstg/` documents plus
`manifests/artefact.json` (+ `modules.txt`); `classes/` stays empty
until JVM codegen lands. This directory verifies the derivation builds
offline and deterministically.

## Wiring

- `two_build_gate.py` — heavy gate. Builds the derivation twice from the
  same pinned inputs (flake.lock ghc-src rev × current platform,
  frontend, oracle) with `nix build --offline` (second pass adds
  `--rebuild`), then compares store paths, NAR hashes, and an independent
  recursive tree hash, and checks the artefact manifest contents.
  `--self-test` builds a deliberately nondeterministic probe twice and
  requires a mismatch, so the comparator is proven non-vacuous.
- `test_nix_artefact.py` — fast static suite (no nix build): SPDX,
  offline-only identifiers, ghcPin assertion, real-packaging markers,
  pinned inputs, XU-3 flags, measured budget line, gate wiring. Run with
  `python3 -m unittest discover -s tests/nix-artefact -v`.

## Commands

```sh
# fast suite
python3 -m unittest discover -s tests/nix-artefact -v
# determinism gate (receipts under $BUILD_ROOT/nix-artefact-gate/, else OS temp dir; never tests/)
timeout 2500 python3 tests/nix-artefact/two_build_gate.py --evidence /tmp/nix-artefact-evidence.json
# comparator red-team (probe receipts in a tempfile dir under the gate build dir)
timeout 1200 python3 tests/nix-artefact/two_build_gate.py --self-test
```

`build1.out-link` / `build2.out-link` receipts hold the two store paths
for inspection. They live under `$BUILD_ROOT/nix-artefact-gate/` (or
`--build-root DIR`; default: OS temp dir + `/nix-artefact-gate/`) and are
never written inside `tests/`; `tests/` stays a read-only artifact. The
`--self-test` probe receipts live in a unique `tempfile` directory under
that same build dir. Receipts are untracked and never committed.

## Governor wiring (integration-time, not this slice)

- flake output: `ghc-internal-artefact = pkgs.callPackage
  ./nix/ghc-internal-artefact.nix { ghcPin = ghc-src.rev; ghcSrc =
  ghc-src; frontend = ...ghc-jvm-frontend; oracle = ...; };`
- Makefile target running the fast suite plus the gate with quoted
  evidence. Both need governor approval: `flake.nix` and `Makefile` are
  outside this slice's allowlist.

## X0 note

Resolved for JSTG by NX-5 core: the derivation compiles library JSTG
with the pinned frontend. `classes/` (JVM codegen) and M4 ABI-hash
manifests remain later slices.
