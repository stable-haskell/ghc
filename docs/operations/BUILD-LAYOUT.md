<!-- SPDX-License-Identifier: Apache-2.0 -->
# Build layout (W0.3)

## `BUILD_ROOT`

Default: `.build`, resolved once to an **absolute** path via Makefile
`abspath` and again in Python consumers (`scripts/ghc_jvm.py`, module build
scripts). Override per worktree:

```text
make BUILD_ROOT="$PWD/.build" jvm-fast
```

A relative `BUILD_ROOT` (including the default) must never reach the frontend
step: that step runs with `cwd` under a temp tree, so a relative tool path
breaks `argv[0]` (B3-1).

Do not share one `.build` across worktrees.

## Module targets

| Target | Output |
|---|---|
| `rts-build` / `rts-build-fast` | `$(BUILD_ROOT)/jvm/rts` + `ghc-jvm-rts.jar` |
| `compiler-build` / `compiler-build-fast` | `$(BUILD_ROOT)/jvm/compiler` + `ghc-jvm-compiler.jar` |
| `rts-test-build` / `rts-test-build-fast` | `$(BUILD_ROOT)/jvm/rts-test` |
| `frontend` / `frontend-build` | `$(BUILD_ROOT)/frontend` |
| `jstg-build` | no-op (pure Python) |

Nix path (`*-build`, `make jvm`) uses `nix/jvm-modules.nix` with the pinned
`temurin-bin-25`. Fast path (`*-fast`, `make jvm-fast`) runs host `javac` via
`scripts/jvm_module_build_fast.py`. Both install with atomic rename from a
`mkdtemp` staging directory beside the destination; they never `rm -rf` a
sibling module root (the old `rm -rf .build/jvm` shared wipe is gone).

## Gates

Module gates: `gate-records`, `gate-adapter`, `gate-infra`, `gate-jvm`,
`gate-jstg`, `gate-goals`, `gate-provenance`, `gate-bench`, `gate-primops`,
`gate-conformance`, `gate-jstg-reader`, plus `check-<module>` aliases.
`make check` keeps a literal leaf prerequisite list (foundation parsers) equal
to the **computed union** of those gates. `make ready` depends on
`check-report` (no fail-fast), not on fail-fast `check`.

### Deferred suite leaves (fail-open when absent)

`bench-check`, `primops-check`, `conformance-check`, and `jstg-reader-check`
are always defined and listed in `check` / `CHECKS`. When the corresponding
`tests/<suite>` directory is missing (Wave 0 tip not yet integrated), the
recipe exits 0 after a one-line notice. When the directory is present, the
recipe runs discovery (and `scripts/check_primops.py` for primops) and fails
closed on test failure. Documented so a missing suite cannot silently omit a
landed gate.

Heavy-gate leasing is **out of tree** for r2 (B3-8 / B3-12): do not write under
`state/leases/` (W0.1 owns `state/`). Follow-up WP owns machine-wide lease
acquisition outside the repository.

## Worktree bootstrap (D10)

```text
make worktree-bootstrap DONOR=/path/to/main-tree
```

Copies, as regular files/trees (never symlinks; never whole `.cache`):

1. `patches/ghc/sentinel/build/Sentinel.{o,hi}`
2. the two ignored nondet-pair `Hub.o` files
3. `.cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc` (file)
4. `.cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14` (directory)

Refuses `--also-cache` and any `.cache` symlink creation.

## `wp-next`

Lists unblocked entries from `state/goal-state.json` `work_packages` (W0.1
schema). Optional `GHC_JVM_GOAL_STATE` overrides the state path for tests.

## Per-module MANIFEST

Deferred to follow-up WP `W0.3b-module-manifests` — see
`docs/operations/W0.3-MODULE-MANIFEST-FOLLOWUP.md`.
