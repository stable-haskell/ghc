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

Do not share one `.build` across worktrees. `scripts/build_root_guard.py`
refuses a `BUILD_ROOT` that resolves inside a different checkout of this
repository. A path inside the checkout that is building, including a
worktree nested under `<main>/.worktrees/` or `<main>/.claude/worktrees/`,
is that checkout's own `.build`. A nested worktree pointed at the main
checkout's `.build` is still refused. If `git worktree list` cannot
answer, the build is refused. A work package uses its own worktree
`.build`, or a scratch directory outside every checkout. The main
checkout's `.build` is only for a build of the main tree.

**Limit (B3-13 follow-up):** most tests and helpers still hardcode
`ROOT / ".build"`; only the Makefile and the three module/ghc_jvm scripts
honour `BUILD_ROOT` today. See `oracle/0000/evidence/2026-09-22-w0.3-r3-followups/FOLLOWUPS.md`.

## Module targets

| Target | Output |
|---|---|
| `rts-build` / `rts-build-fast` | `$(BUILD_ROOT)/jvm/rts` + `ghc-jvm-rts.jar` |
| `compiler-build` / `compiler-build-fast` | `$(BUILD_ROOT)/jvm/compiler` + `ghc-jvm-compiler.jar` |
| `rts-test-build` / `rts-test-build-fast` | `$(BUILD_ROOT)/jvm/rts-test` |
| `compiler-test-build` / `compiler-test-build-fast` | `$(BUILD_ROOT)/jvm/compiler-test` + JAR |
| `frontend` / `frontend-build` | `$(BUILD_ROOT)/frontend` |
| `jstg-build` | no-op (pure Python) |

Nix path (`*-build`, `make jvm`) uses `nix/jvm-modules.nix` with the pinned
`temurin-bin-25`. Fast path (`*-fast`, `make jvm-fast`) runs host `javac` via
`scripts/jvm_module_build_fast.py`. Both install with atomic rename from a
`mkdtemp`/`mkstemp` staging path beside the destination; they never `rm -rf` a
sibling module root (the old `rm -rf .build/jvm` shared wipe is gone). JAR
publish uses unique `mkstemp` names (B3R-6), not a fixed `*.jar.tmp`.

## Gates

Module gates: `gate-records`, `gate-adapter`, `gate-infra`, `gate-jvm`,
`gate-jstg`, `gate-goals`, `gate-provenance`, `gate-bench`, `gate-primops`,
`gate-conformance`, `gate-jstg-reader`, plus `check-<module>` aliases.
`make check` keeps a literal leaf prerequisite list (foundation parsers) equal
to the **computed union** of those gates. `make ready` depends on
`check-report` (no fail-fast), not on fail-fast `check`.

`gate-jvm` / `check` include `rts-iface-check` (runs `RtsIfaceCheck`) and
`compiler-test` (builds `jvm/compiler/test`, runs `CompilerAbiCheck`). Both
fail loud until W0.7 / W0.8 land their sources (B3R-4).

### Suite leaves (unguarded)

`bench-check`, `primops-check`, `conformance-check`, and `jstg-reader-check`
are always defined and listed in `check` / `CHECKS`. Recipes are **unguarded**
(B3R-3): `unittest discover` exits non-zero on a missing or empty directory.
Integrate in one batch with the WPs that add the directories.

Heavy-gate leasing is **out of tree** (B3-8 / B3-12). Named follow-up:
**W0.3f-heavy-gate-lease**. Do not write under `state/leases/` (W0.1 owns
`state/`).

## Worktree bootstrap (D10)

```text
make worktree-bootstrap DONOR=/path/to/main-tree
# or: GHC_JVM_DONOR=/path/to/main-tree make worktree-bootstrap
# replace existing dest inputs: FORCE=1 make worktree-bootstrap DONOR=...
```

Copies, as regular files/trees (never symlinks; never whole `.cache`):

1. `patches/ghc/sentinel/build/Sentinel.{o,hi}`
2. the two ignored nondet-pair `Hub.o` files
3. `.cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc` (file)
4. `.cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14` (directory; APFS `cp -Rc` clone, byte-copy fallback)

Refuses:

- `--also-cache` and any `.cache` symlink creation;
- destination equal to the **main** working tree (B3R-9);
- free space below the 20 GiB soft floor (B3R-2 / RESOURCE-BUDGETS);
- existing destination inputs without `--force` / `FORCE=1` (prints a dry-run
  listing, then replaces). Never deletes the donor original.

## `wp-next`

Lists unblocked entries from `state/goal-state.json` `work_packages` (W0.1
schema). Optional `GHC_JVM_GOAL_STATE` overrides the state path for tests.
Foundation tests assert `NEXT` against a fixture, not live state (B3R-8).

## Per-module MANIFEST

See `docs/operations/W0.3-MODULE-MANIFEST-FOLLOWUP.md` (`W0.3b-module-manifests`).
