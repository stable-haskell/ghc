<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0022 AC11: the gate on a fresh clone

- **Date:** 2026-09-14
- **Host:** aarch64-darwin, the pinned dev shell (`nix develop`)

## Question

Does `make e2e` pass on a fresh clone whose only outside state is the Nix
store? Are `jstg2-tests` and `e2e` prerequisites of `make check`?

## Method

For each commit:

```sh
git clone --no-local REPO clone && git -C clone checkout COMMIT
cd clone    # git status --short: 0 entries
/usr/bin/time -l timeout 3000 nix develop -c make jstg2-tests
/usr/bin/time -l timeout 3000 nix develop -c make e2e
```

The clone had no `.build/`, `.cache/`, `.gcroots/` or `.worktrees/`. `make e2e`
built the frontend with `nix build --impure --offline --max-jobs 1`; the
derivation was already in the store, so no GHC was built or realized. It built
both JARs with `javac` in the clone.

## Result

| Commit | Target | Exit | Tests | Wall | Peak RSS |
|---|---|---|---|---|---|
| `329f8d65` (driver and execution suite) | `make jstg2-tests` | 0 | 64 OK, `make_fixtures --check` exit 0 | 17.26 s | 167,526,400 B |
| `329f8d65` | `make e2e` | 0 | 48 OK | 262.58 s | 176,865,280 B |
| `2479aa08` (last code commit) | `make jstg2-tests` | 0 | 64 OK, `make_fixtures --check` exit 0 | 18.41 s | 167,329,792 B |
| `2479aa08` | `make e2e` | 0 | 50 OK | 286.52 s | 268,222,464 B |

Peak RSS is `time -l`'s maximum resident set size, the largest single process.

Artifacts in the clone at `2479aa08`:

| Artifact | Size |
|---|---|
| `.build/frontend` -> `/nix/store/s430i1xav59dy1w30ps5sjnmcz9rcf3x-ghc-jvm-frontend-0.1` | 150 M |
| `.build/jvm/ghc-jvm-compiler.jar` | 96 K |
| `.build/jvm/ghc-jvm-rts.jar` | 36 K |

`jstg2-tests` and `e2e` are both in `CHECKS` and in the prerequisite list of
`check` (Makefile, since `4eb12f62`).

## Limits

- One host. The Nix store already held the frontend derivation and the oracle;
  a store without them would need network access or a GHC build, which the
  goal forbids.
