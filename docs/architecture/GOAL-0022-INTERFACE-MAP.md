<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0022 — interface and path map

Reconciliation gate step 5, written at `5e529ccd` on 2026-09-14, before
activation. It fixes paths, owners and the guards new work must meet. It does
not change the separation the goal requires between frontend, validator,
compiler and runtime.

## 1. Inputs this goal reads and never changes

| Interface | Where | Contract |
|---|---|---|
| Oracle GHC | `nix_output_path` in `artifacts/native-ghc/manifest.json` (`/nix/store/yvg3dxx4…-ghc-jvm-native-oracle-9.14`) | The frontend's `ghc` library and the native reference compiler. Never rebuilt. |
| Oracle GC root | `.gcroots/native-ghc-oracle` (untracked; `make oracle-gcroot`) | Keeps the oracle alive without `.cache/`. |
| Flake output `.#native-ghc` | `flake.nix` | **Not used.** It evaluates to the unrealized `/nix/store/2iwyg34…`, because `nix/optp_out_stable.py` gained a comment-only change (`5e3106a0`) after the oracle was built from the version at `28bef788`. Depending on it would trigger a GHC build. |
| GHC API | the oracle's `ghc-9.14` package: `GHC`, `GHC.Driver.Hooks` (`stgToCmmHook`), `GHC.StgToCmm` (`codeGen`), `GHC.Stg.Syntax` | Pinned by the oracle. |
| JDK | `temurin-bin-25` from the dev shell (`JAVA_HOME`) | Class-File API, `javac --release 25`, `jar --date`. |
| Profile | `profiles/initial-profile.json`, `schemas/profile.schema.json` | Changed only at AC12. |
| Checked loader | `backend/runtime/Loader.java` | Read for its verification steps. `backend/` is frozen; the runtime gets its own loader. |

## 2. Paths this goal adds

| Path | Content | Author | Gate |
|---|---|---|---|
| `frontend/app/Main.hs`, `frontend/src/GhcJvm/Frontend/*.hs` | GHC API driver, JSTG v2 serializer, canonical JSON writer (Haskell) | governor | `make frontend`; AC1–AC3 in `tests/e2e/` |
| `nix/ghc-jvm-frontend.nix`, flake output `packages.aarch64-darwin.ghc-jvm-frontend` | Builds the frontend with the oracle's `ghc`, referenced through `builtins.storePath` on the manifest path. `nix build --impure` is required for that call and nothing else. | governor | AC1 |
| `docs/spec/JSTG-V2.md` | normative v2 rules, pinned | governor | AC4 |
| `schemas/jstg-v2.schema.json` | v2 document structure | governor | AC4 |
| `jstg2/` | v2 validator, fixtures, tests (Python) | delegated writer | `make jstg2-tests`; AC4 |
| `jvm/rts/src/ghcjvm/rts/` | runtime: `Fiber`, `Info`, `Code`, dispatcher, linker, loader, launcher | governor | `make jvm`; AC5–AC10 |
| `jvm/compiler/src/ghcjvm/compiler/` | compiler: reader, admission, lowering, emission, manifests | governor | `make jvm`; AC5–AC10 |
| `scripts/ghc_jvm.py` | driver: frontend → validator → compiler → JAR | governor | AC5, AC8 |
| `tests/e2e/` | frontend, differential, negative and bytecode tests | governor | `make e2e` |
| `oracle/0022/corpus/`, `oracle/0022/expected/`, `oracle/0022/evidence/` | skeleton corpus, frozen native outputs, evidence | governor | protected after freeze |
| `USAGE.md` | invocations, flags, exit statuses, runtime paths | governor | AC12 |
| `.build/` (gitignored) | every build output: frontend out-link, JARs, test work directories | — | — |

New Make targets: `oracle-gcroot`, `frontend`, `jvm`, `jstg2-tests`, `e2e`.
`jstg2-tests` and `e2e` join `check` and `CHECKS` in the commit that adds their
first test.

## 3. Authorship

AC4 requires that the validator's author differ from the frontend's and the
compiler's authors. The governor writes the frontend, the runtime and the
compiler. One delegated writer writes `jstg2/` from `docs/spec/JSTG-V2.md` and
`schemas/jstg-v2.schema.json`, in an isolated worktree, with `frontend/` and
`jvm/` on its denylist.

This differs from the goal's Writer A/B split, which named separate writers for
frontend and compiler. AC4 does not require that separation. The difference is
recorded here and belongs in the completion record.

## 4. Guards that new work must meet

- Every tracked `.py`, `.hs` and `.java` file carries
  `SPDX-License-Identifier: Apache-2.0` within its first 30 lines
  (`tests/foundation/test_spdx_headers.py`).
- No `TestCase` follows a module's `if __name__` block
  (`tests/foundation/test_no_test_hides_after_main.py`).
- Every tracked file is in `MANIFEST.json`: `git add`, then `make hashes`, then
  add the manifest.
- A new document under `docs/spec/`, `docs/policy/`, `docs/adr/` or
  `docs/architecture/` — this map and `JSTG-V2.md` included — is pinned in
  `tests/foundation/test_normative_documents_frozen.py` in the same commit.
- `check` and `CHECKS` name the same targets
  (`tests/foundation/test_gate_covers_all_suites.py`).
- No build product is tracked (`.o`, `.hi`, `.pyc`, `.class`, `.jar`).
- Goal status agrees across `state/goal-state.json`, the goal header and
  `goals/INDEX.md`, and tracked Markdown makes no stale status claim
  (`tests/foundation/test_goal_status_consistency.py`).

## 5. Surfaces this goal does not change

`backend/**`, `patches/ghc/**`, `docs/spec/JSTG-V1.md`, `oracle/0001/**` to
`oracle/0004/**`, `artifacts/native-ghc/**`, `nix/native-ghc.nix` and its
helpers, accepted ADRs, and — after freeze — `oracle/0022/corpus/**` and
`oracle/0022/expected/**`.

## 6. Periodic review

At `5e529ccd` there are 41 commits since `review-1168`. The 50-commit review
falls due during this goal. It is planned for the point where the frontend,
the spec and the validator have landed, and it must happen before the 50th
commit.
