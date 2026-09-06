<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0001 interface / path / ownership map

Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-interface-map`
Branch: `agent/grok/0001-interface-map`
HEAD: `ab28f3c Repair review-646 P1-1/P1-2 and complete cd2cde2's manifest`

This is a map of what exists and who may write it. It is not a spike plan
and does not propose acceptance thresholds. STALE AS OF 2026-09-07: Goal 0001 is complete; the sentence below records
the state when this map was written. Goal 0001 is `ready` in
`state/goal-state.json:22`, not `active`. `state/leases.json` has
`"leases": []`.

An older inventory lives at `docs/roadmap/INTERFACE-MAP.md` (Goal 0000
freeze). That file *names* `spikes/…` as planned leases
(`docs/roadmap/INTERFACE-MAP.md:53-64`). Those directories are **not**
on disk today. This map reports the tree, not that inventory.

INV-TEST-002: claims below are FACT unless labeled INFERENCE.

---

## 1. Existing tree survey

Commands (from this worktree):

```
test -e spikes && echo present || echo absent     # absent
test -e oracle && echo present || echo absent     # present
test -e artifacts && echo present || echo absent  # present
test -e scripts && echo present || echo absent    # present
test -e tests && echo present || echo absent      # present
test -e nix && echo present || echo absent        # present
test -e docs && echo present || echo absent       # present
test -e oracle/expected/0001 && echo present || echo absent  # absent
test -e oracle/protected && echo present || echo absent      # absent
find spikes -maxdepth 2   # find: ‘spikes’: No such file or directory
```

Also absent (same `test -e`): `patches/`, `jstg/`, `backend/`, `runtime/`,
`boot/`. Those are reserved later-goal trees in
`docs/roadmap/INTERFACE-MAP.md:68-76`.

### `spikes/`

**Does not exist.** `test -e spikes` → `absent`. Goal 0001 deliverables
name five trees (`goals/0001-architecture-falsification-spikes.md:60-64`)
that have not been created. This map does not create them.

Owner (planned, not instantiated): see §2.
Goal 0001 write: only after a governor lease; writers create files **inside
their allow-list prefixes** in isolated worktrees. Not present to write today.

### `oracle/`

Purpose: native GHC smoke corpus and Goal 0001 experiment inputs/evidence.

| Path | What is | Owner | Goal 0001 write? |
|---|---|---|---|
| `oracle/README.md:1-8` | smoke vs expected policy | coordinator | no |
| `oracle/src/` | smoke programs `Adt.hs` `Arith.hs` `Bottom.hs` `Hello.hs` `Seq.hs` | oracle / coordinator | no |
| `oracle/expected/smoke.json` | protected smoke expected | coordinator | no |
| `oracle/expected/0001/` | **absent** (`test -e` → absent). `scripts/run_oracle_0001.py:19` names `oracle/expected/0001/programs.json` | coordinator when captured | no (writers never) |
| `oracle/protected/` | **absent** (`test -e` → absent). Named in `docs/roadmap/FILE-OWNERSHIP.md:17` and `oracle/0001/contract.json:57` | coordinator | no |
| `oracle/0001/contract.json` | frozen experiment contract, seeds, thresholds, `protected_paths` | coordinator | no |
| `oracle/0001/src/` | `DeepRec.hs` `NodupOnce.hs` `WeakChain.hs` `WeakKeyDeadCycle.hs` `WeakKeyLive.hs` | oracle / coordinator | no |
| `oracle/0001/evidence/` | 503 top-level evidence directories (Goal 0020 provenance). Protected (`contract.json:60`) | coordinator | no |

### `artifacts/`

| Path | What is | Owner | Goal 0001 write? |
|---|---|---|---|
| `artifacts/native-ghc/manifest.json` | Goal 0020 native GHC oracle bind | coordinator | no |
| `artifacts/native-ghc/runtime-closure.json` | runtime-closure fingerprint | coordinator | no |
| `artifacts/cabal-install-317/manifest.json` | cabal-install 3.17 bind | coordinator | no |

Live bound binary (FACT, this host):
`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` exists.

### `scripts/`

Purpose: scaffold driver helpers (validate, hashes, doctor, leases, agent
runner, native-ghc provenance, Goal 0001 oracle runner).

Notable for Goal 0001 (read, not write):

- `scripts/run_oracle_0001.py:1-21` — compile/run `oracle/0001/src`; expected
  path `oracle/expected/0001/programs.json`
- `scripts/run_oracle_smoke.py` — smoke corpus
- `scripts/verify_native_ghc_provenance.py` — oracle GHC bind
- `scripts/run_agent.py`, `agent_env.py`, `agent_leases.py`, `agent_supervisor.py`
- `scripts/doctor.py:7` — discovers `git make python3 nix grok` only (**not** `java`)

Owner: coordinator. Goal 0001 write: **no** unless a later governor lease
explicitly names a file.

### `tests/`

| Path | What is | Owner | Goal 0001 write? |
|---|---|---|---|
| `tests/foundation/` | 11 modules: manifests, leases, sanitizer, runner, Goal 0001 *contract* guards (`test_0001_contract.py`) | coordinator | no |
| `tests/provenance/` | Goal 0020 native-ghc recipe/provenance suite | coordinator | no |
| `tests/docs/` | progress-report check | coordinator | no |

Spike tests, when they exist, belong under `spikes/<area>/` (see §2), not
under `tests/`.

### `nix/`

Purpose: offline native GHC / cabal-install 3.17 derivations and OptP
helpers (`native-ghc.nix`, `cabal-install-317.nix`, `optp_out_stable.py`,
probes). Owner: coordinator. Goal 0001 write: **no**.

### `docs/`

| Path | What is | Owner | Goal 0001 write? |
|---|---|---|---|
| `docs/adr/` | accepted ADR 0001–0007 | coordinator | no (amend only after frozen experiment artifacts, `goals/0001-architecture-falsification-spikes.md:52`) |
| `docs/architecture/` | invariants, JSTG, RTS, reachability, compatibility | coordinator | no |
| `docs/operations/` | agents, resources, security, review | coordinator | no |
| `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` | frozen human contract | coordinator | no |
| `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md` | frozen case categories | coordinator | no |
| `docs/testing/ORACLE-POLICY.md` | oracle policy | coordinator | no |
| `docs/roadmap/INTERFACE-MAP.md` | Goal 0000 inventory (names planned spikes) | coordinator | no |
| `docs/roadmap/FILE-OWNERSHIP.md` | ownership policy | coordinator | no |

### Other coordinator trees (not in the TASK list; needed for deny-lists)

`AGENTS.md`, `Makefile`, `flake.nix`, `flake.lock`, `sources/manifest.json`,
`profiles/initial-profile.json`, `state/goal-state.json`, `state/leases.json`,
`schemas/`, `goals/`, `goal-prompts/`, `inputs/`, `MANIFEST.json`,
`SHA256SUMS`. Goal 0001 writers: **no**.

---

## 2. Planned spike paths and leases

None of these directories exist (`test -e spikes` → absent). The prefixes
below are the **intended** allow-lists so a later `state/leases.json` entry
can be checked by prefix, not by assertion.

File-disjointness (checkable): Writer A allow-list ∩ Writer B allow-list =
∅. The two prefix sets below share no path.

Common deny-list for **every** Goal 0001 writer (A, B, C, storage):

```
AGENTS.md
Makefile
flake.nix
flake.lock
MANIFEST.json
SHA256SUMS
goals/
goal-prompts/
docs/adr/
docs/architecture/
docs/operations/
docs/testing/
docs/roadmap/
docs/research/
sources/
profiles/
artifacts/
schemas/
scripts/
nix/
tests/
state/
inputs/
oracle/expected/
oracle/protected/
oracle/src/
oracle/0001/contract.json
oracle/0001/src/
oracle/0001/evidence/
oracle/README.md
patches/
jstg/
backend/
runtime/
boot/
spikes/continuation-verdict.json
```

Writers also deny every spike prefix they do not own.

### `spikes/reachability/` — Writer A

- **Owner:** Writer A (`goals/0001-architecture-falsification-spikes.md:85`).
- **Worktree:** file-disjoint from Writer B (`goals/0001-architecture-falsification-spikes.md:72`).
- **Allow:**
  - `spikes/reachability/`
  - `spikes/reachability/**`
- **Deny:** common deny-list plus
  - `spikes/stack/` `spikes/stack/**`
  - `spikes/ffi/` `spikes/ffi/**`
  - `spikes/classfile/` `spikes/classfile/**`
  - `spikes/storage/` `spikes/storage/**`
- **Disjointness check:** every allow prefix starts with
  `spikes/reachability`. None starts with `spikes/stack`.

### `spikes/stack/` — Writer B

- **Owner:** Writer B (`goals/0001-architecture-falsification-spikes.md:86`).
- **Worktree:** file-disjoint from Writer A.
- **Allow:**
  - `spikes/stack/`
  - `spikes/stack/**`
- **Deny:** common deny-list plus
  - `spikes/reachability/` `spikes/reachability/**`
  - `spikes/ffi/` `spikes/ffi/**`
  - `spikes/classfile/` `spikes/classfile/**`
  - `spikes/storage/` `spikes/storage/**`
- **Disjointness check:** every allow prefix starts with `spikes/stack`.
  None starts with `spikes/reachability`.

### `spikes/ffi/` — Writer C (sequential)

- **Owner:** Writer C, scheduled after one of A/B finishes
  (`goals/0001-architecture-falsification-spikes.md:87`).
- **Allow:**
  - `spikes/ffi/`
  - `spikes/ffi/**`
- **Deny:** common deny-list plus
  - `spikes/reachability/` `spikes/reachability/**`
  - `spikes/stack/` `spikes/stack/**`
  - `spikes/classfile/` `spikes/classfile/**` (not concurrent with this lease)
  - `spikes/storage/` `spikes/storage/**`

### `spikes/classfile/` — Writer C (sequential, not overlapping ffi)

- **Owner:** Writer C sequential lease (same line 87: “or split into
  sequential leases”).
- **Allow:**
  - `spikes/classfile/`
  - `spikes/classfile/**`
- **Deny:** common deny-list plus
  - `spikes/reachability/` `spikes/reachability/**`
  - `spikes/stack/` `spikes/stack/**`
  - `spikes/ffi/` `spikes/ffi/**`
  - `spikes/storage/` `spikes/storage/**`

### `spikes/storage/` — governor-scheduled sequential writer

- **Owner:** not named as Writer A/B/C in
  `goals/0001-architecture-falsification-spikes.md:83-88`.
  `docs/roadmap/INTERFACE-MAP.md:64` says “after correctness; sequential”.
  INFERENCE: a later sequential lease, not concurrent with A/B.
- **Allow:**
  - `spikes/storage/`
  - `spikes/storage/**`
- **Deny:** common deny-list plus
  - `spikes/reachability/` `spikes/reachability/**`
  - `spikes/stack/` `spikes/stack/**`
  - `spikes/ffi/` `spikes/ffi/**`
  - `spikes/classfile/` `spikes/classfile/**`

Oracle/reviewer: read-only; cannot edit spike implementations during
evaluation (`goals/0001-architecture-falsification-spikes.md:88`).

Governor: criteria, decisions, ADRs, `spikes/continuation-verdict.json`,
final verdict (`goals/0001-architecture-falsification-spikes.md:89`).

Untracked `agent-scratch/<run-id>/` in a writer’s own worktree is local
scratch, not a lease into the canonical tree, and is not committed
(`AGENTS.md` / `docs/roadmap/INTERFACE-MAP.md` disposable rules).

---

## 3. Protected surfaces as concrete paths

Mapped from `goals/0001-architecture-falsification-spikes.md:49-56` and
`oracle/0001/contract.json:53-67`. A delegated writer must never modify:

### Native-GHC oracle programs

- `oracle/0001/src/WeakKeyLive.hs`
- `oracle/0001/src/WeakKeyDeadCycle.hs`
- `oracle/0001/src/WeakChain.hs`
- `oracle/0001/src/NodupOnce.hs`
- `oracle/0001/src/DeepRec.hs`
- `oracle/src/Adt.hs` `Arith.hs` `Bottom.hs` `Hello.hs` `Seq.hs` (smoke)
- `scripts/run_oracle_0001.py`
- `scripts/run_oracle_smoke.py`

### Expected observations

- `oracle/expected/smoke.json`
- `oracle/expected/0001/` — **directory absent**; when created,
  `oracle/expected/0001/programs.json` (`scripts/run_oracle_0001.py:19`)
- `oracle/protected/` — **absent**; still named protected in
  `oracle/0001/contract.json:57`

### Experiment thresholds

- `oracle/0001/contract.json` (entire file; thresholds at lines 13-30)
- `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` (thresholds table lines 34-49;
  seeds 26-32; pins 11-24)
- `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md` (categories, not to be
  changed after outcomes: line 3)

### Accepted ADRs

- `docs/adr/0001-post-unarise-jstg-seam.md`
- `docs/adr/0002-explicit-semantic-stack.md`
- `docs/adr/0003-host-objects-with-semantic-reachability.md`
- `docs/adr/0004-runtime-owned-scheduler.md`
- `docs/adr/0005-native-ffi-profile-through-standard-ffm.md`
- `docs/adr/0006-versioned-compatibility-profiles.md`
- `docs/adr/0007-stable-haskell-ghc-9.14-origin.md`

### Source / profile pins

- `sources/manifest.json`
- `profiles/initial-profile.json`
- `flake.nix` `flake.lock`
- `artifacts/native-ghc/manifest.json`
- `artifacts/native-ghc/runtime-closure.json`
- `artifacts/cabal-install-317/manifest.json`

### Protected oracle data and remaining coordinator-owned surfaces

- `oracle/0001/contract.json`
- `oracle/0001/src/`
- `oracle/0001/evidence/`
- `goals/` (criteria and completion status)
- `AGENTS.md`
- `state/goal-state.json`
- `state/leases.json`
- `docs/architecture/REACHABILITY-AND-GC.md` (named by Goal 0001
  acceptance `goals/0001-architecture-falsification-spikes.md:95`)
- `docs/architecture/INVARIANTS.md`
- `docs/architecture/COMPATIBILITY-CONTRACT.md`

---

## 4. Production-module boundary

**What exists today as production / scaffold (not spikes):**

There is no `backend/`, `runtime/`, `jstg/`, or `boot/` tree
(`test -e` each → absent). Production code that *does* exist:

- root driver: `Makefile`, `flake.nix`, `flake.lock`
- Nix recipes: `nix/**`
- Python scaffold: `scripts/**`
- tests of that scaffold: `tests/foundation/**`, `tests/provenance/**`,
  `tests/docs/**`
- bound artifacts: `artifacts/**`

Reserved future production (empty): `patches/ghc/`, `jstg/`, `backend/`,
`runtime/`, `boot/` (`docs/roadmap/INTERFACE-MAP.md:68-76`).

**Rule (Goal 0001:53):** spikes may not introduce dependencies into
production modules.

**Checkable form** (for a later governor grep/lease hook, not implemented
here):

1. A *production path* is any tracked file whose path does **not** start
   with `spikes/` or `agent-scratch/`.
2. A spike file is any path under `spikes/`.
3. Forbidden: a production path that imports, `require`s, `#include`s, or
   Makefile/`flake.nix`/`nix/*.nix`-references a module whose source path
   is under `spikes/`.
4. Forbidden: adding a `make` target that compiles `spikes/` into
   `scripts/`, `nix/`, `tests/`, `artifacts/`, `backend/`, `runtime/`,
   or `jstg/`.
5. Allowed: spike-local tests under `spikes/<area>/**` that import only
   spike-local modules plus the JDK/FFM/native toolchain.

Until `spikes/` exists, the check is vacuously true. Creating `spikes/`
does not by itself violate the rule; wiring it into production does.

Unsafe/JNI/private JVM/`Thread.stop`/host stack introspection remain
forbidden in spikes (`goals/0001-architecture-falsification-spikes.md:54`).

---

## 5. Toolchain inventory

### JDK (FFM, `java -Xverify:all`, classfile)

| Item | Status | Evidence |
|---|---|---|
| Flake pin | **PINNED** | `flake.nix:54` `jdk = pkgs.temurin-bin-25`; `flake.nix:87,98` devShell `temurin-bin-25` / `JAVA_HOME` |
| Source pin | **PINNED** | `sources/manifest.json:192-204` id `jdk25`, origin `nixpkgs#temurin-bin-25`, version `25.0.3`, narHash `sha256-PShzS87awOlE5XWkxUGBd/58/F+AtE2ZMgFffKj4r8s=`; role `jvm-runtime-and-ffm` |
| Class-File API | **PINNED** as JDK standard | `sources/manifest.json:222-234` id `jdk-classfile-api`; notes “ObjectWeb ASM is not pinned unless Goal 0001 proves this API insufficient” |
| Profile | **PINNED** | `profiles/initial-profile.json:7-11` `jdk-25`, classfile 69, `bytecode_library` `jdk-25-classfile-api` |
| This host `java` | **PRESENT** | `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java` — OpenJDK Temurin 25.0.3+9 LTS |
| `javac` | **PRESENT** | same prefix, `javac 25.0.3` |
| `JAVA_HOME` | **PRESENT** | same store path |
| `java -Xverify:all -version` | **WORKS** | Temurin 25.0.3+9 |
| FFM `java.lang.foreign.MemorySegment` | **PRESENT** | `javap` shows the JDK 25 interface |
| `nix eval --raw .#jdk` | **PRESENT** | same store path as `JAVA_HOME` (read-only eval, not `nix build`) |

`scripts/doctor.py:7` does **not** check for `java`.

### Native GHC oracle (differential)

| Item | Status | Evidence |
|---|---|---|
| Bind | **PINNED** | `artifacts/native-ghc/manifest.json`; `profiles/initial-profile.json:12-14` GHC rev `2c2ebfa8…` |
| Binary on this host | **PRESENT** | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` |
| Bootstrap GHC in flake | **PINNED** | `flake.nix:55,88,99` `haskell.compiler.ghc984`; host `ghc` is 9.8.4. Smoke/0001 expected files must not be captured with this compiler (`oracle/README.md:7`) |

### Native C toolchain (FFM fixtures)

| Item | Status | Evidence |
|---|---|---|
| `cc` / `clang` on this host PATH | **PRESENT** | `/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/{cc,clang}` clang 21.1.8 `arm64-apple-darwin` |
| clang/llvm/gcc in `flake.nix` / `nix/*.nix` | **UNPINNED** | `rg clang\\|llvm\\|gcc flake.nix nix/*.nix` → no matches. `flake.nix:82-96` lists git, gnumake, python, temurin, ghc984, cabal-install, autoconf/automake/libtool/pkg-config, gmp, ncurses, zlib — not a C compiler |
| autoconf stack | **PINNED** in flake | `flake.nix:90-93` (Hadrian/native-ghc, not a spike C library recipe) |

INFERENCE: a `spikes/ffi/` native `.c` fixture cannot be built from the
declared flake packages alone; this host currently supplies clang from
outside that list.

### Storage microbench

| Item | Status | Evidence |
|---|---|---|
| JMH | **ABSENT** and **UNPINNED** | `command -v jmh` → absent; not in `flake.nix` / `nix/*.nix`. Goal 0001 test matrix names “JMH or equivalent” (`goals/0001-architecture-falsification-spikes.md:117`) |

### ASM

**UNPINNED** by design (`sources/manifest.json:234`). Not a blocker unless
the Class-File API is later proven insufficient.

---

## 6. Gaps and blockers

Assumptions Goal 0001 makes that do **not** exist yet:

1. **`spikes/` is absent.** All five deliverable trees
   (`goals/0001-architecture-falsification-spikes.md:60-64`) are missing.
   This map does not create them.
2. **`oracle/expected/0001/` is absent.** Trusted native 0001 capture has
   not been written. `scripts/run_oracle_0001.py:19` already points at
   `oracle/expected/0001/programs.json`. Goal 0001 completion record still
   says capture remains forbidden until Goal 0020 completes
   (`goals/0001-architecture-falsification-spikes.md:174`); Goal 0020 is
   `complete` in `state/goal-state.json` (0001 `depends_on` 0000 and 0020,
   status `ready`). The expected tree is still empty. Gate item 6
   (freeze expected outputs) is not done.
3. **`oracle/protected/` is absent** but listed in
   `oracle/0001/contract.json:57` and `docs/roadmap/FILE-OWNERSHIP.md:17`.
4. **`state/leases.json` has no leases.** Allow/deny lists in §2 are not
   yet machine-enforced.
5. **Goal 0001 is not `active`.** Pre-execution items 3–7 (doctor/check/ready,
   50-commit review, this map’s commit, freeze, activation commit) are
   outside this TASK (this TASK forbids commit).
6. **Native C compiler is UNPINNED in the flake** while present on this
   host PATH. Blocker for `spikes/ffi/` native fixtures if a clean
   `nix develop` does not provide `cc`.
7. **JMH is ABSENT and UNPINNED.** Blocker only for the storage
   microbench slice; “or equivalent” is allowed by the goal text, but no
   equivalent is pinned either.
8. **`scripts/doctor.py` does not look for `java`.** A missing JDK would
   not fail `make doctor`.
9. **`docs/roadmap/INTERFACE-MAP.md` names `spikes/…` as if leased.** Those
   paths are planned, not present. Do not treat that table as a tree
   survey.
10. **Writer C dual ownership of ffi and classfile** is sequential, not
    concurrent. A lease that allows both prefixes at once would violate
    `goals/0001-architecture-falsification-spikes.md:87`.
11. **Storage writer is unnamed** in the multi-agent decomposition. A
    governor must name the sequential lease before that spike starts.
12. **`oracle/0001/evidence/` already holds Goal 0020 provenance packages**
    (503 top-level dirs). It is protected. Spike evidence must not be
    written there under a writer lease.

No spike directories or spike code were created by this map.
