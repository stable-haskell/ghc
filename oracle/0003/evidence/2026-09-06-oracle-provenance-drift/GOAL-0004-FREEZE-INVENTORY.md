# Goal 0004 freeze inventory

Required by the goal's pre-execution reconciliation gate, step 6: *"Freeze any
oracle inputs, thresholds, seeds, expected outputs, profile/source manifests,
and decision criteria that this goal uses."* Shape follows
`docs/testing/GOAL-0003-FREEZE.md`.

**This is not the freeze.** It is the inventory the governor ratifies before
writing `docs/testing/GOAL-0004-FREEZE.md` (step 6) and marking the goal
`active` (step 7). Those two files/steps were not created or edited here.

- **HEAD measured:** `10681cb6c6b796b1531a99b9b74ce4b850857e57`
- **Date:** 2026-09-06
- **Method:** sha256 of the file on disk, or the live Nix store object named
  by a pin, or the integer/string read from the named source. Values are
  **measured now**, not copied from a document's prose. A document is cited
  only as *where the pin lives*.
- **Labels:** FACT = measured. ABSENT = the artifact is not in the tree or
  store; what would create it is named; no placeholder hash.
- **Lease column:** whether `scripts/agent_leases.py` `PROTECTED_PREFIXES`
  (including `_per_goal_protected()`, derived from `state/goal-state.json`)
  already refuses a leased `allow` of the path. "Needs a new entry" means the
  freeze can still *name* the value, but a Goal 0004 implementer can edit the
  file unless the governor adds a prefix or a task deny.

`state/goal-state.json` was not edited. Goal 0004 remains `blocked`. Goal 0003
is still `active` (`completion_commit` null). That is a gate-2 fact for the
governor, not something this inventory closes.

---

## Frozen inputs (candidates)

### 1. Pinned oracle GHC

**What.** The native GHC 9.14 oracle binary Goal 0004 uses whenever a test
still needs a Haskell compiler (sentinel, overlay, any remaining dump
regeneration). The kernel itself consumes JSTG, not GHC, but `make ready`
still runs those gates.

**Where the pin lives.** `artifacts/native-ghc/manifest.json`. Sentinel
Makefile `ORACLE_GHC` is the same `binary_path`.

**Measured now:**

| Field | Value | How |
|---|---|---|
| `artifacts/native-ghc/manifest.json` | sha256 `7a5ff5a61ab6d5123c4a0e8bfcc3511b61695e9fdd311eef54c918ee2c2c3043` (7476 bytes) | file hash |
| `nix_output_path` | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14` | JSON field; directory exists |
| `binary_path` | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` | JSON field; file exists |
| `binary_sha256` declared | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | JSON field |
| live `bin/ghc` sha256 | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | hashed the store file; **matches declared** |
| `nix_derivation` | `/nix/store/9zvzh4aylg7fbrxzkr7096b0bxc9060l-ghc-jvm-native-oracle-9.14.drv` | JSON field; file exists |
| live drv sha256 | `305e8322764d72b96ffe7fe26e51c0fcaa509303cf012aa653757020f3bcae31` | hashed the drv; matches `inputs.drv-file-sha256` |
| `nix_output_hash` | `sha256:11i3ib8jznyvb5wllclpppj288n4vy4mfx8f9aiks8sn56kh1x5d` | declared; not re-narhashed this joint |
| `ghc_rev` | `2c2ebfa8a18a017f023d3681efc98e6731281abd` | JSON field; matches `sources/manifest.json` and `profiles/initial-profile.json` |
| `ghc --version` | `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)` | ran the live binary |
| sentinel `ORACLE_GHC` | same `binary_path` | `patches/ghc/sentinel/Makefile` |

**`runtime-closure.json` disagreement (FACT, not repaired here).**
`artifacts/native-ghc/runtime-closure.json` hashes to
`b95273218981103e178178a647ae88fbf1e795d5a1745189777197416697e14d`
(840 bytes) and names output
`/nix/store/fwm0rr1nqbyaykayyba3pmv3cfqpl3c4-ghc-jvm-native-oracle-9.14`
with fingerprint `47dd173153f35f6c1191bdb60ac08699ce28043745584f27f89a012c4002c99d`.
That is the **superseded** binding recorded under
`manifest.json.reproducibility.supersedes`. The live oracle is `yvg3dxx4…`.
A freeze that says "the native-ghc artifact" must say which of these two
files is the pin. Do not silently treat them as one object.

**Why freeze.** A kernel test that regenerates dumps or runs GHC must not
retarget the oracle after seeing a result. Goal 0020 already paid for that.

**Lease:** `artifacts/native-ghc/` is **already PROTECTED**.

---

### 2. Compatibility profile and its schema

**What.** The named profile every 0004 compatibility claim must use
(ADR 0006 / INV-COMP-003): GHC source, JSTG ABI, RTS ABI, JDK, classfile
major, 64-bit machine model, bytecode library.

**Where the pin lives.** `profiles/initial-profile.json` (instance),
`schemas/profile.schema.json` (schema).

**Measured now** (`profiles/initial-profile.json` sha256
`59168430bc6e539d5a780cf593e5914face5519147666e65dbecaa8d52af32d0`,
717 bytes):

| Key | Value |
|---|---|
| `profile_id` / `source_profile` | `stable-ghc-9.14` |
| `jstg_abi` | `jstg-0.1-draft` |
| `rts_abi` | `ghc-jvm-rts-0.1-draft` |
| `jdk_profile` | `jdk-25` |
| `classfile_major` | `69` |
| `machine_model` | `jvm64` |
| `platform_profile` | `pure+ffm-darwin-aarch64` |
| `bytecode_library` | `jdk-25-classfile-api` |
| `integration_route` | `in-tree-backend-hook` |
| `ghc_origin` | `https://github.com/stable-haskell/ghc` |
| `ghc_rev` | `2c2ebfa8a18a017f023d3681efc98e6731281abd` |
| `bootstrap_ghc` | `9.8.4` |
| `word_bits` | `64` |

**Schema** `schemas/profile.schema.json`: sha256
`7845633b375816e89df06d90ff0f730c1c530caeac0b7a07332d2e1158b9a41f`
(1371 bytes). `machine_model` const `jvm64`, `word_bits` const `64`,
`bytecode_library` unconstrained string (the instance pins
`jdk-25-classfile-api`).

**Why freeze.** AC "Generated classes are byte-identical across repeated
clean builds **for the same inputs/profile**". Changing `bytecode_library`
to ASM, or `classfile_major` to 68, after seeing a verifier failure is
exactly retuning the bar.

**Lease:**

- `profiles/initial-profile.json` — **already PROTECTED** (exact path).
- `schemas/profile.schema.json` — **NOT in `PROTECTED_PREFIXES`**. Needs a
  new entry if implementers must not widen the schema (e.g. to admit ASM).

---

### 3. JSTG v1 surface the kernel consumes

The kernel's first AC is: consume only **validated** JSTG and reject an
unvalidated or feature-mismatched bundle. That is `features.check` then
`validate.validate`, then lower. It is not re-parsing STG dumps.

#### 3a. Normative spec

**Where.** `docs/spec/JSTG-V1.md`

**Measured now:** sha256
`358d3c301e48a30ecf5bebebc1a86aa325635b346672ec7484052e97f75f4a4c`
(10327 bytes).

**Why freeze.** JSTG major/minor semantics are governor-owned. Lowering
must not amend v1 to make a classfile emit.

**Lease:** **already PROTECTED** via `docs/spec/`.

#### 3b. JSON Schema / feature registry

**Where.** `schemas/jstg-v1.schema.json` (generated by
`patches/ghc/jstg/schema.py`; do not hand-edit).

**Measured now:** sha256
`62cdde05722fa53bd4f88d224eead13e6e1dab05157defbda585c2f93d1b32fd`
(1469 bytes).

**Why freeze.** A second schema, or a regenerated one that silently drops
a record kind, is a hidden second model (Goal 0003 AC9 / R1.6).

**Lease:** **NOT in `PROTECTED_PREFIXES`.** Needs a new entry (or protect
`schemas/`).

#### 3c. Golden bundle

**Where.** `patches/ghc/corpus/observed/bundle.txt`

**Measured now:** sha256
`9917dd52302baa8f5ed277397ce494d7b45d7d8c22c48c5e995e098615f631e1`
(1291 bytes). Matches `SHA256SUMS`. First line (magic)
`GHC-JVM-ADAPTER-BUNDLE-v0`. Seven `stg` digests, fifteen `export` lines,
three `ref` lines, six `ACCEPT` + one `REFUSE` (`unpackClosure#`,
`C7Reject.hs:15`).

**Why freeze.** AC3 of Goal 0003 and AC "consumes only validated JSTG" of
Goal 0004 are measured against this artifact, not against a bundle
regenerated to suit the emitter.

**Lease:** **NOT in `PROTECTED_PREFIXES`.** The Goal 0004 interface map
already recommends a *task* deny of `patches/ghc/corpus/observed/`; that
is not a lease prefix. **Needs a new `PROTECTED_PREFIXES` entry** if a
leased 0004 agent must not rewrite the golden document.

Related dumps (the bundle's `stg` digests cover these bodies; hashed now
so a freeze can pin them or explicitly decline to):

| Path | bytes | sha256 |
|---|---:|---|
| `C1Prim-stg.txt` | 1386 | `90b6edbd725202bccec15d9b46800c0af9712ce8c7946b55994ff7e118d8224c` |
| `C2Data-stg.txt` | 4776 | `c37af52785f874c006327d347d3f962168ed87e9b53586a23fd6fae2969c1303` |
| `C3Clos-stg.txt` | 2498 | `ee23fdcf0c407329088ad04fe1435ef948695b446f0ca9250d00f88db052500f` |
| `C4Rec-stg.txt` | 6601 | `a762728e266f1b3fe7d995ee53ce33ace45f163443ef21cc166ca80f4ac7f84c` |
| `C5Unar-stg.txt` | 1149 | `5a705c67a8170a12d917f0ab30e63667910ec5fe1346f2836d5a28a57e87a18d` |
| `C6Xmod-stg.txt` | 1141 | `0094bc628e65cf452774d4c16974d1de091cf60ad1d54c877e0f029e5995d0e5` |
| `C7Reject-stg.txt` | 806 | `599f70dbd1a92f4781e7220125d4e87fb7f4015ccbfa28534e3329d43f99afb2` |

#### 3d. Reader implementation (input, not rewritten as the kernel)

Measured so a freeze can name the reader the kernel must call:

| Path | sha256 | bytes | Lease |
|---|---|---:|---|
| `patches/ghc/jstg/canonical.py` | `63fff2f39935f996b77f0575a70b3183f0ab54a4824ce5cbcec01406362a0c82` | 4241 | **NOT protected** |
| `patches/ghc/jstg/features.py` | `3010f79239cd19dec8e2cb7d87225ada7ddd1c9a6a391994f6864dcfd7a69dc3` | 3737 | **NOT protected** |
| `patches/ghc/jstg/validate.py` | `d99847950382a376a001a5dbb54c2a82ff4e51cc2a2a96cef990b7b3f3762a98` | 15505 | **NOT protected** |

Live import: `features.MAGIC == "GHC-JVM-ADAPTER-BUNDLE-v0"`,
`SUPPORTED_FEATURES == frozenset()`, `OPTIONAL_PREFIX == "x-"`,
`KNOWN_HEADERS == {kind, not, scheme, unit, modules}`.

**Policy file** `docs/policy/JSTG-VERSION-POLICY.md`: sha256
`c2b6591fa0b58117a72d10c230d6f5c9a5233a06cda7c3ae4bf3f3fa62790f0d`
(3107 bytes). **NOT protected.**

**Goal 0003 freeze** `docs/testing/GOAL-0003-FREEZE.md`: sha256
`c459b95e3d55daaf98602963ceba259154bd6503eec76a76daf8153b55f26c04`
(4734 bytes). **Already PROTECTED** (per-goal freeze path).

---

### 4. Classfile spike outputs Goal 0004 builds on

**What.** The splitting/verifier spike is the closest existing kernel.
Tracked output is one file. Generated classfiles under `out/path-a` and
`out/path-b` are not tracked.

**Where.** `spikes/classfile/out/jvm-outcomes.txt`

**Measured now:** sha256
`7252ae8c99ddcadfdb4d971d745615e1b60b8d7d63928adbe4a2cec4f904c3ea`
(1385 bytes). `git ls-files spikes/classfile/out` is exactly this file.

Recorded inside that artifact (FACT, read from the file, not from REPORT.md):

| Case | status | notes in the artifact |
|---|---|---|
| JVM-001 | PASS | pairs=4018 methods=3 maxCode=7999 splitBlockMax=8000 seed=20260821 xverify=true |
| JVM-002 | PASS | cases=2004 methods=3 maxCode=8000 xverify=true |
| JVM-003 | PASS | symbols=16370 classes=2 maxPool=16378 poolMax=65535 xverify=true |
| JVM-004 | PASS | depth=34 methods=35 xverify=true |
| JVM-005 | PASS | N=30 mismatches=0 rule-of-three-bound~=0.1 fp0=`ef40f1f38f5647f54cd92ed14278ae400ae2f3ca34f2cbd2aec446cd9c1ce14d` |
| JVM-006 | PASS | rejected=true emitted=false (malformed: unclassified-op; no JVM refusal exercised) |
| joint | PASS | |

`fp0` is a classfile digest the spike reported. It is **not** a kernel
golden and must not be treated as one until a 0004 test re-measures it.

**Why freeze.** AC "adversarial oversized input is deterministically
split/sharded" and "every emitted class passes … `java -Xverify:all`"
are the same claims this spike already scored. Recalibrating the
outcomes file after a kernel run is retuning the bar.

**Lease:** **NOT in `PROTECTED_PREFIXES`.** Interface map recommends a
task deny of `spikes/classfile/out/`. Needs a new lease entry to make
that mechanical.

**Limits source** `spikes/classfile/src/ghcjvm/classfile/Limits.java`:
sha256 `885310bb8da37d0a1d7eb00c4a7db989daa2d30d82a893905d154f654525f82b`
(738 bytes). **NOT protected.**

---

### 5. JDK version the spikes pin, and where that pin lives

Four independent pins, measured to agree on **JDK 25 / classfile major 69**:

| Pin | Where it lives | Measured value |
|---|---|---|
| Profile | `profiles/initial-profile.json` | `jdk_profile=jdk-25`, `classfile_major=69`, `bytecode_library=jdk-25-classfile-api` |
| Goal 0001 contract | `oracle/0001/contract.json` `jdk_profile` | `jdk-25` |
| Goal 0001 experiment contract | `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` | prose: `jdk-25` (Temurin), classfile 69 |
| Nix package | `flake.nix` `packages.jdk` / `devShells.default` | `pkgs.temurin-bin-25`; `JAVA_HOME = "${pkgs.temurin-bin-25}"` |
| nixpkgs lock | `flake.lock` `nodes.nixpkgs.locked` | rev `07e1d92cdc0ed416cfa11ff3ca40d17e61cfba7a`, narHash `sha256-PShzS87awOlE5XWkxUGBd/58/F+AtE2ZMgFffKj4r8s=` (`lastModified` 1787172299) |
| Spike compile | `spikes/classfile/Makefile`, `spikes/reachability/Makefile`, `spikes/deadlock/Makefile` | `javac --release 25` |
| Spike run | `spikes/classfile/Makefile` | `java -Xverify:all` |

**Live JDK on this host (not the pin; a realisation of the pin):**

| Field | Measured |
|---|---|
| `JAVA_HOME` | `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3` |
| `java -version` | `openjdk version "25.0.3" 2026-04-21 LTS` / `Temurin-25.0.3+9` |
| `java.specification.version` | `25` |
| `java.class.version` | `69.0` (matches `classfile_major` 69) |
| `bin/java` sha256 | `0a1eea36b7899323b32caab6f1d0e416ad7208792b076391278062efab4b15d8` |

`spikes/stack/Makefile` and `spikes/storage/Makefile` compile with
unadorned `javac` (no `--release 25`). The stack spike still runs on this
JDK. A 0004 freeze should say whether kernel javac/java **must** use
`--release 25` / `-Xverify:all` (classfile spike) or inherit the stack
Makefile's unversioned `javac`.

**Why freeze.** Switching JDK or classfile major after a verifier failure
is retuning. ADR 0006: every claim names the JDK profile.

**Lease:**

- Profile instance: **PROTECTED**.
- `oracle/0001/contract.json`: **PROTECTED**.
- `flake.nix` / `flake.lock`: **NOT protected.** Needs a new entry if a
  0004 agent must not retarget `temurin-bin-25`.
- Spike Makefiles: **NOT protected.**

No ASM (or other bytecode-library) pin exists. `bytecode_library` is
`jdk-25-classfile-api`. An ASM jar hash is **ABSENT** because there is no
ASM dependency to hash. Creating one would be a profile change.

---

### 6. Seeds and thresholds a backend test would inherit

Source of truth for numbers that appear in both the contract and the
spike: `oracle/0001/contract.json` sha256
`9566ccf0586b577a27948600eb20f210f910142032ccb1fac57ce1a64ba5a268`
(12191 bytes) — **already PROTECTED**. Prose copy:
`docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` sha256
`764f6500425cb3ea228accc79a86fea9cf15b15487e0eb1211613c09a24a7b38`
— **already PROTECTED**.

Read from `contract.json` now:

| Name | Value | Inherited by 0004 kernel tests? |
|---|---:|---|
| `seeds.classfile_adversarial` | `20260821` | **yes** — `Limits.SEED` / `new Random(Limits.SEED)` |
| `thresholds.classfile_method_code_max` | `65535` | **yes** — `Limits.METHOD_CODE_MAX` |
| `thresholds.classfile_constant_pool_max` | `65535` | **yes** — `Limits.POOL_MAX` |
| `thresholds.split_block_code_max` | `8000` | **yes** — `Limits.SPLIT_BLOCK_MAX` |
| `thresholds.direct_call_fuel` | `64` | **yes** — `Thresholds.DIRECT_CALL_FUEL` (bounce / block ABI) |
| `thresholds.java_accelerator_max_frames` | `256` | **yes** — `Thresholds.JAVA_ACCEL_MAX_FRAMES` |
| `thresholds.haskell_logical_stack_limit` | `10000` | **yes** — `Thresholds.HASKELL_LOGICAL_STACK_LIMIT` |
| `seeds.reachability_random_graphs` | `20260820` | no (0004 non-goal); deadlock spike reuses it |
| `seeds.storage_microbench` | `20260822` | no (STOR-001 is not a kernel property) |
| `thresholds.storage_iterations` | `100000` | no |
| `thresholds.storage_wall_seconds_max` | `120` | no |
| `thresholds.hrp_*` | 1024 / 64 / 10000 / 32 | no (reachability pass is not a 0004 deliverable) |
| `thresholds.spike_wall_seconds` | `7200` | operational, not a classfile limit |
| `thresholds.spike_no_output_seconds` | `600` | operational |
| `thresholds.spike_max_processes` | `12` | operational |
| `thresholds.spike_max_log_bytes` | `524288000` | operational |

Live spike constants match the contract for every overlapping name
(`Limits.java` SEED/METHOD/POOL/SPLIT; `Thresholds.java` fuel/frames/limit).
`Thresholds.verifyAgainstContract()` aborts on drift.

**`N_REPEATS = 30` is not in the contract.** FACT:
`Limits.N_REPEATS == 30` in `Limits.java`; `contract.json` `thresholds`
has no repeat-count key. `agent-scratch/goal-0001/FREEZE-CRITERIA.md`
(and the committed copy under `oracle/0001/evidence/2026-09-04T120000Z-0001-activation-freeze-and-map/FREEZE-CRITERIA.md`)
says *"E7's N = 30 is withdrawn as a pinned threshold. The contract sets
no repeat count. N remains a quantity that must be REPORTED with its
bound under R2."* JVM-005 still records `N=30` and
`rule-of-three-bound~=0.1` in the tracked outcomes file.

A Goal 0004 freeze **must decide**: inherit `Limits.N_REPEATS=30` as a
kernel determinism repeat count, or inherit the contract's "report N with
a 3/N bound, never claim zero" rule and leave 30 as a spike-local
reporting choice. Do not freeze both as if they agreed.

**Lease for Limits.java / Thresholds.java:** **NOT protected.** The
*numbers* are protected only while they continue to be read from
`oracle/0001/contract.json`. A 0004 copy that stops reading the contract
can drift. The freeze should require kernel tests to read the contract
(or to duplicate the values *and* assert equality, as `Thresholds.java`
does).

---

### 7. Other inputs 0004 must not retune

| Path | sha256 | Why freeze | Lease |
|---|---|---|---|
| `sources/manifest.json` | `962988f652980005835396980339ceebf0f81321e89b15db930b819a6c607083` (9582 bytes) | GHC origin/rev/narHash | **PROTECTED** |
| `docs/adr/0002-explicit-semantic-stack.md` | `e0b2e82b6dbc228490426f7b0269bf9f0ab4d975e59fb5ed8bdb600fcd92a58e` | INV-STACK / bounce | **PROTECTED** (`docs/adr/`) |
| `docs/adr/0003-host-objects-with-semantic-reachability.md` | `e931eed0d98bcfb8a9903c8c2a9c6cddde2267b98f8d38264d6d254ad607d5c1` | host objects; no packed guest heap | **PROTECTED** |
| `docs/adr/0006-versioned-compatibility-profiles.md` | `cb76f7965215913178991ec791fd6196aa6e4f61f709809347de59f684ef1428` | every build names the profile | **PROTECTED** |
| `docs/adr/0009-jstg-v1-scope-is-corpus-bounded.md` | `2f6c398445486237092f0df86aafbf416e447b88a0905da8a0e0da9ceedfc4fc` | reserved features; kernel must refuse `requires` | **PROTECTED** |
| `docs/architecture/INVARIANTS.md` | `2389d06e4ac537ab48cba00562dcce3f8aa3d891b627a61d2e70cea61f41b2ce` | I-001..I-063 | **NOT protected** |
| `docs/architecture/GOAL-0004-INTERFACE-MAP.md` | `caac499e75f0785be651e42de22529cd073f88aafb6ed818cbeceeaeb64e85cc` | path/ownership already committed (step 5) | **NOT protected** |
| `flake.nix` | `a81f91f990507e5077ff3e378d38fcfd208ff09b8d5fac7ea712c6095df31bd4` | JDK + GHC pins | **NOT protected** |
| `flake.lock` | `af3770c606020fd9ad7fd78e440ab1f0e0c4599b44441c5126e9c413f52b0a81` | nixpkgs + ghc-src locks | **NOT protected** |
| `backend/src/Placeholder.java` | `8cda790bbd4f0ebe74becea432598b0499e612e45c04a5e4bc402403f2083f5c` | current IMPLEMENTABLE surface (`package jvmghc.backend`) | **NOT protected** — 0004 is allowed to replace this |
| `spikes/stack/results/stack-cases.txt` | `51bbcfd5078d2d8ce7cd66c8547a91e04bcaf253d576483247a782c5e3111b66` | spike fixture; host-variable; not a kernel golden | **NOT protected** |

---

## Frozen interpretations of the acceptance criteria (candidates)

Fixed *before* implementation so they cannot be relaxed later. The
governor ratifies or rewrites these in the real freeze. They are not
active yet.

1. **"Consumes only validated JSTG"** means the kernel calls
   `features.check` then `validate.validate` on a `canonical.Bundle` and
   refuses on any REJECT / error **before** emitting a class. Re-parsing
   STG dumps, or calling `refuse.py`, is not that check. A feature-mismatched
   bundle is one with a `requires` value (`SUPPORTED_FEATURES` is empty).

2. **"Byte-identical across repeated clean builds"** means the same
   inputs + the frozen profile produce the same classfile bytes. N repeats
   report a 3/N bound and never establish zero (Goal 0003 freeze item 5,
   Goal 0001 R2). Whether N is 30 is the open decision in §6.

3. **"Passes `java -Xverify:all` before qualification"** means the
   emitted class is written to disk and that JVM, with `-Xverify:all`,
   loads it. A library `ClassFile.verify` pass alone is not the criterion.
   Missing file is not a verifier rejection (`LoadCheck.java` / JVM-006).

4. **"Deterministically split/sharded without overflow"** means planning
   happens **before** emission, not retry-after-`ClassFormatError`. Limits
   are the contract's 65535 / 65535 / 8000, not values fitted to a failing
   fixture.

5. **"No mutable Haskell CAF/evaluation state in `<clinit>`"** means
   INV-RTS-003 / I-023: generated `<clinit>` may not evaluate Haskell.
   Presence of a `<clinit>` that only registers immutable info/shape is
   not a failure; evaluating a thunk there is.

6. **"JVM IR is testable independently of bytecode-library objects"**
   means a second representation that is only an ASM / Class-File API
   object graph is a hidden model (Goal 0003 AC9). The IR is inspectable
   without calling `ClassFile.of()`.

7. **"Fresh independent review"** means a reviewer with no authorship of
   the kernel, reading the working tree, not a diff.

**Vacuous-pass guard, same as Goal 0003:** a criterion whose control has
not been observed failing is not satisfied. In particular, a verifier
test that never writes a class, and a determinism test whose two paths
are the same directory, are not evidence (JVM-005 / JVM-006 already
exist to name those holes).

---

## ABSENT — do not invent a hash

| Missing artifact | What would create it | Lease of the *path* |
|---|---|---|
| `docs/testing/GOAL-0004-FREEZE.md` | Governor writes it after ratifying this inventory (step 6). **Not created here.** | **Already PROTECTED** (per-goal freeze path; file need not exist) |
| `oracle/0004/evidence/` | First 0004 evidence package, after the goal is `active` | **Already PROTECTED** (per-goal evidence prefix; dir need not exist) |
| `oracle/0004/` (the parent) | Creating `oracle/0004/evidence/` | **NOT protected** (only `…/evidence/` is) |
| `runtime/` | Goal 0005+ / a 0004 choice to put runtime classes there. `boundary.py` treats it as optional. | **NOT protected** |
| Kernel emitter / JVM IR / generated `.class` goldens | Goal 0004 implementation under `backend/` | **NOT protected** — this is the IMPLEMENTABLE surface |
| ASM (or other) bytecode-library artifact | A profile change away from `jdk-25-classfile-api` | n/a |
| Repeat-count key in `oracle/0001/contract.json` | An explicit goal-0001 contract revision. Today the key does not exist. | contract file is PROTECTED; the *value* is ABSENT |
| Goal 0003 completion commit | Completing Goal 0003. `state/goal-state.json` still has 0003 `active`, `completion_commit` null. | `state/goal-state.json` PROTECTED; not edited |

`docs/testing/GOAL-0001-FREEZE.md` is also ABSENT as a file (the 0001
freeze lives in `GOAL-0001-EXPERIMENT-CONTRACT.md` + `contract.json`).
The lease still protects that unused path.

---

## Lease summary for the governor

Already covered by `PROTECTED_PREFIXES` (including `_per_goal_protected`):

- `artifacts/native-ghc/` (manifest + runtime-closure)
- `profiles/initial-profile.json`
- `docs/spec/` (JSTG-V1.md)
- `oracle/0001/contract.json`, `oracle/0001/src/`, `oracle/0001/evidence/`
- `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md`
- `docs/testing/GOAL-0003-FREEZE.md`
- `docs/testing/GOAL-0004-FREEZE.md` (path only)
- `oracle/0004/evidence/` (path only)
- `sources/manifest.json`
- `state/goal-state.json`
- `docs/adr/`
- `goals/`, `AGENTS.md`

**Needs a new `PROTECTED_PREFIXES` entry** if a leased 0004 agent must
not edit the freeze input:

- `schemas/profile.schema.json`
- `schemas/jstg-v1.schema.json` (or `schemas/`)
- `patches/ghc/corpus/observed/` (golden bundle + dumps)
- `docs/policy/JSTG-VERSION-POLICY.md`
- `flake.nix` / `flake.lock` (JDK + nixpkgs pin)
- `spikes/classfile/out/` (tracked outcomes)
- `spikes/classfile/src/ghcjvm/classfile/Limits.java` — *or* require the
  kernel to keep reading `oracle/0001/contract.json` so the lease on the
  contract is enough
- `docs/architecture/INVARIANTS.md`

Task-deny (already recommended by the interface map, not a lease prefix):
`nix/`, `patches/ghc/corpus/observed/`, `spikes/*/results/`,
`spikes/classfile/out/`.

---

## What this inventory does not decide

- Whether Goal 0004 may start while Goal 0003 is still `active`.
- Which native-ghc file is canonical (`manifest.json` `yvg3dxx4…` vs
  `runtime-closure.json` `fwm0rr1n…`).
- Whether kernel determinism inherits `N=30` or only the 3/N reporting rule.
- Whether kernel `javac` must pass `--release 25`.
- The JVM IR / block ABI themselves — sequence step 1 after freeze.

Those are the governor's, in the freeze document this inventory is for.
)
