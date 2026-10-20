<!-- SPDX-License-Identifier: Apache-2.0 -->
# Target-artifact parameterization (SOURCE ONLY, UNRUN)

Reuse the existing export derivation `nix/ghc-internal-artefact.nix`
(Goal 0026 NX-5 core) for a fresh hosted target closure. Nothing here
evaluates, builds, or registers anything; it names the exact
parameterization the Muse-owned Nix wiring must carry.

## 1. Baseline under reuse (inspected, not restated from memory)

The derivation takes `{ lib, stdenv, ghcPin, ghcSrc, frontend, oracle }`
with `ghcPin` asserted 40-hex, sets `dontUnpack`/`dontConfigure`, and:

- Ground-truth module set: `(cd "$ghcLib" && find GHC -name '*.hi')`
  under `${oracle}/lib/*/ghc-internal-*/`, mapped to dotted names,
  `sort -u` into `modules.txt`.
- Generated sources: exactly one
  `${oracle}/stage2/build/host/*/ghc-internal-*/build` containing
  `GHC/Internal/Prim.hs`; passed as `-i"$genBuild"`.
- Native resources: first `${oracle}/lib/*/rts-*/include` containing
  `MachDeps.h` (`-I`), and exactly one stage2 `hsc2hs` on `PATH`.
- Compile: `${frontend}/bin/ghc-jvm-frontend --jstg-out …` from inside
  `$libSrc` with the traced XU-3 set `-O1 -this-unit-id ghc-internal
  -DBIGNUM_NATIVE -Wcompat -Wnoncanonical-monad-instances
  -XHaskell2010 -XNoImplicitPrelude`, `-isrc`, `-Iinclude`,
  `-I"$genBuild/include"`, `-outputdir` to a discarded scratch dir.
- Gate: emitted `*.jstg.json` count equals module count, else fail.
- Outputs: `$out/{jstg,classes,manifests}`; `classes/` empty;
  `manifests/artefact.json` schema `ghc-internal-artefact/0` with
  `ghc_pin`, `ghc_source_profile: stable-ghc-9.14`, `platform` from
  `stdenv.hostPlatform.system`, `jvm_version: 25`, `machine_model:
  64-bit`, `jstg_abi`/`rts_abi` null, `jstg_unit: ghc-internal`,
  `jstg_modules` count, exact `jstg_flags` list.

## 2. Exact fields to parameterize

New derivation arguments only (existing six inputs keep their meaning;
`oracle` stays the read-only Goal 0020 native oracle):

| Argument | Meaning |
|---|---|
| `targetProfile` | Hosted profile id, e.g. candidate `hosted-jdk25-v1`. Never `stable-ghc-9.14`. Recorded in the manifest as the NEW key `profile_id`, alongside the EXISTING baseline key `ghc_source_profile` (kept verbatim, never renamed to or conflated with the JSTG-doc key `source_profile`, which lives in a different seam). |
| `targetRequires` | Closed required feature list, e.g. `["managed-snapshot-v1"]`, travelling through the existing `requires` channel old consumers refuse as unknown. |
| `overlayHash` | Bind of the overlaid target sources/configuration (sha256 hex). Empty means unmodified native rebuild; non-empty names the scoped ADR 0015 exception. |
| `extraCPP` | Overlay `-D` flags only (e.g. target-only module switches). The XU-3 base flag list is retained verbatim, never edited. |
| `extraIncludes` | Overlay include dirs only; the three baseline `-I` entries are retained. |
| `outTag` | Output name suffix binding the profile (e.g. `ghc-internal-artefact-hosted-jdk25-v1`), so hosted outputs never share a store name with the native derivation. |

Retained verbatim: module enumeration method, flag set, in-src-tree
compile (relative `src/...` SrcLoc literals), count gate, empty
`classes/`, null `jstg_abi`/`rts_abi` until the M4 schema revision.

## 3. Retained `.hi` / `.o` / native-resource strategy

- `.hi`: rebuilt from the same pinned sources per the Goal 0031
  prerequisite (rebuild affected target `.hi` files from pinned
  source/configuration inputs). The ground-truth enumeration method
  is reused against the *target* install tree once it exists; until
  then the native enumeration is the input list, never the target
  claim.
- `.o`: the baseline discards `-outputdir` scratch. The target
  derivation retains needed `.o` files under `$out/obj/` (same
  relative layout) because the private TARGET package DB (section 5)
  references installed library files; retention is content-addressed
  by the build, never hand-placed.
- Native resources: `Prim.hs`/`PrimopWrappers.hs`, generated headers,
  `MachDeps.h`, and the oracle stage2 `hsc2hs` stay oracle inputs
  referenced by path, never copied into the hosted output. The
  target-only probe unit (`GHC.JVM.Internal.ManagedSpan`, S0 prep
  queue C) needs no new derivation input: exact new `foreign` labels
  travel the existing JSTG `foreign` encoding.

## 4. Matching `ghc-pkg` registration (never fabricated)

- The registrar is the oracle's own `ghc-pkg`
  (`${oracle}/bin/ghc-pkg`); no other `ghc-pkg`.
- `ghc-pkg` stores a SUPPLIED hash; it never generates one.
  The producer side — running the equivalent of `ghc
  --abi-hash` over the rebuilt unit (or Cabal's hash
  computation) and emitting the `<unit>.conf` carrying that
  hash — is OWED by the target builder and is not claimed
  here. A copied oracle conf with rewritten `import-dirs`
  is NOT a fresh fully-bound target closure: each target
  `<unit>.conf` is generated from the target build with
  resolved target unit/interface/library/include/
  dependency paths bound per target, never inherited host
  paths.
- Flow: generate target confs from the target build, then
  `ghc-pkg recache` followed by `ghc-pkg register` naming
  the TARGET_PKG_DB as the ONLY package database. Host
  global and user DBs are explicitly excluded from the
  stack (no `--global` selection, no `--user` registration,
  no host DB writes; exact exclusion flags are bound at
  implementation against the pinned ghc-pkg, not invented
  here). ABI hashes are read back via `ghc-pkg field <unit>
  abi` / `ghc-pkg dump` and recorded — a read-back of what
  the producer supplied, never an invention, null, or a
  native-unit hash copied onto a rebuilt one.
- Refusal: mixed-profile imports (a target unit importing a
  native DB unit id, or vice versa) fail at wiring time by
  keeping the two DB stacks disjoint (section 6), not by
  hash comparison.

## 5. Private TARGET package DB layout

Under the target output only (never inside the oracle store path):

```text
$out/target-db/<unit>-<version>.conf   # per-unit registrations
$out/target-db/package.cache           # written by ghc-pkg recache alone
$out/target-lib/<unit>/...            # retained .hi/.o install trees
$out/manifests/target-packages.json   # unit -> { conf, abi, import_dirs }
```

`target-packages.json` is a build-written record of what `ghc-pkg`
computed, in the same spirit as `artefact.json`; it is not an input
to registration.

## 6. Unit-closure binding design

- The whole validated target-program unit closure is allowlisted
  from the program record: the bootlib-style index lists every
  target JSTG document with its sha256 plus a profile block. Three
  seams, three key vocabularies, never conflated: the INDEX profile
  block is the existing schema-1 keys (`ghc_version`, `ghc_src`,
  `frontend`, `frontend_sha256`, `jstg_abi`) extended only by the
  NEW keys `profile_id` (hosted value) and `requires` (closed
  vocabulary, uniqueness enforced at generation — sorted unique
  set, no duplicates, no unknowns); the ARTEFACT manifest keeps
  the existing baseline key `ghc_source_profile` (verbatim, plus
  new `profile_id`/`target_requires`/`overlay_hash` per the
  fixture); per-DOC JSTG profile blocks keep their own seam's
  keys (`source_profile`, ABI, features) where the schema
  requires them.
- No synthetic origin-declaring unit, no retagging of cached
  native JSTG as hosted. Index doc rows are named by the
  registered unit/interface association and must resolve
  against the target DB registration — a row naming an
  unregistered unit fails the fixture.
- Enforcement note (obligation, not claim): the current
  `parseBootIndex` pins `ghc_version 9.14` / `jstg-2.2-draft`
  and knows no `profile_id`/`requires`; the hosted gate must
  preflight `profile_id`/`requires` before that parser admits
  anything. The retention fixture (retention-fixture-spec.md)
  checks the fields exist with exact values; admission wiring
  stays Muse-owned.

## 7. Hosted outputs separate from the native oracle DB

- The oracle (`builtins.storePath` of
  `artifacts/native-ghc/manifest.json` `nix_output_path`,
  `ghc_rev 2c2ebfa8…`) is read-only: enumeration, includes,
  `hsc2hs`, `ghc-pkg` binary only. No write, no overlay, no
  recache into it.
- Hosted outputs live under the parameterized `$out` (`outTag`
  suffixed): `jstg/`, `obj/`, `target-db/`, `target-lib/`,
  `manifests/`. No hosted path is a prefix, suffix, or overlay of
  an oracle path, and the native oracle package DB is never on the
  target compile's `-package-db` stack.
