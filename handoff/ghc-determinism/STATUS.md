<!-- SPDX-License-Identifier: Apache-2.0 -->
# GHC determinism — state of play

Independent work stream, spun out of jvm-ghc Goal 0020. Pick this up in a
**separate session and a separate git worktree**. It does not block, and is not
blocked by, any numbered jvm-ghc goal.

Mechanism detail lives in
`oracle/0001/evidence/2026-09-03T100000Z-0020-ghc-upstream-findings/README.md`.
This file is the state of play and the entry point.

---

## The win, stated precisely

Goal 0020's AC6 is a **disjunction**: reproduce the binary SHA-256 **or** the
Nix output hash.

**The binary clause is MET.**

| fact | value |
|---|---|
| `bin/ghc` SHA-256 | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` |
| method | preserve -> delete -> rebuild at the identical declared `$out` |
| realizations | 3 |
| clean pairs | 2 |
| differing files under `bin`/`lib`/`share` | **0** |
| derivation | `/nix/store/9zvzh4aylg7fbrxzkr7096b0bxc9060l-ghc-jvm-native-oracle-9.14.drv` |
| output | `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14` |
| `ghc_rev` | `2c2ebfa8a18a017f023d3681efc98e6731281abd` |

Bound in `artifacts/native-ghc/manifest.json`, enforced by
`scripts/verify_native_ghc_provenance.py`, which re-hashes the `bin`, `lib` and
`share` subtrees and **fails closed** on mismatch.

**The Nix-output-hash clause is NOT met**, and this must be stated wherever the
win is claimed: 248 files still differ per pair, all build-tree residue —
139 build-directory nonce files, `config.log` recording live host load, Cabal
`Binary` caches embedding timestamps, and one `ghc-iserv` `.hi`. Reachable only
by moving the build tree to a second output.

### What the win is not

`-j1` removes the **variation**. It does not fix GHC's **sensitivity** to
Unique order. Every root below is still live in upstream GHC. That is the
entire reason this work stream exists.

Two clean pairs **bound** a flip rate; they do not establish zero. Under `-j`
the observed rate was ~0.7, so one clean pair happens ~30% of the time by
chance and two ~9%. Confidence rests on the **mechanism** — a single worker
removes every schedule-dependent input — not on the draws. This inference
wrongly closed the root cause twice already.

---

## Three roots, found in order

Each looked like "the" answer at the time. Do not collapse them.

### 1. Link order — FIXED locally, upstream fix known, not filed

`--make` links in compile-completion order: `hptCollectObjects` unsorted
(`Pipeline.hs:413`), a bare `foldr` over the HPT in insertion order
(`PackageTable.hs:245-249`), upsweep inserting on completion
(`Make.hs:1087`). Under `-j` the link order, and the executable's bytes, is a
scheduling race.

Fixture: 20 runs at `-j` gave 2 link orders and 20 distinct hashes; 20 at `-j1`
gave 1 order and 1 hash.

Local remedy: coerce `-j1` on host make-mode compiles. Upstream fix: sort
`linkables` canonically in `link'`. **Not applied to the pinned source** —
that would move the `ghc-src` identity Goal 0020 exists to bind.

### 2. `Ord Name` -> `nonDetCmpUnique` — CONFIRMED, patch ready, not filed

`compiler/GHC/Tc/Gen/Export.hs:662` sorts export-warning spans with
`compare` on `Name`. `Ord Name` = `cmpName` (`Name.hs:598,643`) =
`nonDetCmpUnique` (`Unique.hs:271-283`). Warnings reach `mi_warns` and are **in
the ABI fingerprint**.

The irony to quote upstream: `Note [No Ord for Unique]` records that
`Ord Unique` was deleted *specifically to prevent this class of accident*.
`Ord Name` reintroduces it one level up, and this call site uses it.

Opposed-seed proxy: warning order flipped, ABI hash
`6b4e4b4c…` -> `49a38833…`, **every other fingerprint byte identical**,
seed-A rerun byte-identical. Seen in the real build on `base:Data.Enum`.

Fix: `compare` -> `stableNameCmp` (`Name.hs:603-620`; compares `NameSort` then
`OccName`, never the Unique). One line, no new import, applies cleanly.
Patch and GHC-idiom testsuite case are in the evidence package.

### 3. Core-level flip in `GHC.Cmm.Info.Build` — mechanism OPEN

Phenomenon is fact: `Build.o` differed `193,656 B` vs `193,336 B`; one build
introduces a join point around the `$sunion` specialisation, the other
duplicates the continuation.

`-fobject-determinism` does **not** cover this: it is documented
(`using-optimisation.rst:1063-1066`) as a Unique-*renaming* pass **before the
Cmm pipeline**. A Core-level decision on Unique order is outside its guarantee.

- **Ruled out:** `unique_values`, by two independent nulls — opposed seeds
  (byte-identical Core, join point under both) and strides
  `-dunique-increment in {1,2,3,7,13}` (byte-identical `Build.o`, 71 join
  points at every stride).
- **Untested:** `shared_state_order` — `NameCache`/`FastString` allocation
  order, which `-dinitial-unique` cannot reach because FastString uniques do
  not come from `genSym`.
- **Blocker:** the arrangement proxy is infrastructure-blocked. The
  reconstructed argv did not flag-fingerprint-match the 828 prebuilt
  interfaces, so `[Flags changed]` cascaded into ~580 recompiles. **Fixing the
  LBI argv replay is the prerequisite for any Root 2 mechanism claim.**
- **Narrowing available:** `-dverbose-core2core` puts `cafAnal3` absent from
  every intermediate `CoreToDo` dump and present only in final `-ddump-simpl`,
  placing the decision inside the **Simplifier's continuation-duplication
  heuristic**.

---

## Method traps, learned the hard way

- **Opposed `-dinitial-unique` seeds do not model `-j` nondeterminism.** Seeds
  give clean gap-free sequences; a `--make -j` session shares one atomically
  incremented `UniqSupply`, so a module sees run-varying *gaps*. GHC's own
  determinism idiom cannot see this class. This is why Root 2 reproduced under
  `-j` but not under seeds.
- **A zero-flip pair is not evidence of determinism.** Flip counts were 0, 2
  and ~5.
- **Small fixtures may lack contention depth.** 29 trials over three fixtures
  gave zero flips; the real defect surfaced at module #711 of 891.
- **`nix-build --check` is an unsound instrument on aarch64-darwin** for
  self-referential outputs. `needsHashRewrite()` is unconditionally true on
  Darwin, so `--check` builds into a `makeFallbackPath` scratch path and
  blind-rewrites hash parts after the builder exits, staling any hash a tool
  computed over those bytes. Use preserve -> delete -> rebuild.
- **`ugrep 7.8.4` is `grep` on this host and silently skips binary files.** It
  undercounted nonce files 14 vs 152. Use a byte-level scan.
