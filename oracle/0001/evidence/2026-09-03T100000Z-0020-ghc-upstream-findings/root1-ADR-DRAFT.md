<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR DRAFT — Carry a source patch on the pinned GHC to fix export-warning ABI-hash nondeterminism (ROOT1)

Status: **draft, not accepted, not filed**. This is the ADR that
`AGENTS.md` requires ("Difficult architecture ... questions receive a
fresh read-only adversarial review before a decision. Record the
decision in an ADR or goal") before anyone applies
`root1-stable-sort.patch` to a tracked build. It is written to sit
alongside `docs/adr/0007-stable-haskell-ghc-9.14-origin.md` if accepted,
as `docs/adr/000N-<slug>.md`. This agent did not apply the patch, did not
change `sources/manifest.json`, and did not touch
`goals/0020-native-ghc-reproducible-oracle-provenance.md`.

- **Status:** proposed (draft only)
- **Date:** 2026-09-02
- **Goal:** 0020 (protected surface: `ghc-src` rev/narHash pin)

## Context

`compiler/GHC/Tc/Gen/Export.hs:656-663` in the pinned `ghc-src`
(`github:stable-haskell/ghc`, rev
`2c2ebfa8a18a017f023d3681efc98e6731281abd`, narHash
`sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`, bound by ADR 0007
and `sources/manifest.json`) sorts aggregated export-list warning entries
with `Ord Name`:

```haskell
$ sortBy (\(n1, _, _) (n2, _, _) -> n1 `compare` n2) export_warn_spans
```

`Ord Name` is `GHC.Types.Name.cmpName`, which compares `n_uniq` via
`nonDetCmpUnique`. GHC's own doc comment on `instance Ord Name` says
this "is not stable across deserialization or rebuilds" and points at
`stableNameCmp` for a deterministic alternative. Uniques are assigned
run-dependently under parallel compilation (`-j`), so the relative order
of these warning entries — and therefore `mi_warns`, which is part of
the module's ABI fingerprint (via `insertWarnExports` and
`toIfaceWarnings`) — is not deterministic across otherwise-identical
`-j` builds. Observed on a real build: `base:Data.Enum`'s two
`DEPRECATED` entries for the `Bounded(..)` export (`minBound`/
`maxBound`) swapped order, flipping the ABI hash
(`8aa3866f…` → `acc960d4…`) and cascading into
`package.conf.d/base-4.22.0.0.conf`'s `abi:` field and `package.cache`.

This project already treats `ghc-src`'s exact rev+narHash as a bound
identity, not a version string (ADR 0007). Goal 0020 exists specifically
to bind the native GHC oracle binary to that identity by a reproducible,
hashed, offline artifact chain, and lists `sources/manifest.json`'s
`ghc-src` rev/narHash as a protected surface "unless a separately
reviewed pin-bump ADR says otherwise." `AGENTS.md` INV-TEST-001 says
native GHC differential oracles "cannot be edited by the implementation
slice they evaluate," and `docs/architecture/INVARIANTS.md` I-060 requires
"implementation and oracle ownership are separated." Patching the pinned
GHC frontend source is, by construction, editing the oracle.

The project also already has a working, precedented alternative for a
closely related class of problem. Goal 0020's `nix/native-ghc.nix`
determinism work (E1–E5, evidenced in
`oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/`) makes
the *compiler build itself* reproducible entirely through build-recipe
and wrapper engineering — store-dir/build-dir rewriting, C
`-ffile-prefix-map`, `-fobject-determinism`, and, concretely, `E5
P-DET-THREADS`: `THREADS=1`, `enableParallelBuilding = false`, plus a
`C3` wrapper coercion of `-jN` → `-j1` in the optP argv transform — with
zero edits to GHC's own compiler source. `AGENTS.md` rule 14 explicitly
forbids extending that toolkit further (`E6`/`E7`). No prior work in this
repository has patched GHC's frontend semantics; the one precedent for
carrying *any* patch on `ghc-src` (ADR 0007 §4, the Goal 0002 post-unarise
backend hook, "applied as a patch overlay in this repository until Goal
0019 lands it on Stable Haskell") is a structural extension needed to
exist at all, not a bugfix to existing GHC behavior.

The operator has authorized preparing this patch and has stated tests
must accompany it (see `REGRESSION-TEST.md`). This ADR is the explicit,
even-handed record the rules require before anyone actually carries the
patch into a tracked build.

## Decision (proposed)

Carry `root1-stable-sort.patch` as a source-overlay patch on `ghc-src`,
applied at the same point in the build pipeline ADR 0007 §4 identifies
for the Goal 0002 patch overlay, and file it upstream at Stable Haskell /
GHC HQ per `UPSTREAM-REPORT.md` so this repository's fork surface can
retire the patch once it lands there (Goal 0019's "upstream patch
inventory and minimized long-lived fork surface").

This decision is **not yet accepted**. It requires, at minimum:

1. A committed record of exactly which `ghc-src` file(s) diverge from the
   pinned rev/narHash, with the patch's SHA-256 pinned alongside it (the
   same discipline `sources/manifest.json` already applies to every other
   input).
2. `REGRESSION-TEST.md`'s two test levels landed (or an explicit,
   separately reasoned waiver), so the patch is a tested behavior change,
   not an unverified source edit.
3. Confirmation that patching does not itself become the mechanism by
   which the artifact's identity is asserted (see Risks, "moves the
   target" below) — i.e. this ADR, once accepted, is the record of that
   identity change, not a silent one.
4. A fresh read-only adversarial review before the patch is first
   applied to any build this project treats as authoritative (`AGENTS.md`
   rule 7: "Difficult architecture ... questions receive a fresh
   read-only adversarial review before a decision").

## What changes

- **Source:** one line in `compiler/GHC/Tc/Gen/Export.hs`
  (`aggregate_warnings`'s `sortBy` comparator: `compare` → `stableNameCmp`).
  No import changes (`GHC.Types.Name` is already imported unqualified;
  `stableNameCmp` is already in that module's export list). See
  `root1-stable-sort.patch`.
- **Identity:** `ghc-src` is no longer bit-identical to upstream rev
  `2c2ebfa8a18a017f023d3681efc98e6731281abd`. The **rev and narHash in
  `sources/manifest.json` do not change** (this is a source *overlay*,
  the same shape ADR 0007 §4 already establishes for the post-unarise
  hook, not a rebase to a new upstream rev) — but the *tree actually
  built* is no longer exactly what that rev/narHash denote. Whatever
  mechanism resolves `ghc-src` for a build must apply this patch
  deterministically and record that it did (a patch-set hash, alongside
  the rev/narHash, the same way `sources/manifest.json` records
  `cabal-src`'s and every other input's exact identity). This ADR, if
  accepted, is that record for `Export.hs`; a full mechanism (where the
  patch lives, how it's applied, how its own hash is pinned) is Goal
  0020/0002 implementation work, not decided here.
- **Native oracle binary:** the oracle compiler Goal 0020 is chasing a
  reproducible artifact identity for would, after this patch, be a
  *patched* Stable Haskell GHC 9.14, not stock. Every compatibility claim
  this project makes (INV-COMP-003: "Compatibility claims always name GHC
  source profile...") must name the patch, not just the rev.
- **Downstream ABI hashes:** any package already built/cached against
  the unpatched compiler's (nondeterministic) export-warning ordering has
  an ABI hash that the patched compiler will not reproduce for modules
  that hit this code path. This is a feature (that's the bug being
  fixed), but it invalidates any existing cached build artifact that
  happened to be captured mid-flip.

## Why (the case for patching)

- The bug is real, single-line, upstream-documented (GHC's own doc
  comment names `stableNameCmp` as the fix for exactly this class of
  instability), and has already manifested in a real build of `base`.
- `-j1`-everywhere (the alternative, below) is a standing tax on every
  future build, forever, for every user of this project's GHC, to work
  around one specific renamer bug. A one-line upstream-shaped fix removes
  the tax at its source.
- I-063 ("Release artifacts are reproducible and content-addressed")
  argues *for* fixing real nondeterminism sources, not just papering over
  them with serialized builds.
- There is already a repository precedent (ADR 0007 §4) for carrying a
  source-overlay patch on `ghc-src` pending upstream landing, so this is
  not a novel category of change to the project's discipline — only a
  novel *reason* (bugfix vs. structural extension) for using that
  category.

## The alternative: `-j1` everywhere, no patch

Force serial compilation (`-j1`, or equivalently this project's own `C3`
`-jN`→`-j1` coercion pattern already used for the *compiler's own build*)
for any build whose ABI-hash determinism matters, and do not patch
`ghc-src` at all.

**Cost, stated honestly:**

- Slower builds, always, for as long as this project depends on the
  unpatched compiler — not a one-time cost. For a project whose stated
  end-state includes packaging a release build (Goal 0019) and running
  differential oracle corpora repeatedly (Goal 0001+), a permanent `-j1`
  tax on every GHC invocation that touches export warnings is a real,
  recurring resource cost, not a rounding error.
- It does not fix the bug; it avoids triggering it. Any consumer of this
  project's GHC (or of Stable Haskell's GHC generally) who compiles with
  `-j>1` still hits the nondeterminism. `-j1` is a local workaround, not
  a contribution back to Stable Haskell.
- It does not compose: `-j1` has to be re-derived and re-applied at every
  call site that builds Haskell packages with this compiler (Goal 0020's
  own oracle build, any future package build, any user-facing build this
  project ships), the same way `E5 P-DET-THREADS` had to be applied
  specifically inside `nix/native-ghc.nix`'s wrapper rather than being a
  property of the compiler itself.

**Benefit, stated honestly:**

- **Needs no pin change, no patch, no patch-hash bookkeeping, and no ADR.**
  `sources/manifest.json`'s `ghc-src` rev/narHash stay exactly what ADR
  0007 bound them to, with zero identity risk and zero new protected-
  surface bookkeeping.
- Zero risk of a patch bug, patch-application drift, or a patch silently
  going stale against a future rebase.
- Directly consistent with this project's actual track record so far:
  every determinism fix landed to date (E1–E5) has been build-recipe/
  wrapper-level, and `AGENTS.md` rule 14 has already drawn a hard line
  against extending that toolkit further (E6/E7) — `-j1` for this
  specific bug is smaller and more conservative than even those already-
  authorized techniques, not a new category.
- Preserves I-060/INV-TEST-001's ownership separation with zero
  interpretation required: the oracle is untouched, full stop.

## The risk this ADR must name honestly: patching moves the target

The pinned rev+narHash exist so that "the GHC source profile" is a fixed,
independently checkable fact, not a moving target this project controls.
Goal 0020's entire objective is proving the native oracle binary is
*cryptographically bound* to that fixed fact, precisely so this project
cannot quietly reshape its own exam. Patching `Export.hs` to make the
*oracle's own output* more reproducible is, structurally, exactly the
move that invariant exists to catch: the artifact whose reproducibility
we are trying to prove would, after this patch, be partly *authored by
the project being evaluated against it*, not purely inherited from
upstream. That the patch is small, well-motivated, and upstream-shaped
does not remove the structural risk — it only bounds it. A future,
less-scrupulous patch could hide behind this one's precedent. The honest
mitigation not the eliminated risk: every patch to `ghc-src` requires its
own ADR (this document's function), its own pinned patch-set hash
alongside the rev/narHash (not merged silently into "the pin"), and
Goal 0020/0001's differential-oracle role must be re-justified against a
*patched* GHC, not silently assumed to still hold. This ADR does not
resolve that re-justification; it flags it as a precondition of
acceptance.

## Consequences (if accepted)

- `sources/manifest.json` gains a patch-set field for `ghc-src` (exact
  shape TBD by whoever implements the overlay mechanism) sitting
  alongside, not replacing, the existing rev/narHash.
- Every compatibility/reproducibility claim this project makes about its
  GHC must name "pinned rev + this patch set," not the rev alone
  (INV-COMP-003).
- Goal 0020's AC6 (two clean builds reproduce the same binary hash) must
  be re-verified against the *patched* recipe once carried — the patch
  changes the drv, so no existing AC6 evidence transfers.
- `REGRESSION-TEST.md`'s Level 1 (`testsuite/tests/determinism/determ025/`)
  and Level 2 (`tests/provenance/test_export_warn_stable_name_cmp_root1.py`)
  land as the tests-with-the-fix requirement, per `AGENTS.md` rule 4.
- `UPSTREAM-REPORT.md` gets filed at Stable Haskell / GHC HQ; this
  project's fork surface for this bug is retired the moment it lands
  there (Goal 0019 discipline), at which point this ADR's status should
  move to superseded-by-upstream rather than staying open-ended.

## Consequences (if the alternative is chosen instead)

- No `docs/adr/` entry needed for `ghc-src` at all; this draft is
  discarded or kept only as a record of the considered-and-declined
  option.
- `-j1` (or this project's existing wrapper-coercion pattern) is applied
  at every build site whose ABI-hash determinism matters, starting with
  Goal 0020's own native-ghc recipe if it is not already serial there
  (`E5` already sets `THREADS=1`/serial build for the *compiler's own*
  build; this would additionally require the *oracle compiling other
  packages* to run `-j1`, which is a separate call site).
- The bug remains open upstream regardless (this project should still
  file `UPSTREAM-REPORT.md` even if it does not itself carry the patch —
  filing is a report, not a fork).

## Rejected alternatives

- **Do nothing / accept the nondeterminism.** Directly contradicts I-063
  and the operator's explicit determinism requirement; already falsified
  by the observed real-world `base:Data.Enum` symptom.
- **Post-process/normalize the ABI hash after the fact.** The same shape
  E6/E7-style "post-build normalizer" techniques `AGENTS.md` rule 14 and
  the E1–E7 proposal already reject for the compiler-build-reproducibility
  problem; would hide the nondeterminism rather than remove it, and does
  not fix `mi_warns` order for any consumer who inspects the interface
  directly.
- **Rebase `ghc-src` to a newer upstream rev that already contains this
  fix, if one exists upstream.** Not evaluated by this agent (out of
  scope for a "prepare a patch" task); if such a rev exists, it would
  still require ADR 0007's own "explicit pin-bump with hash verification"
  process, and could reintroduce unrelated upstream drift this project
  has not yet qualified. Worth checking before this ADR is accepted, not
  a reason to defer the patch-vs-`-j1` decision itself.
