<!-- SPDX-License-Identifier: Apache-2.0 -->
# Regression tests for ROOT1 (export-warning ABI-hash nondeterminism)

Status: **prepared, not landed**. This agent's guardrails confine all
writes to `agent-scratch/2026-09-02-root1-fix/`; nothing here has been
copied into `tests/`, `testsuite/`, or `oracle/0001/evidence/`, and no
`Makefile` edit has been applied. Every path below is either the file's
*current* staged location or its *proposed* landing location — both are
stated explicitly so the integrating agent/coordinator can tell them
apart at a glance.

Two independent levels are needed, per the operator's standing
requirement that fixes come with tests:

1. a **GHC-level** test, in the shape GHC's own `testsuite/tests/determinism/`
   already uses for this bug class, that would catch a *recurrence inside
   GHC itself* (e.g. someone reverting the fix, or a similar bug appearing
   in a sibling aggregation site); and
2. a **repo-level provenance test**, in the shape this repository's
   `tests/provenance/` already uses, that pins the fix's *provenance and
   shape* (which line changed, what the replacement comparator actually
   compares, that no new import was needed) so a future edit to
   `Export.hs` or `Name.hs` cannot silently drift back to Unique-order
   comparison without a test noticing.

Both levels are designed around the same root cause: `Ord Name`
(`GHC.Types.Name.cmpName`) compares Uniques via `nonDetCmpUnique`, and
Uniques are assigned run-dependently under `-j`. Neither level requires
compiling GHC to *author*; only the GHC-level test requires compiling GHC
to *run*.

## Level 1 — GHC-level determinism test (`testsuite/tests/determinism/determ025/`)

### Why this shape

GHC's own testsuite already has exactly this test class:
`testsuite/tests/determinism/determ002` through `determ024` each
reproduce one "sorted/hashed by Unique instead of stably" bug. The
majority idiom (`determ003`, `determ005`, `determ007`–`determ022`) is:

```
$(RM) A.hi A.o
'$(TEST_HC)' $(TEST_HC_OPTS) -dinitial-unique=0        -dunique-increment=1  A.hs
$(CP) A.hi A.normal.hi
$(RM) A.hi A.o
'$(TEST_HC)' $(TEST_HC_OPTS) -dinitial-unique=16777215  -dunique-increment=-1 A.hs
diff A.hi A.normal.hi
```

The two `-dinitial-unique`/`-dunique-increment` seeds are opposed on
purpose: they force the *same* source to have its Names assigned Uniques
in materially different absolute and relative order between the two
compiles, which is the deterministic, non-flaky way to simulate what `-j`
parallel compilation does incidentally and irreproducibly. A plain
double-compile-and-diff (no seed change) is **not** sufficient for this
bug class: a single-threaded, single-invocation compile of the same
source assigns Uniques in the same relative order every time, so it would
not have caught ROOT1 even before the fix — this is exactly why GHC's own
determinism tests use opposed seeds rather than a bare double compile.
`determ002` (already in the pinned tree) is the closest sibling: it
reproduces a materially identical bug (`FastStringEnv`-order-by-Unique in
record field labels), with the same "Note [Unique Determinism] in
GHC.Types.Unique" citation this bug also falls under.

A separate agent is empirically confirming the underlying mechanism with
`-dinitial-unique`/`-dunique-increment` seeds against the real compiler;
this design deliberately reuses that same lever as a permanent,
upstreamable regression test rather than duplicating the confirmation
work itself.

### Files (staged at `agent-scratch/2026-09-02-root1-fix/testsuite-determ025/`, proposed landing `testsuite/tests/determinism/determ025/`)

- `A.hs` — reproducer: a two-item export list where each item carries its
  own `{-# DEPRECATED #-}` pragma (the export-item-warning syntax
  documented in `docs/users_guide/exts/pragmas.rst`), standing in for the
  real-world `base:Data.Enum` `Bounded(..)` (`minBound`/`maxBound`) case.
- `Makefile` — the opposed-seed double-compile-and-diff idiom above,
  target name `determ025`.
- `all.T` — `test('determ025', [extra_files(['A.hs'])], makefile_test, ['determ025'])`.
- `determ025.stdout` — expected stdout (two identical `Compiling A`
  lines), matching the `determ003`/`determ009` convention.

**Assertion:** `diff A.hi A.normal.hi` exits 0 (files byte-identical).
Before the fix, on an export list with 2+ independently-warned items,
this is expected to fail intermittently/deterministically-with-these-seeds,
because `aggregate_warnings`'s `sortBy (... `compare` ...)` (Unique order)
places the two `(Name, WarningTxt, SrcSpan)` entries in different relative
order under the two seeds, changing the `mi_warns` field and therefore
the interface bytes and ABI hash. After the fix
(`root1-stable-sort.patch`), `stableNameCmp` orders by module + occurrence
name, which does not depend on the seed, so the two `.hi` files must be
identical.

**Numbering caveat:** `determ025` is the next free number in the pinned
tree (`determ001`…`determ024` plus `T13807`/`T25304`/`object` exist; no
`determ025` does). If other work has added a `determ0NN` directory by the
time this lands, the integrating agent must renumber to the next free
slot — the content and `all.T`/Makefile target name must simply stay in
sync with the directory name.

**Where this actually runs:** only inside a *patched* pinned-GHC source
tree that gets built (this is GHC's own testsuite, invoked via GHC's own
`make test` machinery after `hadrian`/`make`-building the compiler with
`root1-stable-sort.patch` applied). This repository does not yet have a
target that builds a patched oracle and runs its testsuite — that only
becomes meaningful once an ADR authorizes carrying the patch (see
`ADR-DRAFT.md`) and Goal 0020/0002's patch-overlay machinery is used to
apply it. Proposed, **not yet wired**, forward-looking target name:
`native-ghc-patched-testsuite-determinism` (or folded into whatever target
Goal 0020 lands for `ghc-src` overlay patches generally). Do not add this
target speculatively; wire it in the same change that actually starts
carrying the patch.

## Level 2 — repo-level provenance test (`tests/provenance/test_export_warn_stable_name_cmp_root1.py`)

### Why this shape

`tests/provenance/test_iface_determinism.py` already establishes the
convention this repository uses for "pin a source-level fact without a
build": a Python `unittest.TestCase` that reads a small, provenance-labeled
excerpt of pinned GHC source (copied once, with an explicit rev/narHash
header, never the live `/nix/store` path) plus a JSON manifest, and
asserts exact strings/fields. It is wired into `make native-ghc-recipe`
alongside sibling recipe-characterization tests — no compiler build
required, so it runs on every `make check`/`make native-ghc-recipe`
invocation and fails closed the moment the excerpt, patch, or manifest
drifts from what it asserts.

This is the correct level to "pin the property for this recipe": it
cannot detect a live nondeterministic ABI hash flip (that needs Level 1,
or the real build a concurrent agent is already running), but it *can*
guarantee that:

- the located bug line and its exact pre-fix text are what the fix
  targets (so a future refactor of `Export.hs` that moves or rewords this
  line trips the test, not silence);
- the replacement (`root1-stable-sort.patch`) touches only the one
  comparator, in exactly one line, with a `+`/`-` pair of exactly the
  expected text (so the patch cannot silently grow scope);
- `stableNameCmp`'s own definition body never mentions `n_uniq` or
  `nonDetCmpUnique` — i.e. that the replacement really is Unique-free,
  not just renamed;
- `cmpName`/`Ord Name` really is the Unique-based comparator being
  displaced, with GHC's own doc comment ("not stable across
  deserialization or rebuilds") quoted verbatim as corroboration; and
- no new import is required (`GHC.Types.Name` is already imported
  unqualified in `Export.hs`, and `stableNameCmp` is already in that
  module's export list), so the patch's minimality claim is checked, not
  asserted.

### File

Already written and **verified passing** (7/7) against the staged
evidence bundle:
`agent-scratch/2026-09-02-root1-fix/tests-provenance/test_export_warn_stable_name_cmp_root1.py`.
Verification method: executed the module's source with its `ROOT`/`EV`
constants temporarily pointed at the staged
`agent-scratch/2026-09-02-root1-fix/` paths (the file itself always reads
`ROOT / "oracle/0001/evidence/2026-09-02T121300Z-root1-stable-sort"`, its
intended post-integration location) — no edits to the test's assertions
were needed to make it pass; only the two path constants were
retargeted for the dry run, and that retargeted copy was discarded.

Test cases (all currently green against the staged evidence):

- `test_provenance_pins_pinned_source_identity`
- `test_pre_fix_excerpt_matches_cited_bug_location`
- `test_stable_name_cmp_compares_occurrence_name_and_module_not_unique`
- `test_cmp_name_is_the_unstable_comparator_being_replaced`
- `test_stable_name_cmp_already_exported_and_in_scope`
- `test_patch_replaces_only_the_comparator`
- `test_observed_real_world_symptom_recorded_as_relay_not_verified_fact`

### Landing steps (mechanical; not performed by this agent)

1. Copy `agent-scratch/2026-09-02-root1-fix/evidence/2026-09-02T121300Z-root1-stable-sort/`
   verbatim to
   `oracle/0001/evidence/2026-09-02T121300Z-root1-stable-sort/` (matches
   the naming convention of every sibling `oracle/0001/evidence/<ISO
   timestamp>-<slug>/` directory already in the tree).
2. Copy
   `agent-scratch/2026-09-02-root1-fix/tests-provenance/test_export_warn_stable_name_cmp_root1.py`
   verbatim to `tests/provenance/test_export_warn_stable_name_cmp_root1.py`
   — its `ROOT`/`EV` constants already point at the step-1 location, no
   edit needed.
3. Add `tests.provenance.test_export_warn_stable_name_cmp_root1` to the
   `native-ghc-recipe` target's module list in the root `Makefile` (the
   line currently ending
   `... tests.provenance.test_optp_stage2_host_link_serial_jobs_073000Z -v`,
   which already lists `tests.provenance.test_iface_determinism` as a
   sibling). One-word addition to an existing `-m unittest` argument
   list; no new target needed.
4. `make native-ghc-recipe` (or directly
   `python3 -m unittest tests.provenance.test_export_warn_stable_name_cmp_root1 -v`)
   to confirm green in place.

## What Level 1 and Level 2 each do and do not prove

| | Level 1 (`determ025`) | Level 2 (provenance test) |
|---|---|---|
| Requires a compiler build | Yes (patched GHC) | No |
| Detects the *live* ABI-hash flip | Yes, deterministically via opposed seeds | No |
| Detects patch/source drift after landing | No (only runs when someone builds the patched tree) | Yes, on every `make check` |
| Upstreamable to `stable-haskell/ghc` as-is | Yes | No (this repo's fixture/manifest shape) |
| Independently confirms the mechanism | Complementary to, not a duplicate of, the concurrent agent's `-dinitial-unique`/`-dunique-increment` empirical run | No — characterizes source text only |

Neither level alone is the operator's "fixes come with tests"
requirement; both together are. Level 2 lands immediately at zero build
cost and guards the patch's shape forever; Level 1 is the actual
regression oracle once the patch is carried and a patched oracle is
built.
