<!-- SPDX-License-Identifier: Apache-2.0 -->
# Upstream bug report (draft) — export-list warning aggregation is not deterministic under `-j`

Status: **draft, not filed**. Prepared for filing against both:

- **Stable Haskell** — `https://github.com/stable-haskell/ghc/issues`
  (this project's pinned origin, ADR 0007; rev
  `2c2ebfa8a18a017f023d3681efc98e6731281abd` reproduces the bug).
- **Upstream GHC** — `https://gitlab.haskell.org/ghc/ghc/-/issues`. This
  agent did not confirm the exact line numbers against GHC HEAD or a
  release tag other than the pinned rev; the export-item-warning feature
  (`{-# DEPRECATED #-}`/`{-# WARNING #-}` attached to individual export
  list items) is a relatively recent addition (GHC proposal #134,
  "Deprecating Exports"), so `GHC.Tc.Gen.Export.aggregate_warnings` is
  expected to exist in current GHC too, but the exact line numbers should
  be re-confirmed against whatever tree is targeted before filing.
- A web search for an existing ticket covering this exact combination
  (`aggregate_warnings`, export-item warnings, Unique-order ABI hash
  instability) found none. It did surface the two umbrella determinism
  tickets this bug is an instance of: **#4012** ("Compilation results
  [interface files] are not deterministic") and **#12935** ("Object code
  produced by GHC is non-deterministic"). File as a new, focused ticket
  and cross-reference both, rather than as a comment buried in either —
  neither umbrella ticket's linked children were checked exhaustively by
  this agent, so re-search immediately before filing to avoid a
  duplicate.

## Summary

`GHC.Tc.Gen.Export.aggregate_warnings` sorts aggregated export-list
warning entries using `Ord Name` (`compare`), which compares `Unique`
values. `Unique` assignment order is run-dependent under parallel
compilation, so two otherwise-identical `-j` builds of the same module
can emit its `DEPRECATED`/`WARNING` export-list entries in different
relative order in the built interface, changing that module's ABI hash
even though nothing about the module's source or semantics changed. This
is a straightforward instance of the general class of bug GHC's own
`Note [Unique Determinism]` describes and that tickets #4012/#12935
track — but this exact call site is, as far as this agent could
determine, not yet covered by GHC's existing `testsuite/tests/determinism/`
suite.

## Mechanism (exact source citations)

All citations are against `github:stable-haskell/ghc` rev
`2c2ebfa8a18a017f023d3681efc98e6731281abd` (narHash
`sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`).

1. **`compiler/GHC/Tc/Gen/Export.hs:656-663`**, function `aggregate_warnings`:

   ```haskell
   aggregate_warnings :: ExportWarnSpanNames
                      -> DontWarnExportNames
                      -> RnM (ExportWarnNames GhcRn)
   aggregate_warnings export_warn_spans dont_warn_export
     = fmap catMaybes
     $ mapM (aggregate_single . extract_name)
     $ NE.groupBy (\(n1, _, _) (n2, _, _) -> n1 == n2)
     $ sortBy (\(n1, _, _) (n2, _, _) -> n1 `compare` n2) export_warn_spans
     where
   ```

   `export_warn_spans :: ExportWarnSpanNames = [(Name, WarningTxt GhcRn, SrcSpan)]`
   (line 252) is collected while renaming the export list (`process_warning`,
   called from `rnExports`'s per-export-item processing at lines 337, 373,
   412, 459, 507, 536, 574). It is sorted, grouped by `Name` equality, then
   folded into the final `ExportWarnNames GhcRn` (an association list
   consumed downstream as `mi_warns`).

2. **`compiler/GHC/Types/Name.hs:597-599`**, the comparator that `compare`
   resolves to for `Name`:

   ```haskell
   cmpName :: Name -> Name -> Ordering
   cmpName n1 n2 = n_uniq n1 `nonDetCmpUnique` n_uniq n2
   ```

   and, lines 637-643 (immediately preceding `instance Ord Name`):

   ```haskell
   -- | __Caution__: This instance is implemented via `nonDetCmpUnique`, which
   -- means that the ordering is not stable across deserialization or rebuilds.
   --
   -- See `nonDetCmpUnique` for further information, and #15240 for a bug
   -- caused by improper use of this instance.

   -- For a deterministic lexicographic ordering, use `stableNameCmp`.
   instance Ord Name where
       compare = cmpName
   ```

   GHC's own doc comment on this instance already documents the exact
   footgun `aggregate_warnings` falls into, and already names the fix.

3. **`compiler/GHC/Types/Unique.hs`**, `Note [Unique Determinism]`
   (around line 227) and `Note [No Ord for Unique]` (around line 276):
   Uniques are allocated non-deterministically once parallelism (or
   incidental interface-loading order) is involved, which is precisely
   why `Ord Unique` was *removed outright* from GHC ("To prevent from
   accidental use the Ord Unique instance has been removed... This makes
   it easier to maintain deterministic builds"). `Ord Name`, by
   contrast, still exposes exactly that removed footgun one indirection
   away (`Ord Name` → `cmpName` → `nonDetCmpUnique` → raw `Unique`
   comparison), gated only by a doc-comment warning rather than a type-
   level guard. `aggregate_warnings` is a case of that warning being
   missed.

4. **Downstream — why this reaches the ABI hash.** The aggregated
   `ExportWarnNames` feeds `mi_warns` via `insertWarnExports`
   (`compiler/GHC/Unit/Module/Warnings.hs:347`) and `toIfaceWarnings`
   (`compiler/GHC/Iface/Warnings.hs:18-20`); `mi_warns`/`IfaceWarnings`
   is written into the `.hi` file and is part of the interface's ABI
   fingerprint. A relative-order change in a list that is otherwise
   semantically a *set* of (Name, warning) pairs is therefore visible as
   an interface byte-diff and an ABI-hash diff, not merely a cosmetic
   `--show-iface` reordering.

## Observed real-world symptom

On a real build of `base` against the pinned Stable Haskell GHC 9.14
tree, `Data.Enum`'s export of `Bounded(..)` carries two independent
`DEPRECATED` entries (for `minBound` and `maxBound`). Between two
builds, these two entries swapped relative order in the built interface:

- ABI hash: `8aa3866f…` → `acc960d4…` (prefixes as observed; full hashes
  not independently reverified by this agent — see note below).
- Cascaded into `package.conf.d/base-4.22.0.0.conf`'s `abi:` field and
  into `package.cache`.

**Verification status:** this agent did not itself run a build to
reproduce these exact hash values — that empirical confirmation
(`-dinitial-unique`/`-dunique-increment` seed sweep against the real
compiler) is being carried out concurrently by a separate agent in this
project, specifically to avoid duplicate work. This report relays the
operator-supplied hash values as **inference/relay, not independently
re-verified fact**; whoever files this report upstream should attach
that agent's evidence (exact `--show-iface` diff, both `.hi` files or
their hashes, build flags/seeds used) rather than citing the hash
prefixes alone.

## Minimal reproducer

```haskell
-- A.hs
module A
  ( {-# DEPRECATED "Use maxAlpha instead" #-} minAlpha
  , {-# DEPRECATED "Use minAlpha instead" #-} maxAlpha
  ) where

minAlpha :: Int
minAlpha = 0

maxAlpha :: Int
maxAlpha = 1
```

Compile twice under two opposed Unique seeds (GHC's own
`testsuite/tests/determinism/` idiom, e.g. `determ003`/`determ005`) and
diff the resulting `.hi`:

```sh
rm -f A.hi A.o
ghc -dinitial-unique=0 -dunique-increment=1 A.hs
cp A.hi A.normal.hi
rm -f A.hi A.o
ghc -dinitial-unique=16777215 -dunique-increment=-1 A.hs
diff A.hi A.normal.hi
```

Before the fix, the two `.hi` files are expected to differ (the two
`DEPRECATED` entries for `minAlpha`/`maxAlpha` in different relative
order); after the fix, they are byte-identical. A full, ready-to-drop-in
GHC testsuite fixture (`A.hs`, `Makefile`, `all.T`, `determ025.stdout`,
following exactly this idiom) is included alongside this report at
`agent-scratch/2026-09-02-root1-fix/testsuite-determ025/`; see
`REGRESSION-TEST.md` in the same directory for the full design rationale.

Note on why a *plain* double compile (same seed, same process, run
twice) is not a sufficient reproducer: within one GHC invocation,
`Name`s are assigned Uniques in a fixed order determined by the
source/processing order, so two sequential invocations of the identical
command tend to reproduce the identical relative order and would not, by
themselves, reliably demonstrate the bug. The opposed-seed idiom above
is the standard, non-flaky way GHC's own testsuite forces the Unique
*assignment* order itself to differ between the two compiles, which is
what actually varies under real `-j` parallel builds.

## Proposed fix

One line, in `compiler/GHC/Tc/Gen/Export.hs`, replacing the `Ord Name`
(Unique-order) comparator with `GHC.Types.Name.stableNameCmp`
(occurrence-name + module order — already documented upstream as "For a
deterministic lexicographic ordering, use `stableNameCmp`"):

```diff
--- a/compiler/GHC/Tc/Gen/Export.hs
+++ b/compiler/GHC/Tc/Gen/Export.hs
@@ -660,7 +660,7 @@ exports_from_avail (Just (L _ rdr_items)) rdr_env imports this_mod
       = fmap catMaybes
       $ mapM (aggregate_single . extract_name)
       $ NE.groupBy (\(n1, _, _) (n2, _, _) -> n1 == n2)
-      $ sortBy (\(n1, _, _) (n2, _, _) -> n1 `compare` n2) export_warn_spans
+      $ sortBy (\(n1, _, _) (n2, _, _) -> n1 `stableNameCmp` n2) export_warn_spans
       where
         extract_name :: NE.NonEmpty (Name, WarningTxt GhcRn, SrcSpan)
                      -> (Name, NE.NonEmpty (WarningTxt GhcRn, SrcSpan))
```

No new import is required: `Export.hs` line 44 already does
`import GHC.Types.Name` unqualified with no explicit import list or
`hiding` clause, and `stableNameCmp` is already in that module's export
list (`compiler/GHC/Types/Name.hs` line 77). The preceding
`NE.groupBy (\(n1, _, _) (n2, _, _) -> n1 == n2)` line does not need to
change: `Eq Name` (equality, not ordering) is a proper, run-independent
equivalence relation — two `Name`s are `==` iff they denote the same
underlying entity, regardless of which comparator was used to sort them
into adjacency — so grouping is unaffected by this change; only the
*order* entries are sorted into before grouping was unstable.

Full patch file, verified to apply cleanly against a copy of the pinned
tree with both `git apply --check` and `patch --dry-run -p1`:
`agent-scratch/2026-09-02-root1-fix/root1-stable-sort.patch` (this
report's sibling deliverable).

## Suggested regression test for the upstream PR

`testsuite/tests/determinism/determ0NN/` (next free number in the target
tree) using the reproducer and Makefile idiom above — see
`REGRESSION-TEST.md` for the exact files, already written and ready to
rename/drop in at
`agent-scratch/2026-09-02-root1-fix/testsuite-determ025/`.

## Suggested severity / scope note for filing

This affects any module whose export list carries two or more
independent `{-# WARNING #-}`/`{-# DEPRECATED #-}` export-item pragmas
(or, more generally, any two names that individually pick up an export
warning within the same export list) compiled with `-j > 1` or under any
other condition that perturbs relative `Unique` assignment order between
builds. It is a correctness bug for anyone depending on ABI-hash
stability across rebuilds (package managers doing hash-based rebuild
avoidance, reproducible-build tooling, content-addressed package stores)
rather than a bug in emitted diagnostics — the warning *messages* GHC
prints to a user compiling against the module are unaffected; only the
serialized interface's internal ordering (and therefore its hash) is.
