#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Provenance test pinning the ROOT1 export-warning determinism fix.

Bug: GHC.Tc.Gen.Export.aggregate_warnings (pinned rev
2c2ebfa8a18a017f023d3681efc98e6731281abd) sorted aggregated export-list
warning entries with `Ord Name` (GHC.Types.Name.cmpName), which compares
Uniques via `nonDetCmpUnique`. Uniques are assigned run-dependently under
parallel compilation (-j), so the relative order of export-warning entries
in `mi_warns` -- and therefore the module's ABI fingerprint -- was not
deterministic across otherwise-identical builds. Observed on a real build:
base:Data.Enum's two DEPRECATED entries for the `Bounded(..)` export
(minBound / maxBound) swapped order, flipping the ABI hash and cascading
into package.conf.d/base-4.22.0.0.conf's `abi:` field and package.cache.

This test does NOT build GHC. It characterizes:
  (a) the exact pre-fix source location and comparator (from a copied,
      provenance-labeled excerpt of the pinned source -- not the live Nix
      store path, which this project never edits in place);
  (b) the exact one-line patch that replaces `compare` (Ord Name, Unique
      order) with `stableNameCmp` (occurrence name + module order); and
  (c) that `stableNameCmp` is already in scope in Export.hs with no new
      import, so the patch is minimal.

Companion GHC-level regression test (requires a patched compiler build,
NOT executed by this file): testsuite/tests/determinism/determ025/, which
compiles an export-warning reproducer under two opposed
-dinitial-unique/-dunique-increment seeds and diffs the resulting .hi
files -- the same idiom GHC's own determ002..determ024 tests use for this
bug class (see Note [Unique Determinism] in GHC.Types.Unique). See
REGRESSION-TEST.md in this evidence bundle for the full two-level design
and the `make` targets both levels should wire into.

Integration note for whoever lands this file: it currently reads its
evidence from the EV path below, staged under agent-scratch/ because the
producing agent's guardrails confined it to that directory. Before adding
this file to tests/provenance/ for real, copy
agent-scratch/2026-09-02-root1-fix/evidence/2026-09-02T121300Z-root1-stable-sort/
verbatim to oracle/0001/evidence/2026-09-02T121300Z-root1-stable-sort/
(matching the naming convention of sibling oracle/0001/evidence/ dirs) and
leave EV pointed at the oracle/ location, not agent-scratch/.
"""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
# Post-integration this should read:
#   ROOT / "oracle/0001/evidence/2026-09-02T121300Z-root1-stable-sort"
EV = ROOT / "oracle/0001/evidence/2026-09-02T121300Z-root1-stable-sort"

PIN_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
PIN_NARHASH = "sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI="

BEFORE_LINE = (
    "      $ sortBy (\\(n1, _, _) (n2, _, _) -> n1 `compare` n2) export_warn_spans"
)
AFTER_LINE = (
    "      $ sortBy (\\(n1, _, _) (n2, _, _) -> n1 `stableNameCmp` n2) export_warn_spans"
)


def _provenance() -> dict:
    return json.loads((EV / "provenance.json").read_text(encoding="utf-8"))


# 2026-09-02T130000Z: was
#   @unittest.skipUnless(EV.exists(), f"evidence bundle not landed at {EV}")
# A regression guard that SKIPS when the artefact it pins is absent can never
# fail, so a missing bundle would read as green forever. The presence of the
# bundle is now itself asserted by Root1EvidenceBundlePresentTests below, and
# these tests run unconditionally once it is landed.
class Root1StableSortProvenanceTests(unittest.TestCase):
    def test_provenance_pins_pinned_source_identity(self) -> None:
        prov = _provenance()
        self.assertEqual(prov["ghc_src"]["rev"], PIN_REV)
        self.assertEqual(prov["ghc_src"]["narHash"], PIN_NARHASH)
        # Guardrail: the fix reads a copy, never edits the store path in place.
        self.assertIn("store_path_read_only", prov["ghc_src"])
        self.assertIn("note", prov["ghc_src"])
        self.assertIn("never modified", prov["ghc_src"]["note"])

    def test_pre_fix_excerpt_matches_cited_bug_location(self) -> None:
        src = (EV / "sources" / "GHC.Tc.Gen.Export.aggregate_warnings.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("aggregate_warnings export_warn_spans dont_warn_export", src)
        self.assertIn("NE.groupBy (\\(n1, _, _) (n2, _, _) -> n1 == n2)", src)
        self.assertIn(BEFORE_LINE.strip(), src)
        self.assertNotIn("stableNameCmp", src)

    def test_stable_name_cmp_compares_occurrence_name_and_module_not_unique(self) -> None:
        stable = (EV / "sources" / "GHC.Types.Name.stableNameCmp.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("stableNameCmp :: Name -> Name -> Ordering", stable)
        self.assertIn("n_sort = s1, n_occ = occ1", stable)
        self.assertIn("n_sort = s2, n_occ = occ2", stable)
        self.assertIn("sort_cmp s1 s2 S.<> compare occ1 occ2", stable)
        self.assertIn("stableModuleCmp", stable)
        # The whole point of the fix: stableNameCmp's own definition (not the
        # neighboring cmpName context kept for contrast) must not touch
        # n_uniq / nonDetCmpUnique.
        body = stable.split("stableNameCmp :: Name -> Name -> Ordering", 1)[1]
        self.assertNotIn("n_uniq", body)
        self.assertNotIn("nonDetCmpUnique", body)

    def test_cmp_name_is_the_unstable_comparator_being_replaced(self) -> None:
        cmp_name = (EV / "sources" / "GHC.Types.Name.cmpName.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("cmpName n1 n2 = n_uniq n1 `nonDetCmpUnique` n_uniq n2", cmp_name)
        self.assertIn("not stable across deserialization or rebuilds", cmp_name)
        self.assertIn("instance Ord Name where", cmp_name)
        self.assertIn("compare = cmpName", cmp_name)

    def test_stable_name_cmp_already_exported_and_in_scope(self) -> None:
        export_list = (EV / "sources" / "GHC.Types.Name.export-list.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("stableNameCmp,", export_list)
        imports = (EV / "sources" / "GHC.Tc.Gen.Export.imports.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("import GHC.Types.Name\n", imports)
        # Confirms the specific import has no explicit list/hiding clause that
        # could exclude stableNameCmp (the line is exactly the bare import).
        lines = [l.rstrip("\n") for l in imports.splitlines()]
        self.assertIn("import GHC.Types.Name", lines)

    def test_patch_replaces_only_the_comparator(self) -> None:
        patch = (EV / "root1-stable-sort.patch").read_text(encoding="utf-8")
        self.assertIn("--- a/compiler/GHC/Tc/Gen/Export.hs", patch)
        self.assertIn("+++ b/compiler/GHC/Tc/Gen/Export.hs", patch)
        removed = [l for l in patch.splitlines() if l.startswith("-") and not l.startswith("---")]
        added = [l for l in patch.splitlines() if l.startswith("+") and not l.startswith("+++")]
        self.assertEqual(len(removed), 1, removed)
        self.assertEqual(len(added), 1, added)
        self.assertEqual(removed[0][1:], BEFORE_LINE)
        self.assertEqual(added[0][1:], AFTER_LINE)
        prov = _provenance()
        self.assertFalse(prov["fix_location"]["new_import_required"])

    def test_observed_real_world_symptom_recorded_as_relay_not_verified_fact(self) -> None:
        prov = _provenance()
        symptom = prov["observed_real_world_symptom"]
        self.assertEqual(symptom["package"], "base")
        self.assertEqual(symptom["module"], "Data.Enum")
        self.assertEqual(symptom["export_item"], "Bounded(..)")
        self.assertEqual(sorted(symptom["affected_names"]), ["maxBound", "minBound"])
        self.assertIn("INFERENCE/relay", symptom["note"])


if __name__ == "__main__":
    unittest.main()


class Root1EvidenceBundlePresentTests(unittest.TestCase):
    """The evidence bundle these provenance tests pin must exist.

    Split out deliberately: this is the assertion that used to be a
    module-level skipUnless. As a skip it made every test in this file
    vacuously green whenever the bundle was missing -- the exact failure
    mode this file exists to prevent.
    """

    def test_evidence_bundle_is_landed(self) -> None:
        self.assertTrue(
            EV.exists(),
            f"Root 1 evidence bundle absent at {EV}. These provenance tests pin "
            f"its contents; without it they establish nothing. Land the bundle "
            f"under oracle/0001/evidence/ together with this test.",
        )
