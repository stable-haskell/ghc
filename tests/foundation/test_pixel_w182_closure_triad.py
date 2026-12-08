# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-closure
``pretty`` batch gap and the ``array``/``pretty`` stale-document gaps.

Defects: two live ``pixel`` link failures on ``d4`` at Jar-lane admission:

* ``ado001`` / ``ado-optimal``: ``ghc-jvm: link refused: reachable
  binding Main.main96 is refused: value
  Text.PrettyPrint.HughesPJ.$fEqDoc1 from unit pretty-1.1.3.6 is not
  in the program``.
* ``arr014``: ``ghc-jvm: link refused: reachable binding
  Main.main_sat#1 is refused: value
  Data.Array.Base.$fMArraySTArrayeST0 from unit array-0.5.8.0 is not
  in the program``.

Root causes (measured, not presumed). First, ``pretty-1.1.3.6`` is
declared an out-of-tree batch everywhere (``OOT_TARBALLS``,
``OOT_SRC_SUBDIR``, ``OOT_EXTRA_FLAGS``, ``CLOSURE_SPECS``) except in
``_is_batch_unit``, which only consulted ``OOT_SOURCES`` (where pretty
has no entry: no nix ``*-src`` output exists for it) and
``IN_TREE_BATCH_UNITS``. A partially-missing pretty unit therefore
rebuilt one module at a time instead of as the single self-consistent
batch its ``CLOSURE_SPECS`` comment promises. Second, a
stale-but-present document is invisible to the ``missing`` check, and
neither ``array-0.5.8.0`` nor ``pretty-1.1.3.6`` had a
``OOT_REQUIRED_CONTENT`` canary, so a document predating the current
full-batch recipe (older batch composition or a truncated emission)
lingers forever while the reachable Main binding keeps refusing.
Fresh full-batch documents built with the pinned frontend were probed
to contain both refused bindings (``$fEqDoc1`` is suffixed: the
sibling ``Annotated.HughesPJ`` ``Eq`` DFun already claims
``$fEqDoc``), so absence/staleness -- not codegen pruning -- is the
hole, and whole-unit rebuilds close it.

Fix (general, zero new flags): ``_is_batch_unit`` covers every
tarball-backed out-of-tree unit (``OOT_TARBALLS``, a strict widening
of the old ``OOT_SOURCES`` check by exactly ``pretty-1.1.3.6``); the
whole-unit rebuild decision moves into the testable
``_batch_rebuild_units`` helper; and both units gain link-critical
binding canaries in ``OOT_REQUIRED_CONTENT`` naming the exact refused
DFuns, so stale documents trip a whole-unit rebuild that re-emits
them. No ``OOT_OPT_FLAGS`` change: the array library builds at the
default ``-O1`` (its ``.cabal`` carries no optimizer setting) and the
fresh ``-O1`` batch document contains the refused DFun.

Scope (``INV-TEST-001..004``): this triad pins the predicate, the
rebuild partition, the canaries, and their fail-closed routing. Full
campaign acceptance of ``ado001``/``ado-optimal``/``arr014`` stays
with the pixel campaign.
"""

from __future__ import annotations

import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import build_testsuite_closure as btc  # noqa: E402

# The exact refused values from the live d4 failures, plus the w252
# `ado001` `Show Doc` DFun refused from an Eq-bearing HughesPJ document.
PRETTY_UNIT = "pretty-1.1.3.6"
PRETTY_DOC = "pretty-1.1.3.6_Text.PrettyPrint.HughesPJ.jstg.json"
PRETTY_CANARY = "$fEqDoc1"
PRETTY_SHOW_CANARY = "$fShowDoc"
ARRAY_UNIT = "array-0.5.8.0"
ARRAY_DOC = "Data.Array.Base.jstg.json"
ARRAY_CANARY = "$fMArraySTArrayeST0"


def spec_by_filename(name: str) -> tuple[str, str, str, str]:
    for spec in btc.CLOSURE_SPECS:
        if spec[0] == name:
            return spec
    raise AssertionError(f"CLOSURE_SPECS has no {name}")


class ClosureBatchRegressionTests(unittest.TestCase):
    """Regression leg: the exact predicate and staleness gaps."""

    def test_pretty_is_a_batch_unit(self) -> None:
        self.assertTrue(
            btc._is_batch_unit(PRETTY_UNIT),
            "regression: pretty-1.1.3.6 fell out of _is_batch_unit "
            "(partially-missing pretty rebuilds piecemeal again)")

    def test_batch_predicate_only_widens_by_pretty(self) -> None:
        # The OOT_TARBALLS criterion must be a strict widening of the old
        # OOT_SOURCES one: every previously-batch unit stays batch.
        for unit_id in btc.OOT_SOURCES:
            self.assertTrue(
                btc._is_batch_unit(unit_id),
                f"regression: {unit_id} stopped being a batch unit")
        self.assertEqual(
            set(btc.OOT_TARBALLS) - set(btc.OOT_SOURCES), {PRETTY_UNIT},
            "regression: batch widening changed shape "
            "(expected exactly pretty-1.1.3.6)")

    def test_partial_pretty_missing_rebuilds_whole_unit(self) -> None:
        # One missing pretty document must pull the whole unit into the
        # rebuild set (single-module batches record .hi-based same-unit
        # hashes); a non-batch unit with a missing document must not.
        pretty_specs = [
            s for s in btc.CLOSURE_SPECS if s[1] == PRETTY_UNIT]
        self.assertGreater(len(pretty_specs), 1)
        rebuild = btc._batch_rebuild_units(pretty_specs[:1], set())
        self.assertEqual(
            rebuild, {PRETTY_UNIT},
            "regression: partial pretty missing does not rebuild whole "
            "unit (ado001 refuses again)")
        base_spec = spec_by_filename("System.Mem.jstg.json")
        self.assertFalse(btc._is_batch_unit(base_spec[1]))
        rebuild = btc._batch_rebuild_units([base_spec], set())
        self.assertEqual(rebuild, set())

    def test_stale_units_rebuild_whole_regardless_of_missing(self) -> None:
        rebuild = btc._batch_rebuild_units([], {ARRAY_UNIT})
        self.assertEqual(rebuild, {ARRAY_UNIT})
        rebuild = btc._batch_rebuild_units([], {PRETTY_UNIT})
        self.assertEqual(rebuild, {PRETTY_UNIT})

    def test_array_canary_wired_verbatim(self) -> None:
        self.assertIn(
            (ARRAY_DOC, ARRAY_CANARY),
            btc.OOT_REQUIRED_CONTENT.get(ARRAY_UNIT, []),
            "regression: array canary is gone "
            "(stale Data.Array.Base lingers, arr014 refuses again)")

    def test_pretty_canary_wired_verbatim(self) -> None:
        self.assertIn(
            (PRETTY_DOC, PRETTY_CANARY),
            btc.OOT_REQUIRED_CONTENT.get(PRETTY_UNIT, []),
            "regression: pretty canary is gone "
            "(stale HughesPJ lingers, ado001 refuses again)")

    def test_stale_detection_flags_canary_less_docs(self) -> None:
        # A present-but-stale document (canary absent) must trip the
        # stale path; this is the exact d4 state the `missing` check
        # cannot see.
        with tempfile.TemporaryDirectory(
                prefix="w182-stale-") as tmp:
            closure = Path(tmp)
            (closure / ARRAY_DOC).write_text(
                '{"module": {"name": "Data.Array.Base"}}',
                encoding="utf-8")
            (closure / PRETTY_DOC).write_text(
                '{"module": {"name": "Text.PrettyPrint.HughesPJ"}}',
                encoding="utf-8")
            stale = btc._stale_batch_units(closure)
            self.assertIn(
                ARRAY_UNIT, stale,
                "regression: canary-less Data.Array.Base not flagged")
            self.assertIn(
                PRETTY_UNIT, stale,
                "regression: canary-less HughesPJ not flagged")


class ClosurePositiveTests(unittest.TestCase):
    """Positive (+) leg: the wiring is complete and stays general."""

    def test_every_tarball_unit_is_a_batch_unit(self) -> None:
        # No future tarball-backed unit may repeat the pretty gap: the
        # batch recipe keys off the tarball wiring, not the ambient
        # store paths.
        for unit_id in btc.OOT_TARBALLS:
            self.assertTrue(
                btc._is_batch_unit(unit_id),
                f"positive: tarball-backed {unit_id} is not a batch unit")

    def test_canary_docs_are_real_spec_rows(self) -> None:
        # A canary naming a file no spec emits would rebuild every run.
        filenames = {spec[0] for spec in btc.CLOSURE_SPECS}
        for unit_id, markers in btc.OOT_REQUIRED_CONTENT.items():
            for filename, _substring in markers:
                self.assertIn(
                    filename, filenames,
                    f"positive: {unit_id} canary names no spec row "
                    f"({filename})")

    def test_marker_docs_do_not_trip_stale(self) -> None:
        # Documents carrying their canaries must be a zero-cost no-op.
        # Several markers may share one document (both pretty canaries
        # live on the HughesPJ doc), so content accumulates per file.
        with tempfile.TemporaryDirectory(
                prefix="w182-fresh-") as tmp:
            closure = Path(tmp)
            for unit_id, markers in btc.OOT_REQUIRED_CONTENT.items():
                for filename, substring in markers:
                    target = closure / filename
                    existing = (target.read_text(encoding="utf-8")
                                if target.is_file() else "")
                    target.write_text(
                        f"{existing} canary {substring} present",
                        encoding="utf-8")
            self.assertEqual(btc._stale_batch_units(closure), set())

    def test_canary_sources_define_the_instances(self) -> None:
        # Each canary must name an instance the unit's own source
        # defines (not an accidental substring elsewhere).
        archive_dir = btc.HACKAGE_TARBALL_DIR
        if not archive_dir.is_dir():
            self.skipTest("pinned hackage tarball dir absent here")
        cases = [
            ("pretty-1.1.3.6.tar.gz", "pretty-1.1.3.6/src/Text/PrettyPrint/HughesPJ.hs",
             "instance Eq Doc"),
            ("array-0.5.8.0.tar.gz", "array-0.5.8.0/Data/Array/Base.hs",
             "instance MArray (STArray s) e (ST s)"),
        ]
        for tarball, member, witness in cases:
            archive = archive_dir / tarball
            if not archive.is_file():
                self.skipTest(f"pinned tarball absent here: {tarball}")
            with tarfile.open(archive, "r:gz") as tf:
                handle = tf.extractfile(member)
                assert handle is not None, f"no {member} in {tarball}"
                text = handle.read().decode("utf-8")
            self.assertIn(
                witness, text,
                f"positive: {member} lost the canary instance")

    def test_canary_modules_route_to_tarball_roots(self) -> None:
        # The canary documents' modules must resolve through the same
        # helpers the builder uses (tarball-backed, no nix store).
        archive_dir = btc.HACKAGE_TARBALL_DIR
        if not archive_dir.is_dir():
            self.skipTest("pinned hackage tarball dir absent here")
        with tempfile.TemporaryDirectory(
                prefix="w182-roots-") as tmp:
            cache = Path(tmp)
            for unit_id, doc in ((PRETTY_UNIT, PRETTY_DOC),
                                 (ARRAY_UNIT, ARRAY_DOC)):
                spec = spec_by_filename(doc)
                root = btc._oot_tarball_root(unit_id, cache)
                self.assertIsNotNone(
                    root,
                    f"positive: {unit_id} tarball does not extract")
                assert root is not None
                resolved = btc._oot_src_root(
                    unit_id, spec[2], spec[3], {unit_id: root})
                self.assertIsNotNone(
                    resolved,
                    f"positive: {doc} routes nowhere "
                    "(would only print `skipped`)")


class ClosureNegativeTests(unittest.TestCase):
    """Negative (-) leg: over-widening and silent skips stay refused."""

    def test_in_tree_and_internal_units_stay_non_batch(self) -> None:
        # The widening must not swallow plain-path or recipe-path units:
        # base still builds per-module, ghc-internal keeps its
        # generated-first recipe (see the System.Mem triad, which pins
        # both as non-batch).
        self.assertFalse(btc._is_batch_unit("base-4.22.0.0"))
        self.assertFalse(btc._is_batch_unit("ghc-internal"))
        self.assertFalse(btc._is_batch_unit("no-such-unit-0"))

    def test_no_duplicate_filenames_or_modules(self) -> None:
        names = [spec[0] for spec in btc.CLOSURE_SPECS]
        self.assertEqual(len(names), len(set(names)),
                         "negative: duplicate closure filenames")
        pairs = [(spec[1], spec[3]) for spec in btc.CLOSURE_SPECS]
        self.assertEqual(len(pairs), len(set(pairs)),
                         "negative: duplicate (unit, module) specs")

    def test_canary_markers_stay_exact(self) -> None:
        # The canaries are the exact refused DFun names from the live
        # failures; a renamed marker stops matching the link hole. The
        # w252 `ado001` refusal adds the HughesPJ `Show Doc` DFun
        # alongside the w182 `Eq Doc` one (same document, second marker).
        self.assertEqual(ARRAY_CANARY, "$fMArraySTArrayeST0")
        self.assertEqual(PRETTY_CANARY, "$fEqDoc1")
        self.assertEqual(PRETTY_SHOW_CANARY, "$fShowDoc")
        array_markers = btc.OOT_REQUIRED_CONTENT.get(ARRAY_UNIT, [])
        pretty_markers = btc.OOT_REQUIRED_CONTENT.get(PRETTY_UNIT, [])
        self.assertEqual(len(array_markers), 1)
        self.assertEqual(len(pretty_markers), 2)
        self.assertEqual(
            [marker for _, marker in pretty_markers],
            [PRETTY_CANARY, PRETTY_SHOW_CANARY])

    def test_unresolvable_unit_is_not_batch_routed(self) -> None:
        # A unit with neither store, tarball, nor pinned-tree source
        # must resolve nowhere (loud `skipped`, never an invented
        # source); the new predicate must not claim it.
        self.assertFalse(btc._is_batch_unit("fhqwhgads-9.9.9.9"))
        self.assertIsNone(
            btc._oot_src_root("fhqwhgads-9.9.9.9", "libraries/nope",
                              "Nope", {}))


if __name__ == "__main__":
    unittest.main()
