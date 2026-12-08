# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w252 `ado001`
``pretty`` `Show Doc` closure gap.

Defect: live ``pixel`` failures (``job-1676`` & ``job-1678``) on
``ado001``/``ado-optimal`` at link admission::

    Wrong exit code for ado001(normal)(expected 0 , actual 3 )
    ghc-jvm: link refused: reachable binding Main.main is refused:
    use of refused binding Main.run as a value: value
    Text.PrettyPrint.HughesPJ.$fShowDoc from unit pretty-1.1.3.6
    is not in the program

Root cause (measured, not presumed). The w182 slice pinned a single
``pretty-1.1.3.6`` content canary -- the ``Eq Doc`` DFun ``$fEqDoc1``
on the ``HughesPJ`` document. The w252 refusal names a *different*
binding from the *same* document: ``Main.run`` (``print d`` over
``PP.Doc``) needs the ``Show Doc`` DFun ``$fShowDoc``, and the fleet's
``HughesPJ`` closure document carries ``$fEqDoc1`` while lacking
``$fShowDoc``. ``_stale_batch_units`` only probes ``$fEqDoc1``, so the
Show-less document is invisible to the stale check exactly like the
Eq-less one was before w182: no whole-unit rebuild ever triggers, the
interface-agreement check still passes (it compares same-unit hashes,
never binding completeness), and the link keeps refusing ``$fShowDoc``
on every run. Fresh whole-unit batch documents built with the pinned
frontend define *both* DFuns (measured), so absence/staleness -- not
codegen pruning -- is the hole.

Fix (general, zero new flags): the ``pretty-1.1.3.6``
``OOT_REQUIRED_CONTENT`` entry gains the ``$fShowDoc`` marker on the
same ``HughesPJ`` document. A Show-less (or Eq-less) document now
trips the same whole-unit rebuild that re-emits it; healthy trees
carrying both canaries stay a zero-cost no-op. No
``OOT_OPT_FLAGS`` change: the package builds at the default ``-O1``,
matching its installed ``.hi`` level.

Scope (``INV-TEST-001..004``): this triad pins the second canary, the
stale detection, and the rebuild routing. Full campaign acceptance of
``ado001``/``ado-optimal`` stays with the pixel campaign.
"""

from __future__ import annotations

import sys
import tarfile
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import build_testsuite_closure as btc  # noqa: E402

# The exact refused value from the live w252 failures, plus the w182
# Eq canary guarding the same document.
PRETTY_UNIT = "pretty-1.1.3.6"
PRETTY_DOC = "pretty-1.1.3.6_Text.PrettyPrint.HughesPJ.jstg.json"
PRETTY_EQ_CANARY = "$fEqDoc1"
PRETTY_SHOW_CANARY = "$fShowDoc"


def _safe_isfile(path: Path | str) -> bool:
    """``Path.is_file`` failing closed on ``OSError`` (incl. ``EACCES``).

    ``pathlib`` swallows only ``ENOENT``/``ENOTDIR``/``EBADF``/``ELOOP``;
    permission errors propagate, which aborts whole-suite collection for
    the Linux-9 ghcup layout (see ``test_linux9_ghcup_perm_triad``). Every
    probe in this triad therefore routes through this helper.
    """
    try:
        return Path(path).is_file()
    except OSError:
        return False


def _safe_glob(directory: Path | str, pattern: str) -> list[Path]:
    """``Path.glob`` failing closed on ``OSError`` (same rationale)."""
    try:
        return sorted(Path(directory).glob(pattern))
    except OSError:
        return []


def _pretty_specs() -> list[tuple[str, str, str, str]]:
    return [s for s in btc.CLOSURE_SPECS if s[1] == PRETTY_UNIT]


class PrettyShowRegressionTests(unittest.TestCase):
    """Regression leg: the exact Show-less staleness gap."""

    def test_show_canary_wired_verbatim(self) -> None:
        self.assertIn(
            (PRETTY_DOC, PRETTY_SHOW_CANARY),
            btc.OOT_REQUIRED_CONTENT.get(PRETTY_UNIT, []),
            "regression: Show canary is gone "
            "(Show-less HughesPJ lingers, ado001 refuses again)")

    def test_eq_canary_still_wired(self) -> None:
        self.assertIn(
            (PRETTY_DOC, PRETTY_EQ_CANARY),
            btc.OOT_REQUIRED_CONTENT.get(PRETTY_UNIT, []),
            "regression: Eq canary is gone "
            "(Main.main96 refuses again)")

    def test_eq_only_doc_flags_stale(self) -> None:
        # The exact w252 fleet state: a present HughesPJ document
        # carrying the Eq canary but no Show DFun. The old single-marker
        # check saw this as fresh (no rebuild, refusal forever); the
        # Show marker must flag it.
        with tempfile.TemporaryDirectory(prefix="w252-eqonly-") as tmp:
            closure = Path(tmp)
            (closure / PRETTY_DOC).write_text(
                '{"module": {"name": "Text.PrettyPrint.HughesPJ"}} '
                + PRETTY_EQ_CANARY,
                encoding="utf-8")
            self.assertIn(
                PRETTY_UNIT, btc._stale_batch_units(closure),
                "regression: Eq-only HughesPJ not flagged stale "
                "(ado001 $fShowDoc refuses again)")

    def test_show_only_doc_flags_stale(self) -> None:
        # Mirror: Show without Eq must flag too (keeps the w182 leg).
        with tempfile.TemporaryDirectory(prefix="w252-showonly-") as tmp:
            closure = Path(tmp)
            (closure / PRETTY_DOC).write_text(
                '{"module": {"name": "Text.PrettyPrint.HughesPJ"}} '
                + PRETTY_SHOW_CANARY,
                encoding="utf-8")
            self.assertIn(
                PRETTY_UNIT, btc._stale_batch_units(closure),
                "regression: Show-only HughesPJ not flagged stale")

    def test_show_less_state_rebuilds_whole_unit(self) -> None:
        # Detection must route to the whole-unit rebuild (single-module
        # batches record `.hi`-based same-unit hashes that disagree with
        # the sibling documents already on disk).
        self.assertEqual(
            btc._batch_rebuild_units(set(), {PRETTY_UNIT}), {PRETTY_UNIT},
            "regression: stale pretty does not rebuild whole unit")

    def test_ado001_run_needs_show(self) -> None:
        # `Main.run` (`print d` over `PP.Doc`) is why the Show DFun is
        # link-critical: the canary names a binding this test program
        # actually references.
        src = (btc.PINNED_SOURCE / "testsuite" / "tests" / "ado"
               / "ado001.hs")
        if not _safe_isfile(btc.PINNED_SOURCE / "testsuite" / "tests"
                            / "ado" / "ado001.hs"):
            self.skipTest("pinned GHC source tree absent here")
        text = src.read_text(encoding="utf-8")
        self.assertIn("Text.PrettyPrint", text)
        self.assertIn("print", text)


class PrettyShowPositiveTests(unittest.TestCase):
    """Positive (+) leg: the wiring is complete and stays general."""

    def test_fresh_docs_with_both_canaries_are_not_stale(self) -> None:
        # Healthy trees (both canaries present, as fresh full-batch
        # documents are) stay a zero-cost no-op.
        with tempfile.TemporaryDirectory(prefix="w252-fresh-") as tmp:
            closure = Path(tmp)
            for unit_id, markers in btc.OOT_REQUIRED_CONTENT.items():
                for filename, substring in markers:
                    existing = ""
                    if _safe_isfile(closure / filename):
                        existing = (closure / filename).read_text(
                            encoding="utf-8")
                    (closure / filename).write_text(
                        existing + " " + substring, encoding="utf-8")
            self.assertEqual(btc._stale_batch_units(closure), set())

    def test_pretty_specs_cover_all_six_modules(self) -> None:
        # Every pretty importer links, not just ado*: the unit still
        # ships all six exposed modules as one batch.
        self.assertEqual(
            sorted(s[3] for s in _pretty_specs()),
            ["Text.PrettyPrint",
             "Text.PrettyPrint.Annotated",
             "Text.PrettyPrint.Annotated.HughesPJ",
             "Text.PrettyPrint.Annotated.HughesPJClass",
             "Text.PrettyPrint.HughesPJ",
             "Text.PrettyPrint.HughesPJClass"])

    def test_pretty_is_still_a_batch_unit(self) -> None:
        self.assertTrue(btc._is_batch_unit(PRETTY_UNIT))

    def test_canary_sources_define_both_instances(self) -> None:
        # Each canary names an instance the unit's own source defines.
        archive_dir = btc.HACKAGE_TARBALL_DIR
        if not _safe_isfile(archive_dir / "pretty-1.1.3.6.tar.gz"):
            self.skipTest("pinned pretty tarball absent here")
        archive = archive_dir / "pretty-1.1.3.6.tar.gz"
        member = "pretty-1.1.3.6/src/Text/PrettyPrint/HughesPJ.hs"
        with tarfile.open(archive, "r:gz") as tf:
            handle = tf.extractfile(member)
            assert handle is not None, f"no {member} in tarball"
            text = handle.read().decode("utf-8")
        self.assertIn("instance Show Doc", text)
        self.assertIn("instance Eq Doc", text)

    def test_pretty_build_stays_flag_minimal(self) -> None:
        # INV-QUAL-006: the fix adds a content marker, not build flags.
        # pretty keeps its single `-cpp` extra flag and the default
        # `-O1` level (matching the installed `.hi` level: the package
        # `.cabal` sets no optimizer flag).
        self.assertEqual(btc.OOT_EXTRA_FLAGS.get(PRETTY_UNIT), ["-cpp"])
        self.assertNotIn(PRETTY_UNIT, btc.OOT_OPT_FLAGS)

    def test_safe_helpers_fail_closed_on_denied_stat(self) -> None:
        # The perm-tri ad contract for this file's own probes: a denied
        # stat (Linux-9 ghcup layout) fails closed instead of raising.
        with tempfile.TemporaryDirectory(prefix="w252-perm-") as tmp:
            target = Path(tmp) / "probe-target"
            with mock.patch.object(
                    Path, "is_file",
                    side_effect=PermissionError(13, "denied")):
                self.assertFalse(_safe_isfile(target))
            with mock.patch.object(
                    Path, "glob",
                    side_effect=PermissionError(13, "denied")):
                self.assertEqual(_safe_glob(tmp, "*.jstg.json"), [])


class PrettyShowNegativeTests(unittest.TestCase):
    """Negative (-) leg: renames, duplicates, and silent skips refuse."""

    def test_canary_names_stay_exact(self) -> None:
        # The canaries are the exact refused DFun names from the live
        # failures; a renamed marker stops matching the link hole.
        self.assertEqual(PRETTY_EQ_CANARY, "$fEqDoc1")
        self.assertEqual(PRETTY_SHOW_CANARY, "$fShowDoc")
        markers = btc.OOT_REQUIRED_CONTENT.get(PRETTY_UNIT, [])
        self.assertEqual(len(markers), 2)
        self.assertEqual(
            sorted(f for f, _ in markers), [PRETTY_DOC, PRETTY_DOC])

    def test_no_duplicate_pretty_modules(self) -> None:
        pairs = [(s[1], s[3]) for s in _pretty_specs()]
        self.assertEqual(len(pairs), len(set(pairs)),
                         "negative: duplicate (unit, module) specs")

    def test_pretty_specs_route_to_tarball_build(self) -> None:
        # A spec whose unit resolves nowhere falls into the loud
        # `skipped` report and leaves a link hole; the pretty specs
        # must each resolve through the tarball fallback.
        archive_dir = btc.HACKAGE_TARBALL_DIR
        if not _safe_isfile(archive_dir / "pretty-1.1.3.6.tar.gz"):
            self.skipTest("pinned pretty tarball absent here")
        with tempfile.TemporaryDirectory(prefix="w252-roots-") as tmp:
            root = btc._oot_tarball_root(PRETTY_UNIT, Path(tmp))
            self.assertIsNotNone(root)
            assert root is not None
            for spec in _pretty_specs():
                resolved = btc._oot_src_root(
                    spec[1], spec[2], spec[3], {PRETTY_UNIT: root})
                self.assertIsNotNone(
                    resolved,
                    f"negative: {spec[0]} routes nowhere "
                    "(would only print `skipped`)")

    def test_unresolvable_unit_stays_non_batch(self) -> None:
        self.assertFalse(btc._is_batch_unit("fhqwhgads-9.9.9.9"))
        self.assertIsNone(
            btc._oot_src_root("fhqwhgads-9.9.9.9", "libraries/nope",
                              "Nope", {}))

    def test_no_post_compile_hash_editing(self) -> None:
        # The compiler's "compiled against another version" refusal is
        # deliberate: stale documents are rebuilt from source, never
        # hash-edited.
        text = (ROOT / "scripts" / "build_testsuite_closure.py").read_text(
            encoding="utf-8")
        self.assertNotIn("normalize_closure_import_hashes", text)
        self.assertNotIn('imp["hash"] =', text)


if __name__ == "__main__":
    unittest.main()
