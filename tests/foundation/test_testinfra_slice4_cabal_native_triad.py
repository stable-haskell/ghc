# SPDX-License-Identifier: Apache-2.0
"""Lane 107 slice 4: upstream-native Stackage/Flagship cleanup triad.

Audit outcome (2026-12-01, verified by ``AuditNoDeadIslands`` below):
every owned runner (``scripts/run_stackage*.py``,
``scripts/run_flagship*.py``) and every ``native-hs/driver/Stackage*.hs``
module carries at least one live external reference across ``Makefile``,
``scripts/``, ``tests/`` and ``native-hs/`` (counts: stackage runners
1-12 refs, flagship runners 1-10 refs, HS modules 2-5 refs; zero orphan
``*synthetic*``/``*probe_island*`` files under ``scripts/``). No file met
the zero-reference bar, so slice 4 retires nothing and instead hardens
the one unpinned seam the audit found: ``find_store_cabal`` in
``scripts/run_flagship_real_builds.py`` fell back to an unpinned
``PATH`` ``cabal`` (``INV-FFI-004`` violation), now Nix-store-only with
honest ``None`` (``BLOCKED``) when no store binary exists.

``INV-QUAL-007`` triad for that defect:

* regression: a ``PATH``-only ``cabal`` resolves to ``None`` (the exact
  pre-fix failure returned the unpinned ``PATH`` binary);
* ``+``: real store candidates resolve deterministically to the pinned
  ``/nix/store`` binary, and the ecosystem runner's ``CABAL_BIN`` pin
  stays absolute and store-bound;
* ``-``: missing/corrupt store candidates fail closed to ``None`` (no
  exception, no ``PATH`` escape), synthetic probe islands stay absent,
  and the ``PATH`` fallback stays textually gone from owned runners.
"""

from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_apps_ecosystem_real as H
import run_flagship_real_builds as R

#: Owned Lane 107 runners (module name without ``.py``).
OWNED_RUNNERS = (
    "run_stackage_conformance",
    "run_stackage_live_closure",
    "run_stackage_matrix",
    "run_stackage_w6_diff",
    "run_stackage_wave5_probe",
    "run_flagship_apps_ecosystem_real",
    "run_flagship_apps_matrix",
    "run_flagship_cardano_probe",
    "run_flagship_real_builds",
    "run_flagship_simplex_probe",
    "run_flagship_tools_real",
)

#: Owned Lane 107 Haskell driver modules (without ``.hs``).
OWNED_HS_MODULES = (
    "StackageBuilder",
    "StackageCabalParser",
    "StackageClassifier",
    "StackageConformanceCheck",
    "StackageConformanceMain",
    "StackageDagPlanner",
    "StackageDiffTriage",
    "StackageDiffTriageMain",
    "StackageDrivers",
    "StackageHashUtil",
    "StackagePixelFacet",
    "StackageProcess",
    "StackageReportEmitter",
    "StackageSnapshotModel",
    "StackageTestRunner",
)

#: Filename fragments that would mark a synthetic probe island. Slice 4
#: retired none (audit: zero orphans), so this set must stay unmatched.
RETIRED_ISLAND_FRAGMENTS = ("synthetic", "probe_island")


def _search_roots():
    yield ROOT / "Makefile"
    yield ROOT / "native-hs" / "driver" / "stackage-conformance.cabal"
    yield from (ROOT / "scripts").glob("*.py")
    yield from (ROOT / "tests" / "foundation").glob("*.py")


def _count_external_refs(name: str, own_file: str) -> int:
    refs = 0
    for path in _search_roots():
        if path.name == own_file:
            continue
        try:
            text = path.read_text(encoding="utf-8", errors="ignore")
        except OSError:
            continue
        if name in text:
            refs += 1
    return refs


def _make_store_cabal(tmp: str, store_name: str) -> str:
    """Create a real executable-looking store ``cabal`` under tmp."""
    cabal = Path(tmp) / store_name / "bin" / "cabal"
    cabal.parent.mkdir(parents=True)
    cabal.write_text("#!/bin/sh\nexec true\n", encoding="utf-8")
    return str(cabal)


class RegressionPinnedCabal(unittest.TestCase):
    """Regression: ``PATH``-only ``cabal`` must never be accepted."""

    def test_regression_path_only_cabal_resolves_to_none(self) -> None:
        # Exact pre-fix failure: with no store binary but a ``PATH``
        # ``cabal`` present, the old code returned the unpinned binary.
        with mock.patch.object(R.glob, "glob", return_value=[]), \
                mock.patch.object(R.shutil, "which",
                                  return_value="/usr/local/bin/cabal"):
            self.assertIsNone(R.find_store_cabal())

    def test_regression_no_path_fallback_in_owned_runners(self) -> None:
        for runner in OWNED_RUNNERS:
            text = (ROOT / "scripts" / f"{runner}.py").read_text(
                encoding="utf-8")
            self.assertNotIn('shutil.which("cabal")', text, msg=runner)
            self.assertNotIn("shutil.which('cabal')", text, msg=runner)


class PositivePinnedCabal(unittest.TestCase):
    """``+``: valid pinned invocations resolve deterministically."""

    def test_store_candidate_resolves(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cabal = _make_store_cabal(tmp, "hash-cabal-install-3.17.0.0")
            with mock.patch.object(R.glob, "glob", return_value=[cabal]):
                self.assertEqual(R.find_store_cabal(), Path(cabal))

    def test_first_sorted_store_candidate_wins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            second = _make_store_cabal(tmp, "z-cabal-install-3.17.0.0")
            first = _make_store_cabal(tmp, "a-cabal-install-3.17.0.0")
            with mock.patch.object(R.glob, "glob",
                                   return_value=[second, first]):
                self.assertEqual(R.find_store_cabal(), Path(first))

    def test_resolution_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cabal = _make_store_cabal(tmp, "hash-cabal-install-3.17.0.0")
            with mock.patch.object(R.glob, "glob", return_value=[cabal]):
                self.assertEqual(R.find_store_cabal(), R.find_store_cabal())

    def test_ecosystem_runner_cabal_bin_stays_pinned(self) -> None:
        self.assertTrue(H.CABAL_BIN.is_absolute())
        self.assertTrue(str(H.CABAL_BIN).startswith("/nix/store/"))
        self.assertIn("cabal-install", str(H.CABAL_BIN))
        self.assertTrue(H.EXPECTED_CABAL_VERSION.startswith(
            b"cabal-install version 3.17.0.1"))
        self.assertEqual(H.EXPECTED_CABAL_NUMERIC, b"3.17.0.1\n")

    def test_all_owned_runners_still_importable(self) -> None:
        import importlib

        for runner in OWNED_RUNNERS:
            mod = importlib.import_module(runner)
            self.assertTrue(mod.__name__ == runner, msg=runner)


class NegativeRefusal(unittest.TestCase):
    """``-``: invalid inputs fail closed; retired islands stay gone."""

    def test_missing_store_candidate_yields_none(self) -> None:
        missing = "/nix/store/deadbeef-cabal-install-9.9.9/bin/cabal"
        self.assertFalse(Path(missing).exists())
        with mock.patch.object(R.glob, "glob", return_value=[missing]):
            self.assertIsNone(R.find_store_cabal())

    def test_empty_store_yields_none_without_exception(self) -> None:
        with mock.patch.object(R.glob, "glob", return_value=[]):
            self.assertIsNone(R.find_store_cabal())

    def test_retired_synthetic_islands_stay_gone(self) -> None:
        present = [p.name for p in (ROOT / "scripts").iterdir()
                   if any(frag in p.name
                          for frag in RETIRED_ISLAND_FRAGMENTS)]
        self.assertEqual(present, [])

    def test_owned_hs_modules_stay_wired_in_cabal_file(self) -> None:
        cabal_text = (ROOT / "native-hs" / "driver"
                      / "stackage-conformance.cabal").read_text(
                          encoding="utf-8")
        for module in OWNED_HS_MODULES:
            self.assertIn(module, cabal_text, msg=module)


class AuditNoDeadIslands(unittest.TestCase):
    """Audit pins: every owned file keeps a live external reference."""

    def test_every_owned_runner_has_external_reference(self) -> None:
        for runner in OWNED_RUNNERS:
            refs = _count_external_refs(runner, f"{runner}.py")
            self.assertGreaterEqual(refs, 1, msg=runner)

    def test_every_owned_hs_module_has_external_reference(self) -> None:
        for module in OWNED_HS_MODULES:
            refs = _count_external_refs(module, f"{module}.hs")
            self.assertGreaterEqual(refs, 1, msg=module)


if __name__ == "__main__":
    unittest.main()
