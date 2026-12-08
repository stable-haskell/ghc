#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 `+`/`-`/regression triad: w242 omni-phase Linux-9 portability.

Live failure (x86_64-linux-9 job-1680): NixOS ships only GHC 9.8.4, so the
three w242 gates that hard-required GHC 9.14.1 went red even though every
9.8.4 leg was green:

* ``test_both_ghcs_present_with_expected_versions`` asserted 9.14.1 non-None;
* ``test_all_eleven_real_closure_clean_both_ghcs`` asserted a 9.14 resolver;
* ``test_probe_executes_27_of_27_both_ghcs`` asserted a 9.14 resolver.

Fixed policy (pinned in the w242 module under test): GHC 9.8.4 is required
on every host (fails if missing); GHC 9.14.1 is required on ``darwin``
(fails if missing there) but optional elsewhere -- when
``find_ghc914()`` returns ``None`` off-darwin, the version gate verifies
9.8.4 then ``skipTest``s (unittest exit 0), while the strict-compile and
probe gates run the full 9.8.4 baseline and pass over the 9.14.1 leg with
no failure and no skip.

Triad layout (INV-QUAL-007):

* regression: the w242 source carries the non-darwin 9.14 fallback
  (``sys.platform``/``darwin`` branch with the
  ``GHC 9.14.1 unavailable on non-darwin host`` skip after the 9.8.4
  gate), both resolvers probe only through ``_safe_isfile`` (no
  unguarded ``Path(env).is_file()``), the strict flags and the one
  shared ``-outputdir`` per GHC are preserved, and the
  ``test_linux9_ghcup_perm_triad`` probe scan reports zero unguarded
  ``.ghcup``/``/nix/store`` stat probes on the w242 file and on this file;
* positive (+): the w242 module imports, its resolvers find the real
  host toolchains (9.8.4 required; 9.14.1 required on darwin), the live
  version gate passes on this host, and a simulated
  ``find_ghc914 -> None`` on ``sys.platform == "linux"`` verifies 9.8.4
  then skips (no failure) while the full 9.8.4 strict-compile and
  27/27 probe legs run green;
* negative (-): the same ``find_ghc914 -> None`` simulation on
  ``sys.platform == "darwin"`` fails closed on all three gates, a
  ``find_ghc984 -> None`` simulation on ``linux`` fails closed on all
  three gates, and total stat denial (``EACCES`` on every probe) fails
  closed to ``False``/``None`` without raising.
"""

from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path
from unittest import mock

FOUNDATION = Path(__file__).resolve().parent

W242_NAME = "test_unified_w242_mstg_omni_phase_triad"
W248_NAME = "test_unified_w248_omni_phase_portability_triad"
PERM_NAME = "test_linux9_ghcup_perm_triad"

SKIP_914_MESSAGE = "GHC 9.14.1 unavailable on non-darwin host"


def _load(name: str):
    """Load a sibling triad module by file path (no package import)."""
    location = FOUNDATION / (name + ".py")
    spec = importlib.util.spec_from_file_location("w248_sib_" + name, location)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


W242 = _load(W242_NAME)
PERM = _load(PERM_NAME)

W242_PATH = FOUNDATION / (W242_NAME + ".py")
W248_PATH = FOUNDATION / (W248_NAME + ".py")

DARWIN_GATES = (
    (W242.StrictCompilationTests, "test_both_ghcs_present_with_expected_versions"),
    (W242.StrictCompilationTests, "test_all_eleven_real_closure_clean_both_ghcs"),
    (W242.PositiveTests, "test_probe_executes_27_of_27_both_ghcs"),
)


class PortabilityRegressionTests(unittest.TestCase):
    def test_regression_source_has_nondarwin_914_fallback(self) -> None:
        src = W242_PATH.read_text(encoding="utf-8")
        for needle in (
            "import sys",
            'sys.platform == "darwin"',
            SKIP_914_MESSAGE,
            "darwin requires 9.14.1",
            "no GHC 9.8.4 available for strict gate",
        ):
            self.assertIn(needle, src, "missing fallback marker: %s" % needle)
        # The 9.8.4 gate is verified BEFORE any 9.14 fallback can trigger.
        required = src.index("no GHC 9.8.4 available for strict gate")
        skipped = src.index(SKIP_914_MESSAGE)
        self.assertLess(required, skipped,
                        "9.8.4 gate must precede the non-darwin 9.14 skip")

    def test_regression_resolvers_use_safe_probes(self) -> None:
        src = W242_PATH.read_text(encoding="utf-8")
        self.assertIn("def _safe_isfile", src)
        self.assertIn("def _safe_isdir", src)
        # No unguarded env-pin probe remains in the resolver path.
        self.assertNotIn("Path(env).is_file()", src)
        self.assertIn('return _find_ghc("PINNED_GHC914"', src)
        self.assertIn('return _find_ghc("PINNED_GHC984"', src)
        # The guards fail closed on OSError shapes (perm-triadd contract).
        denied = PermissionError(13, "Permission denied")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(W242._safe_isfile(Path("/root/.ghcup/bin/ghc")))
        with mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(W242._safe_isdir(Path("/nix/store/lane")))

    def test_regression_perm_scanner_clean_on_portability_files(self) -> None:
        # The test_linux9_ghcup_perm_triad probe scan passes on the w242
        # file under test and on this triad file: zero unguarded
        # .ghcup//nix/store stat probes in either.
        for path in (W242_PATH, W248_PATH):
            with self.subTest(file=path.name):
                self.assertEqual(PERM._unguarded_ghcup_probes(path), [])

    def test_regression_strict_flags_and_shared_outputdir_preserved(self) -> None:
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates",
                     "-Widentities", "-Wredundant-constraints"):
            self.assertIn(flag, W242.STRICT_FLAGS, "lost strict flag: %s" % flag)
        self.assertEqual(W242.PROBE_COUNT, 27)
        self.assertEqual(len(W242.OWNED), 11)
        self.assertEqual(len(W242.MAINS), 2)
        src = W242_PATH.read_text(encoding="utf-8")
        self.assertIn('"-outputdir"', src)
        self.assertIn("def _shared_outdir", src)
        self.assertIn("def _shared_tmp", src)


class PortabilityPositiveTests(unittest.TestCase):
    def test_positive_current_host_resolvers_and_version_gate(self) -> None:
        # GHC 9.8.4 is required on this host too (fails if missing).
        ghc984 = W242.find_ghc984()
        self.assertIsNotNone(ghc984, "GHC 9.8.4 missing on this host")
        assert ghc984 is not None
        self.assertTrue(W242.ghc_version(ghc984).startswith("9.8"),
                        "9.8 gate would run on %s" % W242.ghc_version(ghc984))
        # GHC 9.14.1 is required on darwin; elsewhere it is reported.
        ghc914 = W242.find_ghc914()
        if sys.platform == "darwin":
            self.assertIsNotNone(ghc914, "darwin requires GHC 9.14.1")
        if ghc914 is not None:
            self.assertTrue(W242.ghc_version(ghc914).startswith("9.14"),
                            "9.14 gate would run on %s"
                            % W242.ghc_version(ghc914))
        # The live version gate passes on this host (or skips only when
        # 9.14.1 is genuinely absent off-darwin); it never fails here.
        case = W242.StrictCompilationTests(
            "test_both_ghcs_present_with_expected_versions")
        try:
            case.test_both_ghcs_present_with_expected_versions()
        except unittest.SkipTest:
            self.assertNotEqual(sys.platform, "darwin")
            self.assertIsNone(ghc914)

    def test_positive_simulated_linux_without_914_version_gate_skips(self) -> None:
        # Linux-9 shape: 9.14.1 absent off-darwin. The gate must verify
        # 9.8.4 and then skip (unittest exit 0) -- never fail.
        with mock.patch.object(W242, "find_ghc914", return_value=None), \
                mock.patch.object(sys, "platform", "linux"):
            self.assertIsNotNone(W242.find_ghc984(),
                                 "9.8.4 must resolve in the simulation")
            case = W242.StrictCompilationTests(
                "test_both_ghcs_present_with_expected_versions")
            with self.assertRaises(unittest.SkipTest) as ctx:
                case.test_both_ghcs_present_with_expected_versions()
            self.assertIn("non-darwin", str(ctx.exception))

    def test_positive_simulated_linux_without_914_closure_clean_984(self) -> None:
        # Full 9.8.4 strict-compile baseline runs green with no 9.14 leg.
        with mock.patch.object(W242, "find_ghc914", return_value=None), \
                mock.patch.object(sys, "platform", "linux"):
            case = W242.StrictCompilationTests(
                "test_all_eleven_real_closure_clean_both_ghcs")
            case.test_all_eleven_real_closure_clean_both_ghcs()

    def test_positive_simulated_linux_without_914_probe_passes_984(self) -> None:
        # Full 9.8.4 27/27 probe baseline runs green with no 9.14 leg.
        with mock.patch.object(W242, "find_ghc914", return_value=None), \
                mock.patch.object(sys, "platform", "linux"):
            case = W242.PositiveTests("test_probe_executes_27_of_27_both_ghcs")
            case.test_probe_executes_27_of_27_both_ghcs()


class PortabilityNegativeTests(unittest.TestCase):
    def test_negative_simulated_darwin_without_914_fails_closed(self) -> None:
        # Darwin shape: 9.14.1 absent on darwin must FAIL every gate
        # (AssertionError), never skip and never pass.
        with mock.patch.object(W242, "find_ghc914", return_value=None), \
                mock.patch.object(sys, "platform", "darwin"):
            for cls, name in DARWIN_GATES:
                with self.subTest(test=name):
                    with self.assertRaises(AssertionError):
                        getattr(cls(name), name)()

    def test_negative_simulated_linux_without_984_fails_closed(self) -> None:
        # 9.8.4 is required everywhere: absent on linux must FAIL every
        # gate (AssertionError), never skip and never pass.
        with mock.patch.object(W242, "find_ghc984", return_value=None), \
                mock.patch.object(sys, "platform", "linux"):
            for cls, name in DARWIN_GATES:
                with self.subTest(test=name):
                    with self.assertRaises(AssertionError):
                        getattr(cls(name), name)()

    def test_negative_total_stat_denial_fails_closed(self) -> None:
        # Every probe raising EACCES still yields False/None, never raises.
        denied = PermissionError(13, "Permission denied")
        with mock.patch.object(Path, "is_file", side_effect=denied), \
                mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(W242._safe_isfile(Path("/root/.ghcup/bin/ghc")))
            self.assertFalse(W242._safe_isdir(Path("/nix/store/lane")))
            self.assertIsNone(W242.find_ghc984())
            self.assertIsNone(W242.find_ghc914())


if __name__ == "__main__":
    unittest.main()
