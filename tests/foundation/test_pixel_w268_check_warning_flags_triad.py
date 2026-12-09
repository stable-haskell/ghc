# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w268 check/warning flags & driver parity.

Regression: ``-Wmissed-specialisations`` and ``-fmax-relevant-binds=<n>``
were refused by the adapter (and JarMain's numeric-``f`` lane) although
pinned GHC 9.14 accepts them (``--show-options``); ``-Wdefault`` /
``-Weverything`` rode the native CLI but were refused by the adapter,
breaking check/should_fail pixel rows.

Positive (+): ``-Wunused-packages``, ``-Wunused-imports``,
``-Wall-missed-specialisations``, ``-Wmissed-specialisations`` (and its
``-Wno-``/``-Werror=`` payloads), ``-fmax-relevant-binds=<n>`` /
``-fno-max-relevant-binds``, and ``-Wdefault`` / ``-Weverything`` with
``-Wno-`` variants forward verbatim through the adapter; JarMain and
SourceDriver carry the same lanes (SourceDriver forwards every
``-f``/``-W`` token to the real frontend, which validates loudly).

Negative (-): malformed numeric payloads, unknown ``-W`` names, and
``=`` payloads on bare groups refuse fail-closed (compact adapter
error, no banner bytes swallowed into a pass).
"""
from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ADAPTER_PATH = ROOT / "scripts" / "ghc_testsuite_compiler_adapter.py"
JARMAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
SOURCE_DRIVER = (ROOT / "jvm/compiler/src/ghcjvm/compiler"
                 / "SourceDriver.java")

POSITIVE = (
    "-Wunused-packages", "-Wno-unused-packages",
    "-Wunused-imports", "-Wno-unused-imports",
    "-Wall-missed-specialisations", "-Wmissed-specialisations",
    "-Wno-missed-specialisations", "-Werror=missed-specialisations",
    "-Wno-error=missed-specialisations",
    "-Wall", "-Werror=unused-packages", "-Werror=unused-imports",
    "-fmax-relevant-binds=1", "-fmax-relevant-binds=42",
    "-fno-max-relevant-binds",
    "-Wdefault", "-Wno-default", "-Weverything", "-Wno-everything",
)
NEGATIVE = (
    "-fmax-relevant-binds=", "-fmax-relevant-binds=abc",
    "-fmax-relevant-binds=-1", "-fmax-relevant-binds=1x",
    "-fmax-relevant-binds", "-Wmissed-specialisation",
    "-Wfoo", "-Wdefault=1", "-Weverything=1", "-Wno-missed-specialisation",
)


def _load_adapter():
    spec = importlib.util.spec_from_file_location("w268_adapter", ADAPTER_PATH)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["w268_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


class W268CheckWarningFlagsTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.adapter = _load_adapter()

    def forwarded(self, *flags: str):
        return self.adapter.compile_arguments(["-c", "M.hs", *flags])

    # -- regression ------------------------------------------------------
    def test_regression_new_flags_forward(self) -> None:
        for flag in ("-Wmissed-specialisations", "-fmax-relevant-binds=5",
                     "-fno-max-relevant-binds", "-Wdefault", "-Weverything"):
            with self.subTest(flag=flag):
                self.assertEqual(self.forwarded(flag), ["-O0", "-c", "M.hs", flag])

    # -- positive (+) ----------------------------------------------------
    def test_positive_warning_and_numeric_flags_ride_verbatim(self) -> None:
        for flag in POSITIVE:
            with self.subTest(flag=flag):
                self.assertEqual(self.forwarded(flag), ["-O0", "-c", "M.hs", flag],
                                 self.forwarded(flag))

    def test_positive_combined_check_lane(self) -> None:
        flags = ["-Wunused-packages", "-Wall-missed-specialisations",
                 "-fmax-relevant-binds=3", "-Wno-everything"]
        self.assertEqual(self.forwarded(*flags), ["-O0", "-c", "M.hs", *flags])

    def test_positive_jarmain_and_sourcedriver_parity(self) -> None:
        jar = JARMAIN.read_text(encoding="utf-8")
        for token in ('"missed-specialisations"', '"-fmax-relevant-binds="',
                      '"-fno-max-relevant-binds"', '"unused-packages"',
                      '"unused-imports"', '"all-missed-specialisations"',
                      '"default"', '"everything"'):
            self.assertIn(token, jar)
        driver = SOURCE_DRIVER.read_text(encoding="utf-8")
        # ResidentSourceWorker delegates to SourceDriver.run, whose
        # namespaced-token rule forwards every -f/-W spelling verbatim.
        self.assertIn("arg.startsWith(\"-f\")", driver)
        self.assertIn("arg.startsWith(\"-W\")", driver)
        self.assertIn("extraFrontendArgs.add(arg)", driver)

    # -- negative (-) ----------------------------------------------------
    def test_negative_malformed_and_unknown_refuse_fail_closed(self) -> None:
        for flag in NEGATIVE:
            with self.subTest(flag=flag):
                with self.assertRaises(self.adapter.AdapterError) as ctx:
                    self.forwarded(flag)
                self.assertNotIsInstance(ctx.exception,
                                         self.adapter.GhcCliError)
                self.assertNotIn("Usage:", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
