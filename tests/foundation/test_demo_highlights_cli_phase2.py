#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Phase-2 gate for the Demo Highlights CLI differential harness.

Static checks only (no JVM execution): the new
``native-hs/demo-highlights/DemoHighlightsCli.hs`` harness must pin one
CLI vector per flagship app, carry the INV-QUAL-007 + / - / regression
triad, classify every full-executable blocker, and stay wired into
``DemoHighlightsCheck.hs`` and the cabal package.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLI = ROOT / "native-hs/demo-highlights/DemoHighlightsCli.hs"
CHECK = ROOT / "native-hs/demo-highlights/DemoHighlightsCheck.hs"
CABAL = ROOT / "native-hs/demo-highlights/demo-highlights.cabal"
APPS = ("hscolour", "alex", "happy", "ShellCheck", "cabal-install", "ghcup", "pandoc")
PARTIAL_RE = re.compile(r"\b(head|tail|init|last|fromJust|!!|read)\b")


def _text(path: Path) -> str:
    return path.read_text(encoding="utf-8")


class DemoHighlightsCliPhase2Tests(unittest.TestCase):
    def test_module_exists_with_spdx_and_note(self) -> None:
        self.assertTrue(CLI.is_file(), CLI)
        text = _text(CLI)
        self.assertIn("SPDX-License-Identifier: Apache-2.0", text)
        self.assertIn("Note [DemoHighlightsCli vectors]", text)
        self.assertIn("See Note [DemoHighlightsCli vectors]", text)

    def test_pins_all_seven_apps(self) -> None:
        text = _text(CLI)
        for app in ("AppHscolour", "AppAlex", "AppHappy", "AppShellCheck",
                    "AppCabalInstall", "AppGhcup", "AppPandoc"):
            self.assertIn(app, text, app)
        names = re.findall(r"\"([a-z0-9-]+-cli)\"", text)
        self.assertGreaterEqual(len(set(names)), 7, names)

    def test_triad_legs_present(self) -> None:
        text = _text(CLI)
        self.assertIn("cliVectors", text)
        self.assertIn("negativeCases", text)
        self.assertIn("triadChecks", text)
        self.assertIn("positive cli", text)
        self.assertIn("negative cli", text)
        self.assertIn("regression", text)

    def test_blocker_taxonomy_total(self) -> None:
        text = _text(CLI)
        for kind in ("BlockerNone", "BlockerPreprocessor", "BlockerCdep",
                     "BlockerPrimop", "BlockerFfi", "BlockerMissingDep"):
            self.assertIn(kind, text, kind)
        self.assertIn("classifyBlocker", text)

    def test_no_partial_prelude_calls(self) -> None:
        text = _text(CLI)
        for line in text.splitlines():
            stripped = line.strip()
            if stripped.startswith("--"):
                continue
            self.assertIsNone(PARTIAL_RE.search(line), line)

    def test_wired_into_check_and_cabal(self) -> None:
        check = _text(CHECK)
        self.assertIn("DemoHighlightsCli", check)
        self.assertIn("triadChecks", check)
        self.assertIn("DemoHighlightsCli.hs", check)
        cabal = _text(CABAL)
        self.assertIn("DemoHighlightsCli", cabal)

    def test_normalisation_contract(self) -> None:
        text = _text(CLI)
        self.assertIn("normalizeCliOutput", text)
        self.assertIn("compareCli", text)
        self.assertIn("not (null normExp)", text)


if __name__ == "__main__":
    unittest.main()
