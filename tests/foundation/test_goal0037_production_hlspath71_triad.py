# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for install-ghcd-hls via the stage1 closure.

Regression: ``install-ghcd-hls`` must not revive the stale direct
``ghc --make`` build (incomplete -i/package list, cannot compile the
unified ghcd); it delegates to ``mk/goal0037-stage12.mk stage1`` with
``PINNED_GHC`` forwarded from ``GHCD_GHC_BIN``/``PINNED_GHC`` and installs
the produced stage1 ``ghcd`` plus the HLS wrapper shims, preserving the
PREFIX-required, absolute/executable GHC, and selfcheck behavior.

Positive (+): the real linked closure stage1 builds (``REAL_PKGS`` in
stage12, the four packages in ``cabal.project.stage1``, ``exe:ghcd`` in
``ghcd.cabal`` sharing ``GhcdMain.hs`` and linking
``GhcJvm.Frontend.Driver``) is present on disk.

Negative (-): synthetic recipes restoring the direct build, dropping a
selfcheck, or accepting a relative GHC path each fail the checker.

Source-only: no builds or program runs; writes only under temp dirs.
"""

from __future__ import annotations

import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]

REQUIRED = [
    '$(MAKE) -f mk/goal0037-stage12.mk stage1 PINNED_GHC="$$GHC_BIN"',
    'GHC_BIN="$(or $(GHCD_GHC_BIN),$(PINNED_GHC))"',
    "PREFIX=<dir> is required",
    "GHC binary path must be absolute",
    "GHC not executable",
    'STAGE1_BIN="$(CURDIR)/.build/goal0037/stage1/ghcd"',
    "stage1 ghcd not executable",
    'install -m 755 "$$STAGE1_BIN" "$$P/bin/ghcd"',
    'native-hs/ghcd/bin/haskell-language-server-wrapper "$$P/bin/haskell-language-server-wrapper"',
    'ln -sf haskell-language-server-wrapper "$$P/bin/haskell-language-server"',
    'ln -sf haskell-language-server-wrapper "$$P/bin/hls"',
    '"$$P/bin/ghcd" --self-check',
    '"$$P/bin/haskell-language-server-wrapper" --test',
    '"$$P/bin/hls" --numeric-version',
]

FORBIDDEN = [
    '"$$GHC_BIN" --make',
    "ghcd-hls-obj",
    "-hide-all-packages",
    "-ifrontend/src",
    "native-hs/ghcd/GhcdMain.hs",
    "-package ghc-boot-th",
    "jvm/compiler",
]


def recipe_body(path: Path) -> str:
    lines = path.read_text(encoding="utf-8").splitlines()
    start = next(i for i, ln in enumerate(lines) if ln.startswith("install-ghcd-hls:"))
    body = []
    for ln in lines[start + 1 :]:
        if ln.strip() == "" or not ln.startswith("\t"):
            break
        body.append(ln)
    return "\n".join(body)


def violations(recipe: str) -> list[str]:
    bad = ["missing: " + needle for needle in REQUIRED if needle not in recipe]
    bad += ["forbidden: " + needle for needle in FORBIDDEN if needle in recipe]
    return bad


class RegressionTest(unittest.TestCase):
    def test_real_recipe_delegates_to_stage1_and_passes_checker(self):
        recipe = recipe_body(REPO / "Makefile")
        self.assertEqual(violations(recipe), [])


class PositiveTest(unittest.TestCase):
    def test_stage1_linked_closure_is_real(self):
        stage12 = (REPO / "mk/goal0037-stage12.mk").read_text(encoding="utf-8")
        self.assertIn(
            "REAL_PKGS = exe:ghcd exe:ghc lib:ghc-jvm-umbrella "
            "lib:pkg-cas lib:cas-ghc-lib",
            stage12,
        )
        self.assertIn("STAGE1_BIN := $(BUILD)/stage1/ghcd", stage12)
        project = (REPO / "cabal.project.stage1").read_text(encoding="utf-8")
        for pkg in (
            "ghc-jvm-umbrella.cabal",
            "pkg-cas.cabal",
            "cas-ghc-lib.cabal",
            "ghcd/ghcd.cabal",
        ):
            self.assertIn(pkg, project)
        cabal = (REPO / "native-hs/ghcd/ghcd.cabal").read_text(encoding="utf-8")
        self.assertEqual(cabal.count("main-is:          GhcdMain.hs"), 2)
        self.assertIn("GhcJvm.Frontend.Driver", cabal)
        self.assertTrue((REPO / "frontend/app/GhcJvm/Frontend/Driver.hs").is_file())
        wrapper = REPO / "native-hs/ghcd/bin/haskell-language-server-wrapper"
        self.assertTrue(wrapper.is_file())

    def test_synthetic_good_recipe_passes_in_tempdir(self):
        body = "\n".join("\t" + needle for needle in REQUIRED)
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "Makefile.snippet"
            path.write_text("install-ghcd-hls:\n" + body + "\n", encoding="utf-8")
            self.assertEqual(violations(recipe_body(path)), [])


class NegativeTest(unittest.TestCase):
    def _mutated(self, transform) -> list[str]:
        recipe = recipe_body(REPO / "Makefile")
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "Makefile.snippet"
            path.write_text(transform(recipe), encoding="utf-8")
            return violations(path.read_text(encoding="utf-8"))

    def test_direct_make_revival_fails_closed(self):
        bad = self._mutated(lambda r: r + '\n\t"$$GHC_BIN" --make GhcdMain.hs -hide-all-packages')
        self.assertTrue(any("forbidden" in b for b in bad), bad)

    def test_dropped_selfcheck_fails_closed(self):
        bad = self._mutated(lambda r: r.replace('"$$P/bin/ghcd" --self-check', "true"))
        self.assertTrue(any("--self-check" in b for b in bad), bad)

    def test_relative_ghc_acceptance_fails_closed(self):
        bad = self._mutated(
            lambda r: r.replace("GHC binary path must be absolute", "GHC path unchecked")
        )
        self.assertTrue(any("absolute" in b for b in bad), bad)

    def test_dropped_stage1_delegation_fails_closed(self):
        bad = self._mutated(
            lambda r: r.replace(
                '$(MAKE) -f mk/goal0037-stage12.mk stage1 PINNED_GHC="$$GHC_BIN"',
                "true",
            )
        )
        self.assertTrue(any("goal0037-stage12" in b for b in bad), bad)


if __name__ == "__main__":
    unittest.main()
