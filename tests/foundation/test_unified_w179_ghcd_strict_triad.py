# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ghcd strict warnings and partial-function removal (w179).

Defect: ``GhcdMcpEpoch.evict`` re-indexed its own map with ``Map.!`` and
``LspServer`` used partial ``maximum`` (INV-QUAL-004), although every
use was guarded.

Fix: total replacements (See Note [Total ghcd sources] in
``native-hs/ghcd/GhcdMcpEpoch.hs``).

Regression: the source scan finds no partial function in production
modules. Positive (+): every production module type-checks under the full
strict flag set. Negative (-): the scanner flags an injected ``head``,
``fromJust``, ``!!`` and ``Map.!``, and ignores comments and strings; a
module with an incomplete pattern is refused under the strict flags.

Fixtures (HsBroken, HsHoles, HsDemo) are workspace inputs, not daemon code.
Prerequisite: pinned GHC 9.14 on ``PATH`` or ``PINNED_GHC``.
"""

from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")
FIXTURES = {"HsBroken.hs", "HsHoles.hs", "HsDemo.hs"}

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat", "-Wincomplete-patterns",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
PACKAGES = ["base", "containers", "directory", "filepath", "time",
            "bytestring", "unix", "ghc", "ghc-boot", "process", "text",
            "stm", "array"]

PARTIAL = re.compile(
    r"(?<![\w.'])(head|tail|init|last|fromJust|read|maximum|minimum|foldr1|foldl1)(?![\w'])"
    r"|(?<![!\w])!!(?!!)|\b(?:Map|M)\.!(?![\w!])")


def strip(src: str) -> str:
    """Drop line comments, block comments and string literals."""
    src = re.sub(r"\{-.*?-\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        out.append(re.sub(r"--.*$", "", line))
    return "\n".join(out)


def partials(src: str) -> list[str]:
    return [m.group(0) for m in PARTIAL.finditer(strip(src))]


def production() -> list[Path]:
    return sorted(p for p in GHCD.glob("*.hs") if p.name not in FIXTURES)


def ghc_check(files: list[Path], outdir: str, cwd: Path = ROOT):
    cmd = [PINNED_GHC, "--make", "-fno-code", "-fforce-recomp", *STRICT_FLAGS,
           "-hide-all-packages",
           *[a for p in PACKAGES for a in ("-package", p)],
           "-inative-hs/ghcd", "-inative-hs/codegen", "-inative-hs/declscc",
           "-outputdir", outdir, *map(str, files)]
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, timeout=900)


class StrictTriad(unittest.TestCase):
    def test_regression_no_partial_functions_in_production_modules(self):
        bad = {p.name: partials(p.read_text()) for p in production()}
        self.assertEqual({k: v for k, v in bad.items() if v}, {})

    def test_positive_epoch_evict_is_total(self):
        src = (GHCD / "GhcdMcpEpoch.hs").read_text()
        self.assertIn("Note [Total ghcd sources]", src)
        self.assertEqual(partials(src), [])

    def test_positive_scanner_ignores_comments_and_strings(self):
        self.assertEqual(partials('x = "head xs" -- last ys\n{- tail -}\n'), [])
        self.assertEqual(partials("f = headOr x\ng = readFile p\n"), [])

    def test_negative_scanner_flags_partials(self):
        for snippet in ("f = head xs", "f = fromJust m", "f = xs !! 3",
                        "f = m Map.! k", "f = maximum xs", "f = read s"):
            self.assertNotEqual(partials(snippet), [], snippet)

    def test_positive_modules_typecheck_under_strict_flags(self):
        mains = [p for p in production()
                 if re.search(r"^module Main\b|^main\s*::", p.read_text(), re.M)]
        libs = [p for p in production() if p not in mains]
        with tempfile.TemporaryDirectory() as td:
            # Libraries together, each Main separately (duplicate Main otherwise).
            r = ghc_check(libs, td)
            self.assertEqual(r.returncode, 0, r.stderr[-3000:] + r.stdout[-3000:])
            for m in mains:
                r = ghc_check([m], td)
                self.assertEqual(r.returncode, 0, f"{m.name}\n{r.stderr[-3000:]}{r.stdout[-3000:]}")

    def test_negative_incomplete_pattern_refused(self):
        with tempfile.TemporaryDirectory() as td:
            f = Path(td) / "Bad.hs"
            f.write_text("module Bad (f) where\nf :: Maybe Int -> Int\nf (Just x) = x\n")
            r = ghc_check([f], td + "/o", cwd=Path(td))
            self.assertNotEqual(r.returncode, 0)
            self.assertIn("incomplete", (r.stderr + r.stdout).lower())


if __name__ == "__main__":
    unittest.main()
