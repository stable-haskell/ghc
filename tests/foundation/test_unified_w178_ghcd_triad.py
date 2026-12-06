# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for bounded, duplicate-free ``--seed`` lists (w178).

Defect: ``seedsOf`` accepted a repeated ``--seed`` operand (the file would
load twice) and an unbounded number of pairs. Fix: repeated operands and
more than 256 pairs are refused fail-closed
(See Note [Seed lists are bounded and duplicate-free]).

Regression: ``--mcp --seed a.ws --seed a.ws`` classifies ``Left``.
Positive (+): distinct seeds (incl. ``a.ws`` vs ``./a.ws``) and exactly 256
pairs still classify, order preserved.
Negative (-): 257 pairs, a late duplicate, and the built ``ghcd`` binary
refuse fail-closed.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities",
    "-Wredundant-constraints", "-Wmissing-export-lists",
]


def _run(argv, timeout=900):
    return subprocess.run(argv, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          cwd=str(ROOT), timeout=timeout)


def _pairs(names):
    return [x for n in names for x in ("--seed", n)]


class UnifiedW178GhcdTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w178-ghcd-"))

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _classify(self, args):
        lit = ",".join('"%s"' % a for a in args)
        r = _run([self.ghc, "-e", "print (classifyDaemonArgs [%s])" % lit,
                  "-inative-hs/ghcd", str(GHCD / "GHC" / "Driver" / "Daemon.hs")])
        self.assertEqual(r.returncode, 0, r.stderr.decode("utf-8", "replace"))
        return r.stdout.decode().strip()

    def test_module_strict_clean(self):
        r = _run([self.ghc, "-fno-code", *STRICT_FLAGS, "-inative-hs/ghcd",
                  "-outputdir", str(self.tmp / "o"),
                  str(GHCD / "GHC" / "Driver" / "Daemon.hs")])
        self.assertEqual(r.returncode, 0, r.stderr.decode("utf-8", "replace"))

    def test_regression_duplicate_seed(self):
        self.assertTrue(self._classify(["--mcp", *_pairs(["a.ws", "a.ws"])]).startswith("Left"))

    def test_positive_distinct_and_bound(self):
        self.assertEqual(self._classify(["--mcp", *_pairs(["a.ws", "./a.ws", "b.ws"])]),
                         'Right (DaemonMcp ["a.ws","./a.ws","b.ws"])')
        names = ["f%d.ws" % i for i in range(256)]
        out = self._classify(["--mcp", *_pairs(names)])
        self.assertTrue(out.startswith("Right"))
        self.assertIn('"f255.ws"', out)

    def test_negative_refusals(self):
        names = ["f%d.ws" % i for i in range(257)]
        self.assertTrue(self._classify(["--mcp", *_pairs(names)]).startswith("Left"))
        self.assertTrue(self._classify(["--mcp", *_pairs(["a", "b", "c", "a"])])
                        .startswith("Left"))

    def test_negative_built_binary_refuses(self):
        exe = self.tmp / "ghcd"
        b = _run([self.ghc, "--make", "-O0", *STRICT_FLAGS, "-hide-all-packages",
                  *[x for p in ("base", "bytestring", "containers", "directory",
                                "filepath", "time", "unix", "ghc", "ghc-boot")
                    for x in ("-package", p)],
                  "-inative-hs/ghcd", "-inative-hs/codegen", "-inative-hs/declscc",
                  str(GHCD / "GhcdMain.hs"), "-outputdir", str(self.tmp / "og"),
                  "-o", str(exe)])
        self.assertEqual(b.returncode, 0, b.stderr.decode("utf-8", "replace")[-3000:])
        r = _run([str(exe), "--mcp", *_pairs(["a.ws", "a.ws"])], timeout=60)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn(b"usage: ghcd", r.stderr + r.stdout)
        self.assertEqual(_run([str(exe), "--version"], timeout=60).returncode, 0)


if __name__ == "__main__":
    unittest.main()
