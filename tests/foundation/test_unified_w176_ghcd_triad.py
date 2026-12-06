# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for well-formed ``--seed`` paths in the daemon classifier (w176).

Defect: ``validSeedOperand`` (w174) refused empty and flag-shaped operands
but still accepted an operand containing NUL or other control characters
and arbitrarily long operands. A NUL truncates the path at the C boundary
(``a.ws\\0evil`` opens ``a.ws``). Fix: control characters and operands
longer than 4096 characters are refused
(See Note [Seed operands are well-formed paths]).

Regression: ``--mcp --seed "a.ws<NUL>evil"`` classifies ``Left``.
Positive (+): ordinary, unicode, spaced, 4096-char operands still classify.
Negative (-): NUL, newline, DEL, 4097-char operands and the built ``ghcd``
binary refuse fail-closed.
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


def _hs(s: str) -> str:
    """Haskell string literal using only decimal escapes (ASCII-safe)."""
    return '"' + "".join("\\%d\\&" % ord(c) if not c.isalnum() or ord(c) > 126
                         else c for c in s) + '"'


class UnifiedW176GhcdTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w176-ghcd-"))

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _classify(self, args):
        expr = "print (classifyDaemonArgs [%s])" % ",".join(_hs(a) for a in args)
        r = _run([self.ghc, "-e", expr, "-inative-hs/ghcd",
                  str(GHCD / "GHC" / "Driver" / "Daemon.hs")])
        self.assertEqual(r.returncode, 0, r.stderr.decode("utf-8", "replace"))
        return r.stdout.decode().strip()

    def test_module_strict_clean(self):
        r = _run([self.ghc, "-fno-code", *STRICT_FLAGS, "-inative-hs/ghcd",
                  "-outputdir", str(self.tmp / "o"),
                  str(GHCD / "GHC" / "Driver" / "Daemon.hs")])
        self.assertEqual(r.returncode, 0, r.stderr.decode("utf-8", "replace"))

    def test_regression_nul_truncation(self):
        self.assertTrue(self._classify(["--mcp", "--seed", "a.ws\0evil"]).startswith("Left"))

    def test_positive_paths(self):
        self.assertEqual(self._classify(["--mcp", "--seed", "my dir/a.ws"]),
                         'Right (DaemonMcp ["my dir/a.ws"])')
        self.assertTrue(self._classify(["--mcp", "--seed", "x" * 4096]).startswith("Right"))
        self.assertTrue(self._classify(["--mcp", "--seed", "café.ws"]).startswith("Right"))
        self.assertEqual(self._classify(["--mcp", "--seed", "./--x"]),
                         'Right (DaemonMcp ["./--x"])')

    def test_negative_refusals(self):
        for bad in ("a\0b", "a\nb", "a\x7fb", "\x1b[0m", "x" * 4097):
            self.assertTrue(self._classify(["--mcp", "--seed", bad]).startswith("Left"),
                            repr(bad[:20]))
        self.assertTrue(self._classify(["--mcp", "--seed", "ok.ws", "--seed", "b\0"])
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
        r = _run([str(exe), "--mcp", "--seed", "a\nb"], timeout=60)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn(b"usage: ghcd", r.stderr + r.stdout)
        self.assertEqual(_run([str(exe), "--version"], timeout=60).returncode, 0)


if __name__ == "__main__":
    unittest.main()
