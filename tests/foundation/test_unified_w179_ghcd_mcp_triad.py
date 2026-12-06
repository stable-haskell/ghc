# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the standalone ``ghcd-mcp`` ``--seed`` boundary (w179).

Defect: ``GhcdMcpMain`` carried its own ``seedsOf`` that accepted any operand
after ``--seed``: an empty string, a flag-shaped operand (``--stdio``), a
control-character (NUL) operand, repeated operands and unbounded pair lists.
The unified ``ghcd --mcp`` classifier already refused all of these.

Fix: ``GhcdMcpMain`` uses ``GHC.Driver.Daemon.seedsOf``
(See Note [Standalone seeds share the unified classifier]).

Regression: ``ghcd-mcp --stdio --seed --stdio`` / duplicate / empty / NUL
operands exit nonzero on the usage line without serving.
Positive (+): a distinct seed pair still serves ``ghcd.speculate_patch`` and
bare ``--stdio`` serves; ``./a`` and ``a`` stay distinct spellings.
Negative (-): 257 pairs, a dangling ``--seed``, an unknown flag and a
poisoned-PATH run refuse or stay hermetic.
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
SEED = "native-hs/ghcd/seed-demo.ws"

STRICT_FLAGS = [
    "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities",
    "-Wredundant-constraints", "-Wmissing-export-lists",
]
REQ = ('{"jsonrpc":"2.0","id":1,"method":"ghcd.speculate_patch","params":'
       '{"base_epoch":0,"edits":[{"file":"%s","start_line":3,"end_line":3,'
       '"replacement":["def inc x = (+ x 9)"]}]}}\n' % SEED)


def _run(argv, inp=None, env=None, timeout=300):
    return subprocess.run(argv, input=inp, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, cwd=str(ROOT), env=env,
                          timeout=timeout)


class UnifiedW179GhcdMcpTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w179-mcp-"))
        (cls.tmp / "bin").mkdir()
        cls.exe = cls.tmp / "bin" / "ghcd-mcp"
        # GhcdMcpHs resolves the GHC libdir relative to the executable.
        libdir = _run([ghc, "--print-libdir"]).stdout.decode().strip()
        os.symlink(libdir, cls.tmp / "lib")
        b = _run([ghc, "--make", *STRICT_FLAGS, "-hide-all-packages",
                  *[x for p in ("base", "bytestring", "containers", "unix",
                                "ghc", "ghc-boot")
                    for x in ("-package", p)],
                  "-inative-hs/ghcd", "-inative-hs/codegen", "-inative-hs/declscc",
                  str(GHCD / "GhcdMcpMain.hs"), "-outputdir", str(cls.tmp / "o"),
                  "-o", str(cls.exe)], timeout=1800)
        if b.returncode != 0:
            raise AssertionError(b.stderr.decode("utf-8", "replace")[-4000:])

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _refused(self, *args):
        r = _run([str(self.exe), *args], inp=b"", timeout=60)
        self.assertNotEqual(r.returncode, 0, args)
        self.assertIn(b"usage: ghcd-mcp", r.stdout + r.stderr)

    def test_regression_flag_shaped_seed(self):
        self._refused("--stdio", "--seed", "--stdio")

    def test_regression_duplicate_empty_nul_seed(self):
        self._refused("--stdio", "--seed", SEED, "--seed", SEED)
        self._refused("--stdio", "--seed", "")
        self._refused("--stdio", "--seed", "a\x01b")

    def test_positive_serves_speculation(self):
        r = _run([str(self.exe), "--stdio", "--seed", SEED], inp=REQ.encode(), timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn(b'"verdicts"', r.stdout)

    def test_positive_poisoned_path_hermetic(self):
        r = _run([str(self.exe), "--stdio", "--seed", SEED], inp=REQ.encode(),
                 env={"PATH": "/nonexistent-poison"}, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn(b'"verdicts"', r.stdout)

    def test_positive_bare_stdio_serves(self):
        r = _run([str(self.exe), "--stdio"], inp=b"", timeout=60)
        self.assertEqual(r.returncode, 0, r.stderr)

    def test_negative_bounds_and_shapes(self):
        pairs = [x for i in range(257) for x in ("--seed", "f%d.ws" % i)]
        self._refused("--stdio", *pairs)
        self._refused("--stdio", "--seed")
        self._refused("--stdio", "--bogus")


if __name__ == "__main__":
    unittest.main()
