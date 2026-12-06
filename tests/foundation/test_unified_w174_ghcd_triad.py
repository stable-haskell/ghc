# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``--seed`` operand validation in the daemon classifier (w174).

Defect: ``seedsOf`` in ``GHC.Driver.Daemon`` accepted any token after
``--seed``, so ``--mcp --seed --dap`` classified as
``DaemonMcp ["--dap"]``: a dangling ``--seed`` silently swallowed the
next flag as a file name and the MCP surface started anyway. Both
``ghcd`` and the unified ``ghc`` dispatch share the classifier, so both
were affected. Fix: an operand must be non-empty and must not start with
``--`` (See Note [Seed operands are file names]).

Second defect: commit 8c219fdf0 added ``PAs`` (as-patterns) to
``SurfaceSyntax.Pat``; ``GhcdMcpHs.clauseParams`` / ``isVarWildPat`` were
then non-exhaustive and the whole ``ghcd`` closure failed ``-Werror``
(``test_regression_pas_exhaustive``: GhcdMcpHs compiles strict-clean;
as-patterns get a fresh ``patN`` name and are not plain var/wild).

Regression: ``classifyDaemonArgs ["--mcp","--seed","--dap"]`` is ``Left``.
Positive (+): ordinary, relative, ``./--x`` and multiple seeds still
classify; every other mode is unchanged.
Negative (-): empty operand, flag-shaped operand, dangling ``--seed``,
combined modes and the built ``ghcd`` binary refuse fail-closed.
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


class UnifiedW174GhcdTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w174-ghcd-"))

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _classify(self, args):
        expr = "print (classifyDaemonArgs %s)" % (
            "[" + ",".join('"%s"' % a for a in args) + "]")
        r = _run([self.ghc, "-e", expr, "-inative-hs/ghcd",
                  str(GHCD / "GHC" / "Driver" / "Daemon.hs")])
        self.assertEqual(r.returncode, 0, r.stderr.decode("utf-8", "replace"))
        return r.stdout.decode().strip()

    def test_module_strict_clean(self):
        r = _run([self.ghc, "-fno-code", *STRICT_FLAGS, "-inative-hs/ghcd",
                  "-outputdir", str(self.tmp / "o"),
                  str(GHCD / "GHC" / "Driver" / "Daemon.hs")])
        self.assertEqual(r.returncode, 0, r.stderr.decode("utf-8", "replace"))

    def test_regression_pas_exhaustive(self):
        r = _run([self.ghc, "-fno-code", *STRICT_FLAGS, "-inative-hs/ghcd",
                  "-inative-hs/codegen", "-inative-hs/declscc",
                  "-package", "ghc", "-package", "ghc-boot",
                  "-outputdir", str(self.tmp / "op"),
                  str(GHCD / "GhcdMcpHs.hs")])
        self.assertEqual(r.returncode, 0, r.stderr.decode("utf-8", "replace")[-3000:])

    def test_regression_swallowed_flag(self):
        self.assertTrue(self._classify(["--mcp", "--seed", "--dap"]).startswith("Left"))

    def test_positive_seeds(self):
        self.assertEqual(self._classify(["--mcp", "--seed", "a.ws", "--seed", "./--x"]),
                         'Right (DaemonMcp ["a.ws","./--x"])')
        self.assertEqual(self._classify(["--mcp"]), "Right (DaemonMcp [])")
        self.assertEqual(self._classify(["--lsp"]), "Right DaemonLsp")
        self.assertEqual(self._classify(["--health"]), "Right DaemonHealth")

    def test_negative_refusals(self):
        for args in (["--mcp", "--seed", ""], ["--mcp", "--seed"],
                     ["--mcp", "--seed", "a.ws", "--seed", "--lsp"],
                     ["--lsp", "--dap"], ["--seed", "a.ws"]):
            self.assertTrue(self._classify(args).startswith("Left"), args)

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
        r = _run([str(exe), "--mcp", "--seed", "--dap"], timeout=60)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn(b"usage: ghcd", r.stderr + r.stdout)
        self.assertEqual(_run([str(exe), "--version"], timeout=60).returncode, 0)


if __name__ == "__main__":
    unittest.main()
