# SPDX-License-Identifier: Apache-2.0
"""Focused regression: the installed compiler writes no __pycache__.

The install tree is fingerprinted before/after acceptance; 9 cache files
broke the strict guard (3 driver imports + 6 validator imports). Coverage:
the real wrapper (with a stub shared module) writes nothing on the
delegating path, and ghc_jvm.validate_docs runs the validator with -B so
a stub jstg2 package importing a sibling leaves no cache. Sensitivity
controls prove the environment WOULD cache without the fix. No JVM, no
network; the pinned python runs repo scripts only.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402


def caches_under(tree: Path) -> list[str]:
    return sorted(str(p.relative_to(tree)) for p in tree.rglob("__pycache__"))


def bare_env(home: Path) -> dict[str, str]:
    """Child env WITHOUT any bytecode suppression of our own.

    PYTHONDONTWRITEBYTECODE is scrubbed (the test runner may set it) and
    no -B is passed: cache absence below is caused by the product fix.
    """
    env = {k: v for k, v in os.environ.items() if k != "PYTHONDONTWRITEBYTECODE"}
    env.update({"HOME": str(home), "TMPDIR": str(home),
                "PATH": "/usr/bin:/bin", "LC_ALL": "C"})
    return env


class WrapperWritesNothing(unittest.TestCase):
    def test_delegating_run_leaves_no_cache(self) -> None:
        tree = Path(tempfile.mkdtemp(prefix="nopcache-wrap-"))
        self.addCleanup(shutil.rmtree, tree, True)
        lib = tree / "libexec" / "ghc-jvm"
        lib.mkdir(parents=True)
        shutil.copy(ROOT / "scripts" / "jvm_unknown_java25_ghc.py", tree / "driver")
        # Stub shared module: importing + calling it must not cache either.
        (lib / "ghc_jvm.py").write_text(
            "def executable_command(rest):\n"
            "    print('stub-shared-ok')\n"
            "    return 0\n",
            encoding="utf-8")
        env = bare_env(tree)
        env["GHC_JVM_HOME"] = str(tree)
        proc = subprocess.run(
            [sys.executable, str(tree / "driver"), "Main.hs"],
            capture_output=True, text=True, timeout=120, cwd=tree, env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("stub-shared-ok", proc.stdout)
        self.assertEqual(caches_under(tree), [])

    def test_control_plain_import_caches_here(self) -> None:
        tree = Path(tempfile.mkdtemp(prefix="nopcache-ctl-"))
        self.addCleanup(shutil.rmtree, tree, True)
        (tree / "stubmod.py").write_text("X = 1\n", encoding="utf-8")
        proc = subprocess.run(
            [sys.executable, "-c", "import stubmod"],
            capture_output=True, text=True, timeout=120, cwd=tree,
            env=bare_env(tree))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(caches_under(tree), ["__pycache__"])


class ValidatorWritesNothing(unittest.TestCase):
    def setUp(self) -> None:
        self.tree = Path(tempfile.mkdtemp(prefix="nopcache-val-"))
        self.addCleanup(shutil.rmtree, self.tree, True)
        vhome = self.tree / "vhome"
        (vhome / "jstg2").mkdir(parents=True)
        (vhome / "jstg2" / "__init__.py").write_text("", encoding="utf-8")
        # Sibling import: without -B this package MUST cache (sensitivity).
        (vhome / "jstg2" / "sibling.py").write_text("Y = 2\n", encoding="utf-8")
        (vhome / "jstg2" / "__main__.py").write_text(
            "import sys\n"
            "sys.path.insert(0, __import__('os').path.dirname(__file__))\n"
            "import sibling\n"
            "assert sibling.Y == 2\n",
            encoding="utf-8")
        (self.tree / "validator-pythonpath.txt").write_text("", encoding="utf-8")
        self.tools = {
            "bootlib_index": self.tree / "share" / "bootlib.index.json",
            "validator_home": vhome,
            "validator_pythonpath": self.tree / "validator-pythonpath.txt",
            "frontend": self.tree / "frontend",
        }
        self.lib = self.tree / "lib.json"
        self.lib.write_text("{}", encoding="utf-8")
        self.user = self.tree / "user.json"
        self.user.write_text("{}", encoding="utf-8")

    def test_validate_docs_leaves_no_cache(self) -> None:
        rc = ghc_jvm.validate_docs(
            self.tools, [str(self.lib)], [str(self.user)], 120.0,
            lambda p: None, lambda p: None)
        self.assertEqual(rc, 0)
        self.assertEqual(caches_under(self.tree), [])

    def test_control_module_run_caches_here(self) -> None:
        proc = subprocess.run(
            [sys.executable, "-m", "jstg2", "x.json"],
            capture_output=True, text=True, timeout=120,
            cwd=self.tree / "vhome", env=bare_env(self.tree))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("vhome/jstg2/__pycache__", caches_under(self.tree))


if __name__ == "__main__":
    unittest.main()
