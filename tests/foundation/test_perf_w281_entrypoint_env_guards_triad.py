#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: perf Nix env guards, exact HEAD, dirty refusal.

Regression: bash -n/py_compile pass; shell ``entry_head_commit``
stamps exact HEAD and refuses dirty tracked trees; linux9 runner
refuses dirty trees. Positive (+): Nix-store-shaped temurin
JAVA_HOME and probe-clean store PYTHON resolve; clean receipt
stamps exact HEAD. Negative (-): dirty tree, broken JAVA_HOME and
jsonschema-blind PYTHON fail closed with no receipt.
"""
from __future__ import annotations
import argparse, json, os, subprocess, sys, tempfile, unittest
import unittest.mock
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))
import run_linux9_stratified_perf as runner  # noqa: E402
ENV = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="t",
           GIT_AUTHOR_EMAIL="t@t", GIT_COMMITTER_NAME="t",
           GIT_COMMITTER_EMAIL="t@t")
GAP = [{"status": runner.cmb.STATUS_GAP, "canonical_source_sha256": "a" * 64,
        "seeded_canary_passed": False, "benchmark": "b", "tier": "tier1",
        "variant": "stock", "note": "gap"}]

def git(cwd, *a):
    return subprocess.run(["git", "-c", "init.defaultBranch=main", *a],
        cwd=cwd, env=ENV, capture_output=True, text=True,
        check=True, timeout=60).stdout.strip()

def make_repo(root):
    root.mkdir(parents=True); git(root, "init", "-q")
    (root / "f.txt").write_text("x\n"); git(root, "add", "-A")
    git(root, "commit", "-qm", "init"); return root

def fake_jdk(parent, name, banner):
    jdk = parent / name; (jdk / "bin").mkdir(parents=True)
    j = jdk / "bin" / "java"
    j.write_text("#!/bin/sh\n[ \"$1\" = \"-version\" ] && echo "
                 f"'{banner}' >&2\nexit 0\n"); j.chmod(0o755); return jdk

def bash(repo, env, snippet):
    return subprocess.run(["bash", "-c",
        f'source "{SCRIPTS}/_entrypoint_common.sh"; {snippet}'],
        cwd=repo, env=env, capture_output=True, text=True, timeout=60)

def gap_args(**kw):
    b = dict(ghc="ghc", timeout=5, libdir=None, compiler_resolved=None,
             jar_compiler_resolved=None, harness_dir="h", tiers="tier1",
             variants="stock", variant=None, seed=7, iterations=1,
             warmup=0, require_quiet_host=False, max_load_per_core=1.0,
             host="x86_64-linux-9", quiet_host={"quiet": True})
    return argparse.Namespace(**{**b, **kw})

class RegressionTests(unittest.TestCase):
    def test_syntax(self):
        for s in ("_entrypoint_common.sh", "perf-wave.sh"):
            p = subprocess.run(["bash", "-n", str(SCRIPTS / s)],
                               capture_output=True, text=True)
            self.assertEqual(p.returncode, 0, s)
        p = subprocess.run([sys.executable, "-m", "py_compile",
            str(SCRIPTS / "run_linux9_stratified_perf.py")],
            capture_output=True, text=True)
        self.assertEqual(p.returncode, 0, p.stderr)

    def test_exact_head_and_dirty_refusal(self):
        with tempfile.TemporaryDirectory() as t:
            repo = make_repo(Path(t) / "r"); head = git(repo, "rev-parse", "HEAD")
            p = bash(repo, ENV, "entry_head_commit")
            self.assertEqual((p.returncode, p.stdout.strip()), (0, head), p.stderr)
            (repo / "f.txt").write_text("dirty\n")
            p = bash(repo, ENV, f'entry_check_git_rev "{head}" 0 0')
            self.assertNotEqual(p.returncode, 0); self.assertIn("dirty", p.stderr)
            self.assertEqual(runner.git_dirty_paths(repo), ["f.txt"])
            out = Path(t) / "r.json"
            with self.assertRaises(ValueError):
                runner.write_receipt(GAP, gap_args(repo_root=repo, allow_dirty=False),
                                     out, runner.CANONICAL_PLATFORM)
            self.assertFalse(out.exists())

class PositiveTests(unittest.TestCase):
    def test_clean_receipt_stamps_exact_head(self):
        with tempfile.TemporaryDirectory() as t:
            repo = make_repo(Path(t) / "r"); out = Path(t) / "r.json"
            r = runner.write_receipt(GAP, gap_args(repo_root=repo), out,
                                     runner.CANONICAL_PLATFORM)
            self.assertEqual(r["commit"], git(repo, "rev-parse", "HEAD"))
            self.assertFalse(r["dirty"])
            self.assertEqual(json.loads(out.read_text())["commit"], r["commit"])

    def test_nix_store_java_and_python(self):
        with tempfile.TemporaryDirectory() as t:
            store = Path(t) / "store"
            jdk = fake_jdk(store, "x-temurin-bin-25.0.3", "Temurin-25.0.3+9")
            env = dict(ENV, JAVA_HOME=str(jdk), ENTRYPOINT_NIX_STORE=str(store))
            env.pop("PYTHON", None); repo = make_repo(Path(t) / "r")
            p = bash(repo, env, "entry_resolve_jdk temurin")
            self.assertEqual((p.returncode, p.stdout.strip()), (0, str(jdk)), p.stderr)
            self.assertEqual(runner.resolve_java(None, {"JAVA_HOME": str(jdk)}),
                             str(jdk / "bin" / "java"))
            self.assertEqual(runner.resolve_java("/explicit/java", {}), "/explicit/java")
            py = store / "z-python3.13-3.13.0" / "bin" / "python3"
            py.parent.mkdir(parents=True); py.write_text("#!/bin/sh\nexit 0\n")
            py.chmod(0o755)
            p = bash(repo, dict(env, PYTHON=str(py)), "entry_resolve_python")
            self.assertEqual((p.returncode, p.stdout.strip()), (0, str(py)), p.stderr)

class NegativeTests(unittest.TestCase):
    def test_broken_java_home_and_blind_python(self):
        with tempfile.TemporaryDirectory() as t:
            repo = make_repo(Path(t) / "r"); broken = str(Path(t) / "nope")
            with self.assertRaises(ValueError):
                runner.resolve_java(None, {"JAVA_HOME": broken})
            env = dict(ENV, JAVA_HOME=broken, ENTRYPOINT_NIX_STORE=str(Path(t) / "s"))
            p = bash(repo, env, "entry_resolve_jdk temurin")
            self.assertNotEqual(p.returncode, 0); self.assertIn("JAVA_HOME", p.stderr)
            blind = Path(t) / "python3"; blind.write_text("#!/bin/sh\nexit 1\n")
            blind.chmod(0o755)
            p = bash(repo, dict(env, PYTHON=str(blind)), "entry_resolve_python")
            self.assertNotEqual(p.returncode, 0); self.assertIn("jsonschema", p.stderr)

    def test_main_refuses_dirty(self):
        with tempfile.TemporaryDirectory() as t:
            repo = make_repo(Path(t) / "r")
            (repo / "f.txt").write_text("dirty\n")
            with unittest.mock.patch.object(runner, "REPO_ROOT", repo):
                rc = runner.main(["--dry-run", "--platform", "x86_64-linux",
                                  "--suite", str(repo)])
            self.assertEqual(rc, 2)

if __name__ == "__main__":
    unittest.main()
