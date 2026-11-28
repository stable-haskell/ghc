#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: installed-prefix (no-``.git``) testsuite runs.

The installed CLI (``<prefix>/libexec/ghc-jvm/ghc_jvm.py``) used to crash
at import time outside a git checkout: ``build_root_guard.other_worktrees``
raises ``SystemExit`` (``git worktree list failed: not a git repository``),
which the old ``except Exception`` guard in ``scripts/ghc_jvm.py`` failed
to catch. This triad pins the repair and the end-to-end harness wiring
against an installed ``PREFIX`` carrying no ``.git`` entry:

* regression: the exact failing-first reproducer -- a staged installed
  prefix (with ``build_root_guard.py`` present, no ``.git`` anywhere)
  imports cleanly with ``_CHECKOUT_BUILD_ROOT`` None instead of dying
  with ``SystemExit``; the installed executable-op discovery still
  resolves the prefix;
* positive (+): valid boundary corpus -- the compiler adapter binds a
  real no-``.git`` prefix, the target wrapper resolves its recorded JDK,
  and the run entry plans plus materializes the pinned harness for
  ``--way normal``/``--way opt`` crossed with ``--target temurin-jar``/
  ``--target graal-jar`` (jar-wrapper route, per-way default flag, both
  wrapper channels, retained run-request);
* negative (-): corrupt, adversarial, and misrouted setups fail closed --
  a foreign-worktree ``BUILD_ROOT`` inside a real checkout still raises
  ``SystemExit`` (worktree isolation is never weakened), a non-checkout
  never consults the guard at all, and script-magic compilers, missing
  frontends, non-25 JDK records, native variants under the JAR wrapper,
  and out-of-range threads all refuse deterministically with zero exec.
"""

from __future__ import annotations

import ast
import hashlib
import io
import itertools
import json
import os
import shutil
import subprocess
import sys
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_jvm
import build_root_guard
import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_run as runentry
import ghc_testsuite_target_wrapper as wrapper

_TEMURIN_RELEASE = (
    'JAVA_VERSION="25.0.2"\n'
    'IMPLEMENTOR="Eclipse Adoptium"\n'
    'IMPLEMENTOR_VERSION="Temurin-25.0.2+10"\n'
)
_GRAAL_RELEASE = (
    'JAVA_VERSION="25.0.1"\n'
    'IMPLEMENTOR="Oracle Corporation"\n'
    'IMPLEMENTOR_VERSION="Oracle GraalVM 25+37.1"\n'
)

_JAR_CASES = (
    ("normal", "temurin-jar", _TEMURIN_RELEASE, "temurin"),
    ("opt", "temurin-jar", _TEMURIN_RELEASE, "temurin"),
    ("normal", "graal-jar", _GRAAL_RELEASE, "graal"),
    ("opt", "graal-jar", _GRAAL_RELEASE, "graal"),
)
_DEFAULT_FLAG = {"normal": "-O0", "opt": "-O1"}


_SCRATCH_COUNTER = itertools.count()


def _scratch_parent() -> Path:
    """A private canonical scratch dir (``/tmp`` is a symlink on macOS).

    Deterministic pid/counter names stay inside the run entry's
    ``--work-root`` shell/format character class (no ``mkdtemp``
    underscore surprises).
    """
    base = Path("/private/tmp")
    while True:
        parent = base / ("prefix-triad-%d-%d" % (os.getpid(), next(_SCRATCH_COUNTER)))
        try:
            parent.mkdir(mode=0o700)
        except FileExistsError:
            continue
        return parent.resolve(strict=True)


def _write_fake_prefix(base: Path, release: str) -> dict[str, Path]:
    """Materialize a real no-``.git`` installed prefix with bound bytes."""
    prefix = base / "prefix"
    assert not (prefix / ".git").exists()
    compiler = prefix / "bin" / adapter.COMPILER_NAME
    compiler.parent.mkdir(parents=True)
    compiler.write_bytes(b"\xcf\xfa\xed\xfe" + b"fake-native-compiler")
    compiler.chmod(0o755)
    frontend = prefix / "libexec" / "ghc-jvm" / "frontend" / "bin" / "ghc-jvm-frontend"
    frontend.parent.mkdir(parents=True, exist_ok=True)
    frontend_bytes = b"fake-frontend-bytes"
    frontend.write_bytes(frontend_bytes)
    index = prefix / "share" / "ghc-jvm" / "bootlib.index.json"
    index.parent.mkdir(parents=True, exist_ok=True)
    index.write_bytes(json.dumps({
        "schema": 1,
        "profile": {"ghc_version": "9.14", "jstg_abi": "jstg-2.2-draft",
                    "ghc_src": str(adapter.PINNED_SOURCE),
                    "frontend_sha256": hashlib.sha256(frontend_bytes).hexdigest()},
        "docs": [{"path": "docs/Prelude.jstg.json", "sha256": "a" * 64}],
    }).encode())
    jdk = base / "jdk25"
    (jdk / "bin").mkdir(parents=True)
    java = jdk / "bin" / "java"
    java.write_bytes(b"#!/bin/sh\nexit 0\n")
    java.chmod(0o755)
    (jdk / "release").write_text(release)
    record = prefix / "libexec" / "ghc-jvm" / "jdk-home.txt"
    record.write_text(str(jdk) + "\n")
    return {"prefix": prefix, "compiler": compiler, "frontend": frontend,
            "index": index, "jdk": jdk, "java": java}


def _pinned_harness_available() -> bool:
    """True when the exact pinned interpreter and discovery dirs exist."""
    try:
        same = Path(sys.executable).resolve(strict=True) == runentry.PINNED_PYTHON.resolve(strict=True)
        hashed = hashlib.sha256(runentry.PINNED_PYTHON.read_bytes()).hexdigest() == runentry.PYTHON_SHA256
        dirs = all((adapter.PINNED_SOURCE / "testsuite" / "tests" / name / "all.T").is_file()
                   for name in runentry.DIRECTORIES)
        return bool(sys.platform == "darwin" and same and hashed and dirs)
    except OSError:
        return False


def _stage_installed_copy(stage: Path) -> Path:
    """Copy the live driver plus its importable siblings into prefix layout."""
    lib = stage / "libexec" / "ghc-jvm"
    lib.mkdir(parents=True)
    for name in ("ghc_jvm.py", "build_root_guard.py", "procgroup.py"):
        shutil.copy2(SCRIPTS / name, lib / name)
    return lib


class InstalledPrefixRegressionTest(unittest.TestCase):
    """Regression: the exact non-git prefix crash reproducer."""

    def test_regression_nongit_prefix_import_never_raises(self):
        # Failing-first reproducer for the live darwin crash: an installed
        # copy (guard module present, no `.git` anywhere) must import
        # cleanly with no checkout build root instead of dying with the
        # guard's SystemExit (`git worktree list failed: not a git
        # repository`), which `except Exception` could never catch.
        parent = _scratch_parent()
        self.addCleanup(shutil.rmtree, parent, True)
        stage = parent / "stage"
        stage.mkdir(mode=0o700)
        lib = _stage_installed_copy(stage)
        probe = (
            "import sys; sys.path.insert(0, %r); "
            "import ghc_jvm; "
            "print('checkout-root:', ghc_jvm._CHECKOUT_BUILD_ROOT); "
            "print('frontend:', ghc_jvm.FRONTEND); "
            "print('compiler-jar:', ghc_jvm.COMPILER_JAR); "
            "print('rts-jar:', ghc_jvm.RTS_JAR); "
            "print('home:', ghc_jvm.install_home())" % str(lib)
        )
        proc = subprocess.run(
            [sys.executable, "-c", probe], cwd=stage, capture_output=True,
            text=True, timeout=120, env={"PATH": "/usr/bin:/bin"},
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("checkout-root: None", proc.stdout)
        self.assertIn("frontend: None", proc.stdout)
        self.assertIn("compiler-jar: None", proc.stdout)
        self.assertIn("rts-jar: None", proc.stdout)
        # The executable op still discovers its own install tree from the
        # prefix layout, independent of any checkout build root.
        self.assertIn("home: %s" % stage, proc.stdout)

    def test_regression_prefix_guard_module_present_but_unused(self):
        # The bug report names this exact shape: `build_root_guard.py`
        # ships beside the installed driver. Presence alone must never
        # trigger the checkout refusal outside a checkout.
        parent = _scratch_parent()
        self.addCleanup(shutil.rmtree, parent, True)
        lib = _stage_installed_copy(parent / "stage")
        self.assertTrue((lib / "build_root_guard.py").is_file())
        self.assertFalse((lib / ".git").exists())
        self.assertFalse((lib.parent / ".git").exists())


class InstalledPrefixPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary corpus over a real no-`.git` prefix."""

    def test_positive_all_ways_and_jar_targets_bind(self):
        # Every supported way/target pair binds a genuine on-disk prefix
        # carrying no `.git` entry: the adapter records the install, the
        # query surface stays parseable, the wrapper resolves the
        # recorded JDK, and the run entry selects the exact per-way flag
        # with the jar-wrapper route on both driver channels.
        for way, variant, release, jdk_variant in _JAR_CASES:
            with self.subTest(way=way, variant=variant):
                parent = _scratch_parent()
                self.addCleanup(shutil.rmtree, parent, True)
                paths = _write_fake_prefix(parent, release)
                self.assertFalse((paths["prefix"] / ".git").exists())
                env = {adapter.COMPILER_ENV: str(paths["compiler"]),
                       adapter.VARIANT_ENV: variant}
                target = adapter.load_target(env)
                self.assertIsInstance(target, adapter.InstalledTarget)
                self.assertEqual(target.harness_variant, variant)
                self.assertEqual(target.backend, "jar")
                self.assertEqual(target.jdk_variant, jdk_variant)
                fields = dict(ast.literal_eval(adapter.query("--info", target)))
                self.assertEqual(fields["Harness variant"], variant)
                self.assertEqual(adapter.query("--numeric-version", target), "9.14\n")
                self.assertEqual(wrapper.resolve_java(env), paths["java"])
                wrapper.check_variant_route({wrapper.VARIANT_ENV: variant})
                self.assertEqual(adapter.parse_way(way), way)
                self.assertTrue(adapter.needs_target_wrapper_for_variant(variant))
                self.assertEqual(runentry.validate_threads(1), 1)
                parsed = runentry.parser().parse_args(
                    ["--work-root", "/w", "--way", way, "--target", variant])
                self.assertEqual((parsed.way, parsed.target), (way, variant))
                fragment = runentry.wrapper_channel_argv(True, paths["java"], paths["index"])
                self.assertEqual(fragment[0], "--target-wrapper")
                self.assertTrue(any(part.startswith("target_wrapper=") for part in fragment))

    def test_positive_own_checkout_boundary(self):
        # Boundary: inside the real checkout the helper reports a
        # checkout and resolves a build root beneath it; with no `.git`
        # marker it reports an installed copy instead. Both are valid.
        with mock.patch.dict(os.environ):
            os.environ.pop("BUILD_ROOT", None)
            self.assertTrue(ghc_jvm._inside_git_checkout())
            root = ghc_jvm._checkout_build_root_or_none()
        self.assertIsNotNone(root)
        assert root is not None
        self.assertTrue(root == ROOT or ROOT in root.parents)
        with mock.patch.object(ghc_jvm, "ROOT", Path("/private/tmp/definitely-not-a-checkout")):
            self.assertFalse(ghc_jvm._inside_git_checkout())
            with mock.patch.object(
                    build_root_guard, "resolve_build_root",
                    side_effect=AssertionError("guard must stay unused outside a checkout")):
                self.assertIsNone(ghc_jvm._checkout_build_root_or_none())

    @unittest.skipUnless(_pinned_harness_available(), "needs the pinned interpreter and upstream checkout")
    def test_positive_run_entry_plans_and_materializes_all_jar_lanes(self):
        # End-to-end corpus: the maintained run entry plans and
        # materializes the pinned harness against a no-`.git` prefix for
        # every way/target lane, stopping exactly at the exec boundary.
        for way, variant, release, _ in _JAR_CASES:
            with self.subTest(way=way, variant=variant):
                parent = _scratch_parent()
                self.addCleanup(shutil.rmtree, parent, True)
                paths = _write_fake_prefix(parent, release)
                for name in ("compiler.sb", "runtime.sb"):
                    (parent / name).write_text("test-profile-bytes\n")
                work = parent / "work"
                work.mkdir(mode=0o700)
                args = runentry.parser().parse_args(
                    ["--work-root", str(work), "--directory", "primops/should_run",
                     "--only", "cgrun003", "--way", way, "--target", variant,
                     "--threads", "1"])
                env = {runentry.LEASE_SELECTOR: "1",
                       adapter.COMPILER_ENV: str(paths["compiler"]),
                       adapter.PROFILE_ENV: str(parent / "compiler.sb"),
                       wrapper.PROFILE_ENV: str(parent / "runtime.sb"),
                       adapter.VARIANT_ENV: variant}
                plan = runentry.plan_run(args, env)
                self.assertEqual((plan.way, plan.target), (way, variant))
                self.assertEqual(plan.wrapper_route, "jar-wrapper")
                self.assertEqual(plan.default_flag, _DEFAULT_FLAG[way])
                self.assertIn("--way", plan.argv)
                self.assertIn(way, plan.argv)
                self.assertIn("--target-wrapper", plan.argv)
                self.assertTrue(any(item.startswith("target_wrapper=") for item in plan.argv))
                runentry.materialize(plan)
                request = work / "run-request.json"
                self.assertTrue(request.is_file())
                payload = json.loads(request.read_text())
                self.assertEqual((payload["way"], payload["target"]), (way, variant))
                self.assertTrue((plan.discovery / "cases").is_symlink())


class InstalledPrefixNegativeTest(unittest.TestCase):
    """Negative (-): adversarial setups fail closed with zero exec."""

    def test_negative_foreign_worktree_build_root_still_refuses(self):
        # Worktree isolation is never weakened: inside a real checkout a
        # BUILD_ROOT escaping into a foreign worktree still raises
        # SystemExit (refuses), exactly as before this repair.
        parent = _scratch_parent()
        self.addCleanup(shutil.rmtree, parent, True)
        checkout, other = parent / "checkout", parent / "other"
        checkout.mkdir(mode=0o700)
        (checkout / ".git").mkdir()
        other.mkdir(mode=0o700)
        foreign = other.resolve(strict=True)
        with mock.patch.object(ghc_jvm, "ROOT", checkout.resolve(strict=True)), \
                mock.patch.object(build_root_guard, "other_worktrees", return_value=[foreign]), \
                mock.patch.dict(os.environ, {"BUILD_ROOT": str(foreign)}):
            self.assertTrue(ghc_jvm._inside_git_checkout())
            with self.assertRaises(SystemExit) as ctx:
                ghc_jvm._checkout_build_root_or_none()
        self.assertIn("REFUSE", str(ctx.exception))
        # The shipped module wires the same propagation structurally: its
        # import-time handler names SystemExit and re-raises bare, so no
        # future `except` widening can swallow a checkout refusal.
        tree = ast.parse((SCRIPTS / "ghc_jvm.py").read_text())
        reraises = any(
            isinstance(handler.type, ast.Name) and handler.type.id == "SystemExit"
            and any(isinstance(item, ast.Raise) and item.exc is None
                    for item in ast.walk(handler))
            for node in ast.walk(tree) if isinstance(node, ast.Try)
            for handler in node.handlers)
        self.assertTrue(reraises)

    def test_negative_nongit_prefix_never_consults_guard(self):
        # Outside a checkout the guard is not invoked at all: even a
        # guard that always refuses is never called, so no SystemExit
        # can escape the installed import.
        parent = _scratch_parent()
        self.addCleanup(shutil.rmtree, parent, True)
        bare = parent / "bare"
        bare.mkdir(mode=0o700)
        with mock.patch.object(ghc_jvm, "ROOT", bare), \
                mock.patch.object(build_root_guard, "resolve_build_root",
                                  side_effect=AssertionError("must not run outside a checkout")) as probed:
            self.assertFalse(ghc_jvm._inside_git_checkout())
            self.assertIsNone(ghc_jvm._checkout_build_root_or_none())
        probed.assert_not_called()

    def test_negative_corrupt_prefix_and_misroutes_refuse(self):
        # Corrupt installs and misrouted harness selections refuse
        # deterministically: script-magic compilers, missing frontends,
        # non-25 JDK records, native variants under the JAR wrapper, and
        # out-of-range threads never execute anything.
        parent = _scratch_parent()
        self.addCleanup(shutil.rmtree, parent, True)
        paths = _write_fake_prefix(parent, _TEMURIN_RELEASE)
        good = {adapter.COMPILER_ENV: str(paths["compiler"]),
                adapter.VARIANT_ENV: "temurin-jar"}
        saved_compiler = paths["compiler"].read_bytes()
        try:
            paths["compiler"].write_bytes(b"#!/bin/sh\nexec fake-ghc\n")
            with self.assertRaises(adapter.AdapterError):
                adapter.load_target(dict(good))
        finally:
            paths["compiler"].write_bytes(saved_compiler)
        with mock.patch.object(Path, "is_file", return_value=False):
            with self.assertRaises(adapter.AdapterError):
                adapter.load_target(dict(good))
        bad_jdk = parent / "jdk26"
        (bad_jdk / "bin").mkdir(parents=True)
        bad_java = bad_jdk / "bin" / "java"
        bad_java.write_bytes(b"#!/bin/sh\nexit 0\n")
        bad_java.chmod(0o755)
        (bad_jdk / "release").write_text(
            'JAVA_VERSION="26"\nIMPLEMENTOR="Eclipse Adoptium"\n'
            'IMPLEMENTOR_VERSION="Temurin-26+10"\n')
        bad_record = paths["prefix"] / "libexec" / "ghc-jvm" / "jdk-home.txt"
        saved = bad_record.read_text()
        try:
            bad_record.write_text(str(bad_jdk) + "\n")
            with self.assertRaises(adapter.AdapterError):
                adapter.load_target(dict(good))
        finally:
            bad_record.write_text(saved)
        for variant in sorted(adapter.NATIVE_BACKEND_VARIANTS):
            with self.subTest(variant=variant), self.assertRaises(wrapper.Refused):
                wrapper.check_variant_route({wrapper.VARIANT_ENV: variant})
        with mock.patch.object(wrapper.os, "execve") as executed:
            with redirect_stderr(io.StringIO()):
                self.assertEqual(wrapper.main(["./prog"], {wrapper.VARIANT_ENV: "ghc-ng-ncg"}), 2)
            executed.assert_not_called()
        for raw in (0, 9, -1, "4", 4.0, True, None):
            with self.subTest(raw=raw), self.assertRaises(runentry.Refused):
                runentry.validate_threads(raw)
        with redirect_stderr(io.StringIO()):
            with self.assertRaises(SystemExit):
                runentry.parser().parse_args(
                    ["--work-root", "/w", "--way", "optasm", "--target", "temurin-jar"])
            with self.assertRaises(SystemExit):
                runentry.parser().parse_args(
                    ["--work-root", "/w", "--way", "normal", "--target", "bogus-variant"])


if __name__ == "__main__":
    unittest.main()
