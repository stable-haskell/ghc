#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: raise default sub-JVM heap to 4g.

Senior RCA escalation for ``job-1693`` (``pixel-graal-normal`` on
``darwin-4``): sub-JVMs died with ``java.lang.OutOfMemoryError: Java
heap space``, cascading into ``T13727k`` plus ``pre_cmd failed: 2``.
``ResidentSourceWorker`` in the compiler adapter already rode
``-Xmx4g``, but two sibling seams still launched with the old 1g cap:

* ``scripts/ghc_testsuite_target_wrapper.py`` built target JVM argv
  with a fixed ``-Xmx1g``;
* ``jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java``
  built every compiler/assembly child argv from
  ``BUILD_JVM_OPTS = List.of("-Xmx1g", ...)``.

Fix (this lane only): both seams default to ``-Xmx4g`` while honoring
an explicit ``GHC_JVM_RUNNER_HEAP`` override (the name already shared
by the adapter's resident worker spawn and the upstream runner, so one
setting bounds every sub-JVM). A blank/unset knob keeps the
deterministic default; a malformed explicit value refuses fail-closed
(wrapper: ``Refused`` before ``execve``; driver: ``failed`` result
before any stage spawns) instead of launching an unbounded JVM.

Triad map (INV-QUAL-007):

* regression: the pre-fix revisions (pinned below, loaded via
  ``git show`` -- never by hash of the fix) launch with ``-Xmx1g`` and
  know no heap knob; the fixed tree differs exactly there;
* positive (``+``): the wrapper defaults to ``-Xmx4g``, honors valid
  explicit ``GHC_JVM_RUNNER_HEAP`` values in generated argv, and the
  driver sources carry the ``-Xmx4g`` default, the shared knob, and the
  effective-lease wiring (plus a real ``javac`` parse when a toolchain
  is available);
* negative (``-``): malformed heap flags refuse fail-closed on both
  seams (wrapper ``Refused`` / ``main`` exit 2 with no ``execve``;
  driver grammar rejects the same shapes), and the shipped Java heap
  grammar -- extracted from the fixed source -- accepts only the plain
  ``-Xmx`` shape.

Stdlib only for the Python seam; the Java seam is verified by source
contract plus ``javac`` when present (skipped honestly otherwise).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_target_wrapper as wrapper

DRIVER = (REPO / "jvm/compiler/src/ghcjvm/compiler/driver"
          / "DriverPipeline.java")

#: The pre-fix base: both files below still launch with ``-Xmx1g`` and
#: know no heap knob (failing-first proof loads them by content).
_PRE_FIX_COMMIT = "144b146d2c2aa0fb0d41945dd875f9bb23b32561"

_JAVAC_PROBE: list[str] | None | bool = None


def _old_bytes(path: str) -> str:
    out = subprocess.run(
        ["git", "show", "%s:%s" % (_PRE_FIX_COMMIT, path)],
        capture_output=True, check=True, cwd=str(REPO))
    return out.stdout.decode("utf-8")


def _javac() -> list[str] | None:
    """A working ``javac`` argv, or ``None`` when no toolchain is present.

    Probes ``JAVA_HOME`` first, then ``PATH`` (a ``javac`` that fails
    ``-version`` is not a toolchain), and only then ``nix develop
    --offline`` -- never a nested nix evaluation inside an active Nix
    shell.
    """
    global _JAVAC_PROBE
    if _JAVAC_PROBE is not None:
        return _JAVAC_PROBE or None
    found: list[str] | None = None
    home = os.environ.get("JAVA_HOME", "").strip()
    candidates: list[list[str]] = []
    if home:
        candidates.append([str(Path(home) / "bin/javac")])
    which = shutil.which("javac")
    if which:
        candidates.append([which])
    for argv in candidates:
        try:
            probe = subprocess.run(
                [*argv, "-version"], capture_output=True, timeout=60)
        except (OSError, ValueError, subprocess.SubprocessError):
            continue
        if probe.returncode == 0:
            found = argv
            break
    if found is None and os.environ.get("IN_NIX_SHELL", "") == "":
        if shutil.which("nix") is not None:
            try:
                probe = subprocess.run(
                    ["nix", "develop", "--offline", "--command",
                     "javac", "-version"],
                    capture_output=True, timeout=300, cwd=str(REPO))
            except (OSError, ValueError, subprocess.SubprocessError):
                probe = None
            if probe is not None and probe.returncode == 0:
                found = ["nix", "develop", "--offline", "--command", "javac"]
    _JAVAC_PROBE = found or False
    return found


def _java_heap_grammar() -> re.Pattern[str]:
    """Compile the heap grammar shipped by the fixed ``DriverPipeline``."""
    text = DRIVER.read_text(encoding="utf-8")
    match = re.search(
        r"BUILD_JVM_HEAP_RE\s*=\s*Pattern\.compile\(" r"([^)]+)\)", text)
    assert match is not None, "BUILD_JVM_HEAP_RE missing from DriverPipeline"
    literal = match.group(1).strip()
    assert literal.startswith('"') and literal.endswith('"'), \
        "heap grammar must be a plain string literal, got %r" % literal
    return re.compile(literal[1:-1] + "$")


def _write_target_jar(path: Path) -> None:
    manifest = ("Manifest-Version: 1.0\r\n"
                "Main-Class: ghcjvm.rts.JarMain\r\n"
                "Enable-Native-Access: ALL-UNNAMED\r\n"
                "\r\n").encode("utf-8")
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as jar:
        jar.writestr("META-INF/MANIFEST.MF", manifest)
        jar.writestr("ghcjvm/rts/JarMain.class", b"\xca\xfe\xba\xbe")


class HeapRegressionTest(unittest.TestCase):
    """Regression: the pre-fix seams launched with ``-Xmx1g``."""

    def test_regression_wrapper_launched_with_1g(self):
        try:
            old = _old_bytes("scripts/ghc_testsuite_target_wrapper.py")
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        self.assertIn('"-Xmx1g"', old)
        self.assertNotIn("target_heap", old)
        self.assertNotIn("TARGET_JVM_HEAP_DEFAULT", old)

    def test_regression_pipeline_leased_1g(self):
        try:
            old = _old_bytes(
                "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java")
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        self.assertIn('List.of("-Xmx1g", "-XX:ActiveProcessorCount=4")', old)
        self.assertNotIn("buildJvmHeap", old)
        self.assertNotIn("BUILD_JVM_HEAP_ENV", old)

    def test_regression_fixed_tree_differs_exactly_there(self):
        try:
            old_wrapper = _old_bytes("scripts/ghc_testsuite_target_wrapper.py")
            old_driver = _old_bytes(
                "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java")
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        new_wrapper = (SCRIPTS / "ghc_testsuite_target_wrapper.py").read_text(
            encoding="utf-8")
        new_driver = DRIVER.read_text(encoding="utf-8")
        self.assertNotIn('"-Xmx1g"', new_wrapper)
        self.assertNotEqual(old_wrapper, new_wrapper)
        self.assertIn('TARGET_JVM_HEAP_DEFAULT = "-Xmx4g"', new_wrapper)
        self.assertNotIn('List.of("-Xmx1g"', new_driver)
        self.assertNotEqual(old_driver, new_driver)
        self.assertIn('List.of("-Xmx4g", "-XX:ActiveProcessorCount=4")',
                      new_driver)


class HeapPositiveTest(unittest.TestCase):
    """Positive (+): 4g defaults and honored explicit overrides."""

    def test_positive_wrapper_heap_default(self):
        self.assertEqual(wrapper.TARGET_JVM_HEAP_DEFAULT, "-Xmx4g")
        self.assertEqual(wrapper.TARGET_JVM_HEAP_ENV, "GHC_JVM_RUNNER_HEAP")
        self.assertEqual(wrapper.target_heap({}), "-Xmx4g")
        self.assertEqual(wrapper.target_heap({"GHC_JVM_RUNNER_HEAP": ""}),
                         "-Xmx4g")
        self.assertEqual(wrapper.target_heap({"GHC_JVM_RUNNER_HEAP": "   "}),
                         "-Xmx4g")

    def test_positive_wrapper_heap_override_wins(self):
        for flag in ("-Xmx2g", "-Xmx512m", "-Xmx4096m", "-Xmx1g", "-Xmx8G"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    wrapper.target_heap({"GHC_JVM_RUNNER_HEAP": flag}), flag)
        self.assertEqual(
            wrapper.target_heap({"GHC_JVM_RUNNER_HEAP": "  -Xmx6g  "}),
            "-Xmx6g")

    def _launch_argv(self, env: dict[str, str]) -> list[str]:
        with tempfile.TemporaryDirectory(prefix="w256-xmx4g-") as tmp:
            jar = Path(tmp) / "target.jar"
            _write_target_jar(jar)
            with mock.patch.object(wrapper, "resolve_java",
                                   return_value="/fake/java"), \
                 mock.patch.object(wrapper, "runtime_profile",
                                   return_value="/fake/profile.sb"), \
                 mock.patch("os.execve") as execve:
                with self.assertRaises(RuntimeError):
                    wrapper.main([str(jar)], env)
            return execve.call_args[0][1]

    def test_positive_wrapper_argv_carries_4g_default(self):
        argv = self._launch_argv({"PATH": "/usr/bin:/bin"})
        java = argv.index("/fake/java")
        self.assertEqual(argv[java + 1:java + 3],
                         ["-Xmx4g", "-XX:ActiveProcessorCount=4"])
        self.assertEqual(argv[-2:], ["-jar", argv[-1]])

    def test_positive_wrapper_argv_carries_explicit_heap(self):
        argv = self._launch_argv({"PATH": "/usr/bin:/bin",
                                  "GHC_JVM_RUNNER_HEAP": "-Xmx2g"})
        java = argv.index("/fake/java")
        self.assertEqual(argv[java + 1:java + 3],
                         ["-Xmx2g", "-XX:ActiveProcessorCount=4"])

    def test_positive_driver_sources_carry_4g_lease(self):
        text = DRIVER.read_text(encoding="utf-8")
        self.assertIn('BUILD_JVM_OPTS =\n      List.of("-Xmx4g"'
                      ', "-XX:ActiveProcessorCount=4")', text)
        self.assertIn('BUILD_JVM_HEAP_DEFAULT = "-Xmx4g"', text)
        self.assertIn('BUILD_JVM_HEAP_ENV = "GHC_JVM_RUNNER_HEAP"', text)
        self.assertIn("static String buildJvmHeap()", text)
        self.assertIn("static List<String> buildJvmOpts()", text)
        # The early gate converts a corrupt knob to a failed result
        # before any stage spawns; both child lanes ride the lease.
        self.assertIn("buildHeap = buildJvmHeap()", text)
        self.assertIn("catch (IllegalStateException e)", text)
        self.assertIn("argv.addAll(buildJvmOpts())", text)
        self.assertNotIn("argv.addAll(BUILD_JVM_OPTS)", text)
        # The shipped grammar is the strict plain -Xmx shape.
        grammar = _java_heap_grammar()
        self.assertEqual(grammar.pattern, "-Xmx[0-9]+[kKmMgGtT]?$")
        for flag in ("-Xmx4g", "-Xmx512m", "-Xmx4096m", "-Xmx1G", "-Xmx0"):
            with self.subTest(flag=flag):
                self.assertIsNotNone(grammar.fullmatch(flag))

    def _jvm_source_root(self, relative: str) -> Path | None:
        """Find a JVM ``src`` root, read-only, without leaving this lane.

        The fleet worktree is sparse (compiler only), so a root absent
        here is resolved from the enclosing checkout (same base
        commit); nothing outside the owned paths is modified.
        """
        direct = REPO / relative
        if direct.is_dir():
            return direct
        for parent in REPO.parents:
            candidate = parent / relative
            if candidate.is_dir():
                return candidate
        return None

    def test_positive_driver_compiles_under_javac(self):
        javac = _javac()
        if javac is None:
            self.skipTest("no working javac (JAVA_HOME/PATH/nix) here")
        roots = [REPO / "jvm/compiler/src"]
        for relative in ("jvm/rts/src", "jvm/validator/src"):
            root = self._jvm_source_root(relative)
            if root is None:
                self.skipTest("JVM source root %s unavailable" % relative)
            if root not in roots:
                roots.append(root)
        # The worktree root stays first so the file under test (plus its
        # edited siblings) wins; the enclosing checkout additionally
        # supplies the subpackages absent from this sparse worktree
        # (same base commit, read-only).
        for parent in REPO.parents:
            candidate = parent / "jvm/compiler/src"
            if candidate.is_dir() and candidate not in roots:
                roots.append(candidate)
                break
        with tempfile.TemporaryDirectory(prefix="w256-xmx4g-javac-") as tmp:
            probe = subprocess.run(
                [*javac, "--release", "25", "-proc:none", "-d", tmp,
                 "-sourcepath",
                 os.pathsep.join(str(root) for root in roots),
                 str(DRIVER)],
                capture_output=True, timeout=600, cwd=str(REPO))
        self.assertEqual(
            probe.returncode, 0,
            "DriverPipeline.java fails to compile:\n%s\n%s"
            % (probe.stdout.decode("utf-8", "replace"),
               probe.stderr.decode("utf-8", "replace")))


class HeapNegativeTest(unittest.TestCase):
    """Negative (-): malformed heap flags fail closed on both seams."""

    BAD_FLAGS = ("-Xmx", "-Xmxfoo", "-Xmx4gg", "-Xmx4.5g", "-Xmx-4g",
                 "-Xmx 4g", "-Xmx4 g", "4g", "-Xms4g", "--Xmx4g",
                 "-Xmx4g -Xmx2g", "-Xmx0x10", "-XX:MaxHeap=4g")

    def test_negative_wrapper_heap_refuses_malformed(self):
        for flag in self.BAD_FLAGS:
            with self.subTest(flag=flag):
                with self.assertRaises(wrapper.Refused):
                    wrapper.target_heap({"GHC_JVM_RUNNER_HEAP": flag})

    def test_negative_wrapper_main_never_execs_on_bad_heap(self):
        with tempfile.TemporaryDirectory(prefix="w256-xmx4g-") as tmp:
            jar = Path(tmp) / "target.jar"
            _write_target_jar(jar)
            env = {"PATH": "/usr/bin:/bin",
                   "GHC_JVM_RUNNER_HEAP": "-Xmxbanana"}
            with mock.patch.object(wrapper, "resolve_java",
                                   return_value="/fake/java"), \
                 mock.patch.object(wrapper, "runtime_profile",
                                   return_value="/fake/profile.sb"), \
                 mock.patch("os.execve") as execve:
                import io
                from contextlib import redirect_stderr
                with redirect_stderr(io.StringIO()):
                    self.assertEqual(wrapper.main([str(jar)], env), 2)
                execve.assert_not_called()

    def test_negative_driver_grammar_rejects_malformed(self):
        grammar = _java_heap_grammar()
        for flag in self.BAD_FLAGS:
            with self.subTest(flag=flag):
                self.assertIsNone(
                    grammar.fullmatch(flag.strip()),
                    "driver heap grammar admits %r" % flag)

    def test_negative_driver_gate_fails_closed_not_throws(self):
        text = DRIVER.read_text(encoding="utf-8")
        gate = text[text.index("buildHeap = buildJvmHeap()"):]
        gate = gate[:gate.index("diagnostics.note(\"build-jvm-heap\"")]
        self.assertIn("return failed(request, diagnostics, e.getMessage())",
                      gate)
