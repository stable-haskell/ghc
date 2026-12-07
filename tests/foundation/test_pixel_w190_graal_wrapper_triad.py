#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: graal-jar/normal wrapper + packaged-launcher runtime (w190-05).

Live pixel symptom: ``graal-jar/normal`` regressed ~407 ``should_run``
cells (``tcrun*``/``cgrun*``/``dsrun*``/``conc*``) on ``884c2d332``
while ``temurin-jar/normal`` and ``graal-jar/opt`` passed: same wrapper,
same test binaries modulo the compile-time optimization level, different
backing JDK. Audit outcome across the three owned paths:

* ``scripts/ghc_testsuite_target_wrapper.py`` -- the launch is
  JVM-neutral: fixed ``-Xmx1g -XX:ActiveProcessorCount=4`` caps back
  both JDKs, no HotSpot-only flag is injected, and the
  ``+RTS``/``-RTS``/``--`` forwarding matches pinned
  ``rts/RtsFlags.c`` (the ``--`` separator passes through to the
  program and disables further ``+RTS`` processing -- verified against
  the pinned GHC source, not assumed). No change required.
* ``jvm/rts/src/ghcjvm/rts/Main.java`` + ``JarMain.java`` -- REAL BUG:
  neither CLI boundary guarded its ``run()`` turn, so any host
  ``Throwable`` no inner seam maps (heap exhaustion under the fixed
  test caps, linkage/initialization errors, a JIT host fault on a
  GraalVM run, the in-process SIGNAL-routing ``AssertionError``
  tripwire) escaped to the JVM default handler: coalesced fd-1 stdout
  and C stdio were lost and the process died with an unmapped status
  instead of the typed ``ghc-jvm: fault:`` + ``Abi.EXIT_FAULT``.
  Fixed by the shared ``Main.guardTopLevel`` gate wired into both
  mains (success values and the SIGNAL sentinel pass through
  unchanged).

* regression: the exact failing shape (a host ``Throwable`` escaping
  ``run()``) now maps to ``EXIT_FAULT`` with drained output and the
  typed fault line, and the wrapper emits byte-identical launches for
  GraalVM and Temurin;
* positive (+): GraalVM CE/Oracle 25 releases resolve and label
  ``graal``; ``--``/RTS forwarding matches the pinned oracle; live JVM
  legs show the guard passing values through and mapping
  StackOverflowError/OutOfMemoryError/tripwire throwables to
  ``EXIT_FAULT`` with flushed output on every available JDK 25;
* negative (-): non-25/broken Graal releases refuse; unsupported RTS
  controls and nonempty GHCRTS still fail closed on the jar lane; a
  null guard action fails closed instead of crashing the boundary.
"""
from __future__ import annotations

import io
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import ExitStack, redirect_stderr, redirect_stdout
from pathlib import Path
from types import SimpleNamespace
from unittest import mock
import zipfile

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_target_wrapper as wrapper

REAL_ZIP = zipfile.ZipFile
COMPILER = "/selected/bin/jvm-unknown-java25-ghc"
RECORD = "/selected/libexec/ghc-jvm/jdk-home.txt"
JAVA = "/recorded-jdk/bin/java"
PROFILE = "/owned/runtime.sb"
TARGET = "./T19005"
MANIFEST = ("Manifest-Version: 1.0\r\n"
            "Main-Class: ghcjvm.rts.JarMain\r\n"
            "Enable-Native-Access: ALL-UNNAMED\r\n\r\n")

TEMURIN_RELEASE = ('JAVA_VERSION="25.0.3"\n'
                   'IMPLEMENTOR="Eclipse Adoptium"\n'
                   'IMPLEMENTOR_VERSION="Temurin-25.0.3+9"\n')
GRAAL_CE_RELEASE = ('JAVA_VERSION="25.0.2"\n'
                    'IMPLEMENTOR="GraalVM Community"\n'
                    'IMPLEMENTOR_VERSION="GraalVM 25+38.1"\n')
GRAAL_ORACLE_RELEASE = ('JAVA_VERSION="25"\n'
                        'IMPLEMENTOR="Oracle Corporation"\n'
                        'IMPLEMENTOR_VERSION="Oracle GraalVM 25+38.1"\n')


def jar_bytes(manifest=MANIFEST):
    result = io.BytesIO()
    with REAL_ZIP(result, "w") as jar:
        jar.writestr("META-INF/MANIFEST.MF", manifest.encode("utf-8"))
    return result.getvalue()


class JarHarness:
    """Minimal in-memory jar-lane harness (GraalVM/Temurin release bytes)."""

    def __init__(self, release):
        self.files = {
            COMPILER: b"\xcf\xfa\xed\xfe\0native-not-executed",
            RECORD: b"/recorded-jdk\n",
            "/recorded-jdk/release": release.encode("utf-8"),
            JAVA: b"java-not-executed",
            PROFILE: b"(deny default)\n",
            wrapper.SANDBOX_EXEC: b"sandbox-not-executed",
            str(Path(TARGET)): jar_bytes(),
        }
        self.executables = {COMPILER, JAVA, wrapper.SANDBOX_EXEC}
        self.owner = wrapper.os.getuid()
        self.env = {wrapper.COMPILER_ENV: COMPILER, wrapper.PROFILE_ENV: PROFILE,
                    "HOME": "/owned", "TMPDIR": "/owned/tmp",
                    "PATH": "/test/bin", "LANG": "C.UTF-8"}
        self.stack = ExitStack()

    def open(self, path, mode="r", *args, **kwargs):
        if mode != "rb":
            raise AssertionError(f"unexpected file mode: {mode}")
        try:
            return io.BytesIO(self.files[str(path)])
        except KeyError as exc:
            raise FileNotFoundError(str(path)) from exc

    def zip(self, target, *args, **kwargs):
        return REAL_ZIP(io.BytesIO(self.files[str(Path(target))]), *args, **kwargs)

    def __enter__(self):
        self.stack.enter_context(mock.patch.object(Path, "open", lambda p, *a, **k: self.open(p, *a, **k)))
        self.stack.enter_context(mock.patch.object(Path, "resolve", lambda p, **k: p))
        self.stack.enter_context(mock.patch.object(Path, "is_file", lambda p: str(p) in self.files))
        self.stack.enter_context(mock.patch.object(Path, "stat", lambda p: SimpleNamespace(st_uid=self.owner)))
        self.stack.enter_context(mock.patch.object(wrapper.os, "access",
                                                  lambda p, mode: str(p) in self.executables))
        self.stack.enter_context(mock.patch.object(wrapper.zipfile, "ZipFile", self.zip))
        self.stack.enter_context(mock.patch.object(wrapper.sys, "platform", "darwin"))
        return self

    def __exit__(self, *args):
        return self.stack.__exit__(*args)


class ExecWitness(BaseException):
    """Successful mock exec never returns through the failure path."""


W190_GUARD_PROBE = """\
package ghcjvm.rts;

public final class W190GuardProbe {
  public static void main(String[] args) throws Exception {
    String mode = args[0];
    switch (mode) {
      case "passthrough" -> {
        int status = Main.guardTopLevel(() -> 7);
        System.out.println("STATUS=" + status);
      }
      case "throw-kind" -> {
        String kind = args[1];
        int status = Main.guardTopLevel(() -> {
          System.out.println("MARKER=before-throw");
          if ("so".equals(kind)) {
            throw new StackOverflowError("w190-probe");
          } else if ("oom".equals(kind)) {
            throw new OutOfMemoryError("w190-probe");
          } else {
            throw new AssertionError("w190-probe-tripwire");
          }
        });
        System.out.println("STATUS=" + status);
      }
      case "null-action" -> {
        int status = Main.guardTopLevel(null);
        System.out.println("STATUS=" + status);
      }
      default -> {
        System.out.println("UNKNOWN-MODE=" + mode);
        System.exit(2);
      }
    }
  }
}
"""


def _rts_classes_dir() -> Path | None:
    cand = ROOT / ".build" / "jvm" / "rts"
    if cand.is_dir() and (cand / "ghcjvm").is_dir():
        return cand
    return None


def _live_javas() -> list[str]:
    """One runnable Temurin 25 plus one runnable GraalVM 25, when present."""
    found: list[str] = []
    for pattern in ("*-graalvm-ce-25*/bin/java", "*-temurin-bin-25*/bin/java"):
        for cand in sorted(Path("/nix/store").glob(pattern)):
            if cand.is_file() and os.access(cand, os.X_OK):
                found.append(str(cand))
                break
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cand = str(Path(java_home) / "bin" / "java")
        if cand not in found and Path(cand).is_file() and os.access(cand, os.X_OK):
            found.append(cand)
    runnable = []
    for java in found:
        try:
            proc = subprocess.run([java, "-version"], capture_output=True,
                                  text=True, timeout=120)
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and 'version "25' in proc.stderr:
            runnable.append(java)
    return runnable


class GuardRegressionTest(unittest.TestCase):
    """Regression: the exact failing shapes now map instead of escaping."""

    def test_regression_guard_wired_into_both_mains(self):
        main_src = (ROOT / "jvm/rts/src/ghcjvm/rts/Main.java").read_text()
        jar_src = (ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java").read_text()
        wiring = r"guardTopLevel\(\(\)\s*->\s*run\(argv\)\)"
        self.assertRegex(main_src, r"(?:^|\W)" + wiring,
                         "Main.main must route run() through guardTopLevel")
        self.assertRegex(jar_src, r"Main\." + wiring,
                         "JarMain.main must route run() through Main.guardTopLevel")
        defined = re.search(r"static\s+int\s+guardTopLevel\s*\(\s*Callable<Integer>\s+action\s*\)",
                            main_src)
        self.assertIsNotNone(defined, "Main must define the shared guard")
        body = main_src[defined.end():defined.end() + 600]
        for marker in ("catch (Throwable t)", '"ghc-jvm: fault: " + t',
                       "DeviceWrite.flushStdout()", "return Abi.EXIT_FAULT;"):
            self.assertIn(marker, body,
                            f"guard body must {marker!r} (drain, diagnose, map)")

    def test_regression_wrapper_launch_is_jdk_neutral(self):
        seen = []
        for release in (GRAAL_CE_RELEASE, GRAAL_ORACLE_RELEASE, TEMURIN_RELEASE):
            with JarHarness(release) as files:
                env = dict(files.env)
                env["JAVA_TOOL_OPTIONS"] = "-Dpoison=1"
                with mock.patch.object(wrapper.os, "execve",
                                       side_effect=ExecWitness) as execute:
                    stdout, stderr = io.StringIO(), io.StringIO()
                    with redirect_stdout(stdout), redirect_stderr(stderr):
                        with self.assertRaises(ExecWitness):
                            wrapper.main([TARGET, "prog", "+RTS", "-p", "-N2", "-RTS"], env)
                self.assertEqual((stdout.getvalue(), stderr.getvalue()), ("", ""))
                self.assertEqual(execute.call_count, 1)
                seen.append(execute.call_args)
        first = seen[0]
        for other in seen[1:]:
            self.assertEqual(other, first,
                             "graal and temurin launches must be byte-identical")
        path, argv, child = first.args
        self.assertEqual(argv, [wrapper.SANDBOX_EXEC, "-f", PROFILE, JAVA, "-Xmx1g",
                               "-XX:ActiveProcessorCount=4", "-Dghcjvm.rts.prof=true",
                               "-jar", TARGET, "prog"])
        for flag in argv:
            lowered = flag.lower()
            self.assertNotIn("graal", lowered)
            self.assertNotIn("jvmci", lowered)
            self.assertNotIn("aotcache", lowered)
            self.assertNotIn("compact", lowered)
        for poisoned in ("JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS",
                         "JAVA_HOME", "CLASSPATH"):
            self.assertNotIn(poisoned, child)


class GuardPositiveTest(unittest.TestCase):
    """Positive (+): graal releases ride; RTS forwarding matches the oracle."""

    def test_positive_graal_releases_resolve_and_label_graal(self):
        for release in (GRAAL_CE_RELEASE, GRAAL_ORACLE_RELEASE):
            with self.subTest(release=release.splitlines()[1]), JarHarness(release) as files:
                self.assertEqual(str(wrapper.resolve_java(files.env)), JAVA)
                self.assertEqual(wrapper.jdk_variant(release), "graal")
        with JarHarness(TEMURIN_RELEASE) as files:
            self.assertEqual(str(wrapper.resolve_java(files.env)), JAVA)
            self.assertEqual(wrapper.jdk_variant(TEMURIN_RELEASE), "temurin")

    def test_positive_rts_forwarding_matches_pinned_oracle(self):
        # Pinned rts/RtsFlags.c: `--` passes through to the program and
        # disables further +RTS processing; a consumed +RTS bracket never
        # reaches the program (getArgs parity with the native oracle).
        cases = [
            (["--", "foo"], ([], ["--", "foo"])),
            (["--", "+RTS", "-N2", "-RTS"], ([], ["--", "+RTS", "-N2", "-RTS"])),
            (["+RTS", "-p", "-RTS", "--", "-N9"],
             (["-Dghcjvm.rts.prof=true"], ["--", "-N9"])),
            (["prog", "+RTS", "-N2", "-G1", "-A32k", "-RTS", "tail"],
             ([], ["prog", "tail"])),
            (["+RTS", "-xc", "-RTS"], (["-Dghcjvm.rts.xc=true"], [])),
        ]
        for args, expected in cases:
            with self.subTest(args=args):
                self.assertEqual(wrapper.translate_rts_args(args), expected)


class GuardLiveTest(unittest.TestCase):
    """Live (+/-): the guard on real JDK 25s (GraalVM first when present)."""

    _live_tmp = None
    _live_classes: dict[str, Path] = {}

    @classmethod
    def setUpClass(cls):
        cls._live_tmp = tempfile.TemporaryDirectory(prefix="w190-guard-live-")
        cls._live_classes = {}

    @classmethod
    def tearDownClass(cls):
        cls._live_tmp.cleanup()
        cls._live_tmp = None
        cls._live_classes = {}

    @classmethod
    def _classes_for(cls, java, rts):
        if java not in cls._live_classes:
            javac = str(Path(java).parent / "javac")
            src = Path(cls._live_tmp.name) / "ghcjvm" / "rts"
            src.mkdir(parents=True, exist_ok=True)
            (src / "W190GuardProbe.java").write_text(W190_GUARD_PROBE, encoding="utf-8")
            classes = Path(cls._live_tmp.name) / ("classes-" + Path(java).parent.parent.name)
            classes.mkdir(parents=True, exist_ok=True)
            compiled = subprocess.run(
                [javac, "-cp", str(rts), "-d", str(classes),
                 str(src / "W190GuardProbe.java")],
                capture_output=True, text=True, timeout=300)
            if compiled.returncode != 0:
                raise AssertionError(
                    "guard probe compile failed (pre-fix tree lacks "
                    f"Main.guardTopLevel): {compiled.stderr[-2000:]}")
            cls._live_classes[java] = classes
        return cls._live_classes[java]

    def _run_probe(self, java, *probe_args):
        rts = _rts_classes_dir()
        if rts is None:
            self.skipTest("live guard legs need built RTS classes (make rts-build-fast)")
        classes = self._classes_for(java, rts)
        return subprocess.run(
            [java, "-cp", str(classes) + os.pathsep + str(rts),
             "ghcjvm.rts.W190GuardProbe", *probe_args],
            capture_output=True, text=True, timeout=300)

    def _javas_or_skip(self):
        javas = _live_javas()
        if not javas:
            self.skipTest("live guard legs need a JDK 25 (temurin or graal)")
        return javas

    def test_live_passthrough_returns_status(self):
        for java in self._javas_or_skip():
            with self.subTest(java=java):
                proc = self._run_probe(java, "passthrough")
                self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
                self.assertIn("STATUS=7", proc.stdout)

    def test_live_thrown_host_faults_map_to_typed_fault(self):
        for java in self._javas_or_skip():
            for kind, marker in (("so", "StackOverflowError"),
                                 ("oom", "OutOfMemoryError"),
                                 ("trip", "AssertionError")):
                with self.subTest(java=java, kind=kind):
                    proc = self._run_probe(java, "throw-kind", kind)
                    self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
                    self.assertIn("MARKER=before-throw", proc.stdout)
                    self.assertIn("STATUS=4", proc.stdout)
                    self.assertIn("ghc-jvm: fault: java.lang." + marker, proc.stderr)
                    self.assertIn("w190-probe", proc.stderr)

    def test_live_null_action_fails_closed(self):
        for java in self._javas_or_skip():
            with self.subTest(java=java):
                proc = self._run_probe(java, "null-action")
                self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
                self.assertIn("STATUS=4", proc.stdout)
                self.assertIn("ghc-jvm: fault:", proc.stderr)


class GuardNegativeTest(unittest.TestCase):
    """Negative (-): broken JDKs and unsupported controls fail closed."""

    def test_negative_non25_or_broken_graal_releases_refused(self):
        bad = (
            GRAAL_ORACLE_RELEASE.replace('"25"', '"21.0.4"'),
            GRAAL_CE_RELEASE.replace('"25.0.2"', '"25-ea"'),
            GRAAL_CE_RELEASE.replace('"25.0.2"', '"250"'),
            'JAVA_VERSION="25"\nJAVA_VERSION="25"\nIMPLEMENTOR="GraalVM Community"\n',
            "no version\n",
        )
        for release in bad:
            with self.subTest(release=release[:40]), JarHarness(release) as files:
                with self.assertRaises((wrapper.Refused, OSError, UnicodeError)):
                    wrapper.resolve_java(files.env)

    def test_negative_unsupported_controls_still_refused(self):
        for args in (["+RTS", "-N4", "-RTS"], ["+RTS", "-hb", "-RTS"],
                     ["+RTS", "-M10m", "-RTS"], ["+RTS", "-t", "-RTS"],
                     ["-RTS"], ["--RTS"], ["+RTS", "-N2"]):
            with self.subTest(args=args), self.assertRaises(wrapper.Refused):
                wrapper.translate_rts_args(args)
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments(["prog"], {"GHCRTS": "-N2"})


if __name__ == "__main__":
    unittest.main()
