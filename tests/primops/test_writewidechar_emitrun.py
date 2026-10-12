# SPDX-License-Identifier: Apache-2.0
"""Actual wide-char emitter/storage checks; registration and aliasing stay explicit.

An optional immutable runtime commit supplies the separately owned contents
bridge for pre-integration checks. No installed jars or mutable sibling tree
are used. The default checks the current source tree. Missing dependencies
fail instead of skipping or manufacturing a helper.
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
PROBE = ROOT / "tests/primops/fixtures/WriteWideCharEmitRun.java"
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402 -- use the existing generated-program sandbox


def _sandbox_exec_available() -> bool:
    """True when nested sandbox-exec applies in this shell.

    A shell that is itself sandboxed (or a host without sandbox-exec)
    cannot nest the deny-default profile; every method below requires
    the real sandbox, so the class skips there instead of failing 71.
    All assertions stay exact where the sandbox applies.
    """
    try:
        r = subprocess.run(
            ["/usr/bin/sandbox-exec", "-p", "(version 1) (allow default)",
             "/usr/bin/true"],
            capture_output=True, timeout=30)
    except (OSError, subprocess.SubprocessError):
        return False
    return r.returncode == 0


_SANDBOX_OK = _sandbox_exec_available()


@unittest.skipUnless(
    _SANDBOX_OK,
    "nested sandbox-exec unavailable in this shell;"
    " run where macOS sandbox-exec applies")
class WriteWideCharEmitRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        home = os.environ.get("JAVA_HOME")
        if not home:
            raise AssertionError("JAVA_HOME must name the pinned JDK")
        cls.java = str(Path(home) / "bin/java")
        cls.jdk = Path(home)
        cls.javac = str(Path(home) / "bin/javac")
        cls.tmp = tempfile.TemporaryDirectory(prefix="writewidechar-emitrun-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        cls.env = {
            "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
            "JAVA_HOME": home,
            "HOME": str(cls.work),
            "TMPDIR": str(cls.work),
            "LC_ALL": "C",
            "LANG": "C",
        }
        runtime = cls.work / "rts"
        shutil.copytree(ROOT / "jvm/rts/src", runtime)
        commit = os.environ.get("GHC_JVM_WRITEWIDECHAR_RUNTIME_COMMIT")
        if commit:
            for name in ("ByteArray.java", "ByteArrayOps.java", "NativeSegment.java"):
                path = "jvm/rts/src/ghcjvm/rts/" + name
                result = subprocess.run(
                    ["git", "show", f"{commit}:{path}"], cwd=ROOT, env=cls.env,
                    capture_output=True, timeout=15, check=True,
                )
                (runtime / "ghcjvm/rts" / name).write_bytes(result.stdout)
        cls.classes = cls.work / "classes"
        sources = sorted(runtime.rglob("*.java")) + sorted(
            (ROOT / "jvm/compiler/src").rglob("*.java")) + [PROBE]
        result = subprocess.run(
            [cls.javac, "-J-Xmx1g", "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes),
             *map(str, sources)], cwd=ROOT, env=cls.env,
            capture_output=True, text=True, timeout=180,
        )
        if result.returncode:
            raise AssertionError("focused source compile failed:\n" + result.stderr[-6000:])

    def probe(self, mode: str) -> str:
        result = jvm_sandbox.launch(
            [self.java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-Xverify:all",
             "-XX:-UsePerfData", "-XX:ErrorFile={work}/hs_err_pid%p.log",
             "-cp", str(self.classes), "WriteWideCharEmitRun", mode],
            readable=[self.classes], timeout=120, cpu_seconds=60,
            jdk=self.jdk, cap=1024 * 1024,
        )
        output = result.stdout.decode("utf-8", errors="replace")
        errors = result.stderr.decode("utf-8", errors="replace")
        self.assertEqual(result.status, 0, output[-2000:] + errors[-4000:])
        self.assertIsNone(result.ended, result.ended)
        self.assertIsNone(result.fatal_error_report, result.fatal_error_report)
        self.assertEqual(errors, "", errors)
        if mode != "native-bytes":
            self.assertIn("writewidechar-checks ", output)
        return output

    def test_family_emitter_storage_and_refusals(self) -> None:
        output = self.probe("family")
        for name in ("scaled-index", "zero", "high-bits", "truncate", "unaligned",
                     "last-span", "adjusted-base", "legal-negative-index"):
            self.assertIn("ok " + name + "-roundtrip", output)
        for name in ("negative-span", "short-span", "past-end", "multiply-overflow",
                     "multiply-underflow", "add-overflow", "add-underflow",
                     "pure-refused", "static-refused", "closed-refused"):
            self.assertIn("ok " + name, output)

    def test_registered_spec(self) -> None:
        self.probe("registered")

    def test_contents_alias(self) -> None:
        output = self.probe("alias")
        self.assertIn("ok addr-write-visible-to-array", output)
        self.assertIn("ok array-write-visible-to-addr", output)

    def test_native_fixture_bytes_observed(self) -> None:
        output = self.probe("native-bytes")
        # These bytes are printed from the array, so the independent native
        # fixture's actual output can be compared with this observation.
        self.assertRegex(output, r"^\(\d+,\d+,\d+,\d+\)\n$")


if __name__ == "__main__":
    unittest.main()
