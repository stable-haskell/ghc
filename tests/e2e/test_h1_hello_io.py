# SPDX-License-Identifier: Apache-2.0
"""H1 Hello --io link+run: expression-level "Hello JVM!" through one capi write.

Scope (H1 tier only): links the user's exported IO action Main.main1
directly as the --io entry. GHC wraps `main` with runMainIO, so Main.main
stays refused until the full-closure H3 route lands; this test does NOT
qualify putStrLn or normal startup (startup-hello case stays wired-unproven).

Provenance: manual FE -> jstg2 -> compiler -> --link-only --io Main.main1
-> run differential: JVM stdout == native oracle stdout == b"Hello JVM!\\n"
(sha256 78ef7c878ff2dda67b60689f5b014f729a21efd99c08491e127a8e24f8725a00;
OUTROOTs /tmp/h1nh + /tmp/h1nat). This test pins the JVM leg durably.

The run drives ghcjvm.rts.Main directly instead of `ghc_jvm.py run`
because the sandboxed driver path is owed environmentally suite-wide
(sandbox-exec unavailable); same -Xmx1g/timeout budget, plus -Xverify:all.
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
import procgroup  # noqa: E402

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
SOURCE = ROOT / "tests" / "h1" / "Main.hs"
BUILD_ROOT = Path(os.environ.get("BUILD_ROOT", str(ROOT / ".build")))
FRONTEND = BUILD_ROOT / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = BUILD_ROOT / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = BUILD_ROOT / "jvm" / "ghc-jvm-rts.jar"
BCPROV_JAR = BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar"

TIMEOUT = 120
EXPECTED = b"Hello JVM!\n"


def _tool(name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        p = Path(home) / "bin" / name
        if p.is_file():
            return str(p)
    found = shutil.which(name)
    if found is None:
        raise unittest.SkipTest(f"{name} not found (no JAVA_HOME, none on PATH)")
    return found


class H1HelloIo(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        for p in (FRONTEND, COMPILER_JAR, RTS_JAR, BCPROV_JAR, SOURCE):
            if not p.is_file():
                raise unittest.SkipTest(f"missing H1 input: {p}")
        try:
            import jsonschema  # noqa: F401
        except ImportError:
            raise unittest.SkipTest("jsonschema missing: run inside nix develop")
        cls.tmp = tempfile.TemporaryDirectory(prefix="h1-hello-io-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.out = Path(cls.tmp.name) / "out"
        build = procgroup.run(
            [sys.executable, str(DRIVER), "build", "--io", "--out", str(cls.out),
             "--entry", "Main.main1", "-O1", str(SOURCE)],
            capture_output=True, text=True, timeout=TIMEOUT)
        if build.returncode != 0:
            raise AssertionError(f"H1 --io build/link failed:\n{build.stderr[-6000:]}")
        cls.jar = cls.out / "program.jar"
        if not cls.jar.is_file():
            raise AssertionError("H1 build produced no program.jar")

    def test_h1_io_entry_prints_pinned_bytes(self) -> None:
        java = _tool("java")
        cp = os.pathsep.join((str(RTS_JAR), str(BCPROV_JAR)))
        run = procgroup.run(
            [java, "-Xverify:all", "-XX:-UsePerfData", "-Xmx1g",
             "-cp", cp, "ghcjvm.rts.Main", "--io", str(self.jar), "Main.main1"],
            capture_output=True, timeout=TIMEOUT)
        self.assertEqual(run.returncode, 0, run.stderr[-4000:])
        self.assertEqual(run.stdout, EXPECTED.decode("ascii"))


if __name__ == "__main__":
    unittest.main()
