# SPDX-License-Identifier: Apache-2.0
"""H1: expression-level string bytes through one allowlisted capi write.

The parent compiler refused this program's expression literal
(``literal string is not supported``). Native threaded GHC and the JVM both
write ``b"Hello JVM!\\n"`` at ``-O0`` and ``-O1``. The launcher runs
``Main.main`` as ``IO ()`` and does not print a decimal on ``System.out``.
"""

from __future__ import annotations

import importlib.util
import json
import os
import shutil
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
SRC = ROOT / "tests" / "h1" / "Main.hs"
EXPECTED = b"Hello JVM!\n"
HELLO_HEX = "48656c6c6f204a564d210a"
LABEL = "ghczuwrapperZC0ZCmainZCMainZCwrite"


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def oracle_ghc(root: Path) -> Path:
    manifest = json.loads((root / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))
    return Path(manifest["nix_output_path"]) / "bin" / "ghc"


class H1ExprWrite(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        sys.path.insert(0, str(SCRIPTS))
        cls.procgroup = load_module("procgroup_h1", SCRIPTS / "procgroup.py")
        cls.sandbox = load_module("jvm_sandbox_h1", SCRIPTS / "jvm_sandbox.py")
        cls.agent_env = load_module("agent_env_h1", SCRIPTS / "agent_env.py")
        cls.frontend = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
        cls.compiler = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
        cls.rts = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"

    def test_native_and_jvm_write_the_same_bytes(self) -> None:
        ghc = oracle_ghc(ROOT)
        self.assertTrue(ghc.is_file(), f"oracle ghc missing: {ghc}")
        self.assertTrue(self.frontend.is_file(), f"frontend missing: {self.frontend}")
        java = str(Path(os.environ["JAVA_HOME"]) / "bin" / "java")
        for level in ("-O0", "-O1"):
            with self.subTest(level=level):
                native = self._native(ghc, level)
                jvm, docs = self._jvm(java, level)
                self.assertEqual(native, EXPECTED)
                self.assertEqual(jvm, EXPECTED)
                text = (docs / "Main.jstg.json").read_text(encoding="utf-8")
                self.assertIn(HELLO_HEX, text)
                self.assertNotIn(HELLO_HEX + "00", text)
                self.assertIn(LABEL, text)
                self.assertIn('"conv":"capi"', text.replace(" ", ""))
                self.assertIn('"safety":"unsafe"', text.replace(" ", ""))

    def _native(self, ghc: Path, level: str) -> bytes:
        work = Path(tempfile.mkdtemp(prefix="h1-native-"))
        try:
            shutil.copy(SRC, work / "Main.hs")
            build = self.procgroup.run(
                [str(ghc), "--make", level, "-threaded", "-outputdir", "out", "-o", "prog", "Main.hs"],
                cwd=work,
                timeout=180,
                env=self.agent_env.sanitize_env(),
            )
            self.assertEqual(build.returncode, 0, f"oracle build failed rc={build.returncode}\n{build.stderr}")
            prog = work / "prog"
            record = self.sandbox.launch(
                [str(prog)],
                readable=self.sandbox.native_inputs(prog),
                timeout=30,
                cpu_seconds=60,
                jdk=None,
            )
            self.assertIsNone(record.ended, f"native run ended by {record.ended}")
            stdout = record.stdout if isinstance(record.stdout, bytes) else record.stdout.encode()
            self.assertEqual(record.status, 0, stdout)
            return stdout
        finally:
            shutil.rmtree(work, ignore_errors=True)

    def _jvm(self, java: str, level: str) -> tuple[bytes, Path]:
        work = Path(tempfile.mkdtemp(prefix="h1-jvm-"))
        src, docs = work / "src", work / "jstg"
        src.mkdir(parents=True)
        shutil.copy(SRC, src / "Main.hs")
        fe = self.procgroup.run(
            [str(self.frontend), "--jstg-out", str(docs), level, "-no-link", "-outputdir", str(work / "ghc"), "Main.hs"],
            cwd=src,
            timeout=180,
            env=self.agent_env.sanitize_env(),
        )
        self.assertEqual(fe.returncode, 0, f"frontend failed\n{fe.stderr}")
        jar = work / "program.jar"
        docs_list = sorted(str(p) for p in docs.glob("*.jstg.json"))
        compiled = self.procgroup.run(
            [java, "-Xmx1g", "-cp", os.pathsep.join([str(self.compiler), str(self.rts)]),
             "ghcjvm.compiler.Main", "--jar", str(jar), *docs_list],
            timeout=180,
            env=self.agent_env.sanitize_env(),
        )
        self.assertEqual(compiled.returncode, 0, f"compiler failed\n{compiled.stderr}")
        with zipfile.ZipFile(jar) as zf:
            classes = [n for n in zf.namelist() if n.endswith(".class")]
            blob = b"".join(zf.read(n) for n in classes)
        self.assertIn(b"ghcjvm/rts/FdWrite", blob)
        self.assertNotIn(b"java/lang/System", blob)
        self.assertNotIn(b"java/nio/charset", blob)
        launched = self.procgroup.run(
            [java, "-Xmx1g", "-cp", str(self.rts), "ghcjvm.rts.Main", "--io", str(jar), "Main.main"],
            timeout=60,
            env=self.agent_env.sanitize_env(),
        )
        self.assertEqual(launched.returncode, 0, f"launcher failed\n{launched.stderr}")
        stdout = launched.stdout if isinstance(launched.stdout, bytes) else launched.stdout.encode()
        stderr = launched.stderr if isinstance(launched.stderr, bytes) else launched.stderr.encode()
        self.assertEqual(stderr, b"")
        return stdout, docs
