# SPDX-License-Identifier: Apache-2.0
"""HELLO-PLUSADDR-RECUT execution: native-vs-JVM bytes through the H1 capi write path.

This test builds ``fixtures/plusaddr-write/Main.hs`` natively (pinned
oracle GHC 9.14, ``-threaded``) and through the real pipeline (frontend
-> compiler -> jar, ``--io`` launch) at ``-O0`` and ``-O1`` and compares
the exact stdout bytes: ``"hello"`` (offset 0) + ``"lo"`` (offset 3) +
``"llo"`` (chained 1+1) + ``"llo"`` (offset 2) + ``"lo\\0"`` (offset 3,
count 3, H2F-1 terminator write ``6c 6f 00``).

Every offset derives from the first write's byte count, a runtime value
GHC cannot fold; the test asserts ``plusAddr#`` survived in the emitted
JSTG (vacuity guard) and that the built jar references ``ghcjvm/rts/Addr``
(emitter wiring) and ``ghcjvm/rts/FdWrite`` (H1 row) but neither
``java/lang/System`` nor ``java/nio/charset``. The stored literal bytes
stay the payload exactly (H0/H1 pin: no ``00`` appended).

Single-hunk emitter mutants, each killed by this test — replay with
``patch -p1`` in a scratch export, rebuild the jars, rerun:
``fixtures/mutants/plusaddr-drop-plus-call.patch`` (M1: the emitter
becomes aload/astore, so every offset is dropped) fails both levels on
the value, ``b'hellohehelhelhel' != EXPECTED`` — the silent "he" for
"lo" (plus "hel" for "llo" and "lo\\0");
``fixtures/mutants/plusaddr-negate-offset.patch`` (M3: ``lneg`` before
the plus call) fails both levels with ``rc=4 ... staticPayload token
-3``. The mutants live beside this test (TL-9 precedent), not under
``conformance/mutants/``: no addr case can declare ``jvm_entry`` for a
plusAddr# observer (ADR 0015 allowlists only module Main's CApi wrapper
label), so the check-jvm runner could never report DIFFERENT for them
and ``make ready`` would go red.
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
SRC = ROOT / "tests" / "primops" / "fixtures" / "plusaddr-write" / "Main.hs"
EXPECTED = bytes.fromhex("68656c6c6f6c6f6c6c6f6c6c6f6c6f00")
HELLO_HEX = "68656c6c6f"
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


class PlusAddrExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        sys.path.insert(0, str(SCRIPTS))
        cls.procgroup = load_module("procgroup_plusaddr", SCRIPTS / "procgroup.py")
        cls.sandbox = load_module("jvm_sandbox_plusaddr", SCRIPTS / "jvm_sandbox.py")
        cls.agent_env = load_module("agent_env_plusaddr", SCRIPTS / "agent_env.py")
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
                jvm, docs, blob = self._jvm(java, level)
                # Bytes first: a lowering mutant that silently writes wrong
                # bytes (M1: "he" for "lo") must fail here, on the value,
                # before the structural jar assertions below can mask it.
                self.assertEqual(native, EXPECTED)
                self.assertEqual(jvm, EXPECTED)
                self.assertIn(b"ghcjvm/rts/FdWrite", blob)
                self.assertIn(b"ghcjvm/rts/Addr", blob)
                self.assertNotIn(b"java/lang/System", blob)
                self.assertNotIn(b"java/nio/charset", blob)
                text = (docs / "Main.jstg.json").read_text(encoding="utf-8")
                self.assertIn("plusAddr#", text)
                self.assertIn(HELLO_HEX, text)
                self.assertNotIn(HELLO_HEX + "00", text)
                self.assertIn(LABEL, text)
                self.assertIn('"conv":"capi"', text.replace(" ", ""))
                self.assertIn('"safety":"unsafe"', text.replace(" ", ""))

    def _native(self, ghc: Path, level: str) -> bytes:
        work = Path(tempfile.mkdtemp(prefix="plusaddr-native-"))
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

    def _jvm(self, java: str, level: str) -> tuple[bytes, Path, bytes]:
        work = Path(tempfile.mkdtemp(prefix="plusaddr-jvm-"))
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
        launched = self.procgroup.run(
            [java, "-Xmx1g", "-cp", str(self.rts), "ghcjvm.rts.Main", "--io", str(jar), "Main.main"],
            timeout=60,
            env=self.agent_env.sanitize_env(),
        )
        self.assertEqual(launched.returncode, 0, f"launcher failed\n{launched.stderr}")
        stdout = launched.stdout if isinstance(launched.stdout, bytes) else launched.stdout.encode()
        stderr = launched.stderr if isinstance(launched.stderr, bytes) else launched.stderr.encode()
        self.assertEqual(stderr, b"")
        return stdout, docs, blob


if __name__ == "__main__":
    unittest.main()
