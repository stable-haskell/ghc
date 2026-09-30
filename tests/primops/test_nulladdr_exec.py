# SPDX-License-Identifier: Apache-2.0
"""HELLO-NULLADDR execution: compiled nullAddr# materializes and faults exactly.

Builds ``fixtures/nulladdr/Main.hs`` through the real pipeline
(frontend -> compiler -> jar) at -O0 and -O1 and launches ``Main.main``
via ``--io`` (the H1 shape: module Main is required by the write
label). The literal is verified present in the emitted JSTG, so the
test cannot pass vacuously if GHC ever drops it.

The run must exit 4 with exactly
``REFUSED: write address is not a STATIC Addr``: nullAddr# is PURE,
and FdWrite only writes STATIC bytes. Natively ``write(1, NULL, 0)``
succeeds, so this is a DOCUMENTED DIVERGENCE (PLUSADDR precedent),
not an equivalence.

HELLO-NULLADDR-M2: the ``faults_exactly`` tests are the behavioural
kill for mutant M2 (``nulladdr-static-empty``): the mutant jar writes
zero bytes and exits 0, so the exit-4 assertion fails with NO jar
inspection involved. The ``jar_names_addr`` tests only guard against
vacuity (the jar must name ``ghcjvm/rts/Addr`` plus ``nullAddr`` plus
``FdWrite``); they never kill M2 first because the launch assertion
lives in its own test. Each level builds once and is shared by both
tests.

Single-hunk emitter mutants (committed beside this test, TL-9/EQADDR
precedent), each killed here — replay with ``patch -p1`` in a scratch
export, rebuild the jars, rerun:
``fixtures/mutants/nulladdr-drop-call.patch`` (M1: the invokestatic is
deleted) fails to link; ``fixtures/mutants/nulladdr-static-empty.patch``
(M2: the literal materializes a STATIC empty address instead) writes
zero bytes and exits 0, failing the behavioural exit-4 assertion;
``fixtures/mutants/nulladdr-word-lane.patch`` (M3: the reference lane
becomes a word lane) fails with `write argument lanes`. The mutants
live beside this test, not under ``conformance/mutants/``: no addr
case can declare ``jvm_entry`` for an Addr# observer, so the
check-jvm runner could never report DIFFERENT for them and
``make ready`` would go red (PLUSADDR precedent).
"""

from __future__ import annotations

import importlib.util
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
SRC = ROOT / "tests" / "primops" / "fixtures" / "nulladdr" / "Main.hs"
LABEL = "ghczuwrapperZC0ZCmainZCMainZCwrite"
FAULT = "REFUSED: write address is not a STATIC Addr"


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


class NullAddrExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        sys.path.insert(0, str(SCRIPTS))
        cls.procgroup = load_module("procgroup_nulladdr", SCRIPTS / "procgroup.py")
        cls.agent_env = load_module("agent_env_nulladdr", SCRIPTS / "agent_env.py")
        cls.frontend = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
        cls.compiler = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
        cls.rts = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
        if not (cls.frontend.is_file() and cls.compiler.is_file() and cls.rts.is_file()):
            r = subprocess.run(
                ["make", "--no-print-directory", "frontend", "jvm-fast"],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=600,
            )
            if r.returncode != 0:
                raise AssertionError(
                    f"make frontend jvm-fast failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}"
                )
        cls._built: dict[str, tuple[Path, Path]] = {}

    @classmethod
    def tearDownClass(cls) -> None:
        for _, work in cls._built.values():
            shutil.rmtree(work, ignore_errors=True)
        cls._built.clear()

    @classmethod
    def _build(cls, level: str) -> Path:
        """Build the fixture jar once per level; return the jar path."""
        if level in cls._built:
            return cls._built[level][0]
        java = str(Path(os.environ["JAVA_HOME"]) / "bin" / "java")
        work = Path(tempfile.mkdtemp(prefix="nulladdr-exec-"))
        try:
            src, docs = work / "src", work / "jstg"
            src.mkdir(parents=True)
            shutil.copy(SRC, src / "Main.hs")
            fe = cls.procgroup.run(
                [str(cls.frontend), "--jstg-out", str(docs), level,
                 "-no-link", "-outputdir", str(work / "ghc"), "Main.hs"],
                cwd=src,
                timeout=180,
                env=cls.agent_env.sanitize_env(),
            )
            assert fe.returncode == 0, f"frontend failed\n{fe.stderr}"
            text = "".join(
                p.read_text(encoding="utf-8") for p in sorted(docs.glob("*.jstg.json"))
            )
            assert '"null-addr"' in text, "nullAddr# eliminated; test would be vacuous"
            assert LABEL in text
            jar = work / "program.jar"
            docs_list = sorted(str(p) for p in docs.glob("*.jstg.json"))
            compiled = cls.procgroup.run(
                [java, "-Xmx1g", "-cp", os.pathsep.join([str(cls.compiler), str(cls.rts)]),
                 "ghcjvm.compiler.Main", "--jar", str(jar), *docs_list],
                timeout=180,
                env=cls.agent_env.sanitize_env(),
            )
            assert compiled.returncode == 0, f"compiler failed\n{compiled.stderr}"
            assert "refused Main.main1" not in compiled.stderr
        except BaseException:
            shutil.rmtree(work, ignore_errors=True)
            raise
        cls._built[level] = (jar, work)
        return jar

    def test_O0_faults_exactly(self) -> None:
        self._faults_exactly("-O0")

    def test_O1_faults_exactly(self) -> None:
        self._faults_exactly("-O1")

    def _faults_exactly(self, level: str) -> None:
        """Behavioural M2 kill: launch only, no jar inspection."""
        java = str(Path(os.environ["JAVA_HOME"]) / "bin" / "java")
        jar = self._build(level)
        launched = self.procgroup.run(
            [java, "-Xmx1g", "-cp", str(self.rts),
             "ghcjvm.rts.Main", "--io", str(jar), "Main.main"],
            timeout=60,
            env=self.agent_env.sanitize_env(),
        )
        err = launched.stderr if isinstance(launched.stderr, str) else launched.stderr.decode()
        self.assertEqual(launched.returncode, 4, f"stdout={launched.stdout!r} stderr={err[-2000:]}")
        self.assertIn(FAULT, err)

    def test_O0_jar_names_addr(self) -> None:
        self._jar_names_addr("-O0")

    def test_O1_jar_names_addr(self) -> None:
        self._jar_names_addr("-O1")

    def _jar_names_addr(self, level: str) -> None:
        """Vacuity guard only: the jar must name the Addr lowering."""
        jar = self._build(level)
        with zipfile.ZipFile(jar) as zf:
            blob = b"".join(zf.read(n) for n in zf.namelist() if n.endswith(".class"))
        self.assertIn(b"ghcjvm/rts/Addr", blob)
        self.assertIn(b"nullAddr", blob)
        self.assertIn(b"ghcjvm/rts/FdWrite", blob)


if __name__ == "__main__":
    unittest.main()
