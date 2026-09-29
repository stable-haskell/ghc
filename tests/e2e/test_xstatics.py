# SPDX-License-Identifier: Apache-2.0
"""X-statics: static constructors with function and CAF fields (XS-C2..C5).

Static constructors whose fields name functions (dictionaries, `box =
Box inc`) or CAFs, across modules and inside one module, link through the
one post-instance fill pass (XS-OD-1). Intra-module constructor cycles
(`xs = 1 : xs`) link via final-after-link holders (XS-OD-2); pointer
identity sees through holders (XS-OD-3).

These run the frontend, the compiler and the launcher directly, without
the driver or the validator, so a failure points at the compiler or the
runtime (the ``test_tl9.py`` pattern). Native differentials run under the
pinned 9.14 oracle from ``artifacts/native-ghc/manifest.json``.

Failing-first order: q1 (XS-C2 function field across modules, `12`/`12`).
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "xstatics"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def oracle_ghc() -> Path:
    path = json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"]
    return Path(path) / "bin" / "ghc"


def compile_program(work: Path, sources: list[Path], level: str) -> tuple[subprocess.CompletedProcess, Path, Path]:
    """Frontend then compiler. Returns the compiler's result, the JAR path and the document directory."""
    src, docs = work / "src", work / "jstg"
    src.mkdir(parents=True)
    for s in sources:
        shutil.copy(s, src / s.name)
    fe = procgroup.run([str(FRONTEND), "--jstg-out", str(docs), level, "-no-link", "-outputdir", str(work / "ghc"),
                         *[s.name for s in sources]], cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if fe.returncode != 0:
        raise AssertionError(f"frontend failed:\n{fe.stderr}")
    jar = work / "program.jar"
    c = procgroup.run([java(), "-Xmx1g", "-cp", os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)]), "ghcjvm.compiler.Main",
                        "--jar", str(jar), *sorted(str(p) for p in docs.glob("*.jstg.json"))],
                       capture_output=True, text=True, timeout=TIMEOUT)
    return c, jar, docs


def launch(jar: Path, entry: str, n: str, *options: str) -> subprocess.CompletedProcess:
    return procgroup.run([java(), "-Xmx1g", "-cp", str(RTS_JAR), "ghcjvm.rts.Main", *options, str(jar), entry, n],
                          capture_output=True, text=True, timeout=TIMEOUT)


def con_rhs_of(docs: Path, module: str, name: str) -> dict:
    """The `con` RHS of a named top-level binding."""
    doc = json.loads((docs / f"{module}.jstg.json").read_text(encoding="utf-8"))
    for item in doc["bindings"]:
        if item.get("kind") != "bind":
            continue
        for bind in item["binds"]:
            if bind["binder"]["id"].get("name") == name:
                rhs = bind["rhs"]
                if rhs.get("kind") != "con":
                    raise AssertionError(f"{module}.{name} is not a static constructor: {rhs.get('kind')}")
                return rhs
    raise AssertionError(f"{module} no longer binds {name}")


def assert_con_shape(test: unittest.TestCase, rhs: dict, what: str, con: str, args: int) -> list[dict]:
    """Assert `<name> = <con> <args>` with the expected constructor and arity."""
    test.assertEqual(rhs["con"].get("name"), con, f"{what} builds {rhs['con']}, not {con}")
    got = rhs.get("args") or []
    test.assertEqual(len(got), args, f"{what} has {len(got)} args, not {args}: {rhs}")
    return got


def native_output(sources: list[Path], level: str) -> bytes:
    """Build the fixture's native harness with the pinned oracle and run it."""
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        for s in sources:
            shutil.copy(s, work / s.name)
        build = procgroup.run([str(oracle_ghc()), "--make", level, "-outputdir", "out", "-o", "prog", "Main.hs"],
                              cwd=work, capture_output=True, text=True, timeout=TIMEOUT)
        if build.returncode != 0:
            raise AssertionError(f"oracle build failed:\n{build.stderr}")
        run = procgroup.run([str(work / "prog")], cwd=work, capture_output=True, text=False, timeout=TIMEOUT)
        if run.returncode != 0:
            raise AssertionError(f"native run exited {run.returncode}:\n{run.stderr!r}")
        return run.stdout


class FunctionFieldAcrossModules(unittest.TestCase):
    def test_q1_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q01" / "D.hs", FIXTURES / "Q01" / "E.hs",
                                     FIXTURES / "Q01" / "Main.hs"], level)
                self.assertEqual(out, b"12\n")

    def test_q1_jvm_prints_12(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q01" / "D.hs", FIXTURES / "Q01" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "box")
                args = assert_con_shape(self, rhs, "D.box", "Box", 1)
                self.assertEqual((args[0].get("var") or {}).get("name"), "inc",
                                 f"D.box field is not inc: {args}")
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "12\n")


class CafFieldAcrossModules(unittest.TestCase):
    def test_q2_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q02" / "D.hs", FIXTURES / "Q02" / "E.hs",
                                     FIXTURES / "Q02" / "Main.hs"], level)
                self.assertEqual(out, b"60\n")

    def test_q2_jvm_prints_60(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q02" / "D.hs", FIXTURES / "Q02" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                rhs = con_rhs_of(docs, "D", "box")
                args = assert_con_shape(self, rhs, "D.box", "B", 1)
                self.assertEqual((args[0].get("var") or {}).get("name"), "k",
                                 f"D.box field is not k: {args}")
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "60\n")


class DictionaryStatics(unittest.TestCase):
    def test_q3_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q03" / "D.hs", FIXTURES / "Q03" / "E.hs",
                                     FIXTURES / "Q03" / "Main.hs"], level)
                self.assertEqual(out, b"12\n")

    def test_q3_jvm_prints_12(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q03" / "D.hs", FIXTURES / "Q03" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "12\n")

    def test_q5_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q05" / "D.hs", FIXTURES / "Q05" / "E.hs",
                                     FIXTURES / "Q05" / "Main.hs"], level)
                self.assertEqual(out, b"22\n")

    def test_q5_jvm_prints_22(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q05" / "D.hs", FIXTURES / "Q05" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "22\n")


class CafIdentity(unittest.TestCase):
    def test_q8_native_differential(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                out = native_output([FIXTURES / "Q08" / "D.hs", FIXTURES / "Q08" / "E.hs",
                                     FIXTURES / "Q08" / "Main.hs"], level)
                self.assertEqual(out, b"1\n")

    def test_q8_jvm_prints_1(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                c, jar, docs = compile_program(Path(tmp), [FIXTURES / "Q08" / "D.hs", FIXTURES / "Q08" / "E.hs"],
                                               level)
                self.assertEqual(c.returncode, 0, c.stderr)
                r = launch(jar, "E.entry", "5")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout, "1\n")


if __name__ == "__main__":
    unittest.main()
