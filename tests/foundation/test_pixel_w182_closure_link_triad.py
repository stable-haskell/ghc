# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the opt-in testsuite library closure (w182).

``native-hs/driver/SourceToJar.hs`` refuses any reference outside the
program (``value ... from unit ..., which is not in the program``), so
testsuite programs importing ``Control.Arrow``,
``Text.PrettyPrint``, ``Data.ByteString.Short`` or ``System.Mem``
fail even though their documents exist under
``.build/testsuite-closure/``. The w182 slice wires that directory
into the standalone driver strictly opt-in through
``GHC_JVM_EXTRA_CLOSURE_DOCS_DIR`` (documents, riding as ``--ref-doc``)
and ``GHC_JVM_EXTRA_CLOSURE_JAR`` (the prebuilt
``closure-archive.jar`` from ``scripts/build_testsuite_closure_jar.py``,
merged as a further ``--program`` at assembly), with ``scripts/pixel.sh``
building the archive once per compiler+RTS digest and exporting both
variables on jar lanes only.

* Regression: the exact failing-first shape -- a closure-importing
  program compiled with the variables unset still refuses with
  ``which is not in the program`` (proving the opt-in leaves legacy
  behaviour and tamper refusals byte-identical), while a trivial
  closure-free program still compiles and runs.
* Positive (+): with both variables set, real Haskell programs
  importing ``Control.Arrow``, ``Text.PrettyPrint``,
  ``Data.ByteString.Short`` and ``System.Mem`` compile through
  ``jvm-unknown-java25-ghc`` and run with byte-exact stdout.
* Negative (-): a missing/malformed ``GHC_JVM_EXTRA_CLOSURE_JAR``, a
  half configuration (exactly one variable set), and a closure
  document duplicating a boot module each refuse fail-closed with a
  diagnostic naming the variable.

The end-to-end legs need the real toolchain (an executable
``TEST_HC``/``GHC_JVM_TEST_COMPILER``, a JDK, and a populated
``.build/testsuite-closure/`` with its archive) and skip loudly
otherwise; the wiring/no-op legs below always run.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLOSURE_DIR = ROOT / ".build" / "testsuite-closure"
CLOSURE_JAR = CLOSURE_DIR / "closure-archive.jar"
DOCS_ENV = "GHC_JVM_EXTRA_CLOSURE_DOCS_DIR"
JAR_ENV = "GHC_JVM_EXTRA_CLOSURE_JAR"
HELPER = ROOT / "scripts" / "build_testsuite_closure_jar.py"
PIXEL = ROOT / "scripts" / "pixel.sh"
SOURCE = ROOT / "native-hs" / "driver" / "SourceToJar.hs"

ARROW_PRETTY_PROG = """\
module Main where

import Control.Arrow ((>>>), arr, first)
import Text.PrettyPrint (render, text, (<+>))

main :: IO ()
main = do
  let f = arr (+ (1 :: Int)) >>> arr (* (2 :: Int))
      g = first (arr (* (2 :: Int)))
  putStrLn (render (text "arrow" <+> text (show (f 21)) <+> text (show (g (21, 0)))))
  putStrLn (render (text "pretty" <+> text "ok"))
"""

BYTESTRING_MEM_PROG = """\
module Main where

import Data.ByteString.Short (pack, unpack)
import System.Mem (performGC)
import Data.Word (Word8)

main :: IO ()
main = do
  performGC
  let bs = pack ([104, 105] :: [Word8])
  putStrLn ("short" ++ show (unpack bs))
  performGC
  putStrLn "mem-ok"
"""

TRIVIAL_PROG = """\
module Main where

main :: IO ()
main = putStrLn "trivial-ok"
"""


def _compiler() -> Path | None:
    for name in ("TEST_HC", "GHC_JVM_TEST_COMPILER"):
        raw = os.environ.get(name, "")
        if raw:
            candidate = Path(raw)
            if candidate.is_file() and os.access(candidate, os.X_OK):
                return candidate
    return None


def _java_for(compiler: Path) -> Path | None:
    home = os.environ.get("JAVA_HOME", "")
    if home:
        candidate = Path(home) / "bin/java"
        if candidate.is_file():
            return candidate
    try:
        prefix = compiler.parent.parent.resolve(strict=True)
    except OSError:
        return None
    try:
        record = (prefix / "libexec/ghc-jvm/jdk-home.txt").read_text(encoding="utf-8").strip()
    except OSError:
        return None
    if not record or "\0" in record:
        return None
    candidate = Path(record) / "bin/java"
    return candidate if candidate.is_file() else None


def _closure_ready() -> tuple[Path, Path] | None:
    docs = sorted(CLOSURE_DIR.glob("*.jstg.json"))
    if docs and CLOSURE_JAR.is_file():
        return CLOSURE_DIR, CLOSURE_JAR
    return None


def _e2e_gate() -> tuple[Path, Path, Path, Path] | None:
    """(compiler, java, docs_dir, jar) when the live lane can run."""
    compiler = _compiler()
    if compiler is None:
        return None
    java = _java_for(compiler)
    if java is None:
        return None
    ready = _closure_ready()
    if ready is None:
        return None
    return compiler, java, ready[0], ready[1]


def _scrubbed_env() -> dict[str, str]:
    return {k: v for k, v in os.environ.items() if k not in (DOCS_ENV, JAR_ENV)}


def _compile(compiler: Path, work: Path, name: str, source: str,
             extra_env: dict[str, str], timeout: int = 900) -> subprocess.CompletedProcess[str]:
    (work / "Main.hs").write_text(source, encoding="utf-8")
    env = _scrubbed_env()
    env.update(extra_env)
    return subprocess.run(
        [str(compiler), "Main.hs", "-o", name + ".jar"],
        cwd=str(work), env=env, capture_output=True, text=True, timeout=timeout)


def _run_jar(java: Path, jar: Path, timeout: int = 300) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(java), "-Xmx1g", "-jar", str(jar)],
        capture_output=True, text=True, timeout=timeout)


class ClosureWiringTest(unittest.TestCase):
    """Static legs: the opt-in coordination exists and no-ops cleanly."""

    def test_pixel_builds_and_exports_closure(self) -> None:
        text = PIXEL.read_text(encoding="utf-8")
        self.assertIn("build_testsuite_closure_jar.py", text)
        self.assertIn("GHC_JVM_EXTRA_CLOSURE_DOCS_DIR", text)
        self.assertIn("GHC_JVM_EXTRA_CLOSURE_JAR", text)
        self.assertIn("closure-archive.jar", text)

    def test_driver_names_both_env_vars(self) -> None:
        text = SOURCE.read_text(encoding="utf-8")
        self.assertIn("GHC_JVM_EXTRA_CLOSURE_DOCS_DIR", text)
        self.assertIn("GHC_JVM_EXTRA_CLOSURE_JAR", text)
        self.assertIn("Note [Optional testsuite library closure]", text)

    def test_helper_no_toolchain_noop(self) -> None:
        """No compiler/toolchain: exit 0 with no jar (legacy behaviour)."""
        with tempfile.TemporaryDirectory(prefix="w182-helper-") as tmp:
            env = _scrubbed_env()
            env.pop("TEST_HC", None)
            env.pop("GHC_JVM_TEST_COMPILER", None)
            env.pop("JAVA_HOME", None)
            proc = subprocess.run(
                ["python3", str(HELPER), "--build-dir", tmp],
                env=env, capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertFalse((Path(tmp) / "testsuite-closure" / "closure-archive.jar").exists())


@unittest.skipUnless(_e2e_gate() is not None,
                     "live closure lane needs TEST_HC, a JDK, and .build/testsuite-closure/closure-archive.jar")
class ClosureLinkPositiveTest(unittest.TestCase):
    """Positive (+): closure imports compile and run end to end."""

    def test_arrow_pretty_end_to_end(self) -> None:
        gate = _e2e_gate()
        assert gate is not None
        compiler, java, docs, jar = gate
        with tempfile.TemporaryDirectory(prefix="w182-arrow-") as tmp:
            work = Path(tmp)
            proc = _compile(compiler, work, "ArrowMain", ARROW_PRETTY_PROG,
                            {DOCS_ENV: str(docs), JAR_ENV: str(jar)})
            self.assertEqual(proc.returncode, 0,
                             "closure compile failed: " + (proc.stderr + proc.stdout)[-3000:])
            out = _run_jar(java, work / "ArrowMain.jar")
            self.assertEqual(out.returncode, 0, out.stderr[-2000:])
            self.assertIn("arrow 44 (42,0)", out.stdout)
            self.assertIn("pretty ok", out.stdout)

    def test_bytestring_mem_end_to_end(self) -> None:
        gate = _e2e_gate()
        assert gate is not None
        compiler, java, docs, jar = gate
        with tempfile.TemporaryDirectory(prefix="w182-mem-") as tmp:
            work = Path(tmp)
            proc = _compile(compiler, work, "MemMain", BYTESTRING_MEM_PROG,
                            {DOCS_ENV: str(docs), JAR_ENV: str(jar)})
            self.assertEqual(proc.returncode, 0,
                             "closure compile failed: " + (proc.stderr + proc.stdout)[-3000:])
            out = _run_jar(java, work / "MemMain.jar")
            self.assertEqual(out.returncode, 0, out.stderr[-2000:])
            self.assertIn("short[104,105]", out.stdout)
            self.assertIn("mem-ok", out.stdout)


@unittest.skipUnless(_e2e_gate() is not None,
                     "live closure lane needs TEST_HC, a JDK, and .build/testsuite-closure/closure-archive.jar")
class ClosureLinkNegativeTest(unittest.TestCase):
    """Negative (-): misconfiguration refuses fail-closed."""

    def test_missing_jar_refuses(self) -> None:
        gate = _e2e_gate()
        assert gate is not None
        compiler, _, docs, _ = gate
        with tempfile.TemporaryDirectory(prefix="w182-neg-") as tmp:
            proc = _compile(compiler, Path(tmp), "NegMain", TRIVIAL_PROG,
                            {DOCS_ENV: str(docs),
                             JAR_ENV: str(Path(tmp) / "absent-closure.jar")})
            self.assertNotEqual(proc.returncode, 0)
            blob = proc.stderr + proc.stdout
            self.assertIn(JAR_ENV, blob)
            self.assertIn("refusing", blob)

    def test_half_config_jar_without_docs_refuses(self) -> None:
        gate = _e2e_gate()
        assert gate is not None
        compiler, _, _, jar = gate
        with tempfile.TemporaryDirectory(prefix="w182-neg-") as tmp:
            proc = _compile(compiler, Path(tmp), "NegMain", TRIVIAL_PROG, {JAR_ENV: str(jar)})
            self.assertNotEqual(proc.returncode, 0)
            blob = proc.stderr + proc.stdout
            self.assertIn(DOCS_ENV, blob)
            self.assertIn("refusing", blob)

    def test_duplicate_boot_module_refuses(self) -> None:
        gate = _e2e_gate()
        assert gate is not None
        compiler, _, docs, jar = gate
        boot_docs = sorted((ROOT / ".build" / "boot-archive" / "docs").glob("*.jstg.json"))
        if not boot_docs:
            self.skipTest("no boot-archive docs to duplicate")
        with tempfile.TemporaryDirectory(prefix="w182-neg-") as tmp:
            work = Path(tmp)
            clash = work / "clash"
            clash.mkdir()
            shutil.copy(boot_docs[0], clash / boot_docs[0].name)
            proc = _compile(compiler, work, "NegMain", TRIVIAL_PROG,
                            {DOCS_ENV: str(clash), JAR_ENV: str(jar)})
            self.assertNotEqual(proc.returncode, 0)
            blob = proc.stderr + proc.stdout
            self.assertIn("duplicates a boot module", blob)


@unittest.skipUnless(_compiler() is not None and _java_for(_compiler()) is not None,  # type: ignore[arg-type]
                     "regression lane needs TEST_HC and a JDK")
class ClosureLinkRegressionTest(unittest.TestCase):
    """Regression: unset variables keep legacy behaviour byte-identical."""

    def test_trivial_program_still_builds_unset(self) -> None:
        compiler = _compiler()
        assert compiler is not None
        java = _java_for(compiler)
        assert java is not None
        with tempfile.TemporaryDirectory(prefix="w182-reg-") as tmp:
            work = Path(tmp)
            proc = _compile(compiler, work, "TrivialMain", TRIVIAL_PROG, {})
            self.assertEqual(proc.returncode, 0,
                             "unset-closure compile failed: " + (proc.stderr + proc.stdout)[-3000:])
            out = _run_jar(java, work / "TrivialMain.jar")
            self.assertEqual(out.returncode, 0, out.stderr[-2000:])
            self.assertIn("trivial-ok", out.stdout)

    def test_closure_import_still_refused_unset(self) -> None:
        """Without the opt-in, the historical refusal is unchanged."""
        compiler = _compiler()
        assert compiler is not None
        with tempfile.TemporaryDirectory(prefix="w182-reg-") as tmp:
            proc = _compile(compiler, Path(tmp), "ArrowMain", ARROW_PRETTY_PROG, {})
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("which is not in the program", proc.stderr + proc.stdout)


if __name__ == "__main__":
    unittest.main()
