# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified:unified-ghc-single-binary Phase B1 driver.

Goal 0037 Phase B1 drives multi-module Haskell lowering through the
in-tree pure-Haskell JVM pipeline (``Lib`` + ``Main`` with a
cross-module CAF reference, lowered by ``MstgToJvmClass`` with real
``Fun`` / ``Thunk`` closure subclasses and the shared ``bridge/rt``
runtime) into a runnable ``ClassFile v69`` program. The binding lives
in ``native-hs/mstg/JvmEmitVerify.hs``: one typed, total, fail-closed
per-class emission gate (non-empty bytes, ``0xCAFEBABE`` magic, minor
``0`` / major ``69``, readable constant-pool count), consumed by
``MstgToJvmClass.jvmAssembleJar`` before any jar byte is written, so
a corrupt class fails closed in memory instead of at HotSpot load.
HotSpot ``-Xverify:all`` stays the live second leg at test time; no
``jvm/compiler/`` Java and no ``java`` at compile time.

Regression: before this slice ``jvmAssembleJar`` packed whatever
class bytes lowering produced with no header check at all. A
magic-corrupted closure subclass, a truncated thunk, or a
wrong-major runtime class flowed into the jar and failed only at
HotSpot load (or corrupted downstream tooling silently). Now the
gate refuses the assembly naming the offending class.

Positive (+): a two-module corpus (``Lib.val`` CAF + ``Main.main``
over a cross-module reference and the ``+#`` integer primop) emits
through the real lowering; every class on disk is v69; the gate
report matches the files; the jar assembles; Temurin 25 executes
both the loose classes and the assembled jar under ``-Xverify:all``
and prints ``42``; and two emissions are byte-identical.

Negative (-): an empty program, a missing main class, bad magic,
bad minor, bad major, and truncated classes are all refused with
the policy named, at both the ``verify`` and the ``assemble``
entry points; the gate module stays dependency-free (``base`` plus
``bytestring`` only, no processes, no ``java``).

Environment: ``PINNED_GHC`` names the pinned GHC 9.14 (as in the root
``Makefile``); ``JAVA_HOME`` names Temurin 25. The gate builds with
bare ``ghc --make`` plus the full strict flag set on ``PATH`` (no
``nix develop``); object files stay in a temporary directory so the
repository tree keeps zero build artefacts.
"""

from __future__ import annotations

from collections import Counter
import hashlib
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
GATE = MSTG / "JvmEmitVerify.hs"
LOWER = MSTG / "MstgToJvmClass.hs"

REQUIRED_GHC_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

HARNESS_MAIN = r"""
module Main (main) where

import Control.Monad (forM_)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>), dropExtension, takeDirectory)
import System.IO (hPutStrLn, stderr)
import Jstg.Ast
import JvmEmitVerify (EmitVerifyReport (..), verifyEmittedClasses)
import MstgToJvmClass (JvmProgram (..), jvmAssembleJar, jvmClasses, jvmCompileModules, jvmMainClass)

failWith :: String -> IO a
failWith msg = do
  hPutStrLn stderr ("ERR " ++ msg)
  exitWith (ExitFailure 1)

mkIdent :: Maybe String -> String -> AstIdent
mkIdent modName name =
  AstIdent BindingEntity (Just "main") modName "" name Nothing Nothing

libDoc :: AstDoc
libDoc = AstDoc "2.3-draft" "main" "Lib" [] [AstBindGroup False [AstBind binder rhs]] [] [] []
  where
    binder = AstBinder (mkIdent (Just "Lib") "val") [AstRep "int"] Nothing
    rhs = AstClosure "updatable" "current" [] []
      (AstLit (NumberLiteral "int" "40")) (Just [AstRep "int"]) Nothing

mainDoc :: AstDoc
mainDoc = AstDoc "2.3-draft" "main" "Main" [] [AstBindGroup False [AstBind binder rhs]] [] [] []
  where
    binder = AstBinder (mkIdent (Just "Main") "main") [AstRep "int"] Nothing
    body = AstOp (PrimOp "+#")
      [AstVar (mkIdent (Just "Lib") "val"), AstLitArg (NumberLiteral "int" "2")]
      [AstRep "int"] Nothing
    rhs = AstClosure "updatable" "current" [] [] body (Just [AstRep "int"]) Nothing

compileCorpus :: Either String JvmProgram
compileCorpus = jvmCompileModules [libDoc, mainDoc] "Main.main" []

reportStr :: EmitVerifyReport -> String
reportStr r = "OK " ++ show (evrClasses r) ++ " " ++ show (evrStackMap r) ++ " " ++ show (evrBytes r)

writeProgram :: FilePath -> JvmProgram -> IO ()
writeProgram dir prog = forM_ (jvmClasses prog) $ \(name, bytes) -> do
  let path = dir </> name ++ ".class"
  createDirectoryIfMissing True (takeDirectory path)
  BS.writeFile path bytes

readProgram :: FilePath -> IO [(String, BS.ByteString)]
readProgram dir = do
  rels <- walk ""
  mapM (\rel -> do
    bytes <- BS.readFile (dir </> rel)
    return (dropExtension rel, bytes)) rels
  where
    walk rel = do
      let full = if null rel then dir else dir </> rel
      entries <- listDirectory full
      fmap concat (mapM (\e -> do
        let relE = if null rel then e else rel </> e
        isFile <- doesFileExist (dir </> relE)
        if isFile then return [relE] else walk relE) entries)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["emit", dir] -> case compileCorpus of
      Left err -> failWith err
      Right prog -> case verifyEmittedClasses (jvmMainClass prog) (jvmClasses prog) of
        Left err -> failWith err
        Right rep -> do
          writeProgram dir prog
          putStrLn (reportStr rep)
    ["verify", dir, mainName] -> do
      pairs <- readProgram dir
      case verifyEmittedClasses mainName pairs of
        Left err -> failWith err
        Right rep -> putStrLn (reportStr rep)
    ["assemble", dir, mainName, out] -> do
      pairs <- readProgram dir
      case jvmAssembleJar (JvmProgram mainName pairs) of
        Left err -> failWith err
        Right jar -> BS.writeFile out jar >> putStrLn ("OK " ++ show (BS.length jar))
    _ -> failWith "usage: harness emit|verify|assemble"
"""


def _ghc() -> str | None:
    """Resolve pinned GHC 9.14: ``PINNED_GHC``, ``PATH``, known store."""
    env = os.environ.get("PINNED_GHC")
    if env and Path(env).is_file():
        return env
    found = shutil.which("ghc")
    if found:
        return found
    known = Path(
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc")
    if known.is_file():
        return str(known)
    return None


def _java() -> Path | None:
    """Resolve Temurin 25 ``java`` via ``JAVA_HOME`` or ``PATH``."""
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        java = Path(java_home) / "bin" / "java"
        if java.is_file():
            return java
    found = shutil.which("java")
    if found:
        return Path(found)
    return None


def _run(argv, cwd, timeout=120, env=None):
    return subprocess.run(
        argv, cwd=str(cwd), capture_output=True, text=True,
        timeout=timeout, env=env)


def _fingerprint() -> str:
    """Source hash keying the cached harness binary to its inputs."""
    probe = hashlib.sha256()
    for path in (GATE, LOWER):
        probe.update(path.read_bytes())
    probe.update(HARNESS_MAIN.encode("utf-8"))
    return probe.hexdigest()[:16]


class _BinaryCache:
    """Build the driver harness once per source fingerprint."""

    harness = None
    build_stderr = ""

    @classmethod
    def ensure(cls):
        if cls.harness is not None:
            return True
        ghc = _ghc()
        if ghc is None:
            return False
        cache = (Path(tempfile.gettempdir()) / "w149-phase-b1-driver"
                 / _fingerprint())
        harness_bin = cache / "bin" / "emit-verify-harness"
        if not harness_bin.is_file():
            shutil.rmtree(cache, ignore_errors=True)
            (cache / "obj").mkdir(parents=True)
            (cache / "bin").mkdir(parents=True)
            (cache / "src").mkdir(parents=True)
            (cache / "src" / "Main.hs").write_text(
                HARNESS_MAIN, encoding="utf-8")
            proc = _run(
                [ghc, "--make", "-O1", *REQUIRED_GHC_FLAGS,
                 "-hide-all-packages",
                 "-package", "base", "-package", "bytestring",
                 "-package", "containers", "-package", "directory",
                 "-package", "filepath",
                 "-inative-hs/mstg", "-inative-hs/codegen",
                 "-inative-hs/jstg",
                 str(cache / "src" / "Main.hs"),
                 "-outputdir", str(cache / "obj"),
                 "-o", str(harness_bin)],
                cwd=ROOT, timeout=600)
            cls.build_stderr = proc.stderr[-3000:]
            assert proc.returncode == 0, (
                "harness build failed:\n" + cls.build_stderr)
        cls.harness = harness_bin
        return True


def _harness(*args: str, cwd):
    """Run the harness; return the completed process."""
    assert _BinaryCache.harness is not None
    return _run([str(_BinaryCache.harness), *args], cwd=cwd)


def _emit(work: Path) -> subprocess.CompletedProcess:
    out = work / "classes"
    return _harness("emit", str(out), cwd=work)


def _class_files(work: Path) -> list[Path]:
    return sorted((work / "classes").rglob("*.class"))


class DriverFilesPresent(unittest.TestCase):
    """Deliverable presence, explicit exports, Note discipline, wiring."""

    def test_deliverables_exist(self) -> None:
        self.assertTrue(GATE.is_file(), "missing gate: " + str(GATE))
        self.assertTrue(LOWER.is_file(), "missing lowering: " + str(LOWER))

    def test_module_headers_and_export_lists(self) -> None:
        text = GATE.read_text(encoding="utf-8")
        self.assertIn("module JvmEmitVerify", text)
        head, _, _ = text.partition(" where")
        self.assertIn("(", head, "explicit export list required")
        for name in ("EmitVerifyReport", "emitClassMinor",
                     "emitClassMajor", "verifyEmittedClasses"):
            self.assertIn(name, head, "export list must carry: " + name)
        self.assertIn("module MstgToJvmClass", LOWER.read_text(encoding="utf-8"))

    def test_note_defined_once_and_referenced(self) -> None:
        text = GATE.read_text(encoding="utf-8")
        self.assertIn("Note [Emitted-Class Verification Gate]", text)
        self.assertEqual(
            len(re.findall(r"-- Note \[", text)),
            1,
            "gate must define the Note exactly once")
        lower = LOWER.read_text(encoding="utf-8")
        total = (text.count("See Note [Emitted-Class Verification Gate]")
                 + lower.count("See Note [Emitted-Class Verification Gate]"))
        self.assertGreaterEqual(
            total, 6, "Note must be referenced from the gate and its caller")

    def test_assembler_consumes_the_gate(self) -> None:
        lower = LOWER.read_text(encoding="utf-8")
        self.assertIn("import qualified JvmEmitVerify", lower)
        self.assertIn("verifyEmittedClasses", lower,
                      "jvmAssembleJar must run the emission gate")

    def test_gate_stays_dependency_free(self) -> None:
        text = GATE.read_text(encoding="utf-8")
        for token in ("System.Process", "System.IO", "readProcess",
                      "createProcess", "getArgs", "getEnv"):
            self.assertNotIn(token, text, "gate must stay pure: " + token)
        for line in text.splitlines():
            self.assertFalse(
                line.startswith("import System."),
                "gate imports no System modules: " + line)

    def test_gate_lint_clean(self) -> None:
        sys.path.insert(0, str(ROOT / "scripts"))
        try:
            import lint_ghc_quality as lint
        finally:
            sys.path.remove(str(ROOT / "scripts"))
        findings, _ = lint.lint_roots([GATE])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_lowerer_edit_adds_no_lint_debt(self) -> None:
        """The gate wiring adds no finding the HEAD tree lacks.

        unified-w155 intentionally removes exactly one HEAD finding:
        the caller's single-file-unresolvable ``See Note [Emitted-Class
        Verification Gate]`` (the note keeps its single home in
        ``JvmEmitVerify.hs``; the w155 triad pins that removal). The
        comparison therefore forbids every addition and allows only
        that single removal, so it stays green both before the slice
        commits (delta is exactly the intended removal) and after
        (delta is empty).
        """
        sys.path.insert(0, str(ROOT / "scripts"))
        try:
            import lint_ghc_quality as lint
        finally:
            sys.path.remove(str(ROOT / "scripts"))
        head = _run(["git", "show", "HEAD:" + str(
            LOWER.relative_to(ROOT))], cwd=ROOT)
        self.assertEqual(head.returncode, 0, head.stderr[-500:])
        with tempfile.TemporaryDirectory(prefix="w149-lint-") as tmp:
            base = Path(tmp) / "MstgToJvmClass.hs"
            base.write_text(head.stdout, encoding="utf-8")
            old, _ = lint.lint_roots([base])
            new, _ = lint.lint_roots([GATE, LOWER])
            shape = lambda fs: sorted(
                (f["rule"], f["name"]) for f in fs
                if Path(f["path"]).name == "MstgToJvmClass.hs")
            old_count, new_count = Counter(shape(old)), Counter(shape(new))
            self.assertEqual(
                dict(new_count - old_count), {},
                "gate wiring must add no lint debt")
            removed = old_count - new_count
            self.assertLessEqual(
                set(removed.elements()),
                {("note-dangling", "Emitted-Class Verification Gate")},
                "only the intended gate-See removal may disappear")
            self.assertEqual(
                sum(removed.values()), len(removed),
                "the intended removal is exactly one finding")


class DriverRegression(unittest.TestCase):
    """Regression: the exact pre-slice gaps now fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _BinaryCache.ensure():
            raise unittest.SkipTest("no GHC: driver run deferred")

    def _emit_ok(self, work: Path):
        proc = _emit(work)
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        return work / "classes"

    def test_corrupt_closure_magic_refused_at_assembly(self) -> None:
        """Regression: a magic-corrupted closure subclass used to pack."""
        with tempfile.TemporaryDirectory(prefix="w149-reg-") as tmp:
            work = Path(tmp)
            cls = self._emit_ok(work)
            target = cls / "bridge" / "Main" / "main$Thunk.class"
            self.assertTrue(target.is_file())
            data = bytearray(target.read_bytes())
            data[0:4] = b"\x00\x00\x00\x00"
            target.write_bytes(bytes(data))
            proc = _harness("assemble", str(cls), "bridge/Main",
                            str(work / "bad.jar"), cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("emit-verify", proc.stderr)
            self.assertIn("bad magic", proc.stderr)
            self.assertIn("bridge/Main/main$Thunk", proc.stderr)

    def test_truncated_thunk_refused(self) -> None:
        """Regression: a truncated cross-module thunk used to pack."""
        with tempfile.TemporaryDirectory(prefix="w149-reg-") as tmp:
            work = Path(tmp)
            cls = self._emit_ok(work)
            target = cls / "bridge" / "Lib" / "val$Thunk.class"
            target.write_bytes(target.read_bytes()[:9])
            proc = _harness("verify", str(cls), "bridge/Main", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("too short", proc.stderr)
            self.assertIn("bridge/Lib/val$Thunk", proc.stderr)

    def test_wrong_major_runtime_class_refused(self) -> None:
        """Regression: a wrong-major runtime class used to assemble."""
        with tempfile.TemporaryDirectory(prefix="w149-reg-") as tmp:
            work = Path(tmp)
            cls = self._emit_ok(work)
            target = cls / "bridge" / "rt" / "Fun.class"
            data = bytearray(target.read_bytes())
            data[6:8] = b"\x00\x41"
            target.write_bytes(bytes(data))
            proc = _harness("assemble", str(cls), "bridge/Main",
                            str(work / "bad.jar"), cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad version", proc.stderr)
            self.assertIn("bridge/rt/Fun", proc.stderr)


class DriverPositive(unittest.TestCase):
    """Positive (+): real multi-module lowering verifies and runs."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _BinaryCache.ensure():
            raise unittest.SkipTest("no GHC: driver run deferred")

    def test_emit_reports_gate_over_real_lowering(self) -> None:
        """Positive (+): the gate clears the Lib+Main closure program."""
        with tempfile.TemporaryDirectory(prefix="w149-pos-") as tmp:
            work = Path(tmp)
            proc = _emit(work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            match = re.fullmatch(r"OK (\d+) (\d+) (\d+)\n?", proc.stdout)
            self.assertIsNotNone(match, "report shape: " + proc.stdout)
            assert match is not None
            self.assertEqual(int(match.group(1)), len(_class_files(work)))
            self.assertGreaterEqual(int(match.group(2)), 1)

    def test_closure_subclasses_emitted_per_module(self) -> None:
        """Positive (+): each module materializes its own CAF thunk."""
        with tempfile.TemporaryDirectory(prefix="w149-pos-") as tmp:
            work = Path(tmp)
            proc = _emit(work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            cls = work / "classes"
            for rel in ("bridge/Main.class", "bridge/Lib.class",
                        "bridge/Main/main$Thunk.class",
                        "bridge/Lib/val$Thunk.class"):
                self.assertTrue((cls / rel).is_file(), "missing: " + rel)

    def test_every_class_is_v69(self) -> None:
        """Positive (+): magic plus minor/major on every emitted class."""
        with tempfile.TemporaryDirectory(prefix="w149-pos-") as tmp:
            work = Path(tmp)
            proc = _emit(work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            files = _class_files(work)
            self.assertGreaterEqual(len(files), 4)
            for path in files:
                data = path.read_bytes()
                self.assertGreaterEqual(len(data), 10, str(path))
                self.assertEqual(data[0:4], b"\xca\xfe\xba\xbe", str(path))
                self.assertEqual(data[4:8], b"\x00\x00\x00\x45", str(path))

    def test_jar_assembles_nonempty(self) -> None:
        """Positive (+): the gated assembly produces a nonempty jar."""
        with tempfile.TemporaryDirectory(prefix="w149-pos-") as tmp:
            work = Path(tmp)
            self.assertEqual(_emit(work).returncode, 0)
            jar = work / "out.jar"
            proc = _harness("assemble", str(work / "classes"),
                            "bridge/Main", str(jar), cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertTrue(jar.is_file())
            self.assertGreater(jar.stat().st_size, 0)

    def test_hotspot_runs_loose_classes_with_strict_verify(self) -> None:
        """Positive (+): Temurin 25 runs the program under -Xverify:all."""
        java = _java()
        if java is None:
            self.skipTest("no java: HotSpot probe deferred")
        with tempfile.TemporaryDirectory(prefix="w149-pos-") as tmp:
            work = Path(tmp)
            self.assertEqual(_emit(work).returncode, 0)
            proc = _run([str(java), "-Xverify:all", "-cp",
                         str(work / "classes"), "bridge.Main"], cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout, "42\n")

    def test_hotspot_runs_assembled_jar_with_strict_verify(self) -> None:
        """Positive (+): the gated jar executes under -Xverify:all."""
        java = _java()
        if java is None:
            self.skipTest("no java: HotSpot probe deferred")
        with tempfile.TemporaryDirectory(prefix="w149-pos-") as tmp:
            work = Path(tmp)
            self.assertEqual(_emit(work).returncode, 0)
            jar = work / "out.jar"
            asm = _harness("assemble", str(work / "classes"),
                           "bridge/Main", str(jar), cwd=work)
            self.assertEqual(asm.returncode, 0, asm.stderr[-1000:])
            proc = _run([str(java), "-Xverify:all", "-jar", str(jar)],
                        cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout, "42\n")

    def test_emit_is_deterministic(self) -> None:
        """Positive (+): two emissions of the corpus agree byte for byte."""
        with tempfile.TemporaryDirectory(prefix="w149-pos-") as tmp:
            work = Path(tmp)
            first = work / "first"
            second = work / "second"
            self.assertEqual(
                _harness("emit", str(first), cwd=work).returncode, 0)
            self.assertEqual(
                _harness("emit", str(second), cwd=work).returncode, 0)
            old = sorted((first).rglob("*.class"))
            self.assertGreater(len(old), 0)
            for path in old:
                rel = path.relative_to(first)
                self.assertTrue(
                    (second / rel).is_file(), "missing: " + str(rel))
                self.assertEqual(
                    path.read_bytes(), (second / rel).read_bytes(),
                    "nondeterministic: " + str(rel))


class DriverNegative(unittest.TestCase):
    """Negative (-): corrupt programs and argv fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _BinaryCache.ensure():
            raise unittest.SkipTest("no GHC: driver run deferred")

    def test_empty_program_refused(self) -> None:
        """Negative (-): a program with no classes refuses."""
        with tempfile.TemporaryDirectory(prefix="w149-neg-") as tmp:
            work = Path(tmp)
            empty = work / "empty"
            empty.mkdir()
            proc = _harness("verify", str(empty), "bridge/Main", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("empty program", proc.stderr)

    def test_missing_main_refused(self) -> None:
        """Negative (-): a main class absent from the program refuses."""
        with tempfile.TemporaryDirectory(prefix="w149-neg-") as tmp:
            work = Path(tmp)
            self.assertEqual(_emit(work).returncode, 0)
            proc = _harness("verify", str(work / "classes"),
                            "bridge/Nope", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("missing", proc.stderr)
            self.assertIn("bridge/Nope", proc.stderr)

    def test_bad_magic_refused(self) -> None:
        """Negative (-): zeroed magic refuses at verify and assemble."""
        with tempfile.TemporaryDirectory(prefix="w149-neg-") as tmp:
            work = Path(tmp)
            self.assertEqual(_emit(work).returncode, 0)
            target = work / "classes" / "bridge" / "Main.class"
            data = bytearray(target.read_bytes())
            data[0:4] = b"\x00\x00\x00\x00"
            target.write_bytes(bytes(data))
            for cmd in (["verify", str(work / "classes"), "bridge/Main"],
                        ["assemble", str(work / "classes"),
                         "bridge/Main", str(work / "bad.jar")]):
                proc = _harness(*cmd, cwd=work)
                self.assertNotEqual(proc.returncode, 0, repr(cmd))
                self.assertIn("emit-verify", proc.stderr)
                self.assertIn("bad magic", proc.stderr)

    def test_bad_minor_refused(self) -> None:
        """Negative (-): a nonzero minor version refuses."""
        with tempfile.TemporaryDirectory(prefix="w149-neg-") as tmp:
            work = Path(tmp)
            self.assertEqual(_emit(work).returncode, 0)
            target = work / "classes" / "bridge" / "Lib.class"
            data = bytearray(target.read_bytes())
            data[4:6] = b"\x00\x01"
            target.write_bytes(bytes(data))
            proc = _harness("verify", str(work / "classes"),
                            "bridge/Main", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad version", proc.stderr)
            self.assertIn("bridge/Lib", proc.stderr)

    def test_bad_major_refused(self) -> None:
        """Negative (-): a non-69 major version refuses."""
        with tempfile.TemporaryDirectory(prefix="w149-neg-") as tmp:
            work = Path(tmp)
            self.assertEqual(_emit(work).returncode, 0)
            target = work / "classes" / "bridge" / "Main.class"
            data = bytearray(target.read_bytes())
            data[6:8] = b"\x00\x41"
            target.write_bytes(bytes(data))
            proc = _harness("verify", str(work / "classes"),
                            "bridge/Main", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad version", proc.stderr)
            self.assertIn("bridge/Main", proc.stderr)

    def test_truncated_class_refused(self) -> None:
        """Negative (-): a 9-byte class file refuses as too short."""
        with tempfile.TemporaryDirectory(prefix="w149-neg-") as tmp:
            work = Path(tmp)
            self.assertEqual(_emit(work).returncode, 0)
            target = work / "classes" / "bridge" / "Main.class"
            target.write_bytes(target.read_bytes()[:9])
            proc = _harness("verify", str(work / "classes"),
                            "bridge/Main", cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("too short", proc.stderr)


if __name__ == "__main__":
    unittest.main()
