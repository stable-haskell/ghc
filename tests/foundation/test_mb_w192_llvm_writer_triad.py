# SPDX-License-Identifier: Apache-2.0
"""P0 mb hardening triad: LLVM bitcode writer fail-closed gates (w192-05).

Defect (fixed in this slice, owned files ``native-hs/llvm/`` only):
several malformed inputs slipped through the bitcode serializer silently
instead of failing closed:

* symbol names containing NUL bytes (``"a\\0b"``) were interned into the
  string table and emitted; only the empty name was refused;
* attribute alignments outside LLVM's rule (non-positive or
  non-power-of-two ``AAlign``) were encoded verbatim;
* functions with duplicate block names were emitted with the label map
  collapsed onto one entry;
* ``Bitstream`` accepted record/abbreviation emission with no open block,
  ``OpVBR`` widths 0-1 at abbreviation-definition time, and fixed-width
  field values that do not fit their declared width (silent truncation);
* the linter never inspected symbol names, so empty or NUL-bearing
  global/function/alias names linted clean.

Fix (same owned files): each shape above fails closed deterministically
(``werr``/``error`` at emission, ``LintMalformed`` in the linter), and
every ``foldl'`` use in the touched modules goes through
``import qualified Data.List (foldl')`` + ``Data.List.foldl'`` so both
GHC 9.8.4 and 9.14 compile ``-Wall -Werror`` clean.

Triad layout (INV-QUAL-007), all on self-authored in-memory fixtures
(never the canonical kernels, INV-TEST-004):

* regression: the exact reproducers below refuse post-fix and emit (or
  lint clean) on the pre-fix tree;
* positive (+): a minimal valid module emits deterministically
  (byte-identical re-emission, ``BC`` magic), lints clean, and passes
  ``llvm-bcanalyzer`` / ``opt -passes=verify`` / ``llvm-dis`` when those
  tools are on PATH;
* negative (-): pre-existing refusal gates (bad VBR/bit widths, exit
  with no open block, unclosed block, empty names, bad alignments) still
  fail closed, deterministically across repeated runs.

Pre-fix observation (this session, probes against the unmodified HEAD
tree: every regression scenario below printed EMITTED / ISSUES 0)::

    EMITTED <n>   (w-null-name, w-bad-attr-align, w-dup-blocks,
                   b-top-record, b-top-abbrev, b-vbr01-abbrev,
                   b-trunc, b-array-trunc)
    ISSUES 0      (l-empty-global, l-null-global, l-null-func, l-null-alias)
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 120


def run_capture(argv: list[str], timeout_s: int,
                cwd: Path | None = None) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout_s,
                              cwd=str(cwd) if cwd else None)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def decode(out: bytes | None) -> str:
    return (out or b"").decode("utf-8", "replace")


def find_ghc_any() -> str:
    """Any GHC on PATH, else the pinned 9.14 oracle (writer probe is 9.8-safe)."""
    which = shutil.which("ghc")
    if which:
        return which
    pinned = find_ghc_914()
    if pinned is not None:
        return pinned
    raise AssertionError("no GHC on PATH for the writer probe build")


def find_ghc_914() -> str | None:
    """Pinned GHC 9.14 oracle, or None (linter probe needs the full dep tree)."""
    env = os.environ.get("PINNED_GHC")
    if env:
        return env
    import glob as _glob
    cands = sorted(_glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    if cands:
        return cands[0]
    which = shutil.which("ghc")
    if which:
        proc = run_capture([which, "--version"], 60)
        if "9.14" in decode(proc.stdout):
            return which
    return None


def llvm_tool(name: str) -> str | None:
    bindir = os.environ.get("LLVM_BIN")
    if bindir:
        cand = Path(bindir) / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


# The writer/bitstream probe drives Bitstream + LlvmBitcodeWriter only, so
# it builds on both GHC 9.8.4 and 9.14. ``probe SCENARIO OUTDIR`` prints
# ``EMITTED <checksum>`` (exit 0) or ``REFUSED <message>`` (exit 1).
WPROBE_SRC = r"""
module Main (main) where

import Bitstream
import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

i32 :: LlvmType
i32 = TyInt 32

intConst :: Integer -> LlvmConst
intConst n = ConstInt i32 n

baseGlobal :: String -> LlvmGlobal
baseGlobal n = LlvmGlobal
  { globName = n
  , globLinkage = LExternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i32
  , globInit = Just (intConst 7)
  , globSection = Nothing
  , globAlign = Nothing
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

ret0Block :: String -> LlvmBlock
ret0Block n = LlvmBlock n [IRet (Just (i32, ValConst (intConst 0)))]

baseFunc :: String -> LlvmFunc
baseFunc n = LlvmFunc
  { funName = n
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = i32
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [ret0Block "entry"]
  }

baseMod :: LlvmModule
baseMod = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = ""
  , modGlobals = [baseGlobal "g"]
  , modAliases = []
  , modFuncs = [baseFunc "main"]
  , modThinLtoSummary = False
  }

checksum :: BS.ByteString -> IO Int
checksum bs = evaluate (BS.foldl' (\acc w -> acc + fromIntegral w) 0 bs)

runEmit :: BS.ByteString -> IO ()
runEmit bs = do
  r <- try (checksum bs) :: IO (Either SomeException Int)
  case r of
    Left err -> do
      putStrLn ("REFUSED " ++ show err)
      exitWith (ExitFailure 1)
    Right n -> putStrLn ("EMITTED " ++ show n)

scenario :: String -> String -> IO ()
scenario want out = case want of
  "positive" -> do
    r <- try (checksum (encodeModule baseMod)) :: IO (Either SomeException Int)
    case r of
      Left err -> do
        putStrLn ("REFUSED " ++ show err)
        exitWith (ExitFailure 1)
      Right n -> do
        BS.writeFile (out ++ "/valid.bc") (encodeModule baseMod)
        putStrLn ("EMITTED " ++ show n)
  "w-empty-name" ->
    runEmit (encodeModule (baseMod { modGlobals = [baseGlobal ""] }))
  "w-null-name" ->
    runEmit (encodeModule (baseMod { modGlobals = [baseGlobal "a\0b"] }))
  "w-bad-align" ->
    runEmit (encodeModule
      (baseMod { modGlobals = [(baseGlobal "g") { globAlign = Just 3 }] }))
  "w-bad-attr-align" ->
    runEmit (encodeModule
      (baseMod { modGlobals = [(baseGlobal "g") { globAttrs = [AAlign 0] }] }))
  "w-dup-blocks" ->
    runEmit (encodeModule
      (baseMod { modFuncs = [(baseFunc "dupf")
        { funBody = Just [ret0Block "entry"
                         , LlvmBlock "entry" [IRet Nothing]] }] }))
  "b-top-record" ->
    runEmit (runBW (emitUnabbrev 1 [2]))
  "b-top-abbrev" ->
    runEmit (runBW (defineAbbrev [OpLit 9, OpVBR 6] >> emitBits 0 8))
  "b-bad-vbr" ->
    runEmit (runBW (emitVBR 5 1))
  "b-bad-width" ->
    runEmit (runBW (emitBits 1 70))
  "b-exit-empty" ->
    runEmit (runBW exitBlock)
  "b-unclosed" ->
    runEmit (runBW (enterBlock 8 2))
  "b-vbr01-abbrev" ->
    runEmit (runBW (enterBlock 8 2
                    >> defineAbbrev [OpLit 9, OpVBR 1]
                    >> emitBits 0 2
                    >> exitBlock))
  "b-trunc" ->
    runEmit (runBW (do
      enterBlock 8 2
      aid <- defineAbbrev [OpLit 9, OpFixed 3]
      emitAbbrev aid [AVWord 9]
      exitBlock))
  "b-array-trunc" ->
    runEmit (runBW (do
      enterBlock 8 2
      aid <- defineAbbrev [OpLit 9, OpArray (OpFixed 3)]
      emitAbbrev aid [AVArray [0, 8]]
      exitBlock))
  _ -> do
    hPutStrLn stderr ("unknown scenario: " ++ want)
    exitWith (ExitFailure 2)

main :: IO ()
main = do
  args <- getArgs
  (want, out) <- case args of
    [s, o] -> pure (s, o)
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR"
      exitWith (ExitFailure 2)
  scenario want out
"""

# The linter probe drives BitcodeLinter (whose dependency tree needs the
# pinned GHC 9.14); it prints ``ISSUES <n>`` plus one line per issue.
LPROBE_SRC = r"""
module Main (main) where

import BitcodeLinter (lintModule)
import Control.Exception (SomeException, evaluate, try)
import LlvmBitcodeAst
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

i32 :: LlvmType
i32 = TyInt 32

intConst :: Integer -> LlvmConst
intConst n = ConstInt i32 n

baseGlobal :: String -> LlvmGlobal
baseGlobal n = LlvmGlobal
  { globName = n
  , globLinkage = LExternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i32
  , globInit = Just (intConst 7)
  , globSection = Nothing
  , globAlign = Nothing
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

ret0Block :: String -> LlvmBlock
ret0Block n = LlvmBlock n [IRet (Just (i32, ValConst (intConst 0)))]

baseFunc :: String -> LlvmFunc
baseFunc n = LlvmFunc
  { funName = n
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = i32
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [ret0Block "entry"]
  }

baseMod :: LlvmModule
baseMod = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = ""
  , modGlobals = [baseGlobal "g"]
  , modAliases = []
  , modFuncs = [baseFunc "main"]
  , modThinLtoSummary = False
  }

baseAlias :: String -> String -> LlvmAlias
baseAlias n target = LlvmAlias
  { aliasName = n
  , aliasLinkage = LExternal
  , aliasVisibility = VDefault
  , aliasType = i32
  , aliasTarget = target
  , aliasUnnamedAddr = UANone
  }

report :: LlvmModule -> IO ()
report m = do
  r <- try (evaluate (length (lintModule m))) :: IO (Either SomeException Int)
  case r of
    Left err -> do
      putStrLn ("REFUSED " ++ show err)
      exitWith (ExitFailure 1)
    Right n -> do
      putStrLn ("ISSUES " ++ show n)
      mapM_ (putStrLn . show) (lintModule m)

scenario :: String -> IO ()
scenario want = case want of
  "l-clean" -> report baseMod
  "l-empty-global" ->
    report (baseMod { modGlobals = [baseGlobal ""] })
  "l-null-global" ->
    report (baseMod { modGlobals = [baseGlobal "x\0y"] })
  "l-null-func" ->
    report (baseMod { modFuncs = [baseFunc "f\0"] })
  "l-null-alias" ->
    report (baseMod { modAliases = [baseAlias "a\0" "g"] })
  "l-bad-align" ->
    report (baseMod { modGlobals = [(baseGlobal "g") { globAlign = Just 3 }] })
  _ -> do
    hPutStrLn stderr ("unknown scenario: " ++ want)
    exitWith (ExitFailure 2)

main :: IO ()
main = do
  args <- getArgs
  want <- case args of
    [s, _o] -> pure s
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR"
      exitWith (ExitFailure 2)
  scenario want
"""


_WPROBE_BIN: str | None = None
_WPROBE_DIR: str | None = None
_LPROBE_BIN: str | None = None
_LPROBE_DIR: str | None = None


def build_probe(test: unittest.TestCase, ghc: str, src_text: str, tag: str,
                extra_inc: list[str] | None = None) -> tuple[str, str]:
    test.assertTrue(LLVM.is_dir(), "missing native-hs/llvm (sparse checkout?)")
    work = tempfile.mkdtemp(prefix="mb-w192-%s-" % tag)
    src = Path(work) / "Probe.hs"
    src.write_text(src_text, encoding="utf-8")
    objdir = Path(work) / "build"
    objdir.mkdir()
    binary = Path(work) / "probe"
    incs = ["-inative-hs/llvm"] + (extra_inc or [])
    proc = run_capture(
        [ghc, "-Wall", "-Werror"] + incs + ["--make", str(src),
         "-outputdir", str(objdir), "-o", str(binary)],
        BUILD_TIMEOUT, cwd=ROOT)
    test.assertEqual(
        proc.returncode, 0,
        "%s probe must be -Wall -Werror clean:\n%s"
        % (tag, decode(proc.stderr)[-3000:]))
    return str(binary), work


def ensure_wprobe(test: unittest.TestCase) -> tuple[str, str]:
    global _WPROBE_BIN, _WPROBE_DIR
    if _WPROBE_BIN is None:
        _WPROBE_BIN, _WPROBE_DIR = build_probe(
            test, find_ghc_any(), WPROBE_SRC, "writer")
    return _WPROBE_BIN, _WPROBE_DIR


def ensure_lprobe(test: unittest.TestCase) -> tuple[str, str]:
    global _LPROBE_BIN, _LPROBE_DIR
    if _LPROBE_BIN is None:
        ghc = find_ghc_914()
        if ghc is None:
            test.skipTest("pinned GHC 9.14 unavailable: linter probe needs "
                          "the full LlvmCastEliminator dependency tree")
        assert ghc is not None
        _LPROBE_BIN, _LPROBE_DIR = build_probe(
            test, ghc, LPROBE_SRC, "linter")
    return _LPROBE_BIN, _LPROBE_DIR


def run_probe(test: unittest.TestCase, binary: str, work: str,
              scenario: str) -> subprocess.CompletedProcess:
    out = Path(work) / scenario
    out.mkdir(exist_ok=True)
    proc = run_capture([binary, scenario, str(out)], RUN_TIMEOUT)
    test.assertNotEqual(proc.returncode, 2,
                        "unknown scenario %r: %s" % (scenario, decode(proc.stderr)))
    return proc


def assert_refused(test: unittest.TestCase, proc: subprocess.CompletedProcess,
                   marker: str | None = None) -> str:
    body = decode(proc.stdout) + decode(proc.stderr)
    test.assertEqual(proc.returncode, 1,
                     "malformed input must fail closed (exit 1), got %d:\n%s"
                     % (proc.returncode, body[-2000:]))
    test.assertIn("REFUSED", body)
    if marker is not None:
        test.assertIn(marker, body)
    return body


def assert_refused_twice(test: unittest.TestCase, binary: str, work: str,
                         scenario: str, marker: str | None = None) -> None:
    first = assert_refused(test, run_probe(test, binary, work, scenario), marker)
    second = assert_refused(test, run_probe(test, binary, work, scenario), marker)
    test.assertEqual(first, second, "refusal must be deterministic")


class FixMarkerTest(unittest.TestCase):
    """The new fail-closed gates are present in the owned sources."""

    def test_markers_present(self) -> None:
        writer = (LLVM / "LlvmBitcodeWriter.hs").read_text(encoding="utf-8")
        stream = (LLVM / "Bitstream.hs").read_text(encoding="utf-8")
        linter = (LLVM / "BitcodeLinter.hs").read_text(encoding="utf-8")
        for path, text, markers in [
            ("LlvmBitcodeWriter.hs", writer,
             ["null byte in symbol name", "duplicate block",
              "invalid attribute alignment"]),
            ("Bitstream.hs", stream,
             ["no open block", "bad VBR abbrev field width",
              "does not fit"]),
            ("BitcodeLinter.hs", linter,
             ["empty symbol name", "null byte in symbol name"]),
        ]:
            for marker in markers:
                self.assertIn(marker, text,
                              "%s must contain gate %r" % (path, marker))
        for path, text in [("LlvmBitcodeWriter.hs", writer),
                           ("BitcodeLinter.hs", linter)]:
            self.assertIn("import qualified Data.List (foldl')", text,
                          "%s must use the qualified foldl' import" % path)
            self.assertNotRegex(text, r"(?m)^import Data\.List \(.*foldl'",
                                "%s must not import bare foldl'" % path)


class RegressionTest(unittest.TestCase):
    """Exact failing-first reproducers: refuse post-fix, emit pre-fix."""

    def test_null_symbol_name_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "w-null-name")
        assert_refused(self, proc, "null byte in symbol name")

    def test_bad_attr_alignment_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "w-bad-attr-align")
        assert_refused(self, proc, "invalid attribute alignment")

    def test_duplicate_blocks_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "w-dup-blocks")
        assert_refused(self, proc, "duplicate block")

    def test_top_level_record_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "b-top-record")
        assert_refused(self, proc, "no open block")

    def test_top_level_abbrev_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "b-top-abbrev")
        assert_refused(self, proc, "no open block")

    def test_vbr01_abbrev_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "b-vbr01-abbrev")
        assert_refused(self, proc, "bad VBR abbrev field width")

    def test_truncated_fixed_value_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "b-trunc")
        assert_refused(self, proc, "does not fit")

    def test_truncated_array_value_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "b-array-trunc")
        assert_refused(self, proc, "does not fit")

    def test_empty_global_name_linted(self) -> None:
        binary, work = ensure_lprobe(self)
        proc = run_probe(self, binary, work, "l-empty-global")
        body = decode(proc.stdout)
        self.assertEqual(proc.returncode, 0, body[-2000:])
        self.assertIn("ISSUES ", body)
        count = int(body.split("ISSUES ")[1].split()[0])
        self.assertGreater(count, 0, "empty global name must be reported")
        self.assertIn("LintMalformed", body)

    def test_null_global_name_linted(self) -> None:
        binary, work = ensure_lprobe(self)
        proc = run_probe(self, binary, work, "l-null-global")
        body = decode(proc.stdout)
        self.assertEqual(proc.returncode, 0, body[-2000:])
        self.assertIn("LintMalformed", body)
        self.assertIn("null byte in symbol name", body)

    def test_null_func_name_linted(self) -> None:
        binary, work = ensure_lprobe(self)
        proc = run_probe(self, binary, work, "l-null-func")
        body = decode(proc.stdout)
        self.assertEqual(proc.returncode, 0, body[-2000:])
        self.assertIn("LintMalformed", body)

    def test_null_alias_name_linted(self) -> None:
        binary, work = ensure_lprobe(self)
        proc = run_probe(self, binary, work, "l-null-alias")
        body = decode(proc.stdout)
        self.assertEqual(proc.returncode, 0, body[-2000:])
        self.assertIn("LintMalformed", body)


class PositiveTest(unittest.TestCase):
    """Valid modules still emit deterministically and verify externally."""

    def test_valid_module_emits(self) -> None:
        binary, work = ensure_wprobe(self)
        proc = run_probe(self, binary, work, "positive")
        body = decode(proc.stdout)
        self.assertEqual(proc.returncode, 0, body[-2000:] + decode(proc.stderr))
        self.assertIn("EMITTED", body)
        bc = Path(work) / "positive" / "valid.bc"
        self.assertTrue(bc.is_file(), "valid.bc must be written")
        self.assertEqual(bc.read_bytes()[:4], BC_MAGIC)

    def test_emission_deterministic(self) -> None:
        binary, work = ensure_wprobe(self)
        self.assertEqual(run_probe(self, binary, work, "positive").returncode, 0)
        first = (Path(work) / "positive" / "valid.bc").read_bytes()
        out2 = Path(work) / "positive2"
        out2.mkdir(exist_ok=True)
        proc = run_capture([binary, "positive", str(out2)], RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0)
        second = (out2 / "valid.bc").read_bytes()
        self.assertEqual(first, second, "re-emission must be byte-identical")
        self.assertGreater(len(first), 16)

    def test_valid_module_lint_clean(self) -> None:
        binary, work = ensure_lprobe(self)
        proc = run_probe(self, binary, work, "l-clean")
        body = decode(proc.stdout)
        self.assertEqual(proc.returncode, 0, body[-2000:])
        self.assertIn("ISSUES 0", body)

    def test_bcanalyzer_accepts(self) -> None:
        tool = llvm_tool("llvm-bcanalyzer")
        if tool is None:
            self.skipTest("llvm-bcanalyzer not on PATH")
        assert tool is not None
        binary, work = ensure_wprobe(self)
        self.assertEqual(run_probe(self, binary, work, "positive").returncode, 0)
        bc = Path(work) / "positive" / "valid.bc"
        proc = run_capture([tool, str(bc)], RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         "bcanalyzer refused:\n%s" % decode(proc.stderr)[-2000:])

    def test_opt_verify_accepts(self) -> None:
        tool = llvm_tool("opt")
        if tool is None:
            self.skipTest("opt not on PATH")
        assert tool is not None
        binary, work = ensure_wprobe(self)
        self.assertEqual(run_probe(self, binary, work, "positive").returncode, 0)
        bc = Path(work) / "positive" / "valid.bc"
        proc = run_capture(
            [tool, "-passes=verify", str(bc), "-o", str(bc) + ".v.bc"],
            RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         "opt verify refused:\n%s" % decode(proc.stderr)[-2000:])

    def test_disassembles(self) -> None:
        tool = llvm_tool("llvm-dis")
        if tool is None:
            self.skipTest("llvm-dis not on PATH")
        assert tool is not None
        binary, work = ensure_wprobe(self)
        self.assertEqual(run_probe(self, binary, work, "positive").returncode, 0)
        bc = Path(work) / "positive" / "valid.bc"
        ll = Path(work) / "positive" / "valid.ll"
        proc = run_capture([tool, str(bc), "-o", str(ll)], RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         "llvm-dis refused:\n%s" % decode(proc.stderr)[-2000:])
        text = ll.read_text(encoding="utf-8", errors="replace")
        self.assertIn("ret i32 0", text)


class NegativeTest(unittest.TestCase):
    """Pre-existing gates still fail closed, deterministically."""

    def test_empty_name_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        assert_refused_twice(self, binary, work, "w-empty-name",
                             "empty global/function/alias names")

    def test_bad_alignment_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        assert_refused_twice(self, binary, work, "w-bad-align",
                             "invalid alignment")

    def test_bad_vbr_width_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        assert_refused_twice(self, binary, work, "b-bad-vbr",
                             "bad VBR group width")

    def test_bad_bit_width_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        assert_refused_twice(self, binary, work, "b-bad-width",
                             "bad bit width")

    def test_exit_without_block_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        assert_refused_twice(self, binary, work, "b-exit-empty", "no open block")

    def test_unclosed_block_refused(self) -> None:
        binary, work = ensure_wprobe(self)
        assert_refused_twice(self, binary, work, "b-unclosed", "unclosed block")

    def test_bad_linter_alignment_reported(self) -> None:
        binary, work = ensure_lprobe(self)
        first = run_probe(self, binary, work, "l-bad-align")
        second = run_probe(self, binary, work, "l-bad-align")
        for proc in (first, second):
            body = decode(proc.stdout)
            self.assertEqual(proc.returncode, 0, body[-2000:])
            self.assertIn("LintMalformed", body)
            self.assertIn("invalid alignment", body)
        self.assertEqual(decode(first.stdout), decode(second.stdout),
                         "linter output must be deterministic")

    def test_unknown_scenario_rejected(self) -> None:
        binary, work = ensure_wprobe(self)
        out = Path(work) / "bogus"
        out.mkdir(exist_ok=True)
        proc = run_capture([binary, "bogus-scenario", str(out)], RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 2)


if __name__ == "__main__":
    unittest.main()

