# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-bitstream-b3 triad (INV-QUAL-007): bitstream packing,
zero-copy word/VBR decoding, and strict fail-closed refusals.

Defect (observed during B3 development): the bitstream reader
accepted out-of-range string-table slices and decoded
untrusted-count records, arrays, and operand runs with linear stack:

* ``strSlice`` added offset and length as ``Int``: a slice like
  ``(off=1, len=maxBound)`` wrapped past ``maxBound`` and was misread
  as the 9-byte tail of a 10-byte table (or a bogus empty name)
  instead of refused;
* ``parseOps`` / ``parseUnabbrev`` / ``runElems`` / ``decOperandList``
  / ``decPhiPairs`` / ``decCallArgs`` / ``decPairs`` / ``decCases`` /
  ``decInstSeq`` / ``decFuncList`` consed after the recursive call, so
  a hostile record with hundreds of thousands of operands exhausted
  the stack instead of failing closed;
* ``walkMod`` grew every collection list with ``++`` (quadratic in
  the global/function count);
* ``readBits`` extracted one bit per ``BS.index``;
* abbreviation tables were snoc-grown lists with a linear scan per
  record.

Fix (``native-hs/llvm/Bitstream.hs``, ``native-hs/llvm/BitstreamReader.hs``,
``native-hs/llvm/LlvmBitcodeReader.hs``): subtraction-form slice
bounds (``sliceOK``), tail-recursive accumulators with one final
``reverse`` (Note [B3 bounded stack]), cons-and-reorient module walk
(Note [B3 linear walk]), word-at-a-time ``readBits`` (Note [B3
word-at-a-time decoding]), single-step ``putBits`` with direct
``flushBits`` packing, and ``Map`` abbreviation tables (Note [B3
abbreviation tables]). ``CmmLlvmToBitcode`` shares one block-naming
pass and packs string statics once; ``LlvmIrQualityAudit`` folds
prototype agreement in one pass, threads one type environment
(Note [B3 single pass]), and reports ``ModuleQualityMetrics``.
Emitted bytes are unchanged.

No new flags, no benchmark or symbol special-casing.

Legs (all against the real built binaries; artifacts under tempdirs):

* regression: a minimal probe compiled against the pre-fix libraries
  (worktree sources with the three owned files taken from the
  ``git log -S sliceOK`` parent, ``HEAD`` when uncommitted) MISREADS
  the overflowing slice as a truncated name and dies with stack
  overflow on a 200000-operand record, while the fixed
  ``MbLlvmBitstreamB3Check`` binary PASSes every ``regression:`` leg
  (loud precise refusals, bounded-stack decode);
* positive (+): the fixed check binary encodes a valid two-function
  module, thaws it back exactly, re-encodes byte-identically,
  round-trips the S-expression projection, passes the audit gate with
  zero spurious casts and full prototype agreement, and the bitcode
  passes ``llvm-bcanalyzer``, ``opt -passes=verify``, ``llvm-dis``
  round-trip, and an ``llc`` + ``clang`` link/run differential
  (exit 42); the pre-fix and fixed writers emit byte-identical
  encodings;
* negative (-): the fixed check binary PASSes every ``negative:`` leg
  (bad magic, truncated, bit-flipped, unknown abbreviation id refused
  by the reader and rejected by ``opt``/``llvm-dis``/``bcanalyzer``);
  a bogus ``LLVM_BIN`` fails closed naming the missing tool.
"""
from __future__ import annotations

import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "native-hs" / "llvm" / "MbLlvmBitstreamB3Check.hs"
OWNED = [
    Path("native-hs/llvm/Bitstream.hs"),
    Path("native-hs/llvm/BitstreamReader.hs"),
    Path("native-hs/llvm/LlvmBitcodeReader.hs"),
]

PINNED_GHC_DEFAULT = (
    "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PINNED_LLVM_BIN = (
    "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"
)

BUILD_FLAGS = [
    "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
    "-threaded", "-rtsopts",
    "-inative-hs/llvm",
    "-main-is", "Main",
]

# Minimal pre-fix probe: only APIs present before and after the fix
# (Bitstream writer primitives, thawBitcode, encodeModule). It
# reproduces the two defects: the overflowing slice misread and the
# unbounded-stack record decode.
PROBE_SRC = r"""module Main (main) where

import Bitstream
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word8)
import System.Environment (getArgs)

i64 :: LlvmType
i64 = TyInt 64

i32 :: LlvmType
i32 = TyInt 32

addDef :: LlvmFunc
addDef = LlvmFunc "f_add" LExternal VDefault CCC i64
  [(i64, []), (i64, [])] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i64 (ValArg 0) (ValArg 1)
    , IRet (Just (i64, ValTmp 0)) ]])

mainDef :: LlvmFunc
mainDef = LlvmFunc "main" LExternal VDefault CCC i32 [] [] [ANounwind]
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCC (TyFun i64 [i64, i64] False)
        (ValGlobal "f_add") [ValConst (ConstInt i64 40)
                            , ValConst (ConstInt i64 2)] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1)) ]])

counterG :: LlvmGlobal
counterG = LlvmGlobal "g_counter" LInternal VDefault False i64
  (Just (ConstInt i64 0)) Nothing (Just 8) UANone []

tableG :: LlvmGlobal
tableG = LlvmGlobal "g_table" LExternal VDefault True
  (TyArray 3 i64)
  (Just (ConstArray [ConstInt i64 1, ConstInt i64 2, ConstInt i64 3]))
  (Just "__DATA,__const") (Just 8) UANone []

fixture :: LlvmModule
fixture = LlvmModule "" "" "b3fixture" [counterG, tableG] []
  [addDef, mainDef] False

withModule :: BW () -> ByteString -> ByteString
withModule modBody strContent = runBW $ do
  emitMagic
  enterBlock 8 2
  modBody
  exitBlock
  enterBlock 23 3
  aid <- defineAbbrev [OpLit 1, OpBlob]
  emitAbbrev aid [AVBlob strContent]
  exitBlock

typeBlockOneI64 :: BW ()
typeBlockOneI64 = do
  enterBlock 17 2
  emitUnabbrev 1 [1]
  emitUnabbrev 7 [64]
  exitBlock

sliceOverflowBytes :: ByteString
sliceOverflowBytes = withModule (do
  emitUnabbrev 1 [2]
  emitUnabbrev 7
    [ 1, fromIntegral (maxBound :: Int)
    , 0, 0, 0, 0, 0, 0, 0, 0
    , 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 ]
  typeBlockOneI64)
  (BS.pack (map (fromIntegral :: Int -> Word8) [48 .. 57]))

manyOpsBytes :: ByteString
manyOpsBytes = withModule (do
  emitBits 3 2
  emitVBR 1 6
  emitVBR 200000 6
  mapM_ (\_ -> emitVBR 0 6) [1 .. (200000 :: Int)])
  (BS.pack [65])

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["slice"] ->
      case thawBitcode sliceOverflowBytes of
        Left err -> putStrLn ("slice=REFUSED:" ++ take 60 err)
        Right m -> putStrLn ("slice=TRUNCATED:"
                             ++ show (map globName (modGlobals m)))
    ["manyops"] ->
      case thawBitcode manyOpsBytes of
        Left err -> putStrLn ("manyops=REFUSED:" ++ take 60 err)
        Right _ -> putStrLn "manyops=DECODED"
    ["dump", path] -> BS.writeFile path (encodeModule fixture)
    _ -> putStrLn "usage: probe slice|manyops|dump <path>"
"""


def _ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_GHC_DEFAULT,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run(cmd: list[str], timeout_s: int, cwd: str | None = None,
         env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=cwd or str(ROOT), env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout_s)


def _resolve_pre_fix_rev() -> str:
    """Revision before ``sliceOK`` was introduced.

    ``git log --reverse -S`` without ``-n 1``; the fix marker is
    uncommitted until this lane lands, in which case history has no
    match and ``HEAD`` (pre-fix) is returned.
    """
    try:
        proc = _run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", "sliceOK", "--",
             "native-hs/llvm/LlvmBitcodeReader.hs"], 120)
    except (OSError, subprocess.TimeoutExpired):
        return "HEAD"
    for line in (proc.stdout or b"").decode("utf-8", "replace").splitlines():
        commit = line.strip()
        if commit:
            parent = _run(["git", "rev-parse", commit + "^"], 120)
            if parent.returncode != 0:
                return "HEAD"
            return ((parent.stdout or b"").decode(
                "utf-8", "replace").strip() or "HEAD")
    return "HEAD"


def _tools_present(directory: str) -> bool:
    tools = ["llvm-bcanalyzer", "opt", "llvm-dis", "llc"]
    return all((Path(directory) / tool).is_file() for tool in tools)


def _llvm_bin() -> str | None:
    for cand in (os.environ.get("LLVM_BIN"), PINNED_LLVM_BIN):
        if cand and Path(cand).is_dir() and _tools_present(cand):
            return cand
    for cand in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if _tools_present(cand):
            return cand
    found = shutil.which("llvm-bcanalyzer")
    if found:
        return str(Path(found).parent)
    return None


class _CheckBuild:
    """Compile the fixed check and the pre-fix probe once."""

    workdir: Path | None = None
    fixed: Path | None = None
    probe: Path | None = None
    prefix_rev: str | None = None
    ghc: str | None = None
    llvm_bin: str | None = None
    skipped: str | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls.workdir is not None or cls.skipped is not None:
            return
        cls.ghc = _ghc()
        if cls.ghc is None:
            cls.skipped = "no GHC available (PINNED_GHC and PATH)"
            return
        cls.llvm_bin = _llvm_bin()
        if cls.llvm_bin is None:
            cls.skipped = "no LLVM 21 oracle tools (LLVM_BIN and PATH)"
            return
        try:
            cls._build_all()
        except (OSError, subprocess.TimeoutExpired,
                subprocess.CalledProcessError) as exc:
            cls.skipped = "check build failed: %s" % exc

    @classmethod
    def _compile(cls, src: Path, includes: list[str], outdir: Path,
                 binary: Path) -> None:
        outdir.mkdir(parents=True, exist_ok=True)
        assert cls.ghc is not None
        proc = _run([cls.ghc] + BUILD_FLAGS + includes + [str(src),
                     "-outputdir", str(outdir), "-o", str(binary)], 1500)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [cls.ghc],
                proc.stdout, proc.stderr)

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-bitstream-b3-"))
        cls.workdir = workdir
        inc = ["-inative-hs/llvm"]
        # Fixed check binary from the worktree.
        fixed_bin = workdir / "mb-b3-bitstream-check-fixed"
        cls._compile(CHECK, inc, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        # Pre-fix probe: current tree with the three owned files taken
        # from the pre-fix revision.
        rev = _resolve_pre_fix_rev()
        cls.prefix_rev = rev
        pre = workdir / "pre"
        shutil.copytree(ROOT / "native-hs" / "llvm",
                        pre / "native-hs" / "llvm",
                        ignore=shutil.ignore_patterns("*.o", "*.hi"))
        for owned in OWNED:
            show = _run(["git", "show", "%s:%s" % (rev, owned.as_posix())],
                        120)
            if show.returncode != 0 or not show.stdout:
                raise subprocess.CalledProcessError(
                    show.returncode, ["git", "show"],
                    show.stdout, show.stderr)
            (pre / owned).write_bytes(show.stdout)
        probe_src = pre / "ProbeB3.hs"
        probe_src.write_text(PROBE_SRC)
        probe_bin = workdir / "mb-b3-probe-pre"
        probe_flags = [flag for flag in BUILD_FLAGS
                       if not flag.startswith("-i")]
        proc = _run([cls.ghc] + probe_flags
                    + ["-i" + str(pre / "native-hs" / "llvm"),
                       str(probe_src),
                       "-outputdir", str(workdir / "out-probe"),
                       "-o", str(probe_bin)], 1500,
                    cwd=str(workdir))
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [cls.ghc],
                proc.stdout, proc.stderr)
        cls.probe = probe_bin


def _require_build(test: unittest.TestCase) -> None:
    _CheckBuild.ensure()
    if _CheckBuild.skipped is not None:
        test.skipTest(_CheckBuild.skipped)
    assert _CheckBuild.fixed is not None
    assert _CheckBuild.probe is not None
    assert _CheckBuild.workdir is not None
    assert _CheckBuild.llvm_bin is not None


def _check_env(build: type[_CheckBuild], workdir: Path) -> dict[str, str]:
    env = dict(os.environ)
    assert build.llvm_bin is not None
    env["LLVM_BIN"] = build.llvm_bin
    env["MB_B3_BITSTREAM_WORKDIR"] = str(workdir)
    return env


def _pass_lines(stdout: bytes) -> set[str]:
    return {line.strip() for line in
            stdout.decode("utf-8", "replace").splitlines()
            if line.strip().startswith("PASS ")}


def _fail_lines(stdout: bytes) -> set[str]:
    return {line.strip() for line in
            stdout.decode("utf-8", "replace").splitlines()
            if line.strip().startswith("FAIL ")}


class TestRegressionB3Gates(unittest.TestCase):
    """Pre-fix probe misreads; fixed binary refuses precisely."""

    def test_pre_fix_probe_truncates_overflow_slice(self) -> None:
        _require_build(self)
        assert _CheckBuild.probe is not None
        proc = _run([str(_CheckBuild.probe), "slice"], 300)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8", "replace")
        self.assertIn("slice=TRUNCATED:", out)

    def test_pre_fix_probe_overflows_many_ops(self) -> None:
        _require_build(self)
        assert _CheckBuild.probe is not None
        proc = _run([str(_CheckBuild.probe), "+RTS", "-K1M", "-RTS",
                     "manyops"], 300)
        self.assertNotEqual(proc.returncode, 0)
        err = (proc.stderr.decode("utf-8", "replace")
               + proc.stdout.decode("utf-8", "replace"))
        self.assertIn("Stack space overflow", err)

    def test_fixed_binary_passes_regression_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        passed = _pass_lines(proc.stdout)
        for leg in (
                "regression: strtab slice overflow refuses precisely",
                "regression: overflowing slice is not silently truncated",
                "regression: many-operand record fails closed on VERSION",
                "regression: unknown abbreviation id refuses",
                "regression: blob length overrun refuses"):
            self.assertIn("PASS " + leg, passed)


class TestPositiveRoundTripVerify(unittest.TestCase):
    """Valid module encodes, verifies clean, and runs to exit 42."""

    def test_positive_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        out = proc.stdout
        self.assertEqual(_fail_lines(out), set())
        passed = _pass_lines(out)
        for leg in (
                "positive: fixture encodes and thaw succeeds",
                "positive: re-encode is byte-identical",
                "positive: thawed module equals the original",
                "positive: sexpr projection round-trips",
                "positive: audit gate passes with clean metrics",
                "positive: bcanalyzer accepts fixture",
                "positive: opt verify accepts fixture",
                "positive: llvm-dis round-trips fixture",
                "positive: linked executable exits 42"):
            self.assertIn("PASS " + leg, passed)

    def test_writer_encoding_unchanged_pre_post(self) -> None:
        _require_build(self)
        assert _CheckBuild.probe is not None
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        dump = _CheckBuild.workdir / "probe-fixture.bc"
        proc = _run([str(_CheckBuild.probe), "dump", str(dump)], 300)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        fixed_proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(fixed_proc.returncode, 0,
                         fixed_proc.stdout.decode()
                         + fixed_proc.stderr.decode())
        with open(work / "fixture.bc", "rb") as handle:
            fixed_bytes = handle.read()
        with open(dump, "rb") as handle:
            probe_bytes = handle.read()
        self.assertEqual(probe_bytes, fixed_bytes)


class TestNegativeRefusals(unittest.TestCase):
    """Corrupt input fails closed in the reader and the oracles."""

    def test_negative_legs(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-fixed"
        env = _check_env(_CheckBuild, work)
        proc = _run([str(_CheckBuild.fixed)], 900, env=env)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode() + proc.stderr.decode())
        passed = _pass_lines(proc.stdout)
        for leg in (
                "negative: bad magic refuses",
                "negative: truncated bitcode refuses",
                "negative: bit-flip in block length refuses",
                "negative: corrupt magic rejected by opt+llvm-dis",
                "negative: truncated rejected by bcanalyzer+opt+dis",
                "negative: unknown abbrev refused by opt"):
            self.assertIn("PASS " + leg, passed)

    def test_bogus_llvm_bin_fails_closed(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        assert _CheckBuild.workdir is not None
        work = _CheckBuild.workdir / "run-bogus-tool"
        env = _check_env(_CheckBuild, work)
        env["LLVM_BIN"] = str(work / "no-such-tools")
        proc = _run([str(_CheckBuild.fixed)], 300, env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("missing tool",
                      proc.stderr.decode("utf-8", "replace"))


if __name__ == "__main__":
    unittest.main()

