# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM bitstream writer guards (w184-06).

Subject (owned files ``native-hs/llvm/`` only): ``Bitstream.hs``
(writer) and ``BitcodeLinter.hs`` (linter).

Defects (regression legs R1-R8): the writer silently mis-encoded
several malformed inputs instead of refusing loudly.

* R1: array element types were not emitted inline in
  ``DEFINE_ABBREV`` bodies. The reader (``parseOps``) and the LLVM
  bitcode format require the element encoding inline after the array
  marker (one count slot), but the pre-fix writer dropped it and
  instead demanded a separate trailing operand -- a form the reader
  misparses (it consumes the trailing operand's encoding as the
  inline element, then reads past the body). The pre-fix tree even
  rejects the natural trailing-array form outright, so abbreviated
  arrays were unusable; the fixed tree emits the element encoding
  inline (the R1 probe leg parses the body and requires the inline
  element plus a clean ``END_BLOCK``).
* R2-R4/R7: ``enterBlock`` with width ``0``, ``defineAbbrev`` with an
  ``OpFixed 99`` field, ``emitBits`` with width ``70`` and ``emitVBR``
  with width ``65`` were silently accepted even though the reader
  (``checkWidth``/``checkFieldWidth``/``readBits``/``readVBR``) rejects
  every one of them, so the writer emitted streams no reader accepts.
  The pre-fix tree emits garbage (R legs observe no refusal); the
  fixed tree refuses loudly at emission time.
* R5: ``runBW`` silently dropped unclosed blocks (the parent bits kept
  in ``fParent`` were discarded and only the inner content returned).
  The pre-fix tree returns bytes; the fixed tree refuses loudly.
* R6: ``emitRawBytes``/``appendBytes`` silently zero-padded unaligned
  bit positions, corrupting the stream. The pre-fix tree pads; the
  fixed tree refuses loudly.
* R8: ``defineAbbrev [OpLit 1, OpArray (OpArray ...), OpFixed 3]``
  passed the pre-fix position check and was silently accepted (the
  nested element could only fail obscurely at emit time). The fixed
  tree refuses at define time, mirroring the reader's parse-time
  refusal.

Positive (+) legs: both owned modules compile ``-Wall -Werror``
clean under the full strict flag set; the self-authored probe
(hand-built modules only, never canonical kernels) runs green; a
valid hand-built module encodes, thaws back to itself and re-encodes
byte-identically; the same module is lint-clean; ``emitVBR 300 6``
still decodes to ``300`` and nested ``enterBlock`` widths ``2/3/4``
still encode; the pre-existing ``MbLlvmBitstreamB3Check`` oracle
stays green against the tightened writer; emitted ``.bc`` passes
``llvm-bcanalyzer`` / ``opt -passes=verify`` / ``llvm-dis``
round-trip with re-verification (offline fallback when the tools are
absent: ``BC`` magic plus a non-trivial size, documented here).

Negative (-) legs: an empty ``phi`` is refused by the linter; a
truncated ``.bc`` and a bad magic are refused by the reader; a
truncated ``.bc`` is rejected by ``opt``.

No ``benchmarks/suite`` source is read, no kernel is hand-emitted, and
no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).

``BitcodeLinter.hs`` audit outcome: no defect found. Its scope,
dominance, terminator, prototype, cast and malformed-shape checks are
total (``indexList``/``lastMay``/``snocView`` from ``LlvmBitcodeAst``,
no partial Prelude) and strict-clean; its behavior is pinned by probe
legs P3/N1 rather than changed.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = ["Bitstream.hs", "BitcodeLinter.hs"]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 abbrev array element emitted inline",
    "R2 enterBlock width 0 refused",
    "R3 defineAbbrev fixed width 99 refused",
    "R4 emitBits width 70 refused",
    "R5 unclosed block refused at runBW",
    "R6 unaligned raw bytes refused",
    "R7 emitVBR width 65 refused",
    "R8 nested array abbrev refused",
    "P1 valid module thaw round-trips",
    "P2 re-encode is byte-identical",
    "P3 valid module is lint-clean",
    "P4 emitVBR 300 boundary groups decode",
    "P5 nested blocks encode with valid widths",
    "N1 empty phi refused by linter",
    "N2 truncated bitcode refused by reader",
    "N3 bad magic refused by reader",
]

PROBE_BCS = [
    "good-w184.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W184 probe: bitstream writer guards over hand-built inputs only.
module Main (main) where

import Bitstream
import qualified BitstreamReader as BR
import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

ti64 :: LlvmType
ti64 = TyInt 64

wAdd :: LlvmFunc
wAdd = LlvmFunc "w184_add" LExternal VDefault CCC ti64
  [(ti64, []), (ti64, [])] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] ti64 (ValArg 0) (ValArg 1)
    , IRet (Just (ti64, ValTmp 0)) ]])

wCounter :: LlvmGlobal
wCounter = LlvmGlobal "w184_counter" LInternal VDefault False ti64
  (Just (ConstInt ti64 7)) Nothing Nothing UANone []

wMod :: LlvmModule
wMod = LlvmModule "" "" "w184-bitstream" [wCounter] [] [wAdd] False

badPhi :: LlvmModule
badPhi = LlvmModule "" "" "w184-bad" [] []
  [ LlvmFunc "bad" LExternal VDefault CCC (TyInt 32) [((TyInt 32), [])]
      [] [] Nothing Nothing UANone Nothing
      (Just [ LlvmBlock "entry" [IBr "merge"]
            , LlvmBlock "merge"
                [ IPhi (TyInt 32) []
                , IRet (Just ((TyInt 32), ValArg 0)) ]])
  ] False

-- | True when running the writer program raises instead of emitting.
refused :: BW () -> IO Bool
refused prog = do
  outcome <- try (evaluate (BS.length (runBW prog)))
    :: IO (Either SomeException Int)
  case outcome of
    Left _ -> pure True
    Right _ -> pure False

-- | A total expectation inside the manual parse below.
expectParse :: Bool -> String -> Either String ()
expectParse True _ = Right ()
expectParse False msg = Left msg

-- | True when a @DEFINE_ABBREV [OpLit 9, OpArray (OpFixed 8)]@ body
-- carries the array element encoding inline after the array marker
-- (element @isLit=0@, @enc=1@ (fixed), width @vbr5=8@), followed by a
-- clean @END_BLOCK@ and no trailing bits.
arrayElementInline :: ByteString -> Bool
arrayElementInline bs = case runParse bs of
  Right () -> True
  _ -> False
  where
    runParse :: ByteString -> Either String ()
    runParse raw = do
      (code, c1) <- BR.readBits 2 (BR.cursorFromByteString raw)
      expectParse (code == 1) "no enter"
      (_, c2) <- BR.readVBR 8 c1
      (_, c3) <- BR.readVBR 4 c2
      let c4 = BR.alignTo32 c3
      (_, c5) <- BR.readBits 32 c4
      (dcode, c6) <- BR.readBits 2 c5
      expectParse (dcode == 2) "no define"
      (nops, c7) <- BR.readVBR 5 c6
      expectParse (nops == 2) "bad nops"
      (isLit1, c8) <- BR.readBits 1 c7
      expectParse (isLit1 == 1) "no lit"
      (v, c9) <- BR.readVBR 8 c8
      expectParse (v == 9) "bad code"
      (isArr, c10) <- BR.readBits 1 c9
      expectParse (isArr == 0) "no array"
      (enc, c11) <- BR.readBits 3 c10
      expectParse (enc == 3) "bad enc"
      (eLit, c12) <- BR.readBits 1 c11
      (eEnc, c13) <- BR.readBits 3 c12
      (w, c14) <- BR.readVBR 5 c13
      expectParse (eLit == 0 && eEnc == 1 && w == 8) "element not inline"
      (ecode, c15) <- BR.readBits 2 c14
      expectParse (ecode == 0) "no end"
      let c16 = BR.alignTo32 c15
      expectParse (BR.cursorAtEnd c16) "trailing"

arrayAbbrevBytes :: ByteString
arrayAbbrevBytes = runBW $ do
  enterBlock 8 2
  _aid <- defineAbbrev [OpLit 9, OpArray (OpFixed 8)]
  exitBlock

-- | The R1 bytes when the writer accepts the definition; 'Nothing'
-- when the writer refuses it (the pre-fix tree rejects the trailing
-- array at define time, so there are no bytes to parse).
arrayAbbrevAttempt :: IO (Maybe ByteString)
arrayAbbrevAttempt = do
  outcome <- try (evaluate arrayAbbrevBytes)
    :: IO (Either SomeException ByteString)
  case outcome of
    Left _ -> pure Nothing
    Right bs -> pure (Just bs)

vbrRoundTrip :: Bool
vbrRoundTrip =
  -- @300@ needs two 6-bit groups (12 bits); the byte flush pads the
  -- buffer to 16 bits, so the cursor must sit exactly at bit 12.
  case BR.readVBR 6 (BR.cursorFromByteString (runBW (emitVBR 300 6))) of
    Right (v, c) -> v == 300 && BR.cursorPos c == 12
    Left _ -> False

nestedWidthsOk :: Bool
nestedWidthsOk =
  let bs = runBW $ do
        emitMagic
        enterBlock 8 2
        enterBlock 17 3
        emitUnabbrev 1 [2]
        exitBlock
        exitBlock
  in BS.length bs > 4 && BS.take 4 bs == BS.pack [0x42, 0x43, 0xC0, 0xDE]

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("R1 abbrev array element emitted inline", do
      attempt <- arrayAbbrevAttempt
      pure (case attempt of
        Just bs -> arrayElementInline bs
        Nothing -> False))
  , ("R2 enterBlock width 0 refused",
      refused (enterBlock 8 0 >> exitBlock))
  , ("R3 defineAbbrev fixed width 99 refused",
      refused (enterBlock 8 2
                >> defineAbbrev [OpLit 4, OpFixed 99]
                >> exitBlock))
  , ("R4 emitBits width 70 refused",
      refused (emitBits 0 70))
  , ("R5 unclosed block refused at runBW",
      refused (emitMagic >> enterBlock 8 2))
  , ("R6 unaligned raw bytes refused",
      refused (emitBits 1 1 >> emitRawBytes (BS.pack [65])))
  , ("R7 emitVBR width 65 refused",
      refused (emitVBR 5 65))
  , ("R8 nested array abbrev refused",
      refused (enterBlock 8 2
                >> defineAbbrev [ OpLit 1
                                , OpArray (OpArray (OpFixed 3))
                                , OpFixed 3 ]
                >> exitBlock))
  , ("P1 valid module thaw round-trips",
      pure (thawBitcode (encodeModule wMod) == Right wMod))
  , ("P2 re-encode is byte-identical",
      pure (case thawBitcode (encodeModule wMod) of
        Right m -> encodeModule m == encodeModule wMod
        Left _ -> False))
  , ("P3 valid module is lint-clean",
      pure (null (lintModule wMod)))
  , ("P4 emitVBR 300 boundary groups decode",
      pure vbrRoundTrip)
  , ("P5 nested blocks encode with valid widths",
      pure nestedWidthsOk)
  , ("N1 empty phi refused by linter",
      pure (not (null (lintModule badPhi))))
  , ("N2 truncated bitcode refused by reader",
      pure (case thawBitcode
                  (BS.take (BS.length full `div` 2) full) of
        Left _ -> True
        Right _ -> False))
  , ("N3 bad magic refused by reader",
      pure (case thawBitcode (BS.pack [0, 1, 2, 3]) of
        Left _ -> True
        Right _ -> False))
  ]
  where
    full :: ByteString
    full = encodeModule wMod

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do
      hPutStrLn stderr "usage: w184-probe OUTDIR"
      exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "good-w184.bc") (encodeModule wMod)
  if and results then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    cands.extend(
        sorted(_glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise unittest.SkipTest("no pinned GHC 9.14 oracle on PATH")
    return cands[0]


def _llvm_bin() -> Path | None:
    env = os.environ.get("LLVM_BIN")
    if env and Path(env).is_dir():
        return Path(env)
    cands = sorted(_glob.glob("/nix/store/*-llvm-21.1.8/bin"))
    for cand in cands:
        if all((Path(cand) / t).is_file()
               for t in ("llvm-bcanalyzer", "opt", "llvm-dis")):
            return Path(cand)
    return None


def _tool(name: str, llvm_bin: Path | None) -> str | None:
    if llvm_bin is not None:
        cand = llvm_bin / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    found = shutil.which(name)
    return found


def _run(argv: list[str], cwd: Path, timeout_s: int,
         extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd), env=env)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def _ghc_build(ghc: str, srcs: list[str], objdir: Path,
               binary: Path | None) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + ["-outputdir", str(objdir),
                                    "-inative-hs/llvm", "--make"]
            + srcs)
    if binary is not None:
        argv += ["-o", str(binary)]
    return _run(argv, ROOT, BUILD_TIMEOUT)


class MbW184LlvmBitstreamTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED + ["LlvmBitcodeWriterCheck.hs",
                             "MbLlvmBitstreamB3Check.hs"]:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.llvm_bin = _llvm_bin()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w184-llvm-bitstream-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w184-probe"
        cls.b3_bin = cls.work / "bin" / "b3-check"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        env: dict[str, str] = {}
        if cls.llvm_bin is not None:
            env["LLVM_BIN"] = str(cls.llvm_bin)
        # Compile every Haskell entry point strict-clean. A failure
        # here errors the suite loudly instead of masking the legs.
        builds = [
            ("probe", ["probe/Main.hs"], cls.probe_bin),
            ("b3-check", ["native-hs/llvm/MbLlvmBitstreamB3Check.hs"],
             cls.b3_bin),
        ]
        for tag, srcs, binary in builds:
            objdir = cls.work / ("obj-" + tag)
            objdir.mkdir(parents=True, exist_ok=True)
            proc = _ghc_build(
                cls.ghc,
                [str(cls.work / s) if s.startswith("probe/") else s
                 for s in srcs],
                objdir, binary)
            assert proc.returncode == 0, (
                "%s build failed strict-clean:\n%s"
                % (tag, (proc.stdout or b"").decode("utf-8",
                                                    "replace")[-4000:]))
        cls.bc_dir = cls.work / "bc"
        cls.bc_dir.mkdir(parents=True, exist_ok=True)
        cls.probe_proc = _run([str(cls.probe_bin), str(cls.bc_dir)],
                              ROOT, RUN_TIMEOUT, env)
        cls.probe_out = (cls.probe_proc.stdout or b"").decode("utf-8",
                                                              "replace")
        for name in PROBE_BCS:
            assert (cls.bc_dir / name).is_file(), (
                "probe did not emit %s:\n%s" % (name, cls.probe_out[-2000:]))
        cls.b3_work = cls.work / "b3-work"
        cls.b3_work.mkdir(parents=True, exist_ok=True)
        cls.b3_proc = _run(
            [str(cls.b3_bin)], ROOT, RUN_TIMEOUT,
            {**env, "MB_B3_BITSTREAM_WORKDIR": str(cls.b3_work)})
        cls.b3_out = (cls.b3_proc.stdout or b"").decode("utf-8",
                                                       "replace")

    def test_01_owned_modules_strict_clean(self) -> None:
        """Both owned modules compile -Wall -Werror clean standalone."""
        objdir = self.work / "obj-owned"
        objdir.mkdir(parents=True, exist_ok=True)
        for name in OWNED:
            proc = _ghc_build(self.ghc, ["native-hs/llvm/" + name],
                              objdir, None)
            self.assertEqual(
                proc.returncode, 0,
                "%s is not strict-clean:\n%s" % (
                    name, (proc.stdout or b"").decode("utf-8",
                                                      "replace")[-4000:]))

    def test_02_probe_legs_green(self) -> None:
        """The self-authored probe runs green: every R/P/N leg passes."""
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_03_existing_bitstream_check_green(self) -> None:
        """MbLlvmBitstreamB3Check stays green (contract)."""
        self.assertEqual(
            self.b3_proc.returncode, 0,
            "MbLlvmBitstreamB3Check failed:\n%s" % self.b3_out[-4000:])
        self.assertNotIn("FAIL ", self.b3_out)

    def test_04_oracles_verify_bitcode(self) -> None:
        """Emitted .bc verifies externally (offline magic check fallback)."""
        bcanalyzer = _tool("llvm-bcanalyzer", self.llvm_bin)
        opt = _tool("opt", self.llvm_bin)
        dis = _tool("llvm-dis", self.llvm_bin)
        for name in PROBE_BCS:
            with self.subTest(bc=name):
                data = (self.bc_dir / name).read_bytes()
                self.assertTrue(data.startswith(b"BC\xc0\xde"),
                                "%s has a bad bitcode signature" % name)
                self.assertGreater(len(data), 32,
                                   "%s is suspiciously small" % name)
                if bcanalyzer is None or opt is None or dis is None:
                    self.skipTest(
                        "documented offline check for %s: no LLVM 21 "
                        "oracle tools on PATH (magic + size asserted, "
                        "lint-clean asserted by probe leg P3)" % name)
                proc = _run([bcanalyzer, str(self.bc_dir / name)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "bcanalyzer refused %s" % name)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(self.bc_dir / name)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused %s" % name)
                ll = self.bc_dir / (name + ".ll")
                proc = _run([dis, str(self.bc_dir / name), "-o", str(ll)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "llvm-dis refused %s" % name)
                text = ll.read_text(encoding="utf-8", errors="replace")
                self.assertIn("define ", text)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(ll)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused round-tripped %s" % name)

    def test_05_negative_truncated_refused(self) -> None:
        """A truncated .bc is rejected by opt (no silent acceptance)."""
        opt = _tool("opt", self.llvm_bin)
        if opt is None:
            self.skipTest("no opt oracle on PATH for the refusal leg")
        full = (self.bc_dir / "good-w184.bc").read_bytes()
        cut = self.work / "cut.bc"
        cut.write_bytes(full[:max(1, len(full) // 4)])
        proc = _run([opt, "-passes=verify", "-o", os.devnull, str(cut)],
                    ROOT, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            "opt accepted truncated bitcode")

    def test_06_regression_markers_present(self) -> None:
        """The w184 writer guards are present in the owned source."""
        src = (LLVM / "Bitstream.hs").read_text(encoding="utf-8")
        for marker in (
                "B3-W184",
                "element type follows inline",
                "emitOp e",
                "bad abbrev width",
                "bad VBR group width",
                "bad bit width",
                "bad abbrev field width",
                "byte alignment",
                "unclosed block",
                "nested arrays are not supported",
                "blob inside array is not supported"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_07_no_partial_prelude(self) -> None:
        """No partial Prelude remains in the owned files (INV-QUAL-004)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|!!|read)\b")
        for name in OWNED:
            with self.subTest(module=name):
                hits = []
                for num, line in enumerate(
                        (LLVM / name).read_text(
                            encoding="utf-8").splitlines(), 1):
                    code = line.split("--", 1)[0]
                    for found in banned.finditer(code):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])


if __name__ == "__main__":
    unittest.main()

