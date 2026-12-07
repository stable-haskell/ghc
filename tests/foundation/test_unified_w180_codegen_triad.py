# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified codegen ClassFileWriter edge hardening (w180).

Defects (from ``w179_09_classfile_edge`` WIP): ``emitOp`` resolved a missing
``BootstrapMethods`` slot with ``error`` (process abort instead of a module
refusal); the terminal-instruction check used partial ``last`` and the
StackMapTable slot lookup used partial ``(!!)`` (INV-QUAL-004); ``emitRun``
lowered dispatch labels to one dense ``tableswitch`` with no span bound, so
labels ``0`` and ``2^31-1`` would materialise a two-billion-row table before
the 65535-byte code limit could refuse it; ``emitMethodCode`` threaded
``opToItem`` through a pure ``foldl'`` so the new ``Either`` refusal could not
propagate.

Fix (``native-hs/codegen/ClassFileWriter.hs`` only): total ``reverse``
last-wins terminal check, total ``drop``-based slot lookup, ``Either``
``emitOp``/``opToItem`` with explicit inert dynamic-call arms in
``emitPlainOp``, up-front ``Integer`` dispatch-span bound (< 65536), and
``Either``-threaded item building, pinned by three ``Note`` blocks.

Regression (fails on pre-fix code): the missing-slot ``error`` abort, the
partial ``last``/``(!!)``/``maximum`` idioms, and the unbounded dispatch span
(two methods at labels ``0``/``70000`` are refused in milliseconds with
``tableswitch capacity`` instead of materialising a 70001-arm table).
Positive (+): wide local slots (slot 260, ``0xc4`` prefix), a branching
method with ``StackMapTable`` frames, ``goto_w``/conditional-trampoline
widening over a >32767-byte span, a 1500-entry constant-pool interning, and
byte-identical re-emission. All shape assertions read one named method's
own ``Code`` attribute through a minimal classfile parser in the probe:
whole-class substring scans are confounded by sibling methods (``run``
carries a ``tableswitch`` plus ``StackMapTable``), and the long-span
payloads push the ``int`` result the ``(Fiber)I`` descriptor returns (the
writer correctly refused the unbalanced draft with ``stack underflow``).
Negative (-): empty code, unterminated code,
non-admitted ``invokedynamic``, and out-of-range wide slots all refuse with
``Left`` diagnostics and no verifier-unchecked bytes.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WRITER_HS = ROOT / "native-hs" / "codegen" / "ClassFileWriter.hs"
PINNED_GHC = os.environ.get(
    "PINNED_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
)

HARNESS_HS = r"""module Main where

import qualified Data.ByteString as BS
import Control.Monad (unless, when)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified LinkMetadata as LM
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hPutStrLn, stderr)
import ClassFileWriter (writeCodeClass)
import FinishedMethod (FinishedMethod (..), FinishedOp (..), InfoKind (..), MethodInfo (..))

vIdent :: LM.Identity
vIdent = LM.Identity "binding" "main" "Probe" "probe" "v" Nothing Nothing

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

probeClass :: String
probeClass = "hs/main/Probe"

mkInfo :: Int -> String -> MethodInfo
mkInfo idx name = MethodInfo idx Function name 0 0 0 0 0 False

mkMethod :: String -> Int -> [MethodInfo] -> [FinishedOp] -> FinishedMethod
mkMethod name maxLocals infos code =
  FinishedMethod
    { fmBinding = vIdent
    , fmOwner = probeClass
    , fmName = name
    , fmDescriptor = "(Lghcjvm/rts/Fiber;)I"
    , fmDocHash = docHash
    , fmSrcHash = srcHash
    , fmMaxLocals = maxLocals
    , fmInfos = infos
    , fmCode = code
    }

baseMethod :: String -> Int -> [FinishedOp] -> FinishedMethod
baseMethod name idx code = mkMethod name 2 [mkInfo idx name] code

utf8Eq :: [Word8] -> String -> Bool
utf8Eq ws s = ws == map (fromIntegral . ord) s

u2at :: [Word8] -> Either String (Int, [Word8])
u2at (a : b : r) = Right (fromIntegral a * 256 + fromIntegral b, r)
u2at _ = Left "probe: truncated u2"

u4at :: [Word8] -> Either String (Int, [Word8])
u4at (a : b : c : d : r) =
  Right (fromIntegral a * 16777216 + fromIntegral b * 65536 + fromIntegral c * 256 + fromIntegral d, r)
u4at _ = Left "probe: truncated u4"

dropWs :: Int -> [Word8] -> Either String [Word8]
dropWs n ws
  | length ws < n = Left "probe: truncated section"
  | otherwise = Right (drop n ws)

-- Constant-pool Utf8 entries as (1-based index, bytes). Long/Double
-- occupy two slots; every other entry occupies one.
parseCP :: Int -> [Word8] -> Int -> [(Int, [Word8])] -> Either String ([(Int, [Word8])], [Word8])
parseCP 0 rest _ acc = Right (reverse acc, rest)
parseCP n (tag : rest) idx acc = case tag of
  1 -> do
    (len, r1) <- u2at rest
    _ <- dropWs len r1
    parseCP (n - 1) (drop len r1) (idx + 1) ((idx, take len r1) : acc)
  5 -> stepN 8 2
  6 -> stepN 8 2
  3 -> stepN 4 1
  4 -> stepN 4 1
  7 -> stepN 2 1
  8 -> stepN 2 1
  16 -> stepN 2 1
  19 -> stepN 2 1
  20 -> stepN 2 1
  9 -> stepN 4 1
  10 -> stepN 4 1
  11 -> stepN 4 1
  12 -> stepN 4 1
  17 -> stepN 4 1
  18 -> stepN 4 1
  15 -> stepN 3 1
  _ -> Left ("probe: bad constant pool tag: " ++ show tag)
  where
    stepN k adv = do
      r1 <- dropWs k rest
      parseCP (n - 1) r1 (idx + adv) acc
parseCP _ [] _ _ = Left "probe: truncated constant pool"

-- Attributes as (name bytes, body bytes).
parseAttrs :: [(Int, [Word8])] -> [Word8] -> Int -> Either String ([([Word8], [Word8])], [Word8])
parseAttrs _ bs 0 = Right ([], bs)
parseAttrs utf8s bs n = do
  (ni, r1) <- u2at bs
  (len, r2) <- u4at r1
  _ <- dropWs len r2
  (rest, r4) <- parseAttrs utf8s (drop len r2) (n - 1)
  case [t | (i, t) <- utf8s, i == ni] of
    (t : _) -> Right ((t, take len r2) : rest, r4)
    [] -> Left "probe: bad attribute name index"

-- A Code attribute body: sub-attribute name bytes plus raw code bytes.
parseCode :: [(Int, [Word8])] -> [Word8] -> Either String ([[Word8]], [Word8])
parseCode utf8s bs = do
  (_, r1) <- u2at bs
  (_, r2) <- u2at r1
  (clen, r3) <- u4at r2
  _ <- dropWs clen r3
  (exlen, r5) <- u2at (drop clen r3)
  _ <- dropWs (8 * exlen) r5
  (sac, r7) <- u2at (drop (8 * exlen) r5)
  (subs, _) <- parseAttrs utf8s r7 sac
  Right (map fst subs, take clen r3)

parseMember :: [(Int, [Word8])] -> [Word8] -> Either String ((Int, [([Word8], [Word8])]), [Word8])
parseMember utf8s bs = do
  (_, r1) <- u2at bs
  (ni, r2) <- u2at r1
  (_, r3) <- u2at r2
  (nac, r4) <- u2at r3
  (attrs, r5) <- parseAttrs utf8s r4 nac
  Right ((ni, attrs), r5)

skipMembers :: [(Int, [Word8])] -> [Word8] -> Int -> Either String [Word8]
skipMembers _ bs 0 = Right bs
skipMembers utf8s bs n = do
  (_, r1) <- parseMember utf8s bs
  skipMembers utf8s r1 (n - 1)

-- Method-scoped Code view: whole-class substring checks are confounded
-- by sibling methods (run carries a tableswitch plus StackMapTable),
-- so edge assertions read one named method's own Code attribute.
methodCodeInfo :: BS.ByteString -> String -> Either String ([[Word8]], [Word8])
methodCodeInfo clsBytes want = do
  let ws = BS.unpack clsBytes
  guardE (take 4 ws /= [0xca, 0xfe, 0xba, 0xbe]) (Left "probe: bad magic")
  (cpCount, r1) <- u2at (drop 8 ws)
  (utf8s, r2) <- parseCP (cpCount - 1) r1 1 []
  r3 <- dropWs 6 r2
  (icount, r4) <- u2at r3
  r5 <- dropWs (2 * icount) r4
  (fcount, r6) <- u2at r5
  r7 <- skipMembers utf8s r6 fcount
  (mcount, r8) <- u2at r7
  collect utf8s r8 mcount
  where
    guardE :: Bool -> Either String () -> Either String ()
    guardE cond act = if cond then act else Right ()
    collect _ _ 0 = Left ("probe: method not found: " ++ want)
    collect tabs mbs n = do
      ((ni, attrs), rest) <- parseMember tabs mbs
      case [t | (i, t) <- tabs, i == ni] of
        (t : _) | utf8Eq t want ->
          case [b | (an, b) <- attrs, utf8Eq an "Code"] of
            (cb : _) -> parseCode tabs cb
            [] -> Left ("probe: method without Code: " ++ want)
        _ -> collect tabs rest (n - 1)

expectRight :: String -> Either String a -> IO a
expectRight tag res = case res of
  Right v -> pure v
  Left msg -> die (tag ++ ": " ++ msg)

expectLeftIn :: String -> String -> Either String a -> IO ()
expectLeftIn tag needle res = case res of
  Left msg | needle `isInfixOf` msg -> putStrLn (tag ++ "_OK")
  Left msg -> die (tag ++ ": wrong diagnostic: " ++ msg)
  Right _ -> die (tag ++ ": unexpectedly succeeded")

payload :: [FinishedOp]
payload = concat (replicate 17000 [FLdcInt 1, FPop])

runMode :: String -> IO ()
runMode mode = case mode of
  "positive_wide" -> do
    let m = mkMethod "b0" 300 [mkInfo 0 "b0"]
          [FLoadWord 260, FStoreWord 260, FLdcInt 7, FIReturn]
    b1 <- expectRight "wide" (writeCodeClass probeClass [m])
    b2 <- expectRight "wide again" (writeCodeClass probeClass [m])
    unless (b1 == b2) (die "wide: nondeterministic emission")
    (attrs, code) <- expectRight "wide parse" (methodCodeInfo b1 "b0")
    unless (elem 0xc4 code) (die "wide: no wide prefix emitted")
    when (any (`utf8Eq` "StackMapTable") attrs) (die "wide: straight-line method carries frames")
    when (elem 0xc8 code) (die "wide: unexpected goto_w byte")
    putStrLn ("WIDE_OK:" ++ show (BS.length b1))
  "positive_branch" -> do
    let m = baseMethod "b0" 0
          [FLdcInt 0, FIfEq "done", FLdcInt 1, FPop, FLabel "done", FLdcInt 2, FIReturn]
    b1 <- expectRight "branch" (writeCodeClass probeClass [m])
    b2 <- expectRight "branch again" (writeCodeClass probeClass [m])
    unless (b1 == b2) (die "branch: nondeterministic emission")
    (attrs, code) <- expectRight "branch parse" (methodCodeInfo b1 "b0")
    unless (any (`utf8Eq` "StackMapTable") attrs) (die "branch: missing StackMapTable")
    when (elem 0xc8 code) (die "branch: unexpected goto_w byte")
    putStrLn ("BRANCH_OK:" ++ show (BS.length b1))
  "positive_gotow" -> do
    let m = baseMethod "b0" 0
          ([FLdcInt 0, FIfEq "mid", FGoto "end", FLabel "mid"] ++ payload ++ [FLabel "end", FLdcInt 0, FIReturn])
    b1 <- expectRight "gotow" (writeCodeClass probeClass [m])
    b2 <- expectRight "gotow again" (writeCodeClass probeClass [m])
    unless (b1 == b2) (die "gotow: nondeterministic emission")
    (attrs, code) <- expectRight "gotow parse" (methodCodeInfo b1 "b0")
    unless (elem 0xc8 code) (die "gotow: no goto_w emitted")
    unless (any (`utf8Eq` "StackMapTable") attrs) (die "gotow: missing StackMapTable")
    putStrLn ("GOTOW_OK:" ++ show (BS.length b1))
  "positive_condtramp" -> do
    let m = baseMethod "b0" 0
          ([FLdcInt 0, FIfNe "end"] ++ payload ++ [FLabel "end", FLdcInt 0, FIReturn])
    b1 <- expectRight "condtramp" (writeCodeClass probeClass [m])
    b2 <- expectRight "condtramp again" (writeCodeClass probeClass [m])
    unless (b1 == b2) (die "condtramp: nondeterministic emission")
    (_, code) <- expectRight "condtramp parse" (methodCodeInfo b1 "b0")
    unless (elem 0xc8 code) (die "condtramp: no trampoline emitted")
    putStrLn ("CONDTRAMP_OK:" ++ show (BS.length b1))
  "positive_pool" -> do
    let lits = concatMap (\v -> [FLdcInt v, FPop]) [1000 .. 2499]
        m = baseMethod "b0" 0 (lits ++ [FLdcInt 1, FIReturn])
    b1 <- expectRight "pool" (writeCodeClass probeClass [m])
    b2 <- expectRight "pool again" (writeCodeClass probeClass [m])
    unless (b1 == b2) (die "pool: nondeterministic emission")
    putStrLn ("POOL_OK:" ++ show (BS.length b1))
  "negative_empty" ->
    expectLeftIn "NEG_EMPTY" "method without code"
      (writeCodeClass probeClass [baseMethod "b0" 0 []])
  "negative_unterminated" ->
    expectLeftIn "NEG_UNTERMINATED" "without a terminal return or goto"
      (writeCodeClass probeClass [baseMethod "b0" 0 [FLoadRef 1]])
  "negative_span" ->
    expectLeftIn "NEG_SPAN" "tableswitch capacity"
      (writeCodeClass probeClass
        [ baseMethod "b0" 0 [FLdcInt 3, FIReturn]
        , baseMethod "b1" 70000 [FLdcInt 3, FIReturn]
        ])
  "negative_indy" ->
    expectLeftIn "NEG_INDY" "not an admitted"
      (writeCodeClass probeClass
        [baseMethod "b0" 0 [FInvokeDynamic "NoSuchBootstrap" "run" "(I)I", FReturn]])
  "negative_wideslot" ->
    expectLeftIn "NEG_WIDESLOT" "wide load slot outside"
      (writeCodeClass probeClass [mkMethod "b0" 4 [mkInfo 0 "b0"] [FLoadWord 3, FLReturn]])
  _ -> do hPutStrLn stderr ("unknown mode: " ++ mode); die "bad mode"

main :: IO ()
main = do
  args <- getArgs
  case args of
    [mode] -> runMode mode
    _ -> do hPutStrLn stderr "usage: probe MODE"; die "bad argv"
"""


class UnifiedW180CodegenTriad(unittest.TestCase):
    """+ / - / regression triad for ClassFileWriter edge hardening."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w180-codegen-")
        cls.work = Path(cls._tmp.name)
        cls.exe = cls.work / "codegen_probe"
        main_hs = cls.work / "Main.hs"
        main_hs.write_text(HARNESS_HS, encoding="utf-8")
        prebuilt_obj = ROOT / ".build" / "native-cli" / "classfilewritercheck-obj"
        obj_dir = cls.work / "obj"
        if prebuilt_obj.is_dir():
            shutil.copytree(prebuilt_obj, obj_dir, symlinks=True)
        else:
            obj_dir.mkdir(parents=True, exist_ok=True)
        cmd = [
            PINNED_GHC,
            "--make",
            "-Wall",
            "-Werror",
            "-Wcompat",
            "-Wincomplete-patterns",
            "-Wincomplete-uni-patterns",
            "-Wincomplete-record-updates",
            "-Widentities",
            "-Wredundant-constraints",
            "-threaded",
            "-rtsopts",
            "-hide-all-packages",
            "-package", "base",
            "-package", "bytestring",
            "-package", "containers",
            "-package", "directory",
            "-package", "filepath",
            "-package", "process",
            "-package", "unix",
            f"-i{ROOT / 'native-hs' / 'codegen'}",
            f"-i{ROOT / 'native-hs' / 'driver'}",
            f"-i{ROOT / 'native-hs' / 'mstg'}",
            f"-i{ROOT / 'native-hs' / 'plan'}",
            f"-i{ROOT / 'native-hs' / 'jstg'}",
            "-j4",
            str(main_hs),
            "-outputdir",
            str(obj_dir),
            "-o",
            str(cls.exe),
        ]
        res = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        if res.returncode != 0:
            raise AssertionError(
                f"Failed to compile codegen probe:\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
            )

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _run(self, mode: str, timeout: int = 120) -> str:
        res = subprocess.run(
            [str(self.exe), mode],
            cwd=str(self.work),
            capture_output=True,
            text=True,
            timeout=timeout,
        )
        self.assertEqual(res.returncode, 0, msg=f"{mode} failed: {res.stdout}\n{res.stderr}")
        return res.stdout.strip()

    def test_regression_total_resolution_notes_and_signatures(self) -> None:
        src = WRITER_HS.read_text(encoding="utf-8")
        self.assertIn("Note [Total last-wins resolution]", src)
        self.assertIn("Note [Total BootstrapMethods slot resolution]", src)
        self.assertIn("Note [Bounded dispatch span]", src)
        self.assertIn(
            "emitOp :: BsmTables -> CP -> FinishedOp -> Either String (CP, [Word8])", src
        )
        self.assertIn(
            "opToItem :: BsmTables -> CP -> FinishedOp -> Either String (CP, [Item])", src
        )
        self.assertNotIn("error \"ClassFileWriter: missing BootstrapMethods slot\"", src)
        self.assertNotIn("last (fmCode m)", src)
        self.assertNotIn("locals !! i", src)
        self.assertNotIn("maximum vals", src)
        self.assertNotIn("maximum idxs", src)
        out = self._run("negative_span")
        self.assertEqual(out, "NEG_SPAN_OK")

    def test_positive_wide_slots(self) -> None:
        out = self._run("positive_wide")
        self.assertTrue(out.startswith("WIDE_OK:"), out)

    def test_positive_branch_frames_deterministic(self) -> None:
        out = self._run("positive_branch")
        self.assertTrue(out.startswith("BRANCH_OK:"), out)

    def test_positive_long_branch_widening(self) -> None:
        out_goto = self._run("positive_gotow")
        self.assertTrue(out_goto.startswith("GOTOW_OK:"), out_goto)
        out_tramp = self._run("positive_condtramp")
        self.assertTrue(out_tramp.startswith("CONDTRAMP_OK:"), out_tramp)

    def test_positive_constant_pool_interning(self) -> None:
        out = self._run("positive_pool")
        self.assertTrue(out.startswith("POOL_OK:"), out)

    def test_negative_refusals_fail_closed(self) -> None:
        self.assertEqual(self._run("negative_empty"), "NEG_EMPTY_OK")
        self.assertEqual(self._run("negative_unterminated"), "NEG_UNTERMINATED_OK")
        self.assertEqual(self._run("negative_indy"), "NEG_INDY_OK")
        self.assertEqual(self._run("negative_wideslot"), "NEG_WIDESLOT_OK")


if __name__ == "__main__":
    unittest.main()
