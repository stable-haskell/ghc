# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM driver/link fail-closed gates (w184-07).

Subject (owned files ``native-hs/llvm/`` only): ``MstgLlvmDriver.hs``
(CLI driver) and ``MstgLlvmMultiLink.hs`` (link-unit sealing).

Defects (regression legs R1-R10): the pre-fix tree silently accepted
malformed link units and empty CLI values instead of refusing loudly.

* R1: two init-bearing globals sharing one name in a single member
  sealed silently (``definedGlobals``/``globalByName`` keep one copy;
  the writer would emit a redefinition LLVM rejects). The fixed tree
  refuses via ``checkMemberDefs``.
* R2: two aliases sharing one name in a single member sealed silently
  (``definedAliases`` keeps the last). The fixed tree refuses.
* R3/R4: an empty defined function/global name sealed silently. The
  fixed tree refuses empty symbol names.
* R5: a ``main`` defined outside the entry module sealed silently
  (``checkMain`` only counted mains). The fixed tree requires the
  single ``main`` to live in the entry module, which owns the shared
  nursery and the unified GOT tables.
* R6: a function and a global sharing one name in a single member
  sealed silently (one LLVM symbol namespace). The fixed tree refuses
  cross-kind duplicate definitions.
* R7-R10 (driver binary legs): ``--main ""``, ``--entry-module ""``,
  ``--target ""``/``--target=`` and a repeated ``--from-jstg`` were
  accepted by ``parseOpts`` and only died later on missing input files
  (exit 1). The fixed tree rejects them at parse time (exit 2 with a
  naming diagnostic). Each leg pins exit code 2 plus its marker; the
  pre-fix tree exits 1 on the same argv.

Positive (+) legs: a well-formed nursery two-member unit seals and the
sealed user gains the callee declaration; cross-member module-local
name copies still seal (no false positive from the new gate);
agreeing interface unions merge; the target registry resolves a
registered triple; the sealed member encodes and thaws back
byte-identically; both owned modules compile ``-Wall -Werror`` clean;
the pre-existing ``MbLlvmDriverLinkB3Check`` oracle stays green
against the tightened gates (including its real clang link leg).

Negative (-) legs: missing/duplicate entry symbols, a missing entry
module, missing cross-module symbols, arity drift, and duplicate
function definitions in one member are all refused by ``sealLinkUnit``;
the driver refuses corrupt/empty ``.jstg.json`` inputs (exit 1), mixed
single/multi modes, and duplicate ``--from-jstg-mod`` names (exit 2).

No ``benchmarks/suite`` source is read, no kernel is hand-emitted, and
no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).

Lane conventions: the pinned oracle is GHC 9.14 (this suite skips
otherwise, mirroring the sibling w184 bitstream triad); link steps
carry ``-optl-lcrypto`` on Linux per the foundation-harness rule
(``sys.platform.startswith('linux')``; pure-Haskell links need no
crypto, the flag is the cross-platform convention). LLVM 21 oracle
tools are used when present; the B3 leg is skipped with a documented
reason when they are absent.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = ["MstgLlvmDriver.hs", "MstgLlvmMultiLink.hs"]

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


def _linux_crypto_link_flags() -> list[str]:
    # Foundation-harness rule: link steps carry -optl-lcrypto on Linux
    # (sys.platform.startswith('linux')); omitted elsewhere.
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 duplicate init-bearing globals in one member refuse",
    "R2 duplicate aliases in one member refuse",
    "R3 empty defined function name refuses",
    "R4 empty defined global name refuses",
    "R5 main outside the entry module refuses",
    "R6 function and global sharing one name refuse",
    "P1 well-formed nursery two-member unit seals",
    "P2 sealed user gains the callee declaration",
    "P3 cross-member module-local duplicate helpers seal",
    "P4 agreeing interface unions merge",
    "P5 conflicting interface unions refuse",
    "P6 unknown target triple refuses",
    "P7 registered triple resolves",
    "P8 sealed unit encodes and thaws back",
    "P9 sealed unit is larger than the bitcode magic",
    "N1 missing entry symbol refuses",
    "N2 duplicate entry symbol refuses",
    "N3 missing entry module refuses",
    "N4 missing cross-module symbol refuses",
    "N5 arity mismatch refuses",
    "N6 duplicate function definitions in one member refuse",
]

B3_EXPECTED_LEGS = [
    "PASS positive: valid unit seals",
    "PASS regression: duplicate member names refuse",
    "PASS regression: empty link unit refuses",
    "PASS regression: missing entry module refuses",
    "PASS positive: driver refuses duplicate module names",
    "PASS negative: duplicate exported definition refuses",
    "PASS negative: missing symbol refuses",
    "PASS negative: arity drift refuses",
    "PASS negative: alias cycle refuses",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W184-07 probe: multilink/driver fail-closed gates over hand-built inputs.
module Main (main) where

import qualified Data.ByteString as BS
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import LlvmProtoTable (funcProtoOf)
import MstgLlvmMultiLink (LinkMember (..), sealLinkUnit, unionAgreeing)
import MstgToLlvmBitcode (targetDataLayout)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

i32, i64 :: LlvmType
i32 = TyInt 32
i64 = TyInt 64

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

-- | A nullary definition returning @0@.
ret0 :: String -> LlvmFunc
ret0 n = LlvmFunc n LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (i32, ValConst (ConstInt i32 0)))]])

-- | A module-local nullary definition returning @0@.
ret0Local :: String -> LlvmFunc
ret0Local n = (ret0 n) { funLinkage = LInternal }

-- | Producer-shaped module-local global.
mkGlob :: String -> LlvmGlobal
mkGlob n = LlvmGlobal
  { globName = n
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyPtr
  , globInit = Just ConstNull
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

nursery :: [LlvmGlobal]
nursery = map mkGlob ["mstg.hp", "mstg.hp_lim", "mstg.cap", "mstg.fiber.root"]

mkAlias :: String -> String -> LlvmAlias
mkAlias n t = LlvmAlias
  { aliasName = n
  , aliasLinkage = LInternal
  , aliasVisibility = VDefault
  , aliasType = TyPtr
  , aliasTarget = t
  , aliasUnnamedAddr = UANone
  }

libAddDef :: LlvmFunc
libAddDef = LlvmFunc "lib_add" LExternal VDefault CCC i64
  [(i64, []), (i64, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i64 (ValArg 0) (ValArg 1)
    , IRet (Just (i64, ValTmp 0))
    ]])

-- | @main@ calling @lib_add(40, 2)@, truncated to @i32@.
mainCall :: LlvmFunc
mainCall = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCC (TyFun i64 [i64, i64] False)
        (ValGlobal "lib_add") [c64 40, c64 2] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1))
    ]])

ghostCall :: LlvmFunc
ghostCall = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCC (TyFun i64 [i64, i64] False)
        (ValGlobal "ghost_fn") [c64 1, c64 2] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1))
    ]])

arityCall :: LlvmFunc
arityCall = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCC (TyFun i64 [i64, i64] False)
        (ValGlobal "lib_add") [c64 1] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1))
    ]])

mkMod :: [LlvmGlobal] -> [LlvmAlias] -> [LlvmFunc] -> LlvmModule
mkMod gs as fs = LlvmModule "" "" "w184-07-probe" gs as fs False

goodMain, goodLib :: LinkMember
goodMain = LinkMember "Main" (mkMod nursery [] [mainCall])
goodLib = LinkMember "Lib" (mkMod nursery [] [libAddDef])

sealedGood :: Either String [LinkMember]
sealedGood = sealLinkUnit "Main" [goodMain, goodLib]

lookupSealed :: String -> [LinkMember] -> Maybe LlvmModule
lookupSealed want sealed = case
  [lmModule member | member <- sealed, lmName member == want] of
  [m] -> Just m
  _ -> Nothing

-- | True when the outcome is the expected refusal (diagnostic on stderr).
refused :: String -> Either String a -> IO Bool
refused _ (Left _) = pure True
refused ctx (Right _) = do
  hPutStrLn stderr ("accepted, want refusal: " ++ ctx)
  pure False

-- | True when the outcome seals (diagnostic on stderr).
sealedOk :: String -> Either String a -> IO Bool
sealedOk _ (Right _) = pure True
sealedOk ctx (Left err) = do
  hPutStrLn stderr ("rejected, want seal: " ++ ctx ++ ": " ++ err)
  pure False

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("R1 duplicate init-bearing globals in one member refuse",
      refused "R1" (sealLinkUnit "M"
        [LinkMember "M" (mkMod [mkGlob "dupg", mkGlob "dupg"] [] [ret0 "main"])]))
  , ("R2 duplicate aliases in one member refuse",
      refused "R2" (sealLinkUnit "M"
        [LinkMember "M" (mkMod [] [mkAlias "a" "main", mkAlias "a" "main"]
          [ret0 "main"])]))
  , ("R3 empty defined function name refuses",
      refused "R3" (sealLinkUnit "M"
        [LinkMember "M" (mkMod [] [] [ret0 "main", ret0 ""])]))
  , ("R4 empty defined global name refuses",
      refused "R4" (sealLinkUnit "M"
        [LinkMember "M" (mkMod [mkGlob ""] [] [ret0 "main"])]))
  , ("R5 main outside the entry module refuses",
      refused "R5" (sealLinkUnit "Main"
        [LinkMember "Main" (mkMod [] [] [libAddDef])
        , LinkMember "Lib" (mkMod [] [] [mainCall])]))
  , ("R6 function and global sharing one name refuse",
      refused "R6" (sealLinkUnit "M"
        [LinkMember "M" (mkMod [mkGlob "x"] [] [ret0 "main", ret0Local "x"])]))
  , ("P1 well-formed nursery two-member unit seals",
      sealedOk "P1" sealedGood)
  , ("P2 sealed user gains the callee declaration",
      pure (case sealedGood of
        Right sealed -> case lookupSealed "Main" sealed of
          Just m -> "lib_add" `elem` map funName (modFuncs m)
          Nothing -> False
        Left _ -> False))
  , ("P3 cross-member module-local duplicate helpers seal",
      sealedOk "P3" (sealLinkUnit "Main"
        [LinkMember "Main" (mkMod [] [] [ret0 "main", ret0Local "helper"])
        , LinkMember "Lib" (mkMod [] [] [ret0Local "helper"])]))
  , ("P4 agreeing interface unions merge",
      pure (unionAgreeing "interface prototype"
        [ Map.singleton "f" (funcProtoOf libAddDef)
        , Map.singleton "f" (funcProtoOf libAddDef) ]
        == Right (Map.singleton "f" (funcProtoOf libAddDef))))
  , ("P5 conflicting interface unions refuse",
      pure (isLeft (unionAgreeing "interface prototype"
        [ Map.singleton "f" (funcProtoOf libAddDef)
        , Map.singleton "f" (funcProtoOf (ret0 "f")) ])))
  , ("P6 unknown target triple refuses",
      pure (isLeft (targetDataLayout "bogus-triple-xyz")
        && isLeft (targetDataLayout "")))
  , ("P7 registered triple resolves",
      pure (case targetDataLayout "aarch64-apple-darwin" of
        Right _ -> True
        Left _ -> False))
  , ("P8 sealed unit encodes and thaws back",
      pure (case sealedGood of
        Right sealed -> case lookupSealed "Main" sealed of
          Just m -> thawBitcode (encodeModule m) == Right m
          Nothing -> False
        Left _ -> False))
  , ("P9 sealed unit is larger than the bitcode magic",
      pure (case sealedGood of
        Right sealed -> case lookupSealed "Main" sealed of
          Just m -> BS.length (encodeModule m) > 32
          Nothing -> False
        Left _ -> False))
  , ("N1 missing entry symbol refuses",
      refused "N1" (sealLinkUnit "M"
        [LinkMember "M" (mkMod [] [] [ret0Local "helper"])]))
  , ("N2 duplicate entry symbol refuses",
      refused "N2" (sealLinkUnit "Main"
        [LinkMember "Main" (mkMod [] [] [ret0 "main"])
        , LinkMember "Lib" (mkMod [] [] [ret0 "main"])]))
  , ("N3 missing entry module refuses",
      refused "N3" (sealLinkUnit "Nope" [goodMain, goodLib]))
  , ("N4 missing cross-module symbol refuses",
      refused "N4" (sealLinkUnit "Main"
        [LinkMember "Main" (mkMod [] [] [ghostCall])
        , LinkMember "Lib" (mkMod [] [] [libAddDef])]))
  , ("N5 arity mismatch refuses",
      refused "N5" (sealLinkUnit "Main"
        [LinkMember "Main" (mkMod [] [] [arityCall])
        , LinkMember "Lib" (mkMod [] [] [libAddDef])]))
  , ("N6 duplicate function definitions in one member refuse",
      refused "N6" (sealLinkUnit "M"
        [LinkMember "M" (mkMod [] [] [ret0 "main", ret0Local "dup", ret0Local "dup"])]))
  ]

main :: IO ()
main = do
  results <- mapM runLeg legs
  if and results then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC", "")
    if env and Path(env).is_file():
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
               for t in ("llvm-bcanalyzer", "opt", "llvm-dis", "llc")):
            return Path(cand)
    return None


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
               extra: list[str], binary: Path | None) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + ["-outputdir", str(objdir),
                                    "-inative-hs/llvm", "-inative-hs/mstg",
                                    "-inative-hs/jstg", "--make"]
            + extra + srcs)
    if binary is not None:
        argv += _linux_crypto_link_flags() + ["-o", str(binary)]
    return _run(argv, ROOT, BUILD_TIMEOUT)


class MbW184LlvmMultilinkTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED + ["MbLlvmDriverLinkB3Check.hs"]:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.llvm_bin = _llvm_bin()
        cls.clang = shutil.which("clang")
        cls.have_oracles = (cls.llvm_bin is not None
                            and cls.clang is not None)
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w184-llvm-multilink-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w184-probe"
        cls.driver_bin = cls.work / "bin" / "mstg-llvm-driver"
        cls.b3_bin = cls.work / "bin" / "b3-check"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        env: dict[str, str] = {}
        if cls.llvm_bin is not None:
            env["LLVM_BIN"] = str(cls.llvm_bin)
        # Compile every Haskell entry point strict-clean. A failure
        # here errors the suite loudly instead of masking the legs.
        builds = [
            ("probe", [str(cls.work / "probe" / "Main.hs")],
             cls.probe_bin),
            ("driver", ["native-hs/llvm/MstgLlvmDriver.hs"],
             cls.driver_bin),
            ("b3-check", ["native-hs/llvm/MbLlvmDriverLinkB3Check.hs"],
             cls.b3_bin),
        ]
        for tag, argv_srcs, binary in builds:
            objdir = cls.work / ("obj-" + tag)
            objdir.mkdir(parents=True, exist_ok=True)
            proc = _ghc_build(cls.ghc, argv_srcs, objdir, [], binary)
            assert proc.returncode == 0, (
                "%s build failed strict-clean:\n%s"
                % (tag, (proc.stdout or b"").decode("utf-8",
                                                   "replace")[-4000:]))
        cls.probe_proc = _run([str(cls.probe_bin)], ROOT, RUN_TIMEOUT, env)
        cls.probe_out = (cls.probe_proc.stdout or b"").decode("utf-8",
                                                              "replace")
        if cls.have_oracles:
            b3_work = cls.work / "b3-work"
            b3_work.mkdir(parents=True, exist_ok=True)
            cls.b3_proc = _run(
                [str(cls.b3_bin)], ROOT, RUN_TIMEOUT,
                {**env,
                 "MB_B3_WORKDIR": str(b3_work),
                 "MSTG_LLVM_DRIVER_BIN": str(cls.driver_bin),
                 "CLANG": cls.clang})
            cls.b3_out = (cls.b3_proc.stdout or b"").decode("utf-8",
                                                            "replace")
        else:
            cls.b3_proc = None
            cls.b3_out = ""

    def test_01_owned_modules_strict_clean(self) -> None:
        """Both owned modules compile -Wall -Werror clean standalone."""
        objdir = self.work / "obj-owned"
        objdir.mkdir(parents=True, exist_ok=True)
        proc = _ghc_build(self.ghc, ["native-hs/llvm/MstgLlvmMultiLink.hs"],
                          objdir, [], None)
        self.assertEqual(
            proc.returncode, 0,
            "MstgLlvmMultiLink.hs is not strict-clean:\n%s" % (
                proc.stdout or b"").decode("utf-8", "replace")[-4000:])
        # MstgLlvmDriver.hs is module Main: typecheck only (no link),
        # exactly as the w184-07 acceptance command does.
        proc = _ghc_build(self.ghc, ["native-hs/llvm/MstgLlvmDriver.hs"],
                          objdir, ["-fno-code"], None)
        self.assertEqual(
            proc.returncode, 0,
            "MstgLlvmDriver.hs is not strict-clean:\n%s" % (
                proc.stdout or b"").decode("utf-8", "replace")[-4000:])

    def test_02_probe_legs_green(self) -> None:
        """The self-authored probe runs green: every R/P/N leg passes."""
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_03_existing_driver_link_check_green(self) -> None:
        """MbLlvmDriverLinkB3Check stays green (contract)."""
        if self.b3_proc is None:
            self.skipTest(
                "documented offline check: no LLVM 21 oracle tools or "
                "clang on PATH (pure seal legs are pinned by the probe)")
        assert self.b3_proc is not None
        self.assertEqual(
            self.b3_proc.returncode, 0,
            "MbLlvmDriverLinkB3Check failed:\n%s" % self.b3_out[-4000:])
        self.assertNotIn("FAIL ", self.b3_out)
        for leg in B3_EXPECTED_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, self.b3_out)

    def test_04_driver_parse_refusals(self) -> None:
        """Empty CLI values and repeated inputs fail closed (exit 2)."""
        drv = str(self.driver_bin)
        cases = [
            ("R7 empty --main refused", "--main needs a non-empty NAME",
             ["--from-jstg", str(self.work / "nope.jstg.json"),
              "-o", str(self.work / "o.bc"), "--main", ""]),
            ("R8 empty --entry-module refused",
             "--entry-module needs a non-empty MODULE",
             ["--from-jstg-mod", "A=" + str(self.work / "nope.json"),
              "--entry-module", "", "--out-dir", str(self.work / "d")]),
            ("R9 empty --target refused",
             "--target needs a non-empty TRIPLE",
             ["--from-jstg", str(self.work / "nope.jstg.json"),
              "-o", str(self.work / "o.bc"), "--target", ""]),
            ("R9b empty --target= refused",
             "--target needs a non-empty TRIPLE",
             ["--from-jstg", str(self.work / "nope.jstg.json"),
              "-o", str(self.work / "o.bc"), "--target="]),
            ("R10 repeated --from-jstg refused", "--from-jstg given twice",
             ["--from-jstg", str(self.work / "a.jstg.json"),
              "--from-jstg", str(self.work / "b.jstg.json"),
              "-o", str(self.work / "o.bc")]),
        ]
        for name, marker, argv in cases:
            with self.subTest(case=name):
                proc = _run([drv] + argv, ROOT, RUN_TIMEOUT)
                out = (proc.stdout or b"").decode("utf-8", "replace")
                self.assertEqual(proc.returncode, 2,
                                 "%s: want exit 2, got %d:\n%s"
                                 % (name, proc.returncode, out[-2000:]))
                self.assertIn(marker, out)

    def test_05_driver_negative_inputs(self) -> None:
        """Corrupt docs and mixed/duplicate modes fail closed."""
        drv = str(self.driver_bin)
        garbage = self.work / "garbage.jstg.json"
        garbage.write_text("not json{{{", encoding="utf-8")
        empty = self.work / "empty.jstg.json"
        empty.write_text("", encoding="utf-8")
        cases = [
            ("N7 corrupt JSTG refused", 1, "JSON parse error",
             ["--from-jstg", str(garbage),
              "-o", str(self.work / "o.bc")]),
            ("N7b empty JSTG refused", 1, "JSON parse error",
             ["--from-jstg", str(empty),
              "-o", str(self.work / "o.bc")]),
            ("N8 mixed modes refused", 2, "pick one mode",
             ["--from-jstg", str(garbage),
              "--from-jstg-mod", "A=" + str(garbage),
              "--entry-module", "A",
              "--out-dir", str(self.work / "d")]),
            ("N9 duplicate module names refused", 2,
             "duplicate --from-jstg-mod module",
             ["--from-jstg-mod", "Lib=a.json",
              "--from-jstg-mod", "Lib=b.json",
              "--entry-module", "Lib",
              "--out-dir", str(self.work / "d")]),
        ]
        for name, code, marker, argv in cases:
            with self.subTest(case=name):
                proc = _run([drv] + argv, ROOT, RUN_TIMEOUT)
                out = (proc.stdout or b"").decode("utf-8", "replace")
                if code == 1:
                    self.assertNotEqual(
                        proc.returncode, 0,
                        "%s: corrupt input silently accepted" % name)
                else:
                    self.assertEqual(
                        proc.returncode, code,
                        "%s: want exit %d, got %d:\n%s"
                        % (name, code, proc.returncode, out[-2000:]))
                self.assertIn(marker, out)

    def test_06_regression_markers_present(self) -> None:
        """The w184-07 fail-closed gates are present in the owned source."""
        driver = (LLVM / "MstgLlvmDriver.hs").read_text(encoding="utf-8")
        for marker in ("--from-jstg given twice",
                       "--main needs a non-empty NAME",
                       "--entry-module needs a non-empty MODULE",
                       "--target needs a non-empty TRIPLE"):
            with self.subTest(marker=marker):
                self.assertIn(marker, driver)
        link = (LLVM / "MstgLlvmMultiLink.hs").read_text(encoding="utf-8")
        for marker in ("Link-Unit Member Definitions",
                       "checkMemberDefs",
                       "duplicate definition:",
                       "empty ",
                       "must define the entry symbol",
                       "missing entry symbol: main",
                       "duplicate entry symbol: main in"):
            with self.subTest(marker=marker):
                self.assertIn(marker, link)

    def test_07_no_partial_prelude(self) -> None:
        """No partial Prelude remains in the owned files (INV-QUAL-004)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|!!|read)\b")
        # String-literal contents are not function uses (e.g. the
        # pre-existing "JSTG read error in " diagnostic): strip
        # escape-aware double-quoted spans before comment-stripping so
        # a "--" inside a literal cannot truncate the line early.
        literal = re.compile(r'"(?:[^"\\]|\\.)*"')
        for name in OWNED:
            with self.subTest(module=name):
                hits = []
                for num, line in enumerate(
                        (LLVM / name).read_text(
                            encoding="utf-8").splitlines(), 1):
                    code = literal.sub('""', line).split("--", 1)[0]
                    for found in banned.finditer(code):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])


if __name__ == "__main__":
    unittest.main()
