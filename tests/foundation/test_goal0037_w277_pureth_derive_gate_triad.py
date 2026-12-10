#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w277-s8c PureTH derive determinism + gate.

Regression: foreign-pointer/marshal names (``withForeignPtr``,
``mallocBytes``, ``capi``), raw socket/TCP/HTTP names (``bind``,
``send``, ``recv``, ``runTCPServer``, ``getNameInfo``) and unpinned
host probes (``getExecutablePath``, ``System.Posix.Env``,
``getModificationTime``, bare ``os``/``arch``) passed ``checkExp``.
Positive: ``makeLenses``/``deriveJSON`` derive twice byte-identically
in-process, pass the gate, and pure ``2+3`` evaluates via BCOv2.
Negative: every leaked name now fails closed (static + trace).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
GATE = (MSTG / "PureThImpurityGate.hs").read_text()
NEW_SYMS = ["withForeignPtr", "newForeignPtr", "mallocForeignPtr", "addForeignPtrFinalizer",
            "castPtr", "nullPtr", "plusPtr", "mallocBytes", "allocaBytes", "peekArray",
            "pokeArray", "CString", "capi", "javascript", "bind", "listen", "accept",
            "send", "sendTo", "recv", "recvFrom", "getNameInfo", "getPeerName", "inet_addr",
            "runTCPServer", "runTCPClient", "httpLBS", "connectTo", "Network.Socket",
            "setSocketOption", "getExecutablePath", "System.Posix.Env", "getModificationTime",
            "getAccessTime", "getMonotonicTime", "compilerName"]
BARE_ONLY = ["os", "arch"]  # name-table only: substring "os"/"arch" would false-positive
PROBE = r'''
module Main (main) where
import Data.List (isInfixOf)
import PureThAst
import PureThImpurityGate
import PureThDerive
import PureThReify
import PureThParser
import PureThBcoV2Eval
must :: String -> Bool -> IO ()
must label ok = if ok then pure () else ioError (userError ("FAIL: " ++ label))
refused :: String -> Bool
refused s = not (gatePassed (checkExp (1, 1) (VarE (mkNameQ Nothing s))))
diagHas :: String -> String -> Bool
diagHas s cat = case checkExp (1, 1) (VarE (mkNameQ Nothing s)) of
  GateRefused ds -> any (\d -> cat `isInfixOf` show d) ds; GateClean -> False
plusE :: Exp
plusE = InfixE (Just (LitE (IntegerL 2))) (VarE (mkNameQ Nothing "+")) (Just (LitE (IntegerL 3)))
env :: ReifyEnv
env = envFromDecs (either (const []) id (parseDecs "data Point a = MkPoint { px :: a, py :: Int }; data Two = A | B"))
pt :: Name
pt = mkNameQ Nothing "Point"
main :: IO ()
main = do
  let bad = ["withForeignPtr","newForeignPtr","mallocForeignPtr","addForeignPtrFinalizer","castPtr","nullPtr","plusPtr","mallocBytes","allocaBytes","peekArray","pokeArray","CString","capi","javascript","bind","listen","accept","send","sendTo","recv","recvFrom","getNameInfo","getPeerName","inet_addr","runTCPServer","runTCPClient","httpLBS","connectTo","Network.Socket","setSocketOption","getExecutablePath","System.Posix.Env","getModificationTime","getAccessTime","getMonotonicTime","compilerName","os","arch"]
  must "leaks refused" (all refused bad)
  must "qualified refused" (all (\s -> not (gatePassed (checkExp (1, 1) (VarE (mkNameQ (Just "Network.Socket") s))))) ["bind", "send", "recv"])
  must "foreign cat" (diagHas "capi" "CatForeignImport" && diagHas "withForeignPtr" "CatForeignPtr")
  must "network cat" (diagHas "bind" "CatNetworkIO")
  must "env cat" (diagHas "getExecutablePath" "CatEnvIO" && diagHas "System.Posix.Env" "CatEnvIO")
  must "sysinfo cat" (diagHas "os" "CatSystemInfo" && diagHas "arch" "CatSystemInfo")
  must "trace net cat" (case checkEvalTrace (1, 1) ["runTCPServer"] of GateRefused ds -> any (\d -> "CatNetworkIO" `isInfixOf` show d) ds; GateClean -> False)
  must "pure clean" (gatePassed (checkExp (1, 1) plusE))
  must "pure eval det" (evalSpliceInt defaultEvalConfig plusE == Right 5 && evalSpliceInt defaultEvalConfig plusE == evalSpliceInt defaultEvalConfig plusE)
  case (makeLenses env 42 pt, makeLenses env 42 pt, deriveJSON env pt, deriveJSON env pt) of
    (Right a, Right b, Right j1, Right j2) -> do
      must "lens det" (a == b && length a == 12)
      must "json det" (j1 == j2 && length j1 == 2)
      must "derived gate clean" (gatePassed (checkDecs (1, 1) a) && gatePassed (checkDecs (1, 1) j1))
    _ -> ioError (userError "FAIL: derive")
  must "unknown lens fails" (case makeLenses env 42 (mkNameQ Nothing "Nope") of Left _ -> True; Right _ -> False)
  must "unknown json fails" (case deriveJSON env (mkNameQ Nothing "Nope") of Left _ -> True; Right _ -> False)
  must "sum json det" (deriveJSON env (mkNameQ Nothing "Two") == deriveJSON env (mkNameQ Nothing "Two"))
'''

class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("no ghc on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277pureth-")
        src = Path(cls.tmp.name) / "Probe.hs"; src.write_text(PROBE)
        binp = Path(cls.tmp.name) / "probe"
        cmd = [ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
               "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
               "-hide-all-packages", "-package", "base", "-package", "containers",
               "-package", "bytestring", f"-i{MSTG}", f"-i{ROOT}/native-hs/codegen",
               f"-i{ROOT}/native-hs/jstg", str(src), "-outputdir", cls.tmp.name, "-o", str(binp)]
        if sys.platform.startswith("linux"):
            cmd.append("-optl-lcrypto")
        cls.buildres = subprocess.run(cmd, capture_output=True, text=True, timeout=600)
        cls.proberun = subprocess.run([str(binp)], capture_output=True, text=True, timeout=120) if cls.buildres.returncode == 0 else None

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def test_probe_green(self):
        self.assertEqual(self.buildres.returncode, 0, self.buildres.stdout + self.buildres.stderr)
        self.assertIsNotNone(self.proberun)
        self.assertEqual(self.proberun.returncode, 0, self.proberun.stdout + self.proberun.stderr)

    def test_gate_tables_mirror_new_syms(self):
        for s in NEW_SYMS:
            self.assertGreaterEqual(GATE.count('"' + s + '"'), 2, s)  # name + raw-substring tables
        for s in BARE_ONLY:
            self.assertGreaterEqual(GATE.count('"' + s + '"'), 1, s)

    def test_cabal_strict_and_anchors(self):
        cabal = (MSTG / "pure-th.cabal").read_text()
        self.assertIn("-Wall -Werror", cabal)
        for fn, anchors in (("PureThDerive.hs", ("makeLenses", "deriveJSON")),
                            ("PureThBcoV2Eval.hs", ("evalSpliceInt", "checkBounds")),
                            ("PureThImpurityGate.hs", ("bannedNames", "bannedSubstrings", "CatNetworkIO"))):
            text = (MSTG / fn).read_text()
            for a in anchors:
                self.assertIn(a, text, fn + ":" + a)

if __name__ == "__main__":
    unittest.main(verbosity=2)
