#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w278-s7c: in-process MCP module graph + CAS status.

Regression: graph/CAS summaries derived from Map/pair insertion order
(or served for an evicted epoch token) flipped between rebuilds and
leaked stale snapshots. Positive (+): canonical sorted graph, stable
CAS keys sensitive to HSig drift, bound handshake succeeds. Negative
(-): stale/unknown epochs, malformed/unbound/mismatched daemon
fingerprints and malformed graph pairs all refuse fail-closed.
"""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
TOOLS = ROOT / "native-hs/ghcd/GhcdMcpTools.hs"
MAIN = ROOT / "native-hs/ghcd/GhcdMcpMain.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Control.Concurrent.MVar (MVar)
import Data.List (isInfixOf)
import GhcdMcpEpoch
import GhcdMcpTools
import Data.Word (Word64)
import GhcdMcpTypes (NameSpaceTag (..), SymId, nullSpan, symIdOf)
flat :: String -> String
flat = map (\c -> if c == '\n' then '~' else c)
e :: Either String a -> String
e (Right _) = "RIGHT"; e (Left x) = "LEFT:" ++ flat x
wf :: String -> [String] -> (String, WorkspaceFile)
wf p ls = (p, WorkspaceFile p ls)
decl :: String -> String -> String -> Word64 -> DeclRecord
decl n f sig h = DeclRecord (symIdOf "main" "Main" n NsValue) n sig "(+ x 1)" f (nullSpan f) ["x"] h (h + 100)
files :: [(String, WorkspaceFile)]
files = [wf "Base.ws" ["module Base", "sig base :: Int -> Int"]
  , wf "Lib.ws" ["module Lib", "import Base", "sig inc :: Int -> Int"]
  , wf "App.ws" ["module App", "import Lib", "import Ghost", "sig main :: Int -> Int"]]
decls :: Word64 -> [(SymId, DeclRecord)]
decls h = [(declSym d, d) | d <- [decl "base" "Base.ws" "Int -> Int" 1, decl "inc" "Lib.ws" "Int -> Int" h, decl "main" "App.ws" "Int -> Int" 3]]
mkStore :: [(String, WorkspaceFile)] -> [(SymId, DeclRecord)] -> IO (MVar EpochStore)
mkStore fs ds = do mv <- newStore; _ <- baseEpoch mv [(p, wfLines w) | (p, w) <- fs] ds; pure mv
fpA, fpB :: String
fpA = replicate 64 'a'; fpB = replicate 64 'b'
main :: IO ()
main = do
  mv1 <- mkStore files (decls 7)
  mv2 <- mkStore (reverse files) (reverse (decls 7))
  mv3 <- mkStore files (decls 8)
  r1 <- mcpRebuildStatus mv1 0
  r2 <- mcpRebuildStatus mv2 0
  r3 <- mcpRebuildStatus mv3 0
  let s1 = either id renderMcpRebuildStatus r1
      s2 = either id renderMcpRebuildStatus r2
      st = either (const (McpRebuildStatus 0 "" [] [] [] "")) id r1
  bound0 <- mcpRebuildStatusBound mv1 fpA 0
  boundOk <- bindStoreFingerprint mv1 fpA
  bound1 <- mcpRebuildStatusBound mv1 fpA 0
  boundBad <- mcpRebuildStatusBound mv1 fpB 0
  boundMal <- mcpRebuildStatusBound mv1 "zz" 0
  boundUnb <- mcpRebuildStatusBound mv2 fpA 0
  _ <- mapM (\_ -> speculatePatch mv1 0 [] (\_ _ -> Right ()) (\_ _ -> [])) [1 .. 34 :: Int]
  stale <- mcpRebuildStatus mv1 1
  unk <- mcpRebuildStatus mv1 9999
  mep <- lookupEpoch mv1 0
  mapM_ putStrLn
    [ "det:" ++ show (s1 == s2 && not (null s1))
    , "render:" ++ flat s1
    , "graph:" ++ show (maybe [] mcpModuleGraphOf mep)
    , "modules:" ++ show (map mmsModule (mrsModules st))
    , "unknown:" ++ show (mrsUnknownImports st)
    , "deps-base:" ++ show [mmsDependents m | m <- mrsModules st, mmsModule m == "Base"]
    , "deps-lib:" ++ show [mmsDependents m | m <- mrsModules st, mmsModule m == "Lib"]
    , "caslib:" ++ show [mmsCasKey m | m <- mrsModules st, mmsModule m == "Lib"]
    , "cas3:" ++ show [mmsCasKey m | m <- mrsModules (either (const st) id r3), mmsModule m == "Lib"]
    , "aggdiff:" ++ show (mrsCasKey st /= mrsCasKey (either (const st) id r3))
    , "bound-unbound:" ++ e (fmap (\_ -> ()) bound0)
    , "bind:" ++ show boundOk
    , "bound-ok:" ++ e (fmap (\_ -> ()) bound1)
    , "bound-fp:" ++ show (either (const "") mrsFingerprint bound1 == fpA)
    , "bound-mismatch:" ++ e (fmap (\_ -> ()) boundBad)
    , "bound-malformed:" ++ e (fmap (\_ -> ()) boundMal)
    , "bound-unb2:" ++ e (fmap (\_ -> ()) boundUnb)
    , "stale:" ++ e (fmap (\_ -> ()) stale)
    , "unknown-epoch:" ++ e (fmap (\_ -> ()) unk)
    , "val-canon:" ++ show (validateMcpModuleGraph [("B", ["A", "A"]), ("A", [])])
    , "val-empty:" ++ e (fmap (\_ -> ()) (validateMcpModuleGraph [("", [])]))
    , "val-ws:" ++ e (fmap (\_ -> ()) (validateMcpModuleGraph [("A", ["B C"])]))
    , "graphof:" ++ show (mrsGraph st)
    , "infix:" ++ show (("stale epoch" `isInfixOf` either id (const "") stale))
    ]
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    pkgs = ["base", "containers", "ghc", "unix", "directory", "bytestring", "deepseq", "ghc-boot", "filepath"]
    with tempfile.TemporaryDirectory(prefix="w278-s7c-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/codegen", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0; subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/ghcd'}", f"-i{w/'native-hs/codegen'}", f"-i{w/'native-hs/declscc'}", f"-i{w}"]
        flags = [x for p in pkgs for x in ("-package", p)]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", *flags, *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")], cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=120)
        assert p.returncode == 0, p.stderr[-2000:]
    return dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        t, m = TOOLS.read_text(), MAIN.read_text()
        self.assertTrue(all(x in t for x in ("mcpRebuildStatus", "mcpRebuildStatusBound", "renderMcpRebuildStatus", "validateMcpModuleGraph")))
        self.assertTrue(all(x in m for x in ("--rebuild-status", "mcpRebuildStatusBound")))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_determinism(self):
        self.assertEqual(self.o.get("det"), "True")
        self.assertEqual(self.o.get("graphof"), '[("App",["Ghost","Lib"]),("Base",[]),("Lib",["Base"])]')
        self.assertEqual(self.o.get("modules"), '["App","Base","Lib"]')
        self.assertEqual(self.o.get("unknown"), '["Ghost"]')
    def test_positive_status(self):
        self.assertEqual(self.o.get("deps-base"), '[["App","Lib"]]'); self.assertEqual(self.o.get("deps-lib"), '[["App"]]')
        self.assertEqual(self.o.get("aggdiff"), "True"); self.assertNotEqual(self.o.get("caslib"), self.o.get("cas3"))
        self.assertEqual(self.o.get("bind"), "True"); self.assertEqual(self.o.get("bound-ok"), "RIGHT")
        self.assertEqual(self.o.get("bound-fp"), "True")
        self.assertEqual(self.o.get("val-canon"), 'Right [("A",[]),("B",["A"])]')
    def test_negative_refusals(self):
        self.assertIn("stale epoch 1", self.o.get("stale", "")); self.assertIn("unknown epoch 9999", self.o.get("unknown-epoch", ""))
        self.assertIn("epoch mismatch", self.o.get("bound-mismatch", ""))
        self.assertIn("malformed fingerprint", self.o.get("bound-malformed", ""))
        self.assertIn("unbound", self.o.get("bound-unbound", "") + self.o.get("bound-unb2", ""))
        self.assertIn("empty module", self.o.get("val-empty", "")); self.assertIn("bad import", self.o.get("val-ws", ""))
if __name__ == "__main__": unittest.main()
