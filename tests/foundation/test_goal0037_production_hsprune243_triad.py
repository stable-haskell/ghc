#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 hsprune243 triad: Haskell prune transport vs forwarding pairs.
Regression (A/D): a forwarded module's retained class pins the SHA-256 of
its ENTIRE original manifest, so every forwarded binding/static row must
survive byte-identically even when no binding is entry-reachable (D; the
prior expectation that D emptied Lib was the broken-pair defect), seeded
once with refs/static dependencies traversed (dead -> Other.x kept).
Positive (+): non-forwarded modules still prune normally (B).
Negative (-): "forwarded":false presence still preserves fail-closed (C);
an unreachable forwarded row naming a missing binding refuses (E). The
complete transport (planMetadataTransport) is exercised and its exact
Lib.link.json segment bytes are compared with the original manifest."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = r"""{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Data.List (intercalate, isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import LinkMetadata (JVal (..), parseCanonical)
import MetadataPruneCompact (analyzeCompactLinks, analyzeProjectedLinks, compactReachableKeys, extractProjectedLink, filterCompactLinks, parseCompactDocument)
import MetadataPrunePlan (PruneCounts (..), PrunePlan (..), planMetadataPrune)
import MetadataPruneTransport (planMetadataTransport)
must :: Either String a -> IO a
must (Left e) = fail e
must (Right v) = pure v
refusalMsg :: Either String a -> String
refusalMsg (Left m) = m
refusalMsg (Right _) = "accepted"
ident :: String -> String -> String
ident m n = "{\"entity\":\"binding\",\"module\":\"" ++ m ++ "\",\"name\":\"" ++ n ++ "\",\"ns\":\"v\",\"unit\":\"main\"}"
bnd :: String -> String -> String -> [(String, String)] -> String
bnd m n extra refs = "{" ++ extra ++ "\"id\":" ++ ident m n ++ ",\"kind\":\"function\",\"refs\":[" ++ intercalate "," (map (uncurry ident) refs) ++ "]}"
man :: String -> String -> String -> String
man m rows stat = "{\"bindings\":[" ++ rows ++ "],\"constructors\":[],\"format\":\"ghc-jvm-link\",\"module\":\"" ++ m ++ "\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\"" ++ stat ++ ",\"version\":3}"
entryT :: String
entryT = "{\"declaring_module\":\":Main\",\"entry\":" ++ ident ":Main" "main" ++ ",\"io\":true,\"schema\":1}"
paths :: [String]
paths = ["Main.link.json", "Lib.link.json", "Other.link.json"]
escQ :: Char -> String
escQ '"' = "\\\""
escQ '\\' = "\\\\"
escQ c = [c]
quoted :: String -> String
quoted s = "\"" ++ concatMap escQ s ++ "\""
linkObj :: (String, String) -> String
linkObj (path, text) = "{\"metadata\":" ++ quoted text ++ ",\"path\":" ++ quoted path ++ "}"
exportText :: [(String, String)] -> String
exportText pairs = "{\"entry\":" ++ quoted entryT ++ ",\"format\":\"ghc-jvm-metadata-prune-export\",\"links\":[" ++ intercalate "," (map linkObj pairs) ++ "],\"program_sha256\":\"" ++ replicate 64 'a' ++ "\",\"version\":1}"
planLib :: JVal -> Maybe String
planLib (JObj fs) = case lookup "links" fs of
  Just (JArr links) -> go links
  _ -> Nothing
  where
    go [] = Nothing
    go (JObj lf : rest) = case (lookup "path" lf, lookup "metadata" lf) of (Just (JStr "Lib.link.json"), Just (JStr meta)) -> Just meta; _ -> go rest
    go (_ : rest) = go rest
planLib _ = Nothing
showCounts :: String -> String -> PruneCounts -> String
showCounts label kind c = label ++ " " ++ kind ++ " " ++ show (keptBindings c) ++ "/" ++ show (originalBindings c) ++ " stat=" ++ show (keptStaticDefs c) ++ "/" ++ show (originalStaticDefs c)
scene :: String -> String -> (String, String) -> IO ()
scene label extra target = do
  let libRows = intercalate "," [bnd "Lib" "f" extra [("Lib", "g")], bnd "Lib" "g" "" [], bnd "Lib" "dead" "" [("Other", "x")]]
      otherRows = intercalate "," [bnd "Other" "x" "" [], bnd "Other" "y" "" []]
      mainRow = bnd ":Main" "main" "" [target]
      libStat = ",\"static_defs\":[{\"args\":[],\"id\":" ++ ident "Lib" "orphan" ++ "}]"
      libText = man "Lib" libRows libStat
      texts = [man ":Main" mainRow "", libText, man "Other" otherRows ""]
  entryC <- must (parseCompactDocument "entry" (T.pack entryT))
  linkCs <- mapM (\t -> must (parseCompactDocument "link" (T.pack t))) texts
  reach <- must (analyzeCompactLinks entryC linkCs)
  let keys = compactReachableKeys reach
  (_, counts) <- must (filterCompactLinks keys linkCs)
  projs <- mapM (\t -> must (extractProjectedLink (T.pack t))) texts
  reachP <- must (analyzeProjectedLinks entryC projs)
  entryJ <- must (parseCanonical entryT)
  linksJ <- mapM must (map parseCanonical texts)
  plan <- must (planMetadataPrune entryJ linksJ)
  planBytes <- must (planMetadataTransport (E.encodeUtf8 (T.pack (exportText (zip paths texts)))))
  let planText = T.unpack (E.decodeUtf8 planBytes)
      segment = "{\"metadata\":" ++ quoted libText ++ ",\"path\":\"Lib.link.json\"}"
  planJ <- must (parseCanonical planText)
  putStrLn (showCounts label "COUNTS" counts)
  putStrLn (showCounts label "JCOUNTS" (pruneCounts plan))
  putStrLn (label ++ " PROJ " ++ show (compactReachableKeys reachP == keys))
  putStrLn (label ++ " TRANS seg=" ++ show (segment `isInfixOf` planText) ++ " parsed=" ++ show (planLib planJ == Just libText))
sceneRefused :: IO ()
sceneRefused = do
  let libRows = intercalate "," [bnd "Lib" "f" "\"forwarded\":true," [("Lib", "g")], bnd "Lib" "g" "" [], bnd "Lib" "dead" "" [("Lib", "missing")]]
      otherRows = intercalate "," [bnd "Other" "x" "" [], bnd "Other" "y" "" []]
      texts = [man ":Main" (bnd ":Main" "main" "" [("Other", "y")]) "", man "Lib" libRows "", man "Other" otherRows ""]
  entryJ <- must (parseCanonical entryT)
  linksJ <- mapM must (map parseCanonical texts)
  let raw = E.encodeUtf8 (T.pack (exportText (zip paths texts)))
      jMsg = refusalMsg (planMetadataPrune entryJ linksJ)
      tMsg = refusalMsg (planMetadataTransport raw)
  putStrLn ("E REFUSED jval=" ++ show ("missing" `isInfixOf` jMsg) ++ " trans=" ++ show ("missing" `isInfixOf` tMsg))
main :: IO ()
main = do
  scene "A" "\"forwarded\":true," ("Lib", "f")
  scene "B" "" ("Lib", "f")
  scene "C" "\"forwarded\":false," ("Lib", "f")
  scene "D" "\"forwarded\":true," ("Other", "y")
  sceneRefused
"""
class Hsprune243TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-hsprune243-"); cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name); (work / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
               "-Wincomplete-record-updates", "-Wmissing-export-lists", "-Wno-name-shadowing", f"-i{ROOT}/native-hs/driver",
               "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "text", "Probe.hs", "-o", "probe"]
        res = subprocess.run(cmd, cwd=work, timeout=600, capture_output=True)
        if res.returncode != 0: raise AssertionError("probe build refused:\n" + res.stderr.decode("utf-8", "replace"))
        out = subprocess.run([str(work / "probe")], cwd=work, timeout=60, capture_output=True, text=True)
        assert out.returncode == 0, f"probe crashed:\n{out.stdout}\n{out.stderr}"
        cls.vals = {p[0] + "-" + p[1]: p[2] for line in out.stdout.splitlines() if len(p := line.split(" ", 2)) == 3}
    def test_regression_forwarded_module_preserved_whole(self):
        v = self.vals
        self.assertEqual(v["A-COUNTS"], "5/6 stat=1/1"); self.assertEqual(v["A-JCOUNTS"], v["A-COUNTS"])
        self.assertEqual(v["A-PROJ"], "True"); self.assertEqual(v["A-TRANS"], "seg=True parsed=True")
    def test_regression_unreachable_forwarded_exact_transport(self):
        v = self.vals
        self.assertEqual(v["D-COUNTS"], "6/6 stat=1/1"); self.assertEqual(v["D-JCOUNTS"], v["D-COUNTS"])
        self.assertEqual(v["D-PROJ"], "True"); self.assertEqual(v["D-TRANS"], "seg=True parsed=True")
    def test_positive_pruning_still_applies_elsewhere(self):
        v = self.vals
        self.assertEqual(v["B-COUNTS"], "3/6 stat=0/1"); self.assertEqual(v["B-JCOUNTS"], v["B-COUNTS"])
        self.assertEqual(v["B-TRANS"], "seg=False parsed=False")
    def test_negative_forwarded_presence_and_missing_refusal(self):
        v = self.vals
        self.assertEqual(v["C-COUNTS"], v["A-COUNTS"]); self.assertEqual(v["C-TRANS"], "seg=True parsed=True")
        self.assertEqual(v["E-REFUSED"], "jval=True trans=True")
        for name in ("MetadataReachability.hs", "MetadataPruneCompact.hs", "MetadataPrunePlan.hs"):
            src = (ROOT / "native-hs/driver" / name).read_text(encoding="utf-8")
            code = "\n".join(ln for ln in src.splitlines() if not ln.lstrip().startswith("--"))
            self.assertNotIn("GhcForwarders", code, name)
        reach = (ROOT / "native-hs/driver/MetadataReachability.hs").read_text(encoding="utf-8")
        self.assertIn('lookup "forwarded" fields /= Nothing', reach); self.assertIn("++ seeds", reach)
if __name__ == "__main__": unittest.main()
