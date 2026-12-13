#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 hsprune243 triad: Haskell prune driver vs class-bound forwarding.
Regression (A): a still-reachable forwarded module kept dead rows in the
Linker-validated manifest, but old pruning dropped them, changing the
whole-manifest SHA-256 pinned in the class GhcForwarders attribute.
Positive (+): non-forwarded modules still prune (B), and a forwarded
module no binding reaches is not expanded (D).
Negative (-): "forwarded":false presence still preserves the pair
fail-closed (C) and the driver never recomputes/resigns a digest."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = r"""{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Data.List (intercalate, isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import LinkMetadata (JVal (..), parseCanonical)
import MetadataPruneCompact (CompactValue (..), analyzeCompactLinks, analyzeProjectedLinks, compactReachableKeys, extractProjectedLink, filterCompactLinks, parseCompactDocument, renderSplicedLink)
import MetadataPrunePlan (PruneCounts (..), planMetadataPrune, prunedLinks)
must (Left e) = fail e
must (Right v) = pure v
ident m n = "{\"entity\":\"binding\",\"module\":\"" ++ m ++ "\",\"name\":\"" ++ n ++ "\",\"ns\":\"v\",\"unit\":\"main\"}"
bnd m n extra refs = "{" ++ extra ++ "\"id\":" ++ ident m n ++ ",\"kind\":\"function\",\"refs\":[" ++ intercalate "," (map (uncurry ident) refs) ++ "]}"
man m rows stat = "{\"bindings\":[" ++ rows ++ "],\"constructors\":[],\"format\":\"ghc-jvm-link\",\"module\":\"" ++ m ++ "\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\"" ++ stat ++ ",\"version\":3}"
entryT = "{\"declaring_module\":\":Main\",\"entry\":" ++ ident ":Main" "main" ++ ",\"io\":true,\"schema\":1}"
rowName (CObj fs) = case lookup "id" fs of
  Just (CObj is) -> case lookup "name" is of Just (CStr s) -> T.unpack s; _ -> "?"
  _ -> "?"
rowName _ = "?"
namesOf (CObj fs) = case lookup "bindings" fs of Just (CArr rows) -> map rowName rows; _ -> []
namesOf _ = []
statN (CObj fs) = case lookup "static_defs" fs of Just (CArr rows) -> length rows; _ -> 0
statN _ = 0
jRowName (JObj fs) = case lookup "id" fs of
  Just (JObj is) -> case lookup "name" is of Just (JStr s) -> s; _ -> "?"
  _ -> "?"
jRowName _ = "?"
jNamesOf (JObj fs) = case lookup "bindings" fs of Just (JArr rows) -> map jRowName rows; _ -> []
jNamesOf _ = []
mods = [":Main", "Lib", "Other"]
scene label extra target = do
  let libRows = intercalate "," [bnd "Lib" "f" extra [("Lib", "g")], bnd "Lib" "g" "" [], bnd "Lib" "dead" "" [("Other", "x")]]
      otherRows = intercalate "," [bnd "Other" "x" "" [], bnd "Other" "y" "" []]
      mainRow = bnd ":Main" "main" "" [target]
      libStat = ",\"static_defs\":[{\"args\":[],\"id\":" ++ ident "Lib" "orphan" ++ "}]"
      texts = [man ":Main" mainRow "", man "Lib" libRows libStat, man "Other" otherRows ""]
  entryC <- must (parseCompactDocument "entry" (T.pack entryT))
  linkCs <- mapM (\t -> must (parseCompactDocument "link" (T.pack t))) texts
  reach <- must (analyzeCompactLinks entryC linkCs)
  let keys = compactReachableKeys reach
  (filtered, counts) <- must (filterCompactLinks keys linkCs)
  projs <- mapM (\t -> must (extractProjectedLink (T.pack t))) texts
  reachP <- must (analyzeProjectedLinks entryC projs)
  (payload, _, _) <- must (renderSplicedLink keys "Lib.link.json" (T.pack (texts !! 1)))
  let spliced = E.decodeUtf8 payload
  entryJ <- must (parseCanonical entryT)
  linksJ <- mapM must (map parseCanonical texts)
  plan <- must (planMetadataPrune entryJ linksJ)
  let named f xs = intercalate " " [m ++ "=" ++ intercalate "+" ns | (m, ns) <- zip mods (map f xs)]
  putStrLn (label ++ " DOM " ++ named namesOf filtered)
  putStrLn (label ++ " JVAL " ++ named jNamesOf (prunedLinks plan))
  putStrLn (label ++ " STAT " ++ show (map statN filtered))
  putStrLn (label ++ " PROJ " ++ show (compactReachableKeys reachP == keys))
  putStrLn (label ++ " SPLICE dead=" ++ show ("\\\"name\\\":\\\"dead\\\"" `isInfixOf` T.unpack spliced) ++ " orphan=" ++ show ("\\\"name\\\":\\\"orphan\\\"" `isInfixOf` T.unpack spliced))
  putStrLn (label ++ " COUNTS " ++ show (keptBindings counts) ++ "/" ++ show (originalBindings counts))
main = do
  scene "A" "\"forwarded\":true," ("Lib", "f")
  scene "B" "" ("Lib", "f")
  scene "C" "\"forwarded\":false," ("Lib", "f")
  scene "D" "\"forwarded\":true," ("Other", "y")
"""
class Hsprune243TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-hsprune243-"); cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name); (work / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat",
               "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wmissing-export-lists",
               "-Wno-name-shadowing", f"-i{ROOT}/native-hs/driver",
               "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "text",
               "Probe.hs", "-o", "probe"]
        res = subprocess.run(cmd, cwd=work, timeout=600, capture_output=True)
        if res.returncode != 0:
            raise AssertionError("probe build refused:\n" + res.stderr.decode("utf-8", "replace"))
        out = subprocess.run([str(work / "probe")], cwd=work, timeout=60, capture_output=True, text=True)
        assert out.returncode == 0, f"probe crashed:\n{out.stdout}\n{out.stderr}"
        cls.vals = {}
        for line in out.stdout.splitlines():
            p = line.split(" ", 2)
            if len(p) == 3: cls.vals[p[0] + "-" + p[1]] = p[2]
    def test_regression_forwarded_module_preserved_whole(self):
        v = self.vals
        self.assertEqual(v["A-DOM"], ":Main=main Lib=f+g+dead Other=x")
        self.assertEqual(v["A-JVAL"], v["A-DOM"])
        self.assertEqual(v["A-STAT"], "[0,1,0]")
        self.assertEqual(v["A-PROJ"], "True")
        self.assertEqual(v["A-SPLICE"], "dead=True orphan=True")
        self.assertEqual(v["A-COUNTS"], "5/6")
    def test_positive_pruning_still_applies_elsewhere(self):
        v = self.vals
        self.assertEqual(v["B-DOM"], ":Main=main Lib=f+g Other=")
        self.assertEqual(v["B-STAT"], "[0,0,0]")
        self.assertEqual(v["B-SPLICE"], "dead=False orphan=False")
        self.assertEqual(v["B-COUNTS"], "3/6")
        self.assertEqual(v["D-DOM"], ":Main=main Lib= Other=y")
        self.assertEqual(v["D-STAT"], "[0,0,0]")
        self.assertEqual(v["D-COUNTS"], "2/6")
        self.assertEqual(v["D-JVAL"], v["D-DOM"])
    def test_negative_forwarded_presence_failclosed_no_resign(self):
        v = self.vals
        self.assertEqual(v["C-DOM"], v["A-DOM"])
        self.assertEqual(v["C-SPLICE"], "dead=True orphan=True")
        for name in ("MetadataReachability.hs", "MetadataPruneCompact.hs", "MetadataPrunePlan.hs"):
            src = (ROOT / "native-hs/driver" / name).read_text(encoding="utf-8")
            code = "\n".join(ln for ln in src.splitlines() if not ln.lstrip().startswith("--"))
            self.assertNotIn("GhcForwarders", code, name)
        linker = (ROOT / "jvm/rts/src/ghcjvm/rts/Linker.java").read_text(encoding="utf-8")
        self.assertIn("digest of the entire paired manifest", linker)
        reach = (ROOT / "native-hs/driver/MetadataReachability.hs").read_text(encoding="utf-8")
        self.assertIn('lookup "forwarded" fields /= Nothing', reach)
if __name__ == "__main__": unittest.main()
