#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 annotprune280 triad: optional displayExceptionWithInfo root.

Regression: an unreferenced GHC.Internal.Exception.Type.
displayExceptionWithInfo binding was pruned, so the JVM exception
renderer could not be rooted; before this fix every pruning path
reported roots=1/reach=False for it.
Positive (+): the exact unnumbered display binding joins the entry
root on all three pruning paths (MetadataReachability DOM, compact
DOM, projected), coexists with flushStdHandles, and its absence is
acceptable (roots=1).
Negative (-): a numbered (ord) or id-module-mismatched display
binding is not rooted; two display candidates refuse with the exact
ambiguous message; when flush and display are both ambiguous the
older flush refusal keeps precedence. The legacy MetadataPrunePlan
path calls analyzeReachability, so it agrees (roots=2, asserted here).
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest, os
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = r"""{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import qualified Data.Set as Set
import qualified Data.Text as T
import LinkMetadata (JVal (..), renderCanonical)
import MetadataReachability (Reachability (..), analyzeReachability)
import MetadataPruneCompact (analyzeCompactLinks, analyzeProjectedLinks,
  compactReachableKeys, compactRootKeys, extractProjectedLink, parseCompactDocument)
import MetadataPrunePlan (PrunePlan (..), planMetadataPrune)
must :: Either String a -> IO a
must (Left e) = fail e
must (Right v) = pure v
refusalMsg :: Either String a -> String
refusalMsg (Left m) = m
refusalMsg (Right _) = "accepted"
ident :: String -> String -> String -> JVal -> JVal
ident m n ns extra = case extra of
  JObj fields -> JObj ([("entity", JStr "binding"), ("module", JStr m), ("name", JStr n), ("ns", JStr ns)] ++ fields ++ [("unit", JStr "main")])
  _ -> JObj [("entity", JStr "binding"), ("module", JStr m), ("name", JStr n), ("ns", JStr ns), ("unit", JStr "main")]
bnd :: JVal -> JVal
bnd i = JObj [("id", i), ("kind", JStr "function"), ("refs", JArr [])]
link :: String -> [JVal] -> JVal
link m bs = JObj [("bindings", JArr bs), ("constructors", JArr []), ("format", JStr "ghc-jvm-link"), ("module", JStr m), ("rts_abi", JStr "ghc-jvm-rts-0.4-draft"), ("version", JNum 3)]
rootId :: JVal
rootId = ident ":Main" "main" "v" (JObj [])
flushId :: String -> JVal
flushId ns = ident "GHC.Internal.TopHandler" "flushStdHandles" ns (JObj [])
displayId :: String -> JVal
displayId ns = ident "GHC.Internal.Exception.Type" "displayExceptionWithInfo" ns (JObj [])
numberedDisplayId :: JVal
numberedDisplayId = ident "GHC.Internal.Exception.Type" "displayExceptionWithInfo" "v" (JObj [("ord", JNum 1)])
mismatchDisplayId :: JVal
mismatchDisplayId = ident "Main" "displayExceptionWithInfo" "v" (JObj [])
dispKey :: String
dispKey = renderCanonical (displayId "v")
entryJ :: JVal
entryJ = JObj [("declaring_module", JStr "Main"), ("entry", rootId), ("io", JBool True), ("schema", JNum 1)]
mainLink :: JVal
mainLink = link "Main" [bnd rootId]
flushMsg, dispMsg :: String
flushMsg = "ambiguous GHC.Internal.TopHandler.flushStdHandles root"
dispMsg = "ambiguous GHC.Internal.Exception.Type.displayExceptionWithInfo root"
scene :: String -> [JVal] -> IO ()
scene label links = do
  reach <- must (analyzeReachability entryJ links)
  entryC <- must (parseCompactDocument "entry" (T.pack (renderCanonical entryJ)))
  linkCs <- mapM (\v -> must (parseCompactDocument "link" (T.pack (renderCanonical v)))) links
  comp <- must (analyzeCompactLinks entryC linkCs)
  projs <- mapM (\v -> must (extractProjectedLink (T.pack (renderCanonical v)))) links
  proj <- must (analyzeProjectedLinks entryC projs)
  let showScene path roots reached = putStrLn (label ++ " " ++ path ++ " roots=" ++ show (length roots) ++ " disp=" ++ show (dispKey `elem` roots) ++ " reach=" ++ show (dispKey `elem` reached))
  showScene "REACH" (rootKeys reach) (reachableKeys reach)
  showScene "COMP" (compactRootKeys comp) (Set.toList (compactReachableKeys comp))
  showScene "PROJ" (compactRootKeys proj) (Set.toList (compactReachableKeys proj))
sceneRefused :: String -> [JVal] -> String -> IO ()
sceneRefused label links expected = do
  entryC <- must (parseCompactDocument "entry" (T.pack (renderCanonical entryJ)))
  linkCs <- mapM (\v -> must (parseCompactDocument "link" (T.pack (renderCanonical v)))) links
  projs <- mapM (\v -> must (extractProjectedLink (T.pack (renderCanonical v)))) links
  let paths = [ ("REACH", refusalMsg (analyzeReachability entryJ links))
              , ("COMP", refusalMsg (analyzeCompactLinks entryC linkCs))
              , ("PROJ", refusalMsg (analyzeProjectedLinks entryC projs)) ]
  mapM_ (\(p, m) -> putStrLn (label ++ " " ++ p ++ " refused=" ++ show (m == expected))) paths
main :: IO ()
main = do
  let typeLink bs = link "GHC.Internal.Exception.Type" bs
      topLink bs = link "GHC.Internal.TopHandler" bs
  scene "R" [mainLink, typeLink [bnd (displayId "v")]]
  scene "P-ABSENT" [mainLink]
  scene "P-BOTH" [mainLink, typeLink [bnd (displayId "v")], topLink [bnd (flushId "v")]]
  scene "N-NUMBERED" [mainLink, typeLink [bnd numberedDisplayId]]
  scene "N-MISMATCH" [mainLink, typeLink [bnd mismatchDisplayId]]
  sceneRefused "N-AMBIG" [mainLink, typeLink [bnd (displayId "v"), bnd (displayId "w")]] dispMsg
  sceneRefused "N-BOTHAMBIG" [mainLink, topLink [bnd (flushId "v"), bnd (flushId "w")], typeLink [bnd (displayId "v"), bnd (displayId "w")]] flushMsg
  plan <- must (planMetadataPrune entryJ [mainLink, typeLink [bnd (displayId "v")]])
  putStrLn ("LEGACY ROOT roots=" ++ show (length (rootKeys (planReachability plan))))
"""
class Annotprune280TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-annot280-"); cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name); (work / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wmissing-export-lists", "-Wno-name-shadowing", f"-i{ROOT}/native-hs/driver", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "text", "Probe.hs", "-o", "probe"]
        res = subprocess.run(cmd, cwd=work, timeout=600, capture_output=True)
        if res.returncode != 0: raise AssertionError("probe build refused:\n" + res.stderr.decode("utf-8", "replace"))
        out = subprocess.run([str(work / "probe")], cwd=work, timeout=60, capture_output=True, text=True)
        assert out.returncode == 0, f"probe crashed:\n{out.stdout}\n{out.stderr}"
        cls.vals = {(p[0] + "-" + p[1]): p[2] for line in out.stdout.splitlines() if len(p := line.split(" ", 2)) == 3}
    def check_scene(self, label, roots, disp, reach):
        for path in ("REACH", "COMP", "PROJ"):
            self.assertEqual(self.vals[f"{label}-{path}"], f"roots={roots} disp={disp} reach={reach}", path)
    def test_regression_display_rooted_on_all_paths(self):
        self.check_scene("R", 2, True, True)
    def test_positive_absent_and_flush_coexists(self):
        self.check_scene("P-ABSENT", 1, False, False)
        self.check_scene("P-BOTH", 3, True, True)
    def test_negative_numbered_and_mismatched_not_rooted(self):
        self.check_scene("N-NUMBERED", 1, False, False)
        self.check_scene("N-MISMATCH", 1, False, False)
    def test_negative_ambiguous_refusals(self):
        for path in ("REACH", "COMP", "PROJ"):
            self.assertEqual(self.vals[f"N-AMBIG-{path}"], "refused=True", path)
            self.assertEqual(self.vals[f"N-BOTHAMBIG-{path}"], "refused=True", path)
    def test_legacy_plan_agrees(self):
        self.assertEqual(self.vals["LEGACY-ROOT"], "roots=2")
if __name__ == "__main__": unittest.main()
