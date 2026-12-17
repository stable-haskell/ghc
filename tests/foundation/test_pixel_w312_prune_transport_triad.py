#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W312 triad: prune transport/reachability fail-closed defects.

Defects (each reproduced failing-first by the embedded probe):
* slimLinkForIndex dropped the manifest "unit" field, so skeleton
  reachability falsely refused a matching named unit and falsely
  accepted a cross-unit declaring manifest (missing-unit fail-open);
* extractProjectedLink / renderSplicedLink ignored trailing input
  after the top-level link object (corrupt payload accepted);
* projected constructor/binding row labels started at 2, not 0;
* PruneCore reachableSet admitted maxReachEntries+1 distinct names
  (bound checked with >, so a chain of exactly bound+1 returned Right).

(+) valid named-unit slim parity, valid extraction/splice, exactly
bound-sized PruneCore closure, end-to-end valid transport plan.
(-) cross-unit refusal parity, trailing-input refusals, dangling
binding/constructor refs, row-0 malformed labels, over-bound closure,
empty roots, missing ref, trailing bytes inside a transport link.
"""
from __future__ import annotations
import json, os, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHC = "/Users/angerman/.ghcup/bin/ghc-9.14.1"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]

PROBE = r'''
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main where
import qualified Data.Text as T
import qualified Data.Set as S
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import Data.Char (ord)
import Data.List (isInfixOf)
import LinkMetadata (JVal(..))
import MetadataReachability (analyzeReachability)
import MetadataPruneTransport (slimLinkForIndex, planMetadataTransport)
import MetadataPruneCompact (extractProjectedLink, renderSplicedLink)
import qualified PruneCore as PC
chk n c = putStrLn (n ++ if c then "=PASS" else "=FAIL")
ident e m nm u = JObj [("entity",JStr e),("module",JStr m),("name",JStr nm),("ns",JStr "v"),("unit",JStr u)]
entryFor u = JObj [("declaring_module",JStr "Main"),("entry",ident "binding" ":Main" "main" u),("io",JBool True),("schema",JNum 1)]
bind i refs kind = JObj [("id",i),("kind",JStr kind),("refs",JArr refs)]
linkFor u refs = JObj [("bindings",JArr [bind (ident "binding" ":Main" "main" "main") refs "static"]),("constructors",JArr []),("format",JStr "ghc-jvm-link"),("module",JStr "Main"),("rts_abi",JStr "x"),("static_defs",JArr [JObj [("args",JArr []),("id",ident "binding" ":Main" "main" "main")]]),("unit",JStr u),("version",JNum 3)]
goodText = T.pack "{\"bindings\":[{\"id\":{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"static\",\"refs\":[]}],\"constructors\":[],\"format\":\"ghc-jvm-link\",\"module\":\"Main\",\"rts_abi\":\"x\",\"static_defs\":[],\"unit\":\"main\",\"version\":3}"
badBind = T.pack "{\"bindings\":[{}],\"constructors\":[],\"format\":\"ghc-jvm-link\",\"module\":\"Main\",\"rts_abi\":\"x\",\"static_defs\":[],\"version\":3}"
badCtor = T.pack "{\"bindings\":[],\"constructors\":[{}],\"format\":\"ghc-jvm-link\",\"module\":\"Main\",\"rts_abi\":\"x\",\"static_defs\":[],\"version\":3}"
rootKey = "{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"}"
isL (Left _) = True; isL _ = False
contains needle (Left m) = needle `isInfixOf` m
contains _ (Right _) = False
chain n = [(show i, if i < n-1 then [show (i+1)] else []) | i <- [0..n-1]]
main = do
  [goodF, badF] <- getArgs
  chk "slim-cross-refused" (let f = analyzeReachability (entryFor "main") [linkFor "p1-0" []] in
    analyzeReachability (entryFor "main") [slimLinkForIndex (linkFor "p1-0" [])] == f && contains "unit does not agree" f)
  -- named-unit match needs the root identity in the named unit:
  let namedRoot = ident "binding" ":Main" "main" "p1-0"
      namedLink = case linkFor "p1-0" [] of JObj fs -> JObj [if k == "bindings" then (k, JArr [bind namedRoot [] "static"]) else if k == "static_defs" then (k, JArr [JObj [("args",JArr []),("id",namedRoot)]]) else (k,v) | (k,v) <- fs]; _ -> linkFor "p1-0" []
  chk "slim-named-ok" (case analyzeReachability (entryFor "p1-0") [namedLink] of
    Right _ -> analyzeReachability (entryFor "p1-0") [slimLinkForIndex namedLink] == analyzeReachability (entryFor "p1-0") [namedLink]; _ -> False)
  chk "extract-good" (not (isL (extractProjectedLink goodText)))
  chk "extract-trailing" (contains "trailing input" (extractProjectedLink (goodText `T.append` "x")))
  chk "splice-good" (not (isL (renderSplicedLink (S.fromList [rootKey]) "Main.link.json" goodText)))
  chk "splice-trailing" (contains "trailing input" (renderSplicedLink (S.fromList [rootKey]) "Main.link.json" (goodText `T.append` "}{")))
  chk "bind-label-0" (contains "Main: binding 0:" (extractProjectedLink badBind))
  chk "ctor-label-0" (contains "Main: constructor 0:" (extractProjectedLink badCtor))
  chk "dangling-binding" (contains "reachable binding is missing" (analyzeReachability (entryFor "main") [linkFor "main" [ident "binding" "Main" "gone" "main"]]))
  chk "dangling-constructor" (contains "names a missing constructor" (analyzeReachability (entryFor "main") [linkFor "main" [ident "constructor" "Main" "C" "main"]]))
  chk "core-at-bound" (case PC.reachableSet (PC.Roots ["0"]) (chain PC.maxReachEntries) [] of Right ks -> length ks == PC.maxReachEntries; _ -> False)
  chk "core-over-bound" (case PC.reachableSet (PC.Roots ["0"]) (chain (PC.maxReachEntries+1)) [] of Left PC.RefusalTooLarge{} -> True; _ -> False)
  chk "core-empty-roots" (PC.reachableSet (PC.Roots []) [] [] == Left PC.RefusalEmptyRoots)
  chk "core-missing" (PC.reachableSet (PC.Roots ["x"]) [] [] == Left (PC.RefusalMissingRef "x"))
  g <- BS.readFile goodF
  chk "transport-good" (case planMetadataTransport g of Right b -> BS.isInfixOf (BS.pack [fromIntegral (ord c) | c <- "\"kept_bindings\":\"1\""]) b; _ -> False)
  b <- BS.readFile badF
  chk "transport-trailing" (contains "trailing input" (case planMetadataTransport b of Left m -> Left m; Right _ -> Right ()))
'''

def canon(v):
    return json.dumps(v, sort_keys=True, separators=(",", ":"))

def export_bytes(link_text):
    root = {"entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"}
    entry = {"declaring_module": "Main", "entry": root, "io": True, "schema": 1}
    outer = {"entry": canon(entry), "format": "ghc-jvm-metadata-prune-export",
             "links": [{"metadata": link_text, "path": "Main.link.json"}],
             "program_sha256": "0" * 64, "version": 1}
    return canon(outer).encode()

class W312Triad(unittest.TestCase):
    def test_probe(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        root = {"entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"}
        link = {"bindings": [{"id": root, "kind": "static", "refs": []}], "constructors": [],
                "format": "ghc-jvm-link", "module": "Main", "rts_abi": "x",
                "static_defs": [{"args": [], "id": root}], "unit": "main", "version": 3}
        with tempfile.TemporaryDirectory() as td:
            td = Path(td)
            (td / "Probe.hs").write_text(PROBE)
            (td / "good.json").write_bytes(export_bytes(canon(link)))
            (td / "bad.json").write_bytes(export_bytes(canon(link) + "x"))
            env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
            exe = str(td / "probe")
            build = subprocess.run([GHC if Path(GHC).exists() else "ghc", "-O0", *FLAGS,
                                    f"-i{ROOT}/native-hs/driver", f"-i{ROOT}/native-hs/jstg",
                                    f"-outputdir{td}/out", f"-hidir{td}/out", f"-odir{td}/out",
                                    str(td / "Probe.hs"), "-o", exe],
                                   capture_output=True, text=True, env=env, timeout=900)
            self.assertEqual(build.returncode, 0, build.stdout + build.stderr)
            run = subprocess.run([exe, str(td / "good.json"), str(td / "bad.json")],
                                 capture_output=True, text=True, env=env, timeout=600)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            fails = [ln for ln in run.stdout.splitlines() if ln.endswith("=FAIL")]
            self.assertEqual(fails, [], run.stdout)
            for want in ("slim-cross-refused", "extract-trailing", "splice-trailing",
                         "bind-label-0", "ctor-label-0", "core-over-bound",
                         "core-at-bound", "transport-good", "transport-trailing",
                         "dangling-binding", "dangling-constructor"):
                self.assertIn(want + "=PASS", run.stdout)

if __name__ == "__main__":
    unittest.main()
