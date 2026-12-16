#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave 307 slot 01 triad: static data labels in production statics.

Regression: Pixel ``th:T16180`` / ``rts:T7160`` died at compile time with
``Main: invalid static literal for addr``. Both carry a foreign data
import (``foreign import ccall "&_mydata"`` / ``"&debugBelch2"``), whose
pinned STG shape is a static ``Ptr``/``FunPtr`` constructor over a
``LabelLit _ "data"`` on an ``addr`` field. ``JvmProductionStatics.arg``
admitted only pinned bytestring data and three pinned *function* labels,
so every other data label fell through to the refusal -- pre-empting the
RTS Linker's designed contract (D-090: a recorded data label resolves
natively under ``ghcjvm.allowUserFfi`` and refuses fail-closed otherwise).

Positive: valid data labels on ``addr`` plan ``ArgLabel``; pinned
function labels, pinned bytestring data, and null addresses are unchanged.
Negative: data labels on value reps, empty/whitespace names, the scheduler
``enabled_capabilities`` cell, pinned-stub names spelled as data, unknown
label kinds, and string literals in static args all still refuse.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "w307" / "harness"

HARNESS = r"""
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionStatics (dataManifest)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "Main"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just moduleName) ns n Nothing Nothing
identOf :: MstgIdent -> L.Identity
identOf i = L.Identity (if miNamespace i == "d" then "constructor" else "binding")
  (maybe "" id (miUnit i)) (maybe "" id (miModule i)) (miName i) (miNamespace i)
  (fmap fromInteger (miOrdinal i)) (miParent i)
mkMod :: [String] -> [MstgArg] -> MstgModule
mkMod reps args = MstgModule unitName moduleName "jvm25" "3.0" [] []
  [MstgDataCon (top "d" "MkT") (top "t" "T") 1 (toInteger (length reps)) (FieldReps (map MstgRep reps))]
  [] [] [MBindGroup False [MstgBind (MstgBinder (top "v" "tbl1") [MstgRep "lifted"] Nothing)
    (MConRhs "singleton" (top "d" "MkT") args Nothing)]]
defArgs :: Either String L.Manifest -> Maybe [L.StaticArg]
defArgs (Right m) = case L.manifestStaticDefs m of [d] -> Just (L.staticDefArgs d); _ -> Nothing
defArgs (Left _) = Nothing
wire :: Either String L.Manifest -> String
wire (Right m) = L.encodeManifest m
wire (Left e) = "LEFT:" ++ e
type Check = (String, Bool, String)
eq :: (Eq a, Show a) => String -> a -> a -> Check
eq n want got = (n, got == want, "want=" ++ show want ++ " got=" ++ show got)
bad :: String -> MstgModule -> Check
bad n mm = case dataManifest identOf mm of
  Left e -> (n, True, e); Right _ -> (n, False, "unexpectedly accepted")
lit :: String -> MstgLit -> MstgModule
lit rep l = mkMod [rep] [MLitArg l]
checks :: [Check]
checks =
  [ eq "R-t16180-mydata" (Just [L.ArgLabel "_mydata"]) (defArgs (dataManifest identOf (lit "addr" (LabelLit "_mydata" "data"))))
  , eq "R-t7160-debugBelch2" (Just [L.ArgLabel "debugBelch2"]) (defArgs (dataManifest identOf (lit "addr" (LabelLit "debugBelch2" "data"))))
  , eq "+wire-label" True ("\"_mydata\"" `isInfixOf` wire (dataManifest identOf (lit "addr" (LabelLit "_mydata" "data"))))
  , eq "+func-pinned-free" (Just [L.ArgLabel "free"]) (defArgs (dataManifest identOf (lit "addr" (LabelLit "free" "function"))))
  , eq "+null-addr" (Just [L.ArgNullAddr]) (defArgs (dataManifest identOf (lit "addr" NullAddrLit)))
  , eq "+data-dollar-digit" (Just [L.ArgLabel "a$b9"]) (defArgs (dataManifest identOf (lit "addr" (LabelLit "a$b9" "data"))))
  , bad "-data-on-word" (lit "word" (LabelLit "_mydata" "data"))
  , bad "-data-empty" (lit "addr" (LabelLit "" "data"))
  , bad "-data-space" (lit "addr" (LabelLit "a b" "data"))
  , bad "-data-enabled-capabilities" (lit "addr" (LabelLit "enabled_capabilities" "data"))
  , bad "-data-stub-name-free" (lit "addr" (LabelLit "free" "data"))
  , bad "-data-stub-name-libdw" (lit "addr" (LabelLit "libdwPoolRelease" "data"))
  , bad "-unknown-what" (lit "addr" (LabelLit "_mydata" "bogus"))
  , bad "-string-lit-arg" (lit "addr" (StringLit "6869"))
  , bad "-func-unpinned" (lit "addr" (LabelLit "main" "function"))
  ]
main :: IO ()
main = do
  let failures = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) failures
  unless (null failures) exitFailure
  putStrLn ("w307-statics ok=" ++ show (length checks))
"""

def pinned_ghc():
    return os.environ.get("PINNED_GHC") or shutil.which("ghc-9.14.1") or shutil.which("ghc") or ""

import os
class W307StaticsTriad(unittest.TestCase):
    def test_statics_data_labels(self):
        ghc = pinned_ghc()
        self.assertTrue(ghc, "pinned GHC not found")
        BUILD.mkdir(parents=True, exist_ok=True)
        (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-hide-all-packages",
               "-package", "base", "-package", "containers", "-package", "bytestring",
               f"-i{ROOT / 'native-hs/mstg'}", f"-i{ROOT / 'native-hs/driver'}",
               f"-i{ROOT / 'native-hs/jstg'}", "-main-is", "Main",
               str(BUILD / "Harness.hs"), "-outputdir", str(BUILD / "obj"),
               "-o", str(BUILD / "harness")]
        proc = subprocess.run(cmd, cwd=str(ROOT), env=env, capture_output=True, text=True, timeout=600)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-3000:])
        res = subprocess.run([str(BUILD / "harness")], cwd=str(ROOT), env=env, capture_output=True, text=True, timeout=60)
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertIn("ok=15", res.stdout)

if __name__ == "__main__":
    unittest.main()
