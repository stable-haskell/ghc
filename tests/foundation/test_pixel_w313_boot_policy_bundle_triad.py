#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Wave 313 slot 06 boot/bundle policy modules.

Regression: BootArchiveReuse imported Data.Set (containers), which is
absent from its declared neighbour-check package set
(base/directory/filepath/unix), so that check could not build at all;
its copy path also let an fdToHandle failure escape as a raw IOException
instead of a refusal. A bundled probe compiled with exactly the declared
packages exercises the fixed manifest/binding surface directly.
Positive (+): a well-formed manifest parses, canonical JSON accepts
sorted keys at the depth boundary, and an in-range /dev/fd/N matches.
Negative (-): duplicate/unknown manifest keys, uppercase SHA text,
fresh-path collisions through spelling variants, duplicate canonical
keys, raw surrogates, over-deep nesting and leading-zero FDs refuse.
"""
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HARNESS = r'''
module Main where
import BootArchiveReuse (declineForFresh, parseBootArchiveManifest)
import BootCanonicalJson (decodeBootCanonical)
import CompilerFrontendPipePolicy (matchesFrontendPipeFdPath)
import Control.Monad (unless)
import Data.Char (chr)
sha :: String
sha = replicate 64 'a'
row :: String -> String
row p = "{\"path\":\"" ++ p ++ "\",\"sha256\":\"" ++ sha ++ "\"}"
manifest :: String
manifest = "{" ++ intercalate "," fields ++ "}"
  where
    intercalate s xs = case xs of
      [] -> ""; [x] -> x; (x:rest) -> x ++ s ++ intercalate s rest
    fields =
      [ "\"manifest\":\"boot-archive-manifest/2\""
      , "\"archive\":" ++ row "a.jar", "\"index\":" ++ row "idx.json"
      , "\"docs\":[" ++ row "doc1.jstg" ++ "]"
      , "\"frontend_sha256\":\"" ++ sha ++ "\""
      , "\"toolchain\":{\"ghc_version\":\"9.14.1\",\"jdk_profile\":\"temurin-25\"}"
      , "\"writer_version\":\"w1\""
      , "\"profile\":{\"ghc_jvm_link_schema\":\"3\"}"
      , "\"producer\":{\"kind\":\"native\",\"bootstrap_only\":true}"
      , "\"licenses\":[]", "\"classes\":[\"A.class\"]"
      , "\"link_metadata\":[\"A.link.json\"]"
      , "\"producer_inputs\":[{\"name\":\"bcprov.jar\",\"sha256\":\"" ++ sha
          ++ "\"},{\"name\":\"compiler.jar\",\"sha256\":\"" ++ sha
          ++ "\"},{\"name\":\"rts.jar\",\"sha256\":\"" ++ sha ++ "\"}]"
      , "\"feature_manifest_sha256\":\"" ++ sha ++ "\""
      , "\"producer_receipt_sha256\":\"" ++ sha ++ "\"" ]
bad :: String -> Bool
bad raw = case parseBootArchiveManifest "/m/boot-archive-manifest.json" raw of
  Left _ -> True; Right _ -> False
good :: String -> Bool
good raw = case parseBootArchiveManifest "/m/boot-archive-manifest.json" raw of
  Left _ -> False; Right _ -> True
main :: IO ()
main = do
  let dupTop = "{\"archive\":" ++ row "a.jar" ++ "," ++ drop 1 manifest
      unknown = "{\"bogus\":0," ++ drop 1 manifest
      upperSha = replaceFirst sha (replicate 64 'A') manifest
      replaceFirst needle repl (x:rest)
        | needle `isPrefixOf` (x:rest) = repl ++ drop (length needle) (x:rest)
        | otherwise = x : replaceFirst needle repl rest
        where isPrefixOf [] _ = True
              isPrefixOf (_:_) [] = False
              isPrefixOf (a:as) (b:bs) = a == b && isPrefixOf as bs
      replaceFirst _ _ [] = []
      deep n = replicate n '[' ++ "0" ++ replicate n ']'
      checks =
        [ good manifest
        , bad dupTop, bad unknown, bad upperSha
        , declineForFresh ["/b/doc.jstg"] ["/b/./doc.jstg"] /= Nothing
        , declineForFresh ["/b/doc.jstg"] ["/b/other.jstg"] == Nothing
        , either (const False) (const True) (decodeBootCanonical "{\"a\":0}")
        , either (const True) (const False) (decodeBootCanonical "{\"a\":0,\"a\":1}")
        , either (const True) (const False) (decodeBootCanonical ("\"" ++ [chr 0xd800] ++ "\""))
        , either (const False) (const True) (decodeBootCanonical (deep 512))
        , either (const True) (const False) (decodeBootCanonical (deep 513))
        , matchesFrontendPipeFdPath "/dev/fd/3"
        , not (matchesFrontendPipeFdPath "/dev/fd/03")
        , not (matchesFrontendPipeFdPath "/dev/fd/4096")
        , not (matchesFrontendPipeFdPath "/dev/fd/3/x")
        ]
  unless (and checks) $ error ("probe failures: " ++ show (map (== False) checks))
  putStrLn ("W313PROBE " ++ show (length checks) ++ " ok")
'''


class W313BootPolicyBundleTriad(unittest.TestCase):
    def test_probe_declared_packages_triad(self):
        src = (ROOT / "native-hs/driver/BootArchiveReuse.hs").read_text()
        self.assertNotIn("Data.Set", src)
        self.assertNotIn("containers", src.split("module BootArchiveReuse")[1].split(") where")[0])
        ghc = shutil.which("ghc-9.14.1") or shutil.which("ghc")
        self.assertIsNotNone(ghc, "pinned ghc not on PATH")
        env = dict(os.environ)
        env.pop("GHCRTS", None)
        with tempfile.TemporaryDirectory(prefix="w313-probe-") as td:
            td = Path(td)
            (td / "Probe.hs").write_text(HARNESS)
            build = subprocess.run(
                [ghc, "--make", "-Wall", "-Werror", "-hide-all-packages",
                 "-package", "base", "-package", "directory",
                 "-package", "filepath", "-package", "unix",
                 "-i" + str(ROOT / "native-hs/driver"),
                 "-i" + str(ROOT / "native-hs/jstg"),
                 str(td / "Probe.hs"), "-outputdir", str(td / "obj"),
                 "-o", str(td / "probe")],
                capture_output=True, text=True, timeout=900, env=env)
            self.assertEqual(build.returncode, 0, build.stdout + build.stderr)
            run = subprocess.run([str(td / "probe")], capture_output=True,
                                 text=True, timeout=300, env=env)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            self.assertIn("W313PROBE 15 ok", run.stdout)


if __name__ == "__main__":
    unittest.main()
