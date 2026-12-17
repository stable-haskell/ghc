#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w312 JSTG header/bounded audit (slot 06).
Regression (observed pre-fix): SchemaValidate counted characters for its
1048576 string bound, admitting 262145 astral chars (1048580 UTF-8 bytes).
The bound is now a UTF-8 byte count; T1Encoder 4096 cap likewise bytes.
+: exact byte bounds pass, baseline header passes, bounded cap 12 admits
3 astral chars as 12 bytes, T1 render deterministic. -: over-byte strings,
abi/machine/word/version/hash mutants, bounded cap 11, bad T1 inputs refuse.
"""
import json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
BOUND = 1048576
PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import BoundedInput (BoundedInput (..), InputFailure (..), readBoundedInput)
import Data.Char (chr)
import HeaderValidate (validateHeader)
import Jstg.Json (JVal (..), parseJson)
import Lowerer (IrNode (..))
import SchemaValidate (validateSchema)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, utf8, withFile)
import T1Encoder (renderT1)
import Validate (Verdict (..))
cls Pass = "pass"
cls (Fail m) = "fail:" ++ m
cls (Uncovered m) = "uncovered:" ++ m
tiny = JObj [("$defs", JObj [])]
astral = chr 0x1F600
schemaCases = [ ("ascii-max", replicate 1048576 'a'), ("ascii-over", replicate 1048577 'a')
  , ("astral-max", replicate 262144 astral), ("astral-over", replicate 262145 astral)
  , ("ea-max", replicate 524288 (chr 0xE9)), ("ea-over", replicate 524289 (chr 0xE9)) ]
t1cases = [ ("exact", "u", [Param 0, ConstI64 1, PrimAddInt 0 1])
  , ("minmax", "w", [ConstI64 (-9223372036854775808), ConstI64 9223372036854775807])
  , ("nodes64", "w", replicate 64 (Param 0)), ("nodes65", "w", replicate 65 (Param 0))
  , ("empty", "w", []), ("badname", "9w", [Param 0])
  , ("badparam", "w", [Param 64]), ("badconst", "w", [ConstI64 9223372036854775808]) ]
header path = do
  raw <- withFile path ReadMode (\h -> hSetEncoding h utf8 >> hGetContents' h)
  case parseJson raw of
    Left e -> putStrLn (path ++ "=parse:" ++ e)
    Right doc -> putStrLn (path ++ "=" ++ cls (validateHeader doc))
bounded cap path = do
  r <- readBoundedInput cap path
  case r of
    Right v -> putStrLn ("right:" ++ show (byteCount v) ++ ":" ++ show (length (decodedText v)))
    Left (InputTooLarge _ _ n) -> putStrLn ("toobig:" ++ show n)
    Left _ -> putStrLn "other"
main = do
  args <- getArgs
  case args of
    "schema" : _ -> mapM_ (\(n, s) -> putStrLn (n ++ "=" ++ cls (validateSchema tiny (JStr s)))) schemaCases
    "t1" : _ -> mapM_ (\(n, nm, nd) -> putStrLn (n ++ "=" ++ either ("left:" ++) ("right:" ++) (renderT1 nm nd))) t1cases
    "header" : files -> mapM_ header files
    ["bounded", capText, path] -> bounded (read capText) path
    _ -> exitFailure
'''
def _doc(profile=None, **over):
    doc = {"bindings": [], "constructors": [], "externals": [], "format": "jstg",
           "interface": {"hash": "0" * 32, "imports": []}, "module": {"name": "M", "unit": "main"},
           "opt": "O1", "opt_flags": [], "producer": {"frontend": "ghc", "ghc": "9.14"},
           "profile": {"jstg_abi": "jstg-2.3-draft", "machine_model": "jvm64", "profile_id": "p",
                       "source_profile": "s", "word_bits": 64},
           "requires": [], "tycons": [], "version": "2.3-draft"}
    if profile: doc["profile"].update(profile)
    doc.update(over)
    return doc
OUT = {}
def setUpModule():
    ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc")
    if not ghc or not Path(ghc).exists(): return
    tmp = Path(tempfile.mkdtemp(prefix="w312-")); src = tmp / "Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
    binp = tmp / "bin"; binp.mkdir()
    cmd = [ghc, "--make", "-Wall", "-Werror", "-hide-all-packages", "-package", "base",
           "-package", "bytestring", "-package", "text", "-inative-hs/jstg", str(src),
           "-outputdir", str(tmp / "obj"), "-o", str(binp / "probe")]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=280, cwd=ROOT, env=env)
    assert proc.returncode == 0, proc.stderr[-3000:]
    def run(*a):
        p = subprocess.run([str(binp / "probe"), *a], capture_output=True, text=True, timeout=120, cwd=ROOT, env=env)
        assert p.returncode == 0, p.stderr[-2000:]
        return p.stdout
    OUT["schema"] = dict(l.split("=", 1) for l in run("schema").splitlines() if "=" in l)
    OUT["t1"] = run("t1"); OUT["t1b"] = run("t1")
    docs = tmp / "docs"; docs.mkdir()
    mutants = {"base": _doc(), "abi": _doc({"jstg_abi": "jstg-2.2-draft"}),
               "machine": _doc({"machine_model": "JVM64"}), "word": _doc({"word_bits": 64.0}),
               "ver": _doc({"jstg_abi": "jstg-2.4-draft"}, version="2.4-draft"),
               "hash": _doc(interface={"hash": "A" * 32, "imports": []})}
    paths = []
    for name, doc in mutants.items():
        p = docs / (name + ".json"); p.write_text(json.dumps(doc), encoding="utf-8"); paths.append(str(p))
    OUT["header"] = {Path(h).stem: v for h, _, v in (l.rpartition("=") for l in run("header", *paths).splitlines())}
    blob = tmp / "astral.bin"; blob.write_bytes(("\U0001F600" * 3).encode())
    OUT["bounded12"] = run("bounded", "12", str(blob)).strip()
    OUT["bounded11"] = run("bounded", "11", str(blob)).strip()
def _need(test):
    if not OUT: test.skipTest("no GHC available (PINNED_GHC/ghc)")
class W312Regression(unittest.TestCase):
    def test_byte_bound_mirror_refused_before(self):
        self.assertLessEqual(len("\U0001F600" * 262145), BOUND)
        self.assertGreater(len(("\U0001F600" * 262145).encode()), BOUND)
    def test_over_byte_bound_refuses(self):
        _need(self)
        self.assertEqual(OUT["schema"]["astral-over"], "uncovered:string exceeds string/scalar bound"); self.assertTrue(OUT["schema"]["ea-over"].startswith("uncovered:"))
class W312Positive(unittest.TestCase):
    def test_exact_byte_bounds_pass(self):
        _need(self)
        for n in ("ascii-max", "astral-max", "ea-max"): self.assertEqual(OUT["schema"][n], "pass", n)
    def test_header_baseline_and_bounded_pass(self):
        _need(self)
        self.assertEqual(OUT["header"]["base"], "pass"); self.assertEqual(OUT["bounded12"], "right:12:3")
    def test_t1_exact_and_deterministic(self):
        _need(self)
        self.assertIn("exact=right:(irv0 0 u (param 0) (const 1) (add 0 1))", OUT["t1"])
        self.assertIn("minmax=right:(irv0 0 w (const -9223372036854775808)", OUT["t1"])
        self.assertEqual(OUT["t1"], OUT["t1b"])
class W312Negative(unittest.TestCase):
    def test_ascii_over_and_header_mutants_refuse(self):
        _need(self)
        self.assertTrue(OUT["schema"]["ascii-over"].startswith("uncovered:"))
        for name, needle in (("abi", "V2.6 #/profile/jstg_abi"), ("machine", "V2.6 #/profile/machine_model"),
                             ("word", "V2.6 #/profile/word_bits"), ("ver", "V1.2 #/version"), ("hash", "V2.7 #/interface/hash")):
            self.assertTrue(OUT["header"][name].startswith("fail:"), name)
            self.assertIn(needle, OUT["header"][name], name)
    def test_bounded_and_t1_refusals(self):
        _need(self)
        self.assertEqual(OUT["bounded11"], "toobig:12")
        for n in ("nodes65", "empty", "badname", "badparam", "badconst"): self.assertIn(n + "=left:", OUT["t1"], n)
if __name__ == "__main__": unittest.main()
