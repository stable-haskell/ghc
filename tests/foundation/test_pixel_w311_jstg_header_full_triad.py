#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w311 JSTG header/let/bounded-input audit.

Defects (verified failing-first as pass): LetValidate admitted
duplicate binders, a non-rec self-capture cycle, and duplicate
closure args; LowerAddLiteral folded unbounded numerics. Regression
refuses those; positives (rec capture, distinct binders, astral at
byte cap 4 = 4 bytes/1 char, header ABI pairs, int64 bounds) pass;
negatives (byte cap 3, bad UTF-8, ABI V2.6, version V1.2, overflow)
refuse. One probe binary built with pinned GHC.
"""
from __future__ import annotations
import copy, json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
JSTG = ROOT / "native-hs" / "jstg"
PROBE = r'''
module Main (main) where
import BoundedInput (BoundedInput (..), InputFailure (..), readBoundedInput)
import HeaderValidate (validateHeader)
import Jstg.Json (parseJson)
import LetValidate (validateLet)
import LowerAddLiteral (requireAddLiteralWorker)
import System.Environment (getArgs)
import System.IO (IOMode (ReadMode), hGetContents', hSetEncoding, utf8, withFile)
import Validate (Verdict (..))
cls :: Verdict -> String
cls Pass = "pass"
cls (Fail m) = "fail " ++ takeWhile (/= ' ') m
cls (Uncovered _) = "uncovered"
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["bounded", capS, path] -> do
      r <- readBoundedInput (read capS) path
      case r of
        Right v -> putStrLn ("ok " ++ show (byteCount v) ++ " " ++ show (length (decodedText v)))
        Left (InputTooLarge {}) -> putStrLn "toolarge"
        Left (InputUtf8Failure {}) -> putStrLn "badutf8"
        Left (InvalidCap {}) -> putStrLn "invalidcap"
        Left (InputIOFailure {}) -> putStrLn "iofailure"
    [mode, path] -> do
      s <- withFile path ReadMode $ \h -> hSetEncoding h utf8 >> hGetContents' h
      case parseJson s of
        Left e -> putStrLn ("parse-error " ++ e)
        Right v -> case mode of
          "header" -> putStrLn (cls (validateHeader v))
          "let" -> putStrLn (cls (validateLet v))
          "worker" -> case requireAddLiteralWorker v of
            Right n -> putStrLn ("accept " ++ show n)
            Left msg -> putStrLn ("refuse " ++ msg)
          _ -> putStrLn "bad-mode"
    _ -> putStrLn "usage"
'''
I = {"entity": "binding", "name": "y", "ns": "v", "ord": 1}
I2 = {"entity": "binding", "name": "z", "ns": "v", "ord": 2}
def binder(i): return {"id": i, "reps": ["lifted"]}
def closure(args=(), free=()):
    return {"args": [binder(a) for a in args], "body": {"e": "lit"},
            "ccs": "dont-care", "free": list(free), "kind": "closure",
            "update": "reentrant"}
def letdoc(rec, binds): return {"binds": binds, "body": {"e": "lit"}, "e": "let", "rec": rec}
def bind(i, rhs): return {"binder": binder(i), "rhs": rhs}
def worker(lit):
    arg = {"entity": "binding", "name": "ww", "ns": "v", "ord": 0}
    ident = {"entity": "binding", "module": "ScalarSupport", "name": "$wplusOne",
             "ns": "v", "unit": "main"}
    return {"binder": {"exported": True, "id": ident, "reps": ["lifted"]},
            "rhs": {"args": [{"id": arg, "reps": ["int"]}],
                    "body": {"args": [{"var": arg}, {"lit": {"l": "number", "type": "int", "value": lit}}],
                             "e": "op", "op": {"k": "primop", "name": "+#"}, "result_reps": ["int"]},
                    "ccs": "dont-care", "free": [], "kind": "closure",
                    "type_reps": ["int"], "update": "reentrant"}}
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc-9.14.1") or shutil.which("ghc")
        if not cls.ghc: raise unittest.SkipTest("no GHC")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w311-"))
        (cls.tmp / "Probe.hs").write_text(PROBE)
        cls.env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        run = subprocess.run([cls.ghc, "--make", "-Wall", "-Werror", "-hide-all-packages",
            "-package", "base", "-package", "bytestring", "-package", "text",
            f"-i{JSTG}", str(cls.tmp / "Probe.hs"), "-outputdir", str(cls.tmp / "out"),
            "-o", str(cls.tmp / "probe")], capture_output=True, text=True,
            timeout=280, env=cls.env, cwd=ROOT)
        if run.returncode != 0: raise AssertionError(run.stdout + run.stderr)
        cls.probe = str(cls.tmp / "probe")
    def run_probe(self, *args):
        run = subprocess.run([self.probe, *args], capture_output=True, text=True, timeout=60, env=self.env, cwd=ROOT)
        self.assertEqual(run.returncode, 0, run.stderr); return run.stdout.strip()
    def doc(self, name, obj):
        p = self.tmp / name; p.write_text(json.dumps(obj)); return str(p)
    def header_base(self):
        return json.loads((JSTG / "fixtures/header-native/pos-baseline.json").read_text())
    def test_regression_let_dup_and_cycle(self):
        for name, obj in [("dup", letdoc(False, [bind(I, closure()), bind(I, closure())])),
                          ("cyc", letdoc(False, [bind(I, closure(free=[I]))])),
                          ("duparg", letdoc(False, [bind(I, closure(args=[I, I]))]))]:
            self.assertEqual(self.run_probe("let", self.doc(name + ".json", obj)), "fail R-LET:")
    def test_positive(self):
        rec = letdoc(True, [bind(I, closure(free=[I]))])
        self.assertEqual(self.run_probe("let", self.doc("rec.json", rec)), "pass")
        outer = {"entity": "binding", "name": "o", "ns": "v", "ord": 9}
        two = letdoc(False, [bind(I, closure()), bind(I2, closure(free=[outer]))])
        self.assertEqual(self.run_probe("let", self.doc("two.json", two)), "pass")
        ok = letdoc(False, [bind(I, closure(args=[I, I2]))])
        self.assertEqual(self.run_probe("let", self.doc("ok.json", ok)), "pass")
        p = self.tmp / "a.bin"; p.write_bytes("😀".encode())
        self.assertEqual(self.run_probe("bounded", "4", str(p)), "ok 4 1")
        for ver in ("2.2-draft", "2.3-draft"):
            d = copy.deepcopy(self.header_base()); d["version"] = ver
            d["profile"]["jstg_abi"] = "jstg-" + ver
            self.assertEqual(self.run_probe("header", self.doc("h.json", d)), "pass")
        for lit in ("9223372036854775807", "-9223372036854775808"):
            self.assertEqual(self.run_probe("worker", self.doc("w.json", worker(lit))), f"accept {lit}")
    def test_negative(self):
        p = self.tmp / "a.bin"; p.write_bytes("😀".encode())
        self.assertEqual(self.run_probe("bounded", "3", str(p)), "toolarge")
        bad = self.tmp / "bad.bin"; bad.write_bytes(b"\xff")
        self.assertEqual(self.run_probe("bounded", "4", str(bad)), "badutf8")
        self.assertEqual(self.run_probe("bounded", "-1", str(bad)), "invalidcap")
        d = copy.deepcopy(self.header_base()); d["version"] = "2.3-draft"
        self.assertEqual(self.run_probe("header", self.doc("hm.json", d)), "fail V2.6")
        d = copy.deepcopy(self.header_base()); d["version"] = "2.4-draft"
        d["profile"]["jstg_abi"] = "jstg-2.4-draft"
        self.assertEqual(self.run_probe("header", self.doc("hv.json", d)), "fail V1.2")
        d = copy.deepcopy(self.header_base()); d["profile"]["word_bits"] = 32
        self.assertEqual(self.run_probe("header", self.doc("hw.json", d)), "fail V2.6")
        for lit, needle in [("9223372036854775808", "out of int64 range"),
                            ("9" * 5000, "out of int64 range"), ("01", "leading zeros")]:
            out = self.run_probe("worker", self.doc("wn.json", worker(lit)))
            self.assertTrue(out.startswith("refuse ") and needle in out, out)
if __name__ == "__main__":
    unittest.main()
