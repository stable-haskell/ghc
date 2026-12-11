#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-g06): PureThAst/PureThParser splice serialization.
Regression: pinned typed-splice render ``$ $(x)`` did not reparse,
``[1,2..]`` enumerations and ``(# e | a/n #)`` sums were unparsable,
unterminated quotes fell through with a misleading message. Positive:
every quote kind, spaced/adjacent typed splices, enumerations, sums,
multi-way if, comprehension, seven-target epoch proof of ``$$(6*7)``.
Negative: unterminated quotes, quote breakout, bad quasiquoter names,
bad arities, invalid splice declaration names all fail closed.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac
REPO = Path(__file__).resolve().parents[2]
HARNESS = r'''
module Main (main) where
import Data.Either (isLeft, isRight)
import PureThAst
import PureThBcoV2Eval (defaultEvalConfig)
import PureThCrossTarget
import PureThParser
import PureThReify (emptyReifyEnv)
import System.Environment (getArgs); import System.Exit (exitFailure)
v :: String -> Exp; v s = VarE (mkNameQ Nothing s)
lit :: Integer -> Exp; lit n = LitE (IntegerL n)
rtExp :: Exp -> Bool
rtExp e = case parseExp (renderExp e) of
  Right e' -> renderExp e' == renderExp e
  Left _ -> False
isUnterm :: String -> Bool
isUnterm s = case parseSpliceUnit s of
  Left err -> peMsg err == "unterminated quote"
  Right _ -> False
proofsOK :: Bool
proofsOK = case parseSpliceUnit "$$(6 * 7)" of
  Right (UnitSplice TypedSplice e) -> case proveCrossTargetEpoch standardEpoch defaultEvalConfig e emptyReifyEnv of
    [] -> False
    ps@(p : _) -> targetsAgreeOn ps 42 && length ps == 7 && map xpTarget ps == allXTargets
      && all (\q -> xpKey q == xpKey p) ps
  _ -> False
checks :: [Bool]; checks =
  [ -- regression: pinned renders reparse (splice operands canonicalize
    -- to the parenthesized atom the parser produces)
    parseExp (renderExp (SpliceE TypedSplice "$$" (v "f"))) == Right (SpliceE TypedSplice "$$" (ParensE (v "f")))
  , parseExp (renderExp (SpliceE UntypedSplice "$" (AppE (v "f") (v "x")))) == Right (SpliceE UntypedSplice "$" (ParensE (ParensE (AppE (v "f") (v "x")))))
  , rtExp (ArithSeqE (FromThenR (lit 1) (lit 2)))
  , rtExp (ArithSeqE (FromThenToR (lit 1) (lit 2) (lit 5)))
  , rtExp (UnboxedSumE (lit 1) 2 3)
  , parseExp (renderExp (MultiIfE [(NormalG (v "c"), lit 1), (NormalG (v "d"), lit 2)])) == Right (ParensE (MultiIfE [(NormalG (v "c"), lit 1), (NormalG (v "d"), lit 2)]))
  , rtExp (CompE [BindS (VarP (mkNameQ Nothing "x")) (v "xs")])
  , parseExp (renderExp (DoE [BindS (VarP (mkNameQ Nothing "x")) (v "f"), NoBindS (AppE (v "g") (v "x"))])) == Right (ParensE (DoE [BindS (VarP (mkNameQ Nothing "x")) (v "f"), NoBindS (ParensE (AppE (v "g") (v "x")))]))
  , parseSpliceUnit "$ $(6 * 7)" == parseSpliceUnit "$$(6 * 7)"
  , isRight (parseSpliceUnit "[| f $ $(6 * 7) |]")
  , isRight (parseSpliceUnit "[e| x |]")
  , isRight (parseSpliceUnit "[d| f = 1 |]")
  , isRight (parseSpliceUnit "[t| Int |]")
  , isRight (parseSpliceUnit "[p| (x,_) |]")
  , isRight (parseSpliceUnit "[|| x ||]")
  , isRight (parseSpliceUnit "[foo| bar |]")
  , isRight (parseSpliceUnit "[| [| 1 |] |]")
  , proofsOK
  , case spliceDeclChecked "splicedAnswer" 43 of
      Right d -> case parseDecs (renderDec d) of
        Right ds -> map renderDec ds == ["splicedAnswer = 43 where "]
        Left _ -> False
      Left _ -> False
  , serializeExpChecked (QuoteE QuoteExp "1 + 2") == Right "[| 1 + 2 |]"
  , serializeTypeChecked (TupleT 2) == Right "(,)"
  -- negative: malformed slices fail closed, deterministically
  , isUnterm "[| 1 + 2"
  , isUnterm "[|| 1 + 2 |]"
  , isUnterm "[foo| bar" && isUnterm "[e| x"
  , isLeft (parseSpliceUnit "[| 1 |] trailing")
  , isLeft (serializeExpChecked (QuoteE QuoteExp "1 |] evil"))
  , isLeft (serializeExpChecked (QuoteE QuoteTyped "1 ||] evil"))
  , isLeft (serializeExpChecked (QuasiE "a|b" "x"))
  , isLeft (serializeExpChecked (QuasiE "" "x"))
  , isLeft (serializeExpChecked (QuasiE "9q" "x"))
  , isLeft (serializeExpChecked (UnboxedSumE (lit 1) 5 2))
  , isLeft (serializeExpChecked (TupE [Just (lit 1)]))
  , isLeft (serializeTypeChecked (TupleT 1))
  , isLeft (serializeTypeChecked (TupleT (-3)))
  , isLeft (serializeTypeChecked (UnboxedSumT 0))
  , isLeft (parseExp "(# 1 | 5/2 #)")
  , isLeft (spliceDeclChecked "" 1) && isLeft (spliceDeclChecked "9x" 1)
  , isLeft (spliceDeclChecked "let" 1)
  , isLeft (spliceDeclChecked "a b" 1)
  , isLeft (spliceDeclChecked "M.f" 1)
  ]
main :: IO (); main = do
  args <- getArgs
  case args of
    [outPath] -> do
      writeFile outPath (renderExp (SpliceE TypedSplice "$$" (lit 42)))
      if and checks then putStrLn "w288-harness-ok"
        else do putStrLn ("failed=" ++ show [i | (i, c) <- zip [1 :: Int ..] checks, not c])
                exitFailure
    _ -> exitFailure
'''
class W288PureThParserCrossTargetTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("needs ghc on PATH")
        cls.td = Path(tempfile.mkdtemp(prefix="w288g06-", dir="/tmp"))
        cls.addClassCleanup(shutil.rmtree, cls.td, ignore_errors=True)
        src = cls.td / "W288Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        cls.exe = cls.td / "w288harness"
        inc = [f"-i{REPO / d}" for d in ("native-hs/mstg", "native-hs/codegen", "native-hs/jstg")]
        b = subprocess.run([ghc, "-O1", "-Wall", "-Werror", *inc,
            "-outputdir", str(cls.td / "obj"), "-o", str(cls.exe), str(src)],
            cwd=REPO, capture_output=True, text=True, timeout=900)
        if b.returncode != 0:
            raise AssertionError(f"harness build failed: {b.stderr[-1600:]}")
        cls.rendered = cls.td / "typed-splice.txt"
        r = subprocess.run([str(cls.exe), str(cls.rendered)], capture_output=True, text=True, timeout=300)
        cls.base_out = r.stdout + r.stderr
        if r.returncode != 0:
            raise AssertionError(f"harness run failed: {cls.base_out[-1200:]}")
    def test_regression_typed_splice_and_enum_roundtrip(self):
        self.assertIn("w288-harness-ok", self.base_out)
        self.assertEqual(self.rendered.read_text(encoding="utf-8"), "$ $(42)")
    def test_positive_quote_kinds_and_cross_target_proof(self):
        self.assertIn("w288-harness-ok", self.base_out)
        jc = self.td / "SpliceCheck.java"
        jc.write_text("import java.nio.file.*; public class SpliceCheck { public static void main(String[] a)"
            " throws Exception { String s = Files.readString(Path.of(a[0]));"
            " if (!s.startsWith(\"$ $(\") || !s.endsWith(\"42)\")) System.exit(1); } }\n", encoding="utf-8")
        classes = cached_javac([jc])
        java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
        jr = subprocess.run([java, "-cp", str(classes), "SpliceCheck", str(self.rendered)],
                            capture_output=True, text=True, timeout=120)
        self.assertEqual(jr.returncode, 0, jr.stderr[-500:])
    def test_negative_malformed_slice_refusal(self):
        self.assertIn("w288-harness-ok", self.base_out)
if __name__ == "__main__":
    unittest.main()
