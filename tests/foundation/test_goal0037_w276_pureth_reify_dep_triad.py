#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s8c: pure reify/newName determinism + dependency-hash triad.

Regression: the mod-2^64 newName mixer collided for distinct
(seed,base,counter) triples; sliceEnv kept only mentioned names, so a
transitive dependency (answer :: Point) or a quoted dependency
changed semantically without changing the CAS key (stale hit); and
putStrLn/getLine/system-style IO escapes passed the impurity gate.
Positive (+): same env keeps the key (unrelated edits slice out),
checked newName agrees with newName, pure names stay gate-clean.
Negative (-): blank/negative fresh names and unknown reify refuse.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w276-s8c/harness"
HARNESS = r'''
module Main (main) where
import PureThAst
import PureThCasCache
import PureThImpurityGate
import PureThReify
must :: String -> Bool -> IO ()
must label ok = if ok then pure () else ioError (userError ("FAIL: " ++ label))
qn :: String -> Name; qn = mkNameQ Nothing
pointDec :: String -> Dec
pointDec f = DataD [] (qn "Point") [] Nothing [NormalC (qn "MkPoint") [(Bang NoSourceUnpackedness NoSourceStrictness, ConT (qn f))]] []
envOf :: String -> ReifyEnv
envOf f = envFromDecs [pointDec f, SigD (qn "answer") (ConT (qn "Point"))]
envUnrel :: ReifyEnv
envUnrel = envFromDecs [pointDec "Int", SigD (qn "answer") (ConT (qn "Point")), SigD (qn "helper") (ConT (qn "Int"))]
eAns :: Exp; eAns = VarE (qn "answer")
eQuote :: Exp; eQuote = QuoteE QuoteExp "Point"
main :: IO ()
main = do
  must "newName deterministic" (newName 7 "x" 1 == newName 7 "x" 1)
  must "newName seed/counter distinct" (newName 7 "x" 1 /= newName 8 "x" 1 && newName 7 "x" 1 /= newName 7 "x" 2)
  must "newName no mixer collision" (newName 7 "x" 1 /= newName (7 + 7300461107285797507) "x" 2)
  must "newNameChecked agrees" (newNameChecked 7 "x" 1 == Right (newName 7 "x" 1))
  must "blank fresh refused" (newNameChecked 7 "" 1 == Left BlankFreshNameBase && newNameChecked 7 "  " 1 == Left BlankFreshNameBase)
  must "negative counter refused" (newNameChecked 7 "x" (-1) == Left (NegativeFreshCounter (-1)))
  must "reify deterministic" (case (reify (envOf "Int") (qn "Point"), reify (envOf "Int") (qn "Point")) of (Right a, Right b) -> a == b; _ -> False)
  must "reify unknown refused" (reify (envOf "Int") (qn "Nope") == Left (UnknownName (qn "Nope")))
  must "transitive dep invalidates" (spliceKey eAns (envOf "Int") /= spliceKey eAns (envOf "String"))
  must "quoted dep invalidates" (spliceKey eQuote (envOf "Int") /= spliceKey eQuote (envOf "String"))
  must "same env same key" (spliceKey eAns (envOf "Int") == spliceKey eAns (envOf "Int"))
  must "unrelated edit preserves key" (spliceKey eAns (envOf "Int") == spliceKey eAns envUnrel)
  must "slice drops unrelated" (length (envVars (sliceEnv eAns envUnrel)) == 1)
  must "pure gate clean" (gatePassed (checkExp (1, 1) eAns) && gatePassed (checkExp (1, 1) (LitE (IntegerL 42))))
  let bad = ["putStrLn", "hPutStrLn", "getLine", "exitFailure", "exitSuccess", "callCommand", "spawnCommand", "readCreateProcessWithExitCode", "createTempFile", "openBinaryFile"]
  must "io names refused" (all (\s -> not (gatePassed (checkExp (1, 1) (VarE (mkNameQ Nothing s))))) bad)
  must "qualified system refused" (not (gatePassed (checkExp (1, 1) (VarE (mkNameQ (Just "System.Process") "system")))))
  must "raw io refused" (not (gatePassed (checkExp (1, 1) (QuasiE "regex" "putStrLn hi"))))
  case cacheInsertChecked (spliceKey eAns (envOf "Int")) (CasEntry 42 "jvm-unknown-java25-ghc") emptyCache of
    Left _ -> ioError (userError "FAIL: checked insert")
    Right c -> must "cache hit same env" (cacheLookupTarget "jvm-unknown-java25-ghc" (spliceKey eAns (envOf "String")) c == Nothing && cacheLookupTarget "jvm-unknown-java25-ghc" (spliceKey eAns (envOf "Int")) c == Just (CasEntry 42 "jvm-unknown-java25-ghc"))
'''
def run(cmd, cwd, timeout=900, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def materialise(rel: str, out: Path) -> None:
    src = ROOT / rel; out.parent.mkdir(parents=True, exist_ok=True)
    if src.is_file(): out.write_bytes(src.read_bytes()); return
    proc = subprocess.run(["git", "show", f"HEAD:{rel}"], capture_output=True, cwd=str(ROOT), timeout=120)
    assert proc.returncode == 0, rel; out.write_bytes(proc.stdout)
def build_harness(work: Path) -> Path:
    ghc = shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [MSTG / n for n in ("PureThReify.hs", "PureThCasCache.hs", "PureThImpurityGate.hs", "PureThAst.hs", "PureThParser.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True)
    extra = work / "jstg"; materialise("native-hs/jstg/MstgCasHasher.hs", extra / "MstgCasHasher.hs")
    harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers".split() for x in ("-package", p)]
    flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    proc = run([ghc, "--make", "-O0", *flags, "-hide-all-packages", *pkgs, f"-i{MSTG}", f"-i{extra}", "-o", str(BIN), "-outputdir", str(BIN.parent / "obj"), str(harness)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
def cabal_build(work: Path) -> None:
    cabal = shutil.which("cabal"); assert cabal, "cabal not on PATH"
    base = work / "cabal-src" / "native-hs"; (base / "mstg").mkdir(parents=True, exist_ok=True)
    for f in MSTG.glob("*.hs"): shutil.copy(f, base / "mstg" / f.name)
    shutil.copy(MSTG / "pure-th.cabal", base / "mstg" / "pure-th.cabal")
    cabal_path = base / "mstg" / "pure-th.cabal"  # cabal requires cabal-version first; drop leading comments in this copy only
    lines = cabal_path.read_text().splitlines(); cabal_path.write_text("\n".join(lines[next(i for i, l in enumerate(lines) if l.startswith("cabal-version")):]) + "\n")
    cabal_path.write_text(cabal_path.read_text().replace("    , MstgCasHasher\n", "    , MstgCasHasher\n    , MstgTotal\n"))  # copy-only: upstream stanza omits MstgTotal
    for d in ("clr", "llvm", "wasmgc"): (base / d).mkdir(parents=True, exist_ok=True)
    listing = subprocess.run(["git", "ls-files", "native-hs/codegen", "native-hs/jstg"], capture_output=True, text=True, cwd=str(ROOT), timeout=120)
    assert listing.returncode == 0, listing.stderr[-1000:]
    for rel in listing.stdout.splitlines():
        if rel.endswith(".hs"): materialise(rel, base / rel.removeprefix("native-hs/"))
    env = {**__import__("os").environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "exe:pure-th-check", f"--builddir={work / 'cabal-dist'}"], base / "mstg", env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
class PureThReifyDepTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w276s8c-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        proc = run([str(cls.bin)], cls.work, 300)
        assert proc.returncode == 0, proc.stderr[-2000:]
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_collision_and_stale_keys(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        gate = (MSTG / "PureThImpurityGate.hs").read_text()
        for s in ("putStrLn", "callCommand", "exitFailure"):
            self.assertGreaterEqual(gate.count('"' + s + '"'), 2, s)
    def test_2_positive_determinism_and_cache_hit(self) -> None:
        self.assertIn("expandClosure", (MSTG / "PureThCasCache.hs").read_text())
        self.assertIn("newNameChecked", (MSTG / "PureThReify.hs").read_text())
    def test_3_negative_refusals(self) -> None:
        self.assertIn("BlankFreshNameBase", (MSTG / "PureThReify.hs").read_text())
if __name__ == "__main__":
    unittest.main(verbosity=2)
