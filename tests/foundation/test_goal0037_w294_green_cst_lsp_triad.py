#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w294-g04: GreenCst/CPP commutation + cache-tag hardening.
Regression: CPP-region edits lost chunkLeading gaps, abiFingerprint
bare-NUL rows collided ("a","b\\0c") vs ("a\\0b","c"), workspace tags
were 64-bit FNV, whitespace-only JSONL lines refused whole streams.
Positive (+): plain/insert/delete/clamped commutations, sequential
schedules, fresh/order-free cache keys, pinned ABI hex, round-trip.
Negative (-): malformed/stale/upper-case keys, ABI boundary pairs,
bad-line JSONL and corrupted Java-leg keys fail closed.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs/ghcd"
PINNED = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists"]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-} module Main (main) where
import Control.Monad (unless)
import Data.Char (toUpper)
import GreenCst
import IncrementalChecker
import LspServer
import GhcDiagnosticsJson
import qualified GhcdMcpTypes as T
chk m b = unless b (error ("HARNESS-FAIL: " ++ m))
isL (Left _) = True; isL (Right _) = False
mkDecl n s = Decl n (Just s) SigComplete True "" Nothing [] False False False
src1 = unlines ["module M where","f :: Int -> Int","f x = x + 1","g :: Int -> Int","g y = f y * 2"]
srcCpp = unlines ["module M where","#ifdef FOO","f :: Int","f = 1","#endif","g :: Int","g = 2"]
srcL = unlines ["module M where","{-# LINE 100 #-}","f :: Int","f = 1","g = 2"]
sp = T.Span "M.hs" 1 1 1 5
d0 = Diagnostic GhcTypeMismatch T.SevError "M.hs" sp "mismatch" (Just "Int") (Just "Bool") [] []
d1 = Diagnostic { diagCode = GhcHoleFound, diagSeverity = T.SevWarning, diagFile = "M.hs", diagSpan = sp, diagMessage = "hole", diagExpected = Nothing, diagActual = Nothing, diagSkolems = [], diagFixes = [] }
main = do
  let doc = chunkModule [] src1
      docC = chunkModule [("FOO", True)] srcCpp
      docL = chunkModule [] srcL
  chk "cpp-inside-commutes" (editCommutes docC 4 5 ["f = 9"])
  chk "cpp-after-endif-commutes" (editCommutes docC 7 8 ["g = 9"])
  chk "line-pragma-commutes" (editCommutes docL 4 5 ["f = 42"])
  chk "plain-commutes" (editCommutes doc 3 4 ["f x = x + 2"])
  chk "insert-commutes" (editCommutes doc 3 3 ["h :: Int","h = 0"])
  chk "delete-commutes" (editCommutes doc 4 6 [])
  chk "reversed-commutes" (editCommutes doc 5 3 ["z = 0"]); chk "gigaline-commutes" (editCommutes doc 999 12345 ["z = 0"])
  chk "schedule-sequential" (verifyEditCommutation doc [(3,3,["h = 0"]),(4,5,["f x = x + 9"])])
  chk "abi-boundary" (abiFingerprint [("a",Just "b\0c",True)] /= abiFingerprint [("a\0b",Just "c",True)])
  chk "abi-decl-boundary" (abiFingerprintDecls [mkDecl "a" "b\0c"] /= abiFingerprintDecls [mkDecl "a\0b" "c"])
  chk "abi-ordinary-pin" (hsigHex (abiFingerprint [("f",Just "Int -> Int",True)]) == "883fc00e6c0c0199184936549aa2390ee1aea85006b0aaaa0e83df03c2b69d8a")
  chk "abi-order-free" (abiFingerprint [("g",Just "Int",True),("f",Just "Int",True)] == abiFingerprint [("f",Just "Int",True),("g",Just "Int",True)]); chk "epoch-boundary" (epochFingerprint 1 "a" "b\0c" /= epochFingerprint 1 "a\0b" "c")
  let items = [(1,3,"boom")]
      k = diagCacheKeyOf 2 "rtsA" "pkgA" items
  chk "ws-tag-len69" (length (workspaceDiagResultId items) == 69)
  chk "ws-tag-order-free" (workspaceDiagResultId [(2,1,"b"),(1,1,"a")] == workspaceDiagResultId [(1,1,"a"),(2,1,"b")])
  chk "cache-fresh" (classifyDiagCacheFor k 2 "rtsA" "pkgA" items == DiagFresh)
  chk "cache-order-free" (diagCacheKeyOf 2 "rtsA" "pkgA" [(2,1,"b"),(1,3,"boom")] == diagCacheKeyOf 2 "rtsA" "pkgA" [(1,3,"boom"),(2,1,"b")])
  chk "cache-stale-content" (classifyDiagCacheFor k 2 "rtsA" "pkgA" [(1,4,"boom")] == DiagStaleContent)
  chk "cache-stale-epoch" (classifyDiagCacheFor k 2 "rtsB" "pkgA" items == DiagStaleEpochToolchain)
  chk "cache-stale-pred-agrees" (isDiagCacheStaleFor k 2 "rtsB" "pkgA" items && not (isDiagCacheStaleFor k 2 "rtsA" "pkgA" items))
  chk "cache-malformed-upper" (classifyDiagCacheFor (map toUpper k) 2 "rtsA" "pkgA" items == DiagMalformedKey)
  chk "cache-malformed-short" (classifyDiagCacheFor (take 70 k) 2 "rtsA" "pkgA" items == DiagMalformedKey); chk "cache-malformed-trail" (classifyDiagCacheFor (k ++ "x") 2 "rtsA" "pkgA" items == DiagMalformedKey)
  chk "cache-malformed-legacy" (classifyDiagCacheFor "diag-stale" 2 "rtsA" "pkgA" items == DiagMalformedKey)
  chk "diag-roundtrip" (parseJsonlDiagnostics (renderJsonl [d0,d1]) == Right [d0,d1])
  chk "diag-ws-stream" (parseJsonlDiagnostics (renderJsonl [d0] ++ "   \n") == Right [d0])
  chk "diag-blank-framed" (parseJsonlDiagnostics ("\n \n" ++ renderJsonl [d0] ++ "\n") == Right [d0])
  chk "diag-bad-line2" (case parseJsonlDiagnostics (renderJsonl [d0] ++ "{bad}\n") of { Left e -> "line 2" `elem` [take 6 e]; Right _ -> False })
  chk "diag-span-refused" (isL (validateDiagnostic d0 { diagSpan = T.Span "Other.hs" 1 1 1 5 }))
  chk "diag-sev-refused" (isL (validateDiagnostic d0 { diagSeverity = T.SevWarning }))
  writeFile "key.txt" k
  putStrLn "HARNESS-OK"
'''
JAVA = r'''
import java.nio.file.*;
public class DiagKeyCheck {
  public static void main(String[] a) throws Exception {
    String s = Files.readString(Path.of(a[0])).strip();
    if (!s.matches("diag-[0-9a-f]{64}-[0-9a-f]{64}"))
      throw new IllegalStateException("bad key shape: " + s.length());
    System.out.println("JAVA-KEY-OK " + s.length());
  }
}
'''

class GreenCstLspTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w294-g04-"))
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        (cls.tmp / "DiagKeyCheck.java").write_text(JAVA, encoding="utf-8")
        cls.java_dir = cached_javac([cls.tmp / "DiagKeyCheck.java"])
        ghc = PINNED if Path(PINNED).exists() else (shutil.which("ghc") or "ghc")
        cmd = [ghc, "--make", "-O1", *FLAGS, "-Wno-missing-signatures", "-hide-all-packages",
               "-package", "base", "-package", "containers", "-package", "unix",
               f"-i{GHCD}", str(cls.tmp / "Harness.hs"), "-outputdir", str(cls.tmp / "obj"),
               "-o", str(cls.tmp / "harness")]
        r = subprocess.run(cmd, capture_output=True, timeout=600, cwd=str(cls.tmp))
        assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
    def run_harness(self) -> subprocess.CompletedProcess:
        return subprocess.run([str(self.tmp / "harness")], capture_output=True, timeout=120, cwd=str(self.tmp))
    def java_check(self, keyfile: Path) -> subprocess.CompletedProcess:
        java = str(Path(resolve_javac()).with_name("java"))
        return subprocess.run([java, "-cp", str(self.java_dir), "DiagKeyCheck", str(keyfile)],
                              capture_output=True, timeout=120)

    def test_regression_wiring(self) -> None:
        srcs = {n: (GHCD / f).read_text(encoding="utf-8") for n, f in
                (("gc", "GreenCst.hs"), ("ic", "IncrementalChecker.hs"), ("ls", "LspServer.hs"), ("dj", "GhcDiagnosticsJson.hs"))}
        for key, needles in (("gc", ("isDirChunkKey", "Note [Directive-aware leading-gap restart]")),
                             ("ic", ("Note [ABI sealed component escaping]", "escapeSealed n")),
                             ("ls", ("classifyDiagCacheFor", "Note [SHA-256 diagnostic tags]")),
                             ("dj", ("isBlankLine", "Note [Blank JSONL separator lines]"))):
            for n in needles: self.assertIn(n, srcs[key], n)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)

    def test_plus_commutation_cache_diag_java(self) -> None:
        p = self.run_harness()
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace")[-2000:])
        self.assertIn(b"HARNESS-OK", p.stdout)
        j = self.java_check(self.tmp / "key.txt")
        self.assertEqual(j.returncode, 0, j.stderr.decode("utf-8", "replace"))
        self.assertIn(b"JAVA-KEY-OK 134", j.stdout)

    def test_negative_refusals(self) -> None:
        # Harness asserts Haskell-side refusals (malformed/stale keys,
        # ABI boundary pairs, bad-line JSONL, span/severity refusals);
        # the Java leg independently refuses an upper-cased key shape.
        self.assertEqual(self.run_harness().returncode, 0)
        key = (self.tmp / "key.txt").read_text(encoding="utf-8")
        for name, content in (("badkey.txt", key.upper()), ("badkey2.txt", "diag-stale")):
            badf = self.tmp / name; badf.write_text(content, encoding="utf-8")
            self.assertNotEqual(self.java_check(badf).returncode, 0)

if __name__ == "__main__":
    unittest.main()
