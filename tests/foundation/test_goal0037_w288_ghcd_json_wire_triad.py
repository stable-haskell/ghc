#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w288-g08 ghcd JSON wire-schema triad (INV-QUAL-007).

Regression: GhcdMcpJson accepted leading-zero numbers, lone
surrogates, unescaped controls and duplicate keys, rendered non-BMP
as five-digit escapes, refused \\b/\\f which GhcdDapJson accepted;
GhcdDapJson accepted duplicate keys; GhcDiagnosticsJson had an
encoder but no strict decoder. Positive (+): valid diagnostics
round-trip checked-encode -> strict JSONL decode, both codecs agree
on shared payloads, depth-64 nesting parses. Negative (-):
leading-zero/frac/exp lexemes, lone surrogates, controls, duplicate
keys, depth-65, oversize, non-finite renders, and malformed
diagnostic payloads (unknown code, bad title/severity, extra/missing
fields, ill-formed or overflowing spans, unsorted fixes, bad SymId)
all fail closed. A Java FNV-1a oracle (via cached_javac) recomputes
the hash of the canonical encoded diagnostic independently.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w288-g08/harness"; OBJ = ROOT / ".build/w288-g08/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
JAVA_SRC = r'''
import java.nio.charset.StandardCharsets;
public class Fnv {
  public static void main(String[] args) throws Exception {
    byte[] b = System.in.readAllBytes();
    long h = 0xcbf29ce484222325L;
    for (byte x : b) { h ^= (x & 0xffL); h *= 0x100000001b3L; }
    System.out.printf("%016x%n", h);
  }
}
'''
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import GhcdMcpJson (JVal (..), jObj, jArr, jStr, jNum, lookupField)
import qualified GhcdMcpJson as Mcp
import GhcdDapJson (Json (..))
import qualified GhcdDapJson as Dap
import GhcDiagnosticsJson
import GhcdMcpTypes (Span (..), Severity (..), SymId (..), NameSpaceTag (..), fnv1a64)
import qualified Data.ByteString.Char8 as B8
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith m = hPutStrLn stderr m >> exitFailure
chk n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
isLeft (Left _) = True; isLeft (Right _) = False
span0 = Span "Foo.hs" 3 5 3 9
sym0 = SymId 42 7 NsValue 9
diag0 = Diagnostic GhcTypeMismatch SevError "Foo.hs" span0 "cannot match" (Just "Int") (Just "Char") [("a", span0)] [FixEdit "Foo.hs" span0 "7" 0, FixAstPatch "declF" sym0 "coreF" 1]
setF k v (JObject kvs) = JObject [(k', if k' == k then v else val) | (k', val) <- kvs]
setF _ _ other = other
delF k (JObject kvs) = JObject [(k', v) | (k', v) <- kvs, k' /= k]
delF _ other = other
addF k v (JObject kvs) = JObject ((k, v) : kvs)
addF _ _ other = other
setSpanF k v (JObject kvs) = JObject [(k', if k' == "span" then setF k v val else val) | (k', val) <- kvs]
setSpanF _ _ other = other
revFixes v = case lookupField "fixes" v of Just (JArray xs) -> setF "fixes" (JArray (reverse xs)) v; _ -> v
badSym v = setF "fixes" (jArr [jObj [("kind", jStr "ast_patch"), ("decl", jStr "d"), ("symbol", jStr "18446744073709551616.1.0.1"), ("core", jStr "c"), ("rank", jNum 0)]]) v
deep n = replicate n '[' ++ replicate n ']'
main = do
  let line = renderJsonl [diag0]; v0 = diagnosticToJson diag0
      dupT = "{\"a\":1,\"a\":2}"
  chk "regression-mcp-strict-lexemes" (isLeft (Mcp.parseJson "01") && isLeft (Mcp.parseJson "-01") && isLeft (Mcp.parseJson "1.5") && isLeft (Mcp.parseJson "1e3") && isLeft (Mcp.parseJson "[01]"))
  chk "regression-mcp-surrogates" (isLeft (Mcp.parseJson "\"\\uD800\"") && isLeft (Mcp.parseJson "\"\\uDC00\"") && Mcp.parseJson "\"\\uD83D\\uDE00\"" == Right (jStr "\x1F600"))
  chk "regression-nonbmp-render" (Mcp.renderJson (jStr "\x1F600") == "\"\\ud83d\\ude00\"" && Mcp.parseJson (Mcp.renderJson (jStr "\x1F600")) == Right (jStr "\x1F600"))
  chk "regression-dup-keys-refused" (isLeft (Mcp.parseJson dupT) && isLeft (Dap.parseJson (B8.pack dupT)))
  chk "regression-diag-roundtrip" (parseJsonlDiagnostics line == Right [diag0] && renderJsonlChecked [diag0] == Right line && diagnosticFromJson v0 == Right diag0)
  chk "positive-escape-unification" (Mcp.parseJson "\"\\b\\f\"" == Right (jStr "\b\f") && Dap.parseJson (B8.pack "\"\\b\\f\"") == Right (JStr "\b\f") && Mcp.parseJson "\"\\u00e9\"" == Right (jStr "\xe9"))
  chk "positive-shared-payload" (Mcp.parseJson "{\"a\":1}" == Right (jObj [("a", jNum 1)]) && Dap.parseJson (B8.pack "{\"a\":1}") == Right (JObj [("a", JNum 1)]) && Dap.parseJson (B8.pack "1.5") == Right (JDouble 1.5))
  chk "positive-depth64" (isLeft (Mcp.parseJson (deep 64)) == False && isLeft (Dap.parseJson (B8.pack (deep 64))) == False)
  chk "positive-checked-renders" (Mcp.renderJsonChecked v0 == Right (Mcp.renderJson v0) && isLeft (Dap.renderJsonChecked (JObj [("a", JNum 1)])) == False && parseJsonlDiagnostics "" == Right [])
  chk "negative-mcp-payloads" (all isLeft [Mcp.parseJson "\"\x01\"", Mcp.parseJson (deep 65), Mcp.parseJson (replicate 1048577 ' '), Mcp.parseJson "[1,]", Mcp.parseJson "\"\\x\""])
  chk "negative-dap-payloads" (all isLeft [Dap.parseJson (B8.pack (deep 65)), Dap.parseJson (B8.pack "[01]"), Dap.parseJson (B8.pack (replicate 1048577 ' '))])
  chk "negative-checked-encoders" (isLeft (Mcp.renderJsonChecked (jObj [("a", jNum 1), ("a", jNum 2)])) && isLeft (Dap.renderJsonChecked (JObj [("a", JNum 1), ("a", JNum 2)])) && isLeft (Dap.renderJsonChecked (JDouble (1/0))) && isLeft (Mcp.renderJsonChecked (jStr "\xD800")) && isLeft (Dap.renderJsonChecked (JStr "\xD800")))
  chk "negative-diag-schema" (all (\v -> isLeft (diagnosticFromJson v)) [setF "code" (jStr "GHC-99999") v0, setF "title" (jStr "bogus") v0, setF "severity" (jStr "warning") v0, setF "severity" (jStr "loud") v0, delF "message" v0, addF "extra" (jNum 1) v0, setF "expected" (jNum 3) v0, setSpanF "start_line" (jNum 0) v0, setSpanF "start_line" (jNum ((10::Integer)^(30::Int))) v0, setSpanF "file" (jStr "Other.hs") v0, revFixes v0, badSym v0])
  chk "negative-jsonl-stream" (isLeft (parseJsonlDiagnostics (line ++ "{bad\n")) && isLeft (parseJsonlDiagnostics (line ++ Mcp.renderJson (setF "code" (jStr "GHC-99999") v0) ++ "\n")))
  putStrLn ("HASH " ++ show (fnv1a64 (Mcp.renderJson v0)))
  putStrLn "CANON-BEGIN"; putStr (Mcp.renderJson v0); putStrLn ""; putStrLn "CANON-END"
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else (shutil.which("ghc") or "")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [GHCD / n for n in ("GhcDiagnosticsJson.hs", "GhcdDapJson.hs", "GhcdMcpJson.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in ("base", "bytestring", "containers") for x in ("-package", p)]
    iconv = [f"-optl-L{d}" for d in [str(x.parent) for x in sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib"))[:1]]]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-hide-all-packages", *pkgs, f"-i{GHCD}", "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN), *iconv], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class GhcdJsonWireTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = run([str(BIN)], 600)
        assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore")
        cls.out = r.stdout.decode(errors="ignore")
    def test_regression_defects_refused(self):
        for n in ("regression-mcp-strict-lexemes", "regression-mcp-surrogates", "regression-nonbmp-render", "regression-dup-keys-refused", "regression-diag-roundtrip"):
            self.assertIn("OK " + n, self.out, n)
        diag = (GHCD / "GhcDiagnosticsJson.hs").read_text(encoding="utf-8")
        for n in ("diagnosticFromJson", "parseJsonlDiagnostics", "Note [Unified strict JSON wire schema]"):
            self.assertIn(n, diag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_roundtrips(self):
        for n in ("positive-escape-unification", "positive-shared-payload", "positive-depth64", "positive-checked-renders"):
            self.assertIn("OK " + n, self.out, n)
    def test_negative_refusals_fail_closed(self):
        for n in ("negative-mcp-payloads", "negative-dap-payloads", "negative-checked-encoders", "negative-diag-schema", "negative-jsonl-stream"):
            self.assertIn("OK " + n, self.out, n)
    def test_java_oracle_recomputes_hash(self):
        import re
        fp = re.search(r"^HASH (\d+)$", self.out, re.M)
        canon = re.search(r"CANON-BEGIN\n(.*?)CANON-END$", self.out, re.M | re.S)
        self.assertIsNotNone(fp); self.assertIsNotNone(canon)
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "Fnv.java"; src.write_text(JAVA_SRC, encoding="utf-8")
            classes = cached_javac([src])
        java = shutil.which("java"); self.assertIsNotNone(java)
        r = run([java, "-cp", str(classes), "Fnv"], 120, canon.group(1).rstrip("\n").encode())
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore"))
        self.assertEqual(int(r.stdout.decode().strip(), 16), int(fp.group(1)))
if __name__ == "__main__":
    unittest.main()
