#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w292-g07 ghcd MCP strict JSON-RPC framing triad (INV-QUAL-007).
Regression: GhcdMcpJsonRpc.isValidId accepted empty/control/oversized string
ids and negative/over-Word64 number ids (the unified GhcdMain path gates on
it alone, yet GhcdMcpTools.validRpcId already refused them);
symIdFromString parsed via reads, so hex/+signed/space-padded components
parsed, namespace 99/-1 collapsed to NsValue, mod was taken mod 2^32-5 and
unit/occ wrapped Word64/Word32, disagreeing with the strict diagnostics
SymId decoder; validateMcpRequest counted method length in Chars (4x byte
bypass) and duplicate keys only at envelope/params top level, so nested
run_props/edits/tools-call arguments dup keys slipped a programmatic JVal
past validation (parseJson refuses them, lookup silently first-wins).
Positive (+): canonical SymId round-trips incl. Word64/Word32 maxima, valid
ids/requests pass, method text checks pass. Negative (-): truncated/extra/
empty/non-digit SymId parts, bool/array/object ids, control/empty/oversized
method text, non-object and duplicate-key requests all refuse fail-closed.
A Java FNV-1a oracle via cached_javac recomputes the hash of the canonical
valid request independently; zero banned git-log forms.
"""
from __future__ import annotations
import re, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w292-g07/harness"; OBJ = ROOT / ".build/w292-g07/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
JAVA_SRC = r'''
public class FnV {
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
import Data.List (isInfixOf)
import GhcdMcpCore (checkMethodText, checkToolText)
import GhcdMcpJson (JVal (..), renderJson)
import GhcdMcpJsonRpc (isValidId, symIdFromString)
import GhcdMcpTools (McpRpcError (..), validateMcpRequest)
import GhcdMcpTypes (NameSpaceTag (..), SymId (..), fnv1a64, symIdToString)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith m = hPutStrLn stderr m >> exitFailure
chk n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
isLeft (Left _) = True; isLeft (Right _) = False
reqM m ps = JObject [("jsonrpc",JString "2.0"),("id",JNumber 1),("method",JString m),("params",JObject ps)]
edits = JArray [JObject [("file",JString "M.hs"),("start_line",JNumber 1),("end_line",JNumber 1),("replacement",JArray [JString "x"])]]
diag = reqM "ghcd.diagnostics" [("epoch",JNumber 0)]
dupRun = reqM "ghcd.diagnostics" [("epoch",JNumber 0),("run_props",JObject [("allow_foreign",JBool True),("allow_foreign",JBool False)])]
dupArgs = reqM "tools/call" [("name",JString "ghcd.diagnostics"),("arguments",JObject [("epoch",JNumber 0),("epoch",JNumber 1)])]
main = do
  chk "regression-symid-overflow-refused" (all (\s -> symIdFromString s == Nothing) ["18446744073709551616.1.0.1","1.4294967296.1.4","1.2.1.4294967296"])
  chk "regression-symid-nonsense-refused" (all (\s -> symIdFromString s == Nothing) ["1.2.99.4","1.2.-1.4","0x2A.7.1.9","+42.7.1.9"," 42.7.1.9"])
  chk "regression-isvalidid-strict" (not (isValidId (JNumber (-1))) && not (isValidId (JString "")) && not (isValidId (JString (replicate 257 'a'))) && not (isValidId (JString "a\x01b")) && not (isValidId (JNumber 18446744073709551616)))
  chk "regression-method-bytes-refused" (isLeft (validateMcpRequest (reqM (replicate 600000 '\xe9') [])))
  chk "regression-deep-dup-refused" (isLeft (validateMcpRequest dupRun) && isLeft (validateMcpRequest dupArgs))
  case validateMcpRequest dupRun of
    Left (McpRpcError _ code msg) -> chk "regression-error-shape" (code == -32602 && "duplicate" `isInfixOf` msg)
    Right _v -> failWith "FAIL regression-error-shape"
  let s0 = SymId 42 7 NsType 9; s1 = SymId 0 0 NsValue 0; s2 = SymId 7 3 NsDataCon 11
  chk "positive-symid-roundtrip" (all (\s -> symIdFromString (symIdToString s) == Just s) [s0, s1, s2] && symIdFromString "18446744073709551615.4294967295.2.4294967295" == Just (SymId 18446744073709551615 4294967295 NsDataCon 4294967295))
  chk "positive-valid-ids" (all isValidId [JString "abc", JNumber 0, JNumber 18446744073709551615, JNull])
  chk "positive-valid-requests" (not (isLeft (validateMcpRequest diag)) && not (isLeft (validateMcpRequest (reqM "ghcd.speculate_patch" [("base_epoch",JNumber 0),("edits",edits),("run_props",JObject [("allow_foreign",JBool False)])]))))
  chk "positive-method-and-text" (checkMethodText "ghcd.diagnostics" == Right "ghcd.diagnostics" && not (isLeft (checkToolText "symbol" (replicate 1000 '\xe9'))))
  chk "negative-symid-shapes" (all (\s -> symIdFromString s == Nothing) ["", "1.2.1", "1.2.1.4.5", "1..1.4", "a.2.1.4", "1.2.1.4\n", "1.2.1."])
  chk "negative-ids-refused" (not (isValidId (JBool True)) && not (isValidId (JArray [])) && not (isValidId (JObject [])) && isLeft (validateMcpRequest (JObject [("jsonrpc",JString "2.0"),("id",JBool True),("method",JString "ping")])))
  chk "negative-method-text-refused" (isLeft (checkMethodText "") && isLeft (checkMethodText "a\x01b") && isLeft (checkMethodText (replicate 600000 '\xe9')))
  chk "negative-requests-refused" (isLeft (validateMcpRequest (JArray [])) && isLeft (validateMcpRequest (JObject [("jsonrpc",JString "2.0"),("jsonrpc",JString "2.0"),("id",JNumber 1),("method",JString "ping")])))
  putStrLn ("HASH " ++ show (fnv1a64 (renderJson diag)))
  putStrLn "CANON-BEGIN"; putStr (renderJson diag); putStrLn ""; putStrLn "CANON-END"
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else (shutil.which("ghc") or "")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [GHCD / n for n in ("GhcdMcpCore.hs", "GhcdMcpTools.hs", "GhcdMcpJsonRpc.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "codegen", "clr", "jstg", "declscc", "driver", "wasmgc", "llvm", "ghcd", "frontend-tools")]
    pkgs = [x for p in ("base", "containers", "unix", "directory", "bytestring", "ghc", "ghc-boot") for x in ("-package", p)]
    iconv = [str(p.parent) for p in sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib"))[:1]]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs,
             *[f"-i{d}" for d in dirs], *[f"-optl-L{d}" for d in iconv], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class McpRpcTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = run([str(BIN)], 600)
        assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore")
        cls.out = r.stdout.decode(errors="ignore")
    def test_regression_defects_refused_closed(self):
        for n in ("regression-symid-overflow-refused", "regression-symid-nonsense-refused", "regression-isvalidid-strict", "regression-method-bytes-refused", "regression-deep-dup-refused", "regression-error-shape"):
            self.assertIn("OK " + n, self.out, n)
        rpc = (GHCD / "GhcdMcpJsonRpc.hs").read_text(encoding="utf-8")
        self.assertIn("Note [W292-g07 strict MCP framing]", rpc)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_framing(self):
        for n in ("positive-symid-roundtrip", "positive-valid-ids", "positive-valid-requests", "positive-method-and-text"):
            self.assertIn("OK " + n, self.out, n)
    def test_negative_refusals_fail_closed(self):
        for n in ("negative-symid-shapes", "negative-ids-refused", "negative-method-text-refused", "negative-requests-refused"):
            self.assertIn("OK " + n, self.out, n)
    def test_java_oracle_recomputes_request_hash(self):
        fp = re.search(r"^HASH (\d+)$", self.out, re.M)
        canon = re.search(r"CANON-BEGIN\n(.*?)CANON-END$", self.out, re.M | re.S)
        self.assertIsNotNone(fp); self.assertIsNotNone(canon)
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "FnV.java"; src.write_text(JAVA_SRC, encoding="utf-8")
            classes = cached_javac([src])
        java = shutil.which("java"); self.assertIsNotNone(java)
        r = run([java, "-cp", str(classes), "FnV"], 120, canon.group(1).rstrip("\n").encode())
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore"))
        self.assertEqual(int(r.stdout.decode().strip(), 16), int(fp.group(1)))
if __name__ == "__main__":
    unittest.main()
