#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w288-g09 ghcd --mcp dispatch/framing/read-only triad (INV-QUAL-007).
Regression: socket recvLine accumulated without bound and dropped pipelined
frames; frame checks counted Chars not UTF-8 bytes (4x bypass); no tool was
classified read-only, so mutation params on read-only tools were ignored.
Positive (+): pipelined frames deliver, CRLF strips, oversized fails closed
and resyncs, every known tool classifies (aliases canonicalize), query calls
and mutating speculate_patch pass, rename plans keep new_name. Negative (-):
mutation keys on read-only tools (direct/tools/call, dot/underscore), unknown
or mis-cased tools, and non-object arguments refuse. Java FNV-1a oracle via
cached_javac recomputes the canonical known-tool seal independently.
"""
from __future__ import annotations
import re, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w288-g09/harness"; OBJ = ROOT / ".build/w288-g09/obj"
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
module Main (main) where
import Data.List (intercalate, isInfixOf, sort)
import GhcdMcpTypes (canonicalMcpToolName, fnv1a64, stripFrameCr)
import GhcdMcpTransport (FrameState(..), emptyFrameState, feedFrameChunk, finishFrameState)
import GhcdMcpTools (McpRpcError(..), McpToolEffect(..), allMcpToolNames, checkReadOnlyToolParams, extraCallTools, mcpToolEffectOf, toolNames, validateMcpRequest, validateMcpToolCall)
import GhcdMcpJson (JVal(..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
chk :: String -> Bool -> IO (); chk name ok = if ok then putStrLn ("OK " ++ name) else failWith ("FAIL " ++ name)
isLeft :: Either a b -> Bool; isLeft (Left _) = True; isLeft (Right _) = False
req :: String -> [(String,JVal)] -> JVal
req m ps = JObject [("jsonrpc",JString "2.0"),("id",JNumber 1),("method",JString m),("params",JObject ps)]
edits :: JVal; edits = JArray [JObject [("file",JString "M.hs"),("start_line",JNumber 1),("end_line",JNumber 1),("replacement",JArray [JString "x"])]]
main :: IO (); main = do
  let (st1,fs1) = feedFrameChunk 64 emptyFrameState "one\ntwo\r\nthr"
      (_st2,fs2) = feedFrameChunk 64 st1 "ee\n"
      (_st3,fs3) = feedFrameChunk 4 emptyFrameState "abcdef\nok\n"
      (st4,fs4) = feedFrameChunk 4 emptyFrameState "abcde"
      (st5,fs5) = feedFrameChunk 4 st4 "fgh\nnext\n"
      (_st6,fsEOF) = finishFrameState (fst (feedFrameChunk 64 emptyFrameState "tail"))
      (_st7,fsOverEOF) = finishFrameState (fst (feedFrameChunk 2 emptyFrameState "abcd"))
  chk "pipelined-frames-kept" (fs1 == [Right "one",Right "two"] && fs2 == [Right "three"])
  chk "oversized-fails-closed-resyncs" (fs3 == [Left "oversized frame",Right "ok"] && fsOverEOF == [Left "oversized frame"])
  chk "split-oversized-discards-to-newline" (fs4 == [] && fs5 == [Left "oversized frame",Right "next"] && fsBufLen st5 == 0 && not (fsDiscarding st5))
  chk "eof-partial-frame" (fsEOF == [Right "tail"] && stripFrameCr "x\r" == "x" && stripFrameCr "x\r\r" == "x\r")
  let known = toolNames ++ extraCallTools
  chk "every-known-tool-classifies" (all (\t -> mcpToolEffectOf t /= Nothing) known && sort allMcpToolNames == sort (ordNub' allMcpToolNames))
  chk "only-overlay-tools-mutate" (sort [t | t <- allMcpToolNames, mcpToolEffectOf t == Just OverlayMutatingTool] == ["ghcd.commit_overlay","ghcd.speculate_patch"])
  chk "aliases-canonicalize" (canonicalMcpToolName "ghcd_rename_symbol" == "ghcd.rename_symbol" && mcpToolEffectOf "ghcd_rename_symbol" == mcpToolEffectOf "ghcd.rename_symbol" && mcpToolEffectOf "ghcd.status" == Just ReadOnlyTool)
  chk "unknown-tools-unclassified" (all (\t -> mcpToolEffectOf t == Nothing) ["ghcd.hack","ghcd.speculate_patch2","GHCd.diagnostics","ghcd.","", "tools/call"])
  let diag = req "ghcd.diagnostics" [("epoch",JNumber 0)]
      diagEdits = req "ghcd.diagnostics" [("epoch",JNumber 0),("edits",edits)]
      spec = req "ghcd.speculate_patch" [("base_epoch",JNumber 0),("edits",edits)]
      ren = req "ghcd.rename_symbol" [("epoch",JNumber 0),("new_name",JString "g")]
  chk "positive-requests-pass" (not (isLeft (validateMcpRequest diag)) && not (isLeft (validateMcpRequest spec)) && not (isLeft (validateMcpRequest ren)))
  chk "regression-edits-on-readonly-refused" (isLeft (validateMcpRequest diagEdits) && isLeft (checkReadOnlyToolParams "ghcd.diagnostics" (JObject [("apply",JBool True)])))
  chk "apply-false-is-noop" (not (isLeft (checkReadOnlyToolParams "ghcd.diagnostics" (JObject [("apply",JBool False)]))) && isLeft (checkReadOnlyToolParams "ghcd.diagnostics" (JObject [("commit",JString "yes")])))
  let callRO = req "tools/call" [("name",JString "ghcd.diagnostics"),("arguments",JObject [("edits",edits)])]
      callOK = req "tools/call" [("name",JString "ghcd_diagnostics"),("arguments",JObject [("epoch",JNumber 0)])]
      callBad = req "tools/call" [("name",JString "ghcd.nope"),("arguments",JObject [])]
      callNonObj = req "tools/call" [("name",JString "ghcd.diagnostics"),("arguments",JArray [])]
  chk "tools-call-readonly-gate" (isLeft (validateMcpRequest callRO) && isLeft (validateMcpToolCall callRO) && validateMcpToolCall callOK == Right "ghcd.diagnostics")
  chk "negative-tools-call-refused" (isLeft (validateMcpRequest callBad) && isLeft (validateMcpToolCall callNonObj) && isLeft (validateMcpToolCall (req "tools/call" [("arguments",JObject [])])))
  case validateMcpRequest diagEdits of
    Left (McpRpcError _ code msg) -> chk "regression-error-shape" (code == -32602 && "read-only" `isInfixOf` msg)
    Right _v -> failWith "FAIL regression-error-shape"
  putStrLn ("SEAL " ++ show (fnv1a64 (intercalate "\n" (sort allMcpToolNames))))
  putStrLn "CANON-BEGIN"; putStr (intercalate "\n" (sort allMcpToolNames)); putStrLn "CANON-END"
  where
    ordNub' [] = []; ordNub' (x:xs) = x : ordNub' (filter (/= x) xs)
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else (shutil.which("ghc") or "")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [GHCD / n for n in ("GhcdMcpTools.hs","GhcdMcpTransport.hs","GhcdMcpTypes.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg","codegen","clr","jstg","declscc","driver","wasmgc","llvm","ghcd","frontend-tools")]
    pkgs = [x for p in ("base","containers","unix","directory","bytestring","ghc","ghc-boot") for x in ("-package", p)]
    iconv = [str(p.parent) for p in sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib"))[:1]]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs,
             *[f"-i{d}" for d in dirs], *[f"-optl-L{d}" for d in iconv], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class McpToolsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = run([str(BIN)], 600)
        assert r.returncode == 0, r.stderr[-3000:].decode(errors="ignore")
        cls.out = r.stdout.decode(errors="ignore")
    def test_positive_framing_and_classification(self):
        for n in ("pipelined-frames-kept","eof-partial-frame","every-known-tool-classifies","only-overlay-tools-mutate","aliases-canonicalize","positive-requests-pass","apply-false-is-noop","tools-call-readonly-gate"):
            self.assertIn("OK " + n, self.out, n)
    def test_regression_defects_refused_closed(self):
        self.assertIn("OK regression-edits-on-readonly-refused", self.out)
        self.assertIn("OK regression-error-shape", self.out)
        self.assertIn("OK oversized-fails-closed-resyncs", self.out)
        self.assertIn("OK split-oversized-discards-to-newline", self.out)
        tools = (GHCD / "GhcdMcpTools.hs").read_text(encoding="utf-8")
        self.assertIn("checkFrameTextBytes frame", tools)
        self.assertIn("Note [W288-g09 MCP tool effects and bounded framing]", tools)
        transport = (GHCD / "GhcdMcpTransport.hs").read_text(encoding="utf-8")
        self.assertIn("recvBoundedLine", transport); self.assertIn("maxMcpFrameBytes", transport)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_negative_refusals_fail_closed(self):
        for n in ("unknown-tools-unclassified","negative-tools-call-refused"):
            self.assertIn("OK " + n, self.out, n)
    def test_java_oracle_recomputes_tool_seal(self):
        seal = re.search(r"^SEAL (\d+)$", self.out, re.M)
        canon = re.search(r"CANON-BEGIN\n(.*?)CANON-END$", self.out, re.M | re.S)
        self.assertIsNotNone(seal); self.assertIsNotNone(canon)
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "FnV.java"; src.write_text(JAVA_SRC, encoding="utf-8")
            classes = cached_javac([src])
        java = shutil.which("java"); self.assertIsNotNone(java)
        r = run([java, "-cp", str(classes), "FnV"], 120, canon.group(1).rstrip("\n").encode())
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore"))
        self.assertEqual(int(r.stdout.decode().strip(), 16), int(seal.group(1)))
if __name__ == "__main__":
    unittest.main()
