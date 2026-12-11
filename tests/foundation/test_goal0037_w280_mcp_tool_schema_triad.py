#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w280-s7c: MCP JSON-RPC request schema hardening.

Regression: a negative epoch wrapped to a huge Word64 and surfaced as
an opaque unknown-epoch server error, and oversized/depth-unbounded
frames reached dispatch. Positive (+): well-formed requests and a
correctly bound daemon_epoch pass. Negative (-): bad envelopes,
duplicate keys, mistyped/out-of-range params, oversized frames,
stale/unknown epochs and unbound/mismatched fingerprints refuse
fail-closed with -32600/-32602/-32000 and mutate nothing.
"""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
TOOLS = ROOT / "native-hs/ghcd/GhcdMcpTools.hs"
MAIN = ROOT / "native-hs/ghcd/GhcdMcpMain.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Control.Concurrent.MVar (MVar)
import GhcdMcpEpoch
import GhcdMcpJson (JVal (..))
import GhcdMcpTools
flat :: String -> String
flat = map (\c -> if c == '\n' then '~' else c)
ve :: Either McpRpcError JVal -> String
ve (Right _) = "OK"
ve (Left e) = show (mreCode e) ++ ":" ++ flat (mreMessage e)
ie :: Either McpRpcError () -> String
ie (Right _) = "OK"
ie (Left e) = show (mreCode e) ++ ":" ++ flat (mreMessage e)
req :: String -> String -> String
req m p = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"" ++ m ++ "\",\"params\":" ++ p ++ "}"
v :: String -> String
v s = ve (validateMcpRequestText s)
fpA, fpB :: String
fpA = replicate 64 'a'; fpB = replicate 64 'b'
mk :: IO (MVar EpochStore)
mk = do mv <- newStore; _ <- baseEpoch mv [] []; pure mv
chk :: MVar EpochStore -> String -> IO String
chk mv s = case validateMcpRequestText s of
  Left e -> pure ("schema:" ++ show (mreCode e))
  Right r -> ie <$> checkMcpRequestEpoch mv r
main :: IO ()
main = do
  mv <- mk
  mv2 <- mk
  _ <- bindStoreFingerprint mv fpA
  _ <- mapM (\_ -> speculatePatch mv 0 [] (\_ _ -> Right ()) (\_ _ -> [])) [1 .. 34 :: Int]
  big <- pure (replicate (maxMcpFrameBytes + 1) ' ')
  rEpoch0 <- chk mv (req "ghcd.inspect_holes" "{\"epoch\":0}")
  rUnk <- chk mv (req "ghcd.inspect_holes" "{\"epoch\":9999}")
  rStale <- chk mv (req "ghcd.inspect_holes" "{\"epoch\":1}")
  rBoundOk <- chk mv (req "ghcd.diagnostics" ("{\"epoch\":0,\"daemon_epoch\":\"" ++ fpA ++ "\"}"))
  rBoundBad <- chk mv (req "ghcd.diagnostics" ("{\"epoch\":0,\"daemon_epoch\":\"" ++ fpB ++ "\"}"))
  rUnbound <- chk mv2 (req "ghcd.diagnostics" ("{\"epoch\":0,\"daemon_epoch\":\"" ++ fpA ++ "\"}"))
  rFpOnly <- chk mv (req "ghcd.status" ("{\"daemon_epoch\":\"" ++ fpA ++ "\"}"))
  mapM_ putStrLn
        [ "ok:" ++ v (req "ghcd.inspect_holes" "{\"epoch\":0}")
        , "ok-notif:" ++ v "{\"jsonrpc\":\"2.0\",\"method\":\"ghcd.inspect_holes\",\"params\":{\"epoch\":0}}"
        , "ok-edits:" ++ v (req "ghcd.speculate_patch" "{\"base_epoch\":0,\"edits\":[{\"file\":\"A.ws\",\"start_line\":1,\"end_line\":1,\"replacement\":[\"def f x = x\"]}]}")
        , "neg-epoch:" ++ v (req "ghcd.inspect_holes" "{\"epoch\":-1}")
        , "str-epoch:" ++ v (req "ghcd.inspect_holes" "{\"epoch\":\"0\"}")
        , "huge-epoch:" ++ v (req "ghcd.inspect_holes" "{\"epoch\":18446744073709551616}")
        , "bad-version:" ++ v "{\"jsonrpc\":\"1.0\",\"id\":1,\"method\":\"m\",\"params\":{}}"
        , "dup-key:" ++ v "{\"jsonrpc\":\"2.0\",\"id\":1,\"id\":2,\"method\":\"m\",\"params\":{}}"
        , "bad-id:" ++ v "{\"jsonrpc\":\"2.0\",\"id\":true,\"method\":\"m\",\"params\":{}}"
        , "params-arr:" ++ v (req "m" "[]")
        , "no-method:" ++ v "{\"jsonrpc\":\"2.0\",\"id\":1,\"params\":{}}"
        , "depth:" ++ v (req "ghcd.get_decl_slice" "{\"epoch\":0,\"symbol\":\"x\",\"depth\":99}")
        , "neg-depth:" ++ v (req "ghcd.get_decl_slice" "{\"epoch\":0,\"symbol\":\"x\",\"depth\":-1}")
        , "numtests:" ++ v (req "ghcd.check_equiv" "{\"old_epoch\":0,\"new_epoch\":0,\"symbol\":\"f\",\"num_tests\":0}")
        , "empty-sym:" ++ v (req "ghcd.get_decl_slice" "{\"epoch\":0,\"symbol\":\"\"}")
        , "ctrl-sym:" ++ v (req "ghcd.get_decl_slice" "{\"epoch\":0,\"symbol\":\"a\\u0001b\"}")
        , "bad-edit:" ++ v (req "ghcd.speculate_patch" "{\"base_epoch\":0,\"edits\":[{\"file\":\"A.ws\",\"start_line\":0,\"end_line\":0,\"replacement\":[\"x\"]}]}")
        , "fp-mal:" ++ v (req "ghcd.diagnostics" "{\"epoch\":0,\"daemon_epoch\":\"zz\"}")
        , "fp-type:" ++ v (req "ghcd.diagnostics" "{\"epoch\":0,\"daemon_epoch\":5}")
        , "oversize:" ++ ve (validateMcpRequestText big)
        , "render:" ++ flat (renderMcpRpcError (McpRpcError (JNumber 7) (-32602) "bad"))
    , "epoch0:" ++ rEpoch0
    , "unk:" ++ rUnk
    , "stale:" ++ rStale
    , "bound-ok:" ++ rBoundOk
    , "bound-mismatch:" ++ rBoundBad
    , "unbound:" ++ rUnbound
    , "fp-only-ok:" ++ rFpOnly
    ]
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    pkgs = ["base", "containers", "ghc", "unix", "directory", "bytestring", "deepseq", "ghc-boot", "filepath"]
    with tempfile.TemporaryDirectory(prefix="w280-s7c-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/codegen", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0; subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/ghcd'}", f"-i{w/'native-hs/codegen'}", f"-i{w/'native-hs/declscc'}", f"-i{w}"]
        flags = [x for p in pkgs for x in ("-package", p)]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", *flags, *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")], cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=180)
        assert p.returncode == 0, p.stderr[-2000:]
    return dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        t, m = TOOLS.read_text(), MAIN.read_text()
        self.assertTrue(all(x in t for x in ("validateMcpRequestText", "validateMcpRequest", "checkMcpRequestEpoch", "renderMcpRpcError", "maxMcpFrameBytes")))
        self.assertTrue(all(x in m for x in ("validateMcpRequestText", "checkMcpRequestEpoch", "handleLine", "readBoundedStdioLine", "65535")))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_negative_epoch(self):
        self.assertEqual(self.o.get("neg-epoch"), "-32602:invalid params: epoch out of range: -1")
        self.assertEqual(self.o.get("oversize", "")[:7], "-32600:")
        self.assertIn("oversized frame", self.o.get("oversize", ""))
    def test_positive_requests(self):
        for k in ("ok", "ok-notif", "ok-edits", "epoch0", "bound-ok", "fp-only-ok"):
            self.assertEqual(self.o.get(k), "OK", k)
        self.assertIn('"code":-32602', self.o.get("render", "")); self.assertIn('"id":7', self.o.get("render", ""))
    def test_negative_refusals(self):
        cases = {"str-epoch": "-32602", "huge-epoch": "-32602", "depth": "-32602", "neg-depth": "-32602",
                 "numtests": "-32602", "empty-sym": "-32602", "ctrl-sym": "-32602", "bad-edit": "-32602",
                 "fp-mal": "-32602", "fp-type": "-32602", "params-arr": "-32602"}
        for k, code in cases.items(): self.assertTrue(self.o.get(k, "").startswith(code + ":"), (k, self.o.get(k)))
        env = {"bad-version": "-32600", "dup-key": "-32600", "bad-id": "-32600", "no-method": "-32600"}
        for k, code in env.items(): self.assertTrue(self.o.get(k, "").startswith(code + ":"), (k, self.o.get(k)))
        self.assertIn("unknown epoch 9999", self.o.get("unk", "")); self.assertTrue(self.o.get("unk", "").startswith("-32000:"))
        self.assertIn("stale epoch 1", self.o.get("stale", "")); self.assertTrue(self.o.get("stale", "").startswith("-32000:"))
        self.assertIn("daemon epoch mismatch", self.o.get("bound-mismatch", ""))
        self.assertIn("unbound", self.o.get("unbound", ""))
        self.assertIn("malformed fingerprint", self.o.get("fp-mal", ""))
if __name__ == "__main__": unittest.main()
