#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w274-s5d: ``exe:ghc --lsp/--dap/--mcp`` dispatch + malformed refusal.

Regression: a resident surface that silently dispatched (or crashed on)
malformed JSON-RPC would corrupt the pipe; the codes below pin fail-closed.
Positive (+): one valid request per surface (plain and ``--target=jvm``
qualified) returns its documented result. Negative (-): malformed JSON,
bad envelopes, and framing violations get the exact error code, the loop
continues after well-framed errors, framing violations terminate after
one error frame, and combined/unknown/qualified-bad modes refuse with
nonzero exit, empty stdout, and a stderr usage line.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
GHCD = ROOT / "native-hs/ghcd"
FAST_PATH = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
             "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
             "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
BIN = None

def build_env() -> dict:
    e = dict(os.environ); e["PATH"] = FAST_PATH + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e

def build() -> None:
    global BIN
    cabal = shutil.which("cabal", path=build_env()["PATH"])
    if not cabal:
        raise unittest.SkipTest("no cabal available")
    farm = ROOT / ".build/w274-s5d/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():
        if src.suffix == ".cabal" and src.name != "ghcd.cabal": continue
        dst = pkg / src.name
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        dst = farm / d
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    r = subprocess.run([cabal, "build", "exe:ghc"], capture_output=True, timeout=2400, env=build_env(), cwd=str(farm))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=build_env(), cwd=str(farm))
    BIN = Path(q.stdout.decode().strip().splitlines()[-1])

def frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n%s" % (len(body), body)

def unframe(data: bytes) -> list:
    out, rest = [], data
    while rest:
        head, sep, rest = rest.partition(b"\r\n\r\n")
        assert sep, rest[:80]
        n = int(head.split(b":", 1)[1].strip())
        assert len(rest) >= n, (n, rest[:80])
        out.append(json.loads(rest[:n])); rest = rest[n:]
    return out

def run(args, inp: bytes = b""):
    return subprocess.run([str(BIN), *args], input=inp, capture_output=True, timeout=120)

LSP_INIT = frame(b'{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}')
LSP_EXIT = frame(b'{"jsonrpc":"2.0","method":"exit"}')
DAP_INIT = frame(b'{"seq":1,"type":"request","command":"initialize","arguments":{}}')

class GhcResidentTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()

    def test_regression_dispatch_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("Right DaemonLsp -> serveLsp", "Right DaemonDap -> serveDap",
                       "Right (DaemonMcp seeds) -> serveMcp", "serveQualified",
                       "isResidentModeArgs", "frameErr", "answerMcp", "answerVersioned",
                       "Note [Unified CLI dispatch]"):
            self.assertIn(needle, text, needle)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_valid_dispatch_all_modes(self) -> None:
        for extra in ([], ["--target=jvm"]):
            bodies = unframe(run(["--lsp", *extra], LSP_INIT + LSP_EXIT).stdout)
            self.assertEqual(bodies[0]["id"], 1); self.assertIn("result", bodies[0])
            bodies = unframe(run(["--dap", *extra], DAP_INIT).stdout)
            self.assertTrue(bodies[0]["success"]); self.assertIn("capabilities", bodies[0]["body"])
            out = run(["--mcp", *extra], b'{"jsonrpc":"2.0","id":9,"method":"ping"}\n')
            rep = json.loads(out.stdout.strip())
            self.assertEqual((rep["id"], rep["result"]), (9, {"pong": True}))

    def test_negative_malformed_lsp(self) -> None:
        bad = frame(b"not json") + frame(b'{"jsonrpc":"2.0","id":7}') + LSP_INIT + LSP_EXIT
        bodies = unframe(run(["--lsp"], bad).stdout)
        self.assertEqual([b["error"]["code"] for b in bodies[:2]], [-32700, -32600])
        self.assertEqual(bodies[1]["id"], 7); self.assertIn("result", bodies[2])  # loop continued
        for junk in (b"Content-Type: x\r\n\r\n{}", b"Content-Length: 999999999999\r\n\r\n{}",
                     b"Content-Length: -3\r\n\r\n{}"):
            bodies = unframe(run(["--lsp"], junk).stdout)
            self.assertEqual(len(bodies), 1)  # framing violation: one frame, terminate
            self.assertEqual(bodies[0]["error"]["code"], -32700)

    def test_negative_malformed_dap(self) -> None:
        bodies = unframe(run(["--dap"], frame(b"not json") + DAP_INIT).stdout)
        self.assertFalse(bodies[0]["success"]); self.assertEqual(bodies[0]["message"], "parse error")
        self.assertTrue(bodies[1]["success"])  # loop continued after well-framed error
        bodies = unframe(run(["--dap"], frame(b'{"command":"bogus"}')).stdout)
        self.assertFalse(bodies[0]["success"]); self.assertEqual(bodies[0]["message"], "method not found")
        bodies = unframe(run(["--dap"], b"Content-Type: x\r\n\r\n{}").stdout)
        self.assertEqual(len(bodies), 1); self.assertFalse(bodies[0]["success"])  # terminate

    def test_negative_malformed_mcp(self) -> None:
        lines = [b"not json",
                 b'{"jsonrpc":"1.0","id":1,"method":"ping"}',
                 b'{"jsonrpc":"2.0","id":2}',
                 b'{"jsonrpc":"2.0","id":3,"method":42}',
                 b'{"jsonrpc":"2.0","id":{"x":1},"method":"ping"}',
                 b'{"jsonrpc":"2.0","id":4,"method":"ping","params":[1]}',
                 b'[1,2]',
                 b'{"jsonrpc":"2.0","id":5,"method":"no.such"}',
                 b'{"jsonrpc":"2.0","id":9,"method":"ping"}']
        reps = [json.loads(x) for x in run(["--mcp"], b"\n".join(lines) + b"\n").stdout.splitlines()]
        codes = [r["error"]["code"] if "error" in r else 0 for r in reps]
        self.assertEqual(codes, [-32700, -32600, -32600, -32600, -32600, -32602, -32600, -32601, 0])
        self.assertIsNone(reps[0]["id"]); self.assertIsNone(reps[4]["id"])  # bad ids -> null
        self.assertEqual(reps[1]["id"], 1); self.assertEqual(reps[-1]["result"], {"pong": True})

    def test_negative_mode_dispatch_refused(self) -> None:
        for args in (["--lsp", "--dap"], ["--dap", "--mcp"], ["--lsp", "extra"], ["--bogus"],
                     ["--lsp", "--target=bogus"], ["--target=bogus", "--lsp"],
                     ["--mcp", "--target="], ["--dap", "--target=jvm", "--target=llvm"]):
            p = run(args)
            self.assertNotEqual(p.returncode, 0, args)
            self.assertEqual(p.stdout, b"", args); self.assertIn(b"usage", p.stderr, args)

if __name__ == "__main__":
    unittest.main()
