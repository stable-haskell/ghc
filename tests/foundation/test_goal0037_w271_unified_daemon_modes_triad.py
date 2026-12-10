#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271-s5b unified daemon modes triad (INV-COMP-007/QUAL-007).
Regression: --daemon/--lsp/--dap/--mcp with trailing --target=B were refused.
Positive (+): each mode serves a real session with --target={jvm,clr,llvm,
wasmgc,ncg} (eq and pair forms), daemon info names the target; standalone
--target=B prints its registry row. No external ghc/python at runtime.
Negative (-): unknown/empty/missing/duplicate targets and combined modes
fail closed (rc!=0, empty stdout); target-first + mode stays refused.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s  # noqa: F401  (no git log -S)
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"; MAIN = GHCD / "GhcdMain.hs"; CABAL = GHCD / "ghcd.cabal"
FAST = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
        "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
        "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
ROWS = {"jvm": b"jvm  jvm-unknown-java25  jar\n", "clr": b"clr  clr-unknown-clr10  dll\n",
        "llvm": b"llvm  llvm-bitcode  bc\n", "wasmgc": b"wasmgc  wasm32-unknown-wasmgc  wasm\n"}
BIN = None

def env(extra=None):
    e = dict(os.environ); e["PATH"] = FAST + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; e.update(extra or {}); return e

def run(args, feed=None, extra_env=None, timeout=60):
    return subprocess.run([str(BIN), *args], input=feed, capture_output=True,
                          timeout=timeout, env=env(extra_env), cwd=str(ROOT))

def frame(body):
    return b"Content-Length: %d\r\n\r\n%s" % (len(body), body)

def build():
    cabal = shutil.which("cabal", path=env()["PATH"]) or sorted(glob.glob(FAST.split(":")[2] + "/cabal"))[0]
    farm = ROOT / ".build/w271-s5b/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():  # one-cabal symlink farm (Cabal-5554/5559)
        if src.suffix == ".cabal" and src.name != "ghcd.cabal": continue
        dst = pkg / src.name
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        dst = farm / d
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    p = subprocess.run([cabal, "build", "exe:ghc", "exe:ghcd"], capture_output=True,
                       timeout=2400, env=env(), cwd=str(farm))
    if p.returncode != 0:
        raise AssertionError("cabal build failed:\n" + (p.stdout + p.stderr).decode("utf-8", "replace")[-3000:])
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=env(), cwd=str(farm))
    return Path(q.stdout.decode().strip().splitlines()[-1])

class TestW271S5bUnifiedDaemonModes(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        global BIN; BIN = build()

    def test_static_wiring_no_external_ghc_or_python(self):
        cabal, main = CABAL.read_text(), MAIN.read_text()
        self.assertEqual(cabal.count("main-is:          GhcdMain.hs"), 2)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Wmissing-export-lists"):
            self.assertIn(flag, cabal, flag)
        for tok in ('"--daemon"', '"--lsp"', '"--dap"', '"--mcp"', '"--target="', '"--backend="'):
            self.assertIn(tok, main, tok)
        low = (cabal + main).lower()
        for banned in ("rawsystem", "system.process", "python"):
            self.assertNotIn(banned, low, banned)

    def test_plus_standalone_target_rows(self):
        for name, row in ROWS.items():
            for args in ((f"--target={name}",), ("--target", name), (f"--backend={name}",)):
                p = run(list(args)); self.assertEqual(p.returncode, 0, (args, p.stderr)); self.assertEqual(p.stdout, row)
        p = run(["--target=ncg"]); self.assertEqual(p.returncode, 0, p.stderr)
        self.assertRegex(p.stdout, rb"^ncg  \S+  native\n$")

    def test_plus_modes_with_trailing_target(self):
        init = b'{"jsonrpc":"2.0","id":1,"method":"initialize"}'
        exitf = b'{"jsonrpc":"2.0","method":"exit"}'
        for name in ROWS:  # ncg row is host-dependent; all five qualifiers serve
            p = run(["--daemon", f"--target={name}"], b"info\nping\nquit\n")
            self.assertEqual(p.returncode, 0, (name, p.stderr))
            self.assertIn(b"pong\n", p.stdout); self.assertIn(b"target: " + name.encode() + b"\n", p.stdout)
        p = run(["--daemon", "--target", "llvm"], b"ping\nquit\n")
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn(b"pong\n", p.stdout)
        p = run(["--lsp", "--target=jvm"], frame(init) + frame(exitf))
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn(b'"capabilities"', p.stdout)
        disc = b'{"jsonrpc":"2.0","id":9,"method":"disconnect"}'
        p = run(["--dap", "--target=wasmgc"], frame(init) + frame(disc))
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn(b"supportsEvaluateForHovers", p.stdout)
        p = run(["--mcp", "--target=clr"], b'{"jsonrpc":"2.0","id":1,"method":"ping"}\n')
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn(b"pong", p.stdout)
        p = run(["--mcp", "--target", "ncg"], b'{"jsonrpc":"2.0","id":1,"method":"ping"}\n')
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn(b"pong", p.stdout)

    def test_plus_zero_python_no_ghc_on_path(self):
        with tempfile.TemporaryDirectory() as tmp:
            for n in ("python", "python3", "ghc", "cabal"):
                s = Path(tmp) / n; s.write_text("#!/bin/sh\nexit 3\n"); s.chmod(0o755)
            bare = {"PATH": tmp + ":/usr/bin:/bin"}
            for args, feed in ((["--target=jvm"], None), (["--daemon", "--target=llvm"], b"ping\nquit\n"),
                               (["--mcp", "--target=jvm"], b'{"jsonrpc":"2.0","id":1,"method":"ping"}\n')):
                p = run(list(args), feed, extra_env=bare)
                self.assertEqual(p.returncode, 0, (args, p.stderr)); self.assertNotEqual(p.stdout, b"")

    def assert_refused(self, args, needle=b""):
        p = run(list(args)); self.assertNotEqual(p.returncode, 0, args)
        self.assertEqual(p.stdout, b"", args); self.assertNotEqual(p.stderr, b"", args)
        if needle: self.assertIn(needle, p.stderr, args)

    def test_minus_refusals_fail_closed(self):
        self.assert_refused(["--target=bogus"], b"unknown"); self.assert_refused(["--target="], b"empty")
        self.assert_refused(["--target"], b"missing"); self.assert_refused(["--target", ""])
        self.assert_refused(["--daemon", "--target=bogus"], b"unknown")
        self.assert_refused(["--lsp", "--target="], b"empty")
        self.assert_refused(["--dap", "--target", "bogus"], b"unknown")
        self.assert_refused(["--mcp", "--seed", "--target=jvm"])
        self.assert_refused(["--daemon", "--target=jvm", "--target=llvm"])
        self.assert_refused(["--lsp", "--dap", "--target=jvm"])
        self.assert_refused(["--backend", "jvm", "--lsp"])
        self.assert_refused(["--bogus"]); self.assert_refused([])

    def test_regression_mode_plus_target_was_refused(self):
        # Pre-slice shapes: refused with usage on stderr and no session bytes.
        for args, feed in ((["--daemon", "--target=jvm"], b"ping\nquit\n"),
                           (["--lsp", "--target=jvm"], frame(b'{"jsonrpc":"2.0","id":1,"method":"initialize"}')),
                           (["--mcp", "--target=jvm"], b'{"jsonrpc":"2.0","id":1,"method":"ping"}\n')):
            p = run(list(args), feed); self.assertEqual(p.returncode, 0, (args, p.stderr))
            self.assertNotEqual(p.stdout, b"", args)

if __name__ == "__main__":
    unittest.main()
