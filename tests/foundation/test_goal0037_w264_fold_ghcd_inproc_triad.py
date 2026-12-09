#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w264-08: ghcd folded in-process into UnifiedMstgDriverMain.

Builds the single target-bound unified executable (UnifiedMstgDriverMain
-> UnifiedGhcdDaemon -> ghcd handlers, pinned GHC 9.14, -Wall -Werror,
zero Python) and probes its resident surfaces live.

Triad: (+) --lsp/--dap/--mcp sessions + --daemon serve/status/stop;
(-) --lsp --dap, --daemon --lsp, mismatched/unknown --backend fail
closed with empty stdout; regression: matching --backend=jvm accepted
and the bound-leg guard is wired in both driver entry paths.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, time, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs/mstg/UnifiedMstgDriverMain.hs"
DAEMON = ROOT / "native-hs/mstg/UnifiedGhcdDaemon.hs"
GHCDMAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"
PINNED = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
BIN = ROOT / ".build/w264-fold/bin/jvm-unknown-java25-ghc"
OBJ = ROOT / ".build/native-cli/canonical-drv-obj"
DIRS = "mstg codegen clr jstg declscc driver wasmgc llvm ghcd frontend-tools".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split()
        for x in ("-package", p)]

def ghc() -> str:
    found = os.environ.get("PINNED_GHC") or (PINNED if Path(PINNED).is_file() else shutil.which("ghc") or "")
    assert found and Path(found).is_file(), "pinned GHC 9.14 not found"
    return found

def build() -> Path:
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in (DRIVER, DAEMON, GHCDMAIN)):
        return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    cmd = [ghc(), "--make", "-O1", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages",
           *PKGS, *[f"-i{ROOT}/native-hs/{d}" for d in DIRS], "-main-is", "Main", str(DRIVER),
           "-outputdir", str(OBJ), "-o", str(BIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1800)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN

def frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n%s" % (len(body), body)

def bodies(data: bytes) -> list[bytes]:
    out, rest = [], data
    while rest:
        head, sep, tail = rest.partition(b"\r\n\r\n")
        assert sep, f"unframed bytes: {rest!r}"
        n = int([l for l in head.split(b"\r\n") if l.lower().startswith(b"content-length")][0].split(b":")[1])
        out.append(tail[:n]); rest = tail[n:]
    return out

class FoldGhcdTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.bin = build(); cls.tmp = tempfile.TemporaryDirectory(prefix="w264-fold-"); cls.work = Path(cls.tmp.name)
    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()
    def run_bin(self, args, feed=None, timeout=60):
        return subprocess.run([str(self.bin), *args], input=feed, capture_output=True,
                              cwd=str(self.work), timeout=timeout)
    def test_plus_lsp_session(self) -> None:
        feed = frame(b'{"jsonrpc":"2.0","id":1,"method":"initialize"}') + frame(b'{"jsonrpc":"2.0","id":2,"method":"shutdown"}') + frame(b'{"jsonrpc":"2.0","method":"exit"}')
        proc = self.run_bin(["--lsp"], feed)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        got = bodies(proc.stdout)
        self.assertEqual(len(got), 2)
        self.assertIn(b'"capabilities"', got[0]); self.assertIn(b'"result":null', got[1])
    def test_plus_dap_session(self) -> None:
        feed = frame(b'{"seq":1,"type":"request","command":"initialize"}') + frame(b'{"seq":2,"type":"request","command":"disconnect"}')
        proc = self.run_bin(["--dap"], feed)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        got = bodies(proc.stdout)
        self.assertEqual(len(got), 2)
        self.assertIn(b'"success":true', got[0]); self.assertIn(b'supportsConfigurationDoneRequest', got[0])
    def test_plus_mcp_session(self) -> None:
        lines = [b'{"jsonrpc":"2.0","id":1,"method":"initialize"}', b'{"jsonrpc":"2.0","id":2,"method":"tools/list"}', b'{"jsonrpc":"2.0","id":3,"method":"ping"}']
        proc = self.run_bin(["--mcp"], b"\n".join(lines) + b"\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        replies = proc.stdout.split(b"\n")
        self.assertIn(b'"protocolVersion"', replies[0]); self.assertIn(b'"tools"', replies[1]); self.assertIn(b'"id":3', replies[2])
    def test_plus_daemon_serve_status_stop(self) -> None:
        sock = str(self.work / "ghcd.sock")
        serve = subprocess.Popen([str(self.bin), "--daemon-serve", "--socket", sock],
                                 stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, cwd=str(self.work))
        try:
            status = None
            for _ in range(100):
                status = self.run_bin(["--daemon-status", "--socket", sock], timeout=10)
                if status.returncode == 0: break
                time.sleep(0.3)
            self.assertIsNotNone(status); self.assertEqual(status.returncode, 0, status.stderr)
            self.assertIn(b"ok", (status.stdout + status.stderr).lower())
            stop = self.run_bin(["--daemon-stop", "--socket", sock], timeout=10)
            self.assertEqual(stop.returncode, 0, stop.stderr); self.assertEqual(serve.wait(timeout=30), 0)
        finally:
            if serve.poll() is None: serve.kill()
    def test_minus_conflicts_fail_closed(self) -> None:
        for args, needle in [(["--lsp", "--dap"], b"cannot combine"), (["--daemon", "--lsp"], b"cannot combine --daemon"),
                             (["--backend=clr"], b"conflicting --backend 'clr'"), (["--backend=bogus"], b"unknown backend")]:
            with self.subTest(args=args):
                proc = self.run_bin(args)
                self.assertNotEqual(proc.returncode, 0); self.assertEqual(proc.stdout, b""); self.assertIn(needle, proc.stderr)
    def test_regression_matching_backend_and_wiring(self) -> None:
        proc = self.run_bin(["--backend=jvm", "--numeric-version"])
        self.assertEqual(proc.returncode, 0, proc.stderr); self.assertTrue(proc.stdout.strip())
        driver = DRIVER.read_text(encoding="utf-8")
        self.assertIn("case backendMismatch target flags0", driver)  # main guard
        self.assertIn("Just mismatch <- backendMismatch target flags", driver)  # runCompile guard
        self.assertIn("runLiveProtocolMode flags0", driver); self.assertIn("daemonDispatch expArgs flags0", driver)
        self.assertIn("daemonProtocolConflict flags", DAEMON.read_text(encoding="utf-8"))
        self.assertIn("Note [W264 Unified Ghcd Fold]", GHCDMAIN.read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__":
    unittest.main()
