#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Goal 0037 w268 unified ``exe:ghc`` stage1/stage2.
Hadrian-free Cabal build of ``exe:ghc`` (sharing ``GhcdMain.hs`` with
``exe:ghcd``): ``--daemon``/``--lsp``/``--dap``/``--mcp`` surfaces,
``--version``/``--info`` probes, in-process ``--backend`` routing.
Regression: pre-slice only ``exe:ghcd`` refused those modes. Positive:
both stages build/probe, sessions run with failing python shims on PATH.
Negative: bad backend operands/combined modes fail closed, empty stdout.
"""
from __future__ import annotations
import os, re, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"
MK = ROOT / "mk/goal0037-stage12.mk"
STAGES = [ROOT / "cabal.project.stage1", ROOT / "cabal.project.stage2"]
BUILD = ROOT / ".build/goal0037"
BINS = [BUILD / "stage1/ghc", BUILD / "stage2/ghc"]
SRC = STAGES + [CABAL, MAIN, MK]
JVM_LINE = b"jvm  jvm-unknown-java25  jar\n"

def ghc_bin() -> str:
    for cand in (os.environ.get("PINNED_GHC", ""), str(Path.home() / ".ghcup/bin/ghc"), shutil.which("ghc") or ""):
        if cand and Path(cand).exists():
            return cand
    raise unittest.SkipTest("no GHC available")


def run(binary: Path, args, feed: bytes | None = None, env=None, timeout=30):
    e = dict(os.environ); e.update(env or {})
    return subprocess.run([str(binary), *args], input=feed, capture_output=True, timeout=timeout, env=e, cwd=str(ROOT))


def frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n%s" % (len(body), body)

class TestGoal0037W265UnifiedExeStage12(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        stale = any(not b.exists() or max(s.stat().st_mtime for s in SRC) > b.stat().st_mtime for b in BINS)
        if stale:
            env = dict(os.environ, PINNED_GHC=ghc_bin())
            env["PATH"] = str(Path.home() / ".ghcup/bin") + os.pathsep + env.get("PATH", "")
            proc = subprocess.run(["make", "-f", str(MK), "stage1", "stage2"], capture_output=True, timeout=2400, env=env, cwd=str(ROOT))
            if proc.returncode != 0:
                raise AssertionError("make stage1 stage2 failed:\n" + proc.stdout.decode("utf-8", "replace")[-3000:] + proc.stderr.decode("utf-8", "replace")[-3000:])
        for b in BINS + [BUILD / "stage1/ghcd", BUILD / "stage2/ghcd"]:
            if not (b.exists() and os.access(b, os.X_OK)):
                raise AssertionError(f"stage binary missing: {b}")

    # regression + static wiring
    def test_regression_exe_ghc_and_modes_present(self) -> None:
        cabal, main = CABAL.read_text(), MAIN.read_text()
        self.assertRegex(cabal, r"(?m)^executable ghc$")
        self.assertRegex(cabal, r"(?m)^executable ghcd$")
        self.assertEqual(cabal.count("main-is:          GhcdMain.hs"), 2)
        for tok in ('"--daemon"', '"--info"', '"--backend"', '"--list-backends"'):
            self.assertIn(tok, main, tok)
        for stage in STAGES:
            text = stage.read_text()
            self.assertIn("ghcd/ghcd.cabal", text)
            self.assertIn("write-ghc-environment-files: never", text)
        mk = MK.read_text()
        for tok in ("exe:ghc", "exe:ghcd", "stage1/ghc", "stage2/ghc", "--info"):
            self.assertIn(tok, mk, tok)

    def test_regression_both_stage_binaries_agree(self) -> None:
        outs = []
        for b in BINS:
            p = run(b, ["--version"]); self.assertEqual(p.returncode, 0, p.stderr)
            self.assertIn(b"0.1.0.0", p.stdout); self.assertIn(b"9.14", p.stdout)
            outs.append(p.stdout)
            p = run(b, ["--backend", "jvm"]); self.assertEqual(p.returncode, 0, p.stderr)
            self.assertEqual(p.stdout, JVM_LINE)
        self.assertEqual(outs[0], outs[1])
        self.assertEqual(run(BINS[1], ["--backend", "jvm"]).stdout, JVM_LINE)  # pre-slice: refused

    def test_plus_static_hadrian_free_no_python(self) -> None:
        for path in SRC:
            text = path.read_text().lower()
            self.assertNotIn("python", text, str(path))
            for m in re.finditer(r"hadrian", text):
                self.assertIn("hadrian-free", text[max(0, m.start() - 8):m.end() + 8], str(path))
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wmissing-export-lists"):
            self.assertIn(flag, CABAL.read_text(), flag)

    def test_plus_info_and_backend_routing(self) -> None:
        p = run(BINS[1], ["--info"]); self.assertEqual(p.returncode, 0, p.stderr)
        for needle in (b"backends: ncg llvm jvm clr wasmgc", b"--daemon", b"--lsp", b"os:", b"arch:"):
            self.assertIn(needle, p.stdout, needle)
        p = run(BINS[1], ["--list-backends"]); self.assertEqual(p.returncode, 0, p.stderr)
        for name in (b"ncg", b"llvm", b"jvm", b"clr", b"wasmgc"):
            self.assertIn(name, p.stdout)
        fwd = run(BINS[1], ["--backend", "llvm", "ncg"]); rev = run(BINS[1], ["--target", "ncg", "llvm"])
        self.assertEqual(fwd.stdout, rev.stdout); self.assertIn(b"ncg", fwd.stdout); self.assertIn(b"llvm", fwd.stdout)
        self.assertLess(fwd.stdout.index(b"ncg"), fwd.stdout.index(b"llvm"))  # canonical order

    def test_plus_daemon_lsp_dap_mcp_sessions(self) -> None:
        p = run(BINS[1], ["--daemon"], b"ping\nhealth\nbogus\nquit\n")
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn(b"pong\n", p.stdout); self.assertIn(b"error: unknown command", p.stdout)
        init = b'{"jsonrpc":"2.0","id":1,"method":"initialize"}'
        p = run(BINS[1], ["--lsp"], frame(init) + frame(b'{"jsonrpc":"2.0","method":"exit"}'))
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn(b'"capabilities"', p.stdout)
        disc = b'{"jsonrpc":"2.0","id":9,"method":"disconnect"}'
        p = run(BINS[1], ["--dap"], frame(init) + frame(disc))
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn(b"supportsEvaluateForHovers", p.stdout)
        p = run(BINS[1], ["--mcp"], b'{"jsonrpc":"2.0","id":1,"method":"ping"}\n')
        self.assertEqual(p.returncode, 0, p.stderr); self.assertIn(b"pong", p.stdout)

    def test_plus_zero_python_runtime(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            for name in ("python", "python3"):
                shim = Path(tmp) / name
                shim.write_text("#!/bin/sh\nexit 3\n"); shim.chmod(0o755)
            env = {"PATH": tmp + os.pathsep + str(Path.home() / ".ghcup/bin") + os.pathsep + "/usr/bin:/bin"}
            for args, feed in ((["--version"], None), (["--info"], None), (["--backend", "jvm"], None),
                               (["--daemon"], b"ping\nquit\n"), (["--mcp"], b'{"jsonrpc":"2.0","id":1,"method":"ping"}\n')):
                p = run(BINS[1], args, feed, env=env)
                self.assertEqual(p.returncode, 0, f"{args}: {p.stderr}")
                self.assertNotEqual(p.stdout, b"", str(args))

    def assert_refused(self, args) -> subprocess.CompletedProcess:
        p = run(BINS[1], args)
        self.assertNotEqual(p.returncode, 0, args)
        self.assertEqual(p.stdout, b"", args)
        self.assertNotEqual(p.stderr, b"", args)
        return p

    def test_minus_refusals_fail_closed(self) -> None:
        for args in (["--bogus"], ["--lsp", "--dap"], ["--info", "extra"], ["--daemon", "extra"], []):
            self.assert_refused(args)
        self.assertIn(b"--backend", self.assert_refused(["--backend"]).stderr)
        self.assertIn(b"unknown", self.assert_refused(["--backend", "bogus"]).stderr)
        self.assertIn(b"duplicate", self.assert_refused(["--backend", "jvm", "jvm"]).stderr)
        self.assertIn(b"duplicate", self.assert_refused(["--backend", "jvm", "jvm25"]).stderr)
        self.assertIn(b"empty", self.assert_refused(["--backend", ""]).stderr)
        self.assert_refused(["--backend", "jvm", "--lsp"])


if __name__ == "__main__":
    unittest.main()
