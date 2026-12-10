#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s5b: ``exe:ghc --daemon`` warm recompile cache invalidation.

Regression: the line daemon answered only version/health/ping/info; a
``compile`` command was ``error: unknown command`` so no warm cache existed.
Positive (+): cold compile builds all modules, a no-edit recompile is fully
cached, a body-only upstream edit recompiles only that module (ABI cutoff),
and a signature edit upstream recompiles it plus transitive importers while
an unrelated module stays cached. Negative (-): arity/missing/broken-source
compiles fail closed with one ``error:`` line, the loop survives, and the
pre-failure cache is retained (reverting the edit is a full cache hit).
"""
from __future__ import annotations
import glob, os, select, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s  # noqa: F401
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"; MAIN = GHCD / "GhcdMain.hs"; CABAL = GHCD / "ghcd.cabal"
FAST = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
        "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
        "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
UP0 = "module Up where\nf :: Int -> Int\nf x = x + 1\n"
UP1 = "module Up where\nf :: Int -> Int\nf x = x + 2\n"
UP2 = "module Up where\nf :: Int -> Int -> Int\nf x y = x + y\n"
MID0 = "module Mid where\nimport Up\ng :: Int -> Int\ng x = Up.f x + 1\n"
MID2 = "module Mid where\nimport Up\ng :: Int -> Int\ng x = Up.f x x + 1\n"
MAIN_HS = "module Main where\nimport Mid\nentry = Mid.g 41\n"
OTHER = "module Other where\nh :: Int -> Int\nh x = x * 2\n"
ALL = {"Main", "Mid", "Other", "Up"}
BIN = None

def env(extra=None):
    e = dict(os.environ); e["PATH"] = FAST + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; e.update(extra or {}); return e

def build():
    cabal = shutil.which("cabal", path=env()["PATH"]) or sorted(glob.glob(FAST.split(":")[2] + "/cabal"))[0]
    farm = ROOT / ".build/w274-s5b/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():
        if src.suffix == ".cabal" and src.name != "ghcd.cabal": continue
        dst = pkg / src.name
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        dst = farm / d
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    p = subprocess.run([cabal, "build", "exe:ghc"], capture_output=True, timeout=3600, env=env(), cwd=str(farm))
    if p.returncode != 0:
        raise AssertionError("cabal build failed:\n" + (p.stdout + p.stderr).decode("utf-8", "replace")[-3000:])
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=env(), cwd=str(farm))
    return Path(q.stdout.decode().strip().splitlines()[-1])

class Daemon:
    def __init__(s, proj):
        s.p = subprocess.Popen([str(BIN), "--daemon"], stdin=subprocess.PIPE,
                               stdout=subprocess.PIPE, stderr=subprocess.PIPE, cwd=str(proj), env=env())
        s.buf = b""
    def line(s):
        while b"\n" not in s.buf:
            r, _, _ = select.select([s.p.stdout], [], [], 120)
            assert r, "daemon produced no output within 120s"
            chunk = os.read(s.p.stdout.fileno(), 65536)
            assert chunk, "daemon closed stdout"
            s.buf += chunk
        first, s.buf = s.buf.split(b"\n", 1); return first.decode()
    def cmd(s, text):
        s.p.stdin.write((text + "\n").encode()); s.p.stdin.flush()
        first = s.line()
        return [first, s.line()] if first.startswith("compiled:") else [first]
    def close(s):
        try:
            s.p.stdin.write(b"quit\n"); s.p.stdin.flush(); s.p.wait(timeout=30)
        except Exception:
            s.p.kill(); s.p.wait(timeout=30)
        for f in (s.p.stdin, s.p.stdout, s.p.stderr):
            try: f.close()
            except Exception: pass

def parse2(lines):
    assert len(lines) == 2, lines
    out = []
    for want, got in zip(("compiled", "cached"), lines):
        key, _, rest = got.partition(": ")
        assert key == want, lines
        rest = rest.strip()
        out.append(set() if rest in ("", "-") else set(rest.split(",")))
    return out[0], out[1]

class TestW274S5bWarmCache(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        global BIN; BIN = build()
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        proj = Path(self.tmp.name)
        (proj / "Up.hs").write_text(UP0); (proj / "Mid.hs").write_text(MID0)
        (proj / "Main.hs").write_text(MAIN_HS); (proj / "Other.hs").write_text(OTHER)
        self.proj = proj; self.d = Daemon(proj)
    def tearDown(self):
        self.d.close(); self.tmp.cleanup()
    def compile(self):
        return parse2(self.d.cmd("compile Main.hs Other.hs"))
    def test_regression_daemon_compile_wired(self):
        cabal, main = CABAL.read_text(), MAIN.read_text()
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertEqual(cabal.count("DaemonWarmCache"), 2)
        self.assertIn("contentFingerprint", (GHCD / "IncrementalChecker.hs").read_text())
        for tok in ('"compile"', "planWarmRecompile", "serveDaemonWith", "Note [Warm recompile cache]"):
            self.assertIn(tok, main + (GHCD / "DaemonWarmCache.hs").read_text(), tok)
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, cabal, flag)
        self.assertNotIn("rawSystem", (GHCD / "DaemonWarmCache.hs").read_text().lower())
        self.assertEqual(self.d.cmd("ping"), ["pong"])
    def test_plus_warm_invalidation_on_upstream_edit(self):
        self.assertEqual(self.compile(), (ALL, set()))          # cold
        self.assertEqual(self.compile(), (set(), ALL))          # warm hit
        (self.proj / "Up.hs").write_text(UP1)                   # body-only edit
        self.assertEqual(self.compile(), ({"Up"}, ALL - {"Up"}))
        (self.proj / "Up.hs").write_text(UP2)                   # signature edit
        (self.proj / "Mid.hs").write_text(MID2)
        self.assertEqual(self.compile(), ({"Main", "Mid", "Up"}, {"Other"}))
        self.assertEqual(self.compile(), (set(), ALL))          # warm again
    def test_minus_fail_closed_cache_retained(self):
        self.assertEqual(self.compile(), (ALL, set()))
        for bad in ("compile", "compile Missing.hs", "frobnicate"):
            got = self.d.cmd(bad)
            self.assertEqual(len(got), 1, bad); self.assertTrue(got[0].startswith("error:"), bad)
        (self.proj / "Up.hs").write_text("module Up where\nf :: Int -> Int\nf x = x +\n")
        got = self.d.cmd("compile Main.hs Other.hs")
        self.assertEqual(len(got), 1); self.assertTrue(got[0].startswith("error:"), got)
        (self.proj / "Up.hs").write_text(UP0)                   # revert to cached content
        self.assertEqual(self.compile(), (set(), ALL))
        self.assertEqual(self.d.cmd("ping"), ["pong"])

if __name__ == "__main__":
    unittest.main()
