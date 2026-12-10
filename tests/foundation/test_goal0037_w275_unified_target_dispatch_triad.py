#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w275-s5a: unified ``exe:ghc`` ``--target`` dispatch triad.

Regression: the registry probe accepted spellings the compile doors
refused (``ncg`` had no compile target at all; ``wasm``, ``jvm25`` and
``llvm-phaseB`` canonicalised for ``--backend`` but not for
``--target``/``--make``/``--to-target``), and ``--backend=`` with an
input never reached the in-process pipeline. Positive (+): one
``exe:ghc`` compiles ``--target={jvm,llvm,clr,wasmgc,ncg}`` (aliases
included, poisoned PATH) to real jar/bc/dll/wasm/native artifacts, the
jar runs 42 under the sibling ``java``, and ``--make``/pipe doors
agree. Negative (-): bogus/empty targets and ``--to-target=all`` fail
closed with empty stdout and no artifact file.
"""
from __future__ import annotations
import os, platform, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"; DAEMON = ROOT / "native-hs/ghcd/GHC/Driver/Daemon.hs"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"; MK = ROOT / "mk/goal0037-stage12.mk"
GHCD = ROOT / "native-hs/ghcd"
FAST_PATH = ("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin:"
             "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin:"
             "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin:")
BIN = None
MAGIC = {"jvm": b"PK", "llvm": b"BC\xc0\xde", "clr": b"MZ", "wasmgc": b"\x00asm"}
NATIVE_OK = (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF")

def env() -> dict:
    e = dict(os.environ); e["PATH"] = FAST_PATH + e.get("PATH", "")
    e["CABAL_JOBS"] = "2"; e["GHC_NUM_THREADS"] = "2"; return e

def build() -> None:
    global BIN
    cabal = shutil.which("cabal", path=env()["PATH"])
    if not cabal: raise unittest.SkipTest("no cabal available")
    farm = ROOT / ".build/w275-s5a/farm"; pkg = farm / "ghcd"; pkg.mkdir(parents=True, exist_ok=True)
    for src in GHCD.iterdir():
        if src.suffix == ".cabal" and src.name != "ghcd.cabal": continue
        dst = pkg / src.name
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(src)
    for d in ("codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc"):
        dst = farm / d
        if not dst.is_symlink() and not dst.exists(): dst.symlink_to(ROOT / "native-hs" / d)
    (farm / "cabal.project").write_text("packages: ./ghcd/ghcd.cabal\nwrite-ghc-environment-files: never\n")
    r = subprocess.run([cabal, "build", "exe:ghc"], capture_output=True, timeout=2400, env=env(), cwd=str(farm))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")
    q = subprocess.run([cabal, "list-bin", "exe:ghc"], capture_output=True, timeout=120, env=env(), cwd=str(farm))
    BIN = Path(q.stdout.decode().strip().splitlines()[-1])

class UnifiedTargetDispatchTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        build()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275-s5a-"))
        (cls.tmp / "poison-empty").mkdir()
        (cls.tmp / "Hello.hs").write_text("module Hello where\nentry = 42\n", encoding="utf-8")

    def go(self, args, inp=None):
        e = dict(os.environ); e["PATH"] = str(self.tmp / "poison-empty")
        return subprocess.run([str(BIN), *args], input=inp, capture_output=True, timeout=300, cwd=str(self.tmp), env=e)

    def ok(self, args, inp=None):
        p = self.go(args, inp); self.assertEqual(p.returncode, 0, (args, p.stderr[-2000:])); return p

    def refused(self, args, inp=None, out=None) -> None:
        if out and (self.tmp / out).exists(): (self.tmp / out).unlink()
        p = self.go(args, inp)
        self.assertNotEqual(p.returncode, 0, args); self.assertEqual(p.stdout, b"", args)
        if out: self.assertFalse((self.tmp / out).exists(), args)

    def test_regression_wired(self) -> None:
        text, dtxt = MAIN.read_text(encoding="utf-8"), DAEMON.read_text(encoding="utf-8")
        for needle in ("canonicalBackend", "backendNames", "Note [W275 unified target dispatch]"):
            self.assertIn(needle, dtxt, needle)
        for needle in ("resolveCompileTarget", "resolvePipeTarget", "hostNativeTargetName", "canonicalBackend"):
            self.assertIn(needle, text, needle)
        self.assertGreaterEqual(text.count("resolveCompileTarget"), 3)
        self.assertIn("target-dispatch-check", MK.read_text(encoding="utf-8"))
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_plus_all_targets_and_aliases(self) -> None:
        for tgt, magic in MAGIC.items():
            out = f"app-{tgt}.bin"
            self.ok([f"--target={tgt}", "-o", out, "Hello.hs"])
            self.assertTrue((self.tmp / out).read_bytes().startswith(magic), tgt)
        self.ok(["--target=ncg", "-o", "app-ncg.bin", "Hello.hs"])
        self.assertTrue(any((self.tmp / "app-ncg.bin").read_bytes().startswith(m) for m in NATIVE_OK))
        for alias, magic in (("wasm", MAGIC["wasmgc"]), ("jvm25", MAGIC["jvm"]), ("llvm-phaseB", MAGIC["llvm"])):
            self.assertTrue(self.ok([f"--target={alias}", "Hello.hs"]).stdout.startswith(magic), alias)
        self.assertTrue(self.ok(["--backend=jvm", "Hello.hs"]).stdout.startswith(b"PK"))
        self.assertTrue(self.ok(["--backend", "jvm", "Hello.hs"]).stdout.startswith(b"PK"))
        self.ok(["--make", "--target=ncg", "-o", "make-ncg.bin", "Hello.hs"])
        self.assertTrue(any((self.tmp / "make-ncg.bin").read_bytes().startswith(m) for m in NATIVE_OK))
        dump = self.ok(["--dump-bmstg", "-", "Hello.hs"]).stdout
        piped = self.ok(["--from-mstg", "-", "--to-target=ncg"], inp=dump).stdout
        self.assertTrue(any(piped.startswith(m) for m in NATIVE_OK), piped[:8])
        self.assertEqual(self.ok(["--backend", "ncg"]).stdout, self.ok(["--target=ncg"]).stdout)

    def test_plus_jar_runs_42_via_cached_javac_jdk(self) -> None:
        javac = resolve_javac(); java = str(Path(javac).with_name("java"))
        probe = self.tmp / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(\"ok\"); } }\n", encoding="utf-8")
        classes = cached_javac([probe], extra_flags=())
        r = subprocess.run([java, "-cp", str(classes), "Probe"], capture_output=True, timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"ok\n"), r.stderr)
        self.ok(["--target=jvm", "-o", "run.jar", "Hello.hs"])
        r = subprocess.run([java, "-jar", str(self.tmp / "run.jar")], capture_output=True, timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"42\n"), r.stderr)

    def test_negative_fail_closed(self) -> None:
        self.refused(["--target=bogus", "-o", "bogus.bin", "Hello.hs"], out="bogus.bin")
        self.refused(["--target=", "-o", "bogus.bin", "Hello.hs"], out="bogus.bin")
        self.refused(["--backend=bogus", "Hello.hs"])
        self.refused(["--backend", "bogus", "Hello.hs"])
        dump = self.ok(["--dump-bmstg", "-", "Hello.hs"]).stdout
        self.refused(["--from-mstg", "-", "--to-target=bogus"], inp=dump)
        self.refused(["--from-mstg", "-", "--to-target=all"], inp=dump)
        self.refused(["--make", "--target=bogus", "-o", "bogus.bin", "Hello.hs"], out="bogus.bin")

if __name__ == "__main__":
    unittest.main()
