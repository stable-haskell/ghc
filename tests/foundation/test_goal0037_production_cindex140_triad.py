#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Standalone triad for GHC.Driver.CheckedCompanion.loadBinding (cindex140).

Regression (leak136): an arbitrary ambient GHC_JVM_CHECKED_C_BINDING must
never be accepted without an explicit .c whose staged bytes hash-match the
immutable /nix/store GHC_JVM_TEST_C_INDEX entry.  Positive (+): driver-style
staged symlinks for the manifest .c and its headers return exactly
"<image-sha256>:<symbol>:<signature>".  Negative (-): traversal/absolute/
unknown .c names, tampered or oversize sources, a missing header, a FIFO
(also with a writer held open), a sparse oversize file, a directory, and a
wrongly-shaped or unset index path all refuse with LEFT and no RIGHT.
Regression (astra146 items 4/6): the module must typecheck (ioeGetErrorType,
digest-returning checkHash, branch-local signature parsing) and must read
only through openFd/nonBlock + getFdStatus on the descriptor capped at
bound+1 under bracket, never pathname status/readFile.
The probe is built standalone from the real module + LinkMetadata +
PkgCasHash with the cabal strict-warning flag set; no build beyond that.
"""
from __future__ import annotations
import glob, hashlib, json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE_HS = """module Main (main) where
import GHC.Driver.CheckedCompanion (loadBinding)
import System.Environment (getArgs)
main :: IO ()
main = do
  args <- getArgs
  case args of
    [p] -> loadBinding p >>= \\r -> case r of
      Right v -> putStrLn ("RIGHT " ++ v)
      Left e -> putStrLn ("LEFT " ++ e)
    _ -> putStrLn "LEFT usage"
"""
MAX_SOURCE = 1048576
def find_index():
    env = os.environ.get("GHC_JVM_TEST_C_INDEX", "")
    if Path(env).is_file(): return Path(env)
    hits = sorted(glob.glob("/nix/store/*-ghc-jvm-pixel-c-companions/manifest.json"))
    return Path(hits[-1]) if hits else None
def find_src(name):
    hits = sorted(glob.glob(f"/nix/store/*ghc*raw-src/testsuite/tests/codeGen/should_run/{name}"))
    return Path(hits[-1]) if hits else None
class Cindex140TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.index = find_index()
        if cls.index is None: raise unittest.SkipTest("trusted C index not provisioned in /nix/store")
        cls.manifest = json.loads(cls.index.read_text(encoding="utf-8"))
        cls.lib = cls.manifest["libraries"][0]
        cls.c_name = next(n for n in cls.lib["sources"] if n.endswith(".c"))
        cls.headers = [n for n in cls.lib["sources"] if n.endswith(".h")]
        cls.src_dir = {}
        for name in cls.lib["sources"]:
            found = find_src(name)
            if found is None: raise unittest.SkipTest(f"pinned source {name} not in store ghc-src")
            if hashlib.sha256(found.read_bytes()).hexdigest() != cls.lib["sources"][name]:
                raise unittest.SkipTest(f"pinned source {name} hash differs from manifest")
            cls.src_dir[name] = found
        if len(cls.lib["symbols"]) != 1: raise unittest.SkipTest("manifest library is not single-symbol")
        cls.symbol, cls.signature = next(iter(cls.lib["symbols"].items()))
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-cindex140-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name) / "work"; cls.work.mkdir()
        (cls.work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
               "-Wincomplete-record-updates", "-Wmissing-export-lists", "-Wno-name-shadowing",
               "-cpp", f"-i{ROOT}/native-hs/ghcd", f"-i{ROOT}/native-hs/driver", f"-i{ROOT}/native-hs/mstg",
               "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=cls.work, timeout=600, capture_output=True)
        if res.returncode != 0: raise AssertionError(f"standalone probe build refused:\n{res.stderr.decode('utf-8', 'replace')}")
        cls.probe = cls.work / "probe"
        for name, src in cls.src_dir.items(): os.symlink(src, cls.work / name)
        fake_sha = hashlib.sha256(b"ambient-only").hexdigest()
        cls.binding = f"{fake_sha}:{cls.symbol}:{cls.signature}"
    def load(self, arg, index="default", extra_env=None):
        env = {"PATH": os.environ.get("PATH", ""), "GHC_JVM_CHECKED_C_BINDING": self.binding}
        if index == "default": env["GHC_JVM_TEST_C_INDEX"] = str(self.index)
        elif index is not None: env["GHC_JVM_TEST_C_INDEX"] = index
        if extra_env: env.update(extra_env)
        res = subprocess.run([str(self.probe), arg], cwd=self.work, timeout=60, capture_output=True, env=env)
        out = res.stdout.decode("utf-8", "replace")
        self.assertEqual(res.returncode, 0, f"probe must fail closed, not crash:\n{out}\n{res.stderr.decode('utf-8', 'replace')}")
        self.assertTrue(out.startswith(("LEFT ", "RIGHT ")), f"probe verdict malformed: {out!r}")
        return out.strip()
    def assert_refused(self, out):
        self.assertTrue(out.startswith("LEFT "), f"expected deterministic refusal, got: {out}")
    def test_regression_ambient_binding_without_trusted_c_refused(self):
        (self.work / "evil_c.c").write_text("void t_printf(void){}\n", encoding="utf-8")
        self.assert_refused(self.load("evil_c.c"))
    def test_regression_descriptor_bounded_read_contract(self):
        src = (ROOT / "native-hs/ghcd/GHC/Driver/CheckedCompanion.hs").read_text(encoding="utf-8")
        for needle in ("ioeGetErrorType", "openFd", "nonBlock", "getFdStatus", "fdReadBuf", "bracket"):
            self.assertIn(needle, src)
        for banned in ("ioErrorType", "B.readFile", "getFileStatus"):
            self.assertNotIn(banned, src)
    def test_positive_staged_symlink_pair_returns_exact_binding(self):
        expected = f"RIGHT {self.lib['sha256']}:{self.symbol}:{self.signature}"
        self.assertEqual(self.load(self.c_name), expected)
    def test_negative_traversal_absolute_unknown_and_non_c_refused(self):
        for arg in (f"../{self.c_name}", str(self.work / self.c_name), "nope_c.c", self.headers[0] if self.headers else "x.h", "./x.c"):
            with self.subTest(arg=arg): self.assert_refused(self.load(arg))
    def test_negative_tampered_oversize_fifo_and_missing_header_refused(self):
        c_path = self.work / self.c_name
        real = c_path.resolve()
        c_path.unlink(); c_path.write_bytes(b"tampered\n")
        self.assert_refused(self.load(self.c_name))
        c_path.write_bytes(b"x" * (MAX_SOURCE + 1))
        self.assert_refused(self.load(self.c_name))
        c_path.unlink(); os.mkfifo(c_path)
        self.assert_refused(self.load(self.c_name))
        c_path.unlink(); os.symlink(real, c_path)
        for header in self.headers:
            saved = (self.work / header).resolve(); link = self.work / header
            link.unlink()
            with self.subTest(header=header): self.assert_refused(self.load(self.c_name))
            os.symlink(saved, link)
        self.assert_refused(self.load(self.c_name, index=None))
        wrong = self.work / "manifest.json"; wrong.write_bytes(self.index.read_bytes())
        self.assert_refused(self.load(self.c_name, index=str(wrong)))
    def test_negative_sparse_fifo_writer_and_directory_refused(self):
        c_path = self.work / self.c_name
        real = c_path.resolve()
        c_path.unlink(); c_path.touch(); os.truncate(c_path, MAX_SOURCE + 1)
        self.assert_refused(self.load(self.c_name))  # sparse oversize: size cap on descriptor
        c_path.unlink(); os.mkfifo(c_path)
        held = os.open(c_path, os.O_RDWR)  # writer held open: blocking open/read would stall
        try: self.assert_refused(self.load(self.c_name))
        finally: os.close(held)
        c_path.unlink(); c_path.mkdir()
        self.assert_refused(self.load(self.c_name))
        c_path.rmdir(); os.symlink(real, c_path)
        self.assertEqual(self.load(self.c_name), f"RIGHT {self.lib['sha256']}:{self.symbol}:{self.signature}")
if __name__ == "__main__": unittest.main()
