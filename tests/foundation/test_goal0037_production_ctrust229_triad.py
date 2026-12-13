#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 ctrust229: RTS-matching trusted-store checks in Haskell.

Regression: CheckedCompanion hashed whatever sat at the lexical
pinned path (loadBinding readBoundedRegular for manifest/image);
a spoofed pinned-form store entry (non-root, writable, or symlink)
was accepted at compile time and only refused later by the RTS.
Post-fix the manifest and selected image go through
readTrustedBoundedRegular: parent directory, manifest, and image
must each be non-symlink directory/regular file, UID 0, no write
bit, with pre-open lstat and fstat identity pinned around the open.
Positive (+): the real provisioned /nix/store companions verify and
loadBinding returns the exact binding for staged sources.
Negative (-): isolated temporary symlink/FIFO/writable/user-owned
files and directories refuse via verifyTrustedEntry (lstat only,
FIFO cannot block); a temp untrusted index env and a tampered
staged source refuse via loadBinding.  Sources (.c/.h) keep the
existing bounded-regular read (staged-symlink support unchanged)."""
from __future__ import annotations
import glob, hashlib, json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE_HS = r"""
{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where
import Control.Exception (IOException, try)
import GHC.Driver.CheckedCompanion (loadBinding, verifyTrustedEntry)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
showV :: Either String () -> String; showV (Right ()) = "RIGHT ok"; showV (Left e) = "LEFT " ++ e
main :: IO (); main = do
  cli <- getArgs
  case cli of
    ["load", path] -> loadBinding path >>= \v -> putStrLn (case v of Right x -> "RIGHT " ++ x; Left e -> "LEFT " ++ e)
    ["verify", path, "dir"] -> checked (verifyTrustedEntry path True)
    ["verify", path, "file"] -> checked (verifyTrustedEntry path False)
    _ -> hPutStrLn stderr "usage: probe [load <file.c> | verify <path> <dir|file>]" >> exitFailure
  where
    checked act = do
      r <- try act
      putStrLn (case r of Left (e :: IOException) -> "LEFT io: " ++ show e; Right v -> showV v)
"""
def find_index():
    env = os.environ.get("GHC_JVM_TEST_C_INDEX", "")
    if env and Path(env).is_file(): return Path(env)
    hits = sorted(glob.glob("/nix/store/*-ghc-jvm-pixel-c-companions/manifest.json"))
    return Path(hits[-1]) if hits else None
def find_source(name, want):
    ghc_src = os.environ.get("GHC_SRC", "")
    roots = [Path(ghc_src) / "testsuite"] if ghc_src else []
    cands = sorted(p for r in roots for p in r.rglob(name)) if roots else [Path(p) for p in sorted(glob.glob(f"/nix/store/*raw-src/testsuite/**/{name}", recursive=True))]
    return next((p for p in cands if p.is_file() and hashlib.sha256(p.read_bytes()).hexdigest() == want), None)
class Ctrust229TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no host ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-ctrust229-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name) / "work"; cls.work.mkdir()
        (cls.work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        includes = [f"-i{ROOT}/native-hs/{d}" for d in ("codegen", "mstg", "driver", "jstg", "ghcd")]
        cmd = [ghc, "--make", "-O0", "-outputdir", ".", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
               "-Wincomplete-record-updates", "-Wmissing-export-lists", "-cpp", *includes, "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=cls.work, timeout=900, capture_output=True, text=True)
        if res.returncode != 0: raise AssertionError(f"probe build refused:\n{res.stderr[-4000:]}")
        cls.probe = cls.work / "probe"
        cls.bad = Path(cls.tmp.name) / "untrusted"; cls.bad.mkdir()
    @classmethod
    def run_probe(cls, argv, index=None, timeout=60):
        env = dict(os.environ); env["GHC_JVM_TEST_C_INDEX"] = str(index) if index else ""
        return subprocess.run([str(cls.probe), *[str(a) for a in argv]], cwd=cls.work, env=env, capture_output=True, text=True, timeout=timeout)
    def verify(self, path, kind): return self.run_probe(["verify", path, kind]).stdout.strip()
    def need_index(self):
        index = find_index()
        if index is None: raise unittest.SkipTest("no provisioned C index (set GHC_JVM_TEST_C_INDEX to an existing manifest)")
        return index
    def test_source_trusted_read_sites_exact(self):
        comp = (ROOT / "native-hs/ghcd/GHC/Driver/CheckedCompanion.hs").read_text(encoding="utf-8")
        self.assertIn("readTrustedBoundedRegular indexPath maxManifestBytes", comp)
        self.assertIn('maxImageBytes "image"', comp)
        self.assertIn("getSymbolicLinkStatus", comp); self.assertIn("sameIdentity pre status", comp)
        self.assertIn("fileOwner status /= 0", comp); self.assertIn("intersectFileModes` writeModes", comp)
        # staged .c/.h sources keep the plain bounded-regular read
        self.assertIn('readBoundedRegular name maxSourceBytes "source"', comp)
    def test_regression_untrusted_writable_file_refused_before_use(self):
        f = self.bad / "manifest.json"; f.write_bytes(b"{}"); os.chmod(f, 0o644)
        out = self.verify(f, "file")
        self.assertTrue(out.startswith("LEFT ") and "writable" in out and "not immutable" in out, out)
    def test_positive_real_trusted_store_verifies(self):
        index = self.need_index(); store = index.parent
        self.assertEqual(self.verify(store, "dir"), "RIGHT ok")
        self.assertEqual(self.verify(index, "file"), "RIGHT ok")
        doc = json.loads(index.read_text(encoding="utf-8"))
        for lib in doc["libraries"]: self.assertEqual(self.verify(store / lib["image"], "file"), "RIGHT ok")
    def test_positive_loadbinding_real_store_staged_sources(self):
        index = self.need_index(); doc = json.loads(index.read_text(encoding="utf-8")); lib = doc["libraries"][0]
        c_name = next(n for n in lib["sources"] if n.endswith(".c")); src = find_source(c_name, lib["sources"][c_name])
        if src is None: raise unittest.SkipTest(f"pinned source {c_name} hash-matching not found")
        for name in lib["sources"]:
            target = self.work / name
            if target.exists() or target.is_symlink(): target.unlink()
            member = src if name == c_name else src.parent / name
            if not member.is_file(): raise unittest.SkipTest(f"pinned source {name} missing beside {c_name}")
            os.symlink(member, target)
        sym, sig = next(iter(lib["symbols"].items()))
        res = self.run_probe(["load", c_name], index=index)
        self.assertEqual(res.stdout.strip(), f"RIGHT {lib['sha256']}:{sym}:{sig}", res.stdout + res.stderr)
        (self.work / c_name).unlink(); (self.work / c_name).write_bytes(b"tampered\n")
        self.assertTrue(self.run_probe(["load", c_name], index=index).stdout.startswith("LEFT "))
    def test_negative_temp_file_variants(self):
        plain = self.bad / "plain"; plain.write_bytes(b"x"); os.chmod(plain, 0o644)
        link = self.bad / "link.json"; os.symlink(plain, link)
        out = self.verify(link, "file"); self.assertTrue(out.startswith("LEFT ") and "symbolic link" in out, out)
        fifo = self.bad / "fifo"; os.mkfifo(fifo)  # lstat only: must refuse promptly, never block
        out = self.verify(fifo, "file"); self.assertTrue(out.startswith("LEFT ") and "not a regular file" in out, out)
        ro = self.bad / "readonly.json"; ro.write_bytes(b"{}"); os.chmod(ro, 0o444)
        out = self.verify(ro, "file"); self.assertTrue(out.startswith("LEFT ") and "not owned by UID 0" in out, out)
        out = self.verify(plain, "dir"); self.assertTrue(out.startswith("LEFT ") and "not a directory" in out, out)
        out = self.verify(self.bad, "file"); self.assertTrue(out.startswith("LEFT ") and "not a regular file" in out, out)
    def test_negative_temp_dir_variants(self):
        d = self.bad / "d1"; d.mkdir(); os.chmod(d, 0o755)
        out = self.verify(d, "dir"); self.assertTrue(out.startswith("LEFT ") and "writable" in out, out)
        os.chmod(d, 0o555)
        try:
            out = self.verify(d, "dir"); self.assertTrue(out.startswith("LEFT ") and "not owned by UID 0" in out, out)
        finally: os.chmod(d, 0o755)
    def test_negative_loadbinding_untrusted_temp_index(self):
        fake = self.bad / "manifest.json"
        if not fake.exists(): fake.write_bytes(b"{}")
        os.chmod(fake, 0o644)
        res = self.run_probe(["load", "evil.c"], index=fake)
        self.assertTrue(res.stdout.startswith("LEFT "), res.stdout + res.stderr)
if __name__ == "__main__": unittest.main()
