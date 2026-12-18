#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: checked-C compiler door under -working-dir.

Regression: t25150 stages a.c under t25150/dir via -working-dir, the
testsuite wrapper (test_pixel_t25150_checked_c_workdir_triad) binds
it scoped to that directory, but the installed compiler refused
.c+-working-dir outright ('checked C: explicit .c refuses
-working-dir') while its loader only read the invocation cwd --
authenticating under the wd would have hashed the wrong file.
Positive (+): the Haskell loader (loadBindingInWorkingDir) and the
installed --make production door authenticate the same plain
basename and every declared source only under the one confined,
explicitly named relative working-dir, with the fresh pinned index,
exact signatures, and all source hashes; the no-working-dir lane is
exactly the old loadBinding behaviour and the wrapper validation is
unmocked against the real pinned manifest.  Negative (-): cwd-root
fallback, tampered/oversize-class/FIFO sources, escaping symlinks
(working-dir component and staged source), missing/file working
dirs, and traversal/absolute/blank working-dir words all refuse
deterministically; refused installed compiles write no jar.
"""
from __future__ import annotations
import glob, hashlib, json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)
INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
A_C = b'// dir/Aux.c\n#include <stdio.h>\nvoid hello() {\n   printf("hi");\n}\n'
T_C = b'#include <stdio.h>\n#include "T7040_c.h"\n\nint x = 0;\n\nvoid printx() {\n  printf("x: %d\\n", x);\n  x = 1;\n  printf("x: %d\\n", x);\n}\n\n'
T_H = b'void printx();\n\n'
MAIN_HS = ('{-# LANGUAGE ForeignFunctionInterface #-}\n'
           'module Main where\n'
           'foreign import ccall "hello"\n'
           '  hello :: IO ()\n'
           'main :: IO ()\n'
           'main = hello\n')
PROBE_HS = r"""
module Main (main) where
import GHC.Driver.CheckedCompanion (loadBinding, loadBindingInWorkingDir)
import System.Environment (getArgs)
main :: IO ()
main = do
  args <- getArgs
  case args of
    [p] -> showIt (loadBinding p)
    ["nowd", p] -> showIt (loadBindingInWorkingDir Nothing p)
    ["wd", w, p] -> showIt (loadBindingInWorkingDir (Just w) p)
    _ -> putStrLn "LEFT usage"
showIt :: IO (Either String String) -> IO ()
showIt act = act >>= \r -> case r of
  Right v -> putStrLn ("RIGHT " ++ v)
  Left e -> putStrLn ("LEFT " ++ e)
"""
def sha(b): return hashlib.sha256(b).hexdigest()
def find_index():
    env = os.environ.get(INDEX_ENV, "")
    if env and Path(env).is_file(): return Path(env)
    hits = sorted(glob.glob("/nix/store/*-ghc-jvm-pixel-c-companions/manifest.json"))
    return Path(hits[-1]) if hits else None
def row_for(manifest, name):
    for lib in manifest["libraries"]:
        if name in lib["sources"]: return lib
    return None
def binding_of(row):
    (sym, sig), = row["symbols"].items()
    return f"{row['sha256']}:{sym}:{sig}"
class WrapperRealIndexTest(unittest.TestCase):
    """Unmocked wrapper lane against the real pinned manifest."""
    @classmethod
    def setUpClass(cls):
        cls.index = find_index()
        if cls.index is None:
            raise unittest.SkipTest("trusted C index not provisioned in /nix/store")
        cls.manifest = json.loads(cls.index.read_text(encoding="utf-8"))
        cls.row_a = row_for(cls.manifest, "a.c")
        if cls.row_a is None or cls.row_a["sources"].get("a.c") != sha(A_C):
            raise unittest.SkipTest("pinned a.c row absent or bytes drifted")
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="t25150-door-wrap-")
        self.addCleanup(tmp.cleanup); self.td = Path(tmp.name).resolve()
        prev = os.getcwd(); os.chdir(self.td); self.addCleanup(os.chdir, prev)
        (self.td / "t25150" / "dir").mkdir(parents=True)
        (self.td / "t25150/dir/Main.hs").write_text(MAIN_HS, encoding="utf-8")
    def test_regression_wrapper_binds_scoped_unmocked(self):
        (self.td / "t25150/dir/a.c").write_bytes(A_C)
        out = {}
        got = adapter.compile_arguments(
            ["--make", "-o", "Prog", "Main.hs",
             "-working-dir", "t25150/dir", "a.c"],
            checked_c_environ={INDEX_ENV: str(self.index)}, checked_c_out=out)
        self.assertEqual(got, ["-O0", "-o", "Prog", "Main.hs",
                               "-working-dir", "t25150/dir"])
        self.assertEqual(out, {"c_source": "a.c", "index": str(self.index)})
        self.assertEqual(cc.binding_for("a.c", {INDEX_ENV: str(self.index)},
                                        staging_dir="t25150/dir"),
                         binding_of(self.row_a))
    def test_negative_wrapper_tampered_and_cwd_only_refuse(self):
        env = {INDEX_ENV: str(self.index)}
        out = {}
        (self.td / "t25150/dir/a.c").write_bytes(A_C.replace(b"hello", b"hellx"))
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["--make", "-o", "Prog", "Main.hs",
                 "-working-dir", "t25150/dir", "a.c"],
                checked_c_environ=env, checked_c_out=out)
        self.assertEqual(out, {})
        (self.td / "t25150/dir/a.c").unlink()
        (self.td / "a.c").write_bytes(A_C)
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["--make", "-o", "Prog", "Main.hs",
                 "-working-dir", "t25150/dir", "a.c"],
                checked_c_environ=env, checked_c_out=out)
        self.assertEqual(out, {})
class LoaderProbeTest(unittest.TestCase):
    """Behavioural probe over the real Haskell loader + pinned index."""
    @classmethod
    def setUpClass(cls):
        ghc = (os.environ.get("GHC_JVM_STANDALONE_GHC")
               or os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc"))
        if not ghc: raise unittest.SkipTest("no host ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.index = find_index()
        if cls.index is None:
            raise unittest.SkipTest("trusted C index not provisioned in /nix/store")
        cls.manifest = json.loads(cls.index.read_text(encoding="utf-8"))
        cls.row_a = row_for(cls.manifest, "a.c")
        cls.row_t = row_for(cls.manifest, "T7040_c.c")
        if cls.row_a is None or cls.row_a["sources"].get("a.c") != sha(A_C):
            raise unittest.SkipTest("pinned a.c row absent or bytes drifted")
        if cls.row_t is not None and not (
                cls.row_t["sources"].get("T7040_c.c") == sha(T_C)
                and cls.row_t["sources"].get("T7040_c.h") == sha(T_H)):
            cls.row_t = None
        cls.tmp = tempfile.TemporaryDirectory(prefix="t25150-door-probe-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name).resolve()
        (cls.work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror",
               "-Wcompat", "-Wincomplete-uni-patterns",
               "-Wincomplete-record-updates", "-Wmissing-export-lists",
               "-Wno-name-shadowing", "-cpp",
               f"-i{ROOT}/native-hs/ghcd", f"-i{ROOT}/native-hs/driver",
               f"-i{ROOT}/native-hs/mstg", "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=cls.work, timeout=600, capture_output=True)
        if res.returncode != 0:
            raise AssertionError(
                f"standalone probe build refused:\n{res.stderr.decode('utf-8', 'replace')}")
        cls.probe = cls.work / "probe"
    def land(self, name):
        d = self.work / name; d.mkdir(parents=True, exist_ok=True)
        return d
    def stage_wd(self, land, body=A_C):
        wd = land / "t25150" / "dir"; wd.mkdir(parents=True, exist_ok=True)
        (wd / "a.c").write_bytes(body)
        return wd
    def run_probe(self, land, *args):
        env = {k: v for k, v in os.environ.items()
               if k != "GHC_JVM_CHECKED_C_BINDING"}
        env[INDEX_ENV] = str(self.index)
        res = subprocess.run([str(self.probe), *[str(a) for a in args]],
                             cwd=land, timeout=60, capture_output=True, env=env)
        self.assertEqual(res.returncode, 0,
                         f"probe must fail closed, not crash: {res.stderr.decode('utf-8', 'replace')}")
        out = res.stdout.decode("utf-8", "replace").strip()
        self.assertTrue(out.startswith(("LEFT ", "RIGHT ")), out)
        return out
    def assert_right(self, out, row):
        self.assertEqual(out, "RIGHT " + binding_of(row))
    def assert_left(self, out):
        self.assertTrue(out.startswith("LEFT "), out)
    def test_regression_wd_scoped_binds_cwd_only_refuses(self):
        land = self.land("reg"); self.stage_wd(land)
        self.assert_right(self.run_probe(land, "wd", "t25150/dir", "a.c"), self.row_a)
        self.assert_left(self.run_probe(land, "wd", "t25150/dir", "T7040_c.c"))
        land2 = self.land("reg2"); (land2 / "a.c").write_bytes(A_C)
        (land2 / "t25150/dir").mkdir(parents=True)
        self.assert_left(self.run_probe(land2, "wd", "t25150/dir", "a.c"))
    def test_positive_no_working_dir_lane_unchanged(self):
        land = self.land("pos-root"); (land / "a.c").write_bytes(A_C)
        self.assert_right(self.run_probe(land, "a.c"), self.row_a)
        self.assert_right(self.run_probe(land, "nowd", "a.c"), self.row_a)
        land2 = self.land("pos-link"); real = land2 / "real-a.c"
        real.write_bytes(A_C); (land2 / "a.c").symlink_to(real)
        self.assert_right(self.run_probe(land2, "a.c"), self.row_a)
    def test_positive_symlink_inside_wd_and_header_pair_under_wd(self):
        land = self.land("pos-sym"); wd = self.stage_wd(land)
        (wd / "a.c").unlink(); (wd / "real-a.c").write_bytes(A_C)
        (wd / "a.c").symlink_to(wd / "real-a.c")
        self.assert_right(self.run_probe(land, "wd", "t25150/dir", "a.c"), self.row_a)
        if self.row_t is not None:
            land2 = self.land("pos-hdr"); wd2 = land2 / "sub"; wd2.mkdir()
            (wd2 / "T7040_c.c").write_bytes(T_C); (wd2 / "T7040_c.h").write_bytes(T_H)
            self.assert_right(self.run_probe(land2, "wd", "sub", "T7040_c.c"), self.row_t)
    def test_negative_bad_wd_words_and_shapes_refuse(self):
        land = self.land("neg-words"); self.stage_wd(land)
        for bad in ("../x", "/abs", "", "-lead", "a//b", "a/./b", "a/../b",
                    ".", "..", "a b", "a\tb", "nosuchdir"):
            with self.subTest(wd=bad):
                self.assert_left(self.run_probe(land, "wd", bad, "a.c"))
        (land / "afile").write_bytes(b"x")
        self.assert_left(self.run_probe(land, "wd", "afile", "a.c"))
        self.assert_left(self.run_probe(land, "wd", "t25150/dir", "t25150/dir/a.c"))
        self.assert_left(self.run_probe(land, "wd", "t25150/dir", "../a.c"))
    def test_negative_symlink_escapes_refuse(self):
        land = self.land("neg-sym"); wd = self.stage_wd(land)
        outside = self.land("outside"); (outside / "a.c").write_bytes(A_C)
        (wd / "a.c").unlink(); (wd / "a.c").symlink_to(outside / "a.c")
        self.assert_left(self.run_probe(land, "wd", "t25150/dir", "a.c"))
        (wd / "a.c").unlink(); (land / "root-a.c").write_bytes(A_C)
        (wd / "a.c").symlink_to(land / "root-a.c")
        self.assert_left(self.run_probe(land, "wd", "t25150/dir", "a.c"))
        out_dir = self.land("out-tree"); (out_dir / "dir").mkdir(exist_ok=True)
        (out_dir / "dir" / "a.c").write_bytes(A_C)
        (land / "linkdir").symlink_to(out_dir)
        self.assert_left(self.run_probe(land, "wd", "linkdir/dir", "a.c"))
    def test_negative_tampered_fifo_and_header_refuse(self):
        land = self.land("neg-tamp"); self.stage_wd(land, A_C.replace(b"hello", b"hellx"))
        self.assert_left(self.run_probe(land, "wd", "t25150/dir", "a.c"))
        land2 = self.land("neg-fifo"); wd2 = land2 / "sub"; wd2.mkdir()
        os.mkfifo(wd2 / "a.c")
        self.assert_left(self.run_probe(land2, "wd", "sub", "a.c"))
        if self.row_t is not None:
            land3 = self.land("neg-hdr"); wd3 = land3 / "sub"; wd3.mkdir()
            (wd3 / "T7040_c.c").write_bytes(T_C)
            (wd3 / "T7040_c.h").write_bytes(T_H.replace(b"printx", b"printy"))
            self.assert_left(self.run_probe(land3, "wd", "sub", "T7040_c.c"))
            (wd3 / "T7040_c.h").write_bytes(T_H)
            (wd3 / "T7040_c.h").unlink()
            (land3 / "root.h").write_bytes(T_H)
            (wd3 / "T7040_c.h").symlink_to(land3 / "root.h")
            self.assert_left(self.run_probe(land3, "wd", "sub", "T7040_c.c"))
class InstalledDoorTest(InstalledCompilerFixture):
    """Installed unified compiler: -working-dir checked-C door."""
    @classmethod
    def setUpClass(cls):
        cls.index = find_index()
        if cls.index is None:
            raise unittest.SkipTest("trusted C index not provisioned in /nix/store")
        cls.manifest = json.loads(cls.index.read_text(encoding="utf-8"))
        cls.row_a = row_for(cls.manifest, "a.c")
        if cls.row_a is None or cls.row_a["sources"].get("a.c") != sha(A_C):
            raise unittest.SkipTest("pinned a.c row absent or bytes drifted")
        super().setUpClass()
        cls.child = {**cls.child, INDEX_ENV: str(cls.index)}
        (sym, sig) = next(iter(cls.row_a["symbols"].items()))
        cls.symbol, cls.signature = sym, sig
    def _stage(self, name, body=A_C, at_wd=True):
        land = self.workdir(name)
        wd = land / "t25150" / "dir"; wd.mkdir(parents=True, exist_ok=True)
        (wd / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        if at_wd: (wd / "a.c").write_bytes(body)
        else: (land / "a.c").write_bytes(body)
        return land
    def _compile(self, land, tokens, index=True):
        if self.hits.exists(): self.hits.unlink()
        env = dict(self.child); env.pop(INDEX_ENV, None)
        if index: env[INDEX_ENV] = str(self.index)
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "out.jar", *tokens]
        res = subprocess.run(argv, cwd=land, env=env, timeout=600,
                             capture_output=True)
        self.assertFalse(self.hits.exists(),
                         f"poisoned tool: {self.hits.read_text() if self.hits.exists() else ''}")
        return res
    def _refused(self, land, res):
        self.assertNotEqual(res.returncode, 0,
                            (res.stdout + res.stderr)[-2000:])
        self.assertEqual(list(land.rglob("*.jar")), [],
                         "refused compile left a jar")
    def test_regression_installed_wd_pair_binds_and_runs(self):
        land = self._stage("inst-reg")
        res = self._compile(land, ["Main.hs", "a.c",
                                   "-working-dir", "t25150/dir"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        jar = land / "out.jar"
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0)
        import zipfile
        with zipfile.ZipFile(jar) as z:
            main_bytes = b"".join(
                z.read(n) for n in z.namelist()
                if n.startswith("hs/main/Main") and n.endswith(".class"))
        self.assertIn(b"invokeCheckedC", main_bytes)
        run = self.run_jar(jar)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, b"hi", b""), run.stderr[-1000:])
    def test_positive_installed_wd_equals_spelling_binds(self):
        land = self._stage("inst-eq")
        res = self._compile(land, ["Main.hs", "a.c", "-working-dir=t25150/dir"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        run = self.run_jar(land / "out.jar")
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, b"hi", b""), run.stderr[-1000:])
    def test_negative_installed_refusals_write_no_jar(self):
        land = self._stage("inst-cwdonly", at_wd=False)
        self._refused(land, self._compile(
            land, ["Main.hs", "a.c", "-working-dir", "t25150/dir"]))
        land2 = self._stage("inst-tamp", A_C.replace(b"hello", b"hellx"))
        self._refused(land2, self._compile(
            land2, ["Main.hs", "a.c", "-working-dir", "t25150/dir"]))
        land3 = self._stage("inst-noidx")
        self._refused(land3, self._compile(
            land3, ["Main.hs", "a.c", "-working-dir", "t25150/dir"], index=False))
        land4 = self._stage("inst-trav")
        self._refused(land4, self._compile(
            land4, ["Main.hs", "a.c", "-working-dir", "../outside"]))
        land5 = self.workdir("inst-escape")
        outside = self.cwd / "escape-outside" / "dir"
        outside.mkdir(parents=True, exist_ok=True)
        (outside / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        (outside / "a.c").write_bytes(A_C)
        (land5 / "escape").symlink_to(self.cwd / "escape-outside")
        self._refused(land5, self._compile(
            land5, ["Main.hs", "a.c", "-working-dir", "escape/dir"]))
if __name__ == "__main__":
    unittest.main()
