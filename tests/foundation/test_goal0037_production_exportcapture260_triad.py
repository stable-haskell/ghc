#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 exportcapture260: same-module ccall export binding.

Production capture only: --emit-mstg --entry main emits MSTG
S-expression text (never --jstg-out JSON), --dump-bmstg - emits
binary, and the emitted text replays via --from-mstg - --dump-bmstg -.
Regression: ffi016 shape (foreign export ccall fin + foreign import
ccall safe "fin", Ptr Int -> Ptr Int -> IO ()) kept a native
(foreign-static "ccall" "safe" "fin" t) site and lost the $fstable
wrapper binder. Positive (+): site rewritten to ghcjvm-local-ccall
with the qualified $fstable binder as leading arg, binder preserved
exactly once at top level, repeated calls and an arbitrary C alias
label bind the same way, import-only modules stay native.
Negative (-): signature mismatch, unsafe same-label import, and
non-Ptr signatures refuse fail-closed with empty stdout.
No guest code is run. Missing installed artifacts skip, never pass.
Env: the preflighted G37_INSTALLED_GHC/G37_BOOT_JAR pair selects
the installed ghc (no asset env forwarded; it discovers its
libexec assets); the build-tree ghc forwards the four GHC_JVM_*
asset vars verbatim. Sandbox/profile and JAVA_HOME vars are
never stripped. Replay is binary stdin->stdout (BMSTG bytes).
"""
from __future__ import annotations
import os, re, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _b(n): return os.environ.get(n, "").strip()
INSTALLED = bool(_b("G37_INSTALLED_GHC") and _b("G37_BOOT_JAR"))
EXE = Path(_b("G37_INSTALLED_GHC") if INSTALLED else os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
BOOT = Path(_b("G37_BOOT_JAR") if INSTALLED else (os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR") or os.environ.get("BOOT_ARCHIVE_JAR", ROOT / ".build/boot-archive/boot-archive.jar")))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
ASSETS = ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")
KEEP = ("HOME", "PATH", "TMPDIR", "LANG", "JAVA_HOME", "GHC_JVM_SANDBOX_PROFILE",
        "GHC_JVM_TEST_COMPILER_PROFILE", "GHC_JVM_TEST_RUNTIME_PROFILE")
def child_env():
    env = {k: os.environ[k] for k in KEEP if k in os.environ}
    if not INSTALLED:
        for k in ASSETS:
            if os.environ.get(k): env[k] = os.environ[k]
    if LIBDIR.is_dir(): env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
    return env
LOCAL = '(foreign-static "ghcjvm-local-ccall" "safe" "%s" t)'
NATIVE = '(foreign-static "ccall" "safe" "%s" t)'
MARKER = "same-module ccall export"
FFI016 = """module Main where
import Foreign
foreign export ccall fin :: Ptr Int -> Ptr Int -> IO ()
foreign import ccall safe "fin" finptr :: Ptr Int -> Ptr Int -> IO ()
fin a b = do { _ <- peek a; _ <- peek b; pure () }
main = finptr nullPtr nullPtr
"""
REPEATED = FFI016.replace("main = finptr nullPtr nullPtr",
    "main = do { finptr nullPtr nullPtr; finptr nullPtr nullPtr }")
ALIAS = """module Main where
import Foreign
foreign export ccall "myCb42" cb :: Ptr Int -> Ptr Int -> IO ()
foreign import ccall safe "myCb42" cbptr :: Ptr Int -> Ptr Int -> IO ()
cb a b = do { _ <- peek a; _ <- peek b; pure () }
main = cbptr nullPtr nullPtr
"""
ORDINARY = """module Main where
import Foreign
foreign import ccall safe "extonly" extf :: Ptr Int -> IO ()
main = extf nullPtr
"""
BAD_MISMATCH = FFI016.replace("IO ()\nfin", "IO Int\nfin").replace(
    "main = finptr nullPtr nullPtr", "main = do { _ <- finptr nullPtr nullPtr; pure () }")
BAD_UNSAFE = FFI016.replace('ccall safe "fin"', 'ccall unsafe "fin"')
BAD_NONPTR = """module Main where
foreign export ccall fin :: Int -> Int -> IO ()
foreign import ccall safe "fin" finptr :: Int -> Int -> IO ()
fin a b = pure ()
main = finptr 1 2
"""
class ExportCapture260TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (BOOT, "boot jar")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        tmp = tempfile.TemporaryDirectory(prefix="exportcapture260-"); cls.addClassCleanup(tmp.cleanup)
        if bool(_b("G37_INSTALLED_GHC")) != bool(_b("G37_BOOT_JAR")):
            raise unittest.SkipTest("G37_INSTALLED_GHC/G37_BOOT_JAR bind as a pair only")
        if not INSTALLED:
            for k in ASSETS:
                if not os.environ.get(k): raise unittest.SkipTest(f"missing {k} env asset")
        cls.work = Path(tmp.name).resolve(); cls.n = 0
        cls.env = child_env()
    def invoke(self, args, stream=b""):
        if isinstance(stream, str): stream = stream.encode()
        return subprocess.run([str(EXE), *args], input=bytes(stream), cwd=self.work,
                              env=self.env, capture_output=True, timeout=300)
    def emit(self, src, stage="--emit-mstg"):
        type(self).n += 1
        name = f"Foo{type(self).n}"
        (self.work / f"{name}.hs").write_text(src.replace("module Main where", f"module {name} where"), encoding="utf-8")
        return self.invoke([stage, "--entry", "main", f"{name}.hs"] if stage == "--emit-mstg"
                        else [stage, "-", "--entry", "main", f"{name}.hs"])
    def texts(self, res):
        return (res.stdout + res.stderr).decode("utf-8", "replace")
    def assert_local(self, text, label, count=1):
        self.assertEqual(text.count(LOCAL % label), count, text[:2000])
        self.assertNotIn(NATIVE % label, text)
        site = re.search(re.escape(LOCAL % label) + r"\s*\(args\s*\(var\s*\(ident\s+\"[^\"]+\"\s+\"[^\"]+\"\s+\"v\"\s+\"[^\"]*\$fstable[^\"]*\"",
                         text)
        self.assertIsNotNone(site, "leading site arg is not the qualified $fstable identity")
        tops = re.findall(r"\(binder\s*\(ident\s+\"[^\"]+\"\s+\"[^\"]+\"\s+\"v\"\s+\"[^\"]*\$fstable[^\"]*\"", text)
        self.assertEqual(len(tops), 1, "stable wrapper binder must be preserved exactly once")
    def test_regression_ffi016_and_replay(self):
        self.assertNotEqual(BAD_MISMATCH, FFI016); self.assertNotEqual(REPEATED, FFI016)
        res = self.emit(FFI016)
        self.assertEqual(res.returncode, 0, self.texts(res)[:2000])
        text = res.stdout.decode("utf-8", "replace")
        self.assertTrue(text.startswith("(mstg"), text[:200])
        self.assert_local(text, "fin")
        bmstg = self.emit(FFI016, "--dump-bmstg")
        self.assertEqual(bmstg.returncode, 0, self.texts(bmstg)[:2000])
        self.assertTrue(bmstg.stdout.startswith(b"BMSTG"))
        replay = self.invoke(["--from-mstg", "-", "--dump-bmstg", "-", "--rts-abi=production",
                           f"--boot-jar={BOOT}", "--entry", "main"], stream=res.stdout)
        self.assertEqual(replay.returncode, 0, self.texts(replay)[:2000])
        self.assertTrue(replay.stdout.startswith(b"BMSTG"))
    def test_positive_repeated_use_and_arbitrary_alias(self):
        res = self.emit(REPEATED)
        self.assertEqual(res.returncode, 0, self.texts(res)[:2000])
        self.assert_local(res.stdout.decode("utf-8", "replace"), "fin", count=2)
        res = self.emit(ALIAS)
        self.assertEqual(res.returncode, 0, self.texts(res)[:2000])
        self.assert_local(res.stdout.decode("utf-8", "replace"), "myCb42")
    def test_positive_ordinary_import_only_untouched(self):
        res = self.emit(ORDINARY)
        self.assertEqual(res.returncode, 0, self.texts(res)[:2000])
        text = res.stdout.decode("utf-8", "replace")
        self.assertIn(NATIVE % "extonly", text); self.assertNotIn("ghcjvm-local-ccall", text)
    def assert_refused(self, src):
        res = self.emit(src)
        self.assertNotEqual(res.returncode, 0, self.texts(res)[:2000])
        self.assertEqual(res.stdout, b"", "refused capture emitted MSTG")
        self.assertIn(MARKER, self.texts(res))
    def test_negative_mismatch_unsafe_nonptr_refused(self):
        self.assert_refused(BAD_MISMATCH); self.assert_refused(BAD_UNSAFE); self.assert_refused(BAD_NONPTR)
        res = self.emit(FFI016)
        self.assertEqual(res.returncode, 0, self.texts(res)[:2000])
        self.assert_local(res.stdout.decode("utf-8", "replace"), "fin")
if __name__ == "__main__":
    unittest.main()
