#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 ffi016plan256: validLocalCcallTy IO-result exactness.

Regression: actual ffi016 shape through production --emit-mstg
--entry main (foreign export ccall fin + foreign import ccall safe
"fin", Ptr Int -> Ptr Int -> IO ()). The normalised result is
IO (), not (), so eqType resTy unitTy refused every valid site;
tcSplitIOType_maybe must split IO and eqType only its payload.
Positive (+): rewritten ghcjvm-local-ccall site with the qualified
$fstable binder leading, synonym Ptr (normalised by GHC) binding
the same way, and --from-mstg - --dump-bmstg - replay to BMSTG.
Negative (-): IO Int pair (payload != ()) refused by the capture
signature check, and a pure () pair (no IO) refused fail-closed,
both with empty stdout. No guest code is run; missing installed
artifacts skip, never pass.
"""
from __future__ import annotations
import os, re, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR")
            or os.environ.get("BOOT_ARCHIVE_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
LOCAL = '(foreign-static "ghcjvm-local-ccall" "safe" "%s" t)'
NATIVE = '(foreign-static "ccall" "safe" "%s" t)'
SIGMSG = "signature is not Ptr a -> Ptr b -> IO ()"
FFI016 = """module Main where
import Foreign
foreign export ccall fin :: Ptr Int -> Ptr Int -> IO ()
foreign import ccall safe "fin" finptr :: Ptr Int -> Ptr Int -> IO ()
fin a b = do { _ <- peek a; _ <- peek b; pure () }
main = finptr nullPtr nullPtr
"""
SYNONYM = """module Main where
import Foreign
type P a = Ptr a
foreign export ccall fin :: P Int -> P Int -> IO ()
foreign import ccall safe "fin" finptr :: P Int -> P Int -> IO ()
fin a b = do { _ <- peek a; _ <- peek b; pure () }
main = finptr nullPtr nullPtr
"""
BAD_IOINT = """module Main where
import Foreign
foreign export ccall fin :: Ptr Int -> Ptr Int -> IO Int
foreign import ccall safe "fin" finptr :: Ptr Int -> Ptr Int -> IO Int
fin a b = do { _ <- peek a; _ <- peek b; pure 0 }
main = do { _ <- finptr nullPtr nullPtr; pure () }
"""
BAD_PURE = """module Main where
import Foreign
foreign export ccall fin :: Ptr Int -> Ptr Int -> ()
foreign import ccall safe "fin" finptr :: Ptr Int -> Ptr Int -> ()
fin a b = ()
main = finptr nullPtr nullPtr `seq` pure ()
"""
class Ffi016Plan256TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (BOOT, "boot jar")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        tmp = tempfile.TemporaryDirectory(prefix="ffi016plan256-"); cls.addClassCleanup(tmp.cleanup)
        cls.work = Path(tmp.name).resolve(); cls.n = 0
        cls.env = {k: os.environ[k] for k in ("HOME", "PATH", "TMPDIR", "LANG") if k in os.environ}
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
    def invoke(self, args, stream=b""):
        return subprocess.run([str(EXE), *args], input=stream, cwd=self.work,
                              env=self.env, capture_output=True, timeout=300)
    def emit(self, src):
        type(self).n += 1
        name = f"Foo{type(self).n}"
        (self.work / f"{name}.hs").write_text(src.replace("module Main where", f"module {name} where"), encoding="utf-8")
        return self.invoke(["--emit-mstg", "--entry", "main", f"{name}.hs"])
    def texts(self, res):
        return (res.stdout + res.stderr).decode("utf-8", "replace")
    def assert_local(self, text, label):
        self.assertEqual(text.count(LOCAL % label), 1, text[:2000])
        self.assertNotIn(NATIVE % label, text)
        site = re.search(re.escape(LOCAL % label) + r"\s*\(args\s*\(var\s*\(ident\s+\"[^\"]+\"\s+\"[^\"]+\"\s+\"v\"\s+\"[^\"]*\$fstable[^\"]*\"", text)
        self.assertIsNotNone(site, "leading site arg is not the qualified $fstable identity")
        tops = re.findall(r"\(binder\s*\(ident\s+\"[^\"]+\"\s+\"[^\"]+\"\s+\"v\"\s+\"[^\"]*\$fstable[^\"]*\"", text)
        self.assertEqual(len(tops), 1, "stable wrapper binder must be preserved exactly once")
    def test_regression_ffi016_and_bmstg_replay(self):
        res = self.emit(FFI016)
        self.assertEqual(res.returncode, 0, self.texts(res)[:2000])
        text = res.stdout.decode("utf-8", "replace")
        self.assertTrue(text.startswith("(mstg"), text[:200])
        self.assert_local(text, "fin")
        flags = ["--rts-abi=production", f"--boot-jar={BOOT}", "--entry", "main"]
        replay = self.invoke(["--from-mstg", "-", "--dump-bmstg", "-", *flags], stream=res.stdout)
        self.assertEqual(replay.returncode, 0, self.texts(replay)[:2000])
        self.assertTrue(replay.stdout.startswith(b"BMSTG"), replay.stdout[:40])
    def test_positive_synonym_ptr_binds_same_way(self):
        self.assertIn("type P a = Ptr a", SYNONYM)
        res = self.emit(SYNONYM)
        self.assertEqual(res.returncode, 0, self.texts(res)[:2000])
        self.assert_local(res.stdout.decode("utf-8", "replace"), "fin")
    def assert_refused(self, src, marker=None):
        res = self.emit(src)
        self.assertNotEqual(res.returncode, 0, self.texts(res)[:2000])
        self.assertEqual(res.stdout, b"", "refused capture emitted MSTG")
        if marker: self.assertIn(marker, self.texts(res))
    def test_negative_io_int_and_pure_result_refused(self):
        self.assert_refused(BAD_IOINT, marker=SIGMSG)
        self.assert_refused(BAD_PURE)
        res = self.emit(FFI016)
        self.assertEqual(res.returncode, 0, self.texts(res)[:2000])
        self.assert_local(res.stdout.decode("utf-8", "replace"), "fin")
if __name__ == "__main__":
    unittest.main()
