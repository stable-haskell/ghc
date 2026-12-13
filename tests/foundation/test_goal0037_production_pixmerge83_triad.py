#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 pixmerge83 triad: installed-prefix exact merged boot jar.

Regression: pixel's exe-ghc jar lane publishes one combined boot jar
(installed boot.jar + extra closure, via production_boot_closure) and
exports it as GHC_JVM_PRODUCTION_BOOT_JAR with
GHC_JVM_EXTRA_CLOSURE_JAR set, but validated_exe_ghc refused it as a
mixed root because it did not resolve to PREFIX/libexec/ghc-jvm/boot.jar.
Positive (+): the exact nonoverlapping byte union of the validated
prefix boot.jar and the named closure jar validates; the plain prefix
boot.jar still validates unchanged.
Negative (-): no closure env, tampered/foreign merged entries,
overlapping closure, compressed closure, and any other mixed-root
companion all refuse fail-closed.  Public API only, temp dirs only;
no builds or program runs.
"""
from __future__ import annotations
import hashlib, importlib.util, os, shutil, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))
def _load(name, filename):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / filename)
    mod = importlib.util.module_from_spec(spec); sys.modules[name] = mod
    spec.loader.exec_module(mod); return mod
argv_mod = _load("unified_testsuite_argv_pixmerge83", "unified_testsuite_argv.py")
import production_boot_closure as comp  # noqa: E402
def _bcprov_bytes():
    cands = [os.environ.get("G37_BCPROV_JAR", "")]
    cands += [str(a / ".build/deps/bcprov-jdk18on-1.83.jar")
              for a in [ROOT, *ROOT.parents[:4]]]
    for cand in cands:
        if cand and Path(cand).is_file():
            data = Path(cand).read_bytes()
            if hashlib.sha256(data).hexdigest() == argv_mod.BCPROV_PINNED_SHA256:
                return data
    raise unittest.SkipTest("no pinned bcprov 1.83 bytes available")
def _w(path, body, mode=0o644):
    path.parent.mkdir(parents=True, exist_ok=True)
    if isinstance(body, bytes): path.write_bytes(body)
    else: path.write_text(body, encoding="utf-8")
    path.chmod(mode); return path
def _jar(path, pairs, ctype=zipfile.ZIP_STORED):
    _w(path, b"")
    with zipfile.ZipFile(path, "w") as zf:
        for stem, data in pairs:
            zf.writestr(stem + ".class", data, compress_type=ctype)
            zf.writestr(stem + ".link.json", b"{}", compress_type=ctype)
    return path
NATIVE = b"\xcf\xfa\xed\xfe" + b"\0" * 64
CLASS = b"\xca\xfe\xba\xbe" + b"\0" * 32
B = "hs/ghc-internal/GHC/Internal/Base"; C = "hs/extra/Extra/Mod"
D = "hs/foreign/Foreign/Mod"
class PixMerge83Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.bcprov = _bcprov_bytes()
        cls.tmp = Path(tempfile.mkdtemp(prefix="g37-pixmerge83-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        t = cls.tmp
        cls.boot = _jar(t / "boot.jar", [(B, b"boot-class")])
        cls.closure = _jar(t / "closure.jar", [(C, b"closure-class")])
        cls.merged = t / "production-boot-closure.jar"
        comp.combine_boot_closure(cls.boot, cls.closure, cls.merged)
        cls.prefix, cls.exe, cls.proot = cls._prefix("main", cls.boot.read_bytes())
    @classmethod
    def _prefix(cls, name, boot_bytes):
        base = cls.tmp / name; prefix = base / "prefix"; root = prefix / "libexec/ghc-jvm"
        libdir = base / "pinned-libdir"
        _w(libdir / "settings", "[]\n"); _w(libdir / "package.conf.d/ghc.conf", "name: ghc\n")
        _w(prefix / "bin/ghc", NATIVE, 0o755); (root / "deps").mkdir(parents=True)
        os.symlink(str(libdir), str(root / "lib")); _w(root / "boot.jar", boot_bytes)
        _w(root / "rts-classes/ghcjvm/rts/JarMain.class", CLASS)
        _w(root / "deps/bcprov-jdk18on-1.83.jar", cls.bcprov)
        native = b"native-asset-bytes"
        _w(root / "nativedir/native/darwin64/libposixsignal.dylib", native)
        _w(root / "nativedir/native.json",
           '{"schema":1,"assets":[{"path":"native/darwin64/libposixsignal.dylib",'
           f'"role":"signal","sha256":"{hashlib.sha256(native).hexdigest()}"}}]}}\n')
        _w(root / "licenses/ghcjvm/LICENSE", "Apache-2.0\n")
        return prefix, prefix / "bin/ghc", root
    def env(self, **extra):
        e = {"GHC_JVM_PRODUCTION_BOOT_JAR": str(self.merged),
             "GHC_JVM_EXTRA_CLOSURE_JAR": str(self.closure)}
        e.update(extra); return e
    def validate(self, env):
        return argv_mod.validated_exe_ghc(self.exe.resolve(), "installed", env)
    def test_positive_exact_merged_boot_validates(self):
        kind, assets = self.validate(self.env())
        self.assertEqual(kind, "installed")
        self.assertEqual(assets["GHC_JVM_PRODUCTION_BOOT_JAR"], self.proot / "boot.jar")
    def test_positive_plain_prefix_boot_unchanged(self):
        kind, _ = self.validate({"GHC_JVM_PRODUCTION_BOOT_JAR": str(self.proot / "boot.jar")})
        self.assertEqual(kind, "installed")
    def test_regression_merged_boot_without_closure_env_refused(self):
        with self.assertRaises(ValueError):
            self.validate({"GHC_JVM_PRODUCTION_BOOT_JAR": str(self.merged)})
    def test_negative_tampered_and_foreign_merged_refused(self):
        tampered = _jar(self.tmp / "tampered.jar", [(B, b"boot-class"), (C, b"evil-class")])
        foreign = _jar(self.tmp / "foreign.jar", [(B, b"boot-class"), (C, b"closure-class"), (D, b"foreign")])
        closure_only = _jar(self.tmp / "only.jar", [(C, b"closure-class")])
        for bad in (tampered, foreign, closure_only):
            with self.subTest(bad=bad.name):
                with self.assertRaises(ValueError):
                    self.validate(self.env(GHC_JVM_PRODUCTION_BOOT_JAR=str(bad)))
    def test_negative_overlap_compressed_and_mixed_companion_refused(self):
        overlap = _jar(self.tmp / "overlap.jar", [(B, b"boot-class")])
        compressed = _jar(self.tmp / "compressed.jar", [(C, b"closure-class")], zipfile.ZIP_DEFLATED)
        with self.assertRaises(ValueError):
            self.validate(self.env(GHC_JVM_EXTRA_CLOSURE_JAR=str(overlap)))
        with self.assertRaises(ValueError):
            self.validate(self.env(GHC_JVM_EXTRA_CLOSURE_JAR=str(compressed)))
        with self.assertRaises(ValueError):
            self.validate(self.env(GHC_JVM_RTS_CLASSES=str(self.tmp)))
        with self.assertRaises(ValueError):
            self.validate(self.env(GHC_JVM_EXTRA_CLOSURE_JAR=str(self.proot / "boot.jar")))
if __name__ == "__main__":
    unittest.main()
