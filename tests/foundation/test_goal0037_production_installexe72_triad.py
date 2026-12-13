#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 installexe72 triad: ``mk/goal0037-install.mk install-unified``.

Regression (-): an absent explicitly named ``EXE_GHC`` (and mismatched
libdirs, a relative ``PREFIX``, a partial asset set, a pre-existing
owned ``bin/ghc``, an ``EXE_GHC`` value containing ``$(...)``, and a
``make -n`` dry-run) must fail closed or run nothing, create nothing,
and retain every original byte beside the collision.

Positive (+): supplied exe/libdir/boot jar/assets install exactly
``PREFIX/bin/ghc`` (byte-identical executable, never symlink/wrapper)
plus ``PREFIX/libexec/ghc-jvm/{lib,boot.jar,rts-classes/,deps/
bcprov-jdk18on-1.83.jar,nativedir/,licenses/}`` -- with spaces in
``PREFIX``, and into an existing prefix without disturbing unrelated
files -- and the installed compiler answers ``--numeric-version``
and ``--self-check``. No Java compiler jar/bootstrap frontend appears.

Behavioural: drives the real make target on temp prefixes only.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
# Real pinned bcprov bytes (installer now refuses any other digest):
# env override, else the repo-relative pinned deps location.
BCPROV_PINNED = Path(os.environ.get(
    "G37_BCPROV_JAR", ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"))
MK = ROOT / "mk/goal0037-install.mk"
ENV_KEYS = ("EXE_GHC", "GHC_JVM_EXE_GHC", "GHC_LIBDIR", "GHC_JVM_GHC_LIBDIR",
            "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_RTS_CLASSES",
            "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR",
            "GHC_JVM_LICENSES_DIR", "BUILD_ROOT")
def _w(p: Path, body, mode=0o644):
    p.parent.mkdir(parents=True, exist_ok=True)
    if isinstance(body, bytes): p.write_bytes(body)
    else: p.write_text(body, encoding="utf-8")
    p.chmod(mode); return p

class InstallExe72Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="goal0037-install72-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        t = cls.tmp
        cls.libdir = t / "pinned libdir"
        _w(cls.libdir / "settings", "[]\n"); _w(cls.libdir / "package.conf.d/base.conf", "name: base\n")
        cls.exe = _w(t / "built/ghc",
            "#!/bin/sh\ncase \"$1\" in"
            " --numeric-version) echo '9.14.1';;"
            f" --print-libdir) echo '{cls.libdir}';;"
            " --self-check) echo 'ghcd self-check: PASS';;"
            " *) echo \"unsupported: $1\" >&2; exit 99;; esac\n", 0o755)
        cls.boot = _w(t / "assets/boot.jar", b"production-boot-bytes\n")
        cls.rts = t / "assets/rts-classes"
        _w(cls.rts / "ghcjvm/rts/JarMain.class", b"\xca\xfe\xba\xbefixture")
        cls.bcprov = _w(t / "assets/deps/bcprov-jdk18on-1.83.jar",
                        BCPROV_PINNED.read_bytes())
        cls.native = t / "assets/nativedir"
        _w(cls.native / "native.json", '{"schema":1,"assets":[]}\n')
        _w(cls.native / "native/darwin64/libposixsignal.dylib", b"native-bytes")
        cls.licenses = t / "assets/licenses"
        _w(cls.licenses / "ghcjvm/LICENSE", "Apache-2.0\n")
        cls.env = {k: v for k, v in os.environ.items() if k not in ENV_KEYS}
        cls.env.update(EXE_GHC=str(cls.exe), GHC_LIBDIR=str(cls.libdir),
                       GHC_JVM_GHC_LIBDIR=str(cls.libdir),
                       GHC_JVM_PRODUCTION_BOOT_JAR=str(cls.boot),
                       GHC_JVM_RTS_CLASSES=str(cls.rts),
                       GHC_JVM_BCPROV_JAR=str(cls.bcprov),
                       GHC_JVM_NATIVE_DIR=str(cls.native),
                       GHC_JVM_LICENSES_DIR=str(cls.licenses))
    def run_install(self, prefix, envmods=None):
        env = dict(self.env); env.update(envmods or {})
        return subprocess.run(["make", "-f", str(MK), "install-unified",
                               f"PREFIX={prefix}"],
                              cwd=str(ROOT), env=env, capture_output=True,
                              text=True, timeout=120)
    def fresh_prefix(self, name):
        parent = self.tmp / "pre fix"; parent.mkdir(parents=True, exist_ok=True)
        return parent / name
    def test_positive_install_layout_and_smoke(self):
        prefix = self.fresh_prefix("inst all")
        res = self.run_install(prefix)
        self.assertEqual(res.returncode, 0, res.stderr)
        ghc = prefix / "bin/ghc"
        self.assertTrue(ghc.is_file() and not ghc.is_symlink())
        self.assertEqual(ghc.read_bytes(), self.exe.read_bytes())
        self.assertTrue(os.access(ghc, os.X_OK))
        libexec = prefix / "libexec/ghc-jvm"
        self.assertEqual((libexec / "lib/settings").read_text(encoding="utf-8"), "[]\n")
        self.assertEqual((libexec / "boot.jar").read_bytes(), self.boot.read_bytes())
        self.assertEqual((libexec / "rts-classes/ghcjvm/rts/JarMain.class").read_bytes(),
                         (self.rts / "ghcjvm/rts/JarMain.class").read_bytes())
        self.assertEqual((libexec / "deps/bcprov-jdk18on-1.83.jar").read_bytes(),
                         self.bcprov.read_bytes())
        self.assertTrue((libexec / "nativedir/native.json").is_file())
        self.assertEqual((libexec / "licenses/ghcjvm/LICENSE").read_text(encoding="utf-8"),
                         "Apache-2.0\n")
        installed = {str(p.relative_to(prefix)) for p in prefix.rglob("*")}
        self.assertFalse(any("compiler" in n or "frontend" in n for n in installed), installed)
        ver = subprocess.run([str(ghc), "--numeric-version"], capture_output=True,
                             text=True, timeout=60)
        self.assertEqual((ver.returncode, ver.stdout), (0, "9.14.1\n"), ver.stderr)
        chk = subprocess.run([str(ghc), "--self-check"], capture_output=True,
                             text=True, timeout=60)
        self.assertEqual(chk.returncode, 0, chk.stderr)
        self.assertIn("PASS", chk.stdout)
    def test_negative_absent_explicit_exe_creates_nothing(self):
        prefix = self.fresh_prefix("absent exe")
        res = self.run_install(prefix, {"EXE_GHC": str(self.tmp / "no such ghc")})
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("EXE_GHC", res.stderr)
        self.assertFalse(prefix.exists())
    def test_negative_collision_retains_originals(self):
        prefix = self.fresh_prefix("collision")
        _w(prefix / "bin/ghc", b"SENTINEL-EXE\n", 0o755)
        _w(prefix / "keep.txt", b"SENTINEL-KEEP\n")
        res = self.run_install(prefix)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("collision", res.stderr)
        self.assertEqual((prefix / "bin/ghc").read_bytes(), b"SENTINEL-EXE\n")
        self.assertEqual((prefix / "keep.txt").read_bytes(), b"SENTINEL-KEEP\n")
        self.assertFalse((prefix / "libexec").exists())
    def test_negative_bad_inputs_fail_closed(self):
        other = self.tmp / "other libdir"
        _w(other / "settings", "[]\n"); _w(other / "package.conf.d/base.conf", "name: base\n")
        prefix = self.fresh_prefix("mismatch")
        res = self.run_install(prefix, {"GHC_LIBDIR": str(other)})
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("disagree", res.stderr)
        self.assertFalse(prefix.exists())
        rel = self.run_install("relative/prefix")
        self.assertNotEqual(rel.returncode, 0)
        self.assertIn("not an absolute path", rel.stderr)
        self.assertFalse((ROOT / "relative").exists())
        res = self.run_install(self.fresh_prefix("partial"), {"GHC_JVM_BCPROV_JAR": ""})
        self.assertNotEqual(res.returncode, 0); self.assertIn("partial production asset set", res.stderr)
    def test_positive_existing_prefix_preserves_unrelated(self):
        prefix = self.fresh_prefix("existing")
        _w(prefix / "keep.txt", b"KEEP\n"); _w(prefix / "other/data.txt", b"DATA\n")
        res = self.run_install(prefix); self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual((prefix / "keep.txt").read_bytes(), b"KEEP\n")
        self.assertEqual((prefix / "other/data.txt").read_bytes(), b"DATA\n")
        self.assertTrue((prefix / "bin/ghc").is_file() and (prefix / "libexec/ghc-jvm/boot.jar").is_file())
    def test_negative_dry_run_and_value_not_expanded(self):
        prefix = self.fresh_prefix("dry run")
        res = subprocess.run(["make", "-n", "-f", str(MK), "install-unified", f"PREFIX={prefix}"], cwd=str(ROOT), env=self.env, capture_output=True, text=True, timeout=60)
        self.assertEqual(res.returncode, 0, res.stderr); self.assertIn("install_unified.sh", res.stdout); self.assertFalse(prefix.exists())
        res = self.run_install(self.fresh_prefix("injected"), {"EXE_GHC": str(self.tmp / "x$(touch pwned)ghc")})
        self.assertNotEqual(res.returncode, 0); self.assertFalse((ROOT / "pwned").exists())

if __name__ == "__main__":
    unittest.main()
