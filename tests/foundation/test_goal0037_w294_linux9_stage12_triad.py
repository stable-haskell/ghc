#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (w294-g02): Linux-9 stage12 auto-resolves GHC_PKG_914 + OpenSSL.

Pre-slice defect: on x86_64-linux-9 the caller had to hand-wrap the env
(derive ghc from GHC_PKG_914, guess an OpenSSL -L dir for -lcrypto) or
the build failed obscurely. Now the makefile and driver resolve both,
fail closed on bad explicit overrides, and pass --extra-lib-dirs.

Triad: regression = auto-resolution surface exists (it did not before);
positive (+) = tmp-store/toolchain resolution, make check-tools/dry-run
flags, cached_javac Java oracle; negative (-) = bogus overrides fail closed.
"""

from __future__ import annotations

import importlib.util, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402

MK = ROOT / "mk/goal0037-stage12.mk"
DRIVER = ROOT / "scripts/run_goal0037_linux9_stage12.py"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
spec = importlib.util.spec_from_file_location("linux9_stage12_w294", DRIVER)
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)
JAVA = ("public class Probe294 { static boolean good(String p) { return p.endsWith(\"/libcrypto.so\"); }"
        " public static void main(String[] a) { System.out.println(good(a[0])); } }\n")


def fake_bin(d: Path) -> Path:
    d.mkdir(parents=True, exist_ok=True)
    for n in ("ghc", "ghc-9.14", "ghc-pkg-9.14", "cabal"):
        p = d / n; p.write_text("#!/bin/sh\nexit 0\n"); p.chmod(0o755)
    return d


def find_jdk() -> Path:
    roots = ([Path(os.environ["JAVA_HOME"])] if os.environ.get("JAVA_HOME") else [])
    roots += [p.parent.parent for p in sorted(Path("/nix/store").glob("*temurin*/bin/javac")) + sorted(Path("/Library/Java/JavaVirtualMachines").glob("*/Contents/Home/bin/javac"))]
    for root in roots:
        javac = root / "bin" / "javac"
        if javac.is_file() and subprocess.run([str(javac), "-version"], capture_output=True).returncode == 0:
            return root / "bin"
    return Path(resolve_javac()).parent


def run_make(args: list[str], extra: dict) -> subprocess.CompletedProcess:
    env = {**os.environ, **extra}
    return subprocess.run([shutil.which("make") or "make", "-f", "mk/goal0037-stage12.mk", *args],
                          cwd=ROOT, env=env, capture_output=True, text=True, timeout=120)


class TestW294Regression(unittest.TestCase):
    def test_regression_auto_resolve_surface_everywhere(self) -> None:
        mk, drv, cab = (p.read_text(encoding="utf-8") for p in (MK, DRIVER, CABAL))
        for needle in ("GHC_PKG_914", "OPENSSL_LIB_DIR", "libcrypto.so", "--extra-lib-dirs"):
            self.assertIn(needle, mk)
        self.assertEqual(cab.count("extra-libraries: crypto"), 2)  # exe:ghcd + exe:ghc
        self.assertNotIn("extra-lib-dirs:", cab)  # no hardcoded lib dir field in cabal
        shell = mod.build_remote_shell(mod.REMOTE_DIR_DEFAULT)
        mod.assert_text_clean(shell, "remote build shell")
        for needle in ("GHC_PKG_914", "OPENSSL_LIB_DIR", "libcrypto.so", "ghc-pkg-9.14"):
            self.assertIn(needle, shell)


class TestW294Positive(unittest.TestCase):
    def test_plus_python_resolution_tmp_store_and_toolchain(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root, home = Path(tmp) / "store", Path(tmp) / "home"
            for rel in ("aaa-openssl-3.9/lib", "bbb-openssl-3.9-dev/lib"):
                d = root / rel; d.mkdir(parents=True); (d / "libcrypto.so").touch()
            self.assertEqual(mod.find_openssl_lib_dir({}, store_root=str(root)),
                             str(root / "bbb-openssl-3.9-dev/lib"))  # dev (-lcrypto-ready) first
            (home / ".ghcup/bin").mkdir(parents=True)
            pkg = home / ".ghcup/bin/ghc-pkg-9.14"; pkg.touch()
            self.assertEqual(mod.find_ghc_pkg_914({}, store_root=str(root),
                                                  home=str(home), which=lambda n: None), str(pkg))
            self.assertEqual(mod.find_ghc_pkg_914({"GHC_PKG_914": str(pkg)}, home=str(home),
                                                  which=lambda n: None), str(pkg))
            ghc = home / ".ghcup/bin/ghc-9.14"; ghc.touch()
            self.assertEqual(mod.derive_ghc_from_pkg(str(pkg)), str(ghc))
            self.assertEqual(mod.find_openssl_lib_dir({}, store_root=str(Path(tmp) / "nope")), "")

    def test_plus_make_check_tools_and_dry_run_flags(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp); b = fake_bin(t / "bin"); lib = t / "lib"; lib.mkdir()
            (lib / "libcrypto.so").touch()
            env = {"GHC_PKG_914": str(b / "ghc-pkg-9.14"), "OPENSSL_LIB_DIR": str(lib),
                   "UNAME_S": "Linux", "PATH": f"{b}:/usr/bin:/bin"}
            r = run_make(["check-tools"], env)
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertIn(str(b / "ghc-pkg-9.14"), r.stdout)
            self.assertIn(str(lib), r.stdout)
            r = run_make(["-n", "stage1"], env)
            self.assertIn(f"--with-hc-pkg={b}/ghc-pkg-9.14", r.stdout)  # via GHC_PKG_914
            self.assertIn(f"--extra-lib-dirs={lib}", r.stdout)  # OpenSSL -L for -lcrypto

    def test_plus_java_oracle_agrees_on_libcrypto_rule(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Probe294.java"; src.write_text(JAVA, encoding="utf-8")
            jdk = find_jdk(); cp = cached_javac([src], javac_bin=str(jdk / "javac")); java = str(jdk / "java")
            good = subprocess.run([java, "-cp", str(cp), "Probe294", "/nix/store/x-openssl/lib/libcrypto.so"],
                                  capture_output=True, text=True, timeout=60)
            bad = subprocess.run([java, "-cp", str(cp), "Probe294", "/nix/store/x/libcrypto.so.3"],
                                 capture_output=True, text=True, timeout=60)
            self.assertEqual((good.stdout.strip(), bad.stdout.strip()), ("true", "false"))


class TestW294Negative(unittest.TestCase):
    def test_minus_python_bad_overrides_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            empty = Path(tmp) / "lib"; empty.mkdir()
            for bad in ("relative/lib", str(empty), "/nonexistent-294/lib"):
                with self.assertRaises(mod.OffloadError, msg=bad):
                    mod.find_openssl_lib_dir({"OPENSSL_LIB_DIR": bad}, store_root=tmp)
            with self.assertRaises(mod.OffloadError):
                mod.find_ghc_pkg_914({"GHC_PKG_914": "/nonexistent-294/ghc-pkg-9.14"},
                                     home=tmp, which=lambda n: None)

    def test_minus_make_check_tools_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp); b = fake_bin(t / "bin"); lib = t / "lib"; lib.mkdir()  # no libcrypto.so
            base = {"UNAME_S": "Linux", "PATH": f"{b}:/usr/bin:/bin"}
            r = run_make(["check-tools"], {**base, "GHC_PKG_914": str(b / "ghc-pkg-9.14"),
                                           "OPENSSL_LIB_DIR": str(lib)})
            self.assertNotEqual(r.returncode, 0); self.assertIn("libcrypto", r.stderr)
            r = run_make(["check-tools"], {**base, "GHC_PKG_914": "/nonexistent-294/ghc-pkg-9.14"})
            self.assertNotEqual(r.returncode, 0); self.assertIn("GHC_PKG_914", r.stderr)

    def test_minus_no_banned_slow_scan_in_owned_files(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__), MK, DRIVER, CABAL]), [])


if __name__ == "__main__":
    unittest.main()
