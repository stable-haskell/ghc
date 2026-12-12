#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w298-g04: Foldable.foldl' parity (GHC 9.8.4 + 9.14.1) and the
w296 Linux OpenSSL link fix.

Regression: bare ``foldl'`` at GhcdMcpEpoch:473 / GhcdDapEngine:1842 broke
-Wall -Werror stage1 builds (ambiguous/deprecated Prelude fold); both now
use qualified ``Foldable.foldl'``. (+) A probe importing both modules'
UTF-8 counters compiles -Wall -Werror and runs identically under any
available GHC 9.8.4 / 9.14.1, with a cached_javac Java oracle agreeing
utf8 == dap per line. (-) Source pins refuse bare foldl' in either file;
the w296 openssl_link_flags helper resolves a fake-store libcrypto.so
-dev dir on Linux, is empty on darwin, and fails closed on a bad
explicit OPENSSL_LIB_DIR.
"""
from __future__ import annotations
import importlib.util, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
EPOCH = ROOT / "native-hs/ghcd/GhcdMcpEpoch.hs"
DAP = ROOT / "native-hs/ghcd/GhcdDapEngine.hs"
W296 = ROOT / "tests/foundation/test_goal0037_w296_unified_driver_triad.py"
PINNED914 = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
CASES = [[], [97, 98, 99], [0xE9], [0x20AC], [0x1F600], [97, 0xE9, 0x20AC, 0x1F600]]
EXPECTED = [0, 3, 2, 3, 4, 10]
PROBE = ("module Main where\nimport Data.Char (chr)\n"
         "import GhcdMcpEpoch (utf8ByteLength)\n"
         "import GhcdDapEngine (dapUtf8ByteLength)\n"
         "cases :: [[Int]]\ncases = [" + ",".join("[" + ",".join(map(str, c)) + "]" for c in CASES) + "]\n"
         "main :: IO ()\nmain = mapM_ (\\cs -> let s = map chr cs in "
         "putStrLn (show (utf8ByteLength s) ++ \" \" ++ show (dapUtf8ByteLength s))) cases\n")
JAVA = ("import java.nio.file.*; public class Utf8Check { public static void main(String[] a) throws Exception {\n"
        " for (String ln : Files.readAllLines(Path.of(a[0]))) { String[] p = ln.split(\" \");\n"
        "  if (p.length != 2 || !p[0].equals(p[1])) throw new AssertionError(\"mismatch: \" + ln); }\n"
        " System.out.println(\"JAVAOK\"); } }\n")


def load_w296():
    spec = importlib.util.spec_from_file_location("w296_w298", W296)
    mod = importlib.util.module_from_spec(spec); spec.loader.exec_module(mod); return mod


def ghc_version(path):
    try:
        r = subprocess.run([path, "--version"], capture_output=True, text=True, timeout=60)
        return r.stdout.strip()
    except Exception:
        return ""


def find_ghc(ver):
    cands = []
    if ver.startswith("9.14") and os.environ.get("PINNED_GHC"):
        cands.append(os.environ["PINNED_GHC"])
    if ver.startswith("9.14"):
        cands.append(PINNED914)
    cands += [shutil.which(f"ghc-{ver}"), shutil.which("ghc")]
    cands += [str(p) for p in sorted(Path("/nix/store").glob(f"*-ghc-{ver}/bin/ghc"))] if Path("/nix/store").is_dir() else []
    seen = set()
    for c in cands:
        if c and c not in seen and Path(c).is_file():
            seen.add(c)
            if ver in ghc_version(c):
                return c
    return None


class TestW298(unittest.TestCase):
    def test_regression_qualified_foldl_and_no_bare(self):
        for path, fn in ((EPOCH, "utf8ByteLength"), (DAP, "dapUtf8ByteLength")):
            text = path.read_text(encoding="utf-8")
            self.assertIn("import qualified Data.Foldable as Foldable", text, path.name)
            self.assertIn(f"{fn} = Foldable.foldl'", text, path.name)
            self.assertEqual(re.findall(r"(?<![\w.])foldl'", text), [], path.name)
        self.assertIn("*openssl_link_flags(),", W296.read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__), W296, EPOCH, DAP]), [])

    def test_plus_probe_both_ghcs_and_java_oracle(self):
        with tempfile.TemporaryDirectory(prefix="w298-") as td:
            tmp = Path(td); (tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
            (tmp / "Utf8Check.java").write_text(JAVA, encoding="utf-8")
            cp = cached_javac([tmp / "Utf8Check.java"])
            ran = 0
            for ver in ("9.8.4", "9.14.1"):
                ghc = find_ghc(ver)
                if not ghc:
                    continue
                ran += 1
                exe, od = tmp / f"probe-{ver}", tmp / f"obj-{ver}"
                link = (["-optl-lcrypto"] if sys.platform.startswith("linux") else [])
                r = subprocess.run([ghc, "--make", "-O0", "-Wall", "-Werror", "-threaded",
                                    f"-i{ROOT/'native-hs/ghcd'}", f"-i{ROOT/'native-hs/codegen'}", *link,
                                    str(tmp / "Probe.hs"), "-outputdir", str(od), "-o", str(exe)],
                                   capture_output=True, text=True, timeout=900)
                self.assertEqual(r.returncode, 0, f"ghc {ver}: " + (r.stdout + r.stderr)[-2000:])
                out = subprocess.run([str(exe)], capture_output=True, text=True, timeout=120)
                self.assertEqual(out.returncode, 0, out.stderr)
                lines = out.stdout.strip().splitlines()
                self.assertEqual(lines, [f"{n} {n}" for n in EXPECTED], f"ghc {ver}")
                (tmp / f"out-{ver}.txt").write_text(out.stdout, encoding="utf-8")
                j = subprocess.run([shutil.which("java"), "-cp", str(cp), "Utf8Check",
                                    str(tmp / f"out-{ver}.txt")], capture_output=True, text=True, timeout=120)
                self.assertEqual((j.returncode, j.stdout.strip()), (0, "JAVAOK"), f"ghc {ver}: {j.stderr}")
            if not ran:
                self.skipTest("neither GHC 9.8.4 nor 9.14.1 available on this host")

    def test_minus_openssl_flags_contract(self):
        mod = load_w296()
        self.assertEqual(mod.openssl_link_flags(platform="darwin", env={}), [])
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            dev = root / "aaa-openssl-3.9-dev/lib"; dev.mkdir(parents=True)
            (dev / "libcrypto.so").touch()
            plain = root / "bbb-openssl-3.9/lib"; plain.mkdir(parents=True); (plain / "libcrypto.so").touch()
            self.assertEqual(mod.openssl_link_flags(platform="linux", env={}, store_root=str(root)),
                             [f"-optl-L{dev}", "-optl-lcrypto"])  # -dev dir wins
            self.assertEqual(mod.openssl_link_flags(platform="linux", env={"OPENSSL_LIB_DIR": str(plain)},
                                                    store_root=str(root)),
                             [f"-optl-L{plain}", "-optl-lcrypto"])
            with self.assertRaises(AssertionError):
                mod.openssl_link_flags(platform="linux", env={"OPENSSL_LIB_DIR": str(root / "nope")},
                                       store_root=str(root))


if __name__ == "__main__":
    unittest.main()
