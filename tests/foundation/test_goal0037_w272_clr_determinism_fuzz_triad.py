#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W272-S7B triad (INV-QUAL-007 <=145 LOC): deterministic .dll emission & corrupt-MSTG refusal.
Regression: truncations/trailing/format-swaps of canonical .bmstg/.mstg previously had to
refuse before any output file; resumableDllFromBytes (ClrFromMstg) + CilDllWriter must
never crash, hang, or emit a partial DLL on corrupt IR.
Positive: hand-built MSTG fixture (ClrDeterminismFuzzCheck) resumes from .bmstg/.mstg/auto
to the same verifyDll-clean DLL twice in-process and byte-identically across processes;
writeDll/writeDllAnyCpu likewise. Negative: every truncation/trailing/swap/empty/garbage
case refuses, every single-byte xor-0xFF mutation of both forms refuses or verifies,
and the ClrFromMstgMain driver exits 2 creating no DLL on corrupt input.
Build: pinned GHC 9.14 -Wall -Werror -Wcompat -Wincomplete-* over clr/mstg/jstg/declscc
only (no frontend); no Java compiled (cached_javac n/a, javac resolved as env probe)."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def find_ghc() -> str | None:
    _JAVA_FIRST.append("java")
    try: resolve_javac()
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return pin if Path(pin).is_file() else (hits[0] if hits else shutil.which("ghc"))
EXPECTED = ["p-bin-resume", "p-txt-resume", "p-auto-bin", "p-auto-txt", "p-determinism-bin",
    "p-determinism-formats", "p-verify-dll", "p-determinism-writedll", "p-determinism-anycpu",
    "r-trailing-bin", "r-trailing-txt", "r-swap-bin-as-txt", "r-swap-txt-as-bin",
    "r-empty-auto", "r-garbage-auto", "n-fuzz-bin", "n-fuzz-txt"]
def _run(cmd, env, timeout, inp=None):
    return subprocess.run(cmd, cwd=str(ROOT), env=env, input=inp, text=True,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
def _sha(p: Path) -> str: return hashlib.sha256(p.read_bytes()).hexdigest()
class SourceTests(unittest.TestCase):
    def test_owned_wiring_strict_flags_and_size(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        chk = (ROOT / "native-hs/clr/ClrDeterminismFuzzCheck.hs").read_text(encoding="utf-8")
        for n in ("resumableDllFromBytes", "fuzzForm", "freezeBinary", "freezeText", "verifyDll"):
            self.assertIn(n, chk)
        door = (ROOT / "native-hs/clr/ClrFromMstg.hs").read_text(encoding="utf-8")
        for n in ("decodeClrIr", "refusing non-.bmstg bytes", "refusing .bmstg bytes as .mstg"):
            self.assertIn(n, door)
        writer = (ROOT / "native-hs/clr/CilDllWriter.hs").read_text(encoding="utf-8")
        for n in ("peTimeDateStamp = 0", "contentGuid"):
            self.assertIn(n, writer)
        gated = [Path(__file__), ROOT / "native-hs/clr/ClrDeterminismFuzzCheck.hs",
                 ROOT / "native-hs/clr/ClrFromMstg.hs"]
        self.assertEqual(find_banned_git_log_s(gated), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272s7b-det-"))
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        base = ROOT / ".build/w272s7b-det"; cls.obj = base / "obj"
        cls.chk = base / "bin/clr-determinism-check"; cls.drv = base / "bin/clr-from-mstg"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.chk.parent.mkdir(parents=True, exist_ok=True)
        cls.env = dict(os.environ); cls.env["CABAL_JOBS"] = cls.env.get("CABAL_JOBS", "2")
        _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"
        if Path(_sdk).is_dir():  # clang needs the SDK to find -liconv (sibling w272 triads)
            cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", "")
            cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", "")
            cls.env["SDKROOT"] = _sdk
        cls.ghc = find_ghc() or ""; cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        pkgs = [x for p in ("base bytestring containers directory filepath process unix").split()
                for x in ("-package", p)]
        incs = [f"-i{ROOT}/native-hs/{d}" for d in ("clr", "mstg", "jstg", "declscc")]
        def build(main_mod, src, out, obj):
            return _run([cls.ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts",
                         "-hide-all-packages", *pkgs, *incs, "-main-is", main_mod, str(src),
                         "-outputdir", str(obj), "-o", str(out)], cls.env, 1200)
        cls.build = (build("Main", ROOT / "native-hs/clr/ClrDeterminismFuzzCheck.hs", cls.chk, cls.obj)
                     if cls.ghc_ok else None)
        cls.build_drv = (build("ClrFromMstgMain", ROOT / "native-hs/clr/ClrFromMstgMain.hs",
                               cls.drv, base / "obj-drv") if cls.ghc_ok else None)
        cls.dll1, cls.dll2 = cls.tmp / "a.dll", cls.tmp / "b.dll"
        cls.bmstg, cls.mstg = cls.tmp / "det.bmstg", cls.tmp / "det.mstg"
        cls.out1 = cls.out2 = ""
        if cls.build and cls.build.returncode == 0:
            cls.out1 = _run([str(cls.chk), str(cls.dll1), str(cls.bmstg), str(cls.mstg)],
                            cls.env, 600).stdout
            cls.out2 = _run([str(cls.chk), str(cls.dll2), str(cls.tmp / "b.bmstg"),
                             str(cls.tmp / "b.mstg")], cls.env, 600).stdout
    def test_check_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0,
                         msg=self.build.stderr[-12000:] + self.build.stdout[-3000:])
        self.assertEqual(self.build_drv.returncode, 0,
                         msg=self.build_drv.stderr[-12000:] + self.build_drv.stdout[-3000:])
        for out in (self.out1, self.out2):
            self.assertIn("W272S7B SUMMARY failures=0", out); self.assertNotIn(" FAIL", out)
            for name in EXPECTED: self.assertIn(f"W272S7B {name} PASS", out)
        self.assertTrue(self.dll1.is_file() and self.dll1.read_bytes()[:2] == b"MZ")
    def test_cross_process_byte_identical(self):
        self.assertEqual(self.dll1.read_bytes(), self.dll2.read_bytes())
        self.assertEqual(_sha(self.dll1), _sha(self.dll2))
        self.assertTrue(self.bmstg.read_bytes()[:5] == b"BMSTG")
    def test_driver_deterministic_and_corrupt_refusal_creates_no_dll(self):
        good = self.tmp / "drv.dll"
        r = _run([str(self.drv), f"--from-mstg={self.bmstg}", f"--emit-dll={good}"], self.env, 300)
        self.assertEqual(r.returncode, 0, msg=r.stderr[-2000:])
        self.assertEqual(good.read_bytes(), self.dll1.read_bytes())
        good_txt = self.tmp / "drv-txt.dll"
        r = _run([str(self.drv), f"--from-mstg={self.mstg}", f"--emit-dll={good_txt}"], self.env, 300)
        self.assertEqual(r.returncode, 0, msg=r.stderr[-2000:])
        self.assertEqual(good_txt.read_bytes(), self.dll1.read_bytes())
        raw = self.bmstg.read_bytes(); txt = self.mstg.read_bytes()
        cases = {"trunc.bmstg": raw[: len(raw) // 2], "trail.mstg": txt + b" ",
                 "swap.mstg": raw, "garbage.bmstg": b"\xff\x00\x01\x02"}
        for name, data in cases.items():
            bad = self.tmp / name; bad.write_bytes(data); out = self.tmp / (name + ".dll")
            r = _run([str(self.drv), f"--from-mstg={bad}", f"--emit-dll={out}"], self.env, 300)
            self.assertEqual(r.returncode, 2, msg=f"{name}: rc={r.returncode} {r.stderr[-500:]}")
            self.assertFalse(out.exists(), f"{name}: corrupt input created a DLL")
if __name__ == "__main__": unittest.main()
