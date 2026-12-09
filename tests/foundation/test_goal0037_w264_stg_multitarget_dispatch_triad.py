#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w264-06: StgTopBinding -> StgToMstg -> MstgOpt dispatch.

Builds the real ghc-stg-multitarget driver (pinned GHC 9.14, -Wall
-Werror, in-process: no external compiler CLI is spawned by the driver)
and runs one real .hs (fib20, entry=6765) through --target=all plus
opt-in --target=wasm-gc (opt-in: WasmGC refuses unboxed-tuple returns).
Positive: all artifacts are genuine verified binaries (PK/MZ/Mach-O/
ELF/wasm/BC magics), the jar runs under HotSpot, the wasm runs under
wasmtime, and the .bc passes external opt -passes=verify / llvm-dis
(INV-QUAL-002). Regression: llvm-bc/wasm-gc are accepted targets (they
were unknown-target exit 2 before). Negative: unknown target and a
missing entry binder fail closed with no artifacts. No Java compiled
via javac in this triad: cached_javac n/a (driver emits the jar itself).
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
PIPELINE = MSTG / "StgMultiTargetPipeline.hs"
DRIVER = MSTG / "StgMultiTargetDriver.hs"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
BIN = ROOT / ".build/w264-06/bin/ghc-stg-multitarget"
OBJ = ROOT / ".build/w264-06/obj"
FIB = ("{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\n"
       "fib# :: Int# -> Int#\nfib# 0# = 0#\nfib# 1# = 1#\n"
       "fib# n = fib# (n -# 1#) +# fib# (n -# 2#)\n"
       "{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (fib# 20#)\n"
       "main :: IO ()\nmain = print entry\n")
ARTIFACTS = {"prog.jar": b"PK\x03\x04", "prog.dll": b"MZ",
             "prog.bc": b"BC\xc0\xde", "prog.x86_64.exe": b"MZ"}


def run(cmd, timeout=900, cwd=None):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout,
                          cwd=str(cwd) if cwd else None)


def build_driver() -> str:
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc")
    assert ghc, "pinned GHC 9.14 not found"
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    stale = (not BIN.is_file()
             or BIN.stat().st_mtime < max(PIPELINE.stat().st_mtime, DRIVER.stat().st_mtime))
    if stale:
        r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-j4", "-threaded", "-rtsopts",
                 "-package", "ghc", "-package", "ghc-boot", "-package", "base",
                 "-package", "bytestring", "-package", "containers", "-package", "directory",
                 "-package", "filepath", "-package", "process", "-package", "unix",
                 "-package", "array",
                 f"-i{MSTG}", f"-i{ROOT/'native-hs/clr'}", f"-i{ROOT/'native-hs/codegen'}",
                 f"-i{ROOT/'native-hs/jstg'}", f"-i{ROOT/'native-hs/llvm'}",
                 f"-i{ROOT/'native-hs/wasmgc'}", "-main-is", "Main", str(DRIVER),
                 f"-outputdir", str(OBJ), "-o", str(BIN)], timeout=1500, cwd=ROOT)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return ghc


class StgMultiTargetDispatchTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = build_driver()
        cls.libdir = run([cls.ghc, "--print-libdir"], 60).stdout.strip()
        assert cls.libdir, "no ghc libdir"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w264-06-"))
        (cls.tmp / "Fib.hs").write_text(FIB, encoding="utf-8")

    def drive(self, extra, stem="prog"):
        out = self.tmp / ("out-" + stem); bdir = self.tmp / ("bmstg-" + stem)
        return out, run([str(BIN), "--ghc-libdir", self.libdir, "--target=all",
                         "--entry", "entry", "--out-dir", str(out), "--stem", stem,
                         "--emit-bmstg", str(bdir), "-no-link", "-O1", *extra,
                         str(self.tmp / "Fib.hs")], timeout=600)

    def test_positive_all_targets_real_binaries(self):
        out, r = self.drive([])
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        for name, magic in ARTIFACTS.items():
            data = (out / name).read_bytes()
            self.assertGreater(len(data), 100, name)
            self.assertEqual(data[:len(magic)], magic, name)
        for name in ("prog.macho", "prog.arm64.elf", "prog.x86_64.elf"):
            data = (out / name).read_bytes()
            self.assertGreater(len(data), 100, name)
            self.assertIn(data[:4], (b"\xcf\xfa\xed\xfe", b"\x7fELF"), name)
        self.assertEqual(list(self.tmp.rglob("*.jstg.json")), [])
        java = shutil.which("java"); self.assertIsNotNone(java)
        j = run([java, "-jar", str(out / "prog.jar")], 120)
        self.assertEqual((j.returncode, j.stdout), (0, "6765\n"), j.stderr[-1000:])
        single = run([str(BIN), "--ghc-libdir", self.libdir, "--target=wasm-gc",
                      "--entry", "entry", "-o", str(out / "prog.wasm"),
                      "-no-link", str(self.tmp / "Fib.hs")], 300)
        self.assertEqual(single.returncode, 0, (single.stdout + single.stderr)[-1500:])
        self.assertEqual((out / "prog.wasm").read_bytes()[:4], b"\x00asm")
        wasmtime = shutil.which("wasmtime"); self.assertIsNotNone(wasmtime)
        w = run([wasmtime, "run", "-W", "gc=y,function-references=y,tail-call=y",
                 "--invoke", "main", str(out / "prog.wasm")], 120)
        self.assertEqual((w.returncode, w.stdout.strip()), (0, "6765"), w.stderr[-1000:])

    def test_positive_llvm_bc_external_verify(self):
        out, r = self.drive(["--opt-mstg"], stem="opt")
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        bc = out / "opt.bc"
        self.assertEqual(bc.read_bytes()[:4], b"BC\xc0\xde")
        opt = shutil.which("opt"); self.assertIsNotNone(opt)
        v = run([opt, "-passes=verify", str(bc), "-o", "/dev/null"], 120)
        self.assertEqual(v.returncode, 0, (v.stdout + v.stderr)[-1500:])
        llvm_dis = shutil.which("llvm-dis"); self.assertIsNotNone(llvm_dis)
        dis = self.tmp / "opt.ll"
        a = run([llvm_dis, str(bc), "-o", str(dis)], 120)
        self.assertEqual(a.returncode, 0, (a.stdout + a.stderr)[-1500:])
        self.assertIn("define", dis.read_text(encoding="utf-8", errors="ignore"))

    def test_regression_new_targets_dispatch_in_process(self):
        src = PIPELINE.read_text(encoding="utf-8")
        for needle in ("TargetLlvmBc", "TargetWasmGc", "lowerDocWith", "encodeModule",
                       "compileModule wasmGcProfile", "verifyWasmGcBytes",
                       '"llvm-bc"', '"wasm-gc"'):
            self.assertIn(needle, src)
        for banned in ("readProcess", "rawSystem", "callProcess", ".jstg.json\""):
            self.assertNotIn(banned, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_negative_unknown_target_and_missing_entry(self):
        bad = run([str(BIN), "--ghc-libdir", self.libdir, "--target=bogus",
                   "-o", str(self.tmp / "x.out"), "-no-link", str(self.tmp / "Fib.hs")], 120)
        self.assertEqual(bad.returncode, 2, bad.stdout + bad.stderr)
        self.assertFalse((self.tmp / "x.out").exists())
        out = self.tmp / "out-missing"; out.mkdir(exist_ok=True)
        miss = run([str(BIN), "--ghc-libdir", self.libdir, "--target=llvm-bc",
                    "--entry", "noSuchBinder", "-o", str(out / "x.bc"),
                    "-no-link", str(self.tmp / "Fib.hs")], 300)
        self.assertEqual(miss.returncode, 3, miss.stdout + miss.stderr)
        self.assertFalse((out / "x.bc").exists())


if __name__ == "__main__":
    unittest.main()
