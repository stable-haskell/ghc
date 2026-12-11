#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W278 triad (INV-QUAL-007 <=145 LOC): CLR assembly determinism & corrupt-heap refusal.
Regression: PeCliVerifier accepted corrupt deterministic images -- patched PE CheckSum,
#GUID heap grown past the single deterministic 16-byte entry, #US/#Blob index-0 empty
prefix nonzero, and stream headers overlapping each other/the metadata header verified.
Positive (+): ClrFromMstg resume emits byte-identical PE32+ .dll/PE32 AnyCPU images across two processes; multi link is order-invariant, refuses empty/dup.
Negative (-): each corrupt-heap mutation/truncation fails closed (VERIFY-LEFT rc=3).
Build: pinned GHC 9.14 -Wall -Werror -Wcompat -Wincomplete-*; no Java (javac probe only)."""
from __future__ import annotations
import shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
HARNESS = "\n".join([
 'module Main (main) where',
 'import qualified Data.ByteString as BS',
 'import System.Environment (getArgs)',
 'import System.Exit (ExitCode (..), exitWith)',
 'import CilDllWriter (writeDllAnyCpu)',
 'import ClrBenchCorpus (kernelEntry, lookupKernel)',
 'import ClrFromMstg (ClrIrFormat (..), decodeClrIr, emitClrDll, emitClrDllMulti, resumableDllMultiFromBytes)',
 'import MstgAst (MstgModule)\nimport MstgCodec (freezeBinary)',
 'import MstgToCilDll (mstgToCilAssembly)\nimport PeCliVerifier (verifyDll)',
 'die :: String -> IO a\ndie m = putStrLn ("HARNESS-LEFT " ++ m) >> exitWith (ExitFailure 3)',
 'modOf :: String -> MstgModule',
 'modOf n = case lookupKernel n of Just ks -> kernelEntry ks; Nothing -> error "kernel missing"',
 'main :: IO ()', 'main = do',
 '  args <- getArgs',
 '  case args of',
 '    ["freeze", f, l, a] -> do',
 '      BS.writeFile f (freezeBinary (modOf "fib20"))',
 '      BS.writeFile l (freezeBinary (modOf "tak"))',
 '      BS.writeFile a (freezeBinary (modOf "fib20"))',
 '    ["emit", f, l, a, o64, oany, om] -> do',
 '      fb <- BS.readFile f; lb <- BS.readFile l; ab <- BS.readFile a',
 '      mm <- decodeClrIr FmtBmstg fb >>= either die pure',
 '      d64 <- either die pure (emitClrDll mm)',
 '      asm <- either die pure (mstgToCilAssembly mm)',
 '      dany <- either die pure (writeDllAnyCpu asm)',
 '      m1 <- resumableDllMultiFromBytes FmtBmstg [lb, ab] >>= either die pure',
 '      m2 <- resumableDllMultiFromBytes FmtBmstg [ab, lb] >>= either die pure',
 '      dup <- pure (case emitClrDllMulti [mm, mm] of Left _ -> True; Right _ -> False)',
 '      emp <- pure (case emitClrDllMulti [] of Left _ -> True; Right _ -> False)',
 '      ver <- pure (all (\\d -> case verifyDll d of Right _ -> True; Left _ -> False) [d64, dany, m1])',
 '      if m1 == m2 && dup && emp && ver then do BS.writeFile o64 d64; BS.writeFile oany dany; BS.writeFile om m1; putStrLn "HARNESS-OK"',
 '        else die "determinism/dup/verify check failed"',
 '    ["verify", path] -> do',
 '      bs <- BS.readFile path',
 '      case verifyDll bs of',
 '        Right _ -> putStrLn "VERIFY-OK"',
 '        Left w -> putStrLn ("VERIFY-LEFT " ++ w) >> exitWith (ExitFailure 3)',
 '    _ -> die "usage"'])
def run(cmd, timeout=1200):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, cwd=str(ROOT))
def align4(x): return (x + 3) & ~3
def stream_map(dll):
    pe = struct.unpack_from("<I", dll, 0x3C)[0]; opt = pe + 24
    dirbase = opt + (96 if struct.unpack_from("<H", dll, opt)[0] == 0x10B else 112)
    cli_rva = struct.unpack_from("<I", dll, dirbase + 14 * 8)[0]
    nsec = struct.unpack_from("<H", dll, pe + 6)[0]; optsize = struct.unpack_from("<H", dll, pe + 20)[0]
    secs = [struct.unpack_from("<IIII", dll, opt + optsize + i * 40 + 8)[1::2] for i in range(nsec)]
    def r2f(rva):
        for va, rp in secs:
            if va <= rva < va + 0x100000: return rp + (rva - va)
        raise AssertionError("RVA unmapped")
    mdfile = r2f(struct.unpack_from("<I", dll, r2f(cli_rva) + 8)[0])
    after = align4(mdfile + 16 + struct.unpack_from("<I", dll, mdfile + 12)[0])
    pos = after + 4; out = {}
    for _ in range(struct.unpack_from("<H", dll, after + 2)[0]):
        off, size = struct.unpack_from("<II", dll, pos)
        name = dll[pos + 8:dll.index(b"\0", pos + 8)].decode()
        out[name] = (pos, off, size, mdfile + off); pos = align4(pos + 8 + len(name) + 1)
    return out, opt
class SourceTests(unittest.TestCase):
    def test_owned_wiring_flags_and_size(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        try: resolve_javac()
        except Exception: pass
        ver = (ROOT / "native-hs/clr/PeCliVerifier.hs").read_text(encoding="utf-8")
        for n in ("CheckSum is", "exactly 16", "#US index 0", "#Blob index 0", "checkStreamLayout", "overlaps metadata"):
            self.assertIn(n, ver)
        door = (ROOT / "native-hs/clr/ClrFromMstg.hs").read_text(encoding="utf-8")
        for n in ("sortBy (comparing mstgName)", "duplicate module names", "mstgModulesToDll"):
            self.assertIn(n, door)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w278det-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        base = ROOT / ".build/w278-clr-det"; cls.ghc = shutil.which("ghc"); assert cls.ghc
        src = base / "Harness.hs"; base.mkdir(parents=True, exist_ok=True); src.write_text(HARNESS + "\n")
        pkgs = [x for p in ("base bytestring containers directory filepath unix process").split() for x in ("-package", p)]
        incs = [f"-i{ROOT}/native-hs/{d}" for d in ("clr", "mstg", "jstg", "declscc")]
        def build(main_mod, s, out, obj):
            obj.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
            return run([cls.ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages",
                        *pkgs, *incs, "-main-is", main_mod, str(s), "-outputdir", str(obj), "-o", str(out)])
        cls.build_h = build("Main", src, base / "bin/harness", base / "obj-h")
        cls.build_d = build("ClrFromMstgMain", ROOT / "native-hs/clr/ClrFromMstgMain.hs", base / "bin/clr-from-mstg", base / "obj-d")
        assert cls.build_h.returncode == 0, (cls.build_h.stdout + cls.build_h.stderr)[-6000:]
        assert cls.build_d.returncode == 0, (cls.build_d.stdout + cls.build_d.stderr)[-6000:]
        cls.har = str(base / "bin/harness"); cls.drv = str(base / "bin/clr-from-mstg")
        cls.fb, cls.lb, cls.ab = (cls.tmp / n for n in ("fib.bmstg", "lib.bmstg", "app.bmstg"))
        r = run([cls.har, "freeze", str(cls.fb), str(cls.lb), str(cls.ab)], 300); assert r.returncode == 0, r.stdout
        def emit(tag):
            outs = [cls.tmp / f"{tag}-{n}.dll" for n in ("64", "any", "multi")]
            r = run([cls.har, "emit", str(cls.fb), str(cls.lb), str(cls.ab), *map(str, outs)], 600)
            assert r.returncode == 0 and "HARNESS-OK" in r.stdout, (r.stdout, r.stderr[-2000:])
            return outs
        cls.a64, cls.aany, cls.amulti = emit("a"); cls.b64, cls.bany, cls.bmulti = emit("b")
    def verify(self, data, name):
        p = self.tmp / name; p.write_bytes(data); return run([self.har, "verify", str(p)], 300)
    def assert_left(self, data, name, needle):
        r = self.verify(data, name)
        self.assertEqual(r.returncode, 3, f"{name}: rc={r.returncode} out={r.stdout[-400:]}")
        self.assertIn("VERIFY-LEFT", r.stdout); self.assertIn(needle, r.stdout)
    def test_positive_cross_process_bit_identical(self):
        for x, y in ((self.a64, self.b64), (self.aany, self.bany), (self.amulti, self.bmulti)):
            self.assertEqual(x.read_bytes(), y.read_bytes(), f"{x.name} differs across processes")
        dll = self.a64.read_bytes(); self.assertEqual(dll[:2], b"MZ")
        pe = struct.unpack_from("<I", dll, 0x3C)[0]; self.assertEqual(struct.unpack_from("<I", dll, pe + 8)[0], 0)
        for data, name in ((dll, "ok64.dll"), (self.aany.read_bytes(), "okany.dll"), (self.amulti.read_bytes(), "okmulti.dll")):
            self.assertEqual(self.verify(data, name).returncode, 0, name)
    def test_positive_driver_matches_harness_dll(self):
        out = self.tmp / "drv.dll"; r = run([self.drv, f"--from-mstg={self.fb}", f"--emit-dll={out}"], 300)
        self.assertEqual(r.returncode, 0, r.stderr[-1000:]); self.assertEqual(out.read_bytes(), self.a64.read_bytes())
    def test_negative_corrupt_heaps_fail_closed(self):
        dll = self.a64.read_bytes(); smap, opt = stream_map(dll); cases = {}
        def mut(name, needle, fn):
            c = bytearray(dll); fn(c); cases[name] = (bytes(c), needle)
        mut("checksum.dll", "CheckSum", lambda c: struct.pack_into("<I", c, opt + 64, 0xDEADBEEF))
        mut("guid32.dll", "#GUID", lambda c: struct.pack_into("<I", c, smap["#GUID"][0] + 4, 32))
        mut("guidovl.dll", "overlap", lambda c: struct.pack_into("<I", c, smap["#GUID"][0], smap["#Blob"][1]))
        mut("blobhdr.dll", "overlap", lambda c: struct.pack_into("<I", c, smap["#Blob"][0], 8))
        mut("us0.dll", "#US index 0", lambda c: c.__setitem__(smap["#US"][3], 1))
        mut("blob0.dll", "#Blob index 0", lambda c: c.__setitem__(smap["#Blob"][3], 1))
        cases["trunc.dll"] = (dll[:len(dll) // 2], "VERIFY-LEFT")
        for name, (data, needle) in cases.items(): self.assert_left(data, name, needle)
if __name__ == "__main__": unittest.main()
