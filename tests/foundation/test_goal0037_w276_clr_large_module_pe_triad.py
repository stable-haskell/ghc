#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W276-s7d triad (INV-QUAL-007 <=145 LOC): >300-method CLR stress. (+): 350 methods/2
typedefs (reverse input) emit PE64+AnyCPU accepted by PeCliVerifier, twice byte-identical,
#Strings/#US/#Blob >64KiB so table indexes are genuine 32-bit offsets; MemberRef sorts by
(parent,name,blob), TypeRef by (namespace,name). (-): corrupt patches refuse Left."""
from __future__ import annotations
import glob, os, shutil, struct, subprocess, sys, tempfile, unittest
from itertools import accumulate
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CLR = ROOT / "native-hs/clr"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
def find_ghc() -> str | None:
    try: cached_javac([])
    except Exception: pass
    e = os.environ.get("PINNED_GHC914", ""); h = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return e if e and Path(e).is_file() else (h[0] if h else shutil.which("ghc"))
PROBE_HS = r"""module Main (main) where
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (takeBaseName)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CallSite (..), CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, version0000)
import CilDllWriter (writeDll, writeDllAnyCpu)
import PeCliVerifier (DllSummary (..), StreamInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok d = modifyIORef' ref (\n -> if ok then n else n + 1) >> putStrLn ("W276S7D " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 160 d)
pad :: Int -> String -> String
pad n s = s ++ replicate (n - length s) 'x'
nested :: Int -> CilType
nested 0 = TInt32; nested n = TSzArray (nested (n - 1))
mkMethod :: Int -> CilMethod
mkMethod i = CilMethod (pad 210 ("M" ++ show i)) TInt32 [("p0", TInt32), ("p1", TInt32)] True True False True [] Nothing
  [ILdStr (pad 300 ("S" ++ show i)), IPop, ILdNull, ILdNull, ICall (CallSite (CilTypeRef (Just "mscorlib") "System" "Object") ("Ext" ++ show i) False [] TInt32 [nested i, nested (2 * i)]), IRet] Nothing False
bigAsm :: CilAssembly
bigAsm = CilAssembly "W276Big" version0000
  [CilTypeDef "Zeta" "Det" True True False sysObject [] (map mkMethod [349, 348 .. 175]), CilTypeDef "Alpha" "Det" True True False sysObject [] (map mkMethod [174, 173 .. 0])] Nothing
checkDll :: IORef Int -> String -> Either String BS.ByteString -> IO (Maybe BS.ByteString)
checkDll ref tag res = case res of
  Left why -> report ref ("p-" ++ tag ++ "-write") False why >> pure Nothing
  Right dll -> do
    report ref ("p-" ++ tag ++ "-write") True ("len=" ++ show (BS.length dll))
    case verifyDll dll of
      Left why -> report ref ("p-" ++ tag ++ "-verify") False why
      Right s -> do
        let sizes = [(streamName x, streamSize x) | x <- dsStreams s]; sz n = lookup n sizes; mx = maximum (0 : [ix | (_, _, ix, _) <- dsMemberRefs s])
        report ref ("p-" ++ tag ++ "-verify") True "verifyDll"
        report ref ("p-" ++ tag ++ "-counts") (lookup "MethodDef" (dsTableRowCounts s) == Just 350 && lookup "Param" (dsTableRowCounts s) == Just 700) (show (dsTableRowCounts s))
        report ref ("p-" ++ tag ++ "-heaps32") (all (\n -> maybe False (> 65536) (sz n)) ["#Strings", "#US", "#Blob"]) (show sizes)
        report ref ("p-" ++ tag ++ "-sigidx32") (mx > 65535) ("max=" ++ show mx)
    pure (Just dll)
verifyFile :: IORef Int -> FilePath -> IO ()
verifyFile ref p = BS.readFile p >>= \b -> case verifyDll b of
  Left why -> report ref ("verify-" ++ takeBaseName p) True ("LEFT " ++ take 110 why)
  Right _ -> report ref ("verify-" ++ takeBaseName p) False "unexpected RIGHT"
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int); args <- getArgs
  case args of
    (o1 : o2 : extra) -> do
      d1 <- checkDll ref "pe64" (writeDll bigAsm); mapM_ (BS.writeFile o1) d1
      d2 <- checkDll ref "anycpu" (writeDllAnyCpu bigAsm); mapM_ (BS.writeFile o2) d2
      report ref "p-determinism" (writeDll bigAsm == writeDll bigAsm && writeDllAnyCpu bigAsm == writeDllAnyCpu bigAsm) "twice"
      mapM_ (verifyFile ref) extra
    _ -> hPutStrLn stderr "usage: DLL ANYDLL [PATCHED...]" >> exitFailure
  f <- readIORef ref; putStrLn ("W276S7D SUMMARY failures=" ++ show f)
  when (f /= 0) $ hPutStrLn stderr "w276-s7d-probe: FAILURES" >> exitFailure
"""
EXPECTED = ["p-pe64-write", "p-pe64-verify", "p-pe64-counts", "p-pe64-heaps32", "p-pe64-sigidx32", "p-anycpu-write", "p-anycpu-verify", "p-anycpu-counts", "p-anycpu-heaps32", "p-anycpu-sigidx32", "p-determinism"]
def _run(c, e, t): return subprocess.run(c, cwd=str(ROOT), env=e, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=t)
def u32(d, o): return struct.unpack_from("<I", d, o)[0]
def layout(d: bytes):
    m = d.find(b"BSJB"); assert m > 0
    vl = u32(d, m + 12); n = struct.unpack_from("<H", d, m + 16 + vl + 2)[0]; p = m + 16 + vl + 4; streams = {}
    for _ in range(n):
        e = d.index(b"\x00", p + 8); streams[d[p + 8:e].decode()] = (u32(d, p), u32(d, p + 4), p + 4); p += 8 + ((e - p - 8) // 4 + 1) * 4
    t = m + streams["#~"][0]; hs = d[t + 6]; sw, gw, bw = (4 if hs & k else 2 for k in (1, 2, 4))
    bits = [i for i in range(64) if struct.unpack_from("<Q", d, t + 8)[0] >> i & 1]; counts = {}; p = t + 24
    for b in bits: counts[b] = u32(d, p); p += 4
    R = lambda x: counts.get(x, 0); cw = lambda tb, ts: 2 if max([R(x) for x in ts] + [0]) * (1 << tb) < 65536 else 4; rid = lambda x: 2 if R(x) < 65536 else 4
    HCA = [6, 4, 1, 2, 8, 9, 10, 0, 14, 23, 20, 17, 26, 27, 32, 33, 39, 40, 38, 41, 43]
    wdt = {0: [2, sw, gw, gw, gw], 1: [cw(2, [0, 3, 35, 1]), sw, sw], 2: [4, sw, sw, cw(2, [2, 1, 27]), rid(4), rid(6)], 4: [2, sw, bw], 6: [4, 2, 2, sw, bw, rid(8)], 8: [2, 2, sw], 10: [cw(3, [2, 1, 3, 6, 27]), sw, bw], 12: [cw(5, HCA), cw(3, [6, 10]), bw], 17: [bw], 26: [sw], 27: [bw], 28: [2, cw(1, [4, 6]), sw, rid(26)], 32: [4, 2, 2, 2, 2, 4, bw, sw, sw], 35: [2, 2, 2, 2, 4, bw, sw, sw, bw], 43: [cw(1, [6, 10]), bw]}
    assert set(bits) <= set(wdt), bits; starts = {}; p = t + 24 + 4 * len(bits)
    for b in bits: starts[b] = p; p += sum(wdt[b]) * counts[b]
    return m, streams, t, counts, wdt, starts
def rd(d, ws, o): return [int.from_bytes(d[o + s:o + s + w], "little") for w, s in zip(ws, accumulate(ws, initial=0))]
def hstr(d, m, streams, ix): o = streams["#Strings"][0] + ix; return d[m + o:d.index(b"\x00", m + o)].decode()
class SourceTests(unittest.TestCase):
    def test_wiring_and_size(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        w = (CLR / "CilDllWriter.hs").read_text(); v = (CLR / "PeCliVerifier.hs").read_text()
        for src, ns in ((w, ("u32 nameIdx ++ u32 sigIdx", "mapM (heapBlob hb)")), (v, ("#Strings index", "#Blob index", "claims Sorted", "overruns heap"))): [self.assertIn(n, src) for n in ns]
        self.assertEqual(find_banned_git_log_s([Path(__file__), CLR / "CilDllWriter.hs", CLR / "PeCliVerifier.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276s7d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        (cls.tmp / "obj").mkdir(); (cls.tmp / "bin").mkdir(); probe = cls.tmp / "W276S7DProbe.hs"; probe.write_text(PROBE_HS)
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file()); cls.probe_bin = cls.tmp / "bin" / "probe"
        pkgs = [x for p in ("base bytestring containers directory filepath process unix").split() for x in ("-package", p)]; incs = [f"-i{ROOT}/native-hs/{d}" for d in ("clr", "mstg", "jstg", "declscc")]
        cls.build = _run([str(ghc), "--make", "-j2", "-O0", *FLAGS, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *incs, "-main-is", "Main", str(probe), "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.probe_bin)], cls.env, 1200) if cls.ghc_ok else None
        cls.dll, cls.anydll, cls.out = cls.tmp / "big.dll", cls.tmp / "big-any.dll", ""
        if cls.build and cls.build.returncode == 0: cls.out = _run([str(cls.probe_bin), str(cls.dll), str(cls.anydll)], cls.env, 600).stdout
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(self.ghc_ok, "GHC 9.14 unavailable"); self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-3000:])
        self.assertIn("W276S7D SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED:
            with self.subTest(case=name): self.assertIn(f"W276S7D {name} PASS", self.out)
        self.assertEqual([str(p) for p in CLR.rglob("*.hi")], []); self.assertEqual([str(p) for p in CLR.rglob("*.o")], [])
    def test_independent_parse_offsets_and_sorted_rows(self):
        d = self.dll.read_bytes(); m, streams, t, counts, wdt, starts = layout(d)
        self.assertEqual((counts[6], counts[2]), (350, 3))
        for n in ("#Strings", "#US", "#Blob"): self.assertGreater(streams[n][1], 65536, n)
        mrows = [rd(d, wdt[6], starts[6] + i * sum(wdt[6])) for i in range(counts[6])]
        self.assertGreater(max(r[3] for r in mrows), 65535)
        bo, bs, _ = streams["#Blob"]; blob = d[m + bo:m + bo + bs]
        def bat(ix):
            ln, p = blob[ix], ix + 1
            if ln & 0xC0 == 0x80: ln = ((ln & 0x3F) << 8) | blob[p]; p += 1
            elif ln & 0xE0 == 0xC0: ln = ((ln & 0x1F) << 24) | (blob[p] << 16) | (blob[p + 1] << 8) | blob[p + 2]; p += 3
            return bytes(blob[p:p + ln])
        mrefs = [rd(d, wdt[10], starts[10] + i * sum(wdt[10])) for i in range(counts[10])]
        self.assertGreater(max(r[2] for r in mrefs), 65535)
        self.assertEqual([(r[0], hstr(d, m, streams, r[1]), bat(r[2])) for r in mrefs], sorted((r[0], hstr(d, m, streams, r[1]), bat(r[2])) for r in mrefs))
        trefs = [rd(d, wdt[1], starts[1] + i * sum(wdt[1])) for i in range(counts[1])]
        self.assertEqual([(hstr(d, m, streams, r[2]), hstr(d, m, streams, r[1])) for r in trefs], sorted((hstr(d, m, streams, r[2]), hstr(d, m, streams, r[1])) for r in trefs))
        self.assertEqual(d[t + 16] & 4, 0); self.assertEqual(self.anydll.read_bytes()[:2], b"MZ"); self.assertNotEqual(d, self.anydll.read_bytes())
    def test_corrupt_pe_refusals(self):
        d = bytearray(self.dll.read_bytes()); m, streams, t, counts, wdt, starts = layout(bytes(d))
        last6 = starts[6] + (counts[6] - 1) * sum(wdt[6]); bo, bs, _ = streams["#Blob"]; blob = bytes(d[m + bo:m + bo + bs])
        over = next(p for p in range(len(blob) - 1, -1, -1) if blob[p] < 0x80 and p + 1 + blob[p] > len(blob))
        nm = bytearray(d); struct.pack_into("<I", nm, last6 + 8, 0x00FFFFF0); sg = bytearray(d); struct.pack_into("<I", sg, last6 + 12, over); ss = bytearray(d); struct.pack_into("<I", ss, streams["#Strings"][2], 4)
        patches = {"trunc": (bytes(d[:len(d) // 2]), ""), "trail": (bytes(d) + b"\x00", "deterministic"), "mz": (bytes([d[0] ^ 0xFF]) + bytes(d[1:]), "MZ"), "sorted": (bytes(d[:t + 16]) + bytes([d[t + 16] | 4]) + bytes(d[t + 17:]), "claims Sorted"), "nameidx": (bytes(nm), "#Strings index"), "sigidx": (bytes(sg), "#Blob index"), "strsize": (bytes(ss), "#Strings index")}
        files = [(lambda p: (p.write_bytes(data), p)[1])(self.tmp / f"{k}.dll") for k, (data, _) in patches.items()]
        r = _run([str(self.probe_bin), str(self.dll), str(self.anydll), *[str(f) for f in files]], self.env, 600)
        for name, (_, want) in patches.items():
            with self.subTest(case=name):
                line = next((x for x in r.stdout.splitlines() if f"verify-{name} " in x), ""); self.assertIn(" PASS", line, msg=line + r.stderr[-500:]); self.assertIn(want, line)
if __name__ == "__main__":
    unittest.main()
