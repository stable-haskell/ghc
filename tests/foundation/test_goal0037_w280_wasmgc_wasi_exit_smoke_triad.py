#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w280-s9b: WasmGC WASI exit + determinism smoke triad.
Regression: exitWith/exitFailure + stdout had no end-to-end .wasm
proof with WasmGcVerifier (plus wasmtime if present) nor a
bit-identical section-layout check across separate driver runs.
Positive (+): real .hs -> driver -> .wasm verifies, wasmtime
rc/stdout/stderr match native, twins byte-identical, same spans.
Negative (-): stdin write refuses; truncated/bad-magic .wasm
refused by verifier (and wasmtime compile if present). Cabal
builds the writer library -Wall -Werror; a driver-flag harness
does the same for WasmGcWasiDriver (oracle GHC, shared objects)."""
from __future__ import annotations
import hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; W = ROOT / "native-hs/wasmgc"; MSTG = ROOT / "native-hs/mstg"
BUILD = ROOT / ".build/w280-s9b"; BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"
VHARNESS = BUILD / "verifier-harness"; WCHECK = BUILD / "wasi-check"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs", "WasmGcWasiDriver.hs"]
LIB = ["WasmGcAst.hs", "WasmGcLeb128.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
FEATS = ["-W", "gc=y,function-references=y,tail-call=y"]
PROGS = {"out": 'putStrLn "hi-42"', "exit3": 'putStrLn "bye" >> exitWith (ExitFailure 3)',
         "exitok": 'putStrLn "ok" >> exitWith ExitSuccess', "exitfail": 'putStrLn "x" >> exitFailure',
         "negstdin": 'hPutStrLn stdin "x"'}
def P(body): return "module T where\nimport System.IO\nimport System.Exit\nmain = " + body + "\n"
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def ghc_bin():  # oracle first: StgMultiTargetDriver needs its DynFlags fields
    for cand in [str(p) for p in sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))] + [shutil.which("ghc")]:
        if cand and "9.14" in run([cand, "--version"], 60).stdout: return cand
    raise AssertionError("pinned GHC 9.14 not found")
def wasmtime_bin():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    hits = sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")); return str(hits[0]) if hits else None
def fresh(binpath, srcs): return binpath.is_file() and all(binpath.stat().st_mtime >= p.stat().st_mtime for p in srcs)
def build_driver(ghc):
    srcs = [MSTG / "StgMultiTargetDriver.hs"] + [W / m for m in VMOD]
    if fresh(BIN, srcs): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc", "driver", "plan")]
    pkgs = [x for p in "ghc ghc-boot base bytestring containers directory filepath process unix array".split() for x in ("-package", p)]
    r = run([ghc, "--make", "-O0", *FLAGS, "-j2", "-threaded", "-rtsopts", *pkgs] + [f"-i{d}" for d in incs] + ["-main-is", "Main", str(srcs[0]), "-outputdir", str(OBJ), "-o", str(BIN)], 1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
VHARNESS_HS = ("module Main (main) where\nimport qualified Data.ByteString as B\nimport System.Environment (getArgs)\n"
  "import WasmGcBinaryWriter (sectionSpansB278)\nimport WasmGcVerifier (verifyWasmGcBytes)\nmain :: IO ()\nmain = do\n"
  '  (path : _) <- getArgs; bs <- B.readFile path\n  putStrLn (case verifyWasmGcBytes bs of { Left e -> "Left " ++ e; Right _ -> "Right ok" })\n'
  '  putStrLn (case sectionSpansB278 bs of { Left e -> "Left " ++ e; Right s -> "Right " ++ show s })\n')
def build_vharness(ghc, work):
    srcs = [Path(__file__)] + [W / n for n in LIB]
    if fresh(VHARNESS, srcs): return
    VHARNESS.parent.mkdir(parents=True, exist_ok=True); src = work / "VHarness.hs"; src.write_text(VHARNESS_HS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers".split() for x in ("-package", p)]
    r = run([ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, f"-i{W}", "-o", str(VHARNESS), "-outputdir", str(BUILD / "vobj"), str(src)], 900)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
WCHECK_HS = "module Main (main) where\nimport WasmGcWasiDriver (wasiCliMemoryPages, wasiImportModule, wasiImportNames)\nmain :: IO ()\nmain = mapM_ putStrLn (wasiImportModule : show wasiCliMemoryPages : wasiImportNames)\n"
def build_wcheck(ghc, work):  # compile owned WasmGcWasiDriver -Wall -Werror, reusing driver objects
    srcs = [W / "WasmGcWasiDriver.hs", W / "WasmGcBinaryWriter.hs"]
    if fresh(WCHECK, srcs): return
    src = work / "WasiCheck.hs"; src.write_text(WCHECK_HS, encoding="utf-8")
    incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc", "driver", "plan")]
    pkgs = [x for p in "ghc ghc-boot base bytestring containers directory filepath process unix array".split() for x in ("-package", p)]
    r = run([ghc, "--make", "-O0", *FLAGS, "-j2", "-threaded", "-rtsopts", *pkgs] + [f"-i{d}" for d in incs] + ["-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(WCHECK)], 1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
def cabal_build(work):
    cabal = shutil.which("cabal"); assert cabal, "cabal not on PATH"
    src = work / "cabal-src"; src.mkdir(parents=True, exist_ok=True)
    for n in LIB: shutil.copy(W / n, src / n)
    (src / "w280s9b.cabal").write_text("cabal-version: 3.0\nname: w280s9b\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
      "library\n  exposed-modules: WasmGcAst, WasmGcLeb128, WasmGcVerifier, WasmGcBinaryWriter\n  hs-source-dirs: .\n"
      "  ghc-options: " + " ".join(FLAGS) + "\n  build-depends: base, bytestring, containers\n  default-language: Haskell2010\n", encoding="utf-8")
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    r = subprocess.run([cabal, "build", "lib:w280s9b", f"--builddir={work / 'cabal-dist'}"], capture_output=True, text=True, cwd=str(src), timeout=900, env=env)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
def spans(data):  # canonical (id, payload-length) walk, mirroring sectionSpansB278 framing
    assert data[:4] == b"\x00asm"; off = 8; out = []
    while off < len(data):
        sid = data[off]; off += 1; ln = 0; shift = 0; start = off
        while True:
            b = data[off]; off += 1; ln |= (b & 0x7F) << shift; shift += 7
            if b < 0x80: break
        out.append((sid, ln, off - start)); off += ln
    assert off == len(data)
    ids = [s for s, _, _ in out]
    assert ids == sorted(ids, key=lambda s: (s == 0, s)) and len([s for s in ids if s]) == len(set(s for s in ids if s))
    return [(s, l) for s, l, _ in out]
def vh(path):
    r = run([str(VHARNESS), str(path)], 300); assert r.returncode == 0, r.stderr[-2000:]
    lines = r.stdout.splitlines(); return lines[0], lines[1]
class W280S9bWasmGcWasiExitTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = ghc_bin(); cls.wm = wasmtime_bin(); build_driver(cls.ghc)
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280-s9b-"); cls.work = Path(cls.tmp.name)
        build_vharness(cls.ghc, cls.work); build_wcheck(cls.ghc, cls.work); cabal_build(cls.work)
        cls.libdir = run([cls.ghc, "--print-libdir"], 60).stdout.strip()
        cls.progs = {}
        for name, body in PROGS.items():
            res = {}
            for tag in ("a", "b"):
                d = cls.work / f"{name}-{tag}"; d.mkdir(parents=True)
                (d / "T.hs").write_text(P(body), encoding="utf-8"); wasm = d / "prog.wasm"
                drive = run([str(BIN), "--ghc-libdir", cls.libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link", str(d / "T.hs")], 600)
                res[tag] = (drive, wasm)
                if tag == "a" and drive.returncode == 0:
                    nb = run([cls.ghc, "-O0", "-main-is", "T", str(d / "T.hs"), "-o", str(d / "native")], 600)
                    res["native"] = run([str(d / "native")], 120) if nb.returncode == 0 else nb
                    if cls.wm:
                        comp = run([cls.wm, "compile", *FEATS, "-o", str(d / "prog.cwasm"), str(wasm)], 300)
                        res["wasmtime"] = run([cls.wm, "run", *FEATS, str(wasm)], 120) if comp.returncode == 0 else comp
            cls.progs[name] = res
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def test_1_regression_exit_and_stdout_match_native(self):
        for name in ("out", "exit3", "exitok", "exitfail"):
            p = self.progs[name]
            self.assertEqual(p["a"][0].returncode, 0, (name, p["a"][0].stdout + p["a"][0].stderr)[-2000:])
            if self.wm:
                self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout, p["wasmtime"].stderr),
                                 (p["native"].returncode, p["native"].stdout, p["native"].stderr), name)
        out = self.progs["exit3"]
        self.assertEqual(out["native"].returncode, 3); self.assertEqual(out["native"].stdout, "bye\n")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        wc = run([str(WCHECK)], 60); self.assertEqual(wc.returncode, 0)
        self.assertIn("wasi_snapshot_preview1", wc.stdout); self.assertIn("proc_exit", wc.stdout)
    def test_2_positive_verifier_and_bit_identical_sections(self):
        for name in ("out", "exit3", "exitok", "exitfail"):
            p = self.progs[name]; a = p["a"][1].read_bytes(); b = p["b"][1].read_bytes()
            self.assertEqual(hashlib.sha256(a).hexdigest(), hashlib.sha256(b).hexdigest(), name)
            self.assertEqual(a, b, name); self.assertEqual(spans(a), spans(b), name); self.assertGreater(len(spans(a)), 3)
            self.assertEqual(vh(p["a"][1])[0], "Right ok", name)
            self.assertEqual(vh(p["a"][1]), vh(p["b"][1]), name)
    def test_3_negative_fail_closed(self):
        p = self.progs["negstdin"]; self.assertNotEqual(p["a"][0].returncode, 0)
        self.assertIn("stdout or stderr", p["a"][0].stdout + p["a"][0].stderr)
        good = self.progs["out"]["a"][1].read_bytes(); trunc = self.work / "trunc.wasm"; trunc.write_bytes(good[:len(good) // 2])
        self.assertTrue(vh(trunc)[0].startswith("Left verify-wasmgc: "))
        bad = self.work / "bad.wasm"; bad.write_bytes(b"\x00bad" + good[4:])
        self.assertIn("bad magic", vh(bad)[0])
        if self.wm: self.assertNotEqual(run([self.wm, "compile", *FEATS, "-o", str(self.work / "t.cwasm"), str(trunc)], 300).returncode, 0)
if __name__ == "__main__":
    unittest.main()
