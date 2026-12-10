#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s6b: WASI stdout/stderr/exitCode + multi-CAF init.
Regression: putStr/hPutStr/hPutStrLn/exitWith/exitSuccess refused as
unknown functions, exitFailure trapped (rc 134, recursive loop via
a mis-indexed call) instead of exiting 1, no _start command entry
(plain `wasmtime run` was a no-op), and top-level String CAF thunks
refused on unpackCString#. Positive: real .hs -> StgToMstg ->
MstgToWasmGc -> .wasm matches native (rc/stdout/stderr) under
wasmtime via _start. Negative: writing to stdin refuses, printing
Bool refuses, truncated .wasm rejected."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w274-s6b"
if Path("/usr/bin/clang").is_file(): os.environ["PATH"] = "/usr/bin:/bin:" + os.environ.get("PATH", "")
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs", "WasmGcWasiDriver.hs"]
def P(body, extra=""):
    return "module T where\nimport System.IO\nimport System.Exit\n" + extra + "main = " + body + "\n"
PROGS = {
    "out": P('putStr "hi-\\n"'),
    "err": P('hPutStrLn stderr "oops"'),
    "hout": P('hPutStr stdout "plain"'),
    "exit3": P('putStrLn "bye" >> exitWith (ExitFailure 3)'),
    "exitok": P('putStrLn "ok" >> exitWith ExitSuccess'),
    "exitfail": P('putStrLn "x" >> exitFailure'),
    "exitsucc": P('putStrLn "ok" >> exitSuccess'),
    "cafint": P("print (cafC + cafA + cafB)\n",
                "cafA :: Int\ncafA = 40\ncafB :: Int\ncafB = 2\ncafC :: Int\ncafC = cafA + cafB\n"),
    "cafstr": P("putStrLn (s1 ++ s2 ++ s1)\n", 's1 :: String\ns1 = "AA"\ns2 :: String\ns2 = "BB"\n'),
    "cafstdout": P('putStrLn s1 >> exitWith code\n', 's1 :: String\ns1 = "caf"\ncode :: ExitCode\ncode = ExitFailure 5\n'),
    "negstdin": P('hPutStrLn stdin "x"'),
    "negbool": P("print True"),
}
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def pinned_ghc():
    cands = [Path(shutil.os.environ["PINNED_GHC"])] if "PINNED_GHC" in shutil.os.environ else []
    cands += sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    if shutil.which("ghc"): cands.append(Path(shutil.which("ghc")))
    for cand in cands:
        if cand.is_file() and "9.14" in run([str(cand), "--version"], 60).stdout: return str(cand)
    raise AssertionError("pinned GHC 9.14 not found")
def wasmtime():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    for cand in sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")): return str(cand)
    raise AssertionError("wasmtime not found")
def wasm_tools():
    hits = sorted(Path("/nix/store").glob("*wasm-tools*/bin/wasm-tools"))
    return str(hits[0]) if hits else shutil.which("wasm-tools")
def build_driver(ghc):
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    srcs = [ROOT / "native-hs/mstg/StgMultiTargetDriver.hs"] + [WASMGC / m for m in VMOD]
    if BIN.is_file() and BIN.stat().st_mtime >= max(p.stat().st_mtime for p in srcs): return
    incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc", "driver", "plan")]
    pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j2", "-threaded", "-rtsopts"] + [x for p in pkgs for x in ("-package", p)] + [f"-i{d}" for d in incs] + ["-main-is", "Main", str(srcs[0]), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
FEATS = ["-W", "gc=y,function-references=y,tail-call=y"]
def drive_run(ghc, wm, tmp, name, src):
    d = tmp / name; d.mkdir(parents=True, exist_ok=True); (d / "T.hs").write_text(src, encoding="utf-8")
    libdir = run([ghc, "--print-libdir"], 60).stdout.strip(); wasm = d / "prog.wasm"
    drive = run([str(BIN), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link", str(d / "T.hs")], timeout=600)
    out = {"drive": drive, "wasm": wasm, "dir": d}
    if drive.returncode == 0:
        nb = run([ghc, "-O0", "-main-is", "T", str(d / "T.hs"), "-o", str(d / "native")], timeout=600)
        out["native"] = run([str(d / "native")], 120) if nb.returncode == 0 else nb
        comp = run([wm, "compile", *FEATS, "-o", str(d / "prog.cwasm"), str(wasm)], timeout=300)
        out["compile"] = comp
        out["wasmtime"] = run([wm, "run", *FEATS, str(wasm)], timeout=120) if comp.returncode == 0 else comp
        out["invoke"] = run([wm, "run", *FEATS, "--invoke", "main", str(wasm)], timeout=120) if comp.returncode == 0 else comp
    return out
class W274S6bWasmGcWasiIoTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); build_driver(cls.ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s6b-"))
        cls.progs = {n: drive_run(cls.ghc, cls.wm, cls.tmp, n, s) for n, s in PROGS.items()}
    def test_regression_wasi_lanes_and_cafs(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("proc_exit", '"_start"', "isExitWithIdent", "isHPutStrLnIdent", "isPutStrIdent", "collectAddrLitsItem", "specsForDecls", "usesExitBuiltins"):
            self.assertIn(needle, src)
        for name in ("out", "err", "exit3", "exitfail", "cafint", "cafstr", "cafstdout"):
            p = self.progs[name]
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        wt = wasm_tools()
        if wt:
            printed = run([wt, "print", str(self.progs["exit3"]["wasm"])], 120).stdout
            self.assertIn('"proc_exit"', printed); self.assertIn('(export "_start"', printed)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_wasmtime_matches_native(self):
        for name in ("out", "err", "hout", "exit3", "exitok", "exitfail", "exitsucc", "cafint", "cafstr", "cafstdout"):
            p = self.progs[name]
            self.assertEqual(p["compile"].returncode, 0, (name, p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout, p["wasmtime"].stderr),
                             (p["native"].returncode, p["native"].stdout, p["native"].stderr), name)
            # --invoke main agrees on the exit code; output gains the
            # dummy i64 result only when no proc_exit fired.
            self.assertEqual(p["invoke"].returncode, p["native"].returncode, name)
    def test_negative_fail_closed(self):
        p = self.progs["negstdin"]
        self.assertNotEqual(p["drive"].returncode, 0)
        self.assertIn("stdout or stderr", p["drive"].stdout + p["drive"].stderr)
        p = self.progs["negbool"]
        self.assertNotEqual(p["drive"].returncode, 0)
        good = self.progs["out"]["wasm"].read_bytes(); trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[:len(good)//2])
        self.assertNotEqual(run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "trunc.cwasm"), str(trunc)], timeout=300).returncode, 0)
if __name__ == "__main__":
    unittest.main()
