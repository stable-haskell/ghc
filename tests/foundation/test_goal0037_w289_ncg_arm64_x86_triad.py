#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w289-g04): NCG Arm64/x86_64 register+frame lowering triad.
Regression: nextSlot/allocSlots derived the next user slot from Map sizes,
so a binder shadowing an existing one (insert replaces, size unchanged)
reissued a live slot -- 27 nested same-binder lets compiled on both
targets while aliasing slots. Allocation is now monotone in the highest
(Arm64) / lowest (x86) allocated offset, so deep shadow nesting refuses
'frame overflow' instead of aliasing.
Positive (+): shallow (3) and boundary (26) shadow nests compile on both
targets; both frame layouts, register tables, checked frame totals,
slot-offset runs and arg-reload plans validate; Java canary via
cached_javac runs.
Negative (-): escaping/misaligned/negative spills, duplicate/gapped slot
runs, out-of-file arg reloads, non-encodable frame totals (zero,
misaligned, imm12 overflow) and reserved-register scratch all refuse."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD, BIN, OBJ = ROOT / ".build/w289-g04", ROOT / ".build/w289-g04/harness", ROOT / ".build/w289-g04/obj"
OWNED = [ROOT / f"native-hs/codegen/{n}" for n in ("Arm64MstgCodegen.hs", "MstgToArm64Atoms.hs", "MstgToX86_64Atoms.hs")]
HARNESS = r'''
module Main (main) where
import CodeAtom (ArchABI (..))
import MstgAst
import Arm64MstgCodegen (checkA64Frame)
import MstgToArm64Atoms (compileMstgModule, checkArmFrame, checkArmFrameLayout, checkArmSpill, checkArmSlotOffsets, checkArmArgReload)
import MstgToX86_64Atoms (compileX86Module, checkX86Frame, checkX86FrameLayout, checkX86Spill, checkX86SlotOffsets, checkX86Scratch, checkX86RegTables)
import X86_64BinaryEncode (Reg (..))
gid :: String -> MstgIdent; gid n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing
nest :: (Integer -> MstgBinder) -> Int -> MstgExpr
nest bf n = go 1 (MLit (NumberLit "int" "0"))
  where go i acc | i > n = acc | otherwise = go (i + 1) (MLet False [MstgBind (bf (fromIntegral i)) (MSingleEntry (MLit (NumberLit "int" (show i))))] acc)
shadow, distinct :: Int -> MstgExpr
shadow n = nest (const (MstgBinder (localIdent "x" 7) [] Nothing)) n
distinct n = nest (\o -> MstgBinder (localIdent ("x" ++ show o) o) [] Nothing) n
modOf :: MstgExpr -> MstgModule
modOf body = MstgModule "test" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind (MstgBinder (gid "main") [] Nothing) (MClosure "" "" [] [] body Nothing Nothing)]]
flat :: String -> String; flat = take 140 . filter (/= '\n')
row :: Show a => String -> Either String a -> IO ()
row k (Left e) = putStrLn (k ++ "=Left " ++ flat e); row k (Right v) = putStrLn (k ++ "=Right " ++ flat (show v))
tag :: Either String a -> Either String String; tag = either Left (const (Right "ok"))
main :: IO ()
main = do
  row "arm-shadow27" (tag (compileMstgModule DarwinArm64 (modOf (shadow 27))))
  row "x86-shadow27" (tag (compileX86Module LinuxX86_64 (modOf (shadow 27))))
  row "arm-shadow26" (tag (compileMstgModule DarwinArm64 (modOf (shadow 26))))
  row "x86-shadow26" (tag (compileX86Module LinuxX86_64 (modOf (shadow 26))))
  row "arm-shadow3" (tag (compileMstgModule DarwinArm64 (modOf (shadow 3))))
  row "x86-distinct26" (tag (compileX86Module LinuxX86_64 (modOf (distinct 26))))
  row "arm-distinct27" (tag (compileMstgModule DarwinArm64 (modOf (distinct 27))))
  row "arm-layout" checkArmFrameLayout; row "x86-layout" checkX86FrameLayout
  row "arm-frame-total" checkArmFrame; row "x86-frame-total" checkX86Frame; row "x86-reg-tables" checkX86RegTables
  row "a64-frame-320" (checkA64Frame 320); row "a64-frame-48" (checkA64Frame 48)
  row "arm-slots-ok" (checkArmSlotOffsets "s" [80, 88, 96]); row "x86-slots-ok" (checkX86SlotOffsets "s" [-72, -80, -88])
  row "arm-reload-ok" (checkArmArgReload 0 8); row "arm-reload-ok2" (checkArmArgReload 24 7)
  row "arm-spill-esc" (checkArmSpill "s" 320); row "arm-spill-misalign" (checkArmSpill "s" 84); row "arm-spill-neg" (checkArmSpill "s" (-8))
  row "arm-slots-dup" (checkArmSlotOffsets "s" [80, 80]); row "arm-slots-gap" (checkArmSlotOffsets "s" [80, 96])
  row "arm-reload-9" (checkArmArgReload 0 9); row "arm-reload-x31" (checkArmArgReload 31 0); row "arm-reload-esc" (checkArmArgReload 28 4)
  row "a64-frame-zero" (checkA64Frame 0); row "a64-frame-misalign" (checkA64Frame 24); row "a64-frame-imm12" (checkA64Frame 4112)
  row "x86-spill-above" (checkX86Spill "s" 8); row "x86-spill-esc" (checkX86Spill "s" (-344)); row "x86-spill-misalign" (checkX86Spill "s" (-76))
  row "x86-slots-dup" (checkX86SlotOffsets "s" [-72, -72]); row "x86-slots-gap" (checkX86SlotOffsets "s" [-72, -88])
  row "x86-scratch-r15" (checkX86Scratch R15); row "x86-scratch-rbp" (checkX86Scratch RBP)
'''
CANARY = "public class FrameCanary { public static void main(String[] a) { int arm = 320 % 16, x86 = 336 % 16; System.out.println(\"CANARY arm=\" + arm + \" x86=\" + x86); } }"
DIRS = "mstg codegen clr declscc ghcd jstg llvm wasmgc driver".split(); INCS = [ROOT / "frontend/src"] + [ROOT / "native-hs" / d for d in DIRS]
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
def run(cmd, cwd, timeout=300): return subprocess.run(cmd, capture_output=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    h = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")); return os.environ.get("PINNED_GHC") or (h[-1] if h else shutil.which("ghc") or "")
def find_tool(name: str) -> str:
    h = sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}")); return h[-1] if h else shutil.which(name) or ""
def stamp() -> str: return hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
def build_harness(work: Path) -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp(): return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = work / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O0", *FLAGS, "-threaded", "-hide-all-packages", *PKGS,
                *[f"-i{d}" for d in INCS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr).decode(errors="replace")[-3000:]; (BUILD / "harness.sha256").write_text(stamp(), encoding="utf-8"); return BIN
class NcgFrameTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289g04-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work)
        pr = run([str(cls.bin)], cls.work, timeout=300); assert pr.returncode == 0, (pr.stdout + pr.stderr)
        cls.out = dict(line.split("=", 1) for line in pr.stdout.decode().splitlines() if "=" in line)
        cls.java, cls.javac = find_tool("java"), find_tool("javac"); assert cls.java and cls.javac, "Temurin 25 java/javac not found"
        canary = cls.work / "FrameCanary.java"; canary.write_text(CANARY, encoding="utf-8")
        cls.cdir = cached_javac([canary], javac_bin=cls.javac)
    def java_out(self) -> str:
        out = run([self.java, "-cp", str(self.cdir), "FrameCanary"], self.work, timeout=180)
        self.assertEqual(out.returncode, 0, (out.stdout + out.stderr)[-1000:]); return out.stdout.decode().strip()
    def test_1_regression_shadow_nesting_refuses(self) -> None:
        o = self.out
        for key in ("arm-shadow27", "x86-shadow27", "arm-distinct27"):
            self.assertTrue(o[key].startswith("Left "), (key, o[key])); self.assertIn("frame overflow", o[key], key)
    def test_2_positive_boundary_layouts_and_canary(self) -> None:
        o = self.out
        for key in ("arm-shadow26", "x86-shadow26", "arm-shadow3", "x86-distinct26", "arm-layout", "x86-layout",
                    "arm-frame-total", "x86-frame-total", "x86-reg-tables", "a64-frame-320", "a64-frame-48",
                    "arm-slots-ok", "x86-slots-ok", "arm-reload-ok", "arm-reload-ok2"):
            self.assertTrue(o[key].startswith("Right"), (key, o[key]))
        self.assertEqual(self.java_out(), "CANARY arm=0 x86=0")
    def test_3_negative_gates_refuse(self) -> None:
        o = self.out
        for key in ("arm-spill-esc", "arm-spill-misalign", "arm-spill-neg", "arm-slots-dup", "arm-slots-gap",
                    "arm-reload-9", "arm-reload-x31", "arm-reload-esc", "a64-frame-zero", "a64-frame-misalign",
                    "a64-frame-imm12", "x86-spill-above", "x86-spill-esc", "x86-spill-misalign",
                    "x86-slots-dup", "x86-slots-gap", "x86-scratch-r15", "x86-scratch-rbp"):
            self.assertTrue(o[key].startswith("Left "), (key, o[key]))
        self.assertIn("escapes the frame", o["arm-spill-esc"]); self.assertIn("escapes into X31", o["arm-reload-esc"])
        self.assertIn("imm12", o["a64-frame-imm12"]); self.assertIn("reserved register", o["x86-scratch-r15"])
        a64, arm, x86 = (p.read_text(encoding="utf-8") for p in OWNED)
        for sym in ("checkArmSlotOffsets", "checkArmArgReload", "checkA64Frame"): self.assertIn(sym, arm + a64)
        self.assertIn("checkX86SlotOffsets", x86); self.assertIn("usedSlots", x86)
        for text in (arm, x86, a64): self.assertNotIn('rawSystem "ghc"', text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
if __name__ == "__main__": unittest.main()
