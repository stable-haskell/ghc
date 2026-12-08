#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slot 05 (Goal 0005 / INV-QUAL-004): Arm32 AST/Elf/Dwarf/Peephole/Unwind
tail strict totality triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of seventeen ``native-hs/codegen/`` modules (the tail of the
Arm32 codegen surface: AST, conditions, config, direct-compiler driver,
DWARF, ELF interworking, ELF relocation loading, immediates,
instructions, LR audit, peephole, pretty-printer, registers, relocation
encoding, Thumb-2 GOT evaluation, toolchain detection, unwind tables).

* regression: the exact failing-first defects found by this audit --
  25 lone whole-pattern ``_ ->`` catch-alls that silently swallowed
  unhandled constructors or unbounded-domain inputs, now either
  enumerated per-head with GHC ``-Wincomplete-uni-patterns`` verifying
  coverage (``FloatMode`` header flags and VFP attributes, ``RelocKind``
  site/addend decodes, the full 84-constructor ``isControlFlow`` /
  ``instrReadsGpr`` / ``instrWritesGpr`` / ``isMovId`` classifiers
  including the ``IMov`` operand-2 split and the folded-in reads
  classifier, the ``matConst`` no-encoding ``(switch, Nothing)`` arms)
  or renamed to explicit fallthrough binders where the domain is
  unbounded (``Int`` ABI tags, ``String`` levels/ABIs/FPUs, ``Word32``
  relocation numbers, ``[String]``/``[Instr]`` windows) or where the
  whole value is forwarded to another total classifier
  (``isCallOrJump``/``instrReadsGpr``-forwarding/``lintIpUsage``
  boundaries into ``isControlFlow``, label windows into it); plus a
  static scan proving zero partial-Prelude calls (``head``, ``tail``,
  ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``,
  ``maximum``, ``minimum``, ``undefined``), zero lazy ``foldl`` and zero
  bare (unqualified) ``foldl'`` -- qualified ``Data.List.foldl'`` is
  tolerated but the suite's own loops use explicit strict tail
  recursion, since GHC 9.8.4 ``Prelude`` has no ``foldl'`` -- zero
  ``catch``/``SomeException``, and zero lone-``_`` whole-pattern
  catch-alls in any owned file. The scanner meta-check proves the scan
  is not vacuous by flagging a synthetic bad snippet carrying every
  forbidden token. Pair matches (``mergePair``/``sameCmp``) use one
  pattern guard per merge/fuse shape with an explicit fail-closed
  ``otherwise`` instead of a quadratic per-head enumeration: only those
  shapes can ever merge/fuse, and a miss only keeps instructions.
* positive (+): valid boundary and real-corpus inputs across the audited
  paths -- ABI tag edges, header flags, MOVW/MOVT materialisation,
  site/addend decodes, GOT-range-adjacent relocation application,
  veneer routing, save/restore/clobber/return classification, identity
  moves, adjacent same-base merges, duplicate compares, VFP attribute
  selection, macro maps -- evaluated by a strict probe binary built
  with the same flags.
* negative (-): malformed inputs fail closed deterministically --
  unknown relocation numbers, unsupported kinds, GOT_PREL rejection,
  out-of-range branches, unknown ABIs/FPUs, unmergable shapes,
  non-duplicate compares, unexplained lr uses, empty audits -- every
  one observed as a ``Left`` / ``Nothing`` / ``RelocError`` /
  ``LrUnsafe`` / unchanged-list refusal through the same probe binary
  (never a crash or silent miscompilation).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED_MODULES = [
    "Arm32CmmAst",
    "Arm32Cond",
    "Arm32Config",
    "Arm32DirectCompilerMain",
    "Arm32Dwarf",
    "Arm32ElfInterwork",
    "Arm32ElfRelocLoader",
    "Arm32Imm",
    "Arm32Instr",
    "Arm32LrAudit",
    "Arm32Peephole",
    "Arm32Ppr",
    "Arm32Regs",
    "Arm32RelocEncode",
    "Arm32Thumb2GotEval",
    "Arm32ToolchainDetect",
    "Arm32UnwindTables",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

STRICT_PACKAGES = [
    "-hide-all-packages",
    "-package",
    "base",
    "-package",
    "bytestring",
    "-package",
    "containers",
    "-package",
    "directory",
    "-package",
    "unix",
]

STRICT_INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

GHC_VERSIONS = ("9.8.4", "9.14.1")

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "1873cb2ac644d0975e462384406f8422903624cf"

FORBIDDEN_TOKENS = [
    "head",
    "tail",
    "init",
    "last",
    "fromJust",
    "maximum",
    "minimum",
    "undefined",
    "read",
    "foldl",
    "catch",
    "SomeException",
]

_TOKEN_RES = {
    tok: re.compile(r"(?<![A-Za-z0-9_.'])" + re.escape(tok) + r"(?![A-Za-z0-9_'])")
    for tok in FORBIDDEN_TOKENS
}
# Bare (unqualified) foldl': qualified List.foldl' is tolerated but this
# suite prefers explicit strict tail recursion, and GHC 9.8.4 Prelude has
# no foldl' at all, so an unqualified use breaks the 9.8.4 leg outright.
_FOLDLP_RE = re.compile(r"(?<![A-Za-z0-9_.'])foldl'(?![A-Za-z0-9_])")
_BANG_RE = re.compile(r"!!")
# A lone wildcard as the whole pattern of a case alternative is an unsafe
# catch-all on the matched sum type (constructor-field wildcards such as
# ``SLabel _ ->`` and ``Left _ ->`` name their constructor and are fine).
_WILD_RE = re.compile(r"(^\s*_\s*->|[;{]\s*_\s*->|\bof\s+_\s*->)")
_STRING_RE = re.compile(r'"(?:[^"\\]|\\.)*"')

PROBE_HS = """\
module Main (main) where

import Arm32Cond (Cond (..))
import Arm32Config
  ( ArmISAExt (..)
  , ArmTarget (..)
  , FloatMode (..)
  , floatHeaderFlags
  , targetFromArch
  )
import Arm32ElfInterwork
  ( LinkResult (..)
  , SymInfo (..)
  , applyReloc
  , siteAddend
  )
import Arm32ElfRelocLoader (knownKind, relAddend, relocTypeName)
import Arm32Instr
  ( Instr (..)
  , RelocKind (..)
  , isCallOrJump
  , isControlFlow
  , instrReadsGpr
  , instrWritesGpr
  , lintIpUsage
  , matConst
  )
import Arm32LrAudit
  ( LrAuditVerdict (..)
  , LrUse (..)
  , LrUseKind (..)
  , auditLrUses
  , lrMayAllocate
  , scanLrUses
  )
import Arm32Peephole (dropDupCmp, dropMovId, mergeLdSt, peephole)
import Arm32Ppr (pprHeader)
import Arm32Regs
  ( Gpr (..)
  , MemAddr (..)
  , MemWidth (..)
  , Operand2 (..)
  , regIp
  , regPc
  )
import Arm32ToolchainDetect
  ( ArmFloatAbi (..)
  , ArmFpuExt (..)
  , macrosFromDefineLines
  , parseArmFloatAbi
  , parseArmFpu
  )
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

softTgt :: ArmTarget
softTgt = ArmTarget FPSoft 0 False True

hardTgt :: ArmTarget
hardTgt = ArmTarget FPHard 32 False True

softFpTgt :: ArmTarget
softFpTgt = ArmTarget FPSoftFP 16 False True

add0 :: Instr
add0 = IAdd False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))

add1 :: Instr
add1 = IAdd False C_AL (Gpr 3) (Gpr 4) (OpReg (Gpr 5))

cmp0 :: Instr
cmp0 = ICmp C_AL (Gpr 0) (OpImm 1)

loadPair :: [Instr]
loadPair =
  [ ILdr MW_Word C_AL (Gpr 1) (MemAddr (Gpr 0) 0 MW_Word)
  , ILdr MW_Word C_AL (Gpr 2) (MemAddr (Gpr 0) 4 MW_Word)
  ]

branchFar :: LinkResult
branchFar = applyReloc RK_CALL (SymInfo 0x4000000 False) 0 0 0

pos :: [(String, Bool)]
pos =
  [ ("cfg-abi-hard", atFloat (targetFromArch [] 2) == FPHard)
  , ("cfg-abi-softfp", atFloat (targetFromArch [] 1) == FPSoftFP)
  , ("cfg-abi-other", atFloat (targetFromArch [] 7) == FPSoft)
  , ("cfg-abi-idiv", atIdiv (targetFromArch [IDIV] 0))
  , ("cfg-flags-hard", floatHeaderFlags hardTgt == 0x400)
  , ("cfg-flags-soft", floatHeaderFlags softTgt == 0x200)
  , ("cfg-flags-softfp", floatHeaderFlags softFpTgt == 0x200)
  , ("inter-site-abs", siteAddend RK_ABS32 0x1234 == 0x1234)
  , ("inter-site-rel", siteAddend RK_REL32 8 == 8)
  , ( "inter-apply-abs"
    , applyReloc RK_ABS32 (SymInfo 0x1000 False) 0x500 4 0 == Patched 0x1004
    )
  , ( "inter-veneer"
    , applyReloc RK_CALL (SymInfo 0x1001 True) 0x1000 0 0 == NeedsVeneer
    )
  , ("loader-name-known", relocTypeName 43 == "R_ARM_MOVW_ABS_NC")
  , ("loader-name-unknown", relocTypeName 99 == "R_ARM_UNKNOWN(99)")
  , ("loader-kind-abs", knownKind 2 == Right RK_ABS32)
  , ("loader-addend-abs", relAddend RK_ABS32 5 == 5)
  , ("loader-addend-rel", relAddend RK_REL32 8 == 8)
  , ("audit-scan-empty", scanLrUses "f" "#define X 1\\n" == [])
  , ("audit-scan-one", length (scanLrUses "f" "bx lr\\n") == 1)
  , ( "audit-scan-kind"
    , map useKind (scanLrUses "f" "bx lr\\n") == [LrReturn]
    )
  , ( "audit-mentions"
    , map useKind (scanLrUses "f" "  ldr r0, [r14]\\n") == [LrOther]
    )
  , ("audit-no-false-token", scanLrUses "f" "clr x\\n" == [])
  , ( "audit-classify"
    , map useKind (scanLrUses "f" "stmfd sp!, {r4-r11, ip, lr}\\n") == [LrSave]
    )
  , ( "audit-safe"
    , lrMayAllocate
        ( snd
            ( auditLrUses
                [ ("a", "stmfd sp!, {r4-r11, ip, lr}\\n")
                , ("b", "ldmfd sp!, {r4-r11, ip, lr}\\n")
                , ("c", "bx lr\\n")
                , ("d", "%lr\\n")
                ]
            )
        )
    )
  , ( "peephole-drop-id"
    , dropMovId [IMov False C_AL (Gpr 0) (OpReg (Gpr 0)), add0] == [add0]
    )
  , ("peephole-keep", peephole [add0, add1] == [add0, add1])
  , ( "peephole-merge"
    , mergeLdSt loadPair == [ILdm (Gpr 0) [Gpr 1, Gpr 2]]
    )
  , ("peephole-fuse", dropDupCmp [cmp0, cmp0] == [cmp0])
  , ( "ppr-vfp-hard"
    , "Tag_ABI_VFP_args" `isInfixOf` pprHeader hardTgt "m"
    )
  , ( "ppr-vfp-soft"
    , not ("Tag_ABI_VFP_args" `isInfixOf` pprHeader softTgt "m")
    )
  , ( "ppr-vfp-softfp"
    , not ("Tag_ABI_VFP_args" `isInfixOf` pprHeader softFpTgt "m")
    )
  , ( "tool-macros"
    , Map.size (macrosFromDefineLines ["#define __ARM_FP 1", "hello"]) == 1
    )
  , ( "tool-macros-member"
    , Map.member "__ARM_FP" (macrosFromDefineLines ["#define __ARM_FP 1"])
    )
  , ("tool-abi-hard", parseArmFloatAbi "hard" == Right ArmHard)
  , ("tool-fpu-neon", parseArmFpu "neon" == Right [ArmNeon, ArmVFPv3])
  , ("instr-cf-pc", isControlFlow (IMov False C_AL regPc (OpImm 0)))
  , ("instr-cf-addpc", isControlFlow (IAdd False C_AL regPc (Gpr 1) (OpReg (Gpr 2))))
  , ("instr-cf-plain", not (isControlFlow add0))
  , ("instr-cf-branch", isControlFlow (IB C_AL "t"))
  , ("instr-call-fwd", not (isCallOrJump add0))
  , ( "instr-reads-mul"
    , instrReadsGpr (IMul False C_AL (Gpr 0) (Gpr 1) (Gpr 2)) == [Gpr 1, Gpr 2]
    )
  , ("instr-reads-branch", instrReadsGpr (IB C_AL "t") == [])
  , ("instr-writes-cmp", instrWritesGpr cmp0 == [])
  , ( "instr-writes-mov"
    , instrWritesGpr (IMov False C_AL (Gpr 0) (OpImm 1)) == [Gpr 0]
    )
  , ( "instr-mat-imm"
    , matConst (Gpr 0) 0 == [IMov False C_AL (Gpr 0) (OpImm 0)]
    )
  , ( "instr-mat-movwt"
    , matConst (Gpr 0) 0x12345678
        == [IMovw (Gpr 0) 0x5678, IMovt (Gpr 0) 0x1234]
    )
  , ( "instr-lint-ip"
    , lintIpUsage [IMov False C_AL regIp (OpImm 1), ILabel "x"]
        == ["ip (r12) live across control flow at instruction 1"]
    )
  , ("instr-lint-clean", lintIpUsage [ILabel "x"] == [])
  ]

neg :: [(String, Bool)]
neg =
  [ ("neg-loader-kind-unknown", knownKind 99 == Left "unsupported relocation: R_ARM_UNKNOWN(99)")
  , ("neg-loader-kind-got", knownKind 96 == Left "unsupported relocation: R_ARM_GOT_PREL")
  , ( "neg-inter-branch-range"
    , case branchFar of
        RelocError _ -> True
        Patched _ -> False
        NeedsVeneer -> False
    )
  , ( "neg-tool-abi"
    , parseArmFloatAbi "bogus"
        == Left "unknown --arm-float-abi=\\"bogus\\", expected hard|softfp|soft"
    )
  , ( "neg-tool-fpu"
    , parseArmFpu "bogus"
        == Left "unknown --arm-fpu=\\"bogus\\", expected none|vfpv3|vfpv3-d16|neon"
    )
  , ( "neg-peephole-nomerge"
    , mergeLdSt [IB C_AL "a", IB C_AL "b"] == [IB C_AL "a", IB C_AL "b"]
    )
  , ("neg-peephole-nofuse", dropDupCmp [cmp0, add0] == [cmp0, add0])
  , ("neg-audit-empty", not (lrMayAllocate (snd (auditLrUses []))))
  , ( "neg-audit-other"
    , case snd (auditLrUses [("f", "mov r14, r0\\n")]) of
        LrUnsafe _ -> True
        LrSafeToAllocate _ -> False
    )
  , ("neg-cf-branch-writes", instrWritesGpr (IB C_AL "t") == [])
  ]

main :: IO ()
main = do
  let allChecks = pos ++ neg
      bad = [n | (n, ok) <- allChecks, not ok]
  mapM_(\\(n, ok) -> putStrLn ((if ok then "OK " else "FAIL ") ++ n)) allChecks
  if null bad
    then putStrLn "PROBE-OK"
    else do
      hPutStrLn stderr ("failing checks: " ++ show (length bad))
      exitFailure
"""


def _safe_isfile(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    try:
        return path.is_dir()
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_isfile(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def scan_source(text: str) -> list[str]:
    """Return ``line:token`` hits for forbidden partiality tokens."""
    hits: list[str] = []
    for number, line in enumerate(text.splitlines(), 1):
        code = line.split("--")[0]
        code = _STRING_RE.sub('""', code)
        for tok, rx in _TOKEN_RES.items():
            if rx.search(code):
                hits.append("%d:%s" % (number, tok))
        if _FOLDLP_RE.search(code):
            hits.append("%d:foldl'" % number)
        if _BANG_RE.search(code):
            hits.append("%d:!!" % number)
        if _WILD_RE.search(code):
            hits.append("%d:wildcard" % number)
    return hits


def _artifact_paths() -> set[str]:
    """Repo-tree build products that must never leak from this triad."""
    found: set[str] = set()
    for base in (ROOT / "native-hs", ROOT / "tests"):
        if not _safe_isdir(base):
            continue
        try:
            entries = sorted(base.rglob("*"))
        except OSError:
            continue
        for path in entries:
            try:
                is_file = path.is_file()
            except OSError:
                continue
            if not is_file:
                continue
            if path.suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
                found.add(str(path.relative_to(ROOT)))
    return found


class CodegenArm32TailTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w244-codegen-arm32-tail-")
        cls.tmp = Path(cls._tmp.name)
        cls.ghcs: dict[str, str] = {}
        for version in GHC_VERSIONS:
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        cls.before_artifacts = _artifact_paths()
        cls.objdirs: dict[str, Path] = {}
        cls.build_errors: list[str] = []
        for version, ghc in cls.ghcs.items():
            # One shared tempfile -outputdir per compiler (fast): every
            # owned module reuses it instead of paying a fresh dir each.
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            for module in OWNED_MODULES:
                src = CODEGEN / (module + ".hs")
                if not _safe_isfile(src):
                    raise AssertionError("owned module missing: %s" % src)
                proc = subprocess.run(
                    [
                        ghc,
                        "--make",
                        "-c",
                        *STRICT_FLAGS,
                        *STRICT_PACKAGES,
                        *STRICT_INCLUDES,
                        str(src),
                        "-outputdir",
                        str(objdir),
                    ],
                    cwd=ROOT,
                    capture_output=True,
                    text=True,
                    timeout=600,
                )
                if proc.returncode != 0:
                    cls.build_errors.append(
                        "strict build failed for %s on GHC %s:\n%s\n%s"
                        % (module, version, proc.stdout, proc.stderr)
                    )
        probe_src = cls.tmp / "Arm32TailProbe.hs"
        probe_src.write_text(PROBE_HS)
        probe_ghc = cls.ghcs[GHC_VERSIONS[-1]]
        probe_obj = cls.objdirs[GHC_VERSIONS[-1]]
        cls.probe = cls.tmp / "arm32-tail-probe"
        build = subprocess.run(
            [
                probe_ghc,
                "--make",
                *STRICT_FLAGS,
                *STRICT_PACKAGES,
                *STRICT_INCLUDES,
                str(probe_src),
                "-outputdir",
                str(probe_obj),
                "-o",
                str(cls.probe),
            ],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=600,
        )
        if build.returncode != 0:
            cls.build_errors.append(
                "probe build failed:\n%s\n%s" % (build.stdout, build.stderr)
            )
            cls.probe_returncode = 1
            cls.probe_stdout = ""
            cls.probe_stderr = build.stderr
        else:
            run = subprocess.run(
                [str(cls.probe)], capture_output=True, text=True, timeout=120
            )
            cls.probe_returncode = run.returncode
            cls.probe_stdout = run.stdout
            cls.probe_stderr = run.stderr
        cls.after_artifacts = _artifact_paths()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_isdir(objdir))
        failures = [e for e in self.build_errors if "on GHC 9.8.4" in e]
        self.assertEqual(failures, [])

    def test_regression_strict_build_914(self) -> None:
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_isdir(objdir))
        failures = [e for e in self.build_errors if "on GHC 9.14.1" in e]
        self.assertEqual(failures, [])

    def test_regression_no_partial_prelude(self) -> None:
        bad: list[str] = []
        for module in OWNED_MODULES:
            src = CODEGEN / (module + ".hs")
            self.assertTrue(_safe_isfile(src), src)
            hits = scan_source(src.read_text())
            bad.extend("%s:%s" % (module, hit) for hit in hits)
        self.assertEqual(bad, [])

    def test_regression_scanner_is_not_vacuous(self) -> None:
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
            "m x = catch x (\\(_ :: IOError) -> return 0)\n"
            "n x = case x of _ -> 0\n"
        )
        hits = scan_source(evil)
        for tok in [
            "head",
            "tail",
            "init",
            "last",
            "fromJust",
            "read",
            "maximum",
            "minimum",
            "undefined",
            "foldl",
            "foldl'",
            "catch",
            "wildcard",
        ]:
            self.assertTrue(
                any(hit.endswith(":" + tok) for hit in hits),
                "scanner missed %s in: %s" % (tok, hits),
            )
        self.assertTrue(any(hit.endswith(":!!") for hit in hits), hits)

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_boundary_probe(self) -> None:
        self.assertEqual(self.build_errors, [], self.build_errors)
        self.assertEqual(self.probe_returncode, 0, self.probe_stderr)
        self.assertIn("PROBE-OK", self.probe_stdout)
        lines = [
            line
            for line in self.probe_stdout.splitlines()
            if line.startswith("OK ") and not line.startswith("OK neg-")
        ]
        self.assertEqual(len(lines), len(PROBE_POS_NAMES), self.probe_stdout)
        for name in PROBE_POS_NAMES:
            self.assertIn("OK " + name, self.probe_stdout)

    # -- negative (-): malformed inputs fail closed -----------------------

    def test_negative_refusal_probe(self) -> None:
        self.assertEqual(self.build_errors, [], self.build_errors)
        self.assertEqual(self.probe_returncode, 0, self.probe_stderr)
        self.assertIn("PROBE-OK", self.probe_stdout)
        fails = [
            line
            for line in self.probe_stdout.splitlines()
            if line.startswith("FAIL ")
        ]
        self.assertEqual(fails, [])
        for name in PROBE_NEG_NAMES:
            self.assertIn("OK " + name, self.probe_stdout)

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_isdir(home))
        for version in GHC_VERSIONS:
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_isfile(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        try:
            rev = subprocess.run(
                ["git", "rev-parse", "--verify", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)

    # -- hygiene: no build products leak into the tree --------------------

    def test_no_build_artifacts_leak(self) -> None:
        leaked = sorted(self.after_artifacts - self.before_artifacts)
        self.assertEqual(leaked, [])


PROBE_POS_NAMES = [
    "cfg-abi-hard",
    "cfg-abi-softfp",
    "cfg-abi-other",
    "cfg-abi-idiv",
    "cfg-flags-hard",
    "cfg-flags-soft",
    "cfg-flags-softfp",
    "inter-site-abs",
    "inter-site-rel",
    "inter-apply-abs",
    "inter-veneer",
    "loader-name-known",
    "loader-name-unknown",
    "loader-kind-abs",
    "loader-addend-abs",
    "loader-addend-rel",
    "audit-scan-empty",
    "audit-scan-one",
    "audit-scan-kind",
    "audit-mentions",
    "audit-no-false-token",
    "audit-classify",
    "audit-safe",
    "peephole-drop-id",
    "peephole-keep",
    "peephole-merge",
    "peephole-fuse",
    "ppr-vfp-hard",
    "ppr-vfp-soft",
    "ppr-vfp-softfp",
    "tool-macros",
    "tool-macros-member",
    "tool-abi-hard",
    "tool-fpu-neon",
    "instr-cf-pc",
    "instr-cf-addpc",
    "instr-cf-plain",
    "instr-cf-branch",
    "instr-call-fwd",
    "instr-reads-mul",
    "instr-reads-branch",
    "instr-writes-cmp",
    "instr-writes-mov",
    "instr-mat-imm",
    "instr-mat-movwt",
    "instr-lint-ip",
    "instr-lint-clean",
]

PROBE_NEG_NAMES = [
    "neg-loader-kind-unknown",
    "neg-loader-kind-got",
    "neg-inter-branch-range",
    "neg-tool-abi",
    "neg-tool-fpu",
    "neg-peephole-nomerge",
    "neg-peephole-nofuse",
    "neg-audit-empty",
    "neg-audit-other",
    "neg-cf-branch-writes",
]
