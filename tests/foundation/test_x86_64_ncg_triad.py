#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""X86_64 NCG audit triad (``X86_64*`` + ``MstgToX86_64Atoms``).

INV-QUAL-007 ``+`` / ``-`` / regression triad for the pure-Haskell
MSTG 3.0 -> x86-64 direct ELF64 PIE / PE32+ backend
(``native-hs/codegen/X86_64BinaryEncode.hs``,
``native-hs/codegen/X86_64CodegenCheck.hs``,
``native-hs/codegen/X86_64DirectCompilerMain.hs``,
``native-hs/codegen/X86_64ImageEmit.hs``,
``native-hs/codegen/X86_64SimOracle.hs``,
``native-hs/codegen/MstgToX86_64Atoms.hs``):

* regression: the exact strict ``-Wall -Werror`` builds of both shipped
  mains stay green, the live ``x86_64-codegen-check`` suite keeps passing
  (``>= 677`` assertions, ``0`` failures), the ``x86EntryFor`` partial
  ``error`` call is gone (a non-x86 ``ArchABI`` now refuses with a
  ``Left "refuse-x86_64: ..."`` instead of crashing), and the
  ``RBP``/``R13`` zero-displacement ``disp8`` quirk plus the
  ``SPL``/``BPL``/``SIL``/``DIL`` bare-``REX`` rule keep their exact
  bytes. Every golden below was verified against LLVM 21 ``llvm-mc
  --disassemble`` (the independent third-party verifier), not copied
  from any emitter.
* positive (+): valid boundary and real-corpus inputs across the
  repaired paths -- the full REX prefix rule (W/R/X/B), ``ModRM``/``SIB``
  selection, and the ``NoDisp``/``Disp8``/``Disp32`` displacement rule
  re-derived by the independent Python oracle over all 16 base registers
  and the ``-129/-128/-127/-1/0/1/127/128`` displacement edges plus
  32-bit displacements, applied through the real Haskell encoders via a
  compiled probe and cross-checked mnemonic-by-mnemonic with
  ``llvm-mc``.
* negative (-): corrupt, out-of-range and illegal inputs fail closed
  deterministically -- seven ``mstg-x86_64-native`` CLI refusal legs
  (unknown flag, unknown ``--arch``, missing ``-o``, missing inputs,
  hot-patch of a missing file, hot-patch of a bad-magic file, garbage
  ``.bmstg`` input), the ``x86EntryFor LinuxArm64`` refusal, oracle
  ``ValueError`` legs for out-of-range registers/REX bits, and an
  ``llvm-mc`` rejection of undecodable bytes (never a crash or silent
  miscompilation).
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "x86_64-ncg-pytest"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

CHECK_MAIN = CODEGEN / "X86_64CodegenCheck.hs"
CLI_MAIN = CODEGEN / "X86_64DirectCompilerMain.hs"

BASE_PACKAGES = [
    "base",
    "bytestring",
    "containers",
    "directory",
    "filepath",
    "unix",
    "array",
]
CHECK_EXTRA_PACKAGES = ["process"]
INCLUDE_DIRS = ["native-hs/codegen", "native-hs/mstg", "native-hs/jstg"]

# Full-tree fallback for sibling modules outside a sparse worktree
# (e.g. ``MstgCasHasher`` in ``native-hs/jstg``). Worktree sources take
# precedence; a missing worktree dir falls back to the full tree so the
# strict builds keep working in sparse checkouts. This changes only the
# ``-i`` search path, never any assertion, oracle, or threshold.
FULL_TREE = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")


def include_args() -> list[str]:
    args = ["-i%s" % inc for inc in INCLUDE_DIRS]
    for sub in ("codegen", "mstg", "jstg", "driver",
                "frontend-tools", "plan"):
        if (ROOT / "native-hs" / sub).is_dir():
            continue
        fallback = FULL_TREE / "native-hs" / sub
        if fallback.is_dir():
            args.append("-i%s" % fallback)
    return args

NIX_GHC = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
NIX_LLVM_MC = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-mc"


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    if Path(NIX_GHC).exists():
        return NIX_GHC
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def llvm_mc_binary() -> str:
    pinned = os.environ.get("LLVM21_MC")
    if pinned and Path(pinned).exists():
        return pinned
    if Path(NIX_LLVM_MC).exists():
        return NIX_LLVM_MC
    found = shutil.which("llvm-mc")
    if found is None:
        raise unittest.SkipTest("no llvm-mc available on PATH")
    return found


def run(cmd: list[str], **kwargs) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, text=True, **kwargs)


# ---------------------------------------------------------------------------
# Independent Python oracle: Intel SDM volume 2 field layouts (REX prefix
# byte ``0x40 | (W<<3) | (R<<2) | (X<<1) | B``, ModRM/SIB packing and the
# displacement-size rule), re-derived here, never copied from an emitter.
# ---------------------------------------------------------------------------


def oracle_rex(w: int, r: int, x: int, b: int) -> int | None:
    """REX prefix byte, or ``None`` when no REX is emitted."""
    for bit in (w, r, x, b):
        if bit not in (0, 1):
            raise ValueError("REX bit out of range: %r" % (bit,))
    if w or r or x or b:
        return 0x40 | (w << 3) | (r << 2) | (x << 1) | b
    return None


def oracle_reg(code: int) -> tuple[int, int]:
    """Split a 0..15 register code into (extension bit, low 3 bits)."""
    if not 0 <= code <= 15:
        raise ValueError("register code out of range: %r" % (code,))
    return ((code >> 3) & 1, code & 7)


def oracle_disp_mode(base_code: int, disp: int) -> tuple[str, bytes]:
    """Displacement rule: ``RBP``/``R13`` (low 3 bits ``101``) can never
    use the ``mod == 00`` form, which would mean RIP-relative."""
    _, low3 = oracle_reg(base_code)
    if not -(2**31) <= disp <= 2**31 - 1:
        raise ValueError("displacement out of Int32 range: %r" % (disp,))
    if disp == 0 and low3 != 5:
        return ("nodisp", b"")
    if -128 <= disp <= 127:
        return ("disp8", struct.pack("b", disp))
    return ("disp32", struct.pack("<i", disp))


def oracle_modrm(mode: int, reg: int, rm: int) -> int:
    if not 0 <= mode <= 3:
        raise ValueError("mod out of range: %r" % (mode,))
    for field in (reg, rm):
        if not 0 <= field <= 7:
            raise ValueError("modrm field out of range: %r" % (field,))
    return ((mode & 3) << 6) | ((reg & 7) << 3) | (rm & 7)


def oracle_sib(scale_exp: int, index: int, base: int) -> int:
    if not 0 <= scale_exp <= 3:
        raise ValueError("scale exponent out of range: %r" % (scale_exp,))
    for field in (index, base):
        if not 0 <= field <= 7:
            raise ValueError("sib field out of range: %r" % (field,))
    return ((scale_exp & 3) << 6) | ((index & 7) << 3) | (base & 7)


def oracle_mov_load(dst: int, base: int, disp: int) -> bytes:
    """Independent re-derivation of ``mov r64, [base+disp]`` (``0x8B``)."""
    dst_ext, dst_low = oracle_reg(dst)
    _, base_low = oracle_reg(base)
    base_ext, _ = oracle_reg(base)
    mode_name, disp_bytes = oracle_disp_mode(base, disp)
    mode = {"nodisp": 0, "disp8": 1, "disp32": 2}[mode_name]
    out = bytearray()
    rex = oracle_rex(1, dst_ext, 0, base_ext)
    if rex is not None:
        out.append(rex)
    out.append(0x8B)
    if base_low == 4:
        # ``RSP``/``R12`` base needs the no-index SIB byte.
        out.append(oracle_modrm(mode, dst_low, 4))
        out.append(oracle_sib(0, 4, 4))
    else:
        out.append(oracle_modrm(mode, dst_low, base_low))
    out.extend(disp_bytes)
    return bytes(out)


# ---------------------------------------------------------------------------
# Compiled Haskell probe: exercises the real shipped encoders
# (``X86_64BinaryEncode``) and the fail-closed ``x86EntryFor`` through
# their actual code paths. The probe is generated into the build tree and
# compiled with the same strict flags as the shipped mains.
# ---------------------------------------------------------------------------

PROBE_SRC = """-- SPDX-License-Identifier: Apache-2.0
-- Throwaway probe for the X86_64 NCG triad (generated into the build
-- tree, never committed): prints real encoder bytes and entry decisions.
module Main (main) where

import qualified Data.ByteString as B
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)
import CodeAtom (ArchABI (..))
import MstgToX86_64Atoms (x86EntryFor)
import X86_64BinaryEncode

hexLine :: String -> B.ByteString -> String
hexLine name bs = name ++ " " ++ unwords ["0x" ++ printf "%02x" b | b <- B.unpack bs]

toReg :: Int -> Reg
toReg n = case n of
  0 -> RAX
  1 -> RCX
  2 -> RDX
  3 -> RBX
  4 -> RSP
  5 -> RBP
  6 -> RSI
  7 -> RDI
  8 -> R8
  9 -> R9
  10 -> R10
  11 -> R11
  12 -> R12
  13 -> R13
  14 -> R14
  15 -> R15
  _ -> RAX

encBattery :: [(String, B.ByteString)]
encBattery =
  [ ("push-rax", encPush RAX)
  , ("push-r8", encPush R8)
  , ("pop-r15", encPop R15)
  , ("mov-rr", encMovRR RAX RBX)
  , ("movabs", encMovAbs64 RAX 0x0102030405060708)
  , ("mov-ri32-r8d", encMovRI32 R8 0x11223344)
  , ("lea-rip", encLeaRip RCX 0x1234)
  , ("load-nodisp", encMovLoad RAX RBX 0)
  , ("load-rbp-zero", encMovLoad RAX RBP 0)
  , ("load-r13-zero", encMovLoad RAX R13 0)
  , ("load-rsp-zero", encMovLoad RAX RSP 0)
  , ("load-r12-zero", encMovLoad RAX R12 0)
  , ("load-disp8-neg", encMovLoad RDX RSI (-8))
  , ("load-disp32", encMovLoad RAX RBX 0x12345)
  , ("sib-scale4", encMovSIBLoad RAX R10 RDX 2)
  , ("setcc-eq-al", encSetCC CE RAX)
  , ("setcc-ne-spl", encSetCC CNE RSP)
  , ("movzx8-mem", encMovzx8Mem RAX RSI 0)
  , ("syscall", encSyscall)
  , ("xor-self", encXorRR RAX RAX)
  , ("jmp-rel32-zero", encJmpRel32 0)
  , ("call-rel32-zero", encCallRel32 0)
  , ("imul", encImulRR RAX RBX)
  , ("ret", encRet)
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["enc"] -> mapM_ (putStrLn . uncurry hexLine) encBattery
    ["load", baseS, dispS] ->
      case (reads baseS, reads dispS) of
        ([(base, "")], [(disp, "")])
          | base >= 0 && base <= 15 ->
              putStrLn (hexLine ("load-" ++ baseS ++ "-" ++ dispS) (encMovLoad RAX (toReg base) disp))
        _ -> hPutStrLn stderr "probe: bad load args" >> exitFailure
    ["entry-good"] -> case x86EntryFor LinuxX86_64 of
      Right s -> putStrLn ("entry-good " ++ s)
      Left e -> hPutStrLn stderr ("UNEXPECTED-REFUSAL: " ++ e) >> exitFailure
    ["entry-bad"] -> case x86EntryFor LinuxArm64 of
      Left e -> putStrLn ("entry-bad-refused " ++ e)
      Right s -> hPutStrLn stderr ("UNEXPECTED-ENTRY: " ++ s) >> exitFailure
    _ -> hPutStrLn stderr "probe: want enc | load <base> <disp> | entry-good | entry-bad" >> exitFailure
"""


def build_main(source: Path, binary: Path, extra_packages: list[str]) -> None:
    objdir = BUILD_ROOT / (binary.name + "-obj")
    objdir.mkdir(parents=True, exist_ok=True)
    binary.parent.mkdir(parents=True, exist_ok=True)
    pkg_args: list[str] = []
    for pkg in BASE_PACKAGES + extra_packages:
        pkg_args += ["-package", pkg]
    inc_args: list[str] = include_args()
    cmd = [
        ghc_binary(),
        "--make",
        *STRICT_FLAGS,
        "-threaded",
        "-rtsopts",
        "-hide-all-packages",
        *pkg_args,
        *inc_args,
        "-main-is",
        "Main",
        str(source),
        "-outputdir",
        str(objdir),
        "-o",
        str(binary),
        *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
    ]
    proc = run(cmd, cwd=ROOT, timeout=600)
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror build failed for %s:\n%s\n%s"
            % (source, proc.stdout, proc.stderr)
        )


def build_probe() -> Path:
    probedir = BUILD_ROOT / "probe"
    probedir.mkdir(parents=True, exist_ok=True)
    src = probedir / "X86_64EncodeProbeMain.hs"
    src.write_text(PROBE_SRC)
    binary = probedir / "x86_64-encode-probe"
    build_main(src, binary, CHECK_EXTRA_PACKAGES)
    return binary


def parse_hexline(line: str) -> tuple[str, bytes]:
    parts = line.split()
    name = parts[0]
    blob = bytes(int(tok, 16) for tok in parts[1:])
    return name, blob


# ---------------------------------------------------------------------------
# Goldens: every byte string below was verified against LLVM 21 ``llvm-mc
# --disassemble`` (mnemonic column); the ``note`` records the Intel SDM
# rule the bytes exercise. ``+`` legs compare the real encoder output to
# these goldens; the llvm-mc leg re-verifies each independently.
# ---------------------------------------------------------------------------

ENCODER_GOLDENS: dict[str, tuple[bytes, str]] = {
    "push-rax": (bytes([0x50]), "pushq"),
    "push-r8": (bytes([0x41, 0x50]), "pushq"),
    "pop-r15": (bytes([0x41, 0x5F]), "popq"),
    "mov-rr": (bytes([0x48, 0x8B, 0xC3]), "movq"),
    "movabs": (
        bytes([0x48, 0xB8, 0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01]),
        "movabsq",
    ),
    "mov-ri32-r8d": (bytes([0x41, 0xB8, 0x44, 0x33, 0x22, 0x11]), "movl"),
    "lea-rip": (bytes([0x48, 0x8D, 0x0D, 0x34, 0x12, 0x00, 0x00]), "leaq"),
    "load-nodisp": (bytes([0x48, 0x8B, 0x03]), "movq"),
    # RBP/R13 zero displacement: mod 00 would mean RIP-relative, so a
    # disp8 of 0 is emitted instead (the Disp32/Disp8/NoDisp quirk).
    "load-rbp-zero": (bytes([0x48, 0x8B, 0x45, 0x00]), "movq"),
    "load-r13-zero": (bytes([0x49, 0x8B, 0x45, 0x00]), "movq"),
    # RSP/R12 base: no-index SIB byte follows the ModRM byte.
    "load-rsp-zero": (bytes([0x48, 0x8B, 0x04, 0x24]), "movq"),
    "load-r12-zero": (bytes([0x49, 0x8B, 0x04, 0x24]), "movq"),
    "load-disp8-neg": (bytes([0x48, 0x8B, 0x56, 0xF8]), "movq"),
    "load-disp32": (bytes([0x48, 0x8B, 0x83, 0x45, 0x23, 0x01, 0x00]), "movq"),
    "sib-scale4": (bytes([0x49, 0x8B, 0x04, 0x92]), "movq"),
    "setcc-eq-al": (bytes([0x0F, 0x94, 0xC0]), "sete"),
    # SPL needs the bare 0x40 REX (else ModRM would address AH).
    "setcc-ne-spl": (bytes([0x40, 0x0F, 0x95, 0xC4]), "setne"),
    "movzx8-mem": (bytes([0x48, 0x0F, 0xB6, 0x06]), "movzbq"),
    "syscall": (bytes([0x0F, 0x05]), "syscall"),
    "xor-self": (bytes([0x48, 0x31, 0xC0]), "xorq"),
    "jmp-rel32-zero": (bytes([0xE9, 0x00, 0x00, 0x00, 0x00]), "jmp"),
    "call-rel32-zero": (bytes([0xE8, 0x00, 0x00, 0x00, 0x00]), "callq"),
    "imul": (bytes([0x48, 0x0F, 0xAF, 0xC3]), "imulq"),
    "ret": (bytes([0xC3]), "retq"),
}

DISP_SWEEP_BASES = list(range(16))
DISP_SWEEP_DISPS = [-129, -128, -127, -1, 0, 1, 127, 128, 0x12345, -0x12345]


def disassemble(blob: bytes) -> tuple[int, str, str]:
    mc = llvm_mc_binary()
    hexin = " ".join("0x%02x" % b for b in blob)
    proc = subprocess.run(
        [mc, "-triple=x86_64-unknown-linux-gnu", "--disassemble"],
        input=hexin,
        capture_output=True,
        text=True,
        timeout=60,
    )
    return proc.returncode, proc.stdout, proc.stderr


class StrictBuildTest(unittest.TestCase):
    """Regression: both shipped mains compile under the strict flags."""

    def test_cli_builds_strict(self) -> None:
        build_main(
            CLI_MAIN, BUILD_ROOT / "bin" / "mstg-x86_64-native", []
        )

    def test_check_builds_strict(self) -> None:
        build_main(
            CHECK_MAIN,
            BUILD_ROOT / "bin" / "x86_64-codegen-check",
            CHECK_EXTRA_PACKAGES,
        )


class LiveCheckSuiteTest(unittest.TestCase):
    """Regression: the live 677-assertion suite passes with 0 failures."""

    def test_live_check_green(self) -> None:
        check_bin = BUILD_ROOT / "bin" / "x86_64-codegen-check"
        cli_bin = BUILD_ROOT / "bin" / "mstg-x86_64-native"
        if not check_bin.exists():
            build_main(CHECK_MAIN, check_bin, CHECK_EXTRA_PACKAGES)
        if not cli_bin.exists():
            build_main(CLI_MAIN, cli_bin, [])
        env = dict(os.environ)
        env["MSTG_X86_64_CLI"] = str(cli_bin)
        proc = subprocess.run(
            [str(check_bin), "+RTS", "-N2", "-M1024m", "-RTS"],
            cwd=ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=600,
        )
        self.assertEqual(
            proc.returncode,
            0,
            "live check suite failed:\n%s\n%s" % (proc.stdout, proc.stderr),
        )
        match = re.search(r"(\d+) passed, (\d+) failed", proc.stderr)
        self.assertIsNotNone(match, "no WO35 summary in:\n%s" % proc.stderr)
        assert match is not None
        passed, failed = int(match.group(1)), int(match.group(2))
        self.assertEqual(failed, 0, "live suite failures: %d" % failed)
        self.assertGreaterEqual(passed, 677, "suite shrank: %d" % passed)


class EncoderGoldensTest(unittest.TestCase):
    """Positive: real encoder bytes match llvm-mc-verified goldens, the
    independent REX/disp oracle agrees, and llvm-mc re-verifies each."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.probe = build_probe()
        proc = run([str(cls.probe), "enc"], cwd=ROOT, timeout=120)
        assert proc.returncode == 0, proc.stderr
        cls.by_name: dict[str, bytes] = {}
        for line in proc.stdout.splitlines():
            if line.strip():
                name, blob = parse_hexline(line)
                cls.by_name[name] = blob

    def test_battery_matches_goldens(self) -> None:
        self.assertEqual(set(self.by_name), set(ENCODER_GOLDENS))
        for name, (want, _mnemonic) in ENCODER_GOLDENS.items():
            self.assertEqual(
                self.by_name[name], want, "encoder drift: %s" % name
            )

    def test_llvm_mc_cross_check(self) -> None:
        for name, (_want, mnemonic) in ENCODER_GOLDENS.items():
            rc, out, err = disassemble(self.by_name[name])
            self.assertEqual(rc, 0, "llvm-mc rejected %s: %s" % (name, err))
            first = out.strip().splitlines()[0] if out.strip() else ""
            self.assertIn(
                mnemonic, first, "llvm-mc mismatch for %s: %r" % (name, out)
            )

    def test_rex_oracle_spot_checks(self) -> None:
        # REX.W-only load: 0x48 == W, no extension bits.
        self.assertEqual(oracle_rex(1, 0, 0, 0), 0x48)
        self.assertEqual(self.by_name["mov-rr"][0], 0x48)
        # REX.B-only push: 0x41, W explicitly clear.
        self.assertEqual(oracle_rex(0, 0, 0, 1), 0x41)
        self.assertEqual(self.by_name["push-r8"][0], 0x41)
        # Bare REX for SPL: REX.B would address R12B, so 0x40 alone.
        self.assertEqual(self.by_name["setcc-ne-spl"][0], 0x40)
        # No REX at all for plain AL SETcc.
        self.assertEqual(self.by_name["setcc-eq-al"][0], 0x0F)

    def test_disp_sweep_matches_oracle(self) -> None:
        for base in DISP_SWEEP_BASES:
            for disp in DISP_SWEEP_DISPS:
                proc = run(
                    [str(type(self).probe), "load", str(base), str(disp)],
                    cwd=ROOT,
                    timeout=120,
                )
                self.assertEqual(
                    proc.returncode, 0, "probe load failed: %s" % proc.stderr
                )
                _name, blob = parse_hexline(proc.stdout.splitlines()[0])
                # Probe destination is always RAX (code 0).
                want = oracle_mov_load(0, base, disp)
                self.assertEqual(
                    blob, want, "disp drift base=%d disp=%d" % (base, disp)
                )
                rc, out, _err = disassemble(blob)
                self.assertEqual(
                    rc, 0, "llvm-mc rejected base=%d disp=%d" % (base, disp)
                )
                self.assertIn("movq", out.splitlines()[0])


class EntryRefusalTest(unittest.TestCase):
    """Regression + negative: ``x86EntryFor`` is fail-closed."""

    def test_x86_entry_good(self) -> None:
        probe = build_probe()
        proc = run([str(probe), "entry-good"], cwd=ROOT, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), "entry-good main")

    def test_non_x86_entry_refuses(self) -> None:
        # Before the audit fix this crashed with a partial ``error``
        # call; now it must refuse with a ``Left`` carrying the
        # ``refuse-x86_64:`` prefix and exit 0 with no exception.
        probe = build_probe()
        proc = run([str(probe), "entry-bad"], cwd=ROOT, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(
            proc.stdout.startswith("entry-bad-refused refuse-x86_64:"),
            "wrong refusal: %r" % proc.stdout,
        )


class CliRefusalTest(unittest.TestCase):
    """Negative: the shipped CLI fails closed on bad inputs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.cli = BUILD_ROOT / "bin" / "mstg-x86_64-native"
        if not cls.cli.exists():
            build_main(CLI_MAIN, cls.cli, [])

    def assertRefuses(self, args: list[str], hint: str) -> None:
        proc = run([str(type(self).cli)] + args, cwd=ROOT, timeout=120)
        self.assertNotEqual(proc.returncode, 0, "CLI accepted: %s" % hint)
        self.assertTrue(
            proc.stderr.strip() != "",
            "silent CLI refusal (no diagnostic): %s" % hint,
        )

    def test_unknown_flag(self) -> None:
        self.assertRefuses(["--frobnicate"], "unknown flag")

    def test_unknown_arch(self) -> None:
        self.assertRefuses(["--arch=plan9-amd64", "x.mstg"], "unknown arch")

    def test_missing_output(self) -> None:
        self.assertRefuses(["x.mstg"], "missing -o")

    def test_missing_inputs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = str(Path(tmp) / "o.elf")
            self.assertRefuses(["-o", out], "missing inputs")

    def test_hotpatch_missing_file(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = str(Path(tmp) / "patched.elf")
            self.assertRefuses(
                [
                    "--hot-patch-got",
                    str(Path(tmp) / "nope.elf"),
                    "-o",
                    out,
                    "--slot",
                    "0",
                    "--target",
                    "main",
                ],
                "hot-patch missing file",
            )

    def test_hotpatch_bad_magic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.elf"
            bad.write_bytes(b"not an elf image at all........")
            out = str(Path(tmp) / "patched.elf")
            self.assertRefuses(
                [
                    "--hot-patch-got",
                    str(bad),
                    "-o",
                    out,
                    "--slot",
                    "0",
                    "--target",
                    "main",
                ],
                "hot-patch bad magic",
            )

    def test_garbage_bmstg_input(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.bmstg"
            bad.write_bytes(bytes(range(256)) * 4)
            out = str(Path(tmp) / "o.elf")
            self.assertRefuses(
                ["-o", out, str(bad)], "garbage .bmstg input"
            )


class OracleRefusalTest(unittest.TestCase):
    """Negative: the independent oracle fails closed on bad inputs."""

    def test_bad_register_refused(self) -> None:
        for bad in (-1, 16, 256):
            with self.assertRaises(ValueError):
                oracle_reg(bad)

    def test_bad_rex_bit_refused(self) -> None:
        with self.assertRaises(ValueError):
            oracle_rex(2, 0, 0, 0)

    def test_bad_disp_refused(self) -> None:
        with self.assertRaises(ValueError):
            oracle_disp_mode(0, 2**31)

    def test_llvm_mc_rejects_garbage(self) -> None:
        # llvm-mc exits 0 even for undecodable input; the refusal signal
        # is the empty disassembly plus the stderr diagnostic.
        rc, out, err = disassemble(bytes([0xFF, 0xFF]))
        self.assertEqual(rc, 0, "llvm-mc crashed on garbage: %s" % err)
        self.assertEqual(out.strip(), "", "llvm-mc decoded garbage: %r" % out)
        self.assertIn(
            "invalid instruction encoding",
            err,
            "llvm-mc silently accepted undecodable bytes",
        )


if __name__ == "__main__":
    unittest.main()
