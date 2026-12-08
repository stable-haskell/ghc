#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 224 triad: strict totality audit across x86-64/s390x codegen.

Defects fixed in this slice (owned ``native-hs/codegen/`` files only):

* ``X86_64ImageEmit`` decoded little-endian words with lazy ``foldl``
  over a fixed 8-byte index list (space-leak-adjacent; INV-QUAL-004
  bans lazy ``foldl``). The accumulator is now explicit strict
  recursion (``go !acc i``) with identical accumulation order, behind
  ``{-# LANGUAGE BangPatterns #-}``;
* ``X86_64DirectCompilerMain`` parsed ``--slot N`` with the
  partial-adjacent ``reads`` idiom (``case reads n of [(v, "")]``).
  It now matches ``case readMaybe n of`` (identical accept/reject
  shape: full-string ``Read Int`` parse or ``Left "bad --slot ..."``)
  behind ``import Text.Read (readMaybe)``.

The other six owned modules (``X86_64BinaryEncode``,
``X86_64CodegenCheck``, ``S390xBinaryEncode``, ``S390xElf64Writer``,
``S390xNcgCheck``, ``S390xRelocUnwindCheck``) were already total; the
triad pins all eight modules clean.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first, so prose such as
  ``"tail call"``, ``"truncated read"``, test names such as
  ``"regression-fib-head"``, and dotted names such as
  ``"mvar.read.loop"`` never count), zero ``!!``, zero ``case reads``,
  zero ``.hi``/``.o`` under ``native-hs/``, strict ``-Wall -Werror``
  compilation of all 8 modules on BOTH GHC 9.8.4 and GHC 9.14
  (tempdir ``-outputdir``), and total call sites;
* positive (+): explicit-recursion ``getU64`` shape, ``readMaybe``
  import/call-site shapes, preserved refusal diagnostics and ``Note``
  blocks, Python mirrors agreeing with real GHC ``readMaybe @Int``
  and LE-decode semantics on valid inputs, plus real executed
  evidence (built ``S390xNcgCheck`` 284/284, ``S390xRelocUnwindCheck``
  627/627, and an ``X86_64ImageEmit`` probe through the exported API);
* negative (-): mirrors and the compiled probe refusing out-of-bounds
  offsets, truncated images, and invalid ``--slot`` spellings; the
  ``X86_64CodegenCheck`` executable's one pre-existing failure is
  characterized (not fixed, out of scope: ``mstg-opt`` QuotRem case
  fails identically on the unmodified baseline).
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    "X86_64BinaryEncode.hs",
    "X86_64CodegenCheck.hs",
    "X86_64DirectCompilerMain.hs",
    "X86_64ImageEmit.hs",
    "S390xBinaryEncode.hs",
    "S390xElf64Writer.hs",
    "S390xNcgCheck.hs",
    "S390xRelocUnwindCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/llvm",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readReg/reads/readHex never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)

PROBE_SRC = """module Main (main) where
import qualified Data.ByteString as B
import Data.Word (Word64)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import X86_64ImageEmit (elfEntryVma, elfSectionByName, patchElfGotSlot)
entryImage :: Word64 -> B.ByteString
entryImage w = B.pack ([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0] ++ replicate 16 0 ++ lo w)
  where lo x = [fromIntegral ((x `div` (256 ^ i)) `mod` 256) | i <- [0 .. 7 :: Int]]
main :: IO ()
main = do
  case elfEntryVma (entryImage 0x400100) of
    Right 0x400100 -> return ()
    other -> hPutStrLn stderr ("entryVma mismatch: " ++ show other) >> exitFailure
  case elfEntryVma (B.pack [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]) of
    Left _ -> return ()
    Right v -> hPutStrLn stderr ("truncated entry accepted: " ++ show v) >> exitFailure
  case elfSectionByName (B.pack [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]) of
    Left _ -> return ()
    Right _ -> hPutStrLn stderr "short ELF sections accepted" >> exitFailure
  case patchElfGotSlot (B.replicate 64 0) 0 0x400000 of
    Left _ -> return ()
    Right _ -> hPutStrLn stderr "zero-image GOT patch accepted" >> exitFailure
  putStrLn "probe: 4/4 ok"
"""


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (CODEGEN / name).read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if "import qualified Data.List (foldl')" not in line
        and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation: four owned files are `module Main`, so a
    # single combined `--make` would clash (GHC-29235 duplicate Main).
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/codegen/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def build_exe(ghc: str, outdir: str, target: str, exe: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", "-O0", *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-o", exe,
        f"native-hs/codegen/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=1200,
    )


def mirror_slot(s: str) -> int | None:
    """Python mirror of `readMaybe @Int` (GHC Read Int, 64-bit, grounded).

    Grammar (verified against GHC 9.8.4 runghc): optional surrounding
    whitespace, an optional single `-` (no `+`), then decimal digits,
    `0x`/`0X` hex, or `0o`/`0O` octal; arithmetic wraps mod 2^64.
    """
    t = s.strip()
    if not t:
        return None
    neg = False
    if t.startswith("-"):
        neg = True
        t = t[1:]
    elif t.startswith("+"):
        return None
    if not t:
        return None
    if t[:2] in ("0x", "0X"):
        digs, base = t[2:], 16
        if not digs or any(c not in "0123456789abcdefABCDEF" for c in digs):
            return None
    elif t[:2] in ("0o", "0O"):
        digs, base = t[2:], 8
        if not digs or any(c not in "01234567" for c in digs):
            return None
    else:
        digs, base = t, 10
        if not digs or any(c not in "0123456789" for c in digs):
            return None
    val = int(digs, base)
    if neg:
        val = -val
    val %= 2**64
    if val >= 2**63:
        val -= 2**64
    return val


def mirror_getu64(bs: bytes, off: int) -> int | None:
    """Python mirror of the strict-recursion `getU64` LE accumulation."""
    if off < 0 or off + 8 > len(bs):
        return None
    acc = 0
    for i in range(8):
        acc |= bs[off + i] << (8 * i)
    return acc


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_eight_compile_wall_werror_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w224-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_no_reads_case(self) -> None:
        for name in OWNED:
            self.assertNotIn("case reads", strip_noise(_code(name)),
                             f"partial-adjacent reads site remains in {name}")

    def test_emit_getu64_explicit_recursion(self) -> None:
        raw = _code("X86_64ImageEmit.hs")
        for needle in (
            "{-# LANGUAGE BangPatterns #-}",
            "Right (go 0 0)",
            "go !acc i",
            "i >= 8 = acc",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")
        self.assertNotIn("foldl", strip_noise(raw),
                         "lazy foldl remains in X86_64ImageEmit")

    def test_direct_main_readmaybe_site(self) -> None:
        raw = _code("X86_64DirectCompilerMain.hs")
        self.assertIn("import Text.Read (readMaybe)", raw,
                      "missing readMaybe import")
        self.assertIn("case readMaybe n of", raw,
                      "missing readMaybe call site")
        self.assertIn('Nothing -> Left ("bad --slot value: " ++ n)', raw,
                      "missing refusal shape")

    def test_notes_preserved(self) -> None:
        self.assertIn("Note [B3 Arch Elf Perf]",
                      _code("X86_64DirectCompilerMain.hs"))
        self.assertIn("s390x sibling tail-call relaxation",
                      _code("S390xBinaryEncode.hs"))
        self.assertIn("Note [B3 Arch Elf Perf]",
                      _code("S390xElf64Writer.hs"))


class PositiveTests(unittest.TestCase):
    def test_preserved_refusal_diagnostics(self) -> None:
        pins = {
            "X86_64ImageEmit.hs": [
                "x86emit: truncated u64",
                "x86emit: section headers out of bounds",
                "x86emit: GOT slot out of bounds",
            ],
            "X86_64DirectCompilerMain.hs": [
                "bad --slot value: ",
                "no input modules",
            ],
            "S390xElf64Writer.hs": [
                "s390x-elf: image too short",
                "s390x-elf: not EM_S390",
            ],
            "S390xBinaryEncode.hs": [
                "s390x: sibling tail call needs a positive 8-aligned frame",
            ],
        }
        for name, needles in pins.items():
            raw = _code(name)
            for needle in needles:
                self.assertIn(needle, raw, f"lost diagnostic in {name}: {needle}")

    def test_mirror_slot_agrees_on_valid_inputs(self) -> None:
        cases = {
            "5": 5, "-3": -3, "  7": 7, "7 ": 7, "007": 7,
            "  -12": -12, "0x10": 16, "0XFF": 255, "0o17": 15,
            "-0x10": -16, "\t5": 5,
        }
        for spell, want in cases.items():
            self.assertEqual(mirror_slot(spell), want, spell)

    def test_mirror_getu64_agrees_on_valid_inputs(self) -> None:
        bs = bytes([0x78, 0x56, 0x34, 0x12, 0xEF, 0xCD, 0xAB, 0x90, 0x01])
        self.assertEqual(mirror_getu64(bs, 0), 0x90ABCDEF12345678)
        self.assertEqual(mirror_getu64(bs, 1), 0x0190ABCDEF123456)
        self.assertEqual(mirror_getu64(bytes(8), 0), 0)
        self.assertEqual(mirror_getu64(bytes([1, 0, 0, 0, 0, 0, 0, 0]), 0), 1)

    def test_s390x_ncg_check_executes_284(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w224-exec-ncg-") as out:
            exe = str(Path(out) / "ncgcheck")
            proc = build_exe(ghc, out, "S390xNcgCheck.hs", exe)
            self.assertEqual(proc.returncode, 0,
                             f"execution build failed:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE,
                                 stderr=subprocess.PIPE, text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            self.assertIn("s390x-ncg: 284/284 passed", run.stdout)

    def test_s390x_reloc_check_executes_627(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w224-exec-reloc-") as out:
            exe = str(Path(out) / "reloccheck")
            proc = build_exe(ghc, out, "S390xRelocUnwindCheck.hs", exe)
            self.assertEqual(proc.returncode, 0,
                             f"execution build failed:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE,
                                 stderr=subprocess.PIPE, text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            self.assertIn("s390x-reloc-unwind: 627/627 checks passed", run.stdout)

    def test_x86_image_emit_probe_executes(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w224-exec-probe-") as out:
            src = Path(out) / "W224Probe.hs"
            src.write_text(PROBE_SRC, encoding="utf-8")
            exe = str(Path(out) / "probe")
            cmd = [ghc, "--make", "-O0", *INCLUDES,
                   "-outputdir", out, "-hidir", out, "-odir", out,
                   "-o", exe, str(src)]
            proc = subprocess.run(cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
                                  stderr=subprocess.PIPE, text=True, timeout=1200)
            self.assertEqual(proc.returncode, 0,
                             f"probe build failed:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE,
                                 stderr=subprocess.PIPE, text=True, timeout=600)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            self.assertIn("probe: 4/4 ok", run.stdout)


class NegativeTests(unittest.TestCase):
    def test_x86_codegencheck_single_known_failure_unchanged(self) -> None:
        # Characterization, NOT a pass claim: X86_64CodegenCheck aborts on
        # `lower-unboxedQuotRem-opt6` (mstg-opt pipeline refusal) identically
        # on the unmodified baseline, so it is out of scope for this slice.
        # The pin fails closed on ANY behavior change (fixed or new faults).
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 for execution gate")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w224-exec-x86c-") as out:
            exe = str(Path(out) / "x86check")
            proc = build_exe(ghc, out, "X86_64CodegenCheck.hs", exe)
            self.assertEqual(proc.returncode, 0,
                             f"execution build failed:\n{proc.stderr[-4000:]}")
            run = subprocess.run([exe], stdout=subprocess.PIPE,
                                 stderr=subprocess.PIPE, text=True, timeout=900)
            self.assertNotEqual(run.returncode, 0,
                                "x86 check unexpectedly passes; update the pin")
            combined = run.stdout + run.stderr
            self.assertIn(
                "FAIL: lower-unboxedQuotRem-opt6: "
                "refuse-x86_64: mstg-opt failed: "
                '["input:module.v:main.body.alt"]',
                combined,
            )
            fails = [ln for ln in combined.splitlines()
                     if ln.startswith("FAIL:")]
            self.assertEqual(len(fails), 1, f"failure set changed: {fails}")

    def test_mirror_slot_refuses_invalid(self) -> None:
        for bad in ("", "abc", "5x", "3.5", "+5", "5 6", "--", "-",
                    "+", "  ", "12\n34"):
            self.assertIsNone(mirror_slot(bad), bad)

    def test_mirror_getu64_refuses_oob(self) -> None:
        bs = bytes(8)
        self.assertIsNone(mirror_getu64(bs, 1))
        self.assertIsNone(mirror_getu64(bs, -1))
        self.assertIsNone(mirror_getu64(bs, -8))
        self.assertIsNone(mirror_getu64(b"", 0))

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
            "v = readReg 15 st",
            "p = B.readFile path",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits('-- y = head xs'), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(_bare_foldl_hits("-- x = foldl' (+) 0 xs"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()
