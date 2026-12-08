# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 223 AArch64 ops totality audit (Goal 0037).

Owned scope (exactly these six files, nothing else)::

    native-hs/codegen/AArch64NcgAbiOps.hs
    native-hs/codegen/AArch64NcgAtomics.hs
    native-hs/codegen/AArch64NcgEhFrameSimd.hs
    native-hs/codegen/AArch64NcgFrame.hs
    native-hs/codegen/AArch64NcgJitWx.hs
    native-hs/codegen/AArch64NcgJumpTable.hs

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``) and
zero bare/lazy folds (``foldl``, ``foldl'``, ``foldr``, ``foldr'``) across
all six modules. Five modules were already total (explicit recursion,
bounds-checked indexing, ``null``/``reverse``/``concat``/``mapM`` only);
the single defect was in ``AArch64NcgJumpTable.encodeJumpTableBytes``,
which assembled the raw table words with a bare lazy Prelude ``foldr``
while its own haddock claimed a strict ``Builder`` fold. The fix is
``foldMap BB.word32LE`` -- byte-identical output, matching the strict
fold discipline of the sibling ``encodeModInitFunc``.

* regression: the pre-fix text carried the bare ``foldr`` site in
  ``encodeJumpTableBytes``. The static legs below fail on that text
  (bare lazy fold present) and pin the consequence: all six modules
  typecheck ``-fno-code`` under the exact strict set on both GHC 9.8
  and GHC 9.14, with zero ``.hi``/``.o`` artefacts under ``native-hs/``.
* positive (+): valid boundary inputs across the repaired path --
  Slice 5 NEON shuffle goldens (``TBL``/``ZIP1``/``EXT``/``UMULL``
  words pinned against the Apple-toolchain observations in the module
  Notes), the ``simTbl`` identity/out-of-range oracle, the ``CASAL``
  golden, barrier words, the ``STP``/``MOV``/``PAC`` frame words, JIT
  page facts, the ``CBZ`` golden plus condition inversion, the
  table-bytes round-trip through the repaired encoder, CIE record
  sizes for both versions, and the FPR DWARF register mapping.
* negative (-): malformed inputs fail closed deterministically --
  64-bit NEON widths, bad ``TBL`` lengths, short-branch overflow,
  register-31 atomics, reserved barrier options, misaligned frames,
  zero-length JIT maps, simultaneous ``W|X`` protection, truncated
  DICE entries, empty jump tables/arms/vectors, truncated headers,
  and Darwin ``x18`` use. Exit code 0, zero exceptions.

Live legs compile probes (written to a tempdir, never committed)
with the strict set and ``-outputdir`` inside the tempdir, then run
them and require every marker. Zero ``.hi``/``.o`` files may remain
under ``native-hs/``.

Environment note: every GHC family present is exercised. A compiler
whose bundled ``gcc`` lookup is broken in the current environment
transparently gets toolchain-program repair (``-pgmP``/``-pgmc``/
``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the strict
warning set itself is identical everywhere, and a compiler that stays
red even repaired is skipped as unusable.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    CODEGEN / "AArch64NcgAbiOps.hs",
    CODEGEN / "AArch64NcgAtomics.hs",
    CODEGEN / "AArch64NcgEhFrameSimd.hs",
    CODEGEN / "AArch64NcgFrame.hs",
    CODEGEN / "AArch64NcgJitWx.hs",
    CODEGEN / "AArch64NcgJumpTable.hs",
]

OWNED_NAMES = {
    "AArch64NcgAbiOps.hs": "AArch64NcgAbiOps",
    "AArch64NcgAtomics.hs": "AArch64NcgAtomics",
    "AArch64NcgEhFrameSimd.hs": "AArch64NcgEhFrameSimd",
    "AArch64NcgFrame.hs": "AArch64NcgFrame",
    "AArch64NcgJitWx.hs": "AArch64NcgJitWx",
    "AArch64NcgJumpTable.hs": "AArch64NcgJumpTable",
}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (Reloc in codegen/, ABI ops for the Slice 6 SIMD
# frame saves).
INCLUDE_DIRS = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

STRICT_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
]


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if _code_of(raw).strip()
    ]


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Bare strict/lazy Prelude folds (import lines excluded by callers).
# The ``.``/``:`` lookbehind admits ``Data.List.foldl'``-style
# qualified spellings, so only unqualified tokens match.
BARE_FOLD_RES = [
    re.compile(r"(?<![\w'.:])foldl'(?![\w'])"),
    re.compile(r"(?<![\w'.:])foldl(?![\w'])"),
    re.compile(r"(?<![\w'.:])foldr'(?![\w'])"),
    re.compile(r"(?<![\w'.:])foldr(?![\w'])"),
]


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            continue
        for rx in BARE_FOLD_RES:
            if rx.search(code):
                hits.append("%s:%d: bare fold: %s"
                            % (path.name, lineno, code.strip()[:120]))
    return hits


class UnifiedW223Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All six audited modules exist at their owned paths."""
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing owned module: " + str(path))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[path.name])
                             + r"\s*\(")

    def test_regression_no_bare_folds(self) -> None:
        """Regression: zero bare ``foldl``/``foldl'``/``foldr``/``foldr'``.

        The pre-fix text carried one bare lazy ``foldr`` in
        ``AArch64NcgJumpTable.encodeJumpTableBytes`` (its own haddock
        already claimed a strict ``Builder`` fold); this leg fails
        there and passes only after the ``foldMap`` port.
        """
        bad: list[str] = []
        for path in OWNED:
            bad.extend(_fold_hits(path))
        self.assertEqual(bad, [], "bare fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls across the six modules."""
        hits: list[str] = []
        for path in OWNED:
            hits.extend(_partial_hits(path))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence.

        All six modules are fallible ``Either`` oracles: every encoder
        fails closed with a ``Left`` reason, so a bad layout can never
        silently emit a corrupt word.
        """
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + path.name)


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup fallbacks."""
    cands: list[str] = []
    pinned = os.environ.get("PINNED_GHC")
    # job-1646: exists() raises PermissionError when a candidate's parent
    # dir is unreadable; fail closed to the next candidate.
    try:
        if pinned and Path(pinned).exists():
            cands.append(pinned)
    except OSError:
        pass
    for name in ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    pinned984 = os.environ.get("PINNED_GHC_984")
    try:
        if pinned984 and Path(pinned984).exists():
            cands.append(pinned984)
    except OSError:
        pass
    home = Path.home() / ".ghcup" / "ghc"
    for ver in ("9.14.1", "9.14.0", "9.8.4"):
        probe = home / ver / "bin" / ("ghc-" + ver)
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable; fail closed to the next candidate.
        try:
            if probe.is_file():
                cands.append(str(probe))
        except OSError:
            continue
    seen: list[str] = []
    for cand in cands:
        try:
            real = str(Path(cand).resolve())
        except OSError:
            continue
        if real not in seen:
            seen.append(real)
    return seen


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    match = re.search(r"(\d+)\.(\d+)\.(\d+)", proc.stdout)
    return match.group(0) if match else "unknown"


_CANARY_SRC = ("{-# LANGUAGE CPP #-}\n"
               "module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")

# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment (ghcup bindists inside ``nix
# develop``, where the C toolchain is ``cc``/``cpp`` wrappers and GHC
# forwards ``-Werror`` to the preprocessor, turning the wrapper's
# ``-L`` notices into hard errors). Warning set untouched: these
# flags only select which preprocessor/compiler/assembler/linker
# programs run, and ``-optP-Qunused-arguments`` only silences the
# driver's unused-argument notices under the forwarded ``-Werror``.
_PGM_REPAIR = ["-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
               "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc"]

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w223-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    if subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = []
        return []
    retry = [ghc, "--make", "-fno-code", "-v0", *_PGM_REPAIR,
             "-c", str(src), "-outputdir", str(objdir)]
    if subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = list(_PGM_REPAIR)
        return list(_PGM_REPAIR)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _usable_families() -> dict[str, tuple[str, list[str]]]:
    """One working ``(binary, repair-flags)`` pair per GHC family."""
    families: dict[str, tuple[str, list[str]]] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        repair = _repair_flags_for(binary)
        if repair == ["__unusable__"]:
            continue
        families[family] = (binary, repair)
    return families


def _crypto_ld() -> list[str]:
    # Mirrors the CAS link rule (empty on Darwin, -optl-lcrypto on Linux):
    # harmless under -fno-code, required when a probe links.
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


def _strict_typecheck(testcase: unittest.TestCase, ghc: str,
                      repair: list[str], paths: list[Path], objdir: Path,
                      tag: str) -> None:
    """Typecheck owned modules under the strict set (no code; tempdir outdir)."""
    objdir.mkdir(parents=True, exist_ok=True)
    for path in paths:
        cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", str(path),
               "-outputdir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=590)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s typecheck failed for %s:\n%s" % (tag, path.name,
                                                       proc.stderr[-4000:]))


class UnifiedW223Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: strict legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w223-aarch64-total-"))
        cls.before = _native_artifacts()

    def test_positive_strict_typecheck_all_families(self) -> None:
        """Positive: all six modules typecheck strict-clean on every
        usable GHC family present (9.8 and 9.14 here)."""
        for family in sorted(self.families):
            binary, repair = self.families[family]
            with self.subTest(ghc_family=family):
                _strict_typecheck(
                    self, binary, repair, OWNED,
                    self.tmp / ("strict-" + family.replace(".", "")),
                    "GHC-" + family)

    def test_regression_ghc984_strict_compile(self) -> None:
        """The pre-fix bare-``foldr`` text is gone, so the oldest
        supported compiler accepts the repaired spelling under the
        strict set on GHC 9.8."""
        if "9.8" not in self.families:
            self.skipTest("GHC 9.8 unusable here: 9.8 leg deferred")
        binary, repair = self.families["9.8"]
        _strict_typecheck(self, binary, repair, OWNED,
                          self.tmp / "strict98-obj", "GHC-9.8")

    def test_regression_ghc914_strict_compile(self) -> None:
        """The pinned-toolchain leg: the same spelling compiles under
        the strict set on GHC 9.14."""
        if "9.14" not in self.families:
            self.skipTest("GHC 9.14 unusable here: 9.14 leg deferred")
        binary, repair = self.families["9.14"]
        _strict_typecheck(self, binary, repair, OWNED,
                          self.tmp / "strict914-obj", "GHC-9.14")

    def test_no_native_artifacts_leaked(self) -> None:
        """Zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Repo-import probe over the real repaired modules. All six owned
# modules (plus their ``AArch64NcgReloc`` sibling, resolved via
# ``-inative-hs/codegen``) depend on boot packages only, so the probe
# links them directly and pins total behaviour: valid inputs hit
# hand-computed goldens (positive), corrupt inputs refuse as ``Left``
# with exit code 0 (negative). Every golden below is re-derived from
# the ARM ARM layouts and Apple-toolchain observations recorded in
# the module Notes, not copied from module output.
PROBE_REPO_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.|.))
import Data.Either (isLeft)
import Data.Word (Word8, Word32, Word64)

import AArch64NcgAbiOps
import AArch64NcgAtomics
import AArch64NcgEhFrameSimd
import AArch64NcgFrame
import AArch64NcgJitWx
import AArch64NcgJumpTable

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

main :: IO ()
main = do
  check "abi-tbl1" (encTbl W128 0 1 2 0 == Right (0x4E020020 :: Word32))
  check "abi-zip1" (encZip1 W128 0 1 2 == Right (0x4E023820 :: Word32))
  check "abi-ext3" (encExt W128 0 1 2 3 == Right (0x6E021820 :: Word32))
  check "abi-umull" (encUmull WidenB 0 1 2 == Right (0x2E22C020 :: Word32))
  check "abi-simtbl"
    (simTbl ([[1..16]] :: [[Word8]])
      ([0, 5, 16, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0] :: [Word8])
      == Right ([1, 6, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1] :: [Word8]))
  check "atom-casal" (encCasal 0 1 2 == Right (0xC8E0FC41 :: Word32))
  check "atom-dmbish" (dmbIsh == (0xD5033BBF :: Word32))
  check "atom-isb" (isb == (0xD5033FDF :: Word32))
  check "frame-stpx" (encStpX 29 30 31 (-16) == Right (0xA93F7BFD :: Word32))
  check "frame-movfp" (encMovFpSp == (0x910003FD :: Word32))
  check "frame-pac" (pacIasp == (0xD503233F :: Word32))
  check "jit-page" (jitPageBytes JitLinux == 4096)
  check "jit-roundup" (roundUpPage JitLinux 1 == Right 4096)
  check "jt-cbz" (encCb True False 0 0 == Right (0xB4000000 :: Word32))
  check "jt-invcond" (invertCond 0 == Right 1)
  check "jt-bytes-roundtrip"
    (decodeJumpTableBytes (encodeJumpTableBytes [0x4E020020])
      == Right [0x4E020020])
  check "eh-cie24-v1" (cieRecordBytes6 CieV1 == 24)
  check "eh-cie24-v3" (cieRecordBytes6 CieV3 == 24)
  check "eh-fp72" (dwarfRegOfFp 8 == Right 72)
  check "eh-negate" (encNegateRaState6 == B.pack [0x2D])
  check "refuse-tbl64" (isLeft (encTbl W64 0 1 2 0))
  check "refuse-tbllen" (isLeft (checkTblLen 4))
  check "refuse-cb-range" (isLeft (encCb True False 0 4194304))
  check "refuse-casal-rs" (isLeft (encCasal 31 0 1))
  check "refuse-dmb-reserved" (isLeft (checkDmbCrm 0))
  check "refuse-frame8" (isLeft (checkFrameBytes 8))
  check "refuse-sp4" (isLeft (checkSpOffset16 4))
  check "refuse-jit0" (isLeft (roundUpPage JitLinux 0))
  check "refuse-wx" (isLeft (checkProtNoWX (protWrite .|. protExec)))
  check "refuse-dice-short" (isLeft (decodeDiceEntry (B.pack [1, 2, 3])))
  check "refuse-jt-empty"
    (isLeft (simulateJump (0 :: Word64) ([] :: [Word32]) 0 (0 :: Word64)))
  check "refuse-arms-empty" (isLeft (checkJumpArms []))
  check "refuse-simtbl-len" (isLeft (simTbl [[1, 2, 3]] [0]))
  check "refuse-hdr-short" (isLeft (classifyHeader (B.pack [1, 2, 3])))
  check "refuse-x18" (isLeft (checkX18Use AbiDarwin 18))
"""

EXPECTED_POSITIVE_LINES = [
    "abi-tbl1=OK",
    "abi-zip1=OK",
    "abi-ext3=OK",
    "abi-umull=OK",
    "abi-simtbl=OK",
    "atom-casal=OK",
    "atom-dmbish=OK",
    "atom-isb=OK",
    "frame-stpx=OK",
    "frame-movfp=OK",
    "frame-pac=OK",
    "jit-page=OK",
    "jit-roundup=OK",
    "jt-cbz=OK",
    "jt-invcond=OK",
    "jt-bytes-roundtrip=OK",
    "eh-cie24-v1=OK",
    "eh-cie24-v3=OK",
    "eh-fp72=OK",
    "eh-negate=OK",
]

EXPECTED_NEGATIVE_LINES = [
    "refuse-tbl64=OK",
    "refuse-tbllen=OK",
    "refuse-cb-range=OK",
    "refuse-casal-rs=OK",
    "refuse-dmb-reserved=OK",
    "refuse-frame8=OK",
    "refuse-sp4=OK",
    "refuse-jit0=OK",
    "refuse-wx=OK",
    "refuse-dice-short=OK",
    "refuse-jt-empty=OK",
    "refuse-arms-empty=OK",
    "refuse-simtbl-len=OK",
    "refuse-hdr-short=OK",
    "refuse-x18=OK",
]


def _build_and_run(testcase: unittest.TestCase, ghc: str, repair: list[str],
                   tmp: Path, name: str, src: str) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return stdout lines."""
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    objdir = tmp / ("obj-" + name)
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = ([ghc, "--make", *STRICT_FLAGS, *repair,
            "-outputdir", str(objdir)]
           + INCLUDE_DIRS + STRICT_PACKAGES + _crypto_ld()
           + [str(probe), "-o", str(binary)])
    proc = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=590, cwd=str(ROOT))
    testcase.assertEqual(
        proc.returncode, 0,
        "probe %s failed to build strict-clean:\n%s"
        % (name, proc.stderr.decode("utf-8", errors="replace")[-4000:]))
    run = subprocess.run([str(binary)], stdout=subprocess.PIPE,
                         stderr=subprocess.PIPE, timeout=120)
    testcase.assertEqual(
        run.returncode, 0,
        "probe %s exited %d (exception, not a refusal):\n%s"
        % (name, run.returncode,
           run.stderr.decode("utf-8", errors="replace")[-2000:]))
    return run.stdout.decode("utf-8", errors="replace").splitlines()


class UnifiedW223Probes(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if not cls.families:
            raise unittest.SkipTest("no usable GHC here: probe legs deferred")
        if "9.14" in cls.families:
            cls.ghc, cls.repair = cls.families["9.14"]
        else:
            family = sorted(cls.families)[0]
            cls.ghc, cls.repair = cls.families[family]
        cls.tmp = Path(tempfile.mkdtemp(prefix="w223-aarch64-probe-"))
        cls.before = _native_artifacts()

    def test_positive_repo_goldens(self) -> None:
        """Positive: the real repaired modules hit every hand-computed
        golden (NEON shuffle words, CASAL, frame words, JIT page facts,
        CBZ, table-bytes round-trip, CIE sizes, DWARF registers)."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W223Repo", PROBE_REPO_HS)
        for want in EXPECTED_POSITIVE_LINES:
            self.assertIn(want, lines, "missing golden: " + want)

    def test_negative_repo_refusals(self) -> None:
        """Negative: corrupt inputs refuse as ``Left`` with exit code 0
        -- no exceptions, no silent miscompilation."""
        lines = _build_and_run(self, self.ghc, self.repair,
                               self.tmp, "W223Refuse", PROBE_REPO_HS)
        for want in EXPECTED_NEGATIVE_LINES:
            self.assertIn(want, lines, "missing refusal golden: " + want)

    def test_no_native_artifacts_leaked(self) -> None:
        """Zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    unittest.main()
