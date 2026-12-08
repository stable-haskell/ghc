#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w215 codegen totality (Goal 0037).

Owned slice (unified-ghc-single-binary):

* ``native-hs/codegen/BcoV2Interp.hs``: BCOv2 register-bytecode
  reference interpreter (INV-STACK-001/002 trampoline, GIP 3.6 GC
  discipline).
* ``native-hs/codegen/ElfVerifier.hs``: pure-Haskell structural
  verifier for the ``ElfWriter`` images.
* ``native-hs/codegen/AArch64NcgAtomics.hs``: ARMv8.1 LSE atomics,
  LL/SC fallback, barriers, GOT/TLVP relocations, PIC stubs.
* ``native-hs/codegen/AArch64NcgTlsVeneer.hs``: Darwin/ELF TLS
  lowering, long-branch veneer islands, ``LC_FUNCTION_STARTS``.

Audit fixes in this slice (INV-QUAL-004: no partial Prelude calls,
no bare folds):

* ``BcoV2Interp`` used the bare lazy ``foldl`` (``parseHex``) and the
  bare strict ``foldl'`` (``parseHexB3``); both are now the qualified
  ``Data.List.foldl'`` spelling under
  ``import qualified Data.List (foldl')``. Same values on every
  finite input; the strict accumulator additionally closes the
  lazy-thunk space leak the B3 note already documents.
* ``ElfVerifier.readElfSym`` used partial ``B.head`` on the one-byte
  info slice; now a total ``B.uncons`` match (unreachable ``Nothing``
  fails closed with the same ``STB_GLOBAL`` refusal).
* ``AArch64NcgTlsVeneer.decUleb128`` used partial ``B.head`` /
  ``B.tail`` behind a ``B.null`` guard; now a single total
  ``B.uncons`` match (``Nothing`` keeps the exact
  ``truncated continuation`` refusal).
* ``AArch64NcgAtomics`` carries no partial call in code (the
  ``tail`` hits are comment/prose words); the zero-partial scan pins
  that total state.

INV-QUAL-007 triad mapping:

* regression: the pre-change revision (parent of the introducing
  commit, so the proof holds after the fix lands) still carries the
  bare ``foldl`` / ``foldl'`` spellings and lacks
  ``Data.List.foldl'``, still carries ``B.head info`` and lacks
  ``infoByte``, still carries ``B.head rest`` and lacks the
  ``B.uncons`` match; it also shows ``AArch64NcgAtomics`` was already
  total. The scan legs pin the exact partial-operator absence.
* positive (+): valid hex parses with ``parseHex == parseHexB3``
  agreement, ELF emit/verify round-trip with B3 agreement and
  ``entry == main st_value``, pinned AArch64 encoder goldens
  (``casal``/``ldaddal``/``swpal``/``ldclral``/``ldaxr``/``stlxr``,
  ``dmb ish``/``ishst``/``isb``), reloc/blob round-trips, ULEB128 and
  function-starts round-trips, direct-branch planning and
  via-veneer planning, TLSDESC acceptance.
* negative (-): malformed hex, truncated/bad-magic/wrong-machine ELF,
  non-global symbol binding, unaligned EA, reserved registers/CRMs,
  unknown reloc types, truncated entries/blobs, truncated/overflowing
  ULEB128, non-monotonic starts, missing terminators, trailing
  bytes, out-of-range branches without islands, bad TLSDESC mixes --
  all fail closed with ``Left`` (exit code 0, no exceptions).

The gate compiles the modules and builds/runs the probes with the
exact task flag set (``-Wall -Werror -Wcompat
-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
-Wredundant-constraints``) on BOTH GHC 9.8.4 and GHC 9.14, with
``-hidir``/``-odir``/``-outputdir`` inside ``tempfile`` directories
so the tree keeps zero ``.hi``/``.o`` artefacts. No ``nix develop``
wrapper is required; the suite takes no arguments (default-on).
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

INTERP_MOD = ROOT / "native-hs" / "codegen" / "BcoV2Interp.hs"
ELFVFY_MOD = ROOT / "native-hs" / "codegen" / "ElfVerifier.hs"
ATOMICS_MOD = ROOT / "native-hs" / "codegen" / "AArch64NcgAtomics.hs"
VENEER_MOD = ROOT / "native-hs" / "codegen" / "AArch64NcgTlsVeneer.hs"

SLICE_FILES = (INTERP_MOD, ELFVFY_MOD, ATOMICS_MOD, VENEER_MOD)

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
)

# Partial Prelude uses: head/tail/init/last/fromJust, bare read, (!!).
# A trailing prime (``tail'``, ``go'``) names a distinct total binding,
# never the partial, so primed identifiers are excluded.
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b(?!')"
    r"|(?<![\w'])read\b(?!')"
    r"|\s!!\s"
    r"!!"
)

# Bare (unqualified) strict/lazy left folds; every fold in this slice
# is the qualified ``Data.List.foldl'`` spelling, so any other
# occurrence fails.
BARE_FOLDL = re.compile(r"(?<![\w'.])foldl'?")

# Partial ByteString uses pinned by this slice: B.head / B.tail.
B_PARTIAL = re.compile(r"B\.(?:head|tail)\b")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


PROBE_INTERP_HS = r"""module Main (main) where

import BcoV2Interp (parseHex, parseHexB3)

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeftE :: Either a b -> Bool
isLeftE (Left _) = True
isLeftE _ = False

main :: IO ()
main = do
  check "hex-ff" (parseHex "ff" 2 "x" == Right 255)
  check "hex-ff-b3" (parseHexB3 "ff" 2 "x" == Right 255)
  check "hex-word" (parseHex "0123abcd" 8 "y" == Right 0x0123ABCD)
  check "hex-word-b3" (parseHexB3 "0123abcd" 8 "y" == Right 0x0123ABCD)
  check "hex-agree"
    (parseHex "deadBEEF" 8 "z" == parseHexB3 "deadBEEF" 8 "z")
  check "hex-empty" (isLeftE (parseHex "" 2 "x"))
  check "hex-empty-b3" (isLeftE (parseHexB3 "" 2 "x"))
  check "hex-bad" (isLeftE (parseHex "gg" 2 "x"))
  check "hex-bad-b3" (isLeftE (parseHexB3 "gg" 2 "x"))
  check "hex-long" (isLeftE (parseHex "fff" 2 "x"))
  check "hex-long-b3" (isLeftE (parseHexB3 "fff" 2 "x"))
"""

EXPECTED_INTERP_LINES = [
    "hex-ff=OK",
    "hex-ff-b3=OK",
    "hex-word=OK",
    "hex-word-b3=OK",
    "hex-agree=OK",
    "hex-empty=OK",
    "hex-empty-b3=OK",
    "hex-bad=OK",
    "hex-bad-b3=OK",
    "hex-long=OK",
    "hex-long-b3=OK",
]

PROBE_ELF_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.|.), shiftL)
import Data.List (isInfixOf)
import Data.Word (Word8, Word64)
import CodeAtom (ArchABI (..), mkAtom)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)
import ElfVerifier (ElfInfo (..), verifyElf, verifyElfB3)

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeftE :: Either a b -> Bool
isLeftE (Left _) = True
isLeftE _ = False

isRightE :: Either a b -> Bool
isRightE (Right _) = True
isRightE _ = False

emitImg :: Either String B.ByteString
emitImg =
  emitElf ElfExec ElfAarch64
    [mkAtom LinuxArm64 "main" (B.pack [0xC0, 0x03, 0x5F, 0xD6]) B.empty 16 [] ["main"] []]
    "main"

onImg :: (B.ByteString -> Bool) -> Bool
onImg f = case emitImg of
  Right img -> f img
  Left _ -> False

le64 :: B.ByteString -> Int -> Maybe Word64
le64 bs off
  | off < 0 || off + 8 > B.length bs = Nothing
  | otherwise = Just (go 0 0)
  where
    go :: Int -> Word64 -> Word64
    go i a
      | i >= 8 = a
      | otherwise = go (i + 1) (a .|. (fromIntegral (B.index bs (off + i)) `shiftL` (8 * i)))

patchByte :: B.ByteString -> Int -> Word8 -> Maybe B.ByteString
patchByte bs off byte
  | off < 0 || off + 1 > B.length bs = Nothing
  | otherwise =
      let (pre, rest) = B.splitAt off bs
       in Just (B.concat [pre, B.singleton byte, B.drop 1 rest])

-- | Clear the binding nibble of the first real symbol entry (a
-- GLOBAL+FUNC 0x12 info byte becomes a LOCAL+FUNC 0x02 info byte).
demoteSymBind :: B.ByteString -> Maybe B.ByteString
demoteSymBind img = do
  shoff <- le64 img 40
  let symOffField = fromIntegral shoff + 3 * 64 + 24
  symOff <- le64 img symOffField
  patchByte img (fromIntegral symOff + 24 + 4) 0x02

main :: IO ()
main = do
  check "emit-ok" (isRightE emitImg)
  check "verify-ok" (onImg (\img -> isRightE (verifyElf ElfExec ElfAarch64 img)))
  check "b3-agrees" (onImg (\img -> verifyElfB3 ElfExec ElfAarch64 img == verifyElf ElfExec ElfAarch64 img))
  check "entry-main" (onImg (\img -> case verifyElf ElfExec ElfAarch64 img of
    Right info -> eiSymbols info == [("main", eiEntry info)]
    Left _ -> False))
  check "bind-refused" (onImg (\img -> case demoteSymBind img of
    Just bad -> case verifyElf ElfExec ElfAarch64 bad of
      Left e -> "STB_GLOBAL" `isInfixOf` e
      Right _ -> False
    Nothing -> False))
  check "trunc-refused" (onImg (\img -> isLeftE (verifyElf ElfExec ElfAarch64 (B.take 10 img))))
  check "magic-refused" (onImg (\img -> isLeftE (verifyElf ElfExec ElfAarch64 (B.cons 0 (B.drop 1 img)))))
  check "machine-refused" (onImg (\img -> isLeftE (verifyElf ElfExec ElfX86_64 img)))
"""

EXPECTED_ELF_LINES = [
    "emit-ok=OK",
    "verify-ok=OK",
    "b3-agrees=OK",
    "entry-main=OK",
    "bind-refused=OK",
    "trunc-refused=OK",
    "magic-refused=OK",
    "machine-refused=OK",
]

PROBE_ATOMICS_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import AArch64NcgAtomics

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeftE :: Either a b -> Bool
isLeftE (Left _) = True
isLeftE _ = False

main :: IO ()
main = do
  check "casal" (encCasal 0 1 2 == Right 0xC8E0FC41)
  check "ldaddal" (encLdaddal 4 5 6 == Right 0xF8E400C5)
  check "swpal" (encSwpal 7 8 9 == Right 0xF8E78128)
  check "ldclral" (encLdclral 1 2 3 == Right 0xF8E11062)
  check "ldaxr" (encLdaxr 13 14 == Right 0xC85FFDCD)
  check "stlxr" (encStlxr 15 16 17 == Right 0xC80FFE30)
  check "dmb-ish" (dmbIsh == 0xD5033BBF)
  check "dmb-ishst" (dmbIshst == 0xD5033ABF)
  check "isb" (isb == 0xD5033FDF)
  check "enc-dmb" (encDmb 11 == Right dmbIsh)
  check "enc-dmb-reserved" (isLeftE (encDmb 4))
  check "ea-aligned" (checkAtomicEa 8 == Right 8)
  check "ea-unaligned" (isLeftE (checkAtomicEa 4))
  check "datareg-ok" (checkAtomicDataReg "Rs" 30 == Right 30)
  check "datareg-reserved" (isLeftE (checkAtomicDataReg "Rs" 31))
  check "basereg-reserved" (isLeftE (checkAtomicBaseReg 31))
  check "reloc-known" (checkPicRelocType 311 == Right 311)
  check "reloc-unknown" (isLeftE (checkPicRelocType 999))
  check "reloc-roundtrip"
    (parsePicEntry (encodePicEntry (PicRelocEntry 8 311 2))
      == Right (PicRelocEntry 8 311 2))
  check "reloc-trunc" (isLeftE (parsePicEntry (B.pack [1 .. 15])))
  check "blob-roundtrip" (verifyAtomBlob (encodeAtomBlob [1, 2, 3]) == Right [1, 2, 3])
  check "blob-magic" (isLeftE (verifyAtomBlob (B.pack [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11])))
  check "blob-trunc" (isLeftE (verifyAtomBlob (B.take 11 (encodeAtomBlob [1, 2, 3]))))
"""

EXPECTED_ATOMICS_LINES = [
    "casal=OK",
    "ldaddal=OK",
    "swpal=OK",
    "ldclral=OK",
    "ldaxr=OK",
    "stlxr=OK",
    "dmb-ish=OK",
    "dmb-ishst=OK",
    "isb=OK",
    "enc-dmb=OK",
    "enc-dmb-reserved=OK",
    "ea-aligned=OK",
    "ea-unaligned=OK",
    "datareg-ok=OK",
    "datareg-reserved=OK",
    "basereg-reserved=OK",
    "reloc-known=OK",
    "reloc-unknown=OK",
    "reloc-roundtrip=OK",
    "reloc-trunc=OK",
    "blob-roundtrip=OK",
    "blob-magic=OK",
    "blob-trunc=OK",
]

PROBE_VENEER_HS = r"""module Main (main) where

import qualified Data.ByteString as B
import Data.Word (Word64)
import AArch64NcgTlsVeneer

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeftE :: Either a b -> Bool
isLeftE (Left _) = True
isLeftE _ = False

ulebRoundtrip :: [Word64] -> Bool
ulebRoundtrip vs =
  and [decUleb128 (encUleb128 v) == Right (v, B.empty) | v <- vs]

main :: IO ()
main = do
  check "uleb-roundtrip"
    (ulebRoundtrip [0, 1, 127, 128, 300, 16384, maxBound])
  check "uleb-empty" (isLeftE (decUleb128 B.empty))
  check "uleb-trunc" (isLeftE (decUleb128 (B.pack [0x80])))
  check "uleb-overflow" (isLeftE (decUleb128 (B.replicate 11 0x80)))
  check "fs-roundtrip" (case encodeFunctionStarts [8, 16, 24] of
    Right bs -> decodeFunctionStarts bs == Right [8, 16, 24]
    Left _ -> False)
  check "fs-single" (case encodeFunctionStarts [100] of
    Right bs -> decodeFunctionStarts bs == Right [100]
    Left _ -> False)
  check "fs-nonmonotonic" (isLeftE (encodeFunctionStarts [16, 8]))
  check "fs-equal" (isLeftE (encodeFunctionStarts [8, 8]))
  check "fs-nonzero-trailing"
    (isLeftE (decodeFunctionStarts (B.pack [8, 8, 0, 1])))
  check "fs-missing-term"
    (isLeftE (decodeFunctionStarts (B.pack [8, 8])))
  check "no-veneer" (needsVeneer 0 0 == False)
  check "yes-veneer" (needsVeneer 0 134217728 == True)
  check "plan-direct" (planBranch 0 0 Nothing == Right DirectBranch)
  check "plan-no-island" (isLeftE (planBranch 0 268435456 Nothing))
  check "plan-via-island"
    (planBranch 0 268435456 (Just 0) == Right (ViaVeneer 0))
  check "scratch-ok" (checkVeneerScratch 16 == Right ())
  check "scratch-bad" (isLeftE (checkVeneerScratch 0))
  check "tlsdesc-ok" (checkTlsdescSeq 562 563 564 569 == Right ())
  check "tlsdesc-bad" (isLeftE (checkTlsdescSeq 0 563 564 569))
  check "blob-roundtrip"
    (verifyTlsVeneerBlob (encodeTlsVeneerBlob [7]) == Right [7])
  check "blob-bad" (isLeftE
    (verifyTlsVeneerBlob (B.pack [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12])))
"""

EXPECTED_VENEER_LINES = [
    "uleb-roundtrip=OK",
    "uleb-empty=OK",
    "uleb-trunc=OK",
    "uleb-overflow=OK",
    "fs-roundtrip=OK",
    "fs-single=OK",
    "fs-nonmonotonic=OK",
    "fs-equal=OK",
    "fs-nonzero-trailing=OK",
    "fs-missing-term=OK",
    "no-veneer=OK",
    "yes-veneer=OK",
    "plan-direct=OK",
    "plan-no-island=OK",
    "plan-via-island=OK",
    "scratch-ok=OK",
    "scratch-bad=OK",
    "tlsdesc-ok=OK",
    "tlsdesc-bad=OK",
    "blob-roundtrip=OK",
    "blob-bad=OK",
]

PROBES = (
    ("ProbeInterp", PROBE_INTERP_HS, EXPECTED_INTERP_LINES),
    ("ProbeElf", PROBE_ELF_HS, EXPECTED_ELF_LINES),
    ("ProbeAtomics", PROBE_ATOMICS_HS, EXPECTED_ATOMICS_LINES),
    ("ProbeVeneer", PROBE_VENEER_HS, EXPECTED_VENEER_LINES),
)


def _versioned_ghc(prefix: str) -> str | None:
    """A ``ghc`` binary reporting ``--numeric-version`` ``prefix``.

    Prefers ``ghc`` on ``PATH`` (the nix shell toolchain), then the
    ghcup toolchains, then the flake-pinned oracle store paths.
    Returns ``None`` (loud skip) where the toolchain is absent.
    """
    candidates: list[str] = []
    path_ghc = shutil.which("ghc")
    if path_ghc is not None:
        candidates.append(path_ghc)
    home = str(Path.home())
    candidates.extend(
        [
            home + "/.ghcup/bin/ghc-9.14.1",
            home + "/.ghcup/bin/ghc-9.14",
            home + "/.ghcup/bin/ghc-9.8.4",
        ]
    )
    candidates.extend(
        sorted(_glob.glob("/nix/store/*ghc-jvm-native-oracle-*/bin/ghc"))
    )
    for cand in candidates:
        try:
            proc = subprocess.run(
                [cand, "--numeric-version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.decode().strip().startswith(prefix):
            return cand
    return None


def _ghc98() -> str | None:
    return _versioned_ghc("9.8")


def _ghc914() -> str | None:
    return _versioned_ghc("9.14")


def _pre_change_text(anchor: str, rel: str) -> str:
    """Pre-change revision of ``rel`` for the failing-first proof.

    The oldest commit whose diff touches ``anchor`` in ``rel`` is the
    introducing commit; its parent is the pre-change text, so the proof
    holds after the fix lands. Before the fix is committed (no such
    commit exists yet), falls back to ``HEAD``.
    """
    if shutil.which("git") is None:
        raise unittest.SkipTest("git unavailable for pre-change proof")
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--format=%H", "-S", anchor, "--", rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    revs = proc.stdout.decode().split()
    if proc.returncode == 0 and revs:
        target = revs[-1] + "^"
    else:
        target = "HEAD"
    show = subprocess.run(
        ["git", "-C", str(ROOT), "show", target + ":" + rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if show.returncode != 0:
        raise unittest.SkipTest("no pre-change blob at %s:%s" % (target, rel))
    return show.stdout.decode("utf-8", errors="replace")


def _bare_folds(clean: str) -> list[str]:
    """Bare folds in comment/string-stripped source.

    The single sanctioned line ``import qualified Data.List (foldl')``
    is allowed; every other unqualified ``foldl``/``foldl'`` --
    including an unqualified ``import Data.List (foldl')`` -- fails.
    """
    hits: list[str] = []
    for line in clean.splitlines():
        if line.strip() == "import qualified Data.List (foldl')":
            continue
        hits.extend(BARE_FOLDL.findall(line))
    return hits


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _include_dirs() -> list[str]:
    return [
        "-i" + str(ROOT / "native-hs" / sub)
        for sub in ("driver", "jstg", "mstg", "codegen", "clr", "wasmgc", "llvm", "ghcd")
    ]


def _build_env(ghc: str) -> dict[str, str]:
    """Subprocess environment for GHC builds.

    The system directories lead ``PATH`` explicitly. The ghcup
    toolchains additionally resolve ``gcc`` through ``xcrun``, but
    the nix shell points ``DEVELOPER_DIR``/``SDKROOT`` at the nix
    apple-sdk, which ships no ``gcc`` shim -- so for ghcup builds
    both overrides are dropped, restoring the system Xcode lookup
    the toolchain was installed against. The nix GHC keeps its own
    environment untouched.
    """
    env = dict(os.environ)
    env["PATH"] = "/usr/bin:/bin:/usr/sbin:/sbin" + os.pathsep + env.get("PATH", "")
    if ".ghcup" in ghc:
        env.pop("DEVELOPER_DIR", None)
        env.pop("SDKROOT", None)
    return env


def _build_and_run(
    tmp: Path,
    name: str,
    src: str,
    ghc: str,
) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it.

    ``tmp`` doubles as the ``-outputdir``/``-hidir``/``-odir`` root, so
    several probes built for one GHC share (and incrementally reuse)
    dependency artefacts while the tree stays clean.
    """
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    cmd = (
        [ghc, "--make", "-O1", *STRICT_FLAGS,
         "-outputdir", str(tmp), "-hidir", str(tmp), "-odir", str(tmp),
         *_include_dirs()]
        + [str(probe), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
        env=_build_env(ghc),
    )
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s failed to build strict-clean:\n%s"
            % (name, proc.stderr.decode("utf-8", errors="replace")[-4000:])
        )
    run = subprocess.run(
        [str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if run.returncode != 0:
        raise AssertionError(
            "probe %s exited %d (exception, not a refusal):\n%s"
            % (
                name,
                run.returncode,
                run.stderr.decode("utf-8", errors="replace")[-2000:],
            )
        )
    return run.stdout.decode("utf-8", errors="replace").splitlines()


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in (
            (INTERP_MOD, "BcoV2Interp"),
            (ELFVFY_MOD, "ElfVerifier"),
            (ATOMICS_MOD, "AArch64NcgAtomics"),
            (VENEER_MOD, "AArch64NcgTlsVeneer"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_qualified_fold_spelling(self) -> None:
        text = INTERP_MOD.read_text(encoding="utf-8")
        self.assertIn(
            "import qualified Data.List (foldl')",
            text,
            "qualified foldl' import missing",
        )
        self.assertEqual(
            text.count("Data.List.foldl' step 0 s"),
            2,
            "both hex folds must use the qualified strict spelling",
        )

    def test_total_uncons_spellings(self) -> None:
        elf_text = ELFVFY_MOD.read_text(encoding="utf-8")
        self.assertIn("B.uncons info", elf_text, "uncons info match missing")
        self.assertIn("infoByte", elf_text, "total info-byte binding missing")
        veneer_text = VENEER_MOD.read_text(encoding="utf-8")
        self.assertIn(
            "case B.uncons rest", veneer_text, "uncons uleb128 match missing"
        )
        self.assertIn(
            "Just (byte, restAfter)",
            veneer_text,
            "total uleb128 byte binding missing",
        )

    def test_zero_partial_uses(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_zero_bytestring_head_tail(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                B_PARTIAL.findall(clean),
                [],
                "partial B.head/B.tail in " + path.name,
            )

    def test_no_bare_folds(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                _bare_folds(clean), [], "bare fold in " + path.name
            )


class RegressionGapAtHead(unittest.TestCase):
    """Failing-first proof: pre-change sources carry the defect the new
    spellings repair. The pre-change revision is the parent of the
    introducing commit, so the proof holds after landing."""

    def test_interp_used_bare_folds(self) -> None:
        rel = str(INTERP_MOD.relative_to(ROOT))
        old = _pre_change_text("Data.List.foldl' step 0 s", rel)
        self.assertNotIn(
            "Data.List.foldl'", old, "not a new spelling: Data.List.foldl'"
        )
        self.assertIn(
            "Right (foldl step 0 s)", old, "pre-change revision lacks the lazy-fold defect"
        )
        self.assertIn(
            "Right (foldl' step 0 s)",
            old,
            "pre-change revision lacks the bare-fold defect",
        )

    def test_elf_verifier_used_partial_head(self) -> None:
        rel = str(ELFVFY_MOD.relative_to(ROOT))
        old = _pre_change_text("infoByte", rel)
        self.assertNotIn("infoByte", old, "not a new binding: infoByte")
        self.assertIn(
            "B.head info", old, "pre-change revision lacks the partial-head defect"
        )

    def test_tls_veneer_used_partial_head_tail(self) -> None:
        rel = str(VENEER_MOD.relative_to(ROOT))
        old = _pre_change_text("Just (byte, restAfter)", rel)
        self.assertNotIn(
            "Just (byte, restAfter)", old, "not a new binding"
        )
        self.assertIn(
            "B.head rest", old, "pre-change revision lacks the partial-head defect"
        )
        self.assertIn(
            "B.tail rest", old, "pre-change revision lacks the partial-tail defect"
        )

    def test_atomics_already_total(self) -> None:
        # No change was needed in this module: anchor on a string no
        # commit touches so the pre-change text is HEAD (which, like
        # the working tree, must already scan total-clean).
        rel = str(ATOMICS_MOD.relative_to(ROOT))
        old = _pre_change_text("w215-no-such-anchor-xyz", rel)
        clean = strip_noise(old)
        self.assertEqual(
            PARTIAL.findall(clean), [], "pre-change atomics carried a partial call"
        )
        self.assertEqual(
            B_PARTIAL.findall(clean), [], "pre-change atomics carried B.head/B.tail"
        )


class StrictCompile(unittest.TestCase):
    def _compile_slice(self, ghc: str, tag: str) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w215-strict-" + tag + "-") as tmp:
            cmd = [
                ghc,
                "--make",
                "-fno-code",
                *STRICT_FLAGS,
                "-outputdir",
                tmp,
                "-hidir",
                tmp,
                "-odir",
                tmp,
                *_include_dirs(),
                str(INTERP_MOD),
                str(ELFVFY_MOD),
                str(ATOMICS_MOD),
                str(VENEER_MOD),
            ]
            proc = subprocess.run(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
                env=_build_env(ghc),
            )
            self.assertEqual(
                proc.returncode,
                0,
                "strict compile failed on %s:\n" % ghc
                + proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )

    def test_slice_builds_strict_clean_on_ghc98(self) -> None:
        ghc = _ghc98()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.8 toolchain available")
        self._compile_slice(ghc, "ghc98")

    def test_slice_builds_strict_clean_on_ghc914(self) -> None:
        ghc = _ghc914()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.14 toolchain available")
        self._compile_slice(ghc, "ghc914")


class LiveProbes(unittest.TestCase):
    def _run_all_probes(self, ghc: str) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w215-probe-") as tmp:
            tmpdir = Path(tmp)
            for name, src, expected in PROBES:
                lines = _build_and_run(tmpdir, name, src, ghc)
                self.assertEqual(lines, expected, "probe %s output drift" % name)

    def test_probes_ghc98(self) -> None:
        ghc = _ghc98()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.8 toolchain available")
        self._run_all_probes(ghc)

    def test_probes_ghc914(self) -> None:
        ghc = _ghc914()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.14 toolchain available")
        self._run_all_probes(ghc)


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()

