# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LlvmBitcodeDriver GHC 9.8.4 build break (w223).

Subject (owned paths only): ``native-hs/llvm/LlvmBitcodeDriver.hs``,
``native-hs/llvm/LlvmBitcodeWriter.hs``,
``native-hs/llvm/LlvmBitcodeReader.hs``,
``native-hs/llvm/LlvmBitcodeAst.hs``,
``native-hs/llvm/LlvmBitcodeWriterCheck.hs``,
``native-hs/llvm/CmmLlvmToBitcodeCheck.hs`` and this triad file.

Defect (regression, failing-first): ``make check-llvm-bitcode-build``
on ``x86_64-linux-9`` with GHC 9.8.4 (job-1643) failed at
``[5 of 6] Compiling Main ( native-hs/llvm/LlvmBitcodeDriver.hs )``
with::

    Could not find module 'GHC.Types.Unique.DSM'
      (import GHC.Types.Unique.DSM (UniqDSMT, initDUniqSupply, runUDSMT))

``GHC.Types.Unique.DSM`` only exists on GHC 9.10+. Behind it sat four
more 9.10+-only assumptions: 9.10+ ``UniqDSMT IO`` pipeline streams
(9.8 streams are plain ``IO``), the 9.10+-only ``llvmCgAvxEnabled``
``LlvmCgConfig`` field, the 9.10+-only ``T_LlvmAs`` pipeline phase,
and the 9.10+ ``Make.depanalE`` diagnostic-wrapper signature.

Fix: a ``Note [W223 GHC 9.8/9.14 Compat]`` shim in
``LlvmBitcodeDriver.hs`` using the exact
``#if __GLASGOW_HASKELL__ >= 910`` CPP pattern from
``CmmLlvmToBitcode.hs`` (read-only reference, already on ``master``):
a ``PipeM`` stream-monad alias (``UniqDSMT IO`` vs ``IO``), a direct
9.8 stream drain plus a ``mkSplitUniqSupply`` 9.8 supply (ignored by
the 9.8 lowering entry, as on the w214 side), a guarded
``llvmCgAvxEnabled`` field/import, a guarded ``T_LlvmAs`` equation,
and a guarded ``depanalE`` call. Lowering and driver semantics are
untouched: the suite compiles ``-Wall -Werror`` clean on both
compilers and ``make check-llvm-bitcode`` still passes on the pinned
9.14 toolchain.

Triad (INV-QUAL-007), self-contained probe over hand-built literals
and conventions only (no benchmark emitters, INV-TEST-004 scope
discipline):

* regression: the owned driver build (plus the writer/check builds
  and the reader module) compiles strict-clean
  (``-O1 -Wall -Werror`` plus the ``-Wcompat``/``-Wincomplete-*``/
  ``-Widentities``/``-Wredundant-constraints``/
  ``-Wmissing-export-lists`` pins, ``-package ghc``) on GHC 9.8.4 --
  red pre-fix with the ``GHC.Types.Unique.DSM`` error above -- and
  still on GHC 9.14 when present. Every build uses a tempdir
  ``-outputdir`` and the suite asserts no new ``.hi``/``.o`` files
  appear under ``native-hs/``.
* positive (+): a hand-built function module round-trips through the
  pure writer/reader boundary to itself, emission is deterministic
  with wrapperless magic, the ThinLTO summary flag and the
  global/alias tables survive -- each checked on every available GHC.
* negative (-): bad magic, truncation, and trailing garbage are
  refused with ``Left`` instead of misparsed output.

Failing-first evidence: the pre-fix tree is red on GHC 9.8.4 with the
``Could not find module 'GHC.Types.Unique.DSM'`` error (reproduced
locally with ``ghc-9.8.4 -O1 -Wall -Werror -package ghc ...``);
the fixed tree links strict-clean on both GHC 9.8.4 and GHC 9.14.

w233 follow-up (job-1655 RCA): the reported ``:267`` failure --
``Constructor 'LlvmCgConfig' does not have the required strict
field(s): llvmCgAvxEnabled`` under a compiler identifying as GHC
9.8.4 -- is real per-build variance, not package-db skew:
``ghc --show-iface`` on Linux NixOS GHC 9.8.4 PROVES its
``LlvmCgConfig`` carries ``llvmCgAvxEnabled``, while macOS Nix GHC
9.8.4 omits it, so no ``__GLASGOW_HASKELL__ >= 910`` CPP pair can
cover all three shapes (macOS 9.8.4 without, Linux 9.8.4 with, 9.14
with). The fix is pure Haskell: ``mkLlvmCgConfig`` starts from
``GHC.Driver.Config.CmmToLlvm.initLlvmCgConfig`` (identical
``Logger -> LlvmConfigCache -> DynFlags -> IO LlvmCgConfig``
signature on 9.8.4 and 9.14) and overrides only portable fields via
record update, never naming the AVX slot -- no CPP, no
``-DHAVE_LLVM_CG_AVX_ENABLED`` Makefile probe, standalone builds
stay flag-free. This triad pins the shape-agnostic case per
compiler instead: ``test_00`` builds the driver alone WITH
``-package ghc`` on each discovered GHC (the ``:267`` regression
proper; macOS 9.8.4 covers the field-absent shape, 9.14 the
field-present shape, Linux 9.8.4 compiles by construction), the 9.8
finder additionally probes the bare ``ghc`` name ``make`` itself
resolves via ``command -v ghc`` (the task-87221 silent-skip hole),
and every ``.ghcup``/store probe is ``OSError``-hardened.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = [
    "LlvmBitcodeDriver.hs",
    "LlvmBitcodeWriter.hs",
    "LlvmBitcodeReader.hs",
    "LlvmBitcodeAst.hs",
    "LlvmBitcodeWriterCheck.hs",
    "CmmLlvmToBitcodeCheck.hs",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300
CHECK_TIMEOUT = 1500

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

# Extra link flags by platform. Probes linking the GHC API need
# libcrypto on Linux, while macOS frameworks need no such flag.
LINK_EXTRA = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "P1 tiny module round-trips to itself",
    "P2 emission is deterministic with wrapperless magic",
    "P3 summary flag and table entries survive",
    "N1 bad magic is refused",
    "N2 truncation is refused",
    "N3 trailing garbage is refused",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W223 probe: writer/reader fail-closed boundary triad.
--
-- Exercises only the compiler-agnostic bitcode boundary (deterministic
-- emission and total refusal of corrupt input). Every fixture is
-- self-authored; the driver GHC-API embedding differences (9.8 vs 9.14)
-- are covered by the strict-compilation leg, not by this probe.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)

import qualified Data.ByteString as BS
import Data.Either (isLeft)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

i32 :: LlvmType
i32 = TyInt 32

retZero :: LlvmFunc
retZero = LlvmFunc
  { funName = "main"
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = i32
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [LlvmBlock "entry" [IRet (Just (i32, ValConst (ConstInt i32 0)))]]
  }

tiny :: LlvmModule
tiny = LlvmModule
  { modTriple = ""
  , modDataLayout = ""
  , modSourceFile = "tiny"
  , modGlobals = []
  , modAliases = []
  , modFuncs = [retZero]
  , modThinLtoSummary = False
  }

thin :: LlvmModule
thin = tiny { modThinLtoSummary = True }

withGlob :: LlvmModule
withGlob = tiny
  { modGlobals =
      [ LlvmGlobal "g_counter" LInternal VDefault False i32
          (Just (ConstInt i32 0)) Nothing (Just 4) UANone []
      ]
  , modAliases =
      [ LlvmAlias "g_alias" LInternal VDefault i32 "g_counter" UANone ]
  }

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("P1 tiny module round-trips to itself", pure
      (thawBitcode (encodeModule tiny) == Right tiny
        && thawBitcode (encodeModule withGlob) == Right withGlob))
  , ("P2 emission is deterministic with wrapperless magic", pure
      (encodeModule tiny == encodeModule tiny
        && encodeModule withGlob == encodeModule withGlob
        && BS.take 4 (encodeModule tiny) == BS.pack [0x42, 0x43, 0xC0, 0xDE]
        && thawBitcode (encodeModule thin) == Right thin))
  , ("P3 summary flag and table entries survive", pure
      ((case thawBitcode (encodeModule thin) of
        Right m -> modThinLtoSummary m
        Left _ -> False)
      && (case thawBitcode (encodeModule withGlob) of
        Right m -> length (modGlobals m) == 1 && length (modAliases m) == 1
            && not (modThinLtoSummary m)
        Left _ -> False)
      && (case thawBitcode (encodeModule tiny) of
        Right m -> modSourceFile m == "tiny"
        Left _ -> False)))
  , ("N1 bad magic is refused", pure
      (isLeft (thawBitcode BS.empty)
        && isLeft (thawBitcode (BS.pack [0x00, 0x01, 0x02, 0x03]))
        && isLeft (thawBitcode (BS.pack [0xDE, 0xC0, 0x17, 0x0B]))))
  , ("N2 truncation is refused", pure
      (let bs = encodeModule tiny
       in isLeft (thawBitcode (BS.take (BS.length bs - 1) bs))
        && isLeft (thawBitcode (BS.take (BS.length bs `div` 2) bs))))
  , ("N3 trailing garbage is refused", pure
      (isLeft (thawBitcode (BS.append (encodeModule tiny) (BS.pack [0x00])))
        && isLeft (thawBitcode
              (BS.append (encodeModule withGlob) (BS.pack [0xFF])))))
  ]

main :: IO ()
main = do
  results <- mapM runLeg legs
  if and results then exitSuccess else do
    hPutStrLn stderr "w223 probe legs failed"
    exitFailure
"""


def _which_all(*names: str) -> list[str]:
    found: list[str] = []
    for name in names:
        try:
            path = shutil.which(name)
        except OSError:
            path = None
        if path:
            found.append(path)
    try:
        ghcup = Path.home() / ".ghcup" / "bin"
    except (OSError, RuntimeError):
        return found
    for name in names:
        cand = ghcup / name
        try:
            ok = cand.is_file() and os.access(cand, os.X_OK)
        except OSError:
            continue
        if ok:
            cand_s = str(cand)
            if cand_s not in found:
                found.append(cand_s)
    return found


def _store_ghcs(pattern: str) -> list[str]:
    """Nix-store GHC candidates; OSError-hardened (absent/denied store)."""
    try:
        if not Path("/nix/store").is_dir():
            return []
    except OSError:
        return []
    try:
        return sorted(str(p) for p in Path("/nix/store").glob(pattern))
    except OSError:
        return []


def _version_of(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return ""
    return (proc.stdout or b"").decode("utf-8", "replace")


def _find_ghc98() -> str | None:
    # NOTE (w230/w233): the bare "ghc" name is probed deliberately. ``make
    # check-llvm-bitcode-build`` resolves its compiler via
    # ``command -v ghc`` (PINNED_GHC fallback), so a host whose only
    # GHC 9.8.4 answers to the unversioned name must still be covered
    # here -- otherwise the 9.8 leg silently skips while ``make`` uses
    # exactly that compiler (the task-87221 hole).
    cands: list[str] = []
    env = os.environ.get("GHC98_BIN")
    if env:
        cands.append(env)
    pinned = os.environ.get("PINNED_GHC")
    if pinned:
        cands.append(pinned)
    cands.extend(_store_ghcs("*-ghc-9.8.4/bin/ghc"))
    cands.extend(_which_all("ghc-9.8.4", "ghc-9.8", "ghc"))
    for cand in cands:
        if "9.8.4" in _version_of(cand):
            return cand
    return None


def _find_ghc914() -> str | None:
    cands: list[str] = []
    pinned = os.environ.get("PINNED_GHC")
    if pinned:
        cands.append(pinned)
    cands.extend(_store_ghcs("*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    cands.extend(_which_all("ghc-9.14", "ghc-9.14.1", "ghc"))
    for cand in cands:
        if "9.14" in _version_of(cand):
            return cand
    return None


def _build_root() -> Path:
    env = os.environ.get("BUILD_ROOT")
    if env:
        return Path(env)
    return ROOT / ".build"


def _pinned_oracles_present() -> bool:
    """Whether the pinned LLVM/GHC oracles the Check binary needs exist."""
    for var, default in (
            ("LLVM21_BIN",
             "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"),
            ("LLVM16_BIN",
             "/nix/store/1hy3d8aydg0cvzzi8yvj976p7j9cbxpm-llvm-16.0.6/bin"),
            ("CLANG_BIN",
             "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"),
            ("GHC_BIN",
             "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")):
        path = Path(os.environ.get(var, default))
        if not path.exists():
            return False
    return True


def _run(argv: list[str], cwd: Path, timeout_s: int,
         extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd), env=env)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def _ghc_build(ghc: str, objdir: Path, src: str, binary: Path | None) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + ["-package", "ghc", "-outputdir",
                                    str(objdir), "-inative-hs/llvm",
                                    "--make", src])
    if binary is not None:
        argv += ["-o", str(binary)] + LINK_EXTRA
    else:
        argv += ["-c"]
    return _run(argv, ROOT, BUILD_TIMEOUT)


def _native_hs_artifacts() -> set[str]:
    found: set[str] = set()
    for ext in ("*.hi", "*.o", "*.dyn_hi", "*.dyn_o"):
        for path in (ROOT / "native-hs").rglob(ext):
            found.add(str(path.relative_to(ROOT)))
    return found


# The three link builds mirror ``make check-llvm-bitcode-build`` (same
# sources, same ``-inative-hs/llvm`` closure) with the triad strict
# pins; the reader module (imported by no Check binary) is compiled
# ``-c`` so every owned file is covered.
LINK_BUILDS = [
    ("native-hs/llvm/LlvmBitcodeDriver.hs", "llvm-bitcode-driver"),
    ("native-hs/llvm/LlvmBitcodeWriterCheck.hs", "LlvmBitcodeWriterCheck"),
    ("native-hs/llvm/CmmLlvmToBitcodeCheck.hs", "CmmLlvmToBitcodeCheck"),
]


class MbW223LlvmBitcodeDriver984TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc98 = _find_ghc98()
        cls.ghc914 = _find_ghc914()
        if cls.ghc98 is None and cls.ghc914 is None:
            raise unittest.SkipTest("no GHC 9.8.4 or 9.14 compiler found")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w223-llvm-driver-98-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.artifacts_before = _native_hs_artifacts()

    def _build_driver(self, ghc: str, tag: str) -> None:
        # Focused :267 regression: the driver alone, WITH -package ghc,
        # per compiler. The AVX-sensitive ``LlvmCgConfig`` construction
        # lives only in this file (now via ``initLlvmCgConfig`` + a
        # portable record update, never naming the AVX slot), so this
        # leg -- not the wider suite build -- is the load-bearing one.
        objdir = self.work / ("obj-driver-only-%s" % tag)
        objdir.mkdir(parents=True, exist_ok=True)
        out = self.work / ("bin-%s" % tag) / "llvm-bitcode-driver-only"
        out.parent.mkdir(parents=True, exist_ok=True)
        proc = _ghc_build(ghc, objdir,
                          "native-hs/llvm/LlvmBitcodeDriver.hs", out)
        self.assertEqual(
            proc.returncode, 0,
            "LlvmBitcodeDriver.hs is not strict-clean under %s:\n%s" % (
                ghc, (proc.stdout or b"").decode(
                    "utf-8", "replace")[-4000:]))

    def test_00_driver_ghc_api_regression(self) -> None:
        """Regression (:267): driver builds WITH -package ghc per GHC."""
        if self.ghc98 is None:
            self.skipTest(
                "SKIPPED 9.8 leg: no GHC 9.8.4 discovered via "
                "GHC98_BIN/PINNED_GHC/nix-store/ghcup/PATH probes; "
                ":267 is NOT covered on this host")
        with self.subTest(ghc="9.8.4", bin=self.ghc98):
            self._build_driver(self.ghc98, "ghc98")
        if self.ghc914 is not None:
            with self.subTest(ghc="9.14", bin=self.ghc914):
                self._build_driver(self.ghc914, "ghc914")

    def _build_owned(self, ghc: str, tag: str) -> None:
        for src, binary in LINK_BUILDS:
            objdir = self.work / ("obj-%s-%s" % (Path(src).stem, tag))
            objdir.mkdir(parents=True, exist_ok=True)
            out = self.work / ("bin-%s" % tag) / binary
            out.parent.mkdir(parents=True, exist_ok=True)
            proc = _ghc_build(ghc, objdir, src, out)
            self.assertEqual(
                proc.returncode, 0,
                "%s is not strict-clean under %s:\n%s" % (
                    src, ghc, (proc.stdout or b"").decode(
                        "utf-8", "replace")[-4000:]))
        objdir = self.work / ("obj-reader-%s" % tag)
        objdir.mkdir(parents=True, exist_ok=True)
        proc = _ghc_build(ghc, objdir,
                          "native-hs/llvm/LlvmBitcodeReader.hs", None)
        self.assertEqual(
            proc.returncode, 0,
            "LlvmBitcodeReader.hs is not strict-clean under %s:\n%s" % (
                ghc, (proc.stdout or b"").decode("utf-8", "replace")[-4000:]))

    def test_01_owned_suite_strict_clean(self) -> None:
        """Regression: the owned suite links strict-clean on 9.8.4 (+9.14)."""
        if self.ghc98 is None:
            self.skipTest("no GHC 9.8.4 compiler found for the 9.8 leg")
        with self.subTest(ghc="9.8.4"):
            self._build_owned(self.ghc98, "ghc98")
        if self.ghc914 is not None:
            with self.subTest(ghc="9.14"):
                self._build_owned(self.ghc914, "ghc914")

    def test_02_probe_triad(self) -> None:
        """Positive (+) and negative (-) bitcode boundary legs on each GHC."""
        ghcs: list[tuple[str, str]] = []
        if self.ghc98 is not None:
            ghcs.append((self.ghc98, "ghc98"))
        if self.ghc914 is not None:
            ghcs.append((self.ghc914, "ghc914"))
        if not ghcs:
            self.skipTest("no GHC compiler found for the probe legs")
        for ghc, tag in ghcs:
            with self.subTest(ghc=tag):
                probe_dir = self.work / ("probe-%s" % tag)
                probe_dir.mkdir(parents=True, exist_ok=True)
                (probe_dir / "Main.hs").write_text(PROBE_SRC,
                                                  encoding="utf-8")
                probe_bin = self.work / ("bin-%s" % tag) / "w223-probe"
                probe_bin.parent.mkdir(parents=True, exist_ok=True)
                objdir = self.work / ("obj-probe-%s" % tag)
                objdir.mkdir(parents=True, exist_ok=True)
                proc = _ghc_build(ghc, objdir, str(probe_dir / "Main.hs"),
                                  probe_bin)
                self.assertEqual(
                    proc.returncode, 0,
                    "probe build failed strict-clean under %s:\n%s" % (
                        ghc, (proc.stdout or b"").decode(
                            "utf-8", "replace")[-4000:]))
                run = _run([str(probe_bin)], ROOT, RUN_TIMEOUT)
                out = (run.stdout or b"").decode("utf-8", "replace")
                self.assertEqual(run.returncode, 0,
                                 "probe failed under %s:\n%s" % (ghc, out[-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg, out)
                self.assertNotIn("FAIL ", out)

    def test_03_writer_check_executes(self) -> None:
        """The phase-A writer Check binary executes green (or skips)."""
        build_root = _build_root()
        check_bin = (build_root / "llvm-bitcode-check" / "bin"
                     / "LlvmBitcodeWriterCheck")
        if not check_bin.is_file():
            self.skipTest(
                "check-llvm-bitcode-build outputs absent; run "
                "make check-llvm-bitcode-build first")
        if not _pinned_oracles_present():
            self.skipTest(
                "pinned LLVM 21/clang/GHC oracles absent; the Check "
                "binary can only execute where make check-llvm-bitcode "
                "passes")
        proc = _run([str(check_bin)], ROOT, CHECK_TIMEOUT)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "LlvmBitcodeWriterCheck failed:\n%s" % out[-4000:])

    def test_04_markers_and_tree_hygiene(self) -> None:
        """Compat markers present; no new .hi/.o under native-hs/."""
        src = (LLVM / "LlvmBitcodeDriver.hs").read_text(encoding="utf-8")
        for marker in (
                "Note [W223 GHC 9.8/9.14 Compat]",
                "Note [W233 job-1655 RCA]",
                "__GLASGOW_HASKELL__ >= 910",
                "LANGUAGE CPP",
                "type PipeM",
                "initLlvmCgConfig",
                "mkSplitUniqSupply"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src)
        writer = (LLVM / "LlvmBitcodeWriter.hs").read_text(encoding="utf-8")
        with self.subTest(marker="Data.List.foldl'"):
            self.assertIn("Data.List.foldl'", writer)
        after = _native_hs_artifacts()
        added = sorted(after - self.artifacts_before)
        self.assertEqual(
            added, [],
            "build polluted native-hs/ with artifacts: %s" % added[:10])
        for artifact in ("Main.hi", "Main.o"):
            with self.subTest(artifact=artifact):
                self.assertFalse(
                    (LLVM / artifact).exists(),
                    "stray %s under native-hs/llvm" % artifact)

