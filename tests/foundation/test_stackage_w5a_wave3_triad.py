#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5A Wave-3 topological-build triad: suite compiles see dependency
link flags at Template-Haskell evaluation time, and literate suites resolve
``unlit`` from the live toolchain with the correct ``-pgmL`` spelling.

Fix regressions (live Wave-5A ``w5a-repro`` probe, 7 cached sdists):

1. splitmix-0.1.3.2 ``splitmix-th-test`` failed at suite *compile* time
   with ``Failed to lookup symbol: _splitmix_init`` /
   ``_SecRandomCopyBytes``. The library stanza carries
   ``c-sources: cbits-apple/init.c`` plus ``frameworks: Security`` (macOS),
   and the test-suite evaluates ``newSMGen`` via Template Haskell while
   compiling. The driver passed dependency link flags (``-framework``,
   ``-l``/``-L``) only at *link* time, never at ``--make -no-link`` compile
   time, so the GHCi loader evaluating the splice could not resolve the
   archive C object or the framework. Fixed by passing the loader subset
   (``ghciLoadOpts``) at suite/driver compile time; raw ``ld-options``
   words stay link-only.
2. HUnit-1.6.2.0 suite ``tests`` failed with ``Literate pre-processor:
   could not execute`` because the driver pinned ``unlit`` with the
   lowercase ``-pgml`` spelling, which the campaign GHC silently ignores
   (it reports its own derived lookup instead), and resolved the binary
   from a stale store hash rather than the detected toolchain. Fixed by
   emitting the load-bearing capital-``L`` ``-pgmL`` form and resolving
   ``e4-host-ghc/bin/unlit`` relative to the live toolchain first.

Guard legs drive the real ``ghc-stackage-conformance run-all`` binary over
synthetic seed sdists in temp dirs (no network, hermetic) with the JVM
target pinned to ``--target-ghc none``. The regression legs mirror the
live failure shapes (conditional c-sources + ``frameworks: Security`` with
a TH-evaluating suite; an ``other-modules`` ``.lhs`` source); the positive
legs prove self-contained C-source TH suites and literate suites build and
run natively; the negative legs prove corrupt link flags and corrupt
invocations fail closed deterministically.
"""

from __future__ import annotations

import json
import subprocess
import tarfile
import tempfile
import unittest
from pathlib import Path
import io

ROOT = Path(__file__).resolve().parents[2]
BINARY = ROOT / ".build" / "native-cli" / "bin" / "ghc-stackage-conformance"


def _require_binary() -> Path:
    if not BINARY.is_file():
        raise AssertionError(
            "missing stackage conformance binary "
            "(.build/native-cli/bin/ghc-stackage-conformance); "
            "build with: make stackage-conformance-build"
        )
    return BINARY


def _write_mini_sdist(sdists: Path, name: str, ver: str,
                      files: dict[str, str | bytes]) -> None:
    sdists.mkdir(parents=True, exist_ok=True)
    dest = sdists / f"{name}-{ver}.tar.gz"
    with tarfile.open(dest, "w:gz", format=tarfile.PAX_FORMAT) as tf:
        for rel, content in files.items():
            data = (content if isinstance(content, bytes)
                    else content.encode("utf-8"))
            info = tarfile.TarInfo(f"{name}-{ver}/{rel}")
            info.size = len(data)
            info.mode = 0o644
            tf.addfile(info, io.BytesIO(data))


def _write_mini_snapshot(path: Path, entries: list[tuple[str, str]]) -> None:
    path.write_text(json.dumps({
        "name": "w5a-wave3-mini",
        "upstream": "w5a-wave3-fixture",
        "compiler": "ghc-9.14",
        "packages": [
            {"name": n, "version": v, "hashKind": "none", "hash": "",
             "source": "tier-prefetch", "url": None}
            for n, v in entries
        ]}, ensure_ascii=False), encoding="utf-8")


# Regression seed A mirroring splitmix-0.1.3.2: conditional c-sources plus
# ``frameworks: Security`` on macOS, with a test-suite that evaluates
# library code via Template Haskell at COMPILE time. Pre-fix the suite
# compile omitted dependency link flags, so GHCi failed with
# ``Failed to lookup symbol: _SecRandomCopyBytes`` (and the C-archive
# symbol); post-fix the loader flags ride the compile and the suite runs.
MINI_FFITH_CABAL = """\
cabal-version: >=1.10
name: mini-ffith
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniFfi
  other-modules: MiniFfi.Init
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
  ghc-options: -Wall
  if impl(ghc)
    cpp-options: -DMINI_INIT_C=1
    if os(windows)
      c-sources: cbits/win_init.c
    elif os(osx)
      c-sources: cbits/osx_init.c
      frameworks: Security
    else
      c-sources: cbits/unix_init.c
test-suite mini-ffith-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, template-haskell, mini-ffith
  default-language: Haskell2010
  ghc-options: -Wall
"""

MINI_FFI_HS = """\
module MiniFfi (nextVal) where

import MiniFfi.Init (initialSeed)

nextVal :: IO Double
nextVal = do
  w <- initialSeed
  return (fromIntegral (w `mod` 1000) / 1000.0)
"""

MINI_FFI_INIT_HS = """\
{-# LANGUAGE CPP #-}
module MiniFfi.Init (initialSeed) where

import Data.Word (Word64)

#if defined(MINI_INIT_C)

foreign import ccall "mini_init_seed" initialSeedC :: IO Word64

#else

#endif

initialSeed :: IO Word64
#if defined(MINI_INIT_C)
initialSeed = initialSeedC
#else
initialSeed = return 0x9E3779B97F4A7C15
#endif
"""

MINI_FFI_OSX_C = """\
#include <stdint.h>
#include <Security/SecRandom.h>

uint64_t mini_init_seed(void) {
    uint64_t result;
    int r = SecRandomCopyBytes(kSecRandomDefault, sizeof(uint64_t), &result);
    return r == errSecSuccess ? result : 0xfeed1000;
}
"""

MINI_FFI_UNIX_C = """\
#include <stdint.h>

uint64_t mini_init_seed(void) {
    return 0x9E3779B97F4A7C15ULL;
}
"""

MINI_FFI_WIN_C = """\
#include <stdint.h>

uint64_t mini_init_seed(void) {
    return 0x9E3779B97F4A7C15ULL;
}
"""

MINI_FFITH_MAIN = """\
{-# LANGUAGE TemplateHaskell #-}
module Main (main) where

import Language.Haskell.TH.Syntax

import MiniFfi (nextVal)

main :: IO ()
main = print val where
    val :: Double
    val = $(runIO nextVal >>= lift)
"""

# Regression seed B mirroring HUnit-1.6.2.0 suite ``tests``: the suite
# main is plain ``.hs`` but an ``other-modules`` entry is literate
# (``MiniLitOther.lhs``). Pre-fix the driver passed the ignored lowercase
# ``-pgml`` (resolved from a stale store hash) and GHC died with
# ``Literate pre-processor: could not execute``; post-fix the live
# toolchain's ``unlit`` is pinned via ``-pgmL`` and the suite runs.
MINI_LIT_CABAL = """\
cabal-version: >=1.10
name: mini-lit
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniLitLib
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
test-suite mini-lit-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, mini-lit
  default-language: Haskell2010
  other-modules: MiniLitOther
"""

MINI_LIT_LIB_HS = """\
module MiniLitLib (miniLitLibVal) where

miniLitLibVal :: Int
miniLitLibVal = 5
"""

MINI_LIT_MAIN_HS = """\
module Main (main) where

import MiniLitLib (miniLitLibVal)
import MiniLitOther (miniLitOtherVal)

main :: IO ()
main = print (miniLitLibVal + miniLitOtherVal)
"""

MINI_LIT_OTHER_LHS = """\
> module MiniLitOther (miniLitOtherVal) where
>
> miniLitOtherVal :: Int
> miniLitOtherVal = 37
"""

# Positive (+) seeds: a self-contained c-source library (no frameworks, no
# extra libraries) with a TH-evaluating suite. This is the common case the
# loader-flags fix must not disturb: the archive C object must keep
# resolving at splice-evaluation time on every platform, and the plain
# ``.hs``-only suite must not receive any literate-preprocessor pin (the
# ``-pgmL`` leak guard for TH modules).
MINI_CTH_CABAL = """\
cabal-version: >=1.10
name: mini-cth
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniCth
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
  ghc-options: -Wall
  c-sources: cbits/answer.c
test-suite mini-cth-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, template-haskell, mini-cth
  default-language: Haskell2010
  ghc-options: -Wall
"""

MINI_CTH_HS = """\
module MiniCth (answer) where

foreign import ccall "mini_cth_answer" answerC :: IO Int

answer :: IO Int
answer = answerC
"""

MINI_CTH_C = """\
int mini_cth_answer(void) {
    return 42;
}
"""

MINI_CTH_MAIN = """\
{-# LANGUAGE TemplateHaskell #-}
module Main (main) where

import Language.Haskell.TH.Syntax

import MiniCth (answer)

main :: IO ()
main = print val where
    val :: Int
    val = $(runIO answer >>= lift)
"""

# Negative (-) seed: an unresolvable system link flag on the library
# stanza. The library itself still builds (archives link nothing), but the
# suite executable cannot link and must fail closed with an honest
# ``compile-failure`` bucket: the campaign report is still emitted, the run
# exits zero, nothing crashes or hangs.
MINI_BADLINK_CABAL = """\
cabal-version: >=1.10
name: mini-badlink
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniBadlink
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
  extra-libraries: NoSuchLibXYZ123
test-suite mini-badlink-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, mini-badlink
  default-language: Haskell2010
"""

MINI_BADLINK_HS = """\
module MiniBadlink (miniBadlinkVal) where

miniBadlinkVal :: Int
miniBadlinkVal = 1
"""

MINI_BADLINK_MAIN = """\
module Main (main) where

import MiniBadlink (miniBadlinkVal)

main :: IO ()
main = print miniBadlinkVal
"""


def _stage(root: Path, pkgs: dict[str, tuple[str, dict[str, str]]]) -> None:
    sdists = root / "sdists"
    cabals = root / "cabals"
    cabals.mkdir(parents=True, exist_ok=True)
    for name, (cabal, files) in pkgs.items():
        (cabals / f"{name}-1.0.cabal").write_text(cabal, encoding="utf-8")
        _write_mini_sdist(sdists, name, "1.0",
                          {f"{name}.cabal": cabal, **files})
    _write_mini_snapshot(root / "snapshot.json",
                         [(n, "1.0") for n in pkgs])


def _run_all(root: Path, tiers: str) -> dict:
    """Run the real ``run-all`` binary with the JVM target pinned off."""
    binary = str(_require_binary())
    cmd = [binary, "run-all",
           "--snapshot", str(root / "snapshot.json"),
           "--sdists", str(root / "sdists"),
           "--work", str(root / "work"),
           "--report-dir", str(root / "reports"),
           "--cabal-dir", str(root / "cabals"),
           "--tiers", tiers,
           "--target-ghc", "none"]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=600)
    rep = root / "reports" / "stackage-914-conformance.json"
    if not rep.is_file():
        raise AssertionError(
            f"run-all produced no report (exit={proc.returncode}): "
            f"stdout={proc.stdout[-800:]} stderr={proc.stderr[-800:]}")
    return {"returncode": proc.returncode,
            "stdout": proc.stdout, "stderr": proc.stderr,
            "doc": json.loads(rep.read_text(encoding="utf-8"))}


def _build_status(doc: dict, name: str) -> str:
    for p in doc.get("packages", []):
        if p.get("name") == name:
            return p.get("buildStatus", "")
    raise AssertionError(f"package {name} missing from campaign report")


def _suite_record(doc: dict, name: str, suite: str) -> dict:
    for p in doc.get("packages", []):
        if p.get("name") == name:
            for s in p.get("suites", []):
                if s.get("suite") == suite:
                    return s
    raise AssertionError(
        f"suite {suite} of package {name} missing from campaign report")


class FfiFrameworkRegression(unittest.TestCase):
    """Fix regression: dependency link flags reach suite TH evaluation.

    Mirrors the live splitmix-0.1.3.2 ``splitmix-th-test`` failure shape:
    conditional c-sources plus ``frameworks: Security`` on macOS, with the
    suite evaluating library FFI code via Template Haskell at compile time.
    Pre-fix the compile omitted ``-framework Security`` (link flags rode
    the link line only) and GHCi failed deterministically with
    ``Failed to lookup symbol: _SecRandomCopyBytes``.
    """

    def test_ffi_th_suite_runs_natively(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-ffith": (MINI_FFITH_CABAL,
                               {"src/MiniFfi.hs": MINI_FFI_HS,
                                "src/MiniFfi/Init.hs": MINI_FFI_INIT_HS,
                                "cbits/osx_init.c": MINI_FFI_OSX_C,
                                "cbits/unix_init.c": MINI_FFI_UNIX_C,
                                "cbits/win_init.c": MINI_FFI_WIN_C,
                                "tests/Main.hs": MINI_FFITH_MAIN}),
            })
            res = _run_all(root, "mini-ffith")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-ffith"),
                         f"mini-ffith did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "mini-ffith", "mini-ffith-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"mini-ffith-test did not run natively: {rec!r}")


class LiteratePreprocessorRegression(unittest.TestCase):
    """Fix regression: literate suites resolve ``unlit`` from the toolchain.

    Mirrors the live HUnit-1.6.2.0 suite ``tests`` failure shape: a plain
    ``.hs`` main with a literate ``other-modules`` source. Pre-fix the
    driver pinned the preprocessor with the ignored lowercase ``-pgml``
    (resolved from a stale store hash) and GHC died deterministically with
    ``Literate pre-processor: could not execute``; post-fix the live
    toolchain's ``unlit`` is pinned via ``-pgmL``.
    """

    def test_lhs_other_module_suite_runs_natively(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-lit": (MINI_LIT_CABAL,
                             {"src/MiniLitLib.hs": MINI_LIT_LIB_HS,
                              "tests/Main.hs": MINI_LIT_MAIN_HS,
                              "tests/MiniLitOther.lhs": MINI_LIT_OTHER_LHS}),
            })
            res = _run_all(root, "mini-lit")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-lit"),
                         f"mini-lit did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "mini-lit", "mini-lit-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"mini-lit-test did not run natively: {rec!r}")


class SelfContainedCSourcePositive(unittest.TestCase):
    """Valid (+) self-contained C-source TH suites keep working.

    No frameworks or extra libraries are involved, so this passed before
    the loader-flags fix on every platform and must keep passing after it:
    the archive C object resolves at splice-evaluation time, and the plain
    ``.hs``-only TH suite receives no literate-preprocessor pin (the
    ``-pgmL`` leak guard for Template-Haskell modules holds).
    """

    def test_self_contained_th_suite_runs_natively(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-cth": (MINI_CTH_CABAL,
                             {"src/MiniCth.hs": MINI_CTH_HS,
                              "cbits/answer.c": MINI_CTH_C,
                              "tests/Main.hs": MINI_CTH_MAIN}),
            })
            res = _run_all(root, "mini-cth")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-cth"),
                         f"mini-cth did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "mini-cth", "mini-cth-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"mini-cth-test did not run natively: {rec!r}")
        self.assertEqual(1, doc.get("packageCount"))


class CorruptLinkRefusalNegative(unittest.TestCase):
    """Invalid (-) link flags and corrupt invocations fail closed."""

    def test_unknown_extra_library_fails_closed(self) -> None:
        """Negative refusal: an unresolvable ``extra-libraries`` entry is an
        honest ``compile-failure`` bucket, never a crash, hang, or fake
        pass; the campaign report is still emitted."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-badlink": (MINI_BADLINK_CABAL,
                                 {"src/MiniBadlink.hs": MINI_BADLINK_HS,
                                  "tests/Main.hs": MINI_BADLINK_MAIN}),
            })
            res = _run_all(root, "mini-badlink")
        self.assertEqual(0, res["returncode"],
                         "run-all itself must exit zero on suite link refusal")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-badlink"),
                         "library must build; only the suite link is corrupt")
        rec = _suite_record(doc, "mini-badlink", "mini-badlink-test")
        self.assertTrue(
            rec.get("verdict", "").startswith("compile-failure"),
            f"expected compile-failure bucket, got: {rec!r}")
        self.assertIsNone(
            rec.get("nativeExit"),
            f"refused suite must never report a native exit: {rec!r}")

    def test_missing_snapshot_refused_without_report(self) -> None:
        """Negative refusal: missing snapshot exits nonzero, no report."""
        binary = str(_require_binary())
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            reports = root / "reports"
            proc = subprocess.run(
                [binary, "run-all", "--snapshot", str(root / "missing.json"),
                 "--sdists", str(root / "sdists"), "--work", str(root / "work"),
                 "--report-dir", str(reports),
                 "--cabal-dir", str(root / "cabals"),
                 "--target-ghc", "none"],
                capture_output=True, text=True, timeout=60,
            )
        self.assertNotEqual(0, proc.returncode)
        self.assertFalse((reports / "stackage-914-conformance.json").exists())


if __name__ == "__main__":
    unittest.main()


