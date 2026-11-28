#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5A Wave-5 triad: ``Custom``-setup ``ghc-paths`` configure defines.

Fix regression (live Wave-5A sweep, 76/108 -> 79/108): ghc-paths-0.1.0.12
is a ``Custom``-setup package whose ``Setup.hs`` ``postConf`` hook probes
the configuring GHC (``ghc --print-libdir``, the ``ghc``/``ghc-pkg``
program paths, ``base``'s haddock-html for the doc dir) and generates
``-DGHC_PATHS_GHC`` / ``-DGHC_PATHS_GHC_PKG`` / ``-DGHC_PATHS_LIBDIR`` /
``-DGHC_PATHS_DOCDIR`` ``cpp-options`` that ``GHC/Paths.hs`` needs. Its
``.cabal`` carries no such options. The driver never runs
``Setup``/``configure`` scripts, so pre-fix the library failed
deterministically with ``Data constructor not in scope:
GHC_PATHS_LIBDIR`` (``ghc-compile-failure``); post-fix
``StackageBuilder`` synthesizes the same four defines from the live
toolchain for the package named ``ghc-paths`` (Note [ghc-paths
configure defines]) and the library plus its suite build and run.

Guard legs drive the real ``ghc-stackage-conformance run-all`` binary
over synthetic seed sdists in temp dirs (no network, hermetic) with the
JVM target pinned to ``--target-ghc none``. The regression leg mirrors
the live failure shape (a package named ``ghc-paths`` whose only module
reads the four ``GHC_PATHS_*`` macros); the positive leg proves
stanza-level ``cpp-options`` coexist with the synthesized defines; the
negative legs prove an undefined macro still fails closed
deterministically and corrupt invocations refuse without a report.
"""

from __future__ import annotations

import io
import json
import subprocess
import tarfile
import tempfile
import unittest
from pathlib import Path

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
        "name": "w5a-wave5-mini",
        "upstream": "w5a-wave5-fixture",
        "compiler": "ghc-9.14",
        "packages": [
            {"name": n, "version": v, "hashKind": "none", "hash": "",
             "source": "tier-prefetch", "url": None}
            for n, v in entries
        ]}, ensure_ascii=False), encoding="utf-8")


def _write_cabal(tmp: Path, name: str, ver: str, content: str) -> None:
    tmp.mkdir(parents=True, exist_ok=True)
    (tmp / f"{name}-{ver}.cabal").write_text(content, encoding="utf-8")


def _probe(cabal_dir: Path, pkg: str, ver: str) -> dict[str, str]:
    proc = subprocess.run(
        [str(_require_binary()), "probe-pkg", "--pkg", pkg, "--ver", ver,
         "--cabal-dir", str(cabal_dir)],
        capture_output=True, text=True, timeout=120,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"probe-pkg failed for {pkg}-{ver}: {proc.stderr[-500:]}")
    out: dict[str, str] = {}
    for line in proc.stdout.splitlines():
        if "=" in line:
            key, _, val = line.partition("=")
            val = val.strip()
            if len(val) >= 2 and val.startswith('"') and val.endswith('"'):
                val = val[1:-1]
            out[key.strip()] = val
    return out


# Regression seed mirroring ghc-paths-0.1.0.12: a package NAMED
# ``ghc-paths`` (the synthesis keys on the package name, exactly like
# the live fix) whose only library module reads the four ``Setup``-
# generated ``GHC_PATHS_*`` macros. Pre-fix the driver passed only the
# (empty) stanza ``cpp-options``, so GHC died deterministically with
# ``Data constructor not in scope: GHC_PATHS_LIBDIR``; post-fix the
# library builds and the suite -- which refuses empty defines -- runs
# natively with exit 0.
MINI_GHCPATHS_CABAL = """\
cabal-version: >=1.10
name: ghc-paths
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Configure-defines fixture mirroring ghc-paths-0.1.0.12.
build-type: Custom
library
  hs-source-dirs: src
  exposed-modules: GHC.Paths
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
test-suite ghc-paths-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, ghc-paths
  default-language: Haskell2010
"""

MINI_GHCPATHS_HS = """\
{-# LANGUAGE CPP #-}
module GHC.Paths (
        ghc, ghc_pkg, libdir, docdir
  ) where

libdir, docdir, ghc, ghc_pkg :: FilePath

libdir  = GHC_PATHS_LIBDIR
docdir  = GHC_PATHS_DOCDIR

ghc     = GHC_PATHS_GHC
ghc_pkg = GHC_PATHS_GHC_PKG
"""

MINI_GHCPATHS_MAIN = """\
module Main (main) where

import GHC.Paths (docdir, ghc, ghc_pkg, libdir)

main :: IO ()
main = do
  putStrLn libdir
  if null libdir then error "empty libdir" else return ()
  if null ghc then error "empty ghc" else return ()
  if null ghc_pkg then error "empty ghc_pkg" else return ()
  if null docdir then putStrLn "<no docdir>" else return ()
"""

# Positive (+) seed: the same ``ghc-paths``-named package carrying an
# extra stanza-level ``cpp-options`` define. Both the user stanza
# define and the four synthesized defines must reach the preprocessor
# together (``stanzaCppOptions ++ extraCppOpts``); the suite checks
# both at runtime.
MINI_GHCPATHS_EXTRA_CABAL = """\
cabal-version: >=1.10
name: ghc-paths
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Stanza/synthesized define coexistence fixture.
build-type: Custom
library
  hs-source-dirs: src
  exposed-modules: GHC.Paths
  build-depends: base >= 4 && < 5
  cpp-options: -DMINI_WAVE5_EXTRA=42
  default-language: Haskell2010
test-suite ghc-paths-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, ghc-paths
  default-language: Haskell2010
"""

MINI_GHCPATHS_EXTRA_HS = """\
{-# LANGUAGE CPP #-}
module GHC.Paths (
        ghc, ghc_pkg, libdir, docdir, extraVal
  ) where

libdir, docdir, ghc, ghc_pkg :: FilePath

libdir  = GHC_PATHS_LIBDIR
docdir  = GHC_PATHS_DOCDIR

ghc     = GHC_PATHS_GHC
ghc_pkg = GHC_PATHS_GHC_PKG

extraVal :: Int
extraVal = MINI_WAVE5_EXTRA
"""

MINI_GHCPATHS_EXTRA_MAIN = """\
module Main (main) where

import GHC.Paths (extraVal, libdir)

main :: IO ()
main = do
  putStrLn libdir
  if null libdir then error "empty libdir" else return ()
  if extraVal /= 42 then error "stanza define lost" else return ()
"""

# Negative (-) seed: the ``ghc-paths`` name must not blanket-pass the
# package. A module referencing an undefined ``GHC_PATHS_BOGUS`` macro
# still fails closed deterministically with ``ghc-compile-failure``
# (the campaign itself completes and emits the report).
MINI_GHCPATHS_BOGUS_HS = """\
{-# LANGUAGE CPP #-}
module GHC.Paths (
        ghc, ghc_pkg, libdir, docdir
  ) where

libdir, docdir, ghc, ghc_pkg :: FilePath

libdir  = GHC_PATHS_BOGUS
docdir  = GHC_PATHS_DOCDIR

ghc     = GHC_PATHS_GHC
ghc_pkg = GHC_PATHS_GHC_PKG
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


class GhcPathsRegression(unittest.TestCase):
    """Fix regression: ``Custom``-setup ``ghc-paths`` configure defines.

    Mirrors the live ghc-paths-0.1.0.12 Wave-0 failure shape: a package
    named ``ghc-paths`` whose library reads the four ``Setup``-generated
    ``GHC_PATHS_*`` macros. Pre-fix the driver passed no ``-D`` defines
    and GHC died with ``Data constructor not in scope:
    GHC_PATHS_LIBDIR``; post-fix the synthesized defines build the
    library and the define-gated suite runs natively.
    """

    def test_ghc_paths_builds_and_runs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "ghc-paths": (MINI_GHCPATHS_CABAL,
                              {"src/GHC/Paths.hs": MINI_GHCPATHS_HS,
                               "tests/Main.hs": MINI_GHCPATHS_MAIN}),
            })
            res = _run_all(root, "ghc-paths")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "ghc-paths"),
                         f"ghc-paths did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "ghc-paths", "ghc-paths-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"ghc-paths-test did not run natively: {rec!r}")

    def test_probe_names_ghc_paths_library(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cabals = Path(tmp)
            _write_cabal(cabals, "ghc-paths", "1.0",
                         MINI_GHCPATHS_CABAL)
            out = _probe(cabals, "ghc-paths", "1.0")
        self.assertIn("library", out.get("stanzas", ""))
        self.assertIn("base", out.get("libDeps", ""))
        self.assertEqual("ghc-paths", out.get("cfName", ""))


class GhcPathsDefinesPositive(unittest.TestCase):
    """Valid (+) stanza and synthesized defines coexist.

    The same ``ghc-paths``-named package with an extra stanza-level
    ``cpp-options`` define keeps building and running: the user stanza
    define and the four synthesized defines reach the preprocessor
    together, and the non-empty synthesized values gate the suite.
    """

    def test_stanza_and_synthesized_defines_coexist(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "ghc-paths": (MINI_GHCPATHS_EXTRA_CABAL,
                              {"src/GHC/Paths.hs": MINI_GHCPATHS_EXTRA_HS,
                               "tests/Main.hs": MINI_GHCPATHS_EXTRA_MAIN}),
            })
            res = _run_all(root, "ghc-paths")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "ghc-paths"),
                         f"ghc-paths+extra did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "ghc-paths", "ghc-paths-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"ghc-paths-test did not run natively: {rec!r}")


class GhcPathsBogusNegative(unittest.TestCase):
    """Invalid (-) macros and corrupt invocations fail closed."""

    def test_undefined_macro_still_fails_closed(self) -> None:
        """Negative refusal: the ``ghc-paths`` name is not a blanket
        pass -- a module referencing an undefined ``GHC_PATHS_BOGUS``
        macro still fails deterministically with ``ghc-compile-failure``
        while the campaign itself completes and emits the report."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "ghc-paths": (MINI_GHCPATHS_CABAL,
                              {"src/GHC/Paths.hs": MINI_GHCPATHS_BOGUS_HS,
                               "tests/Main.hs": MINI_GHCPATHS_MAIN}),
            })
            res = _run_all(root, "ghc-paths")
        self.assertEqual(0, res["returncode"],
                         "campaign must complete despite the bad macro")
        status = _build_status(res["doc"], "ghc-paths")
        self.assertTrue(
            status.startswith("build-failed:ghc-compile-failure"),
            f"undefined macro must fail closed, got: {status}")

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
