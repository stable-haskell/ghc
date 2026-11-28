#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave unit-ids triad: registrations name exact installed unit IDs.

Fix regression (live Wave-5B probes inside ``nix develop``): the wave
package-DB registration wrote ``depends: <name>-<ver>`` from the macro
version table, but nixpkgs GHC uses *hashed* installed unit IDs
(``base-4.19.2.0-89e1``). Every suite compiled against a wave-built
library then died deterministically with ``cannot satisfy -package
<unit>: <unit> is unusable due to missing dependencies:
base-4.19.2.0`` -- pre-fix, the committed Wave-6/Wave-7 triads and the
Wave-8 triad all fail this way under ``nix develop`` while passing
under the oracle 9.14 toolchain (unhashed IDs). Post-fix the driver
resolves each boot dependency to its exact installed unit ID (one
``ghc-pkg dump`` over the toolchain global DB), so ``depends:`` matches
on hashed and unhashed toolchains alike, while ``cabal_macros.h``
``MIN_VERSION_`` entries keep using plain versions.

Guard legs drive the real ``ghc-stackage-conformance run-all`` binary
over synthetic seed sdists in temp dirs (no network, hermetic) with the
JVM target pinned to ``--target-ghc none``. The regression leg mirrors
the live failure shape (a library plus a downstream suite in two
packages); the positive legs pin the repair narrow (multi-wave chains
and CPP version guards keep working); the negative legs prove a
genuinely missing dependency still fails closed and corrupt invocations
refuse without a report.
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
        "name": "wave-unit-ids-mini",
        "upstream": "wave-unit-ids-fixture",
        "compiler": "ghc-9.14",
        "packages": [
            {"name": n, "version": v, "hashKind": "none", "hash": "",
             "source": "tier-prefetch", "url": None}
            for n, v in entries
        ]}, ensure_ascii=False), encoding="utf-8")


# Regression seeds mirroring the live nix-develop failure shape: an
# upstream library plus a downstream package whose library and suite
# both import it. Pre-fix the wave unit's ``depends:`` named an
# unhashed ``base-<ver>`` that never matches the toolchain's installed
# unit ID on hashed toolchains, so the downstream library died with
# ``ghc-compile-failure`` (``cannot satisfy -package ... unusable due
# to missing dependencies``); post-fix the exact installed unit ID is
# registered and the whole chain builds and runs natively.
MINI_UP_CABAL = """\
cabal-version: 2.0
name: wuidbase
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Upstream wave fixture for the unit-ID registration fix.
build-type: Simple
library
  hs-source-dirs: src
  exposed-modules: WuidBase.Item
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
"""

MINI_UP_HS = """\
module WuidBase.Item (Item (..), itemLabel) where

data Item = Item String deriving (Eq, Show)

itemLabel :: Item -> String
itemLabel (Item s) = s
"""

# Positive (+) seed: a mid-chain library plus a suite whose main uses
# a CPP ``MIN_VERSION_base`` guard. The registration fix must not touch
# the macro version table: the guard still expands and the suite runs.
MINI_MID_CABAL = """\
cabal-version: 2.0
name: wuidmid
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Mid-chain fixture with a CPP version guard in its suite.
build-type: Simple
library
  hs-source-dirs: src
  exposed-modules: WuidMid.Wrap
  build-depends: base >= 4 && < 5, wuidbase
  default-language: Haskell2010
test-suite wuidmid-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, wuidmid
  default-language: Haskell2010
"""

MINI_MID_HS = """\
module WuidMid.Wrap (wrapCount) where

import WuidBase.Item (Item (..))

wrapCount :: [Item] -> Int
wrapCount = length
"""

MINI_MID_MAIN = """\
{-# LANGUAGE CPP #-}
module Main (main) where

import WuidBase.Item (Item (..))
import WuidMid.Wrap (wrapCount)

main :: IO ()
main = do
#if MIN_VERSION_base(4,0,0)
  if wrapCount [Item "a", Item "b"] /= 2 then error "wrapCount" else return ()
  putStrLn "wuidmid-ok"
#else
  error "unexpected base version"
#endif
"""

MINI_LEAF_CABAL = """\
cabal-version: 2.0
name: wuidleaf
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Leaf fixture closing a three-wave dependency chain.
build-type: Simple
library
  hs-source-dirs: src
  exposed-modules: WuidLeaf.Top
  build-depends: base >= 4 && < 5, wuidmid
  default-language: Haskell2010
test-suite wuidleaf-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, wuidleaf
  default-language: Haskell2010
"""

MINI_LEAF_HS = """\
module WuidLeaf.Top (leafTotal) where

import WuidBase.Item (Item (..))
import WuidMid.Wrap (wrapCount)

leafTotal :: [[Item]] -> Int
leafTotal = sum . map wrapCount
"""

MINI_LEAF_MAIN = """\
module Main (main) where

import WuidBase.Item (Item (..))
import WuidLeaf.Top (leafTotal)

main :: IO ()
main = do
  if leafTotal [[Item "x"], [Item "y", Item "z"]] /= 3
    then error "leafTotal" else return ()
  putStrLn "wuidleaf-ok"
"""

# Negative (-) seed: a library importing a genuinely missing module.
# Exact-ID registration must not mask real missing dependencies: the
# library fails closed with ``missing-module-dep`` while the campaign
# itself completes and emits the report.
MINI_BAD_CABAL = """\
cabal-version: 2.0
name: wuidbad
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Missing-dependency fixture must fail closed.
build-type: Simple
library
  hs-source-dirs: src
  exposed-modules: WuidBad.Here
  build-depends: base >= 4 && < 5, nosuchpkg-xyz
  default-language: Haskell2010
"""

MINI_BAD_HS = """\
module WuidBad.Here (hereVal) where

import No.Such.Pkg (ghost)

hereVal :: Int
hereVal = ghost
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


class WaveChainRegression(unittest.TestCase):
    """Fix regression: wave ``depends:`` names exact installed unit IDs.

    Mirrors the live ``nix develop`` failure shape (nixpkgs GHC with
    hashed unit IDs): an upstream library plus downstream packages whose
    libraries and suites import it. Pre-fix the registration named an
    unhashed ``base-<ver>`` that matches no installed unit, so every
    downstream unit died with ``ghc-compile-failure`` (``cannot satisfy
    -package ... unusable due to missing dependencies``); post-fix the
    exact installed ID is registered and the libraries plus their suites
    build and run natively with exit 0.
    """

    def test_chain_builds_and_runs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "wuidbase": (MINI_UP_CABAL,
                             {"src/WuidBase/Item.hs": MINI_UP_HS}),
                "wuidmid": (MINI_MID_CABAL,
                            {"src/WuidMid/Wrap.hs": MINI_MID_HS,
                             "tests/Main.hs": MINI_MID_MAIN}),
                "wuidleaf": (MINI_LEAF_CABAL,
                             {"src/WuidLeaf/Top.hs": MINI_LEAF_HS,
                              "tests/Main.hs": MINI_LEAF_MAIN}),
            })
            res = _run_all(root, "wuidbase,wuidmid,wuidleaf")
        doc = res["doc"]
        for pkg in ("wuidbase", "wuidmid", "wuidleaf"):
            self.assertEqual("built", _build_status(doc, pkg),
                             f"{pkg} did not build: {doc.get('packages')}")
        for pkg, suite in (("wuidmid", "wuidmid-test"),
                           ("wuidleaf", "wuidleaf-test")):
            rec = _suite_record(doc, pkg, suite)
            self.assertEqual(
                0, rec.get("nativeExit"),
                f"{suite} did not run natively: {rec!r}")


class MacroTablePositive(unittest.TestCase):
    """Valid (+) shapes keep working after the registration fix."""

    def test_cpp_version_guard_still_expands(self) -> None:
        """The ``MIN_VERSION_base`` CPP guard in the mid-chain suite
        proves the macro version table still carries plain versions:
        the suite compiles (guard expands) and runs natively."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "wuidbase": (MINI_UP_CABAL,
                             {"src/WuidBase/Item.hs": MINI_UP_HS}),
                "wuidmid": (MINI_MID_CABAL,
                            {"src/WuidMid/Wrap.hs": MINI_MID_HS,
                             "tests/Main.hs": MINI_MID_MAIN}),
            })
            res = _run_all(root, "wuidbase,wuidmid")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "wuidmid"),
                         f"wuidmid did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "wuidmid", "wuidmid-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"wuidmid-test did not run natively: {rec!r}")


class MissingDepNegative(unittest.TestCase):
    """Invalid (-) shapes fail closed deterministically."""

    def test_missing_package_still_refused(self) -> None:
        """Negative refusal: exact-ID registration does not mask a
        genuinely missing dependency -- the library fails closed while
        the campaign itself completes and emits the report."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "wuidbad": (MINI_BAD_CABAL,
                            {"src/WuidBad/Here.hs": MINI_BAD_HS}),
            })
            res = _run_all(root, "wuidbad")
        self.assertEqual(0, res["returncode"],
                         "campaign must complete despite the refusal")
        status = _build_status(res["doc"], "wuidbad")
        self.assertTrue(
            status.startswith("build-failed"),
            f"missing dependency must fail closed, got: {status}")

    def test_missing_snapshot_refused_without_report(self) -> None:
        """Negative refusal: a corrupt invocation (missing snapshot)
        exits nonzero and emits no report."""
        binary = str(_require_binary())
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            reports = root / "reports"
            proc = subprocess.run(
                [binary, "run-all", "--snapshot", str(root / "missing.json"),
                 "--sdists", str(root / "sdists"),
                 "--work", str(root / "work"),
                 "--report-dir", str(reports),
                 "--cabal-dir", str(root / "cabals"),
                 "--target-ghc", "none"],
                capture_output=True, text=True, timeout=60,
            )
        self.assertNotEqual(0, proc.returncode)
        self.assertFalse((reports / "stackage-914-conformance.json").exists())


if __name__ == "__main__":
    unittest.main()
