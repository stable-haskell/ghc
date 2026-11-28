#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5A live-run triad: ``common import:`` extensions + driver include-dirs.

Fix 1 regression (``common``/``import:``): the Cabal parser did not
recognise the ``import:`` field, so a ``common language`` stanza carrying
``default-extensions: MagicHash`` (the exact bytestring-0.12.2.0 shape)
was silently dropped. Every downstream driver that recompiled the
library sources from ``libFiles`` then failed deterministically with
``parse error on input '#'``. The ``import`` field is now a known field
and ``expandCommon`` inlines it, so the MagicHash extension reaches both
the library and driver compiles.

Fix 2 regression (driver ``include-dirs``): the bundled driver compiled
library sources under the library stanza's own extensions/cpp-options
but without its ``include-dirs`` as ``-I`` flags, so a package like
containers-0.8 (``#include "containers.h"``) failed the driver leg with
``fatal error: 'containers.h' file not found`` even though the library
leg passed ``-I`` correctly. The driver now passes the library
``include-dirs`` as ``-I``. Installed boot libraries additionally skip
recompiling their unpacked sources entirely (they resolve through the
oracle global DB via ``-package``), which also retires the containers
``Safe``/``Trustworthy`` home-module hazard.

Guard legs drive the real ``ghc-stackage-conformance run-all`` binary
over synthetic seed sdists in temp dirs (no network, hermetic) with the
JVM target pinned to ``--target-ghc none``. The ``.hsc``/``common`` legs
mirror the live Wave-5A probe failures (bytestring MagicHash, containers
headers) and the positive legs keep valid mixed waves working.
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
        "name": "w5a-live-run-mini",
        "upstream": "w5a-live-run-fixture",
        "compiler": "ghc-9.14",
        "packages": [
            {"name": n, "version": v, "hashKind": "none", "hash": "",
             "source": "tier-prefetch", "url": None}
            for n, v in entries
        ]}, ensure_ascii=False), encoding="utf-8")


# Mini package exercising the bytestring-0.12.2.0 shape: extensions live
# in a `common language` stanza pulled in via `import: language`. The
# `42#` literal needs MagicHash; pre-fix the import was dropped and the
# library failed with `parse error on input '#'`.
MINI_COMMON_CABAL = """\
cabal-version: >=1.10
name: mini-common
version: 1.0
common language
  default-language: Haskell2010
  default-extensions: MagicHash
library
  import: language
  hs-source-dirs: src
  exposed-modules: MiniCommon
  build-depends: base >= 4 && < 5, ghc-prim
  default-language: Haskell2010
"""

MINI_COMMON_SRC = """\
module MiniCommon (miniVal) where

import GHC.Exts (Int(I#))
import GHC.Prim (Int#, (+#))

miniVal :: Int
miniVal = I# (42# +# 1#)
"""

MINI_PURE_CABAL = """\
cabal-version: >=1.10
name: mini-pure
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniPure
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
"""

MINI_PURE_SRC = """\
module MiniPure (miniPureVal) where

miniPureVal :: Int
miniPureVal = 7
"""

# Synthetic `Diff` package exercising the driver `include-dirs` path.
# `Diff` has a bundled driver (`Data.Algorithm.Diff.getDiff` checks), so
# a test suite with an unresolvable test-only dep forces the driver
# fallback, which recompiles the library sources. Those sources need the
# `include/` header; pre-fix the driver leg failed with
# `'mini-diff.h' file not found` while the library leg passed.
MINI_DIFF_CABAL = """\
cabal-version: >=1.10
name: Diff
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: Data.Algorithm.Diff
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
  include-dirs: include
test-suite diff-tests
  type: exitcode-stdio-1.0
  hs-source-dirs: test
  main-is: Main.hs
  build-depends: base >= 4 && < 5, Diff, phantom-missing-dep >= 9
  default-language: Haskell2010
"""

MINI_DIFF_SRC = """\
{-# LANGUAGE CPP #-}
module Data.Algorithm.Diff (Diff(..), getDiff) where

#include "mini-diff.h"

data Diff a = Both a a | First a | Second a
  deriving (Eq, Show)

getDiff :: Eq a => [a] -> [a] -> [Diff a]
getDiff [] [] = []
getDiff [] (b:bs) = Second b : getDiff [] bs
getDiff (a:as) [] = First a : getDiff as []
getDiff (a:as) (b:bs)
  | a == b = Both a b : getDiff as bs
  | otherwise = First a : Second b : getDiff as bs
"""

MINI_DIFF_HEADER = """\
/* Fixture header proving driver -I include-dirs. */
#pragma once
#define MINI_DIFF_FIXTURE 1
"""

MINI_DIFF_TEST_MAIN = """\
module Main (main) where

main :: IO ()
main = putStrLn "upstream-should-not-run"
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


def _suites(doc: dict, name: str) -> list[dict]:
    for p in doc.get("packages", []):
        if p.get("name") == name:
            return p.get("suites", [])
    raise AssertionError(f"package {name} missing from campaign report")


class CommonImportRegression(unittest.TestCase):
    """Fix 1 regression: ``common``/``import:`` must carry MagicHash.

    Pre-fix, the ``import: language`` line was misclassified as a field
    continuation, so the common ``default-extensions`` never reached the
    library compile and ``42#`` failed with ``parse error on input '#'``.
    """

    def test_common_magic_hash_library_builds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-common": (MINI_COMMON_CABAL,
                                {"src/MiniCommon.hs": MINI_COMMON_SRC}),
            })
            res = _run_all(root, "mini-common")
        self.assertEqual(
            "built", _build_status(res["doc"], "mini-common"),
            f"mini-common did not build: {res['doc'].get('packages')}")


class DriverIncludeDirsRegression(unittest.TestCase):
    """Fix 2 regression: the driver leg must pass library ``include-dirs``.

    Pre-fix, the bundled-driver recompile of the library sources ran
    without ``-I include``, so ``#include "mini-diff.h"`` failed with
    ``'mini-diff.h' file not found`` while the library leg itself passed.
    """

    def test_diff_driver_passes_with_header(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "Diff": (MINI_DIFF_CABAL,
                         {"src/Data/Algorithm/Diff.hs": MINI_DIFF_SRC,
                          "include/mini-diff.h": MINI_DIFF_HEADER,
                          "test/Main.hs": MINI_DIFF_TEST_MAIN}),
            })
            res = _run_all(root, "Diff")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "Diff"))
        suites = _suites(doc, "Diff")
        self.assertEqual(1, len(suites))
        self.assertEqual("driver", suites[0].get("origin"))
        self.assertEqual(0, suites[0].get("nativeExit"),
                         f"driver detail: {suites[0].get('detail', '')[:500]}")


class LiveRunPositive(unittest.TestCase):
    """Valid waves keep working: common + pure + driver packages build."""

    def test_mixed_common_pure_diff_wave_builds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-common": (MINI_COMMON_CABAL,
                                {"src/MiniCommon.hs": MINI_COMMON_SRC}),
                "mini-pure": (MINI_PURE_CABAL,
                              {"src/MiniPure.hs": MINI_PURE_SRC}),
                "Diff": (MINI_DIFF_CABAL,
                         {"src/Data/Algorithm/Diff.hs": MINI_DIFF_SRC,
                          "include/mini-diff.h": MINI_DIFF_HEADER,
                          "test/Main.hs": MINI_DIFF_TEST_MAIN}),
            })
            res = _run_all(root, "mini-common,mini-pure,Diff")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-common"))
        self.assertEqual("built", _build_status(doc, "mini-pure"))
        self.assertEqual("built", _build_status(doc, "Diff"))
        self.assertEqual(3, doc.get("packageCount"))
        diff_suites = _suites(doc, "Diff")
        self.assertEqual(0, diff_suites[0].get("nativeExit"))
        self.assertIn("target-backend-unavailable",
                      diff_suites[0].get("verdict", ""))

    def test_target_ghc_none_honored_over_ambient_frontend(self) -> None:
        """Regression: ``--target-ghc none`` must reach suite runners even when
        ``.build/frontend/bin/ghc-jvm-frontend`` is present locally (pre-fix,
        ``buildWaves`` ignored ``jvmProbe`` and re-probed ambient artifacts)."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "Diff": (MINI_DIFF_CABAL,
                         {"src/Data/Algorithm/Diff.hs": MINI_DIFF_SRC,
                          "include/mini-diff.h": MINI_DIFF_HEADER,
                          "test/Main.hs": MINI_DIFF_TEST_MAIN}),
            })
            res = _run_all(root, "Diff")
        self.assertIn("pinned: --target-ghc none", res["stdout"])
        self.assertIn("target-backend-unavailable",
                      _suites(res["doc"], "Diff")[0].get("verdict", ""))

    def test_target_ghc_none_positive_native_passes(self) -> None:
        """Positive: valid ``--target-ghc none`` wave still builds native lib & suite."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "Diff": (MINI_DIFF_CABAL,
                         {"src/Data/Algorithm/Diff.hs": MINI_DIFF_SRC,
                          "include/mini-diff.h": MINI_DIFF_HEADER,
                          "test/Main.hs": MINI_DIFF_TEST_MAIN}),
            })
            res = _run_all(root, "Diff")
        self.assertEqual("built", _build_status(res["doc"], "Diff"))
        self.assertEqual(0, _suites(res["doc"], "Diff")[0].get("nativeExit"))

    def test_target_ghc_negative_unknown_option_refused(self) -> None:
        """Negative: missing snapshot & unknown subcommand fail closed without emitting report."""
        binary = str(_require_binary())
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            reports = root / "reports"
            proc_bad_sub = subprocess.run(
                [binary, "bogus-subcommand", "--target-ghc", "none"],
                capture_output=True, text=True, timeout=60,
            )
            self.assertNotEqual(0, proc_bad_sub.returncode)
            proc_missing_snap = subprocess.run(
                [binary, "run-all", "--snapshot", str(root / "missing-snapshot.json"),
                 "--sdists", str(root / "sdists"), "--work", str(root / "work"),
                 "--report-dir", str(reports), "--cabal-dir", str(root / "cabals"),
                 "--target-ghc", "none"],
                capture_output=True, text=True, timeout=60,
            )
        self.assertNotEqual(0, proc_missing_snap.returncode)
        self.assertFalse((reports / "stackage-914-conformance.json").exists())


class LiveRunRefusalNegative(unittest.TestCase):
    """Corrupt inputs fail closed: no crash, no hang, honest buckets."""

    def test_truncated_sdist_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            sdists = root / "sdists"
            cabals = root / "cabals"
            cabals.mkdir(parents=True, exist_ok=True)
            cabal = MINI_PURE_CABAL.replace("mini-pure", "mini-trunc")
            (cabals / "mini-trunc-1.0.cabal").write_text(
                cabal, encoding="utf-8")
            sdists.mkdir(parents=True, exist_ok=True)
            # Truncated gzip: valid header, cut payload.
            (sdists / "mini-trunc-1.0.tar.gz").write_bytes(b"\x1f\x8b\x00")
            _write_mini_snapshot(root / "snapshot.json", [("mini-trunc", "1.0")])
            res = _run_all(root, "mini-trunc")
        status = _build_status(res["doc"], "mini-trunc")
        self.assertTrue(
            status.startswith("unpack-failed"),
            f"expected unpack-failed bucket, got: {status!r}")

    def test_unknown_tier_exits_nonzero(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-pure": (MINI_PURE_CABAL,
                              {"src/MiniPure.hs": MINI_PURE_SRC}),
            })
            binary = str(_require_binary())
            proc = subprocess.run(
                [binary, "run-all",
                 "--snapshot", str(root / "snapshot.json"),
                 "--sdists", str(root / "sdists"),
                 "--work", str(root / "work"),
                 "--report-dir", str(root / "reports"),
                 "--cabal-dir", str(root / "cabals"),
                 "--tiers", "no-such-tier-xyz",
                 "--target-ghc", "none"],
                capture_output=True, text=True, timeout=600)
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("missing seeds", (proc.stdout + proc.stderr).lower())


if __name__ == "__main__":
    unittest.main()
