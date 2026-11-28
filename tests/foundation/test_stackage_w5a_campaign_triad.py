#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5A campaign triad: relative campaign roots + campaign PNG integrity.

Regression 1 (relative campaign roots): ``run-all`` with
invocation-relative ``--work``/``--sdists``/``--report-dir``/``--cabal-dir``
used to fail every from-source library -- the library ``ghc --make`` runs
with the package source dir as cwd, so the relative wave package-DB,
``-outputdir`` and ``.hsc`` inputs resolved under the wrong directory
(``can't find a package database`` / ``openBinaryFile: does not exist``).
The driver now absolutizes campaign roots at startup; a relative-path
mini campaign builds and records absolute receipt paths.

Regression 2 (campaign PNG integrity): ``emitPixelPng`` wrote the
Adler-32 word with its halves swapped, so every non-empty
``pixel-matrix.png`` failed strict zlib/decoder verification. The fixed
emitter's PNG must decompress to exactly one 8px row-block per cell.

Positive legs drive the real binary over synthetic seed sdists in temp
dirs (no network, hermetic): a mixed ``.hsc``/pure/test-suite wave
builds with a fully consistent campaign report, and pixel colors match
the recorded verdicts.

Negative legs: a truncated sdist fails closed as ``unpack-failed`` (the
campaign still completes and emits its report -- no crash, no hang),
and an unknown tier seed exits nonzero with ``missing seeds`` instead
of silently shrinking the campaign.
"""

from __future__ import annotations

import io
import json
import os
import struct
import subprocess
import tarfile
import tempfile
import unittest
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BINARY = ROOT / ".build" / "native-cli" / "bin" / "ghc-stackage-conformance"
REPORT_JSON = ROOT / "docs" / "reports" / "stackage-914-conformance.json"
PIXEL_JSON = ROOT / "docs" / "reports" / "pixel-matrix.json"
PIXEL_PNG = ROOT / "docs" / "reports" / "pixel-matrix.png"

GREEN = bytes((46, 160, 67))
RED = bytes((248, 81, 73))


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
        "name": "w5a-campaign-mini",
        "upstream": "w5a-campaign-fixture",
        "compiler": "ghc-9.14",
        "packages": [
            {"name": n, "version": v, "hashKind": "none", "hash": "",
             "source": "tier-prefetch", "url": None}
            for n, v in entries
        ]}, ensure_ascii=False), encoding="utf-8")


MINI_HSC_CABAL = """\
cabal-version: >=1.10
name: mini-hsc
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniHsc
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
"""

MINI_HSC_SRC = """\
{-# LANGUAGE CPP #-}
module MiniHsc (miniVal, miniTag) where

#if MIN_VERSION_base(4,10,0)
miniTag :: String
miniTag = "modern-base"
#else
miniTag :: String
miniTag = "old-base"
#endif

miniVal :: Int
miniVal = 40 + 2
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

MINI_SUITE_CABAL = """\
cabal-version: >=1.10
name: mini-suite
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniSuite
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
test-suite mini-suite-test
  type: exitcode-stdio-1.0
  hs-source-dirs: test
  main-is: Main.hs
  build-depends: base >= 4 && < 5, mini-suite
  default-language: Haskell2010
"""

MINI_SUITE_LIB = """\
module MiniSuite (miniVal) where

miniVal :: Int
miniVal = 42
"""

MINI_SUITE_MAIN = """\
module Main (main) where

import MiniSuite (miniVal)

main :: IO ()
main = if miniVal == 42 then putStrLn "mini-ok" else error "mini-bad"
"""


def _stage(root: Path, pkgs: dict[str, tuple[str, dict[str, str]]]) -> None:
    """Stage synthetic sdists + cabal cache + snapshot under *root*.

    ``pkgs`` maps name -> (cabal content, {sdist rel path: content}).
    """
    sdists = root / "sdists"
    cabals = root / "cabals"
    cabals.mkdir(parents=True, exist_ok=True)
    for name, (cabal, files) in pkgs.items():
        (cabals / f"{name}-1.0.cabal").write_text(cabal, encoding="utf-8")
        _write_mini_sdist(sdists, name, "1.0",
                          {f"{name}.cabal": cabal, **files})
    _write_mini_snapshot(root / "snapshot.json",
                         [(n, "1.0") for n in pkgs])


def _run_all(root: Path, tiers: str, cwd_relative: bool = False) -> dict:
    """Run the real ``run-all`` binary; return the emitted report doc.

    With *cwd_relative*, invoke with paths relative to *root* (the
    regression shape: pre-fix, every from-source build failed).

    The JVM target is pinned explicitly with ``--target-ghc none`` so
    the suite verdicts stay hermetic: an installed backend under
    ``.build/`` (e.g. a local ``jvm-unknown-java25-ghc`` build) must not
    flip the expected ``target-backend-unavailable`` bucket.
    """
    binary = str(_require_binary())
    pin = ["--target-ghc", "none"]
    if cwd_relative:
        cmd = [binary, "run-all", "--snapshot", "snapshot.json",
               "--sdists", "sdists", "--work", "work",
               "--report-dir", "reports", "--cabal-dir", "cabals",
               "--tiers", tiers] + pin
        proc = subprocess.run(cmd, capture_output=True, text=True,
                              timeout=600, cwd=str(root))
    else:
        cmd = [binary, "run-all",
               "--snapshot", str(root / "snapshot.json"),
               "--sdists", str(root / "sdists"),
               "--work", str(root / "work"),
               "--report-dir", str(root / "reports"),
               "--cabal-dir", str(root / "cabals"),
               "--tiers", tiers] + pin
        proc = subprocess.run(cmd, capture_output=True, text=True,
                              timeout=600)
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


def _receipt_paths(root: Path, receipt: str) -> dict[str, list[str]]:
    vals: dict[str, list[str]] = {}
    for line in (root / "work" / "receipts" / receipt).read_text(
            encoding="utf-8").splitlines():
        if "=" in line:
            key, _, val = line.partition("=")
            vals.setdefault(key, []).append(val)
    return vals


def _png_rows(png: bytes) -> list[bytes]:
    """Decompress IDAT (strict zlib check) and split into pixel rows."""
    pos = 8
    idat = b""
    while pos < len(png):
        ln = struct.unpack(">I", png[pos:pos + 4])[0]
        typ = png[pos + 4:pos + 8]
        pay = png[pos + 8:pos + 8 + ln]
        if typ == b"IDAT":
            idat += pay
        pos += 8 + ln + 4
    raw = zlib.decompress(idat)
    if len(raw) % 49 != 0:
        raise AssertionError(f"pixel rows misaligned: {len(raw)} bytes")
    return [raw[i:i + 49] for i in range(0, len(raw), 49)]


class RelativeRootsRegression(unittest.TestCase):
    """Fix regression: invocation-relative campaign roots must build.

    Pre-fix, ``ghc --make`` ran with the package source dir as cwd while
    the package DB, ``-outputdir`` and ``.hsc`` inputs were still
    invocation-relative, so every from-source library failed with
    ``can't find a package database`` / ``.hsc ... does not exist``.
    """

    def test_relative_work_wave_builds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-hsc": (MINI_HSC_CABAL, {"src/MiniHsc.hsc": MINI_HSC_SRC}),
                "mini-pure": (MINI_PURE_CABAL, {"src/MiniPure.hs": MINI_PURE_SRC}),
            })
            res = _run_all(root, "mini-hsc,mini-pure", cwd_relative=True)
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-hsc"),
                         f"mini-hsc failed: {doc['packages']}")
        self.assertEqual("built", _build_status(doc, "mini-pure"))
        self.assertEqual(2, doc.get("packageCount"))

    def test_relative_receipt_paths_are_absolute(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-hsc": (MINI_HSC_CABAL, {"src/MiniHsc.hsc": MINI_HSC_SRC}),
            })
            res = _run_all(root, "mini-hsc", cwd_relative=True)
            self.assertEqual("built", _build_status(res["doc"], "mini-hsc"))
            vals = _receipt_paths(root, "mini-hsc-1.0.receipt")
        for key in ("receiptSrcDirs", "receiptObjects"):
            paths = [p for p in vals.get(key, []) if p]
            self.assertTrue(paths, f"{key} recorded")
            for p in paths:
                self.assertTrue(os.path.isabs(p),
                                f"receipt path not absolute: {key}={p!r}")


class CampaignPngRegression(unittest.TestCase):
    """Fix regression: the emitted campaign PNG must strictly verify.

    Pre-fix, ``emitPixelPng`` wrote the Adler-32 halves swapped, so
    every non-empty ``pixel-matrix.png`` failed ``zlib.decompress``.
    """

    def test_png_decompresses_to_one_block_per_cell(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-suite": (MINI_SUITE_CABAL,
                               {"src/MiniSuite.hs": MINI_SUITE_LIB,
                                "test/Main.hs": MINI_SUITE_MAIN}),
            })
            res = _run_all(root, "mini-suite")
            png = (root / "reports" / "pixel-matrix.png").read_bytes()
            px = json.loads((root / "reports" / "pixel-matrix.json")
                            .read_text(encoding="utf-8"))
        suites = [s for p in res["doc"]["packages"]
                  for s in p.get("suites", [])]
        self.assertEqual(1, len(suites))
        self.assertEqual(0, suites[0].get("nativeExit"))
        self.assertEqual(3, len(px["cells"]))
        rows = _png_rows(png)
        self.assertEqual(3 * 8, len(rows))


class CampaignWavePositive(unittest.TestCase):
    """Valid waves keep working: consistent report shape and verdict colors."""

    def test_mixed_wave_report_shape_consistent(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-hsc": (MINI_HSC_CABAL, {"src/MiniHsc.hsc": MINI_HSC_SRC}),
                "mini-suite": (MINI_SUITE_CABAL,
                               {"src/MiniSuite.hs": MINI_SUITE_LIB,
                                "test/Main.hs": MINI_SUITE_MAIN}),
            })
            res = _run_all(root, "mini-hsc,mini-suite")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-hsc"))
        self.assertEqual("built", _build_status(doc, "mini-suite"))
        self.assertEqual(2, doc.get("packageCount"))
        self.assertEqual(len(doc["packages"]), doc["packageCount"])
        suites = [s for p in doc["packages"] for s in p.get("suites", [])]
        self.assertEqual(1, len(suites))
        self.assertIn("summary", doc)
        self.assertIn("waveCounts", doc)
        self.assertIn("statusCounts", doc)
        self.assertIn("targetSummary", doc)

    def test_png_colors_match_verdicts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-suite": (MINI_SUITE_CABAL,
                               {"src/MiniSuite.hs": MINI_SUITE_LIB,
                                "test/Main.hs": MINI_SUITE_MAIN}),
            })
            _run_all(root, "mini-suite")
            png = (root / "reports" / "pixel-matrix.png").read_bytes()
            px = json.loads((root / "reports" / "pixel-matrix.json")
                            .read_text(encoding="utf-8"))
        rows = _png_rows(png)
        by_cell = {}
        for i, cell in enumerate(px["cells"]):
            by_cell[(cell["target"], cell["verdict"])] = rows[i * 8][1:4]
        self.assertEqual(GREEN, by_cell[("native-ghc914", "native-pass")])
        self.assertEqual(
            RED, by_cell[("jvm-temurin25",
                          "compile-failure:target-backend-unavailable")])


class LiterateHappyCodegenRegression(unittest.TestCase):
    """Fix regression: literate Happy grammars (``.ly``) need happy.

    Pre-fix, codegen detection only recognized ``.x``/``.y``, so a
    package like haskell-src-exts (``InternalParser.ly`` + ``Build-Tools:
    happy``) misreported ``missing-module-source`` instead of the exact
    ``codegen-tool-missing:happy`` bucket.
    """

    LY_CABAL = """\
cabal-version: >=1.10
name: mini-ly
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniLy
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
"""

    def test_ly_grammar_needs_happy_bucket(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-ly": (self.LY_CABAL,
                            {"src/MiniLy.ly": "-- happy grammar placeholder\n"}),
            })
            res = _run_all(root, "mini-ly")
        status = _build_status(res["doc"], "mini-ly")
        self.assertTrue(
            status.startswith("build-failed:codegen-tool-missing:happy"),
            f"expected codegen-tool-missing:happy, got: {status!r}")
        self.assertIn('".ly"', status)

    def test_unrelated_missing_module_keeps_bucket(self) -> None:
        """Negative: the ``.ly`` change does not swallow the general
        missing-module bucket for genuinely absent sources."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-ghost": (MINI_PURE_CABAL
                               .replace("mini-pure", "mini-ghost")
                               .replace("MiniPure", "MiniGhost"),
                               {"src/Elsewhere.hs": MINI_PURE_SRC}),
            })
            res = _run_all(root, "mini-ghost")
        status = _build_status(res["doc"], "mini-ghost")
        self.assertTrue(
            status.startswith("build-failed:missing-module-source"),
            f"expected missing-module-source, got: {status!r}")


class CampaignRefusalNegative(unittest.TestCase):
    """Corrupt inputs fail closed: honest buckets, complete campaign."""

    def test_truncated_sdist_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "sdists").mkdir(parents=True)
            (root / "cabals").mkdir(parents=True)
            (root / "cabals" / "mini-bad-1.0.cabal").write_text(
                "cabal-version: >=1.10\nname: mini-bad\nversion: 1.0\n"
                "library\n  exposed-modules: MiniBad\n"
                "  build-depends: base >= 4 && < 5\n"
                "  default-language: Haskell2010\n", encoding="utf-8")
            (root / "sdists" / "mini-bad-1.0.tar.gz").write_bytes(
                b"truncated-garbage-not-a-tarball")
            _write_mini_snapshot(root / "snapshot.json", [("mini-bad", "1.0")])
            res = _run_all(root, "mini-bad")
        self.assertEqual(0, res["returncode"])
        status = _build_status(res["doc"], "mini-bad")
        self.assertTrue(status.startswith("unpack-failed"),
                        f"expected unpack-failed bucket, got: {status!r}")

    def test_unknown_tier_seed_exits_nonzero(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "cabals").mkdir(parents=True)
            (root / "sdists").mkdir(parents=True)
            _write_mini_snapshot(root / "snapshot.json", [])
            proc = subprocess.run(
                [str(_require_binary()), "run-all",
                 "--snapshot", str(root / "snapshot.json"),
                 "--sdists", str(root / "sdists"),
                 "--work", str(root / "work"),
                 "--report-dir", str(root / "reports"),
                 "--cabal-dir", str(root / "cabals"),
                 "--tiers", "no-such-pkg-9.9.9"],
                capture_output=True, text=True, timeout=300)
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("missing seeds", proc.stderr + proc.stdout)


if __name__ == "__main__":
    unittest.main()
