#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5B/7 triad: ``build-type: Configure`` packages run their own script.

Fix regression (live Wave-5B probe, hashable -> ... -> network chain):
a package with top-level ``build-type: Configure`` generates build inputs
with its own ``configure`` script before any compiler runs
(``AC_CONFIG_HEADERS`` materializing e.g. ``include/HsNetworkConfig.h``,
which shipped headers and every ``.hsc`` unconditionally ``#include``).
The driver never ran that script, so the whole class died
deterministically at the first ``.hsc`` with ``fatal error:
'HsNetworkConfig.h' file not found`` (real network-3.2.14.0 probe:
``build-failed:hsc2hs-failure`` on ``Network.Socket.ByteString.IO``),
blocking every downstream package. Post-fix ``StackageBuilder`` runs the
shipped ``configure`` via ``sh`` (bounded, cwd-confined, ``CC`` pinned)
exactly for this class -- mirroring what ``cabal build`` does for
``Setup configure`` -- and a failing script becomes an honest
``configure-failure`` bucket instead of a root-cause-obscuring
``hsc2hs-failure``. ``Simple`` packages are untouched even when they ship
an inert file named ``configure``.

Guard legs drive the real ``ghc-stackage-conformance run-all`` binary
over synthetic seed sdists in temp dirs (no network, hermetic) with the
JVM target pinned to ``--target-ghc none``. The regression leg mirrors
the live network failure shape (a ``Configure`` package whose ``.hsc``
includes a generated header); the positive leg pins the gating narrow
(an inert ``configure`` under ``build-type: Simple`` is never
executed); the negative legs prove a failing ``configure`` refuses
closed with a deterministic bucket and corrupt invocations refuse
without a report.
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
        "name": "w5b-wave7-mini",
        "upstream": "w5b-wave7-fixture",
        "compiler": "ghc-9.14",
        "packages": [
            {"name": n, "version": v, "hashKind": "none", "hash": "",
             "source": "tier-prefetch", "url": None}
            for n, v in entries
        ]}, ensure_ascii=False), encoding="utf-8")


def _write_cabal(tmp: Path, name: str, ver: str, content: str) -> None:
    tmp.mkdir(parents=True, exist_ok=True)
    (tmp / f"{name}-{ver}.cabal").write_text(content, encoding="utf-8")


# Regression seed mirroring network-3.2.14.0's shape: a ``Configure``
# package whose ``.hsc`` includes a header that only the package's own
# ``configure`` script generates. Pre-fix the driver skipped the script
# and the library died deterministically with ``hsc2hs-failure``;
# post-fix the script runs first and the library plus its suite build.
MINI_CFG_CABAL = """\
cabal-version: 2.0
name: w6cfg
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Configure-script header fixture mirroring network-3.2.14.0.
build-type: Configure
library
  hs-source-dirs: src
  exposed-modules: W6Cfg.Gen
  build-depends: base >= 4 && < 5
  include-dirs: include
  default-language: Haskell2010
test-suite w6cfg-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, w6cfg
  default-language: Haskell2010
"""

MINI_CFG_CONFIGURE = """\
#!/bin/sh
set -eu
mkdir -p include
printf '#define W6CFG_VAL 42\\n' > include/W6Cfg.h
"""

MINI_CFG_GEN_HSC = """\
module W6Cfg.Gen (genVal) where
#include "W6Cfg.h"
genVal :: Int
genVal = #{const W6CFG_VAL}
"""

MINI_CFG_MAIN = """\
module Main (main) where

import W6Cfg.Gen (genVal)

main :: IO ()
main = do
  if genVal /= 42 then error "configure header value lost" else return ()
  putStrLn "w6cfg-ok"
"""

# Positive (+) seed: a valid ``Simple`` package shipping an inert file
# named ``configure`` that would fail the build if executed. The driver
# must never run it (gating is on ``build-type: Configure`` alone), so
# the library and its suite build and run cleanly.
MINI_PLAIN_CABAL = """\
cabal-version: 2.0
name: w6plain
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Stray-configure gating fixture.
build-type: Simple
library
  hs-source-dirs: src
  exposed-modules: W6Plain.Add
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
test-suite w6plain-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, w6plain
  default-language: Haskell2010
"""

MINI_PLAIN_CONFIGURE = """\
#!/bin/sh
echo "stray configure must never run" >&2
exit 1
"""

MINI_PLAIN_ADD_HS = """\
module W6Plain.Add (addOne) where

addOne :: Int -> Int
addOne n = n + 1
"""

MINI_PLAIN_MAIN = """\
module Main (main) where

import W6Plain.Add (addOne)

main :: IO ()
main = do
  if addOne 41 /= 42 then error "addOne" else return ()
  putStrLn "w6plain-ok"
"""

# Negative (-) seed: a ``Configure`` package whose script fails. The
# failure must refuse closed with the deterministic
# ``configure-failure`` bucket while the campaign itself completes and
# emits the report.
MINI_BAD_CABAL = """\
cabal-version: 2.0
name: w6cfgbad
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Failing-configure refusal fixture.
build-type: Configure
library
  hs-source-dirs: src
  exposed-modules: W6CfgBad.Only
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
"""

MINI_BAD_CONFIGURE = """\
#!/bin/sh
echo "w6cfgbad configure refuses" >&2
exit 3
"""

MINI_BAD_ONLY_HS = """\
module W6CfgBad.Only (onlyVal) where

onlyVal :: Int
onlyVal = 1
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


class ConfigureRegression(unittest.TestCase):
    """Fix regression: ``Configure`` packages run their own script.

    Mirrors the live network-3.2.14.0 Wave-5B failure shape: a
    ``build-type: Configure`` library whose ``.hsc`` includes a header
    only the package ``configure`` generates. Pre-fix the driver never
    ran the script, so the library died deterministically with
    ``hsc2hs-failure`` (the generated header was missing); post-fix the
    script runs first and the library plus its suite build and run
    natively with exit 0.
    """

    def test_configure_header_unblocks_hsc(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "w6cfg": (MINI_CFG_CABAL,
                          {"configure": MINI_CFG_CONFIGURE,
                           "src/W6Cfg/Gen.hsc": MINI_CFG_GEN_HSC,
                           "tests/Main.hs": MINI_CFG_MAIN}),
            })
            res = _run_all(root, "w6cfg")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "w6cfg"),
                         f"w6cfg did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "w6cfg", "w6cfg-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"w6cfg-test did not run natively: {rec!r}")


class ConfigureStrayPositive(unittest.TestCase):
    """Valid (+) gating: inert ``configure`` under ``Simple`` never runs.

    A valid ``build-type: Simple`` package may still ship a file named
    ``configure`` (here one that exits nonzero). The driver gates
    script execution on the ``Configure`` build type alone, so the
    stray file is ignored and the library plus its boundary suite
    (a one-increment check) build and run natively.
    """

    def test_simple_stray_configure_not_executed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "w6plain": (MINI_PLAIN_CABAL,
                            {"configure": MINI_PLAIN_CONFIGURE,
                             "src/W6Plain/Add.hs": MINI_PLAIN_ADD_HS,
                             "tests/Main.hs": MINI_PLAIN_MAIN}),
            })
            res = _run_all(root, "w6plain")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "w6plain"),
                         f"w6plain did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "w6plain", "w6plain-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"w6plain-test did not run natively: {rec!r}")


class ConfigureRefusalNegative(unittest.TestCase):
    """Invalid (-) configure outcomes fail closed deterministically."""

    def test_failing_configure_refuses_closed(self) -> None:
        """Negative refusal: a ``configure`` script exiting nonzero
        fails the library with the ``configure-failure`` bucket while
        the campaign itself completes and emits the report."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "w6cfgbad": (MINI_BAD_CABAL,
                             {"configure": MINI_BAD_CONFIGURE,
                              "src/W6CfgBad/Only.hs": MINI_BAD_ONLY_HS}),
            })
            res = _run_all(root, "w6cfgbad")
        self.assertEqual(0, res["returncode"],
                         "campaign must complete despite the refusal")
        status = _build_status(res["doc"], "w6cfgbad")
        self.assertTrue(
            status.startswith("build-failed:configure-failure"),
            f"failing configure must fail closed, got: {status}")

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
