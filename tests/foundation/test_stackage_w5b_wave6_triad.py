#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5B/6 triad: internal-sublibrary packages share one build unit.

Fix regression (live Wave-5B chain, hashable -> attoparsec): a package
splitting its library across a main ``library`` stanza and a named
internal sublibrary (attoparsec-0.14.4: ``library
attoparsec-internal`` with ``hs-source-dirs: internal`` plus the main
``library`` build-depending on it) silently misbuilt pre-fix. The
parser dropped sublibrary names and the builder compiled only the
first stanza, so the campaign reported ``built`` while registering a
wave unit exposing just the 6 internal modules; the 16 real public
modules were never compiled and every downstream importer (starting
with aeson) failed deterministically with ``missing-module-dep`` for
``Data.Attoparsec.Text`` (proven with a plain-GHC probe against the
campaign package DB). Post-fix ``StackageCabalParser`` folds all
library stanzas into one merged unit (same-package sublibrary
self-references dropped; see Note [Internal sublibraries share one
build unit]) and ``StackageBuilder`` unions every stanza's modules,
sources and options, so the single ``name-ver`` unit exposes the full
module set and downstream resolves.

Guard legs drive the real ``ghc-stackage-conformance run-all`` binary
over synthetic seed sdists in temp dirs (no network, hermetic) with the
JVM target pinned to ``--target-ghc none``. The regression legs mirror
the live failure shape (internal sublibrary under its own source dir
plus a main library depending on it, consumed downstream); the
positive leg proves per-stanza ``cpp-options`` coexist in the merged
compile and internal modules stay importable; the negative legs prove
a genuinely missing module still fails closed deterministically and
corrupt invocations refuse without a report.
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
        "name": "w5b-wave6-mini",
        "upstream": "w5b-wave6-fixture",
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


# Regression seed mirroring attoparsec-0.14.4's shape: a named internal
# sublibrary under its own source dir plus a main library depending on
# it by sublibrary name. Pre-fix the driver compiled only the internal
# stanza, reported ``built``, and registered a unit exposing just the
# internal module; the downstream user then died deterministically with
# ``missing-module-dep`` for ``W5Sublib.Top``. Post-fix the merged unit
# exposes both and both suites run natively with exit 0.
MINI_SUBLIB_CABAL = """\
cabal-version: 2.0
name: w5sublib
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Internal-sublibrary fixture mirroring attoparsec-0.14.4.
build-type: Simple
library w5sublib-internal
  hs-source-dirs: internal
  exposed-modules: W5Sublib.Internal.Buffer
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
library
  exposed-modules: W5Sublib.Top
  build-depends: base >= 4 && < 5, w5sublib-internal
  default-language: Haskell2010
test-suite w5sublib-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, w5sublib
  default-language: Haskell2010
"""

MINI_SUBLIB_BUFFER_HS = """\
module W5Sublib.Internal.Buffer (bufAppend, bufSize) where

bufAppend :: [a] -> [a] -> [a]
bufAppend xs ys = xs ++ ys

bufSize :: [a] -> Int
bufSize = length
"""

MINI_SUBLIB_TOP_HS = """\
module W5Sublib.Top (topCount, topConcat) where

import W5Sublib.Internal.Buffer (bufAppend, bufSize)

topCount :: [[a]] -> Int
topCount = bufSize . concat

topConcat :: [a] -> [a] -> [a]
topConcat = bufAppend
"""

MINI_SUBLIB_MAIN = """\
module Main (main) where

import W5Sublib.Internal.Buffer (bufSize)
import W5Sublib.Top (topConcat, topCount)

main :: IO ()
main = do
  if topCount ["ab", "cde"] /= 5 then error "topCount" else return ()
  if topConcat [1 :: Int] [2] /= [1, 2] then error "topConcat" else return ()
  if bufSize "hello" /= 5 then error "bufSize" else return ()
  putStrLn "w5sublib-ok"
"""

# Downstream consumer: a separate package importing BOTH the public
# and the internal module through the single registered unit. Pre-fix
# its library died with ``missing-module-dep`` for ``W5Sublib.Top``.
MINI_SUBLIB_USER_CABAL = """\
cabal-version: 2.0
name: w5sublib-user
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Downstream consumer of the merged sublibrary unit.
build-type: Simple
library
  hs-source-dirs: src
  exposed-modules: W5SublibUser.Use
  build-depends: base >= 4 && < 5, w5sublib
  default-language: Haskell2010
test-suite w5sublib-user-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, w5sublib-user
  default-language: Haskell2010
"""

MINI_SUBLIB_USER_HS = """\
module W5SublibUser.Use (userCheck) where

import W5Sublib.Internal.Buffer (bufSize)
import W5Sublib.Top (topCount)

userCheck :: [[Char]] -> Bool
userCheck wss = topCount wss == bufSize (concat wss)
"""

MINI_SUBLIB_USER_MAIN = """\
module Main (main) where

import W5SublibUser.Use (userCheck)

main :: IO ()
main = do
  if not (userCheck ["ab", "cde"]) then error "userCheck" else return ()
  putStrLn "w5sublib-user-ok"
"""

# Positive (+) seed: the same sublibrary shape with per-stanza
# ``cpp-options`` defines. Both stanzas' defines must reach the single
# merged compile (``stanzaCppOptions`` union); the suite importing the
# internal module directly (as attoparsec-tests does) checks the sum
# at runtime.
MINI_SUBLIB_EXTRA_CABAL = """\
cabal-version: 2.0
name: w5sublib-extra
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Per-stanza cpp-options coexistence fixture.
build-type: Simple
library w5sublib-extra-internal
  hs-source-dirs: internal
  exposed-modules: W5SublibExtra.Internal.Cfg
  build-depends: base >= 4 && < 5
  cpp-options: -DW5SUBLIB_EXTRA_INTERNAL=7
  default-language: Haskell2010
library
  exposed-modules: W5SublibExtra.Top
  build-depends: base >= 4 && < 5, w5sublib-extra-internal
  cpp-options: -DW5SUBLIB_EXTRA_MAIN=42
  default-language: Haskell2010
test-suite w5sublib-extra-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, w5sublib-extra
  default-language: Haskell2010
"""

MINI_SUBLIB_EXTRA_CFG_HS = """\
{-# LANGUAGE CPP #-}
module W5SublibExtra.Internal.Cfg (internalVal) where

internalVal :: Int
internalVal = W5SUBLIB_EXTRA_INTERNAL
"""

MINI_SUBLIB_EXTRA_TOP_HS = """\
{-# LANGUAGE CPP #-}
module W5SublibExtra.Top (topVal) where

import W5SublibExtra.Internal.Cfg (internalVal)

topVal :: Int
topVal = W5SUBLIB_EXTRA_MAIN + internalVal
"""

MINI_SUBLIB_EXTRA_MAIN = """\
module Main (main) where

import W5SublibExtra.Internal.Cfg (internalVal)
import W5SublibExtra.Top (topVal)

main :: IO ()
main = do
  if internalVal /= 7 then error "stanza define lost" else return ()
  if topVal /= 49 then error "merged defines wrong" else return ()
  putStrLn "w5sublib-extra-ok"
"""

# Negative (-) seed: the sublibrary shape with a genuinely missing
# module in the main stanza. The merge must not mask it: the library
# fails closed with ``missing-module-source`` while the campaign
# itself completes and emits the report.
MINI_SUBLIB_BOGUS_CABAL = """\
cabal-version: 2.0
name: w5sublib-bogus
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Missing-module refusal fixture.
build-type: Simple
library w5sublib-bogus-internal
  hs-source-dirs: internal
  exposed-modules: W5SublibBogus.Internal.Buffer
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
library
  exposed-modules: W5SublibBogus.Missing
  build-depends: base >= 4 && < 5, w5sublib-bogus-internal
  default-language: Haskell2010
"""

MINI_SUBLIB_BOGUS_BUFFER_HS = """\
module W5SublibBogus.Internal.Buffer (bufSize) where

bufSize :: [a] -> Int
bufSize = length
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


class SublibMergeRegression(unittest.TestCase):
    """Fix regression: internal-sublibrary packages share one unit.

    Mirrors the live attoparsec-0.14.4 Wave-5B failure shape: a named
    internal sublibrary under its own source dir plus a main library
    depending on it by sublibrary name. Pre-fix the driver compiled
    only the internal stanza yet reported ``built``, and the downstream
    consumer died with ``missing-module-dep``; post-fix the merged
    unit exposes every module and both suites run natively.
    """

    def test_sublib_and_downstream_build_and_run(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "w5sublib": (MINI_SUBLIB_CABAL,
                             {"internal/W5Sublib/Internal/Buffer.hs":
                              MINI_SUBLIB_BUFFER_HS,
                              "W5Sublib/Top.hs": MINI_SUBLIB_TOP_HS,
                              "tests/Main.hs": MINI_SUBLIB_MAIN}),
                "w5sublib-user": (MINI_SUBLIB_USER_CABAL,
                                  {"src/W5SublibUser/Use.hs":
                                   MINI_SUBLIB_USER_HS,
                                   "tests/Main.hs": MINI_SUBLIB_USER_MAIN}),
            })
            res = _run_all(root, "w5sublib,w5sublib-user")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "w5sublib"),
                         f"w5sublib did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "w5sublib", "w5sublib-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"w5sublib-test did not run natively: {rec!r}")
        self.assertEqual("built", _build_status(doc, "w5sublib-user"),
                         f"w5sublib-user did not build: {doc.get('packages')}")
        urec = _suite_record(doc, "w5sublib-user", "w5sublib-user-test")
        self.assertEqual(
            0, urec.get("nativeExit"),
            f"w5sublib-user-test did not run natively: {urec!r}")

    def test_probe_merges_library_stanzas(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cabals = Path(tmp)
            _write_cabal(cabals, "w5sublib", "1.0", MINI_SUBLIB_CABAL)
            out = _probe(cabals, "w5sublib", "1.0")
        stanzas = out.get("stanzas", "")
        self.assertEqual(1, stanzas.count("library"),
                         f"expected one merged library stanza, got: {stanzas}")
        lib_deps = out.get("libDeps", "")
        self.assertNotIn("w5sublib-internal", lib_deps,
                         f"self sublibrary dep must be dropped: {lib_deps}")
        self.assertIn("base", lib_deps)
        test_deps = out.get("testDeps", "")
        self.assertNotIn("w5sublib-internal", test_deps,
                         f"self sublibrary dep must be dropped: {test_deps}")


class SublibOptionsPositive(unittest.TestCase):
    """Valid (+) per-stanza options coexist in the merged compile.

    The internal and main stanzas carry distinct ``cpp-options``
    defines; both reach the single compile and the suite importing the
    internal module directly (as attoparsec-tests does) checks their
    sum at runtime.
    """

    def test_stanza_and_sublib_defines_coexist(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "w5sublib-extra": (MINI_SUBLIB_EXTRA_CABAL,
                                  {"internal/W5SublibExtra/Internal/Cfg.hs":
                                   MINI_SUBLIB_EXTRA_CFG_HS,
                                   "W5SublibExtra/Top.hs":
                                   MINI_SUBLIB_EXTRA_TOP_HS,
                                   "tests/Main.hs": MINI_SUBLIB_EXTRA_MAIN}),
            })
            res = _run_all(root, "w5sublib-extra")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "w5sublib-extra"),
                         f"w5sublib-extra did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "w5sublib-extra", "w5sublib-extra-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"w5sublib-extra-test did not run natively: {rec!r}")


class SublibBogusNegative(unittest.TestCase):
    """Invalid (-) sublibrary shapes fail closed deterministically."""

    def test_missing_main_module_still_fails_closed(self) -> None:
        """Negative refusal: the merge does not mask a genuinely
        missing module -- the library fails with
        ``missing-module-source`` while the campaign itself completes
        and emits the report."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "w5sublib-bogus": (MINI_SUBLIB_BOGUS_CABAL,
                                   {"internal/W5SublibBogus/Internal/Buffer.hs":
                                    MINI_SUBLIB_BOGUS_BUFFER_HS}),
            })
            res = _run_all(root, "w5sublib-bogus")
        self.assertEqual(0, res["returncode"],
                         "campaign must complete despite the missing module")
        status = _build_status(res["doc"], "w5sublib-bogus")
        self.assertTrue(
            status.startswith("build-failed:missing-module-source"),
            f"missing module must fail closed, got: {status}")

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
