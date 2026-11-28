#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5A Wave-4 topological-build triad: hidden boot deps at library
compile time, and stanza-less (implicit-library) ``.cabal`` files.

Fix 1 regression (live Wave-5A ``ansi-terminal`` closure probe): the
112-node closure stalled in Wave 0 on inspection-testing-0.6.3, whose
library stanza ``build-depends`` on the boot package ``ghc`` (GHC-API
imports in ``Test.Inspection.Core``). The driver never passed ``-package``
for a library stanza's direct boot dependencies, relying on default
package exposure -- but the oracle hides the ``ghc`` unit by default, so
every compile died deterministically with ``Could not load module
'GHC.Builtin.Types'. It is a member of the hidden package 'ghc-9.14'``.
The driver now exposes direct boot dependencies via ``-package`` at
library compile time (units already shadowed by a from-source wave build
stay exposed by unit id only, never also by bare name).

Fix 2 regression (same probe): erf-2.0.0.0 carries no ``library`` stanza
header -- its library fields (``exposed-modules``, ``build-depends``,
``hs-source-dirs``) sit at top level next to the package header, which
Cabal reads as an implicit library. The parser produced zero stanzas, so
the closure dropped the package (``resolve: erf-2.0.0.0: no stanzas
parsed``) and poisoned every downstream edge (hedgehog's library needs
erf). The parser now synthesizes the implicit ``library`` stanza from
non-package top-level fields; files that already name a library stanza
are untouched, and files with no library fields still parse to zero
stanzas (honest drop).

Guard legs drive the real ``ghc-stackage-conformance run-all`` binary
over synthetic seed sdists in temp dirs (no network, hermetic) with the
JVM target pinned to ``--target-ghc none``. The regression legs mirror
the live failure shapes (a library importing a hidden-by-default boot
unit; an erf-shaped stanza-less ``.cabal`` with a downstream consumer);
the positive legs prove default-exposed boot deps and explicit stanzas
keep building (including colon-bearing top-level prose, which must stay
top-level rather than leak into the synthesized stanza); the negative
legs prove field-less stanza-less files and corrupt invocations fail
closed deterministically.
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
        "name": "w5a-wave4-mini",
        "upstream": "w5a-wave4-fixture",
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


# Regression seed A mirroring inspection-testing-0.6.3: the library
# stanza depends on the hidden-by-default boot package ``ghc`` and
# imports a GHC-API module. Pre-fix the library compile passed no
# ``-package`` flags, so GHC died deterministically with
# ``Could not load module ... member of the hidden package 'ghc-9.14'``;
# post-fix the direct boot dep is exposed and the library (plus a small
# suite over it) builds and runs natively.
MINI_GHCHIDDEN_CABAL = """\
cabal-version: >=1.10
name: mini-ghchidden
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniGhcHidden
  build-depends: base >= 4 && < 5, ghc
  default-language: Haskell2010
test-suite mini-ghchidden-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, mini-ghchidden
  default-language: Haskell2010
"""

MINI_GHCHIDDEN_HS = """\
module MiniGhcHidden (pluginVal, countPlugins) where

import GHC.Plugins (Plugin (..))

pluginVal :: Int
pluginVal = 1

countPlugins :: [Plugin] -> Int
countPlugins = length
"""

MINI_GHCHIDDEN_MAIN = """\
module Main (main) where

import MiniGhcHidden (countPlugins, pluginVal)

main :: IO ()
main = print (pluginVal, countPlugins [])
"""

# Regression seed B mirroring erf-2.0.0.0: no ``library`` stanza header,
# library fields at top level (including colon-bearing description prose
# that must stay top-level). Pre-fix the file parsed to zero stanzas and
# the closure dropped the package, so the downstream consumer failed with
# a missing module; post-fix both build and the consumer suite runs.
MINI_IMPL_CABAL = """\
cabal-version: >=1.10
name: mini-implicit
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Implicit library fixture mirroring erf-2.0.0.0.
description: No explicit library stanza header.
             color: red, size: big.
build-type: Simple
hs-source-dirs: src
build-depends: base >= 4 && < 5
exposed-modules: MiniImplicit
default-language: Haskell2010
"""

MINI_IMPL_HS = """\
module MiniImplicit (miniImplicitVal) where

miniImplicitVal :: Int
miniImplicitVal = 11
"""

MINI_IMPL_USER_CABAL = """\
cabal-version: >=1.10
name: mini-implicit-user
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniImplicitUser
  build-depends: base >= 4 && < 5, mini-implicit
  default-language: Haskell2010
test-suite mini-implicit-user-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, mini-implicit-user
  default-language: Haskell2010
"""

MINI_IMPL_USER_HS = """\
module MiniImplicitUser (miniImplicitUserVal) where

import MiniImplicit (miniImplicitVal)

miniImplicitUserVal :: Int
miniImplicitUserVal = miniImplicitVal + 31
"""

MINI_IMPL_USER_MAIN = """\
module Main (main) where

import MiniImplicitUser (miniImplicitUserVal)

main :: IO ()
main = print miniImplicitUserVal
"""

# Positive (+) seed: an explicit library stanza over a default-exposed
# boot dep (``containers``) with colon-bearing top-level prose. This
# passed before both fixes and must keep passing after them: no spurious
# implicit stanza is synthesized, continuations stay top-level, and the
# new ``-package`` exposure does not disturb default-exposed units.
MINI_EXPL_CABAL = """\
cabal-version: >=1.10
name: mini-explicit
version: 1.0
license: BSD3
author: Test
maintainer: test@example.com
category: Test
synopsis: Explicit stanza stays explicit.
description: Colon prose stays top-level:
             key: value.
build-type: Simple
library
  hs-source-dirs: src
  exposed-modules: MiniExplicit
  build-depends: base >= 4 && < 5, containers
  default-language: Haskell2010
test-suite mini-explicit-test
  type: exitcode-stdio-1.0
  main-is: Main.hs
  hs-source-dirs: tests
  build-depends: base >= 4 && < 5, mini-explicit
  default-language: Haskell2010
"""

MINI_EXPL_HS = """\
module MiniExplicit (miniExplicitVal) where

import Data.Map (fromList, size)

miniExplicitVal :: Int
miniExplicitVal = size (fromList [(1, 'a'), (2, 'b')])
"""

MINI_EXPL_MAIN = """\
module Main (main) where

import MiniExplicit (miniExplicitVal)

main :: IO ()
main = print miniExplicitVal
"""

# Negative (-) seed: a stanza-less file with NO library fields at all.
# It must still parse to zero stanzas (no spurious synthesis) and stay
# an honest closure drop.
MINI_NOLIB_CABAL = """\
cabal-version: >=1.10
name: mini-nolib
version: 1.0
"""

# Regression seed C mirroring the Wave-0 resume abort: a library whose
# only module is a literate Happy grammar (``MiniResume.ly``). The
# codegen refusal fires before the build dir is created, so the receipt
# exists while the build tree does not. Pre-fix a second ``run-all
# --resume`` over the same work dir died with an uncaught
# ``openDirStream: does not exist`` exception (exit 1, no fresh report);
# post-fix the object glob is total and the resumed run completes.
MINI_RESUME_CABAL = """\
cabal-version: >=1.10
name: mini-resume
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniResume
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
"""

MINI_RESUME_LY = """\
{
module MiniResume (miniResumeVal) where
}
%token
%%

MiniResumeVal : 'x' { 1 }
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


def _run_all_resume(root: Path, tiers: str) -> dict:
    """Re-run the real ``run-all`` binary with ``--resume`` over the same
    work dir (second slice of an interrupted campaign)."""
    binary = str(_require_binary())
    cmd = [binary, "run-all",
           "--snapshot", str(root / "snapshot.json"),
           "--sdists", str(root / "sdists"),
           "--work", str(root / "work"),
           "--report-dir", str(root / "reports"),
           "--cabal-dir", str(root / "cabals"),
           "--tiers", tiers,
           "--target-ghc", "none",
           "--resume"]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=600)
    return {"returncode": proc.returncode,
            "stdout": proc.stdout, "stderr": proc.stderr}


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


class HiddenBootDepRegression(unittest.TestCase):
    """Fix regression: library compiles expose direct boot deps.

    Mirrors the live inspection-testing-0.6.3 Wave-0 failure shape: a
    library stanza depending on the hidden-by-default boot package
    ``ghc``. Pre-fix the compile passed no ``-package`` flags and GHC
    died with ``Could not load module ... hidden package 'ghc-9.14'``;
    post-fix the unit is exposed and the library plus its suite run.
    """

    def test_hidden_boot_import_builds_and_runs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-ghchidden": (MINI_GHCHIDDEN_CABAL,
                                   {"src/MiniGhcHidden.hs": MINI_GHCHIDDEN_HS,
                                    "tests/Main.hs": MINI_GHCHIDDEN_MAIN}),
            })
            res = _run_all(root, "mini-ghchidden")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-ghchidden"),
                         f"mini-ghchidden did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "mini-ghchidden", "mini-ghchidden-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"mini-ghchidden-test did not run natively: {rec!r}")

    def test_probe_names_hidden_boot_dep(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cabals = Path(tmp)
            _write_cabal(cabals, "mini-ghchidden", "1.0",
                         MINI_GHCHIDDEN_CABAL)
            out = _probe(cabals, "mini-ghchidden", "1.0")
        self.assertIn("ghc", out.get("libDeps", ""))


class ImplicitLibraryRegression(unittest.TestCase):
    """Fix regression: stanza-less ``.cabal`` files keep their library.

    Mirrors the live erf-2.0.0.0 closure drop (``no stanzas parsed``):
    top-level library fields with no ``library`` header. Pre-fix the
    consumer failed on the missing module; post-fix the implicit library
    builds and the consumer suite runs natively.
    """

    def test_implicit_library_consumer_runs_natively(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-implicit": (MINI_IMPL_CABAL,
                                  {"src/MiniImplicit.hs": MINI_IMPL_HS}),
                "mini-implicit-user": (
                    MINI_IMPL_USER_CABAL,
                    {"src/MiniImplicitUser.hs": MINI_IMPL_USER_HS,
                     "tests/Main.hs": MINI_IMPL_USER_MAIN}),
            })
            res = _run_all(root, "mini-implicit-user")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-implicit"),
                         f"mini-implicit did not build: {doc.get('packages')}")
        self.assertEqual(
            "built", _build_status(doc, "mini-implicit-user"),
            f"mini-implicit-user did not build: {doc.get('packages')}")
        rec = _suite_record(
            doc, "mini-implicit-user", "mini-implicit-user-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"mini-implicit-user-test did not run natively: {rec!r}")

    def test_probe_synthesizes_library_stanza(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cabals = Path(tmp)
            _write_cabal(cabals, "mini-implicit", "1.0", MINI_IMPL_CABAL)
            out = _probe(cabals, "mini-implicit", "1.0")
        self.assertIn("library", out.get("stanzas", ""))
        self.assertIn("base", out.get("libDeps", ""))
        self.assertEqual("mini-implicit", out.get("cfName", ""))


class ExplicitStanzaPositive(unittest.TestCase):
    """Valid (+) explicit stanzas and default-exposed boot deps unaffected.

    An explicit ``library`` stanza over ``containers`` (default-exposed
    boot unit) with colon-bearing top-level prose keeps building and
    running: no spurious implicit stanza appears, and the new
    ``-package`` exposure does not disturb default exposure.
    """

    def test_explicit_stanza_builds_and_runs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-explicit": (MINI_EXPL_CABAL,
                                  {"src/MiniExplicit.hs": MINI_EXPL_HS,
                                   "tests/Main.hs": MINI_EXPL_MAIN}),
            })
            res = _run_all(root, "mini-explicit")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-explicit"),
                         f"mini-explicit did not build: {doc.get('packages')}")
        rec = _suite_record(doc, "mini-explicit", "mini-explicit-test")
        self.assertEqual(
            0, rec.get("nativeExit"),
            f"mini-explicit-test did not run natively: {rec!r}")

    def test_probe_keeps_single_library_stanza(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cabals = Path(tmp)
            _write_cabal(cabals, "mini-explicit", "1.0", MINI_EXPL_CABAL)
            out = _probe(cabals, "mini-explicit", "1.0")
        stanzas = out.get("stanzas", "")
        self.assertEqual(1, stanzas.count("library"),
                         f"expected one library stanza, got: {stanzas}")
        self.assertIn("containers", out.get("libDeps", ""))


class ResumeRobustnessRegression(unittest.TestCase):
    """Fix regression: ``--resume`` over early-failure receipts completes.

    Mirrors the live Wave-0 sweep abort: an early refusal (codegen tool
    missing) fires before the build dir is created, so the second slice
    resumes a receipt whose build tree does not exist. Pre-fix the
    object glob threw ``openDirStream: does not exist`` as an uncaught
    exception (exit 1, no fresh report); post-fix the resumed run
    completes and re-emits the report with the honest failure bucket.
    """

    def test_resume_over_missing_build_dir_completes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-resume": (MINI_RESUME_CABAL,
                                {"src/MiniResume.ly": MINI_RESUME_LY}),
            })
            first = _run_all(root, "mini-resume")
            status = _build_status(first["doc"], "mini-resume")
            self.assertTrue(
                status.startswith("build-failed"),
                f"expected an honest early refusal, got: {status}")
            self.assertFalse(
                (root / "work" / "build" / "mini-resume-1.0").exists(),
                "early refusal must not create a build tree")
            second = _run_all_resume(root, "mini-resume")
            self.assertEqual(
                0, second["returncode"],
                f"resumed run must complete: {second['stderr'][-800:]}")
            self.assertNotIn("Uncaught exception",
                             second["stdout"] + second["stderr"])
            rep = root / "reports" / "stackage-914-conformance.json"
            self.assertTrue(rep.is_file(), "resumed run must emit a report")


class CorruptRefusalNegative(unittest.TestCase):
    """Invalid (-) stanza-less files and corrupt invocations fail closed."""

    def test_fieldless_file_stays_stanzaless(self) -> None:
        """Negative refusal: a stanza-less file with no library fields
        still parses to zero stanzas -- synthesis must not invent a
        library from a bare package header."""
        with tempfile.TemporaryDirectory() as tmp:
            cabals = Path(tmp)
            _write_cabal(cabals, "mini-nolib", "1.0", MINI_NOLIB_CABAL)
            out = _probe(cabals, "mini-nolib", "1.0")
        self.assertEqual("[]", out.get("stanzas", ""),
                         f"field-less file must stay stanza-less: {out!r}")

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
