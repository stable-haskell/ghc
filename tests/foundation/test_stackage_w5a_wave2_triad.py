#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5A Wave-2 topological-build triad: ``other-extensions`` must not be
enabled globally.

Fix regression: the Stackage driver turned every stanza extension field
(``default-extensions``, ``other-extensions`` and legacy ``extensions``)
into active ``-X`` flags. Upstream Cabal treats ``other-extensions`` as
informational only (Hackage feature tracking; GHC never enables it), so a
stanza listing several Safe-Haskell modes there miscompiled. The exact live
Wave-5A probe failure is text-short-0.1.6.1, whose library stanza lists both
``Trustworthy`` and ``Unsafe`` under ``other-extensions`` while
``Data.Text.Short`` carries ``{-# LANGUAGE Trustworthy #-}``: the driver
passed ``-XUnsafe`` globally and GHC rejected the module deterministically
with ``Incompatible Safe Haskell flags! (Unsafe, Trustworthy ...)``. Only
``default-extensions``/``extensions`` are now passed (minus Safe modes);
per-module pragmas apply.

Guard legs drive the real ``ghc-stackage-conformance run-all`` binary over
synthetic seed sdists in temp dirs (no network, hermetic) with the JVM
target pinned to ``--target-ghc none``. The regression leg mirrors the live
text-short failure shape (``other-extensions: Trustworthy, Unsafe`` plus a
``Trustworthy`` pragma); the positive legs prove valid active extensions
(``default-extensions`` and legacy ``extensions``) still reach the compile
and benign ``other-extensions`` entries stay ignored; the negative legs
prove malformed extensions and corrupt invocations fail closed.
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
        "name": "w5a-wave2-mini",
        "upstream": "w5a-wave2-fixture",
        "compiler": "ghc-9.14",
        "packages": [
            {"name": n, "version": v, "hashKind": "none", "hash": "",
             "source": "tier-prefetch", "url": None}
            for n, v in entries
        ]}, ensure_ascii=False), encoding="utf-8")


# Regression seed mirroring text-short-0.1.6.1: the stanza lists two
# Safe-Haskell modes under the informational `other-extensions` field while
# the module selects one of them by pragma. Pre-fix the driver enabled
# `-XUnsafe` globally and GHC failed with
# `Incompatible Safe Haskell flags!`; post-fix the informational field is
# ignored and the pragma governs.
MINI_MODES_CABAL = """\
cabal-version: >=1.10
name: mini-modes
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniModes
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
  other-extensions: Trustworthy, Unsafe
"""

MINI_MODES_SRC = """\
{-# LANGUAGE Trustworthy #-}
module MiniModes (miniModesVal) where

miniModesVal :: Int
miniModesVal = 7
"""

# Positive (+) seeds: extensions from the ACTIVE fields must still reach
# the compile. Neither module carries a pragma, so `42#` only compiles when
# the driver passes the field through. `mini-legacy` covers the deprecated
# `extensions:` spelling.
MINI_ACTIVE_CABAL = """\
cabal-version: >=1.10
name: mini-active
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniActive
  build-depends: base >= 4 && < 5, ghc-prim
  default-language: Haskell2010
  default-extensions: MagicHash
  other-extensions: CPP
"""

MINI_ACTIVE_SRC = """\
module MiniActive (miniActiveVal) where

import GHC.Exts (Int(I#))
import GHC.Prim (Int#, (+#))

miniActiveVal :: Int
miniActiveVal = I# (42# +# 1#)
"""

MINI_LEGACY_CABAL = """\
cabal-version: >=1.10
name: mini-legacy
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniLegacy
  build-depends: base >= 4 && < 5, ghc-prim
  default-language: Haskell2010
  extensions: MagicHash
"""

MINI_LEGACY_SRC = """\
module MiniLegacy (miniLegacyVal) where

import GHC.Exts (Int(I#))

miniLegacyVal :: Int
miniLegacyVal = I# 3#
"""

# Negative (-) seed: a malformed extension name in an ACTIVE field must
# fail the package build closed (honest `build-failed` bucket, campaign
# report still emitted, no crash or hang).
MINI_BAD_EXT_CABAL = """\
cabal-version: >=1.10
name: mini-bad-ext
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniBadExt
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
  default-extensions: NoSuchExtensionXYZ
"""

MINI_BAD_EXT_SRC = """\
module MiniBadExt (miniBadExtVal) where

miniBadExtVal :: Int
miniBadExtVal = 1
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


class OtherExtensionsRegression(unittest.TestCase):
    """Fix regression: ``other-extensions`` must not become ``-X`` flags.

    Pre-fix, the ``other-extensions: Trustworthy, Unsafe`` stanza line (the
    exact text-short-0.1.6.1 shape) enabled ``-XUnsafe`` globally, and the
    module's ``{-# LANGUAGE Trustworthy #-}`` pragma then failed
    deterministically with ``Incompatible Safe Haskell flags!``.
    """

    def test_modes_other_extensions_ignored(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-modes": (MINI_MODES_CABAL,
                               {"src/MiniModes.hs": MINI_MODES_SRC}),
            })
            res = _run_all(root, "mini-modes")
        self.assertEqual(
            "built", _build_status(res["doc"], "mini-modes"),
            f"mini-modes did not build: {res['doc'].get('packages')}")


class ActiveExtensionsPositive(unittest.TestCase):
    """Valid (+) active extensions still reach the compile after the fix.

    Neither module carries a pragma, so the ``42#`` literals only compile
    when ``default-extensions`` (and the legacy ``extensions:`` spelling)
    are passed through; the benign ``other-extensions: CPP`` entry must stay
    ignored instead of breaking the build.
    """

    def test_default_and_legacy_extensions_reach_compile(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-active": (MINI_ACTIVE_CABAL,
                                {"src/MiniActive.hs": MINI_ACTIVE_SRC}),
                "mini-legacy": (MINI_LEGACY_CABAL,
                                {"src/MiniLegacy.hs": MINI_LEGACY_SRC}),
            })
            res = _run_all(root, "mini-active,mini-legacy")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-active"))
        self.assertEqual("built", _build_status(doc, "mini-legacy"))
        self.assertEqual(2, doc.get("packageCount"))


class BadExtensionRefusalNegative(unittest.TestCase):
    """Malformed (-) extensions and corrupt invocations fail closed."""

    def test_unknown_active_extension_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _stage(root, {
                "mini-bad-ext": (MINI_BAD_EXT_CABAL,
                                 {"src/MiniBadExt.hs": MINI_BAD_EXT_SRC}),
            })
            res = _run_all(root, "mini-bad-ext")
        status = _build_status(res["doc"], "mini-bad-ext")
        self.assertTrue(
            status.startswith("build-failed"),
            f"expected build-failed bucket, got: {status!r}")

    def test_missing_snapshot_refused_without_report(self) -> None:
        """Negative refusal: missing snapshot exits nonzero, no report."""
        binary = str(_require_binary())
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            reports = root / "reports"
            proc = subprocess.run(
                [binary, "run-all", "--snapshot", str(root / "missing.json"),
                 "--sdists", str(root / "sdists"), "--work", str(root / "work"),
                 "--report-dir", str(reports), "--cabal-dir", str(root / "cabals"),
                 "--target-ghc", "none"],
                capture_output=True, text=True, timeout=60,
            )
        self.assertNotEqual(0, proc.returncode)
        self.assertFalse((reports / "stackage-914-conformance.json").exists())


if __name__ == "__main__":
    unittest.main()
