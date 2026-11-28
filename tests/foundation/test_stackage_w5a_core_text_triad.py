#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5A core/text topological-build triad: glued ``if(``/``elif(`` guards
and version-guarded ``.hsc`` preprocessing.

Fix 1 regression: the Stackage Cabal parser treated an indented conditional
whose opening paren glues directly onto the keyword (``if(!arch(...))``,
``if(!impl(ghc >= 8.4))`` -- the exact style used by tasty-1.5.5, the
test-only backbone behind text-2.1.3/vector test suites) as a continuation
of the previous ``build-depends:`` field instead of a conditional. Every
guarded dependency was therefore ingested unconditionally, poisoning
topological wave edges, unit ``depends:`` registration and the generated
``cabal_macros.h`` version table with dependencies the selected
configuration (darwin/aarch64/ghc-9.14) never builds against.

Fix 2 regression: library ``.hsc`` preprocessing ran hsc2hs WITHOUT the
generated ``cabal_macros.h`` auto-include, so every version-guarded ``.hsc``
(clock-0.8.4 ``System.Clock`` on ``MIN_VERSION_base`` -- the live Wave-5A
probe failure) failed deterministically with
``function-like macro 'MIN_VERSION_base' is not defined``. The driver now
passes ``--cflag=-include --cflag=<buildDir/cabal_macros.h>``, matching the
GHC leg's ``-optP-include`` and upstream Cabal behavior.

Guard legs drive the real ``ghc-stackage-conformance probe-pkg`` binary
over fixture ``.cabal`` files in temp dirs (no network, hermetic). The
``.hsc`` legs drive the real ``run-all`` binary over synthetic single-seed
sdists with a seeded ``--cabal-dir`` cache (still no network): a tiny
``mini-hsc`` library whose ``MiniHsc.hsc`` guards on ``MIN_VERSION_base``
fails before the fix and builds after, alongside valid and corrupt
boundary inputs.
"""

from __future__ import annotations

import json
import re
import subprocess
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


TASTY_MINI = """\
cabal-version: >=1.10
name: tasty-mini
version: 1.5.5

flag unix
  description: signal handlers
  default: True

flag terminal-size
  description: terminal size
  default: True

library
  exposed-modules: Test.Tasty
  build-depends:
    base >= 4.9 && < 5,
    containers >= 0.5.8 && < 0.9,
    ansi-terminal >= 0.9 && < 1.2

  if flag(terminal-size) && !arch(wasm32)
    build-depends:
      terminal-size >= 0.3 && < 0.4

  if(!arch(x86_64) && !arch(aarch64) && !arch(ppc64le) && !arch(ppc64) && !arch(s390x) && !arch(riscv64) && !arch(loongarch64))
    build-depends:
      unbounded-delays >= 0.1 && < 0.2

  if(!impl(ghc >= 8.4))
    build-depends: time >= 1.4 && < 1.13

  if !os(windows) && !impl(ghcjs)
    cpp-options: -DUSE_WCWCHILD
    if flag(unix)
      build-depends: unix < 2.9
"""

# elif( glued form plus a genuine unconditional dep, for the positive leg.
ELIF_MINI = """\
cabal-version: >=1.10
name: elif-mini
version: 0.1

library
  exposed-modules: Foo
  build-depends: base < 5
  if(os(windows))
    build-depends: win-only-dep < 1
  elif(os(darwin) || os(freebsd))
    build-depends: posix-dep < 1
  else
    build-depends: fallback-dep < 1
"""


def _write_cabal(tmp: Path, name: str, ver: str, content: str) -> None:
    tmp.mkdir(parents=True, exist_ok=True)
    (tmp / f"{name}-{ver}.cabal").write_text(content, encoding="utf-8")


def _probe_deps(cabal_dir: Path, pkg: str, ver: str) -> dict:
    proc = subprocess.run(
        [str(_require_binary()), "probe-pkg", "--pkg", pkg, "--ver", ver,
         "--cabal-dir", str(cabal_dir)],
        capture_output=True, text=True, timeout=120,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"probe-pkg failed for {pkg}-{ver}: exit={proc.returncode} "
            f"stderr={proc.stderr[:400]}"
        )
    out = proc.stdout
    lib = re.search(r"^libDeps=\[(.*)\]$", out, re.M)
    tst = re.search(r"^testDeps=\[(.*)\]$", out, re.M)
    if lib is None or tst is None:
        raise AssertionError(f"unparseable probe-pkg output: {out[:400]!r}")
    q = re.compile(r'"([^"]+)"')
    return {"libDeps": q.findall(lib.group(1)),
            "testDeps": q.findall(tst.group(1))}


class GluedGuardRegression(unittest.TestCase):
    """The exact tasty-1.5.5 failure shape: ``if(``-guarded deps must be
    excluded on darwin/aarch64/ghc-9.14, not ingested unconditionally."""

    def test_glued_arch_guard_excluded(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            _write_cabal(d, "tasty-mini", "1.5.5", TASTY_MINI)
            deps = _probe_deps(d, "tasty-mini", "1.5.5")
        self.assertNotIn("unbounded-delays", deps["libDeps"])

    def test_glued_impl_guard_excluded(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            _write_cabal(d, "tasty-mini", "1.5.5", TASTY_MINI)
            deps = _probe_deps(d, "tasty-mini", "1.5.5")
        self.assertNotIn("time", deps["libDeps"])


class GluedGuardPositive(unittest.TestCase):
    """Valid guards and unconditional deps keep working after the fix."""

    def test_unconditional_and_true_spaced_guards_kept(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            _write_cabal(d, "tasty-mini", "1.5.5", TASTY_MINI)
            deps = _probe_deps(d, "tasty-mini", "1.5.5")
        for want in ("base", "containers", "ansi-terminal",
                     "terminal-size", "unix"):
            self.assertIn(want, deps["libDeps"])

    def test_glued_elif_selects_darwin_branch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            _write_cabal(d, "elif-mini", "0.1", ELIF_MINI)
            deps = _probe_deps(d, "elif-mini", "0.1")
        self.assertIn("base", deps["libDeps"])
        self.assertIn("posix-dep", deps["libDeps"])
        self.assertNotIn("win-only-dep", deps["libDeps"])
        self.assertNotIn("fallback-dep", deps["libDeps"])

    def test_real_tasty_cabal_excludes_false_guards(self) -> None:
        src = (ROOT / ".build" / "w5a-probe" / "cabals" / "tasty-1.5.5.cabal")
        if not src.is_file():
            self.skipTest("real tasty-1.5.5.cabal not staged locally")
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            (d / "tasty-1.5.5.cabal").write_bytes(src.read_bytes())
            deps = _probe_deps(d, "tasty", "1.5.5")
        self.assertIn("ansi-terminal", deps["libDeps"])
        self.assertNotIn("unbounded-delays", deps["libDeps"])
        self.assertNotIn("time", deps["libDeps"])


class GluedGuardNegative(unittest.TestCase):
    """Corrupt guards fail closed deterministically: no crash, no hang,
    no silent unconditional inclusion."""

    def test_garbage_condition_block_skipped_not_crash(self) -> None:
        bad = (
            "cabal-version: >=1.10\nname: bad-mini\nversion: 0.1\n\n"
            "library\n  exposed-modules: Foo\n  build-depends: base < 5\n"
            "  if(this is not a condition (((\n"
            "    build-depends: phantom-dep < 1\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            _write_cabal(d, "bad-mini", "0.1", bad)
            deps = _probe_deps(d, "bad-mini", "0.1")
        self.assertIn("base", deps["libDeps"])
        self.assertNotIn("phantom-dep", deps["libDeps"])

    def test_glued_guard_hides_unknown_os_branch(self) -> None:
        osf = (
            "cabal-version: >=1.10\nname: os-mini\nversion: 0.1\n\n"
            "library\n  exposed-modules: Foo\n  build-depends: base < 5\n"
            "  if(os(plan9))\n    build-depends: plan9-dep < 1\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            _write_cabal(d, "os-mini", "0.1", osf)
            deps = _probe_deps(d, "os-mini", "0.1")
        self.assertIn("base", deps["libDeps"])
        self.assertNotIn("plan9-dep", deps["libDeps"])

    def test_missing_cabal_file_exits_nonzero(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            proc = subprocess.run(
                [str(_require_binary()), "probe-pkg", "--pkg", "no-such-pkg",
                 "--ver", "9.9.9", "--cabal-dir", tmp],
                capture_output=True, text=True, timeout=120,
            )
        self.assertNotEqual(proc.returncode, 0)


def _write_mini_sdist(sdists: Path, name: str, ver: str,
                     files: dict[str, str]) -> None:
    """Stage a synthetic ``name-ver.tar.gz`` sdist from path->content."""
    import io
    import tarfile
    sdists.mkdir(parents=True, exist_ok=True)
    dest = sdists / f"{name}-{ver}.tar.gz"
    with tarfile.open(dest, "w:gz", format=tarfile.PAX_FORMAT) as tf:
        for rel, content in files.items():
            data = content.encode("utf-8")
            info = tarfile.TarInfo(f"{name}-{ver}/{rel}")
            info.size = len(data)
            info.mode = 0o644
            tf.addfile(info, io.BytesIO(data))


def _write_mini_snapshot(path: Path, entries: list[tuple[str, str]]) -> None:
    doc = {
        "name": "w5a-mini",
        "upstream": "w5a-mini-fixture",
        "compiler": "ghc-9.14",
        "packages": [
            {"name": n, "version": v, "hashKind": "none", "hash": "",
             "source": "tier-prefetch", "url": None}
            for n, v in entries
        ],
    }
    path.write_text(json.dumps(doc), encoding="utf-8")


MINI_HSC_CABAL = """\
cabal-version: >=1.10
name: mini-hsc
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniHsc
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
  ghc-options: -Wall
"""

# Mirrors the live clock-0.8.4 failure shape: a version guard evaluated by
# the C preprocessor inside hsc2hs, which only passes when the driver
# auto-includes the generated cabal_macros.h.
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

MINI_BROKEN_CABAL = """\
cabal-version: >=1.10
name: mini-broken
version: 1.0
library
  hs-source-dirs: src
  exposed-modules: MiniBroken
  build-depends: base >= 4 && < 5
  default-language: Haskell2010
"""

MINI_BROKEN_SRC = """\
{-# LANGUAGE CPP #-}
module MiniBroken (miniBrokenVal) where

#error intentional-fixture-hsc-failure
miniBrokenVal :: Int
miniBrokenVal = 0
"""


def _stage_mini(root: Path, pkgs: dict[str, tuple[str, str, str]]) -> dict:
    """Stage sdists + cabal cache + snapshot for synthetic packages.

    ``pkgs`` maps name -> (cabal content, src filename, src content).
    Returns paths for the run-all invocation.
    """
    sdists = root / "sdists"
    cabals = root / "cabals"
    cabals.mkdir(parents=True, exist_ok=True)
    entries: list[tuple[str, str]] = []
    for name, (cabal, srcname, src) in pkgs.items():
        ver = "1.0"
        entries.append((name, ver))
        (cabals / f"{name}-{ver}.cabal").write_text(cabal, encoding="utf-8")
        files = {f"{name}.cabal": cabal}
        if srcname:
            files[f"src/{srcname}"] = src
        _write_mini_sdist(sdists, name, ver, files)
    snap = root / "snapshot.json"
    _write_mini_snapshot(snap, entries)
    return {"snapshot": snap, "sdists": sdists, "cabals": cabals,
            "work": root / "work", "reports": root / "reports"}


def _run_mini_campaign(paths: dict, tiers: str) -> dict:
    proc = subprocess.run(
        [str(_require_binary()), "run-all",
         "--snapshot", str(paths["snapshot"]),
         "--sdists", str(paths["sdists"]),
         "--work", str(paths["work"]),
         "--report-dir", str(paths["reports"]),
         "--cabal-dir", str(paths["cabals"]),
         "--tiers", tiers],
        capture_output=True, text=True, timeout=600,
    )
    rep = paths["reports"] / "stackage-914-conformance.json"
    if not rep.is_file():
        raise AssertionError(
            f"run-all produced no report (exit={proc.returncode}): "
            f"stdout={proc.stdout[-800:]} stderr={proc.stderr[-800:]}")
    return {"returncode": proc.returncode,
            "doc": json.loads(rep.read_text(encoding="utf-8"))}


def _build_status(doc: dict, name: str) -> str:
    for p in doc.get("packages", []):
        if p.get("name") == name:
            return p.get("buildStatus", "")
    raise AssertionError(f"package {name} missing from campaign report")


class HscMacrosRegression(unittest.TestCase):
    """Fix 2 regression: the exact live failure -- a version-guarded
    ``.hsc`` (clock ``System.Clock`` / ``MIN_VERSION_base``) failed
    ``hsc2hs-failure`` before the header auto-include and builds after."""

    def test_guarded_hsc_library_builds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            paths = _stage_mini(
                Path(tmp),
                {"mini-hsc": (MINI_HSC_CABAL, "MiniHsc.hsc", MINI_HSC_SRC)})
            res = _run_mini_campaign(paths, "mini-hsc")
        self.assertEqual(
            "built", _build_status(res["doc"], "mini-hsc"),
            f"mini-hsc did not build: {res['doc'].get('packages')}")


class HscMacrosPositive(unittest.TestCase):
    """Fix 2 positive: valid multi-package waves with mixed ``.hsc``/pure
    sources still build topologically (boundary: guarded + unguarded
    libraries in one wave)."""

    def test_mixed_hsc_pure_wave_builds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            paths = _stage_mini(
                Path(tmp),
                {"mini-hsc": (MINI_HSC_CABAL, "MiniHsc.hsc", MINI_HSC_SRC),
                 "mini-pure": (MINI_PURE_CABAL, "MiniPure.hs", MINI_PURE_SRC)})
            res = _run_mini_campaign(paths, "mini-hsc,mini-pure")
        doc = res["doc"]
        self.assertEqual("built", _build_status(doc, "mini-hsc"))
        self.assertEqual("built", _build_status(doc, "mini-pure"))
        self.assertEqual(2, doc.get("packageCount"))


class HscMacrosNegative(unittest.TestCase):
    """Fix 2 negative: a corrupt ``.hsc`` fails closed with an honest
    ``build-failed`` bucket (campaign completes, report exists, no crash
    or hang) instead of an unclassified error."""

    def test_broken_hsc_refused_cleanly(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            paths = _stage_mini(
                Path(tmp),
                {"mini-broken": (MINI_BROKEN_CABAL, "MiniBroken.hsc", MINI_BROKEN_SRC)})
            res = _run_mini_campaign(paths, "mini-broken")
        status = _build_status(res["doc"], "mini-broken")
        self.assertTrue(
            status.startswith("build-failed:hsc2hs-failure"),
            f"expected hsc2hs-failure bucket, got: {status!r}")


if __name__ == "__main__":
    unittest.main()
