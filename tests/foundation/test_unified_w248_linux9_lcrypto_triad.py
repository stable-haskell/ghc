#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Linux-9 ``SHA256`` linker fix (job-1681, w248).

Live failure: on NixOS ``x86_64-linux-9`` (job-1681) both
``test_unified_w247_driver_wasmgc_tail_triad`` and
``test_mb_w247_codegen_tail_all_triad`` failed at the probe link with
``MstgCasHasher.o: error: undefined reference to 'SHA256'`` because
``native-hs/jstg/MstgCasHasher.hs`` binds ``CC_SHA256`` on Darwin
(``darwin_HOST_OS``, in libSystem, no extra flags) but OpenSSL ``SHA256``
from ``-lcrypto`` elsewhere. Both w247 probes transitively import the
hasher (driver via ``StackageDiffTriage``, codegen via ``CodeAtom`` /
``MultiArchCasStore`` / ``MachOVerifier``), so the probe executable link
must pass ``-optl-lcrypto`` off Darwin::

    extra_link = ([] if sys.platform == "darwin" else ["-optl-lcrypto"])

Triad mapping:

* regression: both w247 triads pin the non-darwin ``-optl-lcrypto``
  link-flag helper (exact expression above) at the probe link, keep the
  ``OSError``-guarded ``_safe_isfile`` probes, and
  ``test_linux9_ghcup_perm_triad`` still passes cleanly.
* positive (+): a minimal probe importing ``MstgCasHasher`` compiles and
  runs (with the ``extra_link`` logic), and the link-flag selection is
  ``[]`` for ``sys.platform == "darwin"`` vs ``["-optl-lcrypto"]`` for
  ``"linux"``.
* negative (-): omitting ``-optl-lcrypto`` on mocked ``"linux"`` fails
  the helper contract check, and ``_safe_isfile`` fails closed on
  ``ENAMETOOLONG`` / nonexistent paths; zero ``.hi``/``.o`` artifacts
  remain under ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import errno
import importlib.util
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
FOUNDATION = Path(__file__).resolve().parent
W247_DRIVER = FOUNDATION / "test_unified_w247_driver_wasmgc_tail_triad.py"
W247_CODEGEN = FOUNDATION / "test_mb_w247_codegen_tail_all_triad.py"

PINNED_EXPR = '([] if sys.platform == "darwin" else ["-optl-lcrypto"])'

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300


def _safe_isfile(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable/overlong paths."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable/overlong paths."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _extra_link_for(platform: str) -> list[str]:
    """Link-flag selection contract pinned for job-1681."""
    extra_link = ([] if platform == "darwin" else ["-optl-lcrypto"])
    return extra_link


def _check_link_contract(platform: str, flags: list[str]) -> None:
    """Fail unless a non-darwin probe link carries ``-optl-lcrypto``."""
    if platform != "darwin" and "-optl-lcrypto" not in flags:
        raise AssertionError(
            "non-darwin probe link omits -optl-lcrypto (job-1681 SHA256)")


def _load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_isfile(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True, text=True, timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def _include_flags() -> list[str]:
    return [f"-i{d}" for d in sorted((ROOT / "native-hs").iterdir())
            if _safe_isdir(d)]


def _native_artifacts() -> set[str]:
    found = set()
    for top in ("native-hs", "tests"):
        root = ROOT / top
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in root.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


CAS_PROBE = r"""module Main (main) where

import qualified Data.ByteString as B
import MstgCasHasher (hashRaw, hashToHex, sha256)
import System.Exit (exitFailure, exitSuccess)

main :: IO ()
main = do
  let digest = sha256 (B.pack [104, 105])
  let hex = hashToHex (hashRaw (B.pack [104, 105]))
  if B.length digest == 32 && length hex == 64
    then putStrLn "PASS cas-probe/sha256-links" >> exitSuccess
    else putStrLn "FAIL cas-probe/sha256-links" >> exitFailure
"""


class W248Linux9LcryptoTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc984 = _ghc_for("9.8.4")
        if ghc984 is None:
            raise AssertionError(
                "GHC 9.8.4 is required for the w248 lcrypto audit "
                "but no 9.8.4 compiler resolves")
        cls.ghcs: dict[str, str] = {"9.8.4": ghc984}
        found914 = _ghc_for("9.14.1")
        if found914 is not None:
            cls.ghcs["9.14.1"] = found914
        cls.tmp = Path(tempfile.mkdtemp(prefix="w248-linux9-lcrypto-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for version, ghc in cls.ghcs.items():
            probe_dir = cls.tmp / ("casprobe-" + version.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(CAS_PROBE, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "cas-probe"
            extra_link = ([] if sys.platform == "darwin" else ["-optl-lcrypto"])
            cmd = [ghc, "--make", "-Wall", "-Werror", *extra_link,
                   *_include_flags(), str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            build = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                   text=True, timeout=BUILD_TIMEOUT)
            assert build.returncode == 0, (
                "CAS probe build failed on GHC-%s:\n%s"
                % (version, (build.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = (run.stdout or "") + (run.stderr or "")
            cls.probe_rc[version] = run.returncode

    # -- regression: w247 helpers pinned + perm triad green ---------------

    def test_regression_w247_triads_pin_lcrypto_helper(self) -> None:
        """Both w247 triads carry the non-darwin ``-optl-lcrypto`` link."""
        for path in (W247_DRIVER, W247_CODEGEN):
            with self.subTest(triadm=path.name):
                self.assertTrue(_safe_isfile(path), "missing: " + path.name)
                text = path.read_text(encoding="utf-8")
                self.assertIn("-optl-lcrypto", text)
                self.assertIn(PINNED_EXPR, text)
                self.assertIn("MstgCasHasher", text)
                self.assertIn("except OSError", text)

    def test_regression_ghcup_perm_triad_passes(self) -> None:
        """``test_linux9_ghcup_perm_triad`` still passes cleanly."""
        proc = subprocess.run(
            [sys.executable, "-m", "unittest",
             "tests.foundation.test_linux9_ghcup_perm_triad", "-v"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600,
        )
        self.assertEqual(proc.returncode, 0,
                         "ghcup perm triad failed:\n%s"
                         % ((proc.stdout or "") + (proc.stderr or ""))[-4000:])

    # -- positive (+): live CAS link + flag selection ----------------------

    def test_positive_cas_probe_links_and_runs_984(self) -> None:
        self.assertEqual(self.probe_rc["9.8.4"], 0,
                         "CAS probe failed on GHC-9.8.4:\n%s"
                         % self.probe_out["9.8.4"][-4000:])
        self.assertIn("PASS cas-probe/sha256-links",
                      self.probe_out["9.8.4"])

    def test_positive_cas_probe_links_and_runs_914(self) -> None:
        if "9.14.1" not in self.ghcs:
            self.skipTest("GHC 9.14.1 absent on this host")
        self.assertEqual(self.probe_rc["9.14.1"], 0,
                         "CAS probe failed on GHC-9.14.1:\n%s"
                         % self.probe_out["9.14.1"][-4000:])
        self.assertIn("PASS cas-probe/sha256-links",
                      self.probe_out["9.14.1"])

    def test_positive_link_flags_darwin_vs_linux(self) -> None:
        """``darwin`` links bare; every other platform adds ``-lcrypto``."""
        self.assertEqual(_extra_link_for("darwin"), [])
        self.assertEqual(_extra_link_for("linux"), ["-optl-lcrypto"])
        for mod_name, path in (("w247_driver_lcrypto", W247_DRIVER),
                               ("w247_codegen_lcrypto", W247_CODEGEN)):
            with self.subTest(triadm=path.name):
                module = _load_module(mod_name, path)
                with mock.patch.object(sys, "platform", "darwin"):
                    self.assertEqual(module._extra_link_flags(), [])
                with mock.patch.object(sys, "platform", "linux"):
                    self.assertEqual(module._extra_link_flags(),
                                     ["-optl-lcrypto"])

    # -- negative (-): contract + fail-closed stats ------------------------

    def test_negative_omitted_lcrypto_fails_contract_on_linux(self) -> None:
        """A bare link on mocked ``linux`` is a contract violation."""
        with self.assertRaises(AssertionError):
            _check_link_contract("linux", [])
        _check_link_contract("linux", ["-optl-lcrypto"])
        _check_link_contract("darwin", [])

    def test_negative_safe_isfile_fails_closed(self) -> None:
        """Overlong and nonexistent paths fail closed to ``False``."""
        self.assertFalse(
            _safe_isfile(ROOT / "definitely-not-here-xyz" / "ghc"))
        long_name = "x" * 300
        self.assertFalse(_safe_isfile(Path("/tmp") / long_name / "ghc"))
        denied = OSError(errno.ENAMETOOLONG, "File name too long")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_isfile(Path("/tmp/ghc")))

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")


if __name__ == "__main__":
    unittest.main()
