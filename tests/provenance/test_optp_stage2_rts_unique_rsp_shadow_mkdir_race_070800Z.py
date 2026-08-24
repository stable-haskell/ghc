#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""070800Z: concurrent unique_rsp_path vs cleanup_created empty-shadow rmdir.

063400Z FACT: host:rts-1.0.3-threaded-debug raised FileExistsError at
unique_rsp_path → shadow.mkdir(exist_ok=True) for
…/source/rts/.p-det-optp-out-stable. Sandbox inode not preserved.

Verified offline (not speculation):
- cleanup_created rmdirs empty SHADOW_DIRNAME after unlinking ghc.*.rsp
- pathlib mkdir(exist_ok=True) raises FileExistsError when os.mkdir gets
  EEXIST and a subsequent is_dir() is False (path absent after concurrent
  rmdir, or non-directory)
- A regular file at SHADOW_DIRNAME also raises FileExistsError (is_file)
- Concurrent cleanup_created + unique_rsp_path also yields FileNotFoundError
  / OSError on mkstemp when the shadow dir vanishes between mkdir and open
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import stat
import tempfile
import threading
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T070800Z-0020-p-det-optp-stage2-rts-unique-rsp-shadow-mkdir-race"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = (
    "2c780da1d0384297513a1b24cd1c92f260f3b106584e3855aa0e8876f493ebf3"
)
WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T063400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-cross-store-semantic-wire"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_mod", path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _race_unique_rsp_against_cleanup(mod, seconds: float = 2.0) -> list[str]:
    """Return exception type names seen from unique_rsp_path under cleanup load."""
    hits: list[str] = []
    stop = threading.Event()

    def cleanup_loop(root: Path) -> None:
        shadow = root / mod.SHADOW_DIRNAME
        while not stop.is_set():
            try:
                shadow.mkdir(parents=True, exist_ok=True)
                rsp = shadow / f"ghc.{os.getpid()}.{time.time_ns()}.rsp"
                rsp.write_text("x", encoding="utf-8")
                mod.cleanup_created([str(rsp)], str(root), str(root))
            except Exception:
                pass

    def victim(root: Path) -> None:
        while not stop.is_set() and len(hits) < 8:
            try:
                p = mod.unique_rsp_path(str(root))
                try:
                    p.unlink()
                except OSError:
                    pass
            except Exception as exc:
                hits.append(type(exc).__name__)

    with tempfile.TemporaryDirectory() as td:
        root = Path(td)
        threads = [
            threading.Thread(target=cleanup_loop, args=(root,), daemon=True)
            for _ in range(4)
        ]
        threads += [
            threading.Thread(target=victim, args=(root,), daemon=True)
            for _ in range(4)
        ]
        for t in threads:
            t.start()
        time.sleep(seconds)
        stop.set()
        for t in threads:
            t.join(timeout=5)
    return hits


class BaseRaceCharacterization070800ZTests(unittest.TestCase):
    def test_base_sha_matches_063400Z_live(self) -> None:
        self.assertTrue(BASE.is_file())
        self.assertEqual(_sha256(BASE), BASE_SHA)
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["wired_helper_sha256"], BASE_SHA)
        self.assertEqual(m["failure_exception"], "FileExistsError")

    def test_base_cleanup_created_removes_empty_shadow_dir(self) -> None:
        mod = _load(BASE)
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            shadow = root / mod.SHADOW_DIRNAME
            shadow.mkdir()
            rsp = shadow / "ghc.base.rsp"
            rsp.write_text("x", encoding="utf-8")
            mod.cleanup_created([str(rsp)], str(root), str(root))
            self.assertFalse(rsp.exists())
            self.assertFalse(
                shadow.exists(),
                "base cleanup_created rmdirs empty SHADOW_DIRNAME (063400Z race fuel)",
            )

    def test_base_unique_rsp_path_raises_under_concurrent_cleanup(self) -> None:
        mod = _load(BASE)
        hits = _race_unique_rsp_against_cleanup(mod, seconds=2.5)
        self.assertTrue(
            hits,
            "base helper must exhibit concurrent unique_rsp_path failures",
        )
        self.assertTrue(
            set(hits) & {"FileExistsError", "FileNotFoundError", "OSError"},
            hits,
        )

    def test_base_file_at_shadow_raises_fileexistserror(self) -> None:
        mod = _load(BASE)
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            shadow = root / mod.SHADOW_DIRNAME
            shadow.write_text("not-a-dir", encoding="utf-8")
            with self.assertRaises(FileExistsError):
                mod.unique_rsp_path(str(root))
            self.assertTrue(shadow.is_file())
            self.assertFalse(shadow.is_dir())


class LiveFix070800ZTests(unittest.TestCase):
    def test_live_cleanup_created_preserves_empty_shadow_dir(self) -> None:
        mod = _load(LIVE)
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            shadow = root / mod.SHADOW_DIRNAME
            shadow.mkdir()
            rsp = shadow / "ghc.live.rsp"
            rsp.write_text("x", encoding="utf-8")
            mod.cleanup_created([str(rsp)], str(root), str(root))
            self.assertFalse(rsp.exists())
            self.assertTrue(
                shadow.is_dir(),
                "shared empty shadow root must remain for concurrent siblings",
            )

    def test_live_cleanup_created_preserves_shadow_headers(self) -> None:
        mod = _load(LIVE)
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            shadow = root / mod.SHADOW_DIRNAME
            shadow.mkdir()
            rsp = shadow / "ghc.live.rsp"
            rsp.write_text("x", encoding="utf-8")
            header = shadow / "cabal_macros.h"
            header.write_bytes(b"#define X 1\n")
            mod.cleanup_created([str(rsp)], str(root), str(root))
            self.assertFalse(rsp.exists())
            self.assertTrue(shadow.is_dir())
            self.assertTrue(header.is_file(), "immutable headers must remain")

    def test_live_unique_rsp_path_survives_concurrent_cleanup(self) -> None:
        mod = _load(LIVE)
        hits = _race_unique_rsp_against_cleanup(mod, seconds=4.0)
        self.assertEqual(
            hits,
            [],
            f"live unique_rsp_path must not raise under cleanup_created load: {hits}",
        )

    def test_live_rejects_non_directory_shadow_closed(self) -> None:
        mod = _load(LIVE)
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            shadow = root / mod.SHADOW_DIRNAME
            shadow.write_text("not-a-dir", encoding="utf-8")
            with self.assertRaises(mod.OptPOutStableError) as ctx:
                mod.unique_rsp_path(str(root))
            self.assertIn("not a directory", str(ctx.exception).lower())
            self.assertTrue(stat.S_ISREG(os.lstat(shadow).st_mode))

    def test_live_unique_rsp_path_positive(self) -> None:
        mod = _load(LIVE)
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            rsp = mod.unique_rsp_path(str(root))
            self.assertTrue(rsp.is_file())
            self.assertTrue(rsp.name.startswith("ghc."))
            self.assertTrue(rsp.name.endswith(".rsp"))
            self.assertEqual(rsp.parent.name, mod.SHADOW_DIRNAME)
            self.assertTrue((root / mod.SHADOW_DIRNAME).is_dir())

    def test_live_sibling_cleanup_preserves_other_rsp(self) -> None:
        mod = _load(LIVE)
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            a = mod.unique_rsp_path(str(root))
            b = mod.unique_rsp_path(str(root))
            mod.cleanup_created([str(b)], str(root), str(root))
            self.assertTrue(a.is_file())
            self.assertFalse(b.exists())
            self.assertTrue((root / mod.SHADOW_DIRNAME).is_dir())


class Evidence070800ZTests(unittest.TestCase):
    def test_diagnosis_records_verified_sequence_not_sandbox_inode(self) -> None:
        diag = (EV / "diagnosis.md").read_text(encoding="utf-8")
        self.assertIn("FileExistsError", diag)
        self.assertIn("cleanup_created", diag)
        self.assertIn("GONE", diag)
        self.assertIn("sandbox", diag.lower())
        self.assertIn("absent", diag.lower())
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["base_helper_sha256"], BASE_SHA)
        self.assertFalse(m["sandbox_inode_preserved"])
        self.assertTrue(m["verified_cleanup_created_rmdirs_empty_shadow"])


if __name__ == "__main__":
    unittest.main()
