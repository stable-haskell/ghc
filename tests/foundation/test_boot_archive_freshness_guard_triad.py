# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: fail-closed boot-archive freshness guard.

Prevents stale compiler/RTS/boot-archive benchmarking (as observed when
remote A/B jobs rebuilt compiler/RTS jars without running
``scripts/refresh_boot_archive.py``):

- Regression: stale archive auto-invokes ``refresh_boot_archive.py`` and
  succeeds only once cryptographic stamp parity is restored.
- Positive (+): fresh archive returns ``status="fresh"`` immediately with
  zero subprocess spawns; both ``run_native_vs_jvm_bench.py`` and
  ``run_nofib.py`` call ``ensure_fresh_boot_archive`` before
  ``suite_aot_state``.
- Negative (-): ``auto_refresh=False`` on stale/missing archive, non-zero
  refresh exit, or a no-op refresh that leaves stamps stale all raise
  ``RuntimeError`` fail-closed.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "benchmarks" / "harness"))
import compile_adapters as ca  # noqa: E402


class BootArchiveFreshnessGuardTriad(unittest.TestCase):
    def test_positive_fresh_archive_is_noop(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot_dir = root / "boot-archive"
            boot_dir.mkdir(parents=True)
            (boot_dir / "boot-archive.jar").write_bytes(b"jar")
            fresh_prov = {
                "boot_archive_compiler_rts_sha256": "sha256:abc",
                "boot_archive_fresh": True,
            }
            with mock.patch.object(ca, "boot_archive_provenance",
                                   return_value=fresh_prov), \
                 mock.patch.object(ca.subprocess, "run") as mock_run:
                res = ca.ensure_fresh_boot_archive(
                    build_root=root, source_repo=REPO, auto_refresh=True)
            self.assertEqual(res["status"], "fresh")
            self.assertTrue(res["boot_archive_fresh"])
            mock_run.assert_not_called()

    def test_regression_stale_archive_auto_refreshes_and_rechecks(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot_dir = root / "boot-archive"
            boot_dir.mkdir(parents=True)
            fake_script = root / "refresh_boot_archive.py"
            fake_script.write_text("# stub\n", encoding="utf-8")

            stale = {"boot_archive_compiler_rts_sha256": "sha256:old",
                     "boot_archive_fresh": False}
            fresh = {"boot_archive_compiler_rts_sha256": "sha256:new",
                     "boot_archive_fresh": True}

            def _fake_run(argv, **kwargs):
                (boot_dir / "boot-archive.jar").write_bytes(b"new-jar")

                class _P:
                    returncode = 0
                    stdout = '{"status":"refreshed"}'
                    stderr = ""
                return _P()

            with mock.patch.object(ca, "boot_archive_provenance",
                                   side_effect=[stale, fresh]), \
                 mock.patch.object(ca.subprocess, "run", side_effect=_fake_run) as m:
                res = ca.ensure_fresh_boot_archive(
                    build_root=root, source_repo=REPO,
                    auto_refresh=True, refresh_script=fake_script)
            self.assertEqual(res["status"], "refreshed")
            self.assertEqual(res["boot_archive_compiler_rts_sha256"], "sha256:new")
            self.assertEqual(m.call_count, 1)

    def test_negative_auto_refresh_disabled_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            stale = {"boot_archive_compiler_rts_sha256": None,
                     "boot_archive_fresh": False}
            with mock.patch.object(ca, "boot_archive_provenance",
                                   return_value=stale):
                with self.assertRaises(RuntimeError) as ctx:
                    ca.ensure_fresh_boot_archive(
                        build_root=root, source_repo=REPO, auto_refresh=False)
            self.assertIn("stale", str(ctx.exception))

    def test_negative_failed_refresh_subprocess_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            fake_script = root / "refresh_boot_archive.py"
            fake_script.write_text("# stub\n", encoding="utf-8")
            stale = {"boot_archive_compiler_rts_sha256": "sha256:old",
                     "boot_archive_fresh": False}

            class _FailP:
                returncode = 2
                stdout = ""
                stderr = "javac error"

            with mock.patch.object(ca, "boot_archive_provenance",
                                   return_value=stale), \
                 mock.patch.object(ca.subprocess, "run", return_value=_FailP()):
                with self.assertRaises(RuntimeError) as ctx:
                    ca.ensure_fresh_boot_archive(
                        build_root=root, source_repo=REPO,
                        auto_refresh=True, refresh_script=fake_script)
            self.assertIn("rc=2", str(ctx.exception))

    def test_negative_still_stale_after_refresh_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot_dir = root / "boot-archive"
            boot_dir.mkdir(parents=True)
            (boot_dir / "boot-archive.jar").write_bytes(b"jar")
            fake_script = root / "refresh_boot_archive.py"
            fake_script.write_text("# stub\n", encoding="utf-8")
            stale = {"boot_archive_compiler_rts_sha256": "sha256:old",
                     "boot_archive_fresh": False}

            class _OkP:
                returncode = 0
                stdout = ""
                stderr = ""

            with mock.patch.object(ca, "boot_archive_provenance",
                                   side_effect=[stale, stale]), \
                 mock.patch.object(ca.subprocess, "run", return_value=_OkP()):
                with self.assertRaises(RuntimeError) as ctx:
                    ca.ensure_fresh_boot_archive(
                        build_root=root, source_repo=REPO,
                        auto_refresh=True, refresh_script=fake_script)
            self.assertIn("still stale", str(ctx.exception))

    def test_positive_wired_before_suite_aot_state_in_bench_and_nofib(self) -> None:
        for rel in ("scripts/run_native_vs_jvm_bench.py", "scripts/run_nofib.py"):
            src = (REPO / rel).read_text(encoding="utf-8")
            pos_guard = src.find("ensure_fresh_boot_archive(")
            pos_aot = src.find("suite_aot_state(")
            self.assertGreater(pos_guard, 0, f"{rel} missing ensure_fresh_boot_archive")
            self.assertGreater(pos_aot, pos_guard,
                               f"{rel} must call ensure_fresh_boot_archive before suite_aot_state")


if __name__ == "__main__":
    unittest.main()
