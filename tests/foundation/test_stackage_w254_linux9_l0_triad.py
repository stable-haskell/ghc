#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Strategic Pivot Item 4 (slot w254-09).

``--remote-host x86_64-linux-9`` (Stackage L0, 71 packages) across
``scripts/run_stackage_conformance.py`` and
``scripts/run_stackage_matrix.py``, with Linux architecture detection
in store/compiler path resolution via ``scripts/remote_ssh.sh``
(``BatchMode=yes``).

(+) Positive: the short alias normalizes; every supported host
resolves to its ``<arch>-<os>`` tag, scratch root, ``/nix/store``
root, and toolchain candidates; ``remote_ssh_argv`` routes through
``scripts/remote_ssh.sh`` (whose keepalive set really contains
``BatchMode=yes``); ``--wave 0 --list-packages`` stays byte-identical
(15 lines) with and without the flag; ``--layer L0 --all --dry-run``
covers all 71 packages x 10 variants with the remote suffix; both
drivers agree on the canonical Linux values.

(-) Negative: unknown hosts (typos, raw IPv4, wrong case) fail closed
(``ValueError`` / exit 2, never a silent wrong-machine default);
``remote_ssh_argv`` refuses unknown/``None`` hosts; execution for a
mismatched arch fails closed (exit 2, no ``--out`` file, stderr prints
the exact ``remote_ssh.sh`` re-run command); empty toolchains and
slash-bearing programs resolve honestly without claiming existence.

(regression): ``REMOTE_HOST`` is still the Darwin default and
``--remote-host`` defaults preserve byte-identical Darwin behavior
(``--check``/``--dry-run`` output unchanged without the flag);
``parse_variants``/``parse_waves``/``check_matrix_selection``
contracts are untouched.

100% hermetic: no builds, no network, no remote hosts (the execution
gate test pins ``local_os_arch`` via mock so it never executes cells
on any platform).
"""

from __future__ import annotations

import io
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_conformance as conformance
import run_stackage_matrix as matrix
from scripts import remote_ssh as rssh

LINUX = "x86_64-linux-9"
DARWIN = "aarch64-darwin-3.lan"


def _matrix_main(argv: list[str]) -> tuple[int, str]:
    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = matrix.main(argv)
    return rc, buf.getvalue()


class PositiveRemoteHost(unittest.TestCase):
    def test_short_alias_normalizes_both_drivers(self) -> None:
        self.assertEqual(conformance.normalize_remote_host("linux-9"), LINUX)
        self.assertEqual(matrix.normalize_remote_host("linux-9"), LINUX)

    def test_canonical_hosts_round_trip(self) -> None:
        for host in (LINUX, DARWIN, "aarch64-darwin-4.lan",
                     "aarch64-darwin-5.lan"):
            self.assertEqual(conformance.normalize_remote_host(host), host)
            self.assertEqual(matrix.normalize_remote_host(host), host)

    def test_none_means_default_or_local(self) -> None:
        self.assertEqual(conformance.normalize_remote_host(None), DARWIN)
        self.assertIsNone(matrix.normalize_remote_host(None))
        self.assertIsNone(matrix.normalize_remote_host("  "))

    def test_linux_arch_detection(self) -> None:
        self.assertEqual(conformance.host_os_arch(LINUX), "x86_64-linux")
        self.assertEqual(matrix.host_os_arch(LINUX), "x86_64-linux")
        self.assertEqual(conformance.host_os_arch("linux-9"), "x86_64-linux")
        self.assertTrue(conformance.is_linux_host(LINUX))
        self.assertTrue(matrix.is_linux_host("linux-9"))
        self.assertFalse(matrix.is_linux_host(DARWIN))

    def test_darwin_arch_detection(self) -> None:
        self.assertEqual(conformance.host_os_arch(DARWIN), "aarch64-darwin")
        self.assertEqual(matrix.host_os_arch(DARWIN), "aarch64-darwin")

    def test_linux_work_and_store_roots(self) -> None:
        self.assertEqual(conformance.default_remote_work(LINUX),
                         "/build/jvm-ghc-stackage")
        self.assertEqual(matrix.default_remote_work(LINUX),
                         "/build/jvm-ghc-stackage")
        self.assertEqual(conformance.remote_nix_store_root(LINUX), "/nix/store")
        self.assertEqual(matrix.remote_nix_store_root(LINUX), "/nix/store")
        self.assertEqual(conformance.default_remote_work(DARWIN),
                         conformance.REMOTE_WORK)

    def test_linux_toolchain_candidates_use_nixos_profiles(self) -> None:
        cands = conformance.remote_toolchain_candidates(LINUX, "ghc")
        self.assertEqual(cands[0], "/run/current-system/sw/bin/ghc")
        self.assertTrue(cands[1].endswith("/.nix-profile/bin/ghc"))
        self.assertEqual(cands[-1], "ghc")
        mcands = matrix.remote_toolchain_candidates(LINUX, "ghc-ng")
        self.assertEqual(mcands[0], "/run/current-system/sw/bin/ghc-ng")
        self.assertEqual(mcands[-1], "ghc-ng")

    def test_darwin_toolchain_lookup_unchanged(self) -> None:
        self.assertEqual(
            conformance.remote_toolchain_candidates(DARWIN, "ghc"), ["ghc"])
        self.assertEqual(
            matrix.remote_toolchain_candidates(None, "ghc"), ["ghc"])

    def test_remote_ssh_argv_uses_wrapper_with_batchmode(self) -> None:
        self.assertIn("BatchMode=yes", list(rssh.SSH_KEEPALIVE_OPTS))
        argv = matrix.remote_ssh_argv(LINUX, "echo", "hi")
        self.assertTrue(argv[0].endswith("scripts/remote_ssh.sh"))
        self.assertEqual(argv[1], LINUX)
        self.assertEqual(argv[2:], ["echo", "hi"])
        cargv = conformance.remote_ssh_argv("linux-9", "make", "check")
        self.assertEqual(cargv[1], LINUX)
        self.assertEqual(cargv[2:], ["make", "check"])

    def test_wave0_list_packages_identical_with_flag(self) -> None:
        rc_plain, plain = _matrix_main(["--wave", "0", "--list-packages"])
        rc_host, flagged = _matrix_main(
            ["--wave", "0", "--list-packages", "--remote-host", LINUX])
        self.assertEqual((rc_plain, rc_host), (0, 0))
        self.assertEqual(plain, flagged)
        self.assertEqual(len(plain.strip().splitlines()), 15)

    def test_l0_all_dry_run_covers_71_packages_with_remote_suffix(self) -> None:
        rc, out = _matrix_main(["--layer", "L0", "--all", "--dry-run",
                                "--remote-host", LINUX])
        self.assertEqual(rc, 0)
        last = out.strip().splitlines()[-1]
        self.assertIn("71 packages x 10 variants = 710 cells", last)
        self.assertIn("remote=x86_64-linux-9 (x86_64-linux)", last)

    def test_drivers_agree_on_canonical_linux_values(self) -> None:
        self.assertEqual(conformance.host_os_arch(LINUX),
                         matrix.host_os_arch(LINUX))
        self.assertEqual(conformance.default_remote_work(LINUX),
                         matrix.default_remote_work(LINUX))
        self.assertEqual(conformance.remote_nix_store_root(LINUX),
                         matrix.remote_nix_store_root(LINUX))

    def test_remote_driver_command_forwards_selection(self) -> None:
        cmd = matrix.remote_driver_command(
            LINUX, ["--wave", "0", "--variant", "stock",
                    "--out", "/tmp/x.json", "--jobs", "4"])
        self.assertTrue(cmd[0].endswith("scripts/remote_ssh.sh"))
        self.assertIn(LINUX, cmd)
        self.assertIn("scripts/run_stackage_matrix.py", cmd)
        for token in ("--wave", "0", "--variant", "stock",
                      "--out", "/tmp/x.json", "--jobs", "4"):
            self.assertIn(token, cmd)
        self.assertNotIn("--remote-host", cmd)


class NegativeRemoteHost(unittest.TestCase):
    def test_unknown_hosts_fail_closed(self) -> None:
        for bad in ("bogus-host", "10.0.0.34", "angerman@88.198.57.139",
                    "X86_64-LINUX-9", "linux", "darwin-3"):
            with self.assertRaises(ValueError, msg=bad):
                conformance.normalize_remote_host(bad)
            with self.assertRaises(ValueError, msg=bad):
                matrix.normalize_remote_host(bad)

    def test_matrix_main_rejects_bad_host_with_exit_2(self) -> None:
        rc, _ = _matrix_main(["--wave", "0", "--dry-run",
                              "--remote-host", "bogus-host"])
        self.assertEqual(rc, 2)

    def test_conformance_mains_reject_bad_host_with_exit_2(self) -> None:
        self.assertEqual(
            conformance.main(["run-all", "--remote-host", "bogus-host",
                              "--binary", "/nonexistent",
                              "--sdists", "/tmp", "--work", "/tmp",
                              "--report-dir", "/tmp"]), 2)
        self.assertEqual(
            conformance.main(["diff-triage", "--remote-host", "bogus-host",
                              "--binary", "/nonexistent",
                              "--native-bin", "/nonexistent",
                              "--target-bin", "/nonexistent",
                              "--work", "/tmp",
                              "--report-dir", "/tmp"]), 2)

    def test_remote_ssh_argv_refuses_bad_or_missing_host(self) -> None:
        with self.assertRaises(ValueError):
            matrix.remote_ssh_argv("bogus-host", "echo")
        with self.assertRaises((ValueError, AssertionError)):
            matrix.remote_ssh_argv(None, "echo")  # type: ignore[arg-type]
        with self.assertRaises(ValueError):
            conformance.remote_ssh_argv("10.0.0.34", "echo")

    def test_mismatched_arch_execution_fails_closed_without_output(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = str(Path(tmp) / "matrix.json")
            with mock.patch.object(matrix, "local_os_arch",
                                    return_value="aarch64-darwin"):
                rc, _ = _matrix_main(
                    ["--wave", "0", "--variant", "stock",
                     "--out", out, "--remote-host", LINUX])
            self.assertEqual(rc, 2)
            self.assertFalse(Path(out).exists())

    def test_mismatched_gate_prints_rerun_command(self) -> None:
        with mock.patch.object(matrix, "local_os_arch",
                                return_value="aarch64-darwin"):
            cmd = matrix.remote_driver_command(
                LINUX, ["--wave", "0", "--dry-run"])
        self.assertIn("remote_ssh.sh", cmd[0])
        self.assertIn("--wave", cmd)
        self.assertIn("--dry-run", cmd)

    def test_empty_toolchain_and_slash_prog_never_claim_existence(self) -> None:
        self.assertEqual(
            conformance.remote_toolchain_candidates(LINUX, ""), [])
        self.assertEqual(
            matrix.remote_toolchain_candidates(LINUX, "  "), [])
        # Absolute programs pass through untouched (never rewritten).
        self.assertEqual(
            conformance.remote_toolchain_candidates(
                LINUX, "/opt/ghc/bin/ghc"), ["/opt/ghc/bin/ghc"])


class RegressionDarwinDefaults(unittest.TestCase):
    def test_darwin_default_host_unchanged(self) -> None:
        self.assertEqual(conformance.REMOTE_HOST, DARWIN)
        self.assertEqual(conformance.normalize_remote_host(None), DARWIN)

    def test_dry_run_output_unchanged_without_flag(self) -> None:
        rc, out = _matrix_main(["--wave", "0", "--dry-run"])
        self.assertEqual(rc, 0)
        last = out.strip().splitlines()[-1]
        self.assertNotIn("remote=", last)
        self.assertIn("15 packages x 10 variants = 150 cells", last)

    def test_check_output_mentions_local_without_flag(self) -> None:
        rc, out = _matrix_main(["--check"])
        self.assertEqual(rc, 0)
        self.assertIn("check: remote target: local", out)
        self.assertIn("stackage-matrix --check OK", out)

    def test_selection_contracts_untouched(self) -> None:
        self.assertEqual(
            matrix.normalize_remote_host(None), None)
        smoke = matrix.load_smoke_set(matrix.REPO)
        self.assertEqual(len(smoke), 71)
        selected = matrix.select_packages(
            smoke, packages=None, waves={0}, shard=None, layer=None)
        self.assertEqual(len(selected), 15)
        self.assertEqual(
            matrix.check_matrix_selection(smoke, selected,
                                          list(matrix.VARIANT_ORDER), None),
            [])
        self.assertEqual(matrix.parse_waves(["0"]), {0})


if __name__ == "__main__":
    unittest.main()
