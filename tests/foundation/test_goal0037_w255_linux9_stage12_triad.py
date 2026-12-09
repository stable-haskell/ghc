#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase C (w255-12): remote Linux-9 stage1/stage2 offload triad.

The offload driver (``scripts/run_goal0037_linux9_stage12.py``) syncs
the checkout to the pinned ``x86_64-linux-9`` builder
(``/build/jvm-ghc-linux9-clean``) via ``scripts/remote_ssh.sh``, runs
``make -f mk/goal0037-stage12.mk stage1 stage2`` plus ``--version`` /
``--daemon`` / backend smoke checks there, writes one atomic JSON
receipt, and fails closed on any legacy-builder invocation or
unpinned-host leak.

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live
in this module; every leg runs locally with the network mocked out):

* regression: the exact pre-slice failure (no offload driver; ad-hoc
  remote builds with no receipt and no refusal gate) is repaired: the
  driver exists, ``--help`` names the pinned surface, and
  ``--check-only`` passes locally without touching the network.
* positive (+): canonical/short host aliases normalize; the remote
  shell carries ``stage1 stage2`` plus ``--version`` / ``--daemon`` /
  backend probes; the exempt contract phrase scans clean; receipts
  round-trip atomically; a fully mocked run passes with a ``pass``
  receipt (including ``--skip-sync``).
* negative (-): unpinned hosts, raw IPv4 hosts, relative/foreign
  remote dirs, non-exempt legacy-builder mentions, unknown argv, and
  out-of-range timeouts all fail closed (nonzero exit, diagnostic on
  stderr, ``fail`` receipt on disk); mocked sync/remote failures also
  land a ``fail`` receipt instead of a silent pass.
"""

from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import py_compile
import re
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "scripts" / "run_goal0037_linux9_stage12.py"


def load_driver():
    """Import the offload driver as a module (no subprocess needed)."""
    spec = importlib.util.spec_from_file_location(
        "run_goal0037_linux9_stage12", DRIVER
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


mod = load_driver()


def ok_proc(stdout: str = "ok\n", stderr: str = "") -> subprocess.CompletedProcess:
    """Successful fake ``run_cmd`` result."""
    return subprocess.CompletedProcess(
        args=["remote_ssh.sh"], returncode=0, stdout=stdout, stderr=stderr
    )


def fail_proc(code: int, stderr: str) -> subprocess.CompletedProcess:
    """Failed fake ``run_cmd`` result."""
    return subprocess.CompletedProcess(
        args=["remote_ssh.sh"], returncode=code, stdout="", stderr=stderr
    )


def quiet_main(argv: list[str]) -> tuple[int, str, str]:
    """Run ``main`` capturing stdio (keeps the test log readable)."""
    out, err = io.StringIO(), io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
        code = mod.main(argv)
    return code, out.getvalue(), err.getvalue()


class TestGoal0037Linux9Regression(unittest.TestCase):
    """Regression: the pre-slice ad-hoc offload had no driver or receipt."""

    def test_regression_driver_exists_and_compiles(self) -> None:
        self.assertTrue(DRIVER.is_file(), f"missing driver: {DRIVER}")
        self.assertTrue(
            DRIVER.read_text(encoding="utf-8").startswith("#!/usr/bin/env python3")
        )
        py_compile.compile(str(DRIVER), doraise=True)

    def test_regression_help_names_pinned_surface(self) -> None:
        code, out, _ = quiet_main(["--help"])
        self.assertEqual(code, 0)
        for needle in ("x86_64-linux-9", "mk/goal0037-stage12.mk", "--out"):
            self.assertIn(needle, out)

    def test_regression_check_only_passes_without_network(self) -> None:
        with mock.patch.object(
            mod, "run_cmd", side_effect=AssertionError("network touched")
        ):
            code, out, _ = quiet_main(["--check-only"])
        self.assertEqual(code, 0)
        self.assertIn("check-only: ok", out)

    def test_regression_receipt_schema_is_versioned(self) -> None:
        self.assertTrue(mod.RECEIPT_SCHEMA.startswith(
            "ghcjvm-goal0037-linux9-stage12-receipt-"))
        self.assertEqual(mod.REMOTE_DIR_DEFAULT, "/build/jvm-ghc-linux9-clean")


class TestGoal0037Linux9Positive(unittest.TestCase):
    """Positive (+): pinned aliases, staged shell, atomic pass receipts."""

    def test_plus_host_aliases_normalize(self) -> None:
        self.assertEqual(mod.normalize_host("x86_64-linux-9"), "x86_64-linux-9")
        self.assertEqual(mod.normalize_host("linux-9"), "x86_64-linux-9")

    def test_plus_remote_shell_carries_build_and_smokes(self) -> None:
        shell = mod.build_remote_shell(mod.REMOTE_DIR_DEFAULT)
        mod.assert_text_clean(shell, "remote build shell")
        self.assertIn("make -f mk/goal0037-stage12.mk stage1 stage2", shell)
        self.assertIn("--version", shell)
        self.assertIn("--daemon", shell)
        self.assertIn("--health", shell)
        self.assertIn("--make", shell)
        self.assertIn("set -euo pipefail", shell)

    def test_plus_exempt_contract_phrase_scans_clean(self) -> None:
        self.assertEqual(mod.find_forbidden_spans(""), [])
        mod.assert_text_clean(
            "Hadrian-free Cabal/Makefile stage1/stage2 build", "stage files"
        )

    def test_plus_receipt_writes_atomically(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "sub" / "receipt.json"
            mod.write_receipt_atomic(receipt, {"b": 1, "a": [1, 2]})
            self.assertEqual(
                receipt.read_text(encoding="utf-8"),
                '{\n  "a": [\n    1,\n    2\n  ],\n  "b": 1\n}\n',
            )
            leftovers = list(Path(tmp).rglob("*.tmp"))
            self.assertEqual(leftovers, [])

    def test_plus_mocked_full_run_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "receipt.json"
            calls: list[list[str]] = []

            def fake_run(argv: list[str], timeout_s: float):
                calls.append(argv)
                return ok_proc()

            with mock.patch.object(mod, "run_cmd", side_effect=fake_run):
                code, out, _ = quiet_main(["--out", str(receipt)])
            self.assertEqual(code, 0, out)
            self.assertIn("offload: pass", out)
            # Sync ran first, remote build+smoke second.
            self.assertEqual(len(calls), 2)
            self.assertIn("--rsync", calls[0])
            payload = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(payload["status"], "pass")
            self.assertEqual(payload["schema"], mod.RECEIPT_SCHEMA)
            self.assertEqual(payload["remote_build"]["returncode"], 0)

    def test_plus_skip_sync_runs_remote_only(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "receipt.json"
            with mock.patch.object(
                mod, "run_cmd", side_effect=lambda argv, timeout_s: ok_proc()
            ) as fake:
                code, _, _ = quiet_main(
                    ["--out", str(receipt), "--skip-sync"]
                )
            self.assertEqual(code, 0)
            self.assertEqual(fake.call_count, 1)
            payload = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(payload["sync"], {"skipped": True})
            self.assertEqual(payload["status"], "pass")


class TestGoal0037Linux9Negative(unittest.TestCase):
    """Negative (-): unpinned hosts, dirty text, and failures refuse."""

    def test_minus_unpinned_hosts_refused(self) -> None:
        for host in ("", "localhost", "aarch64-darwin-3.lan",
                     "darwin-4", "x86_64-linux-10", "linux-10"):
            with self.assertRaises(mod.OffloadError, msg=host):
                mod.normalize_host(host)

    def test_minus_raw_ipv4_hosts_refused(self) -> None:
        for host in ("88.198.57.139", "angerman@88.198.57.139", "10.0.0.34"):
            with self.assertRaises(mod.OffloadError, msg=host):
                mod.normalize_host(host)

    def test_minus_remote_dir_must_be_absolute(self) -> None:
        for candidate in ("", "relative/dir", "build/jvm-ghc",
                          "/build/x\nevil", "/build/x\revil"):
            with self.assertRaises(mod.OffloadError, msg=repr(candidate)):
                mod.check_remote_dir(candidate)

    def test_minus_legacy_builder_mentions_refused(self) -> None:
        for dirty in ("make -f hadrian/build.mk stage1",
                      "run hadrian stage1 stage2",
                      "HADRIAN_FLAGS=--build"):
            spans = mod.find_forbidden_spans(dirty)
            self.assertNotEqual(spans, [], dirty)
            with self.assertRaises(mod.OffloadError, msg=dirty):
                mod.assert_text_clean(dirty, "remote build shell")

    def test_minus_unknown_argv_exits_two(self) -> None:
        code, _, err = quiet_main(["--bogus-flag"])
        self.assertEqual(code, 2)
        self.assertNotEqual(err, "")

    def test_minus_bad_timeout_fails_closed_with_receipt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "receipt.json"
            for bad in ("0", "-5", "99999"):
                code, _, err = quiet_main(
                    ["--timeout", bad, "--out", str(receipt)]
                )
                self.assertEqual(code, 1, bad)
                self.assertNotEqual(err, "")
                payload = json.loads(
                    receipt.read_text(encoding="utf-8"))
                self.assertEqual(payload["status"], "fail")
                self.assertIn("timeout", payload["error"])

    def test_minus_sync_failure_lands_fail_receipt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "receipt.json"
            with mock.patch.object(
                mod, "run_cmd",
                side_effect=lambda argv, timeout_s: fail_proc(
                    23, "rsync: connection unexpectedly closed"),
            ):
                code, _, err = quiet_main(["--out", str(receipt)])
            self.assertEqual(code, 1)
            self.assertIn("rsync", err)
            payload = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(payload["status"], "fail")
            self.assertEqual(payload["sync"]["returncode"], 23)

    def test_minus_remote_failure_lands_fail_receipt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "receipt.json"
            steps = [ok_proc(), fail_proc(2, "make: *** [stage1] Error 2")]

            def fake_run(argv: list[str], timeout_s: float):
                return steps.pop(0)

            with mock.patch.object(mod, "run_cmd", side_effect=fake_run):
                code, _, err = quiet_main(["--out", str(receipt)])
            self.assertEqual(code, 1)
            self.assertIn("stage1/stage2", err)
            payload = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(payload["status"], "fail")
            self.assertEqual(payload["remote_build"]["returncode"], 2)

    def test_minus_driver_never_invokes_legacy_builder(self) -> None:
        text = DRIVER.read_text(encoding="utf-8")
        lines = text.splitlines()
        # Module docstring region: leading lines up to the closing quotes.
        docstring_end = 0
        for index, line in enumerate(lines):
            if index > 0 and line.strip().endswith('"""'):
                docstring_end = index
                break
        for match in re.finditer(r"hadrian", text, re.IGNORECASE):
            window = text[max(0, match.start() - 8):match.end() + 8].lower()
            if "hadrian-free" in window:
                continue  # exempt contract phrase, same window rule as Phase A
            line_no = text.count("\n", 0, match.start())
            line = lines[line_no]
            self.assertTrue(
                line.lstrip().startswith("#")
                or line_no <= docstring_end
                or "FORBIDDEN_BUILD_RE" in line,
                f"executable legacy-builder mention at line {line_no + 1}: "
                f"{line.strip()!r}",
            )


if __name__ == "__main__":
    unittest.main()
