#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Tests for numeric serial-gate harness markers (literal EXIT regression)."""
from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_serial_gate_harness import (  # noqa: E402
    SerialGateHarnessError,
    assert_log_and_marker_numeric,
    format_terminal_marker,
    parse_numeric_exit_lines,
    parse_terminal_marker,
    write_gate_capture,
)

ACTIVE = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T014500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)


def _sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class SerialGateHarnessNumericExitTests(unittest.TestCase):
    def test_tiny_true_emits_numeric_exit_zero(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            log = base / "tiny-true.log"
            marker = base / "tiny-true.marker"
            code = write_gate_capture(
                gate="exit",
                argv=["/usr/bin/true"],
                log_path=log,
                marker_path=marker,
                cwd=base,
                wall_seconds=30,
                stamp="20260829T120000Z",
                append_status_line=False,
            )
            self.assertEqual(code, 0)
            text = log.read_text(encoding="utf-8")
            self.assertEqual(parse_numeric_exit_lines(text, "EXIT"), [0])
            self.assertEqual(text.count("EXIT:"), 1)
            self.assertRegex(text, r"(?m)^EXIT:0$")
            self.assertNotIn("EXIT_EXIT", text)
            marker_text = marker.read_text(encoding="utf-8")
            self.assertEqual(
                marker_text.strip(),
                format_terminal_marker(
                    gate="exit",
                    exit_code=0,
                    log_path=log.resolve(),
                    stamp="20260829T120000Z",
                ),
            )
            self.assertEqual(
                assert_log_and_marker_numeric(
                    gate="exit",
                    log_text=text,
                    marker_text=marker_text,
                    expected_exit=0,
                ),
                0,
            )

    def test_tiny_false_emits_numeric_exit_one(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            log = base / "tiny-false.log"
            marker = base / "tiny-false.marker"
            code = write_gate_capture(
                gate="check",
                argv=["/usr/bin/false"],
                log_path=log,
                marker_path=marker,
                cwd=base,
                wall_seconds=30,
                stamp="20260829T120001Z",
            )
            self.assertEqual(code, 1)
            text = log.read_text(encoding="utf-8")
            self.assertEqual(parse_numeric_exit_lines(text, "CHECK_EXIT"), [1])
            self.assertRegex(text, r"(?m)^CHECK_EXIT:1$")
            self.assertRegex(text, r"(?m)^CHECK:1$")
            marker_text = marker.read_text(encoding="utf-8")
            self.assertIn("check_exit=1 ", marker_text)
            self.assertNotRegex(marker_text, r"check_exit=(CHECK_EXIT|READY_EXIT)\b")

    def test_rejects_literal_check_exit_token_in_marker(self) -> None:
        with self.assertRaises(SerialGateHarnessError) as ctx:
            assert_log_and_marker_numeric(
                gate="check",
                log_text="CHECK_EXIT:0\nCHECK:0\n",
                marker_text=(
                    "TERMINAL_MARKER check_exit=CHECK_EXIT "
                    "log=/tmp/x.log utc=20260829T015900Z\n"
                ),
            )
        self.assertIn("MARKER", str(ctx.exception).upper() + str(ctx.exception))

    def test_rejects_multiple_exit_lines(self) -> None:
        with self.assertRaises(SerialGateHarnessError) as ctx:
            assert_log_and_marker_numeric(
                gate="check",
                log_text="CHECK_EXIT:0\nCHECK_EXIT:0\n",
                marker_text=format_terminal_marker(
                    gate="check",
                    exit_code=0,
                    log_path=Path("/tmp/x.log"),
                    stamp="20260829T015900Z",
                )
                + "\n",
            )
        self.assertIn("exactly one", str(ctx.exception))

    def test_parse_terminal_marker_requires_digits(self) -> None:
        with self.assertRaises(SerialGateHarnessError):
            parse_terminal_marker(
                "TERMINAL_MARKER check_exit=CHECK_EXIT log=/tmp/x.log utc=20260829T015900Z\n"
            )


class InvalidatedHarnessMarkerLiteralExitTests(unittest.TestCase):
    def test_preserved_015900Z_check_and_020316Z_ready_not_gates(self) -> None:
        check_gate = json.loads(
            (
                ACTIVE
                / "invalidated-gate-package-make-check-20260829T015900Z-harness-marker-literal-exit.json"
            ).read_text(encoding="utf-8")
        )
        ready_gate = json.loads(
            (
                ACTIVE
                / "invalidated-gate-package-make-ready-20260829T020316Z-harness-marker-literal-exit.json"
            ).read_text(encoding="utf-8")
        )
        for gate, token in (
            (check_gate, "check_exit=CHECK_EXIT"),
            (ready_gate, "ready_exit=READY_EXIT"),
        ):
            self.assertIs(gate["usable_as_gate"], False)
            self.assertIs(gate["does_not_claim_green"], True)
            self.assertIs(gate["not_authoritative_package_gate"], True)
            self.assertIn(token, gate["terminal_marker_text"])
            log = ACTIVE / gate["log_path"]
            marker = ACTIVE / gate["marker_path"]
            self.assertEqual(_sha(log), gate["log_sha256"])
            self.assertEqual(_sha(marker), gate["marker_sha256"])
            self.assertEqual(marker.read_text(encoding="utf-8").strip(), gate["terminal_marker_text"])
            # Underlying make was green, but sidecar is void.
            self.assertEqual(gate["underlying_command_exit_numeric_in_log"], 0)
            with self.assertRaises(SerialGateHarnessError):
                assert_log_and_marker_numeric(
                    gate="check" if "check_exit" in token else "ready",
                    log_text=log.read_text(encoding="utf-8", errors="replace"),
                    marker_text=marker.read_text(encoding="utf-8"),
                )


if __name__ == "__main__":
    unittest.main()
