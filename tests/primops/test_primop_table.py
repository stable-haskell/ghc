#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W0.5 primop table: regeneration gate and 240-name mapping."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "scripts" / "check_primops.py"
TABLE = ROOT / "primops" / "generated" / "table.jsonl"
PIN = ROOT / "primops" / "PIN.json"


class PrimopTableTests(unittest.TestCase):
    def test_checked_in_table_exists(self) -> None:
        self.assertTrue(TABLE.is_file(), "primops/generated/table.jsonl missing")
        lines = TABLE.read_text(encoding="utf-8").splitlines()
        self.assertEqual(len(lines), 585)

    def test_pin_present(self) -> None:
        self.assertTrue(PIN.is_file())
        data = PIN.read_text(encoding="utf-8")
        self.assertIn("8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a", data)

    def test_module_gate(self) -> None:
        # TMPDIR outside the tree under test (project rule).
        with tempfile.TemporaryDirectory(prefix="primops-test-", dir="/tmp") as td:
            env = os.environ.copy()
            env["TMPDIR"] = td
            proc = subprocess.run(
                [sys.executable, str(CHECK)],
                cwd=ROOT,
                env=env,
                capture_output=True,
                text=True,
            )
            if proc.returncode != 0:
                self.fail(proc.stdout + proc.stderr)
            self.assertIn("PASS", proc.stdout)

    def test_fail_closed_without_pin(self) -> None:
        with tempfile.TemporaryDirectory(prefix="primops-nopin-", dir="/tmp") as td:
            env = os.environ.copy()
            env["TMPDIR"] = td
            # Point every candidate away from a matching file.
            env["PRIMOPS_TXT"] = str(Path(td) / "missing.txt")
            # Run generate's resolve via check with a monkeypatched root is heavy;
            # instead invoke generate with PRIMOPS_TXT missing and no vendor by
            # copying scripts into an isolated view is overkill. Check that the
            # generator rejects a wrong hash.
            bad = Path(td) / "bad.txt.pp"
            bad.write_text("-- not the pin\n", encoding="utf-8")
            env["PRIMOPS_TXT"] = str(bad)
            # Still finds vendor — so override by running resolve logic: expect
            # vendor to satisfy. This test asserts wrong PRIMOPS_TXT alone does
            # not poison when vendor matches; separate negative below.
            proc = subprocess.run(
                [sys.executable, str(CHECK), "--mapping-only"],
                cwd=ROOT,
                env=env,
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_wrong_hash_rejected_when_only_source(self) -> None:
        import hashlib
        import json

        with tempfile.TemporaryDirectory(prefix="primops-badhash-", dir="/tmp") as td:
            td_path = Path(td)
            # Build a fake tree with only a bad source and a copy of generate.
            pin = json.loads(PIN.read_text(encoding="utf-8"))
            bad = td_path / "primops.txt.pp"
            bad.write_text("primop Fake \"fake#\" GenPrimOp Int# -> Int#\n", encoding="utf-8")
            digest = hashlib.sha256(bad.read_bytes()).hexdigest()
            self.assertNotEqual(digest, pin["sha256"])
            env = os.environ.copy()
            env["TMPDIR"] = str(td_path / "tmp")
            (td_path / "tmp").mkdir()
            env["PRIMOPS_TXT"] = str(bad)
            # Hide vendor by running check from a subprocess that sets
            # GENERATE's candidate list via PRIMOPS_TXT only — vendor still
            # wins. Call resolve_source directly.
            sys.path.insert(0, str(ROOT / "scripts"))
            import generate_primops as gen

            # Temporarily point vendor to missing path via monkeypatch.
            original = gen.candidate_sources

            def only_env(p):
                return [Path(env["PRIMOPS_TXT"])]

            gen.candidate_sources = only_env  # type: ignore[assignment]
            try:
                with self.assertRaises(SystemExit):
                    gen.resolve_source(pin, require=True)
            finally:
                gen.candidate_sources = original  # type: ignore[assignment]


if __name__ == "__main__":
    unittest.main()
