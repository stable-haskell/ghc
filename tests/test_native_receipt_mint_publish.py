# SPDX-License-Identifier: Apache-2.0
"""Mocked transaction checks for final-prefix native receipt minting."""

from __future__ import annotations

import hashlib
import importlib.util
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import time
import unittest

ROOT = Path(__file__).resolve().parents[1]
PUBLISHER = ROOT / "scripts" / "mint_native_receipt_publish.py"
RECEIPT = b'{"attempt":"new"}\n'
DIGEST = hashlib.sha256(RECEIPT).hexdigest().encode("ascii") + b"\n"
SPEC = importlib.util.spec_from_file_location("mint_native_receipt_publish", PUBLISHER)
assert SPEC is not None and SPEC.loader is not None
PUBLISHER_MODULE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(PUBLISHER_MODULE)


class NativeReceiptMintPublishCheck(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory(prefix="native receipt mint ")
        self.root = Path(self.temp.name)
        self.prefix = self.root / "prefix"
        self.share = self.prefix / "share" / "ghc-jvm"
        self.share.mkdir(parents=True)
        self.mint = self.root / "mock-mint"
        self.mint.write_text(
            "#!/bin/sh\n"
            "out=\n"
            "while [ $# -gt 0 ]; do\n"
            "  case $1 in --out) out=$2; shift 2 ;; *) shift ;; esac\n"
            "done\n"
            "if [ \"${MINT_MODE:-ok}\" = fail ]; then\n"
            "  printf partial > \"$out/boot-native-receipt.json\"\n"
            "  exit 17\n"
            "fi\n"
            "if [ \"${MINT_MODE:-ok}\" = bad-digest ]; then\n"
            "  printf '{\\\"attempt\\\":\\\"new\\\"}\\n' > \"$out/boot-native-receipt.json\"\n"
            "  printf '%064d\\n' 0 > \"$out/boot-native-receipt.json.sha256\"\n"
            "  exit 0\n"
            "fi\n"
            "if [ \"${MINT_MODE:-ok}\" = oversized ]; then\n"
            "  dd if=/dev/zero of=\"$out/boot-native-receipt.json\" bs=1048577 count=1 2>/dev/null\n"
            "  printf '%064d\\n' 0 > \"$out/boot-native-receipt.json.sha256\"\n"
            "  exit 0\n"
            "fi\n"
            "if [ \"${MINT_MODE:-ok}\" = interrupt ]; then\n"
            "  (trap '' TERM; while :; do sleep 1; done) &\n"
            "  stubborn=$!\n"
            "  echo \"$stubborn\" > \"$MINT_CHILD_PID\"\n"
            "  : > \"$MINT_MARKER\"\n"
            "  trap 'exit 0' TERM\n"
            "  while :; do sleep 1; done\n"
            "fi\n"
            "printf '{\\\"attempt\\\":\\\"new\\\"}\\n' > \"$out/boot-native-receipt.json\"\n"
            f"printf '%s\\n' '{DIGEST.decode('ascii').strip()}' > \"$out/boot-native-receipt.json.sha256\"\n"
            "if [ -n \"${stubborn:-}\" ]; then wait \"$stubborn\"; fi\n"
        )
        self.mint.chmod(0o755)
        self.mock_supervisor = self.root / "mock-supervisor"
        self.mock_supervisor.write_text(
            "#!/bin/sh\n"
            "while [ $# -gt 0 ] && [ \"$1\" != -- ]; do shift; done\n"
            "[ $# -gt 0 ] && shift\n"
            "exec \"$@\"\n"
        )
        self.mock_supervisor.chmod(0o755)
        self.signaled_supervisor = self.root / "signaled-supervisor"
        self.signaled_supervisor.write_text("#!/bin/sh\nkill -9 $$\n")
        self.signaled_supervisor.chmod(0o755)
        self.supervisor = os.environ.get("GHCJVM_FROZEN_SUPERVISOR", str(self.mock_supervisor))
        self.log = self.root / "mint.log"

    def tearDown(self) -> None:
        self.temp.cleanup()

    def command(self, supervisor: str | None = None) -> list[str]:
        selected_supervisor = supervisor or self.supervisor
        return [
            sys.executable, str(PUBLISHER),
            "--prefix", str(self.prefix), "--mint", str(self.mint),
            "--java", "/mock/java", "--supervisor", selected_supervisor,
            "--sha256sum", "/mock/sha256sum", "--log", str(self.log),
        ]

    def run_mint(self, mode: str = "ok") -> subprocess.CompletedProcess[str]:
        env = os.environ.copy()
        env["MINT_MODE"] = mode
        return subprocess.run(self.command(), env=env, text=True, capture_output=True, check=False)

    def assert_no_stage(self) -> None:
        self.assertEqual(list(self.share.glob(".boot-native-mint-*")), [])

    def test_success_publishes_pair_and_preserves_old_stage_evidence(self) -> None:
        stale = self.share / "mint-stage"
        stale.mkdir()
        (stale / "preserve-me").write_bytes(b"unowned prior evidence")
        result = self.run_mint()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.share / "boot-native-receipt.json").read_bytes(), RECEIPT)
        self.assertEqual((self.share / "boot-native-receipt.json.sha256").read_bytes(), DIGEST)
        self.assert_no_stage()
        self.assertEqual((stale / "preserve-me").read_bytes(), b"unowned prior evidence")

    def test_failed_mint_preserves_existing_pair(self) -> None:
        receipt = self.share / "boot-native-receipt.json"
        digest = self.share / "boot-native-receipt.json.sha256"
        receipt.write_bytes(b"prior receipt\n")
        digest.write_bytes(b"prior digest\n")
        result = self.run_mint("fail")
        self.assertEqual(result.returncode, 2)
        self.assertEqual(receipt.read_bytes(), b"prior receipt\n")
        self.assertEqual(digest.read_bytes(), b"prior digest\n")
        self.assert_no_stage()

    def test_failed_attempt_cleans_stage_before_successful_retry(self) -> None:
        failed = self.run_mint("fail")
        self.assertEqual(failed.returncode, 2)
        self.assert_no_stage()
        succeeded = self.run_mint()
        self.assertEqual(succeeded.returncode, 0, succeeded.stderr)
        self.assertEqual((self.share / "boot-native-receipt.json").read_bytes(), RECEIPT)
        self.assertEqual((self.share / "boot-native-receipt.json.sha256").read_bytes(), DIGEST)
        self.assert_no_stage()

    def test_interrupted_attempt_cleans_stage_before_successful_retry(self) -> None:
        if not os.environ.get("GHCJVM_FROZEN_SUPERVISOR"):
            self.skipTest("set GHCJVM_FROZEN_SUPERVISOR to exercise frozen C group cleanup")
        marker = self.root / "mint-started"
        child_pid_file = self.root / "stubborn-child-pid"
        env = os.environ.copy()
        env["MINT_MODE"] = "interrupt"
        env["MINT_MARKER"] = str(marker)
        env["MINT_CHILD_PID"] = str(child_pid_file)
        process = subprocess.Popen(self.command(), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        deadline = time.monotonic() + 5
        while not marker.exists() and process.poll() is None and time.monotonic() < deadline:
            time.sleep(0.02)
        self.assertTrue(marker.exists(), "mock mint did not reach its interruption point")
        process.terminate()
        _stdout, stderr = process.communicate(timeout=10)
        self.assertEqual(process.returncode, 143, stderr)
        child_pid = int(child_pid_file.read_text())
        deadline = time.monotonic() + 5
        while time.monotonic() < deadline:
            status = subprocess.run(["ps", "-o", "stat=", "-p", str(child_pid)], capture_output=True, text=True)
            state = status.stdout.strip()
            if not state or state.startswith("Z"):
                break
            time.sleep(0.05)
        self.assertTrue(not state or state.startswith("Z"), f"stubborn descendant still live in state {state}")
        self.assert_no_stage()
        succeeded = self.run_mint()
        self.assertEqual(succeeded.returncode, 0, succeeded.stderr)
        self.assertEqual((self.share / "boot-native-receipt.json").read_bytes(), RECEIPT)
        self.assertEqual((self.share / "boot-native-receipt.json.sha256").read_bytes(), DIGEST)
        self.assert_no_stage()

    def test_staged_digest_must_be_canonical_and_match_receipt(self) -> None:
        (self.share / "boot-native-receipt.json").write_bytes(b"old receipt")
        (self.share / "boot-native-receipt.json.sha256").write_bytes(b"old digest")
        result = self.run_mint("bad-digest")
        self.assertEqual(result.returncode, 2)
        self.assertIn("canonical digest", result.stderr)
        self.assertEqual((self.share / "boot-native-receipt.json").read_bytes(), b"old receipt")
        self.assertEqual((self.share / "boot-native-receipt.json.sha256").read_bytes(), b"old digest")
        self.assert_no_stage()

    def test_oversized_staged_receipt_refuses_without_replacing_prior_pair(self) -> None:
        receipt = self.share / "boot-native-receipt.json"
        digest = self.share / "boot-native-receipt.json.sha256"
        receipt.write_bytes(b"old receipt")
        digest.write_bytes(b"old digest")
        result = self.run_mint("oversized")
        self.assertEqual(result.returncode, 2)
        self.assertIn("exceeds 1048576 bytes", result.stderr)
        self.assertEqual(receipt.read_bytes(), b"old receipt")
        self.assertEqual(digest.read_bytes(), b"old digest")
        self.assert_no_stage()

    def test_oversized_prior_pair_refuses_before_replacement(self) -> None:
        receipt = self.share / "boot-native-receipt.json"
        digest = self.share / "boot-native-receipt.json.sha256"
        with receipt.open("wb") as output:
            output.truncate(1048577)
        digest.write_bytes(b"old digest")
        result = self.run_mint()
        self.assertEqual(result.returncode, 2)
        self.assertIn("installed boot-native-receipt.json exceeds", result.stderr)
        self.assertEqual(receipt.stat().st_size, 1048577)
        self.assertEqual(digest.read_bytes(), b"old digest")
        self.assert_no_stage()

    def test_signaled_supervisor_preserves_owned_stage(self) -> None:
        result = subprocess.run(self.command(str(self.signaled_supervisor)), text=True, capture_output=True, check=False)
        self.assertEqual(result.returncode, 2)
        self.assertIn("cleanup not proven", result.stderr)
        stages = list(self.share.glob(".boot-native-mint-*"))
        self.assertEqual(len(stages), 1)
        self.assertEqual(list(stages[0].iterdir()), [])

    def test_second_replace_failure_restores_prior_pair(self) -> None:
        receipt = self.share / "boot-native-receipt.json"
        digest = self.share / "boot-native-receipt.json.sha256"
        receipt.write_bytes(b"prior receipt")
        digest.write_bytes(b"prior digest")
        stage = self.root / "publish-stage"
        stage.mkdir()
        (stage / "boot-native-receipt.json").write_bytes(RECEIPT)
        (stage / "boot-native-receipt.json.sha256").write_bytes(DIGEST)
        count = 0

        def fail_second(source: Path, target: Path) -> None:
            nonlocal count
            count += 1
            if count == 2:
                raise OSError("injected second replace failure")
            os.replace(source, target)

        with self.assertRaisesRegex(OSError, "injected second replace failure"):
            PUBLISHER_MODULE.publish_pair(stage, self.share, (RECEIPT, DIGEST), fail_second)
        self.assertEqual(receipt.read_bytes(), b"prior receipt")
        self.assertEqual(digest.read_bytes(), b"prior digest")

    def test_catchable_signal_during_publish_restores_prior_pair(self) -> None:
        receipt = self.share / "boot-native-receipt.json"
        digest = self.share / "boot-native-receipt.json.sha256"
        receipt.write_bytes(b"prior receipt")
        digest.write_bytes(b"prior digest")
        stage = self.root / "signal-stage"
        stage.mkdir()
        (stage / "boot-native-receipt.json").write_bytes(RECEIPT)
        (stage / "boot-native-receipt.json.sha256").write_bytes(DIGEST)
        def handle_term(_sig: int, _frame: object) -> None:
            raise SystemExit(143)

        old_handler = signal.signal(signal.SIGTERM, handle_term)

        def signal_after_first_replace(source: Path, target: Path) -> None:
            os.replace(source, target)
            os.kill(os.getpid(), signal.SIGTERM)

        try:
            with self.assertRaises(SystemExit):
                PUBLISHER_MODULE.publish_pair(stage, self.share, (RECEIPT, DIGEST), signal_after_first_replace)
        finally:
            signal.signal(signal.SIGTERM, old_handler)
        self.assertEqual(receipt.read_bytes(), b"prior receipt")
        self.assertEqual(digest.read_bytes(), b"prior digest")


if __name__ == "__main__":
    unittest.main()
