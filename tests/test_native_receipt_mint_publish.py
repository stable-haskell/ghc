"""Mocked transaction checks for final-prefix native receipt minting."""

from __future__ import annotations

import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest

ROOT = Path(__file__).resolve().parents[1]
PUBLISHER = ROOT / "scripts" / "mint_native_receipt_publish.py"
RECEIPT = b'{"attempt":"new"}\n'
DIGEST = b"abc123  boot-native-receipt.json\n"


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
            "if [ \"${MINT_MODE:-ok}\" = interrupt ]; then\n"
            "  : > \"$MINT_MARKER\"\n"
            "  sleep 60\n"
            "fi\n"
            "printf '{\\\"attempt\\\":\\\"new\\\"}\\n' > \"$out/boot-native-receipt.json\"\n"
            "printf 'abc123  boot-native-receipt.json\\n' > \"$out/boot-native-receipt.json.sha256\"\n"
        )
        self.mint.chmod(0o755)
        self.log = self.root / "mint.log"

    def tearDown(self) -> None:
        self.temp.cleanup()

    def run_mint(self, mode: str = "ok") -> subprocess.CompletedProcess[str]:
        env = os.environ.copy()
        env["MINT_MODE"] = mode
        return subprocess.run(
            [
                sys.executable, str(PUBLISHER),
                "--prefix", str(self.prefix), "--mint", str(self.mint),
                "--java", "/mock/java", "--supervisor", "/mock/supervisor",
                "--sha256sum", "/mock/sha256sum", "--log", str(self.log),
            ],
            env=env, text=True, capture_output=True, check=False,
        )

    def assert_no_stage(self) -> None:
        self.assertEqual(list(self.share.glob(".boot-native-mint-*")), [])

    def test_success_publishes_pair(self) -> None:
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
        marker = self.root / "mint-started"
        env = os.environ.copy()
        env["MINT_MODE"] = "interrupt"
        env["MINT_MARKER"] = str(marker)
        command = [
            sys.executable, str(PUBLISHER),
            "--prefix", str(self.prefix), "--mint", str(self.mint),
            "--java", "/mock/java", "--supervisor", "/mock/supervisor",
            "--sha256sum", "/mock/sha256sum", "--log", str(self.log),
        ]
        process = subprocess.Popen(command, env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        deadline = time.monotonic() + 5
        while not marker.exists() and process.poll() is None and time.monotonic() < deadline:
            time.sleep(0.02)
        self.assertTrue(marker.exists(), "mock mint did not reach its interruption point")
        process.terminate()
        _stdout, stderr = process.communicate(timeout=5)
        self.assertEqual(process.returncode, 143, stderr)
        self.assert_no_stage()
        succeeded = self.run_mint()
        self.assertEqual(succeeded.returncode, 0, succeeded.stderr)
        self.assertEqual((self.share / "boot-native-receipt.json").read_bytes(), RECEIPT)
        self.assertEqual((self.share / "boot-native-receipt.json.sha256").read_bytes(), DIGEST)
        self.assert_no_stage()


if __name__ == "__main__":
    unittest.main()
