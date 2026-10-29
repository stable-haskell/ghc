#!/usr/bin/env python3
"""Mint a native receipt into private staging and publish only a full pair."""

from __future__ import annotations

import argparse
import os
from pathlib import Path
import signal
import shutil
import subprocess
import sys
import tempfile
from typing import Optional

RECEIPT = "boot-native-receipt.json"
DIGEST = RECEIPT + ".sha256"
active_child: Optional[subprocess.Popen] = None


def stop_child() -> None:
    child = active_child
    if child is None or child.poll() is not None:
        return
    try:
        os.killpg(child.pid, signal.SIGTERM)
    except ProcessLookupError:
        pass
    try:
        child.wait(timeout=60)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(child.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        child.wait()


def interrupted(signum: int, _frame: object) -> None:
    stop_child()
    raise SystemExit(128 + signum)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--prefix", required=True)
    parser.add_argument("--mint", required=True)
    parser.add_argument("--java", required=True)
    parser.add_argument("--supervisor", required=True)
    parser.add_argument("--sha256sum", required=True)
    parser.add_argument("--log", required=True)
    return parser.parse_args()


def main() -> int:
    for signum in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
        signal.signal(signum, interrupted)
    args = parse_args()
    prefix = Path(args.prefix).resolve(strict=True)
    share = (prefix / "share" / "ghc-jvm").resolve(strict=True)
    if not share.is_dir():
        print(f"receipt publish: share directory is missing: {share}", file=sys.stderr)
        return 2

    # The mint requires canonical owned directories. mkdtemp creates a
    # fresh private child under the canonical install share, so stale output
    # from an interrupted earlier run is never reused.
    stage = Path(tempfile.mkdtemp(prefix=".boot-native-mint-", dir=share))
    try:
        command = [
            args.mint,
            "+RTS", "-A32M", "-RTS",
            "--home", str(prefix), "--java", args.java,
            "--supervisor", args.supervisor, "--sha256sum", args.sha256sum,
            "--out", str(stage),
        ]
        log = Path(args.log)
        log.parent.mkdir(parents=True, exist_ok=True)
        try:
            with log.open("wb") as output:
                global active_child
                active_child = subprocess.Popen(
                    command, stdout=output, stderr=subprocess.STDOUT,
                    start_new_session=True,
                )
                try:
                    return_code = active_child.wait(timeout=1800)
                except subprocess.TimeoutExpired:
                    stop_child()
                    return_code = 124
                finally:
                    active_child = None
        except OSError as exc:
            print(f"receipt publish: could not run mint: {exc}", file=sys.stderr)
            return 2
        if return_code != 0:
            print(f"receipt mint failed (rc={return_code}); see {log}", file=sys.stderr)
            return 2

        staged_receipt = stage / RECEIPT
        staged_digest = stage / DIGEST
        for path in (staged_receipt, staged_digest):
            if not path.is_file() or path.is_symlink():
                print(f"receipt mint left no regular {path.name}; refusing", file=sys.stderr)
                return 2

        # Mint failure never touches the installed receipt. Once minting has
        # succeeded and both files exist, replace the installed pair from the
        # same filesystem; a concurrent reader will refuse any brief mismatch.
        os.replace(staged_receipt, share / RECEIPT)
        os.replace(staged_digest, share / DIGEST)
        print(f"minted bound native receipt against the final prefix (log: {log})")
        return 0
    finally:
        shutil.rmtree(stage)


if __name__ == "__main__":
    raise SystemExit(main())
