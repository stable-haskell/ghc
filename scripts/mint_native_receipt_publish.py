#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Mint a native receipt into private staging and publish only a full pair."""

from __future__ import annotations

import argparse
import hashlib
import os
from pathlib import Path
import signal
import shutil
import stat
import subprocess
import sys
import tempfile
from typing import Optional

RECEIPT = "boot-native-receipt.json"
DIGEST = RECEIPT + ".sha256"
RECEIPT_CAP = 1048576
DIGEST_CAP = 65
active_child: Optional[subprocess.Popen] = None
cleanup_proven = True


def stop_child() -> None:
    global cleanup_proven
    child = active_child
    if child is None:
        return
    if child.stdin is not None and not child.stdin.closed:
        child.stdin.close()
    try:
        status = child.wait(timeout=60)
    except subprocess.TimeoutExpired:
        # The C supervisor owns tool-group termination. While its direct
        # process is still unreaped, SIGTERM asks it to run that same bounded
        # cleanup path; never kill the supervisor and claim containment.
        child.send_signal(signal.SIGTERM)
        try:
            status = child.wait(timeout=60)
        except subprocess.TimeoutExpired:
            cleanup_proven = False
            raise RuntimeError("native supervisor did not finish bounded group cleanup")
    if status == 126 or status < 0:
        cleanup_proven = False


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


def read_bounded(path: Path, cap: int, label: str) -> bytes:
    info = path.lstat()
    if not stat.S_ISREG(info.st_mode):
        raise ValueError(f"{label} is not a regular file; refusing")
    if info.st_size > cap:
        raise ValueError(f"{label} exceeds {cap} bytes; refusing")
    with path.open("rb") as source:
        contents = source.read(cap + 1)
    if len(contents) > cap:
        raise ValueError(f"{label} exceeds {cap} bytes; refusing")
    return contents


def read_staged_pair(stage: Path) -> tuple[bytes, bytes]:
    receipt_path = stage / RECEIPT
    digest_path = stage / DIGEST
    receipt = read_bounded(receipt_path, RECEIPT_CAP, f"minted {RECEIPT}")
    digest_record = read_bounded(digest_path, DIGEST_CAP, f"minted {DIGEST}")
    expected = hashlib.sha256(receipt).hexdigest().encode("ascii") + b"\n"
    if digest_record != expected:
        raise ValueError("minted receipt SHA record is not the canonical digest of its receipt")
    return receipt, digest_record


def publish_pair(
    stage: Path,
    share: Path,
    pair: tuple[bytes, bytes],
    replace=os.replace,
) -> None:
    names = (RECEIPT, DIGEST)
    previous: dict[str, tuple[bytes, int] | None] = {}
    for name in names:
        target = share / name
        try:
            info = target.lstat()
        except FileNotFoundError:
            previous[name] = None
        else:
            if not stat.S_ISREG(info.st_mode):
                raise ValueError(f"installed {name} is not a regular file; refusing replacement")
            cap = RECEIPT_CAP if name == RECEIPT else DIGEST_CAP
            previous[name] = (read_bounded(target, cap, f"installed {name}"), stat.S_IMODE(info.st_mode))

    ready: dict[str, Path] = {}
    for name, contents in zip(names, pair):
        source = stage / name
        ready_path = stage / ("publish-" + name)
        ready_path.write_bytes(contents)
        ready_path.chmod(stat.S_IMODE(source.lstat().st_mode))
        ready[name] = ready_path

    try:
        replace(ready[RECEIPT], share / RECEIPT)
        replace(ready[DIGEST], share / DIGEST)
    except BaseException:
        # A catchable failure or signal between renames restores the prior
        # bytes (or removes newly introduced files) before it propagates.
        for name in names:
            target = share / name
            saved = previous[name]
            if saved is None:
                try:
                    target.unlink()
                except FileNotFoundError:
                    pass
            else:
                contents, mode = saved
                rollback = stage / ("rollback-" + name)
                with rollback.open("wb") as output:
                    output.write(contents)
                rollback.chmod(mode)
                os.replace(rollback, target)
        raise


def main() -> int:
    global cleanup_proven
    cleanup_proven = True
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
                    [
                        args.supervisor, "--timeout-ms", "1800000",
                        "--cpu-seconds", "600", "--", *command,
                    ],
                    stdin=subprocess.PIPE, stdout=output, stderr=subprocess.STDOUT,
                    start_new_session=True,
                )
                try:
                    return_code = active_child.wait(timeout=1800)
                except subprocess.TimeoutExpired:
                    stop_child()
                    return_code = 124
                finally:
                    if active_child.stdin is not None and not active_child.stdin.closed:
                        active_child.stdin.close()
                    active_child = None
        except OSError as exc:
            print(f"receipt publish: could not run mint: {exc}", file=sys.stderr)
            return 2
        if return_code != 0:
            if return_code == 126 or return_code < 0:
                cleanup_proven = False
            print(f"receipt mint failed (rc={return_code}); see {log}", file=sys.stderr)
            return 2

        try:
            pair = read_staged_pair(stage)
            publish_pair(stage, share, pair)
        except (OSError, ValueError) as exc:
            print(f"receipt publish refused: {exc}", file=sys.stderr)
            return 2
        print(f"minted bound native receipt against the final prefix (log: {log})")
        return 0
    finally:
        if cleanup_proven:
            shutil.rmtree(stage)
        else:
            print(f"receipt publish: cleanup not proven; preserving owned stage {stage}", file=sys.stderr)


if __name__ == "__main__":
    raise SystemExit(main())
