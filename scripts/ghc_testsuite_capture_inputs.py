# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Recognize one pinned upstream golden input, never a captured output.

The macOS cgrun003 normal-way recipe discovers a symlinked source directory;
pinned testlib then symlinks its inputs into the owned test directory. This
predicate recognizes only those two roles resolving to the exact immutable
oracle. Copies, other tests and run.stdout/run.stderr remain subject to the
caller's unchanged strict output checks. It neither reads nor filters output.
"""
from __future__ import annotations

import hashlib
import os
from pathlib import Path
import re
import stat

ORACLE = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests/'
              'codeGen/should_run/cgrun003.stdout')
ORACLE_SHA256 = '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0'
ORACLE_BYTES = 3


def _role(parts: tuple[str, ...]) -> bool:
    if not parts or not re.fullmatch(r'official-cgrun003-[A-Za-z0-9_-]+', parts[0]):
        return False
    discovery = len(parts) == 4 and parts[1:] == ('discovery', 'codeGen', 'cgrun003.stdout')
    staged = (len(parts) == 7 and parts[1] == 'tmp'
              and re.fullmatch(r'ghctest-[A-Za-z0-9_-]+', parts[2]) is not None
              and parts[3:] == ('test   spaces', 'codeGen', 'cgrun003.run', 'cgrun003.stdout'))
    return discovery or staged


def _snapshot(info: os.stat_result) -> tuple[int, ...]:
    return (info.st_dev, info.st_ino, info.st_mode, info.st_size,
            info.st_mtime_ns, info.st_ctime_ns)


def is_bound_expected_input(path: Path, owned_tmp: Path, oracle: Path,
                            expected_sha256: str) -> bool:
    """True only for the two bound cgrun003 golden-input roles.

    False means *not excluded*: the caller must still apply its normal raw
    capture validation and accounting. This is a classification observation,
    not a substitute for the caller's ownership/admission or final bindings.
    Reads are bounded to four bytes even if an alleged oracle changes size.
    """
    if oracle != ORACLE or expected_sha256 != ORACLE_SHA256:
        return False
    if not path.is_absolute() or not owned_tmp.is_absolute() or '..' in path.parts:
        return False
    try:
        parts = path.relative_to(owned_tmp).parts
        if not _role(parts) or owned_tmp.resolve(strict=True) != owned_tmp:
            return False
        # Every owned directory must be real and caller-owned. Only the exact
        # discovery/codeGen parent may be a link into the pinned source tree.
        parent = owned_tmp
        for index in range(len(parts)):
            info = parent.lstat()
            discovery_parent = len(parts) == 4 and index == 3
            if discovery_parent:
                if parent.resolve(strict=True) != oracle.parent:
                    return False
            elif not stat.S_ISDIR(info.st_mode) or info.st_uid != os.geteuid():
                return False
            if index < len(parts) - 1:
                parent = parent / parts[index]
        if path.resolve(strict=True) != oracle or oracle.resolve(strict=True) != oracle:
            return False
        before = oracle.lstat()
        if not stat.S_ISREG(before.st_mode) or before.st_size != ORACLE_BYTES:
            return False
        with oracle.open('rb') as handle:
            data = handle.read(ORACLE_BYTES + 1)
        after = oracle.lstat()
        return (len(data) == ORACLE_BYTES
                and hashlib.sha256(data).hexdigest() == expected_sha256
                and _snapshot(before) == _snapshot(after)
                and path.resolve(strict=True) == oracle)
    except (OSError, RuntimeError, ValueError):
        return False
