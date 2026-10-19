# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Recognize twelve pinned upstream golden inputs, never captured outputs.

The macOS cgrun003/004 normal-way recipes discover a symlinked source directory;
pinned testlib then symlinks its inputs into the owned test directory. The
retained multi-case runner uses its separate closed layout for cgrun005/006
and cgrun008/009/010/011/012/013/014/015.
Only each case's two roles resolving to its exact immutable oracle qualify.
Copies, other tests and run.stdout/run.stderr remain subject to the caller's
unchanged strict output checks. This predicate neither reads nor filters output.
Source validation and independent native positive-result provenance remain the
caller's responsibility.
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
CGRUN004_ORACLE = ORACLE.with_name('cgrun004.stdout')
CGRUN004_ORACLE_SHA256 = '2e6d31a5983a91251bfae5aefa1c0a19d8ba3cf601d0e8a706b4cfa9661a6b8a'
CGRUN004_ORACLE_BYTES = 2
CGRUN005_ORACLE = ORACLE.with_name('cgrun005.stdout')
CGRUN005_ORACLE_SHA256 = 'a3aa43b3030cfe76e261cecfcbf8b1b6935f658f603751586e78439435498fee'
CGRUN005_ORACLE_BYTES = 7
CGRUN006_ORACLE = ORACLE.with_name('cgrun006.stdout')
CGRUN006_ORACLE_SHA256 = '1a252402972f6057fa53cc172b52b9ffca698e18311facd0f3b06ecaaef79e17'
CGRUN006_ORACLE_BYTES = 3
CGRUN008_ORACLE = ORACLE.with_name('cgrun008.stdout')
CGRUN008_ORACLE_SHA256 = 'a1fb50e6c86fae1679ef3351296fd6713411a08cf8dd1790a4fd05fae8688164'
CGRUN008_ORACLE_BYTES = 3
CGRUN009_ORACLE = ORACLE.with_name('cgrun009.stdout')
CGRUN009_ORACLE_SHA256 = 'f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06'
CGRUN009_ORACLE_BYTES = 2
CGRUN010_ORACLE = ORACLE.with_name('cgrun010.stdout')
CGRUN010_ORACLE_SHA256 = '10159baf262b43a92d95db59dae1f72c645127301661e0a3ce4e38b295a97c58'
CGRUN010_ORACLE_BYTES = 2
CGRUN011_ORACLE = ORACLE.with_name('cgrun011.stdout')
CGRUN011_ORACLE_SHA256 = '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0'
CGRUN011_ORACLE_BYTES = 3
CGRUN012_ORACLE = ORACLE.with_name('cgrun012.stdout')
CGRUN012_ORACLE_SHA256 = '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0'
CGRUN012_ORACLE_BYTES = 3
CGRUN013_ORACLE = ORACLE.with_name('cgrun013.stdout')
CGRUN013_ORACLE_SHA256 = 'e59660ee960c614fb40611beef4aa18a0589f7268737473eb924ea2c300b7460'
CGRUN013_ORACLE_BYTES = 7
CGRUN014_ORACLE = ORACLE.with_name('cgrun014.stdout')
CGRUN014_ORACLE_SHA256 = 'a3a2cf633f4e293ab3c0b45cc91ba60141374788900a734449da87627c7e9c6f'
CGRUN014_ORACLE_BYTES = 16
CGRUN015_ORACLE = ORACLE.with_name('cgrun015.stdout')
CGRUN015_ORACLE_SHA256 = '559aead08264d5795d3909718cdd05abd49572e84fe55590eef31a88a08fdffd'
CGRUN015_ORACLE_BYTES = 1


def _role(parts: tuple[str, ...], case: str) -> bool:
    if case in ('cgrun003', 'cgrun004'):
        prefix, directory = 'official-' + case, 'codeGen'
    elif case in ('cgrun005', 'cgrun006', 'cgrun008', 'cgrun009', 'cgrun010',
                  'cgrun011', 'cgrun012', 'cgrun013', 'cgrun014', 'cgrun015'):
        prefix, directory = 'official-cases-codeGen', 'cases'
    else:
        return False
    if not parts or not re.fullmatch(prefix + r'-[A-Za-z0-9_-]+', parts[0]):
        return False
    discovery = len(parts) == 4 and parts[1:] == ('discovery', directory, case + '.stdout')
    staged = (len(parts) == 7 and parts[1] == 'tmp'
              and re.fullmatch(r'ghctest-[A-Za-z0-9_-]+', parts[2]) is not None
              and parts[3:] == ('test   spaces', directory, case + '.run', case + '.stdout'))
    return discovery or staged


def _snapshot(info: os.stat_result) -> tuple[int, ...]:
    return (info.st_dev, info.st_ino, info.st_mode, info.st_size,
            info.st_mtime_ns, info.st_ctime_ns)


def is_bound_expected_input(path: Path, owned_tmp: Path, oracle: Path,
                            expected_sha256: str) -> bool:
    """True only for exact roles of a bound cgrun003–006 or cgrun008–015 input.

    False means *not excluded*: the caller must still apply its normal raw
    capture validation and accounting. This is a classification observation,
    not a substitute for the caller's ownership/admission or final bindings.
    Reads are bounded to the pinned byte count plus one (at most seventeen bytes),
    even if an alleged oracle changes size.
    """
    if oracle == ORACLE and expected_sha256 == ORACLE_SHA256:
        case, expected_bytes = 'cgrun003', ORACLE_BYTES
    elif oracle == CGRUN004_ORACLE and expected_sha256 == CGRUN004_ORACLE_SHA256:
        case, expected_bytes = 'cgrun004', CGRUN004_ORACLE_BYTES
    elif oracle == CGRUN005_ORACLE and expected_sha256 == CGRUN005_ORACLE_SHA256:
        case, expected_bytes = 'cgrun005', CGRUN005_ORACLE_BYTES
    elif oracle == CGRUN006_ORACLE and expected_sha256 == CGRUN006_ORACLE_SHA256:
        case, expected_bytes = 'cgrun006', CGRUN006_ORACLE_BYTES
    elif oracle == CGRUN008_ORACLE and expected_sha256 == CGRUN008_ORACLE_SHA256:
        case, expected_bytes = 'cgrun008', CGRUN008_ORACLE_BYTES
    elif oracle == CGRUN009_ORACLE and expected_sha256 == CGRUN009_ORACLE_SHA256:
        case, expected_bytes = 'cgrun009', CGRUN009_ORACLE_BYTES
    elif oracle == CGRUN010_ORACLE and expected_sha256 == CGRUN010_ORACLE_SHA256:
        case, expected_bytes = 'cgrun010', CGRUN010_ORACLE_BYTES
    elif oracle == CGRUN011_ORACLE and expected_sha256 == CGRUN011_ORACLE_SHA256:
        case, expected_bytes = 'cgrun011', CGRUN011_ORACLE_BYTES
    elif oracle == CGRUN012_ORACLE and expected_sha256 == CGRUN012_ORACLE_SHA256:
        case, expected_bytes = 'cgrun012', CGRUN012_ORACLE_BYTES
    elif oracle == CGRUN013_ORACLE and expected_sha256 == CGRUN013_ORACLE_SHA256:
        case, expected_bytes = 'cgrun013', CGRUN013_ORACLE_BYTES
    elif oracle == CGRUN014_ORACLE and expected_sha256 == CGRUN014_ORACLE_SHA256:
        case, expected_bytes = 'cgrun014', CGRUN014_ORACLE_BYTES
    elif oracle == CGRUN015_ORACLE and expected_sha256 == CGRUN015_ORACLE_SHA256:
        case, expected_bytes = 'cgrun015', CGRUN015_ORACLE_BYTES
    else:
        return False
    if not path.is_absolute() or not owned_tmp.is_absolute() or '..' in path.parts:
        return False
    try:
        parts = path.relative_to(owned_tmp).parts
        if not _role(parts, case) or owned_tmp.resolve(strict=True) != owned_tmp:
            return False
        # Every owned directory must be real and caller-owned. Only the exact
        # discovery/<bound directory alias> parent may link into the pinned tree.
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
        if not stat.S_ISREG(before.st_mode) or before.st_size != expected_bytes:
            return False
        with oracle.open('rb') as handle:
            data = handle.read(expected_bytes + 1)
        after = oracle.lstat()
        return (len(data) == expected_bytes
                and hashlib.sha256(data).hexdigest() == expected_sha256
                and _snapshot(before) == _snapshot(after)
                and path.resolve(strict=True) == oracle)
    except (OSError, RuntimeError, ValueError):
        return False


def is_bound_retained_expected_input(path: Path, retained_tmp: Path,
                                     original_tmp: Path, oracle: Path,
                                     expected_sha256: str) -> bool:
    """Identify exact closed multi-case input-link provenance after owned cleanup.

    This is NOT an output-cap exclusion: the caller must still account for
    the preserved symlink payload. Live classification remains separate.
    Only the closed staged role may point back to its removed original
    discovery path; the retained discovery alias must independently prove
    the exact pinned oracle. This observation never follows a dangling link
    or authorizes a filesystem write, signal, cleanup, or admission.
    """
    if oracle == CGRUN005_ORACLE and expected_sha256 == CGRUN005_ORACLE_SHA256:
        case = 'cgrun005'
    elif oracle == CGRUN006_ORACLE and expected_sha256 == CGRUN006_ORACLE_SHA256:
        case = 'cgrun006'
    elif oracle == CGRUN008_ORACLE and expected_sha256 == CGRUN008_ORACLE_SHA256:
        case = 'cgrun008'
    elif oracle == CGRUN009_ORACLE and expected_sha256 == CGRUN009_ORACLE_SHA256:
        case = 'cgrun009'
    elif oracle == CGRUN010_ORACLE and expected_sha256 == CGRUN010_ORACLE_SHA256:
        case = 'cgrun010'
    elif oracle == CGRUN011_ORACLE and expected_sha256 == CGRUN011_ORACLE_SHA256:
        case = 'cgrun011'
    elif oracle == CGRUN012_ORACLE and expected_sha256 == CGRUN012_ORACLE_SHA256:
        case = 'cgrun012'
    elif oracle == CGRUN013_ORACLE and expected_sha256 == CGRUN013_ORACLE_SHA256:
        case = 'cgrun013'
    elif oracle == CGRUN014_ORACLE and expected_sha256 == CGRUN014_ORACLE_SHA256:
        case = 'cgrun014'
    elif oracle == CGRUN015_ORACLE and expected_sha256 == CGRUN015_ORACLE_SHA256:
        case = 'cgrun015'
    else:
        return False
    if any(not q.is_absolute() or '..' in q.parts
           for q in (path, retained_tmp, original_tmp)):
        return False
    if retained_tmp.name != 'tmp' or retained_tmp.parent.name != 'retained-scratch':
        return False
    capsule = retained_tmp.parent.parent
    if original_tmp != capsule / 'scratch/tmp':
        return False
    try:
        parts = path.relative_to(retained_tmp).parts
        if len(parts) != 7 or not _role(parts, case):
            return False
        expected_target = original_tmp / parts[0] / 'discovery/cases' / (case + '.stdout')
        alias = retained_tmp / parts[0] / 'discovery/cases'
        counterpart = alias / (case + '.stdout')

        def directory_snapshot(q):
            info = q.lstat()
            if (not stat.S_ISDIR(info.st_mode) or info.st_uid != os.geteuid()
                    or q.resolve(strict=True) != q):
                raise ValueError('retained parent is not canonical caller-owned directory')
            return _snapshot(info) + (info.st_uid,)

        def link_snapshot(q, target):
            info = q.lstat()
            if (not stat.S_ISLNK(info.st_mode) or info.st_uid != os.geteuid()
                    or os.readlink(q) != target):
                raise ValueError('retained input link spelling/ownership changed')
            return _snapshot(info) + (info.st_uid,)

        def original_target_absent():
            # Every still-existing old parent must also be real and owned;
            # an absent parent proves this exact old target is absent now.
            parent = capsule / 'scratch'
            for component in ('tmp', parts[0], 'discovery', 'cases'):
                try:
                    directory_snapshot(parent)
                except FileNotFoundError:
                    return True
                parent = parent / component
            try:
                directory_snapshot(parent)
                expected_target.lstat()
            except FileNotFoundError:
                return True
            return False

        parents = [capsule, retained_tmp.parent, retained_tmp, alias.parent]
        parent = retained_tmp
        for component in parts[:-1]:
            parent = parent / component
            parents.append(parent)
        before_parents = {q: directory_snapshot(q) for q in parents}
        before_link = link_snapshot(path, str(expected_target))
        before_alias = link_snapshot(alias, str(oracle.parent))
        if not original_target_absent():
            return False
        if not is_bound_expected_input(counterpart, retained_tmp, oracle, expected_sha256):
            return False
        return (before_link == link_snapshot(path, str(expected_target))
                and before_alias == link_snapshot(alias, str(oracle.parent))
                and all(before_parents[q] == directory_snapshot(q) for q in parents)
                and original_target_absent())
    except (OSError, RuntimeError, ValueError):
        return False
