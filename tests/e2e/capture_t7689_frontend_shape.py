#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Capture pinned T7689 JSTG and the installed native-envelope decision.

Run only under the admitted outer controller. This diagnostic compiles but
does not execute the Haskell program or claim producer acceptance.
"""
from __future__ import annotations

import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

SOURCE = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests/primops/should_run/T7689.hs')
SOURCE_SHA256 = 'cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e'
LICENSE = SOURCE.parents[4] / 'LICENSE'
PREFIX = Path('/private/tmp/jvm-ghc-install-0029-native-cmd')
FRONTEND = PREFIX / 'libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend'
FRONTEND_SHA256 = '2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5'
ENVELOPE = PREFIX / 'libexec/ghc-jvm/module-envelope'
ENVELOPE_SHA256 = '5568588cca514773c9c1cfd35e09cc31cd0891bf9f00c7eb70bd6984bd15ac0c'
PROFILE = Path('/private/tmp/jvm-ghc-0029-admitted/compiler-usererror-capture-frontend.sb')
SHA256SUM = Path('/nix/store/0y55d4qc8fmdhmn3c890m0zbaksprycj-coreutils-9.11/bin/sha256sum')
WORK = Path('/private/tmp/jvm-ghc-0029-admitted/shell-tmp/T7689-frontend-shape-1')


def digest(path: Path) -> str:
    h = hashlib.sha256()
    with path.open('rb') as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b''):
            h.update(block)
    return h.hexdigest()


def run(name: str, argv: list[str], cwd: Path, env: dict[str, str], timeout: int) -> int:
    with (WORK / f'{name}.stdout').open('xb') as out, (WORK / f'{name}.stderr').open('xb') as err:
        process = subprocess.run(argv, cwd=cwd, env=env, stdout=out, stderr=err,
                                 timeout=timeout, check=False)
    (WORK / f'{name}.result.json').write_text(json.dumps({
        'argv': argv, 'cwd': str(cwd), 'returncode': process.returncode,
        'stdout_sha256': digest(WORK / f'{name}.stdout'),
        'stderr_sha256': digest(WORK / f'{name}.stderr'),
    }, indent=2) + '\n')
    return process.returncode


def main() -> int:
    for path, expected in ((SOURCE, SOURCE_SHA256), (FRONTEND, FRONTEND_SHA256),
                           (ENVELOPE, ENVELOPE_SHA256)):
        if digest(path) != expected:
            raise SystemExit(f'bound source/tool hash mismatch: {path}')
    if WORK.exists():
        raise SystemExit(f'diagnostic work directory already exists: {WORK}')
    WORK.mkdir(mode=0o700)
    for name in ('source', 'ghc', 'jstg', 'envelope', 'tmp', 'home'):
        (WORK / name).mkdir(mode=0o700)
    source = WORK / 'source/T7689.hs'
    shutil.copy2(SOURCE, source)
    shutil.copy2(LICENSE, WORK / 'source/LICENSE')
    if digest(source) != SOURCE_SHA256:
        raise SystemExit('copied upstream source hash mismatch')
    tools_path = (PREFIX / 'libexec/ghc-jvm/frontend-tools-path.txt').read_text().strip()
    env = {'HOME': str(WORK / 'home'), 'TMPDIR': str(WORK / 'tmp'),
           'PATH': tools_path + ':/usr/bin:/bin', 'LC_ALL': 'C'}
    frontend_argv = ['/usr/bin/sandbox-exec', '-f', str(PROFILE), str(FRONTEND),
        '--jstg-out', str(WORK / 'jstg'), '-O0', '-no-link',
        '-no-user-package-db', '-package-env', '-', '-outputdir', str(WORK / 'ghc'),
        '-i' + str(WORK / 'source'), str(source)]
    (WORK / 'bindings.json').write_text(json.dumps({
        'upstream_revision': '2c2ebfa8a18a017f023d3681efc98e6731281abd',
        'source': str(SOURCE), 'source_sha256': SOURCE_SHA256,
        'copied_source': str(source), 'copied_source_sha256': digest(source),
        'upstream_license': str(LICENSE), 'upstream_license_sha256': digest(LICENSE),
        'frontend': str(FRONTEND), 'frontend_sha256': FRONTEND_SHA256,
        'module_envelope': str(ENVELOPE), 'module_envelope_sha256': ENVELOPE_SHA256,
        'frontend_profile': str(PROFILE), 'frontend_profile_sha256': digest(PROFILE),
        'sha256sum': str(SHA256SUM), 'sha256sum_sha256': digest(SHA256SUM),
        'jstg_opt': '-O0', 'claim': 'frontend capture plus envelope diagnostic; not producer acceptance',
    }, indent=2) + '\n')
    frontend_rc = run('frontend', frontend_argv, WORK / 'source', env, 50)
    docs = sorted((WORK / 'jstg').glob('*.jstg.json'))
    (WORK / 'documents.json').write_text(json.dumps([{
        'path': str(path), 'sha256': digest(path), 'bytes': path.stat().st_size,
    } for path in docs], indent=2) + '\n')
    if frontend_rc != 0 or len(docs) != 1:
        return 1
    envelope_argv = [str(ENVELOPE), '--doc', str(docs[0]), '--source', str(source),
                     '--out', str(WORK / 'envelope'), '--sha256sum', str(SHA256SUM)]
    envelope_rc = run('envelope', envelope_argv, WORK, env, 50)
    files = sorted(path for path in WORK.rglob('*') if path.is_file())
    (WORK / 'artifact-inventory.json').write_text(json.dumps([{
        'path': str(path.relative_to(WORK)), 'sha256': digest(path), 'bytes': path.stat().st_size,
    } for path in files], indent=2) + '\n')
    (WORK / 'diagnostic-result.json').write_text(json.dumps({
        'frontend_exit': frontend_rc, 'document_count': len(docs),
        'envelope_exit': envelope_rc,
        'expected_envelope_decline_is_not_success': envelope_rc != 0,
        'claim': 'diagnostic evidence only; no backend/runtime acceptance',
    }, indent=2) + '\n')
    print(json.dumps({'work': str(WORK), 'frontend_exit': frontend_rc,
                      'documents': [p.name for p in docs], 'envelope_exit': envelope_rc}), flush=True)
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
