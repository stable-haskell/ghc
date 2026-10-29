#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Run the next pinned official GHC case through the installed JVM compiler.

The selected upstream declaration is primops/should_run/T7689(normal):
compile_and_run with no extra options. It exercises Int# bitwise primops and
compares unmodified stdout/stderr with the upstream golden. It is one normal
way case; the suite's other ways are not claimed as passes.
"""
from __future__ import annotations

import hashlib
import json
import os
import shlex
import shutil
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
UPSTREAM = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite')
PYTHON = Path('/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3')
CASE = 'T7689'
DIRECTORY = 'primops/should_run'
EXPECTED = {
    'tests/primops/should_run/all.T': 'fa26783a2e968ff3aaae431f99b5de9f9865863260ccb62461244526adccecac',
    'tests/primops/should_run/T7689.hs': 'cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e',
    'tests/primops/should_run/T7689.stdout': '5a739d86002a7da226f1b8d5201d49cffab598cad77b77171a80f5e8bffa9d44',
}


def _load(name, path):
    import importlib.util
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


smoke = _load('official_smoke_for_next_case', ROOT / 'tests/e2e/test_ghc_testsuite_official_smoke.py')
demo = smoke.demo


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _check_bindings(test, check_python=False):
    if check_python:
        test.assertEqual(Path(sys.executable).resolve(), PYTHON.resolve())
    for relative, digest in EXPECTED.items():
        test.assertEqual(_sha((UPSTREAM / relative).read_bytes()), digest, relative)
    declaration = (UPSTREAM / 'tests/primops/should_run/all.T').read_text()
    test.assertIn("test('T7689', normal, compile_and_run, [''])", declaration)
    source_dir = UPSTREAM / 'tests' / DIRECTORY
    test.assertEqual(sorted(p.name for p in source_dir.glob(CASE + '.*')),
                     ['T7689.hs', 'T7689.stdout'])


def _argv(work):
    for path in (work, PYTHON, smoke.CONFIG_PATH, smoke.WRAPPER_PATH):
        smoke._safe_shell_path(path)
    return [str(PYTHON), '-B', '-u', str(UPSTREAM / 'driver/runtests.py'),
            '--top', str(UPSTREAM), '--config-file', str(smoke.CONFIG_PATH),
            '--rootdir', 'primops', '--only', CASE, '--way', 'normal', '--threads', '1',
            '--target-wrapper', shlex.join([str(PYTHON), '-B', str(smoke.WRAPPER_PATH)]),
            '--config', 'timeout_prog=' + repr(str(work / 'timeout')),
            '-e', 'config.timeout=120', '-e', 'config.cleanup=False',
            '-e', 'config.verbose=3', '-e', 'config.supports_colors=False',
            '--summary-file', str(work / 'results/summary.txt'),
            '--junit', str(work / 'results/junit.xml')]


def _retain_case(work, log):
    """Retain this case's own produced artifacts on both PASS and RED."""
    retained = {}
    for name in (f'{CASE}.comp.stderr', f'{CASE}.run.stdout', f'{CASE}.run.stderr', CASE):
        paths = list((work / 'tmp').rglob(name))
        retained[name] = []
        for index, path in enumerate(paths):
            if path.is_symlink() or not path.is_file() or not path.resolve().is_relative_to(work / 'tmp'):
                raise smoke.SmokeFailure('harness', 'unsafe produced artifact during retention: ' + str(path))
            dest = log / f'retained-{index}-{name}'
            if not dest.exists():
                shutil.copy2(path, dest)
            retained[name].append(smoke.common._file_binding(dest))
    for name in ('summary.txt', 'junit.xml'):
        path = smoke._report_path(work, name)
        retained[name] = None
        if path is not None:
            dest = log / name
            if not dest.exists():
                shutil.copy2(path, dest)
            retained[name] = smoke.common._file_binding(dest)
    (log / 'retained-artifacts.json').write_text(json.dumps(retained, indent=2) + '\n')


class GhcTestsuiteNextCases(unittest.TestCase):
    def test_T7689_normal(self):
        smoke._required(os.environ)
        _check_bindings(self, check_python=True)
        target = smoke.adapter.load_target(os.environ)
        profiles = tuple(smoke._profile(os.environ[name]) for name in smoke.PROFILE_NAMES)
        self.assertEqual(smoke.wrapper.resolve_java(os.environ).resolve(),
                         (target.java_home / 'bin/java').resolve())
        log = demo.case_log(self)
        work = demo.fresh_work(self, 'official-T7689-')
        for name in ('discovery', 'tmp', 'home', 'results'):
            (work / name).mkdir()
        (work / 'discovery/primops').symlink_to(UPSTREAM / 'tests/primops/should_run', target_is_directory=True)
        timeout = work / 'timeout'
        timeout.write_bytes(smoke._timeout_bytes((UPSTREAM / 'timeout/timeout.py').read_bytes()))
        timeout.chmod(0o700)
        argv = _argv(work)
        env = smoke._harness_env(os.environ, work, target, profiles)
        source = UPSTREAM / 'tests' / DIRECTORY
        (log / 'original.T7689.hs').write_bytes((source / 'T7689.hs').read_bytes())
        (log / 'original.T7689.stdout').write_bytes((source / 'T7689.stdout').read_bytes())
        (log / 'inputs.json').write_text(json.dumps({
            'upstream_revision': smoke.REVISION,
            'selected_declaration': "test('T7689', normal, compile_and_run, [''])",
            'selected_case': CASE, 'way': 'normal', 'case_bindings': EXPECTED,
            'adapter_bindings': smoke.ADAPTER_PINS, 'argv': argv,
            'claim': 'one official normal-way upstream golden differential',
            'admission_marker_is_not_proof': True,
        }, indent=2, default=str) + '\n')
        primary = None
        try:
            result = demo.run_child(self, log, 'official-harness', smoke.common._limited(argv),
                                    work / 'discovery', smoke.HARNESS_WALL, env, tee_output=True)
            outputs = {}
            for suffix in ('comp.stderr', 'run.stdout', 'run.stderr'):
                path = smoke._unique_output(work, f'{CASE}.{suffix}')
                outputs[suffix] = path.read_bytes()
                shutil.copy2(path, log / f'retained-T7689.{suffix}')
            report = smoke._read_report(work, 'summary.txt')
            junit = smoke._read_report(work, 'junit.xml')
            counters = smoke._summary(report)
            suite = smoke._junit(junit)
            self.assertEqual(result.returncode, 0)
            self.assertEqual(counters, smoke.SUMMARY)
            self.assertEqual(suite.get('tests'), '1')
            self.assertEqual(suite.get('failures'), '0')
            self.assertEqual(suite.get('errors'), '0')
            self.assertEqual(len(suite), 1)
            self.assertEqual(suite[0].get('name'), 'T7689(normal)')
            self.assertEqual(outputs['run.stdout'], (source / 'T7689.stdout').read_bytes())
            self.assertEqual(outputs['run.stderr'], b'')
            self.assertTrue(outputs['comp.stderr'] is not None)
            jar = smoke._unique_output(work, CASE)
            smoke.wrapper.check_target(str(jar))
            self.assertEqual(_sha((work / 'tmp/T7689.hs').read_bytes()), EXPECTED['tests/primops/should_run/T7689.hs'])
            (log / 'outcome.json').write_text(json.dumps({
                'result': 'PASS', 'official_normal_passes': 1,
                'official_g1_skip': True, 'stdout_sha256': _sha(outputs['run.stdout']),
                'jar_sha256': _sha(jar.read_bytes()),
                'claim': 'one normal-way differential only; no broader qualification',
            }, indent=2) + '\n')
        except BaseException as error:
            primary = error
            (log / 'failure.json').write_text(json.dumps({
                'phase': getattr(error, 'phase', 'harness-or-assertion'),
                'error': repr(error), 'original_harness_status': locals().get('result', None).returncode
                if 'result' in locals() else None,
                'claim': 'NOT ACCEPTANCE; preserved original sources and harness log',
            }, indent=2) + '\n')
            raise
        finally:
            try:
                _retain_case(work, log)
            except BaseException as error:
                if primary is None:
                    raise
                primary.add_note('Additional T7689 artifact retention failure: ' + repr(error))

    def test_pinned_case_action_and_inputs(self):
        _check_bindings(self)
        self.assertEqual((UPSTREAM / 'tests/primops/should_run/T7689.stdout').read_bytes()[-1:], b'\n')


if __name__ == '__main__':
    unittest.main()
