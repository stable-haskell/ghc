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
import re
import shlex
import shutil
import sys
import tempfile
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
EXPECTED_SUMMARY = dict(smoke.SUMMARY)
EXPECTED_SUMMARY['test cases, of which'] = 1
EXPECTED_SUMMARY['were skipped'] = 0


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _check_bindings(test, check_python=False):
    if check_python:
        test.assertEqual(Path(sys.executable).resolve(), PYTHON.resolve())
    # This also rehashes the exact pinned official runner, config, timeout,
    # and all three protected local adapter/config files used by this route.
    smoke._check_pins(test)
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


def _write_inputs(path, argv):
    record = {
        'upstream_revision': smoke.REVISION,
        'selected_declaration': "test('T7689', normal, compile_and_run, [''])",
        'selected_case': CASE, 'way': 'normal', 'case_bindings': EXPECTED,
        'adapter_bindings': {str(path): digest for path, digest in smoke.ADAPTER_PINS.items()},
        'argv': argv,
        'claim': 'one official normal-way upstream golden differential',
        'admission_marker_is_not_proof': True,
    }
    path.write_text(json.dumps(record, indent=2) + '\n')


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


def _optional_output(work, name):
    try:
        return smoke._unique_output(work, name).read_bytes()
    except smoke.SmokeFailure:
        return None


def _compiled_source(work):
    # Upstream nests source copies below its generated test working directory.
    return smoke._unique_output(work, f'{CASE}.hs')


def _observe_result(work, returncode):
    outputs = {suffix: _optional_output(work, f'{CASE}.{suffix}')
               for suffix in ('comp.stderr', 'run.stdout', 'run.stderr')}
    summary_raw = smoke._read_report(work, 'summary.txt')
    junit_raw = smoke._read_report(work, 'junit.xml')
    counters = smoke._summary(summary_raw) if summary_raw is not None else None
    suite = smoke._junit(junit_raw) if junit_raw is not None else None
    testcase = suite[0] if suite is not None and len(suite) == 1 else None
    reason = (testcase.find('failure').get('message', '')
              if testcase is not None and testcase.find('failure') is not None else '')
    compile_output = outputs['comp.stderr'] or b''
    runtime_output = outputs['run.stderr'] or b''
    unsupported = any(re.search(rb'(?m)^(?:ghc-testsuite compiler adapter:|ghc-testsuite-target-wrapper: UNSUPPORTED:)', data)
                      for data in (compile_output, runtime_output))
    if unsupported:
        category = 'unsupported'
    elif counters is None or suite is None:
        category = 'setup-failure'
    elif (counters['caused framework failures'] or counters['caused framework warnings']
          or suite.get('errors') != '0' or list(suite.iter('error'))):
        category = 'framework-failure'
    elif reason == 'exit code non-0' and outputs['comp.stderr'] is not None:
        category = 'compile-failure'
    elif (reason in ('bad stdout', 'bad stderr')
          or re.fullmatch(r'bad exit code \((?:0|[1-9][0-9]*|-[1-9][0-9]*)\)', reason)
          or reason == 'bad exit code (99): test timeout'
          or outputs['run.stdout'] != (UPSTREAM / 'tests' / DIRECTORY / f'{CASE}.stdout').read_bytes()
          or outputs['run.stderr'] != b''):
        category = 'runtime-failure'
    elif (returncode == 0 and counters == EXPECTED_SUMMARY and suite.get('tests') == '1'
          and suite.get('failures') == '0' and suite.get('errors') == '0'
          and len(suite) == 1 and testcase is not None
          and testcase.get('name') == f'{CASE}(normal)'):
        category = 'pass'
    else:
        category = 'framework-failure'
    return category, outputs, counters, suite, reason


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
        original_source = (source / 'T7689.hs').read_bytes()
        original_stdout = (source / 'T7689.stdout').read_bytes()
        (log / 'original.T7689.hs').write_bytes(original_source)
        (log / 'original.T7689.stdout').write_bytes((source / 'T7689.stdout').read_bytes())
        _write_inputs(log / 'inputs.json', argv)
        primary = None
        try:
            result = demo.run_child(self, log, 'official-harness', smoke.common._limited(argv),
                                    work / 'discovery', smoke.HARNESS_WALL, env, tee_output=True)
            classification, outputs, counters, suite, reason = _observe_result(work, result.returncode)
            (log / 'result-evidence.json').write_text(json.dumps({
                'classification': classification, 'returncode': result.returncode,
                'counters': counters, 'junit_reason': reason,
                'junit_tests': suite.get('tests') if suite is not None else None,
                'junit_failures': suite.get('failures') if suite is not None else None,
                'junit_errors': suite.get('errors') if suite is not None else None,
                'raw_output_sha256': {key: _sha(value) if value is not None else None
                                      for key, value in outputs.items()},
            }, indent=2) + '\n')
            if classification != 'pass':
                raise smoke.SmokeFailure(classification, f'official {CASE} result: {reason or classification}')
            self.assertEqual(result.returncode, 0)
            self.assertEqual(counters, EXPECTED_SUMMARY)
            self.assertEqual(suite.get('tests'), '1')
            self.assertEqual(suite.get('failures'), '0')
            self.assertEqual(suite.get('errors'), '0')
            self.assertEqual(len(suite), 1)
            self.assertEqual(suite[0].get('name'), 'T7689(normal)')
            self.assertEqual(outputs['run.stdout'], original_stdout)
            self.assertEqual(outputs['run.stderr'], b'')
            self.assertTrue(outputs['comp.stderr'] is not None)
            jar = smoke._unique_output(work, CASE)
            smoke.wrapper.check_target(str(jar))
            compiled_source = _compiled_source(work).read_bytes()
            self.assertEqual(compiled_source, original_source)
            (log / 'outcome.json').write_text(json.dumps({
                'result': 'PASS', 'official_normal_passes': 1,
                'official_normal_cases': 1, 'official_skips': 0,
                'stdout_sha256': _sha(outputs['run.stdout']),
                'jar_sha256': _sha(jar.read_bytes()),
                'claim': 'one normal-way differential only; no broader qualification',
            }, indent=2) + '\n')
        except BaseException as error:
            primary = error
            (log / 'failure.json').write_text(json.dumps({
                'phase': getattr(error, 'phase', 'harness-or-assertion'),
                'classification': locals().get('classification'),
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

    def test_compiled_source_is_found_under_upstream_work_directory(self):
        with tempfile.TemporaryDirectory() as raw:
            work = Path(raw).resolve()
            path = work / 'tmp/test spaces/T7689.run/T7689.hs'
            path.parent.mkdir(parents=True)
            path.write_bytes(b'original source')
            self.assertEqual(_compiled_source(work).read_bytes(), b'original source')

    def test_inputs_record_serializes_bound_adapter_paths(self):
        with tempfile.TemporaryDirectory() as raw:
            destination = Path(raw) / 'inputs.json'
            _write_inputs(destination, ['runner', '--only', CASE])
            record = json.loads(destination.read_text())
            self.assertEqual(record['adapter_bindings'], {
                str(path): digest for path, digest in smoke.ADAPTER_PINS.items()})
            self.assertEqual(record['argv'], ['runner', '--only', CASE])

    def test_compile_failure_is_classified_without_run_streams(self):
        with tempfile.TemporaryDirectory() as raw:
            work = Path(raw).resolve()
            (work / 'tmp').mkdir()
            (work / 'results').mkdir()
            (work / 'tmp/T7689.comp.stderr').write_bytes(b'compile diagnostic\n')
            counters = dict(EXPECTED_SUMMARY)
            counters['expected passes'] = 0
            counters['unexpected failures'] = 1
            labels = [f'{value} {label}' for label, value in counters.items()]
            (work / 'results/summary.txt').write_text('\n'.join(labels) + '\n')
            (work / 'results/junit.xml').write_text(
                '<testsuites><testsuite tests="1" failures="1" errors="0">'
                '<testcase name="T7689(normal)" classname="normal">'
                '<failure type="unexpected failure" message="exit code non-0" />'
                '</testcase></testsuite></testsuites>')
            category, outputs, observed, suite, reason = _observe_result(work, 1)
            self.assertEqual(category, 'compile-failure')
            self.assertIsNone(outputs['run.stdout'])
            self.assertIsNone(outputs['run.stderr'])
            self.assertEqual(observed, counters)
            self.assertEqual(reason, 'exit code non-0')


if __name__ == '__main__':
    unittest.main()
