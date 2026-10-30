#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Run pinned official GHC cases through the installed JVM compiler.

The selectors cover primops/should_run/T7689(normal) and
codeGen/should_run/cgrun004, cgrun005, cgrun006, cgrun009(normal). Each uses its
original compile_and_run declaration and upstream golden. The codegen selectors
count one normal result and one skipped g1 way; no other ways are claimed.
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
from unittest import mock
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


def _write_inputs(path, argv, target=None, profiles=None, environ=None):
    if target is not None and profiles is not None:
        installed_files = {f'installed:{p.relative_to(target.prefix)}': smoke.common._file_binding(p)
                           for p in target.prefix.rglob('*') if p.is_file()}
        provenance = smoke._ledger_provenance(os.environ if environ is None else environ,
                                               target, profiles, installed_files)
    else:
        installed_files = {}
        provenance = {'harness': {'harness_source_commit': 'UNKNOWN: source checkout not captured',
                                  'harness_dirty_state': 'UNKNOWN: source checkout not captured',
                                  'harness_source_fingerprint': 'UNKNOWN: source checkout not captured'},
                      'installation': {'installed_implementation_commit': 'UNKNOWN: installation not captured',
                                       'installed_source_tip': 'UNKNOWN: installation not captured',
                                       'accepted_bindings_path': '',
                                       'accepted_bindings_sha256': 'UNKNOWN: accepted manifest not captured',
                                       'dirty_state': 'UNKNOWN: install dirty state not captured'},
                      'profile_bindings': {'compiler': 'UNKNOWN: profile not captured', 'runtime': 'UNKNOWN: profile not captured'},
                      'profile_paths': {'compiler': 'UNKNOWN', 'runtime': 'UNKNOWN'}}
    option_channels = {name: value for name, value in (os.environ if environ is None else environ).items()
                       if name in smoke.OPTION_NAMES}
    requested_flags = ['-O0']
    for name in smoke.OPTION_NAMES:
        requested_flags.extend(shlex.split(option_channels[name])) if name in option_channels else None
    selection = smoke._named_selection('ghc-testsuite:T7689:normal', DIRECTORY,
                                       [CASE], EXPECTED['tests/primops/should_run/all.T'],
                                       provenance['profile_bindings'], requested_flags)
    record = {
        'attempt_started_at_utc': provenance.get('captured_at_utc', 'UNKNOWN: request capture time unavailable'),
        'upstream_revision': smoke.REVISION,
        'selected_declaration': "test('T7689', normal, compile_and_run, [''])",
        'selected_case': CASE, 'way': 'normal', 'case_bindings': EXPECTED,
        'selected_directory': DIRECTORY, 'upstream_all_t_sha256': EXPECTED['tests/primops/should_run/all.T'],
        'files': installed_files,
        'implementation_provenance': provenance['harness'],
        'installation_provenance': provenance['installation'],
        'profile_bindings': provenance['profile_bindings'], 'profile_paths': provenance['profile_paths'],
        'common_option_channels': option_channels, 'requested_flags': requested_flags,
        'named_selection': selection,
        'adapter_bindings': {str(path): digest for path, digest in smoke.ADAPTER_PINS.items()},
        'argv': argv,
        'claim': 'one official normal-way upstream golden differential',
        'admission_marker_is_not_proof': True,
    }
    path.write_text(json.dumps(record, indent=2) + '\n')


def _retain_case(work, log, case=CASE):
    """Retain this case's own produced artifacts on both PASS and RED."""
    retained = {}
    for name in (f'{case}.comp.stderr', f'{case}.run.stdout', f'{case}.run.stderr', case):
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


def _compiled_source(work, *, case=None, pinned_source=None, expected_bytes=None):
    """Find the harness input without weakening generated-artifact checks.

    The upstream testsuite links the selected source through its discovery
    directory, so its per-test working copy can itself be a symlink. For that
    one source input, accept only the exact pinned source target or an owned
    regular copy with byte-identical contents. Produced JARs and report files
    continue through smoke._unique_output's stricter owned-file gate.
    """
    case = CASE if case is None else case
    if pinned_source is None and expected_bytes is None:
        # Preserve the existing T7689 test path and its original invariant.
        return smoke._unique_output(work, f'{case}.hs')
    if pinned_source is None or expected_bytes is None:
        raise smoke.SmokeFailure('harness', 'source target and expected bytes must be supplied together')
    source = Path(pinned_source).resolve(strict=True)
    tmp = (Path(work) / 'tmp').resolve(strict=True)
    matches = list((Path(work) / 'tmp').rglob(f'{case}.hs'))
    if len(matches) != 1:
        raise smoke.SmokeFailure('harness', f'expected one source input {case}.hs, got {len(matches)}')
    path = matches[0]
    if not path.absolute().is_relative_to(tmp) or not path.parent.resolve(strict=True).is_relative_to(tmp):
        raise smoke.SmokeFailure('harness', 'compiled source path escapes the owned testsuite work directory')
    resolved = path.resolve(strict=True)
    if path.is_symlink():
        if resolved != source:
            raise smoke.SmokeFailure('harness', 'compiled source symlink does not target the pinned upstream source')
    elif not resolved.is_relative_to(tmp):
        raise smoke.SmokeFailure('harness', 'compiled source regular file is not owned by the testsuite work directory')
    if not resolved.is_file() or resolved.read_bytes() != expected_bytes:
        raise smoke.SmokeFailure('harness', 'compiled source bytes differ from the pinned upstream source')
    return path


def _observe_result(work, returncode, expected_summary=EXPECTED_SUMMARY,
                    case=None, directory=None):
    case = CASE if case is None else case
    directory = DIRECTORY if directory is None else directory
    outputs = {suffix: _optional_output(work, f'{case}.{suffix}')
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
          or outputs['run.stdout'] != (UPSTREAM / 'tests' / directory / f'{case}.stdout').read_bytes()
          or outputs['run.stderr'] != b''):
        category = 'runtime-failure'
    elif (returncode == 0 and counters == expected_summary and suite.get('tests') == '1'
          and suite.get('failures') == '0' and suite.get('errors') == '0'
          and len(suite) == 1 and testcase is not None
          and testcase.get('name') == f'{case}(normal)'):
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
        _write_inputs(log / 'inputs.json', argv, target, profiles, os.environ)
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
            compiled_source = _compiled_source(work, case=CASE,
                pinned_source=source / 'T7689.hs', expected_bytes=original_source).read_bytes()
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

    def test_T7689_source_input_accepts_exact_pinned_link_only(self):
        pinned = UPSTREAM / 'tests' / DIRECTORY / 'T7689.hs'
        original = pinned.read_bytes()
        with tempfile.TemporaryDirectory() as raw:
            work = Path(raw).resolve()
            path = work / 'tmp' / 'test spaces' / 'T7689.run' / 'T7689.hs'
            path.parent.mkdir(parents=True)
            path.symlink_to(pinned)
            self.assertEqual(_compiled_source(work, case=CASE, pinned_source=pinned,
                expected_bytes=original).read_bytes(), original)
            path.unlink()
            other = work / 'other.hs'; other.write_bytes(original)
            path.symlink_to(other)
            with self.assertRaisesRegex(smoke.SmokeFailure, 'does not target the pinned upstream source'):
                _compiled_source(work, case=CASE, pinned_source=pinned, expected_bytes=original)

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


CODEGEN_CASE = 'cgrun005'
CODEGEN_DIRECTORY = 'codeGen/should_run'
CODEGEN_PINS = {
    'tests/codeGen/should_run/all.T': '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
    'tests/codeGen/should_run/cgrun005.hs': '19c9379d2a97451a1d04023a41365341444bfb9f362ab2361bdd310be271d401',
    'tests/codeGen/should_run/cgrun005.stdout': 'a3aa43b3030cfe76e261cecfcbf8b1b6935f658f603751586e78439435498fee',
}
CODEGEN_ALL_T = 'tests/codeGen/should_run/all.T'
CODEGEN_CASE_PINS = {
    'cgrun005': CODEGEN_PINS,
    'cgrun004': {
        CODEGEN_ALL_T: '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
        'tests/codeGen/should_run/cgrun004.hs': '1a0213529f9a84fe5e68c128599a97da971b63c1cf7953b6fd4a80797b514aa4',
        'tests/codeGen/should_run/cgrun004.stdout': '2e6d31a5983a91251bfae5aefa1c0a19d8ba3cf601d0e8a706b4cfa9661a6b8a',
    },
    'cgrun006': {
        CODEGEN_ALL_T: '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
        'tests/codeGen/should_run/cgrun006.hs': '8ebf6f7f55e1a67a8c5694ac73b5498c8d16ebc804b2000810850ed9fe5aea82',
        'tests/codeGen/should_run/cgrun006.stdout': '1a252402972f6057fa53cc172b52b9ffca698e18311facd0f3b06ecaaef79e17',
    },
    'cgrun009': {
        CODEGEN_ALL_T: '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
        'tests/codeGen/should_run/cgrun009.hs': 'd812655ef46c6bdd17bce56eed277f037a627d2abd2995e7dd3abee9ae2cffcf',
        'tests/codeGen/should_run/cgrun009.stdout': 'f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06',
    },
}
CODEGEN_DECLARATIONS = {
    case: f"test('{case}', normal, compile_and_run, [''])"
    for case in CODEGEN_CASE_PINS
}


def _codegen_argv(work, case=CODEGEN_CASE):
    for path in (work, PYTHON, smoke.CONFIG_PATH, smoke.WRAPPER_PATH):
        smoke._safe_shell_path(path)
    return [str(PYTHON), '-B', '-u', str(UPSTREAM / 'driver/runtests.py'),
            '--top', str(UPSTREAM), '--config-file', str(smoke.CONFIG_PATH),
            '--rootdir', 'codeGen', '--only', case,
            '--way', 'normal', '--threads', '1',
            '--target-wrapper', shlex.join([str(PYTHON), '-B', str(smoke.WRAPPER_PATH)]),
            '--config', 'timeout_prog=' + repr(str(work / 'timeout')),
            '-e', 'config.timeout=120', '-e', 'config.cleanup=False',
            '-e', 'config.verbose=3', '-e', 'config.supports_colors=False',
            '--summary-file', str(work / 'results/summary.txt'),
            '--junit', str(work / 'results/junit.xml')]


def _write_codegen_inputs(path, argv, case=CODEGEN_CASE, target=None, profiles=None, environ=None):
    pins = CODEGEN_CASE_PINS[case]
    if target is not None and profiles is not None:
        installed_files = {f'installed:{p.relative_to(target.prefix)}': smoke.common._file_binding(p)
                           for p in target.prefix.rglob('*') if p.is_file()}
        provenance = smoke._ledger_provenance(os.environ if environ is None else environ,
                                               target, profiles, installed_files)
    else:
        installed_files, provenance = {}, {
            'harness': {'harness_source_commit': 'UNKNOWN: source checkout not captured',
                        'harness_dirty_state': 'UNKNOWN: source checkout not captured',
                        'harness_source_fingerprint': 'UNKNOWN: source checkout not captured'},
            'installation': {'installed_implementation_commit': 'UNKNOWN: installation not captured',
                             'installed_source_tip': 'UNKNOWN: installation not captured',
                             'accepted_bindings_path': '', 'accepted_bindings_sha256': 'UNKNOWN: accepted manifest not captured',
                             'dirty_state': 'UNKNOWN: install dirty state not captured'},
            'profile_bindings': {'compiler': 'UNKNOWN: profile not captured', 'runtime': 'UNKNOWN: profile not captured'},
            'profile_paths': {'compiler': 'UNKNOWN', 'runtime': 'UNKNOWN'}}
    option_channels = {name: value for name, value in (os.environ if environ is None else environ).items()
                       if name in smoke.OPTION_NAMES}
    requested_flags = ['-O0']
    for name in smoke.OPTION_NAMES:
        if name in option_channels:
            requested_flags.extend(shlex.split(option_channels[name]))
    selection = smoke._named_selection(f'ghc-testsuite:{case}:normal', CODEGEN_DIRECTORY,
                                       [case], pins[CODEGEN_ALL_T], provenance['profile_bindings'], requested_flags)
    path.write_text(json.dumps({
        'attempt_started_at_utc': provenance.get('captured_at_utc', 'UNKNOWN: request capture time unavailable'),
        'upstream_revision': smoke.REVISION,
        'selected_declaration': CODEGEN_DECLARATIONS[case],
        'selected_case': case, 'directory': CODEGEN_DIRECTORY,
        'selected_directory': CODEGEN_DIRECTORY,
        'upstream_all_t_sha256': pins[CODEGEN_ALL_T],
        'files': installed_files,
        'implementation_provenance': provenance['harness'],
        'installation_provenance': provenance['installation'],
        'profile_bindings': provenance['profile_bindings'], 'profile_paths': provenance['profile_paths'],
        'common_option_channels': option_channels, 'requested_flags': requested_flags,
        'named_selection': selection,
        'way_selector': 'normal', 'all_T_extra_way': 'g1',
        'expected_normal_passes': 1, 'expected_g1_skips': 1,
        'case_bindings': pins,
        'adapter_bindings': {str(adapter_path): digest
                             for adapter_path, digest in smoke.ADAPTER_PINS.items()},
        'compiler_action': 'compile_and_run', 'test_options': [],
        'adapter_flags': ['-O0'],
        'argv': argv, 'claim': 'one official normal-way upstream golden differential',
        'admission_marker_is_not_proof': True,
    }, indent=2) + '\n')


class GhcTestsuiteNextCodegenCase(unittest.TestCase):
    def test_cgrun005_normal(self):
        self._run_official_case(CODEGEN_CASE)

    def test_cgrun004_normal(self):
        self._run_official_case('cgrun004')

    def test_cgrun006_normal(self):
        self._run_official_case('cgrun006')

    def test_cgrun009_normal(self):
        self._run_official_case('cgrun009')

    def _run_official_case(self, case):
        pins = CODEGEN_CASE_PINS[case]
        declaration = CODEGEN_DECLARATIONS[case]
        smoke._required(os.environ)
        self.assertEqual(Path(sys.executable).resolve(), PYTHON.resolve())
        smoke._check_pins(self)
        for relative, digest in pins.items():
            self.assertEqual(_sha((UPSTREAM / relative).read_bytes()), digest, relative)
        all_t = (UPSTREAM / CODEGEN_ALL_T).read_text()
        self.assertIn(declaration, all_t)
        self.assertIn("extra_ways(['g1'])", all_t)
        source_dir = UPSTREAM / 'tests' / CODEGEN_DIRECTORY
        self.assertEqual(sorted(p.name for p in source_dir.glob(case + '.*')),
                         [f'{case}.hs', f'{case}.stdout'])
        target = smoke.adapter.load_target(os.environ)
        profiles = tuple(smoke._profile(os.environ[name]) for name in smoke.PROFILE_NAMES)
        self.assertEqual(smoke.wrapper.resolve_java(os.environ).resolve(),
                         (target.java_home / 'bin/java').resolve())
        log = demo.case_log(self)
        work = demo.fresh_work(self, f'official-{case}-')
        for name in ('discovery', 'tmp', 'home', 'results'):
            (work / name).mkdir()
        (work / 'discovery/codeGen').symlink_to(
            source_dir, target_is_directory=True)
        timeout = work / 'timeout'
        timeout.write_bytes(smoke._timeout_bytes((UPSTREAM / 'timeout/timeout.py').read_bytes()))
        timeout.chmod(0o700)
        argv = _codegen_argv(work, case)
        env = smoke._harness_env(os.environ, work, target, profiles)
        original_source = (source_dir / f'{case}.hs').read_bytes()
        original_stdout = (source_dir / f'{case}.stdout').read_bytes()
        (log / f'original-{case}.hs').write_bytes(original_source)
        (log / f'original-{case}.stdout').write_bytes(original_stdout)
        _write_codegen_inputs(log / f'inputs-{case}.json', argv, case, target, profiles, os.environ)
        primary = None
        module = sys.modules[__name__]
        with mock.patch.object(module, 'CASE', case), \
             mock.patch.object(module, 'DIRECTORY', CODEGEN_DIRECTORY):
            try:
                result = demo.run_child(self, log, f'official-harness-{case}',
                                        smoke.common._limited(argv), work / 'discovery',
                                        smoke.HARNESS_WALL, env, tee_output=True)
                classification, outputs, counters, suite, reason = _observe_result(
                    work, result.returncode, expected_summary=smoke.SUMMARY,
                    case=case, directory=CODEGEN_DIRECTORY)
                (log / f'result-evidence-{case}.json').write_text(json.dumps({
                    'classification': classification, 'returncode': result.returncode,
                    'counters': counters, 'junit_reason': reason,
                    'junit_tests': suite.get('tests') if suite is not None else None,
                    'junit_failures': suite.get('failures') if suite is not None else None,
                    'junit_errors': suite.get('errors') if suite is not None else None,
                    'raw_output_sha256': {key: _sha(value) if value is not None else None
                                          for key, value in outputs.items()},
                }, indent=2) + '\n')
                if classification != 'pass':
                    raise smoke.SmokeFailure(classification,
                        f'official {case} result: {reason or classification}')
                self.assertEqual(result.returncode, 0)
                self.assertEqual(counters, smoke.SUMMARY)
                self.assertEqual(suite.get('tests'), '1')
                self.assertEqual(suite.get('failures'), '0')
                self.assertEqual(suite.get('errors'), '0')
                self.assertEqual(len(suite), 1)
                self.assertEqual(suite[0].get('name'), f'{case}(normal)')
                self.assertEqual(outputs['run.stdout'], original_stdout)
                self.assertEqual(outputs['run.stderr'], b'')
                self.assertIsNotNone(outputs['comp.stderr'])
                jar = smoke._unique_output(work, case)
                smoke.wrapper.check_target(str(jar))
                compiled_source = _compiled_source(work,
                    case=case, pinned_source=source_dir / f'{case}.hs', expected_bytes=original_source)
                self.assertEqual(compiled_source.read_bytes(), original_source)
                (log / f'outcome-{case}.json').write_text(json.dumps({
                    'result': 'PASS', 'official_normal_passes': 1,
                    'official_g1_skips': 1, 'stdout_sha256': _sha(outputs['run.stdout']),
                    'jar_sha256': _sha(jar.read_bytes()),
                    'claim': 'one normal-way differential only; no broader qualification',
                }, indent=2) + '\n')
            except BaseException as error:
                primary = error
                (log / f'failure-{case}.json').write_text(json.dumps({
                    'phase': getattr(error, 'phase', 'harness-or-assertion'),
                    'classification': locals().get('classification'),
                    'error': repr(error),
                    'original_harness_status': locals().get('result', None).returncode
                    if 'result' in locals() else None,
                    'claim': 'NOT ACCEPTANCE; original sources and harness logs retained',
                }, indent=2) + '\n')
                raise
            finally:
                try:
                    _retain_case(work, log, case)
                except BaseException as error:
                    if primary is None:
                        raise
                    primary.add_note(f'Additional {case} artifact retention failure: ' + repr(error))

    def test_pinned_cgrun005_action_and_denominator(self):
        smoke._check_pins(self)
        for relative, digest in CODEGEN_PINS.items():
            self.assertEqual(_sha((UPSTREAM / relative).read_bytes()), digest, relative)
        all_t = (UPSTREAM / CODEGEN_ALL_T).read_text()
        self.assertIn("test('cgrun005', normal, compile_and_run, [''])", all_t)
        self.assertIn("extra_ways(['g1'])", all_t)
        counters = dict(smoke.SUMMARY)
        self.assertEqual(counters['expected passes'], 1)
        self.assertEqual(counters['were skipped'], 1)

    def test_pinned_cgrun009_source_golden_license_and_action(self):
        pins = CODEGEN_CASE_PINS['cgrun009']
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun009'
        source = (UPSTREAM / 'tests/codeGen/should_run/cgrun009.hs').read_bytes()
        stdout = (UPSTREAM / 'tests/codeGen/should_run/cgrun009.stdout').read_bytes()
        license_bytes = (UPSTREAM.parent / 'LICENSE').read_bytes()
        self.assertEqual(_sha((UPSTREAM / CODEGEN_ALL_T).read_bytes()), pins[CODEGEN_ALL_T])
        self.assertEqual(_sha(source), pins['tests/codeGen/should_run/cgrun009.hs'])
        self.assertEqual(_sha(stdout), pins['tests/codeGen/should_run/cgrun009.stdout'])
        self.assertEqual((fixture / 'cgrun009.hs').read_bytes(), source)
        self.assertEqual((fixture / 'cgrun009.stdout').read_bytes(), stdout)
        self.assertEqual((fixture / 'LICENSE').read_bytes(), license_bytes)
        self.assertEqual(_sha(license_bytes),
                         'e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1')
        evidence = json.loads((fixture / 'evidence.json').read_text())
        self.assertEqual(evidence['upstream_revision'], smoke.REVISION)
        self.assertEqual(evidence['declaration'], CODEGEN_DECLARATIONS['cgrun009'])
        self.assertEqual(evidence['all_T_sha256'], pins[CODEGEN_ALL_T])
        self.assertEqual(evidence['source_sha256'], pins['tests/codeGen/should_run/cgrun009.hs'])
        self.assertEqual(evidence['stdout_sha256'], pins['tests/codeGen/should_run/cgrun009.stdout'])
        self.assertEqual(evidence['ghc_license_sha256'], _sha(license_bytes))
        self.assertEqual(evidence['compiler_action'], 'compile_and_run')
        self.assertEqual(evidence['test_options'], [])
        self.assertEqual(evidence['adapter_flags'], ['-O0'])
        self.assertEqual(evidence['official_attempt_at_fixture_preparation']['status'], 'NOT_RUN')
        self.assertIn("extra_ways(['g1'])", (UPSTREAM / CODEGEN_ALL_T).read_text())
        with tempfile.TemporaryDirectory() as raw:
            argv = _codegen_argv(Path(raw).resolve(), 'cgrun009')
            record = Path(raw) / 'inputs.json'
            _write_codegen_inputs(record, argv, 'cgrun009')
            bound = json.loads(record.read_text())
            self.assertEqual(bound['selected_declaration'], CODEGEN_DECLARATIONS['cgrun009'])
            self.assertEqual(bound['case_bindings'], pins)
            self.assertEqual(bound['compiler_action'], 'compile_and_run')
            self.assertEqual(bound['test_options'], [])
            self.assertEqual(bound['adapter_flags'], ['-O0'])
            self.assertEqual(bound['expected_normal_passes'], 1)
            self.assertEqual(bound['expected_g1_skips'], 1)
            self.assertEqual(argv[argv.index('--only') + 1], 'cgrun009')
            self.assertEqual(argv[argv.index('--way') + 1], 'normal')

    def test_pinned_cgrun006_source_golden_license_and_action(self):
        pins = CODEGEN_CASE_PINS['cgrun006']
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun006'
        source = (UPSTREAM / 'tests/codeGen/should_run/cgrun006.hs').read_bytes()
        stdout = (UPSTREAM / 'tests/codeGen/should_run/cgrun006.stdout').read_bytes()
        license_bytes = (UPSTREAM.parent / 'LICENSE').read_bytes()
        self.assertEqual(_sha((UPSTREAM / CODEGEN_ALL_T).read_bytes()), pins[CODEGEN_ALL_T])
        self.assertEqual(_sha(source), pins['tests/codeGen/should_run/cgrun006.hs'])
        self.assertEqual(_sha(stdout), pins['tests/codeGen/should_run/cgrun006.stdout'])
        self.assertEqual((fixture / 'cgrun006.hs').read_bytes(), source)
        self.assertEqual((fixture / 'cgrun006.stdout').read_bytes(), stdout)
        self.assertEqual((fixture / 'LICENSE').read_bytes(), license_bytes)
        self.assertEqual(_sha(license_bytes),
                         'e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1')
        captured_doc = (fixture / 'Main.jstg.json').read_bytes()
        capture = json.loads((fixture / 'capture.json').read_text())
        self.assertEqual(_sha(captured_doc),
                         '9a306449d0b09ad8232f7a7e99669379b9030a058da16f6dda18dcd3292631b8')
        self.assertEqual(capture['source_sha256'], pins['tests/codeGen/should_run/cgrun006.hs'])
        self.assertEqual(capture['jstg_sha256'], _sha(captured_doc))
        self.assertEqual(capture['frontend_returncode'], 0)
        self.assertIn('-O0', capture['flags'])
        evidence = json.loads((fixture / 'evidence.json').read_text())
        self.assertEqual(evidence['upstream_revision'], smoke.REVISION)
        self.assertEqual(evidence['declaration'], CODEGEN_DECLARATIONS['cgrun006'])
        self.assertEqual(evidence['all_T_sha256'], pins[CODEGEN_ALL_T])
        self.assertEqual(evidence['source_sha256'], pins['tests/codeGen/should_run/cgrun006.hs'])
        self.assertEqual(evidence['stdout_sha256'], pins['tests/codeGen/should_run/cgrun006.stdout'])
        self.assertEqual(evidence['ghc_license_sha256'], _sha(license_bytes))
        self.assertEqual(evidence['compiler_action'], 'compile_and_run')
        self.assertEqual(evidence['test_options'], [])
        self.assertEqual(evidence['adapter_flags'], ['-O0'])
        self.assertEqual(evidence['frontend_capture']['status'], 'CAPTURED_O0')
        self.assertEqual(evidence['frontend_capture']['document_sha256'], _sha(captured_doc))
        self.assertEqual(evidence['official_run']['status'], 'COMPILE_FAILURE')
        self.assertFalse(evidence['official_run']['runtime_started'])
        all_t = (UPSTREAM / CODEGEN_ALL_T).read_text()
        self.assertIn(CODEGEN_DECLARATIONS['cgrun006'], all_t)
        self.assertIn("extra_ways(['g1'])", all_t)
        with tempfile.TemporaryDirectory() as raw:
            argv = _codegen_argv(Path(raw).resolve(), 'cgrun006')
            record = Path(raw) / 'inputs.json'
            _write_codegen_inputs(record, argv, 'cgrun006')
            bound = json.loads(record.read_text())
            self.assertEqual(bound['selected_declaration'], CODEGEN_DECLARATIONS['cgrun006'])
            self.assertEqual(bound['case_bindings'], pins)
            self.assertEqual(bound['compiler_action'], 'compile_and_run')
            self.assertEqual(bound['test_options'], [])
            self.assertEqual(bound['adapter_flags'], ['-O0'])
            self.assertEqual(bound['expected_normal_passes'], 1)
            self.assertEqual(bound['expected_g1_skips'], 1)
            self.assertEqual(argv[argv.index('--only') + 1], 'cgrun006')
            self.assertEqual(argv[argv.index('--way') + 1], 'normal')

    def test_pinned_cgrun004_source_golden_and_action(self):
        pins = CODEGEN_CASE_PINS['cgrun004']
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun004'
        source = (UPSTREAM / 'tests/codeGen/should_run/cgrun004.hs').read_bytes()
        stdout = (UPSTREAM / 'tests/codeGen/should_run/cgrun004.stdout').read_bytes()
        license_bytes = (UPSTREAM.parent / 'LICENSE').read_bytes()
        self.assertEqual(_sha((UPSTREAM / CODEGEN_ALL_T).read_bytes()), pins[CODEGEN_ALL_T])
        self.assertEqual(_sha(source), pins['tests/codeGen/should_run/cgrun004.hs'])
        self.assertEqual(_sha(stdout), pins['tests/codeGen/should_run/cgrun004.stdout'])
        self.assertEqual((fixture / 'cgrun004.hs').read_bytes(), source)
        self.assertEqual((fixture / 'cgrun004.stdout').read_bytes(), stdout)
        self.assertEqual((fixture / 'LICENSE').read_bytes(), license_bytes)
        self.assertEqual(_sha(license_bytes),
                         'e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1')
        all_t = (UPSTREAM / CODEGEN_ALL_T).read_text()
        self.assertIn(CODEGEN_DECLARATIONS['cgrun004'], all_t)
        self.assertIn("extra_ways(['g1'])", all_t)
        with tempfile.TemporaryDirectory() as raw:
            argv = _codegen_argv(Path(raw).resolve(), 'cgrun004')
            record = Path(raw) / 'inputs.json'
            _write_codegen_inputs(record, argv, 'cgrun004')
            bound = json.loads(record.read_text())
            self.assertEqual(bound['selected_declaration'], CODEGEN_DECLARATIONS['cgrun004'])
            self.assertEqual(bound['case_bindings'], pins)
            self.assertEqual(bound['expected_normal_passes'], 1)
            self.assertEqual(bound['expected_g1_skips'], 1)
            self.assertEqual(argv[argv.index('--only') + 1], 'cgrun004')
            self.assertEqual(argv[argv.index('--way') + 1], 'normal')

    def test_compiled_source_accepts_only_pinned_upstream_link_or_owned_copy(self):
        source_dir = UPSTREAM / 'tests' / CODEGEN_DIRECTORY
        pinned = source_dir / f'{CODEGEN_CASE}.hs'
        original = pinned.read_bytes()
        self.assertEqual(_sha(original), CODEGEN_PINS['tests/codeGen/should_run/cgrun005.hs'])
        module = sys.modules[__name__]
        with tempfile.TemporaryDirectory() as raw, mock.patch.object(module, 'CASE', CODEGEN_CASE):
            work = Path(raw).resolve()
            tmp = work / 'tmp'
            linked = tmp / 'test spaces' / f'{CODEGEN_CASE}.run' / f'{CODEGEN_CASE}.hs'
            linked.parent.mkdir(parents=True)
            linked.symlink_to(pinned)
            self.assertEqual(_compiled_source(work, pinned_source=pinned,
                                              expected_bytes=original).resolve(), pinned.resolve())

            linked.unlink()
            wrong_target = tmp / 'wrong-source.hs'
            wrong_target.write_bytes(original + b'\nchanged')
            linked.symlink_to(wrong_target)
            with self.assertRaisesRegex(smoke.SmokeFailure, 'does not target the pinned upstream source'):
                _compiled_source(work, pinned_source=pinned, expected_bytes=original)

            linked.unlink()
            linked.write_bytes(original)
            self.assertEqual(_compiled_source(work, pinned_source=pinned,
                                              expected_bytes=original).read_bytes(), original)
            linked.write_bytes(original + b'\nchanged')
            with self.assertRaisesRegex(smoke.SmokeFailure, 'differ from the pinned upstream source'):
                _compiled_source(work, pinned_source=pinned, expected_bytes=original)

    def test_cgrun005_record_and_original_argv(self):
        with tempfile.TemporaryDirectory() as raw:
            work = Path(raw).resolve()
            destination = work / 'inputs.json'
            argv = _codegen_argv(work)
            _write_codegen_inputs(destination, argv)
            record = json.loads(destination.read_text())
            self.assertEqual(record['case_bindings'], CODEGEN_PINS)
            self.assertEqual(record['expected_normal_passes'], 1)
            self.assertEqual(record['expected_g1_skips'], 1)
            self.assertEqual(record['argv'], argv)
            self.assertEqual(argv[argv.index('--rootdir') + 1], 'codeGen')
            self.assertEqual(argv[argv.index('--only') + 1], 'cgrun005')
            self.assertEqual(argv[argv.index('--way') + 1], 'normal')
            self.assertNotIn('-O2', argv)

    def test_observer_pass_counts_follow_each_original_way_selection(self):
        cases = (
            ('T7689', 'primops/should_run', EXPECTED_SUMMARY),
            ('cgrun005', 'codeGen/should_run', smoke.SUMMARY),
            ('cgrun006', 'codeGen/should_run', smoke.SUMMARY),
        )
        module = sys.modules[__name__]
        for case, directory, expected_summary in cases:
            with self.subTest(case=case), tempfile.TemporaryDirectory() as raw:
                work = Path(raw).resolve()
                (work / 'tmp').mkdir()
                (work / 'results').mkdir()
                expected_stdout = (UPSTREAM / 'tests' / directory / f'{case}.stdout').read_bytes()
                (work / 'tmp' / f'{case}.comp.stderr').write_bytes(b'')
                (work / 'tmp' / f'{case}.run.stdout').write_bytes(expected_stdout)
                (work / 'tmp' / f'{case}.run.stderr').write_bytes(b'')
                (work / 'results/summary.txt').write_text('\n'.join(
                    f'{value} {label}' for label, value in expected_summary.items()) + '\n')
                (work / 'results/junit.xml').write_text(
                    f'<testsuites><testsuite tests="1" failures="0" errors="0">'
                    f'<testcase name="{case}(normal)" classname="normal" />'
                    f'</testsuite></testsuites>')
                with mock.patch.object(module, 'CASE', case), \
                     mock.patch.object(module, 'DIRECTORY', directory):
                    category, _, counters, _, _ = _observe_result(
                        work, 0, expected_summary=expected_summary)
                self.assertEqual(category, 'pass')
                self.assertEqual(counters, expected_summary)


CGRUN008_SOURCE_SHA256 = 'f6aa07adc44bb83acfdec15e831d42b9297890cf288ba486a706083512b67db9'
CGRUN008_STDOUT_SHA256 = 'a1fb50e6c86fae1679ef3351296fd6713411a08cf8dd1790a4fd05fae8688164'
CGRUN008_JSTG_SHA256 = 'ad081073ac69c050513cf29581bddd80565f6c7a97f8e1bc5d4f658f77ca256e'
CGRUN008_ENVELOPE_SHA256 = '2a4851900c2ea5a09bf7489c7b4b520cc2821efced7bc918e9f6d56ec8e5abce'
CGRUN008_ENVELOPE_BYTES = 195913


class Cgrun008FinishedEnvelopeRegression(unittest.TestCase):
    """Source-bound real008 finished-envelope regression (cgrun008 only).

    Uses the byte-exact preserved native emission through the production
    collector and Loader path only. No Haskell semantics are executed,
    no JAR is launched, and no official-run status is changed here.
    """

    def _envelope(self):
        raw = (ROOT / 'tests/e2e/fixtures/upstream-cgrun008'
               / 'finished-envelope-cgrun008.json').read_bytes()
        self.assertEqual(len(raw), CGRUN008_ENVELOPE_BYTES)
        self.assertEqual(_sha(raw), CGRUN008_ENVELOPE_SHA256)
        envelope = json.loads(raw.decode('utf-8'))
        return envelope.get('envelope', envelope)

    def test_real008_envelope_bound_to_pinned_source_golden_and_jstg(self):
        envelope = self._envelope()
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun008'
        source = (fixture / 'cgrun008.hs').read_bytes()
        stdout = (fixture / 'cgrun008.stdout').read_bytes()
        jstg = (fixture / 'Main.jstg.json').read_bytes()
        self.assertEqual(_sha(source), CGRUN008_SOURCE_SHA256)
        self.assertEqual(_sha(stdout), CGRUN008_STDOUT_SHA256)
        self.assertEqual(stdout, b'12\n')
        self.assertEqual(_sha(jstg), CGRUN008_JSTG_SHA256)
        self.assertEqual(envelope.get('source_sha256'), _sha(source))
        self.assertEqual(envelope.get('doc_sha256'), _sha(jstg))

    def test_real008_envelope_carries_local_functions(self):
        envelope = self._envelope()
        locals_ = envelope.get('local_function_infos', [])
        self.assertTrue(locals_, 'real008 regression must exercise local functions')
        self.assertEqual([(row.get('id', {}).get('name'), row.get('id', {}).get('ord'))
                          for row in locals_],
                         [('ds', 0), ('ds5', 0)])
        self.assertEqual(len(envelope.get('methods', [])), 11)
        self.assertEqual(len(envelope.get('lexical_infos', [])), 6)
        self.assertEqual(envelope.get('entry_label'), 10)

    # --- actual008 member-dispatch acceptance (return points b4-b7) ---
    _DISPATCH = (
        ('b4', 'ds', 2, 4),
        ('b5', 'ds5', 3, 5),
        ('b6', 'ds5', 3, 6),
        ('b7', 'ds5', 3, 7),
    )

    def _dispatch_maps(self, envelope):
        methods = {method.get('name'): method for method in envelope.get('methods', [])}
        lexical = {row.get('label'): row for row in envelope.get('lexical_infos', [])
                   if row.get('role') == 'resume' and 'function_id' in row}
        locals_ = {row.get('label'): row for row in envelope.get('local_function_infos', [])}
        manifest_tags = {row.get('tag') for row in
                         envelope.get('manifest', {}).get('constructors', [])}
        return methods, lexical, locals_, manifest_tags

    def test_real008_member_dispatch_links_function_id_to_same_owner_local(self):
        envelope = self._envelope()
        methods, lexical, locals_, _ = self._dispatch_maps(envelope)
        seen_labels = []
        seen_entries = []
        for name, func, entry, label in self._DISPATCH:
            self.assertIn(name, methods)
            row = lexical.get(label)
            self.assertIsNotNone(row, f'missing resume lexical row for {name}')
            fid = row.get('function_id', {})
            self.assertEqual((fid.get('name'), fid.get('ord')), (func, 0))
            self.assertEqual(row.get('entry_label'), entry)
            local = locals_.get(entry)
            self.assertIsNotNone(local, f'missing local row at entry {entry} for {name}')
            self.assertEqual(local.get('id'), fid)
            self.assertEqual(local.get('owner'), row.get('owner'))
            seen_labels.append(label)
            seen_entries.append(entry)
        self.assertEqual(len(set(seen_labels)), 4)
        self.assertEqual(seen_labels, sorted(seen_labels))
        self.assertEqual(seen_entries, sorted(seen_entries))
        for entry, label in zip(seen_entries, seen_labels):
            self.assertLess(entry, label)

    def test_real008_member_dispatch_has_bounded_branch_return_profile(self):
        envelope = self._envelope()
        methods, _, _, _ = self._dispatch_maps(envelope)
        for name, _, _, _ in self._DISPATCH:
            code = methods[name].get('code', [])
            ops = [op.get('op') for op in code]
            self.assertEqual(len([op for op in ops if op == 'label']), 4)
            self.assertEqual(ops.count('ifne'), 1)
            self.assertEqual(ops.count('ifeq'), 1)
            self.assertEqual(ops.count('goto'), 1)
            self.assertEqual(ops.count('ireturn'), 3)
            self.assertEqual(code[-1].get('op'), 'ireturn')
            labels = [op.get('name') for op in code if op.get('op') == 'label']
            self.assertEqual(labels, [name, 'lexical_reserved', 'alt0', 'alt1'])
            positions = [index for index, op in enumerate(code) if op.get('op') == 'label']
            self.assertEqual(positions, sorted(positions))
            self.assertEqual(len(set(positions)), 4)
            ifnes = [op for op in code if op.get('op') == 'ifne']
            ifeqs = [op for op in code if op.get('op') == 'ifeq']
            gotos = [op for op in code if op.get('op') == 'goto']
            self.assertEqual(ifnes[0].get('target'), 'lexical_reserved')
            self.assertEqual(ifeqs[0].get('target'), 'alt0')
            self.assertEqual(gotos[0].get('target'), 'alt1')

    def test_real008_member_dispatch_carries_fifteen_op_tag_window(self):
        envelope = self._envelope()
        methods, _, _, manifest_tags = self._dispatch_maps(envelope)
        self.assertEqual(manifest_tags, {1, 2})
        for name, _, _, _ in self._DISPATCH:
            code = methods[name].get('code', [])
            stores = [index for index, op in enumerate(code) if op.get('op') == 'istore']
            self.assertEqual(len(stores), 1)
            start = stores[0] - 7
            self.assertGreaterEqual(start, 1)
            self.assertNotEqual(code[start - 1].get('op'), 'label')
            window = code[start:start + 15]
            self.assertEqual(len(window), 15)
            self.assertEqual(window[0].get('op'), 'aload')
            self.assertEqual(window[0].get('slot'), 1)
            self.assertEqual(window[1].get('op'), 'getfield')
            self.assertEqual(window[1].get('name'), 'r')
            self.assertEqual(window[1].get('owner'), 'ghcjvm.rts.Fiber')
            self.assertEqual((window[2].get('op'), window[2].get('value')), ('ldc_int', 0))
            self.assertEqual(window[3].get('op'), 'aaload')
            self.assertEqual(window[4].get('op'), 'checkcast')
            self.assertEqual(window[4].get('class'), 'ghcjvm.rts.Con')
            self.assertEqual((window[5].get('op'), window[5].get('name')), ('getfield', 'info'))
            self.assertEqual((window[6].get('op'), window[6].get('name')), ('getfield', 'tag'))
            slot = window[7].get('slot')
            self.assertEqual(window[7].get('op'), 'istore')
            self.assertEqual((window[8].get('op'), window[8].get('slot')), ('iload', slot))
            self.assertEqual(window[9].get('op'), 'i2l')
            self.assertEqual(window[10].get('op'), 'ldc_long')
            self.assertIn(window[10].get('value'), manifest_tags)
            self.assertEqual(window[11].get('op'), 'lcmp')
            self.assertEqual((window[12].get('op'), window[12].get('target')), ('ifeq', 'alt0'))
            self.assertEqual((window[13].get('op'), window[13].get('target')), ('goto', 'alt1'))
            self.assertEqual((window[14].get('op'), window[14].get('name')), ('label', 'alt0'))
            leaf = start + 14
            branch = next(index for index, op in enumerate(code)
                          if op.get('op') == 'label' and op.get('name') == 'alt1')
            self.assertGreater(branch, leaf)
            for arm in (code[leaf:branch], code[branch:]):
                arm_ops = [op.get('op') for op in arm]
                self.assertEqual(arm_ops.count('label'), 1)
                self.assertEqual(arm_ops.count('ifne'), 0)
                self.assertEqual(arm_ops.count('ifeq'), 0)
                self.assertEqual(arm_ops.count('goto'), 0)
                self.assertEqual(arm_ops.count('ireturn'), 1)
                self.assertEqual(arm[-1].get('op'), 'ireturn')


def _check_capture_map(source_captures, capture_map, physical_ids):
    """Mirror of the finished-check capture-map refusal.

    Each map row must name its own source capture in source order and may
    only reference materialized physical slots. Anything else is refused.
    """
    if len(source_captures) != len(capture_map):
        raise ValueError('local Function source captures and capture map have different lengths')
    physical = set(physical_ids)
    for index, row in enumerate(capture_map):
        source, slots = row
        if source != source_captures[index]:
            raise ValueError('local Function capture map is not source-ordered')
        if not set(slots) <= physical:
            raise ValueError('local Function capture map refers to absent physical slots')
    return True


def _check_bank_geometry(formal_arity, physical_reps):
    """Mirror of the native per-bank physical-layout contract.

    Each bank holds at most 64 slots: incomingW counts int captures and
    incomingR counts the lifted formals plus lifted env captures. No total
    cap applies across banks, so 64 int plus 63 lifted env slots with one
    lifted formal (127 physical) is accepted while 65 in one bank is refused.
    The formal-arity floor is owned by the native/Java consumers (nullary
    thunk locals such as ds_main_sat/2 carry 0 formals), so only the 0..64
    range and the per-bank sums are pinned here.
    """
    if not 0 <= formal_arity <= 64:
        raise ValueError('local Function formal arity is outside 0..64')
    if any(rep not in ('int', 'lifted') for rep in physical_reps):
        raise ValueError('local function physical capture representation is unsupported')
    incoming_w = sum(1 for rep in physical_reps if rep == 'int')
    incoming_r = formal_arity + sum(1 for rep in physical_reps if rep == 'lifted')
    if incoming_w > 64 or incoming_r > 64:
        raise ValueError('local Function Info bank geometry exceeds 64 slots')
    return incoming_w, incoming_r


class LocalFunctionRefusalSourceControls(unittest.TestCase):
    def test_capture_map_accepts_source_ordered_fixture_captures(self):
        # Positive rows derived from the pinned cgrun008/009 free sets; the
        # source capture at each row owns that row's map entry.
        cases = [
            ([('ds', 0)], [(('ds', 0), [('ds', 0)])], [('ds', 0)]),
            ([('ds3', 0), ('ds5', 0), ('ds4', 0), ('ds', 0)],
             [((name, 0), [(name, 0)]) for name in ('ds3', 'ds5', 'ds4', 'ds')],
             [('ds3', 0), ('ds5', 0), ('ds4', 0), ('ds', 0)]),
            ([('ds9', 0), ('ds5', 0)],
             [(('ds9', 0), [('ds9', 0)]), (('ds5', 0), [('ds5', 0)])],
             [('ds9', 0), ('ds5', 0)]),
            ([], [], []),
        ]
        for source_captures, capture_map, physical in cases:
            with self.subTest(source_captures=source_captures):
                self.assertTrue(_check_capture_map(source_captures, capture_map, physical))

    def test_capture_map_refuses_recorded_source_mismatch(self):
        # The recorded carrier regression: the mapped row sets
        # source_captures[ds5] but the capture map row names source ds0.
        with self.assertRaisesRegex(ValueError, 'not source-ordered'):
            _check_capture_map([('ds5', 0)], [(('ds', 0), [('ds5', 0)])], [('ds5', 0)])
        with self.assertRaisesRegex(ValueError, 'absent physical slots'):
            _check_capture_map([('ds5', 0)], [(('ds5', 0), [('ds0', 0)])], [('ds5', 0)])
        with self.assertRaisesRegex(ValueError, 'different lengths'):
            _check_capture_map([('ds5', 0), ('ds', 0)], [(('ds5', 0), [('ds5', 0)])],
                               [('ds5', 0), ('ds', 0)])

    def test_bank_geometry_accepts_127_mixed_slots(self):
        physical = ['int'] * 64 + ['lifted'] * 63
        self.assertEqual(_check_bank_geometry(1, physical), (64, 64))
        self.assertEqual(len(physical), 127)

    def test_bank_geometry_refuses_65_same_bank_slots(self):
        with self.assertRaisesRegex(ValueError, 'exceeds 64 slots'):
            _check_bank_geometry(1, ['int'] * 65)
        with self.assertRaisesRegex(ValueError, 'exceeds 64 slots'):
            _check_bank_geometry(1, ['lifted'] * 65)
        with self.assertRaisesRegex(ValueError, 'outside 0..64'):
            _check_bank_geometry(65, [])

    def test_fixture_locals_fit_per_bank_geometry(self):
        # (formal_arity, env capture count) for every pinned local function:
        # the closed entry thunks (0, 0), ds/0, ds5/0, nullary ds_main_sat/2,
        # and the closed main_sat/19 predicate. All are lifted-only and far
        # below either bank limit.
        for arity, env in ((0, 0), (1, 1), (1, 4), (0, 2), (1, 0)):
            incoming_w, incoming_r = _check_bank_geometry(arity, ['lifted'] * env)
            self.assertEqual((incoming_w, incoming_r), (0, arity + env))


if __name__ == '__main__':
    unittest.main()
