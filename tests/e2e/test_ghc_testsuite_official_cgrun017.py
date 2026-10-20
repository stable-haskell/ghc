#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pinned official cgrun017 normal-way class-default-method case.

This case uses the unchanged upstream runtests.py, compiler adapter and
target wrapper to compile fresh source and run its produced JAR. The exact
upstream .stdout bytes are retained; no native-oracle, broad testsuite, or
compatibility claim follows from this single case. Execution requires the
existing admitted complete-tree controller and caller-bound installed tools.
"""
from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import shutil
import sys
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
UPSTREAM = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite')
REVISION = '2c2ebfa8a18a017f023d3681efc98e6731281abd'
SELECTED = 'cgrun017'
EXPECTED_STDOUT = b'TrueTrueFalse'
HARNESS_WALL = 390


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise RuntimeError(f'cannot load maintained helper: {path}')
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


case_helpers = _load(
    'ghc_testsuite_official_cgrun004_base',
    Path(__file__).with_name('test_ghc_testsuite_official_cgrun004.py'))
smoke = case_helpers.base
common = case_helpers.common
demo = case_helpers.demo
adapter = case_helpers.adapter
wrapper = case_helpers.wrapper
ROUTE_PATH = ROOT / 'scripts/testsuite_exec_route.py'
_ROUTE_SPEC = importlib.util.spec_from_file_location('cgrun017_native_route', ROUTE_PATH)
if _ROUTE_SPEC is None or _ROUTE_SPEC.loader is None:
    raise RuntimeError(f'cannot load paired native-case binding: {ROUTE_PATH}')
native_route = importlib.util.module_from_spec(_ROUTE_SPEC)
sys.modules[_ROUTE_SPEC.name] = native_route
_ROUTE_SPEC.loader.exec_module(native_route)
PINNED_PYTHON = smoke.PINNED_PYTHON
PROFILE_NAMES = smoke.PROFILE_NAMES
OPTION_NAMES = smoke.OPTION_NAMES
ADAPTER_PATH = smoke.ADAPTER_PATH
CONFIG_PATH = smoke.CONFIG_PATH
WRAPPER_PATH = smoke.WRAPPER_PATH
ADAPTER_PINS = smoke.ADAPTER_PINS
PINS = {
    'driver/runtests.py': '213f99b423da6be1bee168e134ffdddd4e2185aef738d0b7240607ba8c670013',
    'driver/testlib.py': 'ba83a689126863f477556fb9570852518af756204d71410ff875884960bcf5b6',
    'driver/testglobals.py': 'a229c78f29f9d76c17bf18093cb4412e08eefce71490461a1c87fb960c5b6f55',
    'driver/junit.py': 'e0c9d5ae84a864bd4bfb2c28b06a1f32f2e5e6c96bad8e44d270c95d27af4b07',
    'config/ghc': 'ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08',
    'timeout/timeout.py': '937339b90141a3d0450ae4b86d49446c316f3a6d667693dee7d32431e5279d17',
    'tests/codeGen/should_run/all.T': '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
    'tests/codeGen/should_run/cgrun017.hs': '2ea078096af6fca4e7d1ce8dc57515a7db7039340aa98feee9a914bb6324e76d',
    'tests/codeGen/should_run/cgrun017.stdout': '432b0bae7f04d8a1b9315a510dd5ab9852d62ef8f0d0bdf9d4941db01aa0db0c',
}


def _check_pins(test: unittest.TestCase) -> None:
    for relative, expected in PINS.items():
        path = UPSTREAM / relative
        test.assertEqual(common._sha(path.read_bytes()), expected, relative)
    for path, expected in ADAPTER_PINS.items():
        test.assertEqual(common._sha(path.read_bytes()), expected, str(path))
    directory = UPSTREAM / 'tests/codeGen/should_run'
    test.assertEqual(sorted(path.name for path in directory.glob(SELECTED + '.*')),
                     ['cgrun017.hs', 'cgrun017.stdout'])
    test.assertEqual((directory / 'cgrun017.stdout').read_bytes(), EXPECTED_STDOUT)
    declaration = "test('cgrun017', normal, compile_and_run, [''])"
    test.assertIn(declaration, (directory / 'all.T').read_text(encoding='utf-8'))


def _unique_output(work: Path, filename: str) -> Path:
    matches = list((work / 'tmp').rglob(filename))
    if len(matches) != 1:
        raise case_helpers.SmokeFailure(
            'compile-or-invocation', f'expected one {filename}, got {len(matches)}')
    path = matches[0]
    if (path.is_symlink() or not path.is_file()
            or not path.resolve(strict=True).is_relative_to(work / 'tmp')):
        raise case_helpers.SmokeFailure('harness', 'unsafe produced artifact: ' + filename)
    return path


class GhcTestsuiteOfficialCgrun017(unittest.TestCase):
    def test_cgrun017_normal(self) -> None:
        smoke._required(os.environ)  # No output setup or child before admission inputs.
        _check_pins(self)
        self.assertEqual(Path(sys.executable).resolve(), PINNED_PYTHON.resolve())
        target = adapter.load_target(os.environ)
        profiles = tuple(smoke._profile(os.environ[name]) for name in PROFILE_NAMES)
        self.assertEqual(wrapper.resolve_java(os.environ).resolve(),
                         (target.java_home / 'bin/java').resolve())
        self.assertEqual(Path(wrapper.runtime_profile(os.environ)).resolve(), profiles[1])

        log = demo.case_log(self)
        work = demo.fresh_work(self, 'official-cgrun017-')
        smoke._safe_shell_path(work)
        for name in ('discovery', 'tmp', 'home', 'results'):
            (work / name).mkdir()
        (work / 'discovery/codeGen').symlink_to(
            UPSTREAM / 'tests/codeGen/should_run', target_is_directory=True)
        timeout = work / 'timeout'
        timeout.write_bytes(smoke._timeout_bytes((UPSTREAM / 'timeout/timeout.py').read_bytes()))
        timeout.chmod(0o700)
        argv = case_helpers._argv(work, selected=SELECTED)
        env = smoke._harness_env(os.environ, work, target, profiles)

        files = {
            'test': Path(__file__), 'python': PINNED_PYTHON, 'timeout_copy': timeout,
            'compiler_profile': profiles[0], 'runtime_profile': profiles[1],
            'adapter': ADAPTER_PATH, 'config': CONFIG_PATH, 'wrapper': WRAPPER_PATH,
            'official_case_helper': Path(case_helpers.__file__),
            'paired_native_route': ROUTE_PATH,
            'smoke_driver': Path(smoke.__file__), 'generic_helper': Path(common.__file__),
            'demo_helper': Path(demo.__file__), 'procgroup_helper': ROOT / 'scripts/procgroup.py',
            'env_helper': ROOT / 'scripts/agent_env.py',
            'java': target.java_home / 'bin/java', 'jdk_release': target.java_home / 'release',
            'upstream_license': UPSTREAM.parent / 'LICENSE',
        }
        files.update({'upstream:' + name: UPSTREAM / name for name in PINS})
        files.update({'driver:' + path.name: path for path in (UPSTREAM / 'driver').glob('*.py')})
        files.update({'installed:' + str(path.relative_to(target.prefix)): path
                      for path in target.prefix.rglob('*') if path.is_file()})
        bindings = {name: common._file_binding(path) for name, path in files.items()}
        (log / 'inputs.json').write_text(json.dumps({
            'files': bindings, 'argv': argv, 'cwd': str(work / 'discovery'),
            'upstream_revision': REVISION, 'selected_declarations': [SELECTED],
            'planning_pool_declarations': case_helpers.PLANNING_POOL,
            'planning_pool_is_not_an_execution_count': True,
            'normal_expected_passes': 1, 'g1_skips': 1, 'cpu_seconds': 60,
            'outer_harness_wall_seconds': HARNESS_WALL, 'upstream_timeout_seconds': 120,
            'common_option_channels': {name: env[name] for name in OPTION_NAMES if name in env},
            'terminal_cleanup_required': True,
        }, indent=2) + '\n')
        for suffix in ('hs', 'stdout'):
            shutil.copy2(UPSTREAM / f'tests/codeGen/should_run/{SELECTED}.{suffix}',
                         log / f'original.{suffix}')
        shutil.copy2(UPSTREAM.parent / 'LICENSE', log / 'upstream.LICENSE')

        primary = None
        try:
            process = demo.run_child(
                self, log, 'official-harness', common._limited(argv),
                work / 'discovery', HARNESS_WALL, env, tee_output=True)
            outputs = {}
            for name in (f'{SELECTED}.comp.stderr', f'{SELECTED}.run.stdout',
                         f'{SELECTED}.run.stderr'):
                try:
                    outputs[name] = _unique_output(work, name).read_bytes()
                except case_helpers.SmokeFailure:
                    outputs[name] = None
            outcome = case_helpers._check_result(
                process.returncode, smoke._read_report(work, 'summary.txt'),
                smoke._read_report(work, 'junit.xml'),
                outputs[f'{SELECTED}.comp.stderr'], outputs[f'{SELECTED}.run.stdout'],
                outputs[f'{SELECTED}.run.stderr'], selected=SELECTED,
                expected_stdout=EXPECTED_STDOUT)
            jar = _unique_output(work, SELECTED)
            wrapper.check_target(str(jar))
            sources = list((work / 'tmp').rglob(f'{SELECTED}.hs'))
            self.assertEqual(len(sources), 1)
            self.assertEqual(sources[0].read_bytes(),
                             (UPSTREAM / f'tests/codeGen/should_run/{SELECTED}.hs').read_bytes())
            assets = [path for path in (work / 'tmp').rglob('*')
                      if path.name.startswith(demo.NATIVE_DIR_STEM)]
            self.assertEqual(assets, [], 'owned extracted native assets remain after harness')
            common._assert_file_bindings(self, bindings)
            outcome.update(
                jar_sha256=common._sha(jar.read_bytes()),
                claim='ONE official cgrun017 normal-way golden differential; '
                      'no fresh native-oracle or broad compatibility claim',
                fresh_native_ghc_oracle=False, native_plan_selection_claim=False)
            (log / 'outcome.json').write_text(json.dumps(outcome, indent=2) + '\n')
        except BaseException as error:
            primary = error
            (log / 'failure.json').write_text(json.dumps({
                'phase': getattr(error, 'phase', 'harness-or-assertion'),
                'error': repr(error), 'claim': 'NOT ACCEPTANCE; raw outputs/status retained',
            }, indent=2) + '\n')
            raise
        finally:
            case_helpers._retain_preserving_failure(work, log, primary, selected=SELECTED)


class OfficialCgrun017Controls(unittest.TestCase):
    """Pure pins/adapter/result controls; no harness or target child."""
    summary = '\n'.join(f'{value:8} {name}' for name, value in case_helpers.SUMMARY.items()).encode() + b'\n'
    junit = (b'<testsuites><testsuite tests="1" failures="0" errors="0">'
             b'<testcase name="cgrun017(normal)" classname="normal" />'
             b'</testsuite></testsuites>')

    def result(self, **changes):
        values = dict(
            returncode=0, summary=self.summary, junit=self.junit,
            compile_output=b'Compiling cgrun017.hs\nLinking cgrun017\n',
            stdout=EXPECTED_STDOUT, stderr=b'', selected=SELECTED,
            expected_stdout=EXPECTED_STDOUT)
        values.update(changes)
        return case_helpers._check_result(**values)

    def test_exact_pinned_case_and_adapter_route(self) -> None:
        _check_pins(self)
        paired = [case for case in native_route.NORMAL4_CASES if case.name == SELECTED]
        self.assertEqual(len(paired), 1)
        self.assertEqual((paired[0].subdir, paired[0].hs_sha256,
                          paired[0].stdout_sha256, paired[0].expected),
                         ('codeGen/should_run', PINS['tests/codeGen/should_run/cgrun017.hs'],
                          PINS['tests/codeGen/should_run/cgrun017.stdout'], EXPECTED_STDOUT))
        argv = case_helpers._argv(Path('/owned/cgrun017 spaces'), selected=SELECTED)
        for flag, value in (('--rootdir', 'codeGen'), ('--only', SELECTED),
                            ('--way', 'normal'), ('--threads', '1')):
            self.assertEqual(argv[argv.index(flag) + 1], value)
            self.assertEqual(argv.count(flag), 1)
        self.assertIn('config.timeout=120', argv)
        self.assertIn('config.cleanup=False', argv)
        self.assertNotIn('--accept', argv)
        self.assertEqual(adapter.PINNED_REV, REVISION)

    def test_exact_unmodified_output_status_and_denominator(self) -> None:
        result = self.result()
        self.assertEqual((result['selected_declarations'], result['candidate_ways'],
                          result['normal_expected_passes'], result['g1_skips']), (1, 2, 1, 1))
        self.assertEqual(result['planning_pool_declarations'], 227)
        self.assertTrue(result['planning_pool_is_not_an_execution_count'])
        self.assertEqual(result['stdout_sha256'], common._sha(EXPECTED_STDOUT))
        for stdout, stderr in ((b'TrueTrueFalse\n', b''),
                               (b'TrueTrueTrue', b''), (EXPECTED_STDOUT, b'warning\n')):
            with self.subTest(stdout=stdout, stderr=stderr), self.assertRaises(case_helpers.SmokeFailure):
                self.result(stdout=stdout, stderr=stderr)

    def test_missing_admission_skips_before_child(self) -> None:
        with mock.patch.dict(smoke.os.environ, {}, clear=True), \
                mock.patch.object(demo, 'run_child') as child:
            with self.assertRaises(unittest.SkipTest):
                GhcTestsuiteOfficialCgrun017('test_cgrun017_normal').test_cgrun017_normal()
            child.assert_not_called()


if __name__ == '__main__':
    unittest.main()
