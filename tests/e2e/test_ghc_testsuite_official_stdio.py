#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned official cgrun015(normal) putchar golden through the installed JVM compiler.

This is one exact upstream declaration, not a testsuite-wide compatibility
claim. The protected program emits the single byte A without a newline. The
shared cgrun004 helpers retain the real upstream harness, normal-way/g1
accounting, adapter refusal classification, and owned artifact handling.
No fresh native-GHC oracle or broader FFI claim is made here.
"""
from __future__ import annotations

import importlib.util
import json
import shutil
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SELECTED = 'cgrun015'
EXPECTED_STDOUT = b'A'


def _load_cgrun004():
    path = Path(__file__).resolve().with_name('test_ghc_testsuite_official_cgrun004.py')
    spec = importlib.util.spec_from_file_location('official_cgrun004_shared', path)
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


shared = _load_cgrun004()
base = shared.base
common = shared.common
adapter = shared.adapter
wrapper = shared.wrapper
demo = shared.demo
PINNED_PYTHON = shared.PINNED_PYTHON
UPSTREAM = shared.UPSTREAM
REVISION = shared.REVISION
PROFILE_NAMES = shared.PROFILE_NAMES
OPTION_NAMES = shared.OPTION_NAMES
ADAPTER_PATH = shared.ADAPTER_PATH
CONFIG_PATH = shared.CONFIG_PATH
WRAPPER_PATH = shared.WRAPPER_PATH
HARNESS_WALL = shared.HARNESS_WALL
PINS = {
    'driver/runtests.py': '213f99b423da6be1bee168e134ffdddd4e2185aef738d0b7240607ba8c670013',
    'driver/testlib.py': 'ba83a689126863f477556fb9570852518af756204d71410ff875884960bcf5b6',
    'driver/testglobals.py': 'a229c78f29f9d76c17bf18093cb4412e08eefce71490461a1c87fb960c5b6f55',
    'driver/junit.py': 'e0c9d5ae84a864bd4bfb2c28b06a1f32f2e5e6c96bad8e44d270c95d27af4b07',
    'config/ghc': 'ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08',
    'timeout/timeout.py': '937339b90141a3d0450ae4b86d49446c316f3a6d667693dee7d32431e5279d17',
    'tests/codeGen/should_run/all.T': '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
    'tests/codeGen/should_run/cgrun015.hs': 'dafce2b5380dc25d387e79543c193066d4b7eb6a6b385559dff1985aedfedba9',
    'tests/codeGen/should_run/cgrun015.stdout': '559aead08264d5795d3909718cdd05abd49572e84fe55590eef31a88a08fdffd',
}
EXPECTED_DECLARATION = "test('cgrun015', normal, compile_and_run, [''])"


def _pins(test):
    for name, expected in PINS.items():
        test.assertEqual(common._sha((UPSTREAM / name).read_bytes()), expected, name)
    for path, expected in shared.ADAPTER_PINS.items():
        test.assertEqual(common._sha(path.read_bytes()), expected, str(path))
    source_dir = UPSTREAM / 'tests/codeGen/should_run'
    test.assertEqual(sorted(p.name for p in source_dir.glob(SELECTED + '.*')),
                     ['cgrun015.hs', 'cgrun015.stdout'])
    test.assertEqual((source_dir / 'cgrun015.stdout').read_bytes(), EXPECTED_STDOUT)
    test.assertIn(EXPECTED_DECLARATION, (source_dir / 'all.T').read_text())
    test.assertEqual(adapter.PINNED_REV, REVISION)


def _argv(work):
    return shared._argv(work, SELECTED)


def _retain(work, log):
    shared._retain(work, log, SELECTED)


class GhcTestsuiteOfficialStdio(unittest.TestCase):
    def test_cgrun015_normal(self):
        base._required(base.os.environ)  # No filesystem setup or child before explicit admission.
        _pins(self)
        self.assertEqual(Path(sys.executable).resolve(), PINNED_PYTHON.resolve())
        target = adapter.load_target(base.os.environ)
        profiles = tuple(base._profile(base.os.environ[name]) for name in PROFILE_NAMES)
        self.assertEqual(wrapper.resolve_java(base.os.environ).resolve(), (target.java_home / 'bin/java').resolve())
        self.assertEqual(Path(wrapper.runtime_profile(base.os.environ)).resolve(), profiles[1])
        log = demo.case_log(self)
        work = demo.fresh_work(self, 'official-cgrun015-')
        base._safe_shell_path(work)
        for name in ('discovery', 'tmp', 'home', 'results'):
            (work / name).mkdir()
        (work / 'discovery/codeGen').symlink_to(UPSTREAM / 'tests/codeGen/should_run', target_is_directory=True)
        timeout = work / 'timeout'
        timeout.write_bytes(base._timeout_bytes((UPSTREAM / 'timeout/timeout.py').read_bytes()))
        timeout.chmod(0o700)
        argv = _argv(work)
        env = base._harness_env(base.os.environ, work, target, profiles)
        files = {'test': Path(__file__), 'shared_case_helper': Path(shared.__file__),
                 'python': PINNED_PYTHON, 'timeout_copy': timeout, 'compiler_profile': profiles[0],
                 'runtime_profile': profiles[1], 'adapter': ADAPTER_PATH, 'config': CONFIG_PATH,
                 'wrapper': WRAPPER_PATH, 'smoke_driver': Path(base.__file__),
                 'generic_helper': Path(common.__file__), 'demo_helper': Path(demo.__file__),
                 'procgroup_helper': ROOT / 'scripts/procgroup.py',
                 'env_helper': ROOT / 'scripts/agent_env.py', 'java': target.java_home / 'bin/java',
                 'jdk_release': target.java_home / 'release', 'upstream_license': UPSTREAM.parent / 'LICENSE'}
        files.update({'upstream:' + name: UPSTREAM / name for name in PINS})
        files.update({'driver:' + p.name: p for p in (UPSTREAM / 'driver').glob('*.py')})
        files.update({'installed:' + str(p.relative_to(target.prefix)): p
                      for p in target.prefix.rglob('*') if p.is_file()})
        bindings = {name: common._file_binding(path) for name, path in files.items()}
        (log / 'inputs.json').write_text(json.dumps({'files': bindings, 'argv': argv,
            'cwd': str(work / 'discovery'), 'upstream_revision': REVISION,
            'selected_declarations': [SELECTED], 'planning_pool_declarations': shared.PLANNING_POOL,
            'planning_pool_is_not_an_execution_count': True, 'normal_expected_passes': 1,
            'g1_skips': 1, 'cpu_seconds': 60, 'outer_harness_wall_seconds': HARNESS_WALL,
            'upstream_timeout_seconds': 120,
            'common_option_channels': {name: env[name] for name in OPTION_NAMES if name in env},
            'terminal_cleanup_required': True}, indent=2) + '\n')
        for suffix in ('hs', 'stdout'):
            shutil.copy2(UPSTREAM / ('tests/codeGen/should_run/cgrun015.' + suffix), log / ('original.' + suffix))
        shutil.copy2(UPSTREAM.parent / 'LICENSE', log / 'upstream.LICENSE')
        primary = None
        try:
            process = demo.run_child(self, log, 'official-harness', common._limited(argv),
                                     work / 'discovery', HARNESS_WALL, env, tee_output=True)
            outputs = {}
            for name in ('cgrun015.comp.stderr', 'cgrun015.run.stdout', 'cgrun015.run.stderr'):
                try:
                    outputs[name] = shared._unique_output(work, name).read_bytes()
                except shared.SmokeFailure:
                    outputs[name] = None
            outcome = shared._check_result(process.returncode,
                base._read_report(work, 'summary.txt'), base._read_report(work, 'junit.xml'),
                outputs['cgrun015.comp.stderr'], outputs['cgrun015.run.stdout'],
                outputs['cgrun015.run.stderr'], selected=SELECTED, expected_stdout=EXPECTED_STDOUT)
            jar = shared._unique_output(work, SELECTED)
            wrapper.check_target(str(jar))
            sources = list((work / 'tmp').rglob('cgrun015.hs'))
            self.assertEqual(len(sources), 1)
            self.assertEqual(sources[0].read_bytes(), (UPSTREAM / 'tests/codeGen/should_run/cgrun015.hs').read_bytes())
            assets = [p for p in (work / 'tmp').rglob('*') if p.name.startswith(demo.NATIVE_DIR_STEM)]
            self.assertEqual(assets, [], 'owned extracted native assets remain after harness')
            common._assert_file_bindings(self, bindings)
            outcome.update(jar_sha256=common._sha(jar.read_bytes()),
                           claim='ONE official cgrun015 normal-way golden differential; no native-oracle or broad compatibility claim')
            (log / 'outcome.json').write_text(json.dumps(outcome, indent=2) + '\n')
        except BaseException as error:
            primary = error
            (log / 'failure.json').write_text(json.dumps({'phase': getattr(error, 'phase', 'harness-or-assertion'),
                'error': repr(error), 'claim': 'NOT ACCEPTANCE; original streams/status retained'}, indent=2) + '\n')
            raise
        finally:
            shared._retain_preserving_failure(work, log, primary, SELECTED)


class OfficialStdioControls(unittest.TestCase):
    """Pure classifier/argv controls; no target process or filesystem mutation."""
    def test_exact_015_pin_and_normal_declaration(self):
        _pins(self)
        argv = _argv(Path('/owned/official stdio'))
        for flag, value in (('--only', SELECTED), ('--way', 'normal'), ('--threads', '1')):
            self.assertEqual(argv[argv.index(flag) + 1], value)
            self.assertEqual(argv.count(flag), 1)
        self.assertIn('config.timeout=120', argv)
        self.assertNotIn('--accept', argv)

    def test_changed_adapter_config_or_wrapper_pin_fails_before_any_child(self):
        original_read = Path.read_bytes
        for path in shared.ADAPTER_PINS:
            with self.subTest(path=str(path)):
                def read_bytes(candidate):
                    if candidate == path:
                        return b'mutated protected input'
                    return original_read(candidate)
                with mock.patch.object(Path, 'read_bytes', autospec=True, side_effect=read_bytes), \
                        mock.patch.object(demo, 'run_child') as child:
                    with self.assertRaises(AssertionError):
                        _pins(self)
                    child.assert_not_called()

    def test_exact_one_byte_oracle_and_g1_denominator(self):
        summary = '\n'.join(f'{value:8} {name}' for name, value in base.SUMMARY.items()).encode() + b'\n'
        junit = b'<testsuites><testsuite tests="1" failures="0" errors="0"><testcase name="cgrun015(normal)" classname="normal" /></testsuite></testsuites>'
        result = shared._check_result(0, summary, junit, b'Compiling cgrun015.hs\nLinking cgrun015\n',
                                      b'A', b'', selected=SELECTED, expected_stdout=EXPECTED_STDOUT)
        self.assertEqual((result['selected_declarations'], result['candidate_ways'], result['normal_expected_passes'], result['g1_skips']), (1, 2, 1, 1))
        self.assertEqual(result['stdout_sha256'], common._sha(b'A'))
        for stdout, stderr in ((b'A\n', b''), (b'B', b''), (b'A', b'warning\n')):
            with self.subTest(stdout=stdout, stderr=stderr), self.assertRaises(shared.SmokeFailure):
                shared._check_result(0, summary, junit, b'compiled', stdout, stderr,
                                     selected=SELECTED, expected_stdout=EXPECTED_STDOUT)

    def test_missing_admission_skips_before_any_child(self):
        with mock.patch.dict(base.os.environ, {}, clear=True), mock.patch.object(demo, 'run_child') as child:
            with self.assertRaises(unittest.SkipTest):
                GhcTestsuiteOfficialStdio('test_cgrun015_normal').test_cgrun015_normal()
            child.assert_not_called()
