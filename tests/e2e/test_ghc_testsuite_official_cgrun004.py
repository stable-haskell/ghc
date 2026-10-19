#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Official pinned cgrun004(normal), through the installed JVM compiler.

Second selected declaration from the 227-declaration planning pool, after
cgrun003. The unchanged all.T adds g1; --way normal executes normal and
reports g1 skipped. A setup skip is NOT qualification. The actual run remains
UNRUN until an existing admitted complete-tree controller runs this selector.
It compares the fresh program with upstream's protected 9-LF golden; it does
not claim a fresh native-GHC oracle, native-plan selection or broad
compatibility.

The trusted official harness stays outside the guest sandbox. Its maintained
compiler adapter and target wrapper each exec their caller-bound sandbox once.
Required GHC_JVM_TEST_COMPILER, GHC_JVM_TEST_COMPILER_PROFILE and
GHC_JVM_TEST_RUNTIME_PROFILE select the same installation and immutable
profiles. GHC_JVM_NATIVE_PLAN_LEASED=1 is a prerequisite request, never
admission proof. The outer controller still owes fresh resources, one-heavy
ownership, all owned process groups (including upstream timeout's groups),
caps and terminal cleanup.

Use the real upstream timeout.py SECONDS CMD protocol, with only its shebang
bound to pinned Python. Retain raw harness/compile/run streams, summary,
JUnit, original source and produced extensionless JAR before owned scratch
cleanup, including on RED. Never normalize program output or substitute GNU
timeout, host GHC capabilities, cached programs, manual workers or another
compiler path.

All runner/driver machinery (pins of the harness, adapter, wrapper, config,
argv shape, summary/JUnit parsing, retention guards) is reused by import from
the existing cgrun003 smoke module. Only the case declaration, golden bytes,
artifact names and result name below are cgrun004-specific.
"""
from __future__ import annotations

import ast
import importlib.util
import json
import shlex
import shutil
import sys
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load_base():
    path = Path(__file__).resolve().parent / 'test_ghc_testsuite_official_smoke.py'
    spec = importlib.util.spec_from_file_location('ghc_testsuite_official_smoke_base', path)
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


base = _load_base()

PINNED_PYTHON = base.PINNED_PYTHON
UPSTREAM = base.UPSTREAM
REVISION = base.REVISION
SELECTED, PLANNING_POOL = 'cgrun004', base.PLANNING_POOL
HARNESS_WALL = base.HARNESS_WALL
EXPECTED_STDOUT = b'9\n'
PROFILE_NAMES = base.PROFILE_NAMES
OPTION_NAMES = base.OPTION_NAMES
PINS = {
    'driver/runtests.py': '213f99b423da6be1bee168e134ffdddd4e2185aef738d0b7240607ba8c670013',
    'driver/testlib.py': 'ba83a689126863f477556fb9570852518af756204d71410ff875884960bcf5b6',
    'driver/testglobals.py': 'a229c78f29f9d76c17bf18093cb4412e08eefce71490461a1c87fb960c5b6f55',
    'driver/junit.py': 'e0c9d5ae84a864bd4bfb2c28b06a1f32f2e5e6c96bad8e44d270c95d27af4b07',
    'config/ghc': 'ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08',
    'timeout/timeout.py': '937339b90141a3d0450ae4b86d49446c316f3a6d667693dee7d32431e5279d17',
    'tests/codeGen/should_run/all.T': '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352',
    'tests/codeGen/should_run/cgrun004.hs': '1a0213529f9a84fe5e68c128599a97da971b63c1cf7953b6fd4a80797b514aa4',
    'tests/codeGen/should_run/cgrun004.stdout': '2e6d31a5983a91251bfae5aefa1c0a19d8ba3cf601d0e8a706b4cfa9661a6b8a',
}
ADAPTER_PATH = base.ADAPTER_PATH
CONFIG_PATH = base.CONFIG_PATH
WRAPPER_PATH = base.WRAPPER_PATH
ADAPTER_PINS = base.ADAPTER_PINS

SmokeFailure = base.SmokeFailure
common = base.common
adapter = base.adapter
wrapper = base.wrapper
demo = base.demo
SUMMARY = base.SUMMARY


def _check_pins(test):
    for name, expected in PINS.items():
        test.assertEqual(common._sha((UPSTREAM / name).read_bytes()), expected, name)
    for path, expected in ADAPTER_PINS.items():
        test.assertEqual(common._sha(path.read_bytes()), expected, str(path))
    source_dir = UPSTREAM / 'tests/codeGen/should_run'
    test.assertEqual(sorted(p.name for p in source_dir.glob(SELECTED + '.*')),
                     ['cgrun004.hs', 'cgrun004.stdout'], 'original auxiliary/stdin files changed')
    test.assertEqual((source_dir / 'cgrun004.stdout').read_bytes(), EXPECTED_STDOUT)


def _argv(work, selected=SELECTED):
    for path in (work, PINNED_PYTHON, ADAPTER_PATH, CONFIG_PATH, WRAPPER_PATH):
        base._safe_shell_path(path)
    return [str(PINNED_PYTHON), '-B', '-u', str(UPSTREAM / 'driver/runtests.py'),
            '--top', str(UPSTREAM), '--config-file', str(CONFIG_PATH),
            '--rootdir', 'codeGen', '--only', selected, '--way', 'normal', '--threads', '1',
            '--target-wrapper', shlex.join([str(PINNED_PYTHON), '-B', str(WRAPPER_PATH)]),
            '--config', 'timeout_prog=' + repr(str(work / 'timeout')),
            '-e', 'config.timeout=120', '-e', 'config.cleanup=False',
            '-e', 'config.verbose=3', '-e', 'config.supports_colors=False',
            '--summary-file', str(work / 'results/summary.txt'),
            '--junit', str(work / 'results/junit.xml')]


def _check_result(returncode, summary, junit, compile_output, stdout, stderr,
                  selected=SELECTED, expected_stdout=EXPECTED_STDOUT):
    def refuse(phase, detail):
        raise SmokeFailure(phase, f'{detail}; original harness status {returncode}')
    for data in (compile_output, stderr):
        if data and base.re.search(rb'(?m)^(?:ghc-testsuite compiler adapter:|ghc-testsuite-target-wrapper: UNSUPPORTED:)', data):
            refuse('unsupported', 'adapter refused supplied options/setup; see raw diagnostics')
    if summary is None or junit is None:
        refuse('incomplete-evidence', 'official summary/JUnit missing; no acceptance')
    counters = base._summary(summary)
    suite = base._junit(junit)
    if (counters['caused framework failures'] or counters['caused framework warnings']
            or suite.get('errors') != '0' or list(suite.iter('error'))):
        refuse('harness/setup', 'official framework failure/warning/error')
    if (suite.get('tests') != '1' or len(suite) != 1 or suite[0].tag != 'testcase'
            or suite[0].get('classname') != 'normal' or suite[0].get('name') != selected + '(normal)'):
        refuse('incomplete-evidence', 'missing/extra/wrong-way normal result')
    failures = list(suite[0])
    if failures:
        failed_counts = dict(SUMMARY, **{'expected passes': 0, 'unexpected failures': 1})
        if (returncode != 1 or counters != failed_counts or suite.get('failures') != '1'
                or len(failures) != 1 or failures[0].tag != 'failure'
                or failures[0].get('type') != 'unexpected failure'):
            refuse('incomplete-evidence', 'inconsistent or unsupported official failure record')
        # Pinned testlib.simple_build returns this exact reason; simple_run
        # returns bad stdout/stderr or format_bad_exit_code_message(). JUnit
        # preserves tr.reason in message. Do not infer a phase from CLI prose.
        reason = failures[0].get('message', '')
        if reason == 'exit code non-0':
            if compile_output is not None and stdout is None and stderr is None:
                refuse('compile', 'official simple_build failure')
        elif (reason in ('bad stdout', 'bad stderr')
              or base.re.fullmatch(r'bad exit code \((?:0|[1-9][0-9]*|-[1-9][0-9]*)\)', reason)
              or reason == 'bad exit code (99): test timeout'):
            if compile_output is not None and stdout is not None and stderr is not None:
                refuse('runtime-or-differential', 'official simple_run failure: ' + reason)
        refuse('incomplete-evidence', 'unrecognized reason or missing/contradictory phase artifacts')
    if compile_output is None or stdout is None or stderr is None:
        refuse('incomplete-evidence', 'fresh compile/run artifacts incomplete')
    if returncode != 0 or counters != SUMMARY or suite.get('failures') != '0':
        refuse('harness', 'status/counters disagree with the passing normal result')
    if stdout != expected_stdout or stderr != b'':
        refuse('runtime-or-differential', 'raw stdout/stderr differs from protected upstream oracle')
    return {'selected_declarations': 1, 'candidate_ways': 2, 'normal_expected_passes': 1,
            'g1_skips': 1, 'planning_pool_declarations': PLANNING_POOL,
            'planning_pool_is_not_an_execution_count': True, 'harness_returncode': returncode,
            'stdout_sha256': common._sha(stdout), 'stderr_bytes': 0}


def _unique_output(work, filename):
    matches = list((work / 'tmp').rglob(filename))
    if len(matches) != 1:
        raise SmokeFailure('compile-or-invocation', f'expected one {filename}, got {len(matches)}')
    path = matches[0]
    if path.is_symlink() or not path.is_file() or not path.resolve(strict=True).is_relative_to(work / 'tmp'):
        raise SmokeFailure('harness', 'produced artifact is not an owned regular file: ' + filename)
    return path


def _retained_output_names(selected):
    return (selected + '.comp.stderr', selected + '.run.stdout', selected + '.run.stderr', selected)


def _retain(work, log, selected=SELECTED):
    """Only produced raw names; upstream's golden .stdout symlink is not a log."""
    retained = {}
    for name in _retained_output_names(selected):
        paths = list((work / 'tmp').rglob(name))
        retained[name] = []
        for index, path in enumerate(paths):
            if path.is_symlink() or not path.is_file() or not path.resolve().is_relative_to(work / 'tmp'):
                raise SmokeFailure('harness', 'unsafe produced artifact during retention: ' + str(path))
            dest = log / f'retained-{index}-{name}'
            shutil.copy2(path, dest)
            retained[name].append(common._file_binding(dest))
    for name in ('summary.txt', 'junit.xml'):
        path = base._report_path(work, name)
        retained[name] = None
        if path is not None:
            shutil.copy2(path, log / name)
            retained[name] = common._file_binding(log / name)
    (log / 'retained-artifacts.json').write_text(json.dumps(retained, indent=2) + '\n')


def _retain_preserving_failure(work, log, primary, selected=SELECTED):
    try:
        _retain(work, log, selected)
    except BaseException as error:
        if primary is None:
            raise
        primary.add_note('Additional artifact retention failure: ' + repr(error))


class GhcTestsuiteOfficialCgrun004(unittest.TestCase):
    def test_cgrun004_normal(self):
        base._required(base.os.environ)  # No filesystem setup or child on absent admission.
        _check_pins(self)
        self.assertEqual(Path(sys.executable).resolve(), PINNED_PYTHON.resolve())
        target = adapter.load_target(base.os.environ)
        profiles = tuple(base._profile(base.os.environ[name]) for name in PROFILE_NAMES)
        self.assertEqual(wrapper.resolve_java(base.os.environ).resolve(), (target.java_home / 'bin/java').resolve())
        self.assertEqual(Path(wrapper.runtime_profile(base.os.environ)).resolve(), profiles[1])
        log = demo.case_log(self)
        work = demo.fresh_work(self, 'official-cgrun004-')
        base._safe_shell_path(work)
        for name in ('discovery', 'tmp', 'home', 'results'):
            (work / name).mkdir()
        (work / 'discovery/codeGen').symlink_to(UPSTREAM / 'tests/codeGen/should_run', target_is_directory=True)
        timeout = work / 'timeout'
        timeout.write_bytes(base._timeout_bytes((UPSTREAM / 'timeout/timeout.py').read_bytes()))
        timeout.chmod(0o700)
        argv = _argv(work)
        env = base._harness_env(base.os.environ, work, target, profiles)
        files = {'test': Path(__file__), 'python': PINNED_PYTHON, 'timeout_copy': timeout,
                 'compiler_profile': profiles[0], 'runtime_profile': profiles[1],
                 'adapter': ADAPTER_PATH, 'config': CONFIG_PATH, 'wrapper': WRAPPER_PATH,
                 'smoke_driver': Path(base.__file__),
                 'generic_helper': Path(common.__file__), 'demo_helper': Path(demo.__file__),
                 'procgroup_helper': ROOT / 'scripts/procgroup.py', 'env_helper': ROOT / 'scripts/agent_env.py',
                 'java': target.java_home / 'bin/java', 'jdk_release': target.java_home / 'release',
                 'upstream_license': UPSTREAM.parent / 'LICENSE'}
        files.update({'upstream:' + name: UPSTREAM / name for name in PINS})
        files.update({'driver:' + p.name: p for p in (UPSTREAM / 'driver').glob('*.py')})
        files.update({'installed:' + str(p.relative_to(target.prefix)): p
                      for p in target.prefix.rglob('*') if p.is_file()})
        bindings = {name: common._file_binding(path) for name, path in files.items()}
        (log / 'inputs.json').write_text(json.dumps({'files': bindings, 'argv': argv,
            'cwd': str(work / 'discovery'), 'upstream_revision': REVISION,
            'selected_declarations': [SELECTED], 'planning_pool_declarations': PLANNING_POOL,
            'planning_pool_is_not_an_execution_count': True, 'cpu_seconds': 60,
            'outer_harness_wall_seconds': HARNESS_WALL, 'upstream_timeout_seconds': 120,
            'common_option_channels': {name: env[name] for name in OPTION_NAMES if name in env},
            'terminal_cleanup_required': True}, indent=2) + '\n')
        # Retain source/golden independently before compilation and on any RED.
        for suffix in ('hs', 'stdout'):
            shutil.copy2(UPSTREAM / ('tests/codeGen/should_run/cgrun004.' + suffix), log / ('original.' + suffix))
        shutil.copy2(UPSTREAM.parent / 'LICENSE', log / 'upstream.LICENSE')
        primary = None
        try:
            process = demo.run_child(self, log, 'official-harness', common._limited(argv),
                                     work / 'discovery', HARNESS_WALL, env, tee_output=True)
            outputs = {}
            for name in ('cgrun004.comp.stderr', 'cgrun004.run.stdout', 'cgrun004.run.stderr'):
                try:
                    outputs[name] = _unique_output(work, name).read_bytes()
                except SmokeFailure:
                    outputs[name] = None
            outcome = _check_result(process.returncode,
                base._read_report(work, 'summary.txt'), base._read_report(work, 'junit.xml'),
                outputs['cgrun004.comp.stderr'], outputs['cgrun004.run.stdout'], outputs['cgrun004.run.stderr'])
            jar = _unique_output(work, SELECTED)
            wrapper.check_target(str(jar))
            # Upstream's fresh source may be a link to the exact immutable
            # original; generated JAR/raw artifacts above must be regular files.
            sources = list((work / 'tmp').rglob('cgrun004.hs'))
            self.assertEqual(len(sources), 1)
            self.assertEqual(sources[0].read_bytes(), (UPSTREAM / 'tests/codeGen/should_run/cgrun004.hs').read_bytes())
            assets = [p for p in (work / 'tmp').rglob('*') if p.name.startswith(demo.NATIVE_DIR_STEM)]
            self.assertEqual(assets, [], 'owned extracted native assets remain after harness')
            common._assert_file_bindings(self, bindings)
            outcome.update(jar_sha256=common._sha(jar.read_bytes()),
                           claim='ONE official normal-way golden differential; external terminal still required',
                           fresh_native_ghc_oracle=False, native_plan_selection_claim=False)
            (log / 'outcome.json').write_text(json.dumps(outcome, indent=2) + '\n')
        except BaseException as error:
            primary = error
            (log / 'failure.json').write_text(json.dumps({'phase': getattr(error, 'phase', 'harness-or-assertion'),
                'error': repr(error), 'claim': 'NOT ACCEPTANCE; original streams/status retained'}, indent=2) + '\n')
            raise
        finally:
            _retain_preserving_failure(work, log, primary)


class OfficialCgrun004Controls(unittest.TestCase):
    """In-memory/source controls; no subprocess, sandbox, host probe or writes."""
    summary = '\n'.join(f'{value:8} {name}' for name, value in SUMMARY.items()).encode() + b'\n'
    junit = b'<testsuites><testsuite tests="1" failures="0" errors="0"><testcase name="cgrun004(normal)" classname="normal" /></testsuite></testsuites>'

    def result(self, **changes):
        values = dict(returncode=0, summary=self.summary, junit=self.junit,
                      compile_output=b'Compiling cgrun004.hs\nLinking cgrun004\n', stdout=EXPECTED_STDOUT, stderr=b'')
        values.update(changes)
        return _check_result(**values)

    def failed(self, reason, *, framework=False, **changes):
        """Pinned junit.py preserves the official failure reason/error kind."""
        root = ET.fromstring(self.junit)
        suite = root[0]
        suite.set('errors' if framework else 'failures', '1')
        ET.SubElement(suite[0], 'error' if framework else 'failure',
                      type='framework failure' if framework else 'unexpected failure', message=reason)
        counters = dict(SUMMARY)
        counters['expected passes'] = 0
        counters['caused framework failures' if framework else 'unexpected failures'] = 1
        summary = '\n'.join(f'{value:8} {name}' for name, value in counters.items()).encode() + b'\n'
        return self.result(returncode=1, summary=summary, junit=ET.tostring(root), **changes)

    def test_exact_pinned_original_action_source_golden_and_adapters(self):
        _check_pins(self)
        declaration = "test('cgrun004', normal, compile_and_run, [''])"
        self.assertIn(declaration, (UPSTREAM / 'tests/codeGen/should_run/all.T').read_text())
        self.assertEqual(adapter.PINNED_REV, REVISION)
        self.assertEqual(adapter.PROFILE_ENV, PROFILE_NAMES[0])
        self.assertEqual(wrapper.PROFILE_ENV, PROFILE_NAMES[1])

    def test_official_argv_and_one_cmd_string_target_wrapper(self):
        argv = _argv(Path('/owned/test spaces'))
        for flag, value in (('--rootdir', 'codeGen'), ('--only', 'cgrun004'), ('--way', 'normal'), ('--threads', '1')):
            self.assertEqual(argv[argv.index(flag) + 1], value)
            self.assertEqual(argv.count(flag), 1)
        self.assertEqual(shlex.split(argv[argv.index('--target-wrapper') + 1]),
                         [str(PINNED_PYTHON), '-B', str(WRAPPER_PATH)])
        self.assertIn('timeout_prog=' + repr('/owned/test spaces/timeout'), argv)
        self.assertIn('config.cleanup=False', argv)
        self.assertNotIn('--accept', argv)

    def test_pass_denominators_are_not_227_executions(self):
        value = self.result()
        self.assertEqual((value['selected_declarations'], value['candidate_ways'], value['normal_expected_passes'], value['g1_skips']), (1, 2, 1, 1))
        self.assertEqual(value['planning_pool_declarations'], 227)
        self.assertTrue(value['planning_pool_is_not_an_execution_count'])

    def test_setup_skip_and_malformed_bound_inputs_are_not_passes(self):
        with self.assertRaises(unittest.SkipTest):
            base._required({})
        for env in ({'GHC_JVM_NATIVE_PLAN_LEASED': 'true'}, {'GHC_JVM_NATIVE_PLAN_LEASED': '1'}):
            with self.assertRaises(SmokeFailure):
                base._required(env)
        with mock.patch.dict(base.os.environ, {}, clear=True), mock.patch.object(demo, 'run_child') as child:
            with self.assertRaises(unittest.SkipTest):
                GhcTestsuiteOfficialCgrun004('test_cgrun004_normal').test_cgrun004_normal()
            child.assert_not_called()

    def test_raw_program_outputs_have_no_normalization_or_status_rewrite(self):
        for stdout, stderr in ((b'9\r\n', b''), (b'9', b''), (b'09\n', b''), (b'9\n\n', b''),
                               (b'9\n', b'warning\n'), (b'43\n', b'')):
            with self.subTest(stdout=stdout), self.assertRaises(SmokeFailure):
                self.result(stdout=stdout, stderr=stderr)

    def test_retention_names_exclude_upstream_golden_stdout(self):
        self.assertEqual(_retained_output_names('cgrun004'),
                         ('cgrun004.comp.stderr', 'cgrun004.run.stdout', 'cgrun004.run.stderr', 'cgrun004'))
        self.assertEqual(_retained_output_names('cgrun015'),
                         ('cgrun015.comp.stderr', 'cgrun015.run.stdout', 'cgrun015.run.stderr', 'cgrun015'))
        self.assertNotIn('cgrun004.stdout', _retained_output_names('cgrun004'))

    def test_common_option_channels_are_preserved_for_ordered_adapter_forwarding(self):
        environment = {'TEST_HC_OPTS': "-O1 -dcore-lint", 'EXTRA_HC_OPTS': '-O0',
                       'JAVA_HOME': '/ambient', 'GHC_JVM_HOME': '/other', 'NPM_TOKEN': 'fake-only'}
        target = mock.Mock(compiler=Path('/installed/bin/jvm-unknown-java25-ghc'))
        profiles = (Path('/owned/compiler.sb'), Path('/owned/runtime.sb'))
        with mock.patch.object(demo, 'clean_env', return_value={'HOME': '/owned/home', 'TMPDIR': '/owned/tmp'}):
            env = base._harness_env(environment, Path('/owned'), target, profiles)
        self.assertEqual([env[k] for k in OPTION_NAMES], [environment[k] for k in OPTION_NAMES])
        self.assertEqual(env['GHC_JVM_TEST_COMPILER'], str(target.compiler))
        self.assertEqual([env[k] for k in PROFILE_NAMES], list(map(str, profiles)))
        for key in ('JAVA_HOME', 'GHC_JVM_HOME', 'NPM_TOKEN'):
            self.assertNotIn(key, env)
        with self.assertRaises(adapter.AdapterError):
            adapter.common_flags({}, env)  # Ambiguous channels are never deduplicated.
        forwarded = ['-O0', '-v0', '-dcore-lint', 'cgrun004.hs', '-o', 'cgrun004',
                     '-dstg-lint', '-dcmm-lint']
        self.assertEqual(adapter.compile_arguments(list(forwarded)), forwarded)
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(['-O0', '-dcore-lint=yes', 'cgrun004.hs', '-o', 'cgrun004'])

    def test_produced_artifact_lookup_refuses_missing_duplicate_link_and_escape(self):
        work, path = Path('/owned'), Path('/owned/tmp/test/cgrun004.run.stdout')
        for matches in ([], [path, path]):
            with mock.patch.object(Path, 'rglob', return_value=matches), self.assertRaises(SmokeFailure):
                _unique_output(work, path.name)
        with mock.patch.object(Path, 'rglob', return_value=[path]), \
                mock.patch.object(Path, 'is_symlink', return_value=True), self.assertRaises(SmokeFailure):
            _unique_output(work, path.name)
        with mock.patch.object(Path, 'rglob', return_value=[path]), \
                mock.patch.object(Path, 'is_symlink', return_value=False), \
                mock.patch.object(Path, 'is_file', return_value=True), \
                mock.patch.object(Path, 'resolve', lambda p, **kw: p):
            self.assertEqual(_unique_output(work, path.name), path)
            with mock.patch.object(Path, 'rglob', return_value=[Path('/outside/cgrun004.run.stdout')]), self.assertRaises(SmokeFailure):
                _unique_output(work, path.name)

    def test_finally_uses_local_004_retention(self):
        """Mocked: the E2E finally must retain cgrun004 names, not base 003."""
        code = ast.parse(Path(__file__).read_text())
        local = next(n for n in code.body if isinstance(n, ast.FunctionDef)
                     and n.name == '_retain_preserving_failure')
        calls = [n for n in ast.walk(local)
                 if isinstance(n, ast.Call) and isinstance(n.func, ast.Name)]
        self.assertIn('_retain', [n.func.id for n in calls])
        based_calls = [n for n in ast.walk(local) if isinstance(n, ast.Call)
                       and isinstance(n.func, ast.Attribute)
                       and getattr(n.func.value, 'id', '') == 'base']
        self.assertEqual(based_calls, [])
        cls = next(n for n in code.body if isinstance(n, ast.ClassDef)
                   and n.name == 'GhcTestsuiteOfficialCgrun004')
        method = next(n for n in cls.body if isinstance(n, ast.FunctionDef)
                      and n.name == 'test_cgrun004_normal')
        retained = [n for n in ast.walk(method) if isinstance(n, ast.Call)
                    and isinstance(n.func, ast.Name)
                    and n.func.id == '_retain_preserving_failure']
        self.assertEqual(len(retained), 1)
        based = [n for n in ast.walk(method) if isinstance(n, ast.Call)
                 and isinstance(n.func, ast.Attribute)
                 and getattr(n.func.value, 'id', '') == 'base'
                 and n.func.attr == '_retain_preserving_failure']
        self.assertEqual(based, [])

    def test_local_retention_error_never_masks_prior_failure(self):
        """Mocked: local 004 retention preserves the original failure."""
        original = SmokeFailure('harness', 'original status -15')
        for error in (OSError('retention refused'),
                      SmokeFailure('harness/setup', 'report symlink refused')):
            with mock.patch(__name__ + '._retain', side_effect=error):
                _retain_preserving_failure(Path('/owned'), Path('/logs'), original)
                self.assertIn(str(error), original.__notes__[-1])
                with self.assertRaises(type(error)):
                    _retain_preserving_failure(Path('/owned'), Path('/logs'), None)
        self.assertEqual(original.phase, 'harness')

    def test_input_bindings_include_imported_smoke_driver(self):
        """Mocked: imported base smoke-driver bytes are bound and reasserted."""
        code = ast.parse(Path(__file__).read_text())
        cls = next(n for n in code.body if isinstance(n, ast.ClassDef)
                   and n.name == 'GhcTestsuiteOfficialCgrun004')
        method = next(n for n in cls.body if isinstance(n, ast.FunctionDef)
                      and n.name == 'test_cgrun004_normal')
        source = ast.get_source_segment(Path(__file__).read_text(), method)
        self.assertIn("'smoke_driver'", source)
        self.assertIn('base.__file__', source)
        driver = Path(base.__file__)
        self.assertTrue(driver.is_file())
        binding = common._file_binding(driver)
        self.assertEqual(binding['sha256'], common._sha(driver.read_bytes()))
        reasserts = [n for n in ast.walk(method) if isinstance(n, ast.Call)
                     and isinstance(n.func, ast.Attribute)
                     and n.func.attr == '_assert_file_bindings']
        self.assertTrue(reasserts)


if __name__ == '__main__':
    unittest.main()
