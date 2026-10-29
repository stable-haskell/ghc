# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pure entry/argv/setup controls; no compiler, harness or guest execution.

All filesystem mutation/exec sites are mocked. Run under pinned Python -B;
the qualification controller independently traps real children and writes.
The first actual maintained-entry cgrun003 run remains UNRUN until leased.
"""
from __future__ import annotations

import argparse
from contextlib import ExitStack, redirect_stderr
import importlib.util
import io
import os
from pathlib import Path
import shlex
import stat
import sys
from types import SimpleNamespace
import unittest
from unittest.mock import MagicMock, Mock, call, patch

REPO = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location('ghc_testsuite_run', REPO / 'scripts/ghc_testsuite_run.py')
assert SPEC is not None and SPEC.loader is not None
run = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = run
SPEC.loader.exec_module(run)

WORK = Path('/owned/qualified/harness')
ROOT = Path('/owned/source')
PREFIX = Path('/owned/installed native')
COMPILER = PREFIX / 'bin/jvm-unknown-java25-ghc'
CP = Path('/owned/control/compiler.sb')
RP = Path('/owned/control/runtime.sb')
ENV = {'GHC_JVM_NATIVE_PLAN_LEASED': '1', 'GHC_JVM_TEST_COMPILER': str(COMPILER),
       'GHC_JVM_TEST_COMPILER_PROFILE': str(CP), 'GHC_JVM_TEST_RUNTIME_PROFILE': str(RP),
       'TEST_HC_OPTS': '-O1 -O0', 'BENIGN': 'kept', 'NPM_TOKEN': 'private'}


class ObservedCompilerArguments(unittest.TestCase):
    ADAPTER = '/owned/source/scripts/ghc_testsuite_compiler_adapter.py'

    def command(self, tail, adapter=None):
        return 'cd "/owned/test   spaces" && ' + shlex.join([
            '/bound/python', '-B', self.ADAPTER if adapter is None else adapter,
            '-o', 'NonNativeSwitch', 'NonNativeSwitch.hs']) + ' ' + tail

    def check_order(self, command, adapter=None):
        arguments = run.observed_compiler_arguments(
            command, self.ADAPTER if adapter is None else adapter)
        # Preserve the original outcome controller's independent predicate.
        flags = [t for t in arguments if t in ('-O0', '-O1', '-O2')]
        self.assertEqual(flags, ['-O0', '-O2'])
        return arguments

    def test_original_attached_redirect_reporting_failure(self):
        # Exact retained line from original outer RED at execute.py:78.
        # The official harness itself passed; no compiler or oracle is replayed.
        root = '/private/tmp/jvm-ghc-official-o2-prepared-20261019-3wcpuhso'
        adapter = root + '/source/scripts/ghc_testsuite_compiler_adapter.py'
        original = ('cd "' + root + '/scratch/harness-NonNativeSwitch/tmp/'
                    'ghctest-3_k9hthb/test   spaces/cases/NonNativeSwitch.run" &&  '
                    + str(run.PINNED_PYTHON) + ' -B ' + adapter
                    + ' -o NonNativeSwitch NonNativeSwitch.hs -O0  -O2< ')
        old = [t for t in shlex.split(original) if t in ('-O0', '-O1', '-O2')]
        self.assertEqual(old, ['-O0'])
        self.assertEqual(self.check_order(original, adapter),
                         ('-o', 'NonNativeSwitch', 'NonNativeSwitch.hs', '-O0', '-O2'))

    def test_bare_and_named_input_redirects_preserve_arguments(self):
        for tail in ['-O0 -O2< ', '-O0 -O2 < ', '-O0 -O2</dev/null',
                     '-O0 -O2 < "/owned/input with spaces"', "'-O0' '-O2'< ",
                     '-O0 -O2']:
            with self.subTest(tail=tail):
                self.assertEqual(self.check_order(self.command(tail))[-2:], ('-O0', '-O2'))

    def test_quoted_paths_and_literal_angles_are_not_rewritten(self):
        adapter = '/owned/source with spaces/scripts/ghc_testsuite_compiler_adapter.py'
        command = self.command('-O0 -O2 "source with spaces.hs" "literal<value"', adapter)
        self.assertEqual(self.check_order(command, adapter)[-2:],
                         ('source with spaces.hs', 'literal<value'))
        self.assertEqual(self.check_order(self.command('-O0 -O2 "literal*?[{}~"'))[-1],
                         'literal*?[{}~')
        for tail in ["-O0 '-O2<'", '-O0 "-O2<"', r'-O0 -O2\<']:
            with self.subTest(tail=tail), self.assertRaises(AssertionError):
                self.check_order(self.command(tail))
        for tail in ["-O0 -O2 '<' input", '-O0 -O2 "<" input', r'-O0 -O2 \< input']:
            with self.subTest(tail=tail), self.assertRaises(run.Refused):
                self.check_order(self.command(tail))

    def test_other_operators_and_redirect_operands_refuse(self):
        for tail in ['-O0 -O2;cmd', '-O0 -O2|cmd', '-O0 -O2&&cmd',
                     '-O0 -O2||cmd', '-O0 -O2&cmd', '-O0 -O2(cmd)',
                     '-O0 -O2 << EOF', '-O0 -O2 >> output', '-O0 -O2 <> input',
                     '-O0 > -O2', '-O0 < -O2', '-O0 -O2 < input extra',
                     '-O0 -O2 < input;cmd']:
            with self.subTest(tail=tail), self.assertRaises(run.Refused):
                self.check_order(self.command(tail))

    def test_missing_repeated_and_reversed_flags_do_not_pass(self):
        for tail in ['-O0', '-O2', '-O2 -O0', '-O0 -O1', '-O0 -O2 -O2',
                     '-O0 -O1 -O2', '-O0 "-O2<"']:
            with self.subTest(tail=tail), self.assertRaises(AssertionError):
                self.check_order(self.command(tail))

    def test_adapter_identity_and_bounded_grammar_refuse(self):
        for command in ['', 'x' * 65537, self.command('-O0 -O2') + '\n',
                        self.command('-O0 -O2 $EXTRA'), self.command('-O0 -O2 `cmd`'),
                        self.command('-O0 -O2 -O[012]'), self.command('-O0 -O2 *.hs'),
                        self.command('-O0 -O2 ?'), self.command('-O0 -O2 {-O0,-O2}'),
                        self.command('-O0 -O2 ~/input'),
                        self.command('-O0 # -O2'), self.command('-O0 -O2 # comment'),
                        self.command('-O0 -O2 "unterminated'),
                        self.command('-O0 -O2').replace(self.ADAPTER, '/wrong/adapter'),
                        self.command('-O0 -O2 ' + self.ADAPTER),
                        '< input ' + self.command('-O0 -O2')]:
            with self.subTest(command=command), self.assertRaises(ValueError):
                self.check_order(command)

    def test_inspection_has_no_process_or_filesystem_boundary(self):
        with patch.object(run.os, 'execve') as execute, patch.object(run.os, 'system') as shell, \
                patch.object(Path, 'open') as opened, patch.object(Path, 'stat') as checked:
            self.check_order(self.command('-O0 -O2< '))
        for boundary in [execute, shell, opened, checked]:
            boundary.assert_not_called()


class RunEntry(unittest.TestCase):
    def arguments(self, *extra):
        return run.parser().parse_args(['--work-root', str(WORK), *extra])

    def setup_plan(self, *extra, env=None, sha_changes=None):
        """Use in-memory metadata; real helper semantics have their own tests."""
        adapter = SimpleNamespace(load_target=Mock(return_value=SimpleNamespace(
            compiler=COMPILER, prefix=PREFIX, java_home=Path('/pinned/jdk'))))
        wrapper = SimpleNamespace(child_environment=Mock(return_value={
            key: value for key, value in (ENV if env is None else env).items()
            if key != 'NPM_TOKEN'}))
        expected = {str(ROOT / n): h for n, h in run.HELPERS.items()}
        expected.update({str(run.PINNED_SOURCE / n): h for n, h in run.UPSTREAM.items()})
        expected[str(run.PINNED_PYTHON)] = run.PYTHON_SHA256
        expected.update(sha_changes or {})
        with ExitStack() as stack:
            stack.enter_context(patch.object(run.sys, 'platform', 'darwin'))
            stack.enter_context(patch.object(run.sys, 'executable', str(run.PINNED_PYTHON)))
            stack.enter_context(patch.object(run, 'owned_empty_work', return_value=WORK))
            profiles = stack.enter_context(patch.object(run, 'bound_profile', side_effect=lambda raw, *_: Path(raw)))
            stack.enter_context(patch.object(run, 'sha_file', side_effect=lambda p: expected.get(str(p), 'f' * 64)))
            stack.enter_context(patch.object(run, 'load_helper', side_effect=[SimpleNamespace(), adapter, wrapper]))
            stack.enter_context(patch.object(Path, 'read_bytes', return_value=b'#!/usr/bin/env python\nUPSTREAM_PAYLOAD\n'))
            plan = run.plan_run(self.arguments(*extra), ENV if env is None else env, ROOT)
        return plan, adapter, wrapper, profiles

    def test_default_exact_official_route(self):
        plan, _, _, _ = self.setup_plan()
        self.assertEqual(plan.selected, ('cgrun003',))
        self.assertEqual(plan.source, run.PINNED_SOURCE / 'testsuite/tests/codeGen/should_run')
        self.assertEqual(plan.discovery, WORK / 'discovery')
        self.assertEqual(plan.argv[:4], (str(run.PINNED_PYTHON), '-B', '-u',
                                        str(run.PINNED_SOURCE / 'testsuite/driver/runtests.py')))
        for option, value in [('--rootdir', 'cases'), ('--way', 'normal'), ('--threads', '1')]:
            self.assertEqual(plan.argv[plan.argv.index(option) + 1], value)
        self.assertEqual(plan.argv.count('--only'), 1)
        self.assertNotIn('--testdir', plan.argv)
        self.assertNotIn('--skip-perf-tests', plan.argv)

    def test_selections_preserve_order_repeats_without_catalogue(self):
        plan, _, _, _ = self.setup_plan('--directory', 'primops/should_run',
                                      '--only', 'CmpWord16', '--only', 'UnknownFutureCase', '--only', 'CmpWord16')
        self.assertEqual(plan.selected, ('CmpWord16', 'UnknownFutureCase', 'CmpWord16'))
        self.assertEqual(tuple(plan.argv[i + 1] for i, arg in enumerate(plan.argv) if arg == '--only'), plan.selected)
        self.assertEqual(plan.source, run.PINNED_SOURCE / 'testsuite/tests/primops/should_run')

    def test_wrapper_and_timeout_are_single_shell_tokens(self):
        plan, _, _, _ = self.setup_plan()
        self.assertEqual(shlex.split(plan.argv[plan.argv.index('--target-wrapper') + 1]),
                         [str(run.PINNED_PYTHON), '-B', str(ROOT / 'scripts/ghc_testsuite_target_wrapper.py')])
        self.assertEqual(plan.argv[plan.argv.index('--config') + 1], 'timeout_prog=' + str(WORK / 'timeout'))
        self.assertEqual(plan.timeout, ('#!' + str(run.PINNED_PYTHON) + '\nUPSTREAM_PAYLOAD\n').encode())

    def test_artifacts_retained_without_outcome_fabrication(self):
        plan, _, _, _ = self.setup_plan()
        self.assertIn('config.cleanup=False', plan.argv)
        self.assertIn('config.timeout=120', plan.argv)
        for option, name in [('--summary-file', 'summary.txt'), ('--junit', 'junit.xml'), ('--metrics-file', 'metrics.txt')]:
            self.assertEqual(plan.argv[plan.argv.index(option) + 1], str(WORK / name))
        self.assertNotIn('227', plan.argv)

    def test_prefix_profiles_and_benign_flags_preserved(self):
        plan, adapter, wrapper, profiles = self.setup_plan()
        adapter.load_target.assert_called_once_with(ENV)
        wrapper.child_environment.assert_called_once_with(ENV)
        self.assertEqual(profiles.call_args_list, [call(str(CP), 'GHC_JVM_TEST_COMPILER_PROFILE', WORK),
                                                 call(str(RP), 'GHC_JVM_TEST_RUNTIME_PROFILE', WORK)])
        self.assertEqual(plan.env['GHC_JVM_TEST_COMPILER'], str(COMPILER))
        self.assertEqual(plan.env['GHC_JVM_TEST_COMPILER_PROFILE'], str(CP))
        self.assertEqual(plan.env['GHC_JVM_TEST_RUNTIME_PROFILE'], str(RP))
        self.assertEqual(plan.env['TEST_HC_OPTS'], ENV['TEST_HC_OPTS'])
        self.assertEqual(plan.env['BENIGN'], 'kept')
        self.assertNotIn('NPM_TOKEN', plan.env)  # no reintroduction after the existing wrapper filter
        self.assertEqual((plan.env['HOME'], plan.env['TMPDIR']), (str(WORK / 'home'), str(WORK / 'tmp')))
        self.assertIn(str(CP), plan.bindings)
        self.assertIn(str(RP), plan.bindings)

    def test_setup_refuses_missing_marker_before_mutation(self):
        for value in ['', '0', 'true']:
            with self.subTest(value=value), patch.object(run.sys, 'platform', 'darwin'), \
                    patch.object(run, 'owned_empty_work') as owned:
                with self.assertRaises(run.Refused):
                    run.plan_run(self.arguments(), {**ENV, run.LEASE_SELECTOR: value}, ROOT)
                owned.assert_not_called()

    def test_setup_refuses_wrong_platform(self):
        with patch.object(run.sys, 'platform', 'linux'), self.assertRaises(run.Refused):
            run.plan_run(self.arguments(), ENV, ROOT)

    def test_plan_api_also_refuses_broader_discovery(self):
        args = self.arguments()
        args.directory = 'codeGen'
        with patch.object(run.sys, 'platform', 'darwin'), self.assertRaises(run.Refused):
            run.plan_run(args, ENV, ROOT)

    def test_python_injection_removed_semantic_rts_request_preserved(self):
        plan, _, _, _ = self.setup_plan(env={**ENV, 'PYTHONPATH': '/unbound',
                                           'PYTHONHOME': '/unbound', 'GHCRTS': '-G1',
                                           'EXTRA_HC_OPTS': '-dcore-lint'})
        self.assertNotIn('PYTHONPATH', plan.env)
        self.assertNotIn('PYTHONHOME', plan.env)
        self.assertEqual(plan.env['GHCRTS'], '-G1')
        self.assertEqual(plan.env['EXTRA_HC_OPTS'], '-dcore-lint')

    def test_setup_refuses_wrong_python(self):
        with patch.object(run.sys, 'platform', 'darwin'), \
                patch.object(run.sys, 'executable', '/bin/sh'), self.assertRaises(run.Refused):
            run.plan_run(self.arguments(), ENV, ROOT)

    def test_changed_helper_or_upstream_bytes_refuse(self):
        for path in [ROOT / 'scripts/ghc_testsuite_target_wrapper.py',
                     run.PINNED_SOURCE / 'testsuite/driver/runtests.py',
                     run.PINNED_SOURCE / 'testsuite/tests/codeGen/should_run/all.T']:
            with self.subTest(path=path), self.assertRaises(run.Refused):
                self.setup_plan(sha_changes={str(path): '0' * 64})

    def test_option_or_path_as_selected_name_refuses(self):
        for name in ['../cgrun003', '/cgrun003', 'x y', 'x\ny', '--way=ghci', '']:
            with self.subTest(name=name), self.assertRaises(run.Refused):
                self.setup_plan('--only=' + name)

    def test_argparse_rejects_unowned_directory_way_and_escape(self):
        for args in [('--directory', 'codeGen'), ('--way', 'ghci'), ('--ghc-arg=-v0',)]:
            with self.subTest(args=args), redirect_stderr(io.StringIO()), self.assertRaises(SystemExit) as error:
                self.arguments(*args)
            self.assertEqual(error.exception.code, 2)

    def test_canonical_paths_reject_unsafe_and_symlink(self):
        for raw in ['', 'relative', '/a\nb', '/a"b', '/a\\b', '/a\0b']:
            with self.subTest(raw=raw), self.assertRaises(run.Refused):
                run.canonical_path(raw, 'test')
        with patch.object(Path, 'resolve', return_value=Path('/real')), self.assertRaises(run.Refused):
            run.canonical_path('/alias', 'test')

    def test_work_must_be_empty_private_and_owned(self):
        with patch.object(run, 'canonical_path', return_value=WORK), patch.object(run.os, 'geteuid', return_value=123):
            for mode, owner, entries in [(stat.S_IFDIR | 0o755, 123, []),
                                         (stat.S_IFDIR | 0o700, 124, []),
                                         (stat.S_IFDIR | 0o700, 123, [Path('old-evidence')]),
                                         (stat.S_IFREG | 0o600, 123, [])]:
                with self.subTest(mode=mode, owner=owner, entries=entries), \
                        patch.object(Path, 'stat', return_value=SimpleNamespace(st_mode=mode, st_uid=owner)), \
                        patch.object(Path, 'iterdir', return_value=iter(entries)), self.assertRaises(run.Refused):
                    run.owned_empty_work(str(WORK))
            with patch.object(Path, 'stat', return_value=SimpleNamespace(st_mode=stat.S_IFDIR | 0o700, st_uid=123)), \
                    patch.object(Path, 'iterdir', return_value=iter([])):
                self.assertEqual(run.owned_empty_work(str(WORK)), WORK)

    def test_work_root_rejects_upstream_shell_and_format_syntax(self):
        for raw in ['/owned/$(id)', '/owned/`id`', '/owned/$HOME', '/owned/{field}',
                    "/owned/'quoted'", '/owned/a"b', '/owned/a\\b', '/owned/a\tb',
                    '/owned/a\nb', '/owned/a\x7fb', '/owned/é']:
            with self.subTest(raw=raw), patch.object(run, 'canonical_path') as canonical, \
                    self.assertRaises(run.Refused):
                run.owned_empty_work(raw)
            canonical.assert_not_called()
        spaced = Path('/owned/test path_1.2+3-4')
        with patch.object(run, 'canonical_path', return_value=spaced), \
                patch.object(run.os, 'geteuid', return_value=123), \
                patch.object(Path, 'stat', return_value=SimpleNamespace(st_mode=stat.S_IFDIR | 0o700, st_uid=123)), \
                patch.object(Path, 'iterdir', return_value=iter([])):
            self.assertEqual(run.owned_empty_work(str(spaced)), spaced)

    def test_profile_cannot_live_in_writable_outputs(self):
        with patch.object(run, 'canonical_path', return_value=WORK / 'runtime.sb'), \
                patch.object(Path, 'is_file', return_value=True), patch.object(run.os, 'geteuid', return_value=123), \
                patch.object(Path, 'stat', return_value=SimpleNamespace(st_uid=123)), self.assertRaises(run.Refused):
            run.bound_profile(str(WORK / 'runtime.sb'), 'profile', WORK)

    def test_materialize_exclusive_owned_paths_and_request(self):
        plan, _, _, _ = self.setup_plan()
        opened = []
        def fake_open(path, mode, **_kwargs):
            handle = MagicMock()
            handle.__enter__.return_value = handle
            opened.append((path, mode, handle))
            return handle
        with patch.object(run, 'owned_empty_work', return_value=WORK) as empty, \
                patch.object(Path, 'mkdir', autospec=True) as mkdir, \
                patch.object(Path, 'symlink_to', autospec=True) as symlink, \
                patch.object(Path, 'chmod', autospec=True) as chmod, \
                patch.object(Path, 'open', autospec=True, side_effect=fake_open):
            run.materialize(plan)
        empty.assert_called_once_with(str(WORK))
        self.assertEqual(mkdir.call_args_list, [call(WORK / 'discovery', mode=0o700),
                                              call(WORK / 'tmp', mode=0o700), call(WORK / 'home', mode=0o700)])
        symlink.assert_called_once_with(WORK / 'discovery/cases', plan.source, target_is_directory=True)
        chmod.assert_called_once_with(WORK / 'timeout', 0o700)
        self.assertEqual([(p, m) for p, m, _ in opened], [(WORK / 'timeout', 'xb'), (WORK / 'run-request.json', 'x')])
        opened[0][2].write.assert_called_once_with(plan.timeout)
        request = ''.join(c.args[0] for c in opened[1][2].write.call_args_list)
        self.assertIn('"request_only_not_outcome": true', request)
        self.assertIn('"adapter_default_optimization": "-O0"', request)
        self.assertIn('actual argv authoritative', request)
        self.assertIn('source_fingerprint_sha256', request)
        self.assertIn('implementation_commit', request)
        self.assertIn('attempt_started_at_utc', request)
        self.assertIn('upstream_all_t_sha256', request)
        self.assertNotIn('normal/O0', request)
        self.assertNotIn('expected_passes', request)

    def test_refusal_precedes_any_setup_or_exec(self):
        with patch.object(run, 'plan_run', side_effect=run.Refused('missing qualified profile')), \
                patch.object(run, 'materialize') as materialize, patch.object(run.os, 'execve') as execute, \
                redirect_stderr(io.StringIO()) as diagnostics:
            self.assertEqual(run.main(['--work-root', str(WORK)], ENV), 2)
        materialize.assert_not_called()
        execute.assert_not_called()
        self.assertIn('SETUP REFUSED', diagnostics.getvalue())

    def test_exec_preserves_exact_argv_environment_and_status_boundary(self):
        class Replaced(BaseException):
            pass
        plan, _, _, _ = self.setup_plan()
        with patch.object(run, 'plan_run', return_value=plan), patch.object(run, 'materialize') as materialize, \
                patch.object(run.os, 'chdir') as chdir, patch.object(run.os, 'execve', side_effect=Replaced) as execute:
            with self.assertRaises(Replaced):
                run.main(['--work-root', str(WORK)], ENV)
        materialize.assert_called_once_with(plan)
        chdir.assert_called_once_with(plan.discovery)
        execute.assert_called_once_with(str(run.PINNED_PYTHON), list(plan.argv), plan.env)

    def test_pinned_timeout_and_case_are_original_readonly_inputs(self):
        for relative, expected in run.UPSTREAM.items():
            self.assertEqual(run.sha_file(run.PINNED_SOURCE / relative), expected)
        case = run.PINNED_SOURCE / 'testsuite/tests/codeGen/should_run/cgrun003'
        self.assertEqual(run.sha_file(case.with_suffix('.hs')),
                         '834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e')
        self.assertEqual(case.with_suffix('.stdout').read_bytes(), b'42\n')


if __name__ == '__main__':
    unittest.main()
