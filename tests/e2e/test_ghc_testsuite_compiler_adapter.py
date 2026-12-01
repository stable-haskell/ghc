# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pure adapter/config controls; no compiler, official harness or JAR runs.

The installed files below are in-memory test doubles, never qualification
receipts. O2's real milestone is original NonNativeSwitch(normal, -O2), with
the qualified native compiler cohort, fresh source and actual target JAR.
"""
from __future__ import annotations

import ast
import copy
import hashlib
import importlib.util
import io
import json
import os
import shlex
import sys
import unittest
from contextlib import redirect_stderr, redirect_stdout
from itertools import product
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / 'scripts'
sys.path.insert(0, str(SCRIPTS))
SPEC = importlib.util.spec_from_file_location('ghc_testsuite_adapter_controls',
                                           SCRIPTS / 'ghc_testsuite_compiler_adapter.py')
assert SPEC is not None and SPEC.loader is not None
adapter = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = adapter
SPEC.loader.exec_module(adapter)
CONFIG = ROOT / 'tests/ghc-testsuite/jvm-normal-config.py'


class AdapterTest(unittest.TestCase):
    def setUp(self):
        self.prefix = Path('/__jvm_harness_memory__/installed resources')
        self.compiler = self.prefix / 'bin' / adapter.COMPILER_NAME
        self.frontend = self.prefix / 'libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend'
        self.index = self.prefix / 'share/ghc-jvm/bootlib.index.json'
        self.consumer = self.index.with_name('bootlib.consumer.json')
        self.jdk = Path('/__jvm_harness_memory__/jdk25')
        self.jdk_record = self.prefix / 'libexec/ghc-jvm/jdk-home.txt'
        self.profile = Path('/__jvm_harness_memory__/compiler.sb')
        self.files = {
            str(self.compiler): b'\xcf\xfa\xed\xfe' + b'test native bytes',
            str(self.frontend): b'test frontend bytes',
            str(self.jdk_record): (str(self.jdk) + '\n').encode(),
            str(self.jdk / 'release'): b'JAVA_VERSION="25.0.3"\nOS_ARCH="aarch64"\n',
            str(self.jdk / 'bin/java'): b'test java bytes',
            str(self.profile): b'(version 1)\n(deny default)\n',
        }
        self.boot = {'schema': 1, 'profile': {
            'ghc_version': '9.14', 'jstg_abi': 'jstg-2.2-draft',
            'ghc_src': str(adapter.PINNED_SOURCE),
            'frontend_sha256': hashlib.sha256(self.files[str(self.frontend)]).hexdigest()},
            'docs': [{'path': 'docs/Prelude.jstg.json', 'sha256': 'a' * 64}]}
        self.set_index(self.boot)
        self.env = {adapter.COMPILER_ENV: str(self.compiler),
                    adapter.PROFILE_ENV: str(self.profile)}
        original_open, original_resolve, original_file = Path.open, Path.resolve, Path.is_file
        original_lstat = Path.lstat

        def memory(path):
            return str(path).startswith('/__jvm_harness_memory__/')

        def opened(path, mode='r', *args, **kwargs):
            if not memory(path):
                return original_open(path, mode, *args, **kwargs)
            if mode != 'rb':
                raise AssertionError('test doubles permit reads only')
            if str(path) not in self.files:
                raise FileNotFoundError(str(path))
            return io.BytesIO(self.files[str(path)])

        def lstatted(path, *args, **kwargs):
            if not memory(path):
                return original_lstat(path, *args, **kwargs)
            if str(path) not in self.files:
                raise FileNotFoundError(str(path))
            return SimpleNamespace()

        patches = [mock.patch.object(Path, 'open', opened),
                   mock.patch.object(Path, 'lstat', lstatted),
                   mock.patch.object(Path, 'resolve', lambda p, strict=False:
                                     p if memory(p) else original_resolve(p, strict=strict)),
                   mock.patch.object(Path, 'is_file', lambda p:
                                     str(p) in self.files if memory(p) else original_file(p)),
                   mock.patch.object(os, 'access', side_effect=lambda p, mode: str(p) in self.files)]
        for patch in patches:
            patch.start()
            self.addCleanup(patch.stop)

    def set_index(self, value):
        self.files[str(self.index)] = json.dumps(value).encode()

    def bridge(self):
        boot = copy.deepcopy(self.boot)
        boot['profile']['frontend_sha256'] = 'b' * 64  # preserved old producer
        boot['docs'].append({'path': 'docs/Other.jstg.json', 'sha256': 'c' * 64})
        self.set_index(boot)
        record = {'schema': 1, 'producer': {
            'frontend_sha256': boot['profile']['frontend_sha256'],
            'index_sha256': hashlib.sha256(self.files[str(self.index)]).hexdigest()},
            'consumer': {'frontend_sha256': self.boot['profile']['frontend_sha256']},
            'profile': {'ghc_version': '9.14', 'jstg_abi': 'jstg-2.2-draft'},
            'docs': copy.deepcopy(boot['docs']),
            'validation': {'tool': 'jstg2', 'result': 'accepted', 'docs_validated': 2}}
        self.set_consumer(record)
        return record

    def set_consumer(self, record):
        self.files[str(self.consumer)] = json.dumps(record).encode()

    def invoke(self, args, env=None):
        stdout, stderr = io.StringIO(), io.StringIO()
        with redirect_stdout(stdout), redirect_stderr(stderr), \
                mock.patch.object(os, 'execve') as execute, \
                mock.patch.object(adapter, 'restore_python_signals') as restore:
            rc = adapter.main(args, self.env if env is None else env)
        restore.assert_not_called()  # every invocation here is a query or refusal
        return rc, stdout.getvalue(), stderr.getvalue(), execute

    def namespace(self):
        return {'config': SimpleNamespace(speed=1, unregisterised=False),
                '__name__': 'test_config'}

    def test_target_binding_has_no_host_or_ambient_java_fallback(self):
        env = dict(self.env, JAVA_HOME='/wrong/jdk', GHC_JVM_HOME='/wrong/prefix')
        target = adapter.load_target(env)
        self.assertEqual((target.compiler, target.prefix, target.java_home),
                         (self.compiler, self.prefix, self.jdk))
        self.assertEqual((target.ghc_version, target.java_version), ('9.14', '25.0.3'))
        self.assertEqual(target.compiler_sha256, hashlib.sha256(self.files[str(self.compiler)]).hexdigest())
        self.assertEqual(target.index_sha256, hashlib.sha256(self.files[str(self.index)]).hexdigest())

    def test_missing_relative_wrong_named_or_non_native_compiler_refuses(self):
        for path in ('', 'bin/jvm-unknown-java25-ghc', '/x/bin/ghc', '/x/other/' + adapter.COMPILER_NAME):
            with self.subTest(path=path), self.assertRaises(adapter.AdapterError):
                adapter.load_target({adapter.COMPILER_ENV: path})
        self.files[str(self.compiler)] = b'#!/python\nlegacy compiler'
        with self.assertRaisesRegex(adapter.AdapterError, 'native executable'):
            adapter.load_target(self.env)
        with mock.patch.object(os, 'access', return_value=False):
            with self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)

    def test_schema_and_source_profile_mutations_refuse(self):
        for field, value in (('ghc_version', '9.12'), ('jstg_abi', 'jstg-2'),
                             ('ghc_src', '/different/pinned/source')):
            changed = copy.deepcopy(self.boot)
            changed['profile'][field] = value
            self.set_index(changed)
            with self.subTest(field=field), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)
        for schema in (True, 0, 2, '1'):
            self.set_index(dict(self.boot, schema=schema))
            with self.subTest(schema=schema), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)

    def test_frontend_binding_and_nonempty_docs_required(self):
        for value in ('0' * 64, 'A' * 64, False):
            changed = copy.deepcopy(self.boot)
            changed['profile']['frontend_sha256'] = value
            self.set_index(changed)
            with self.subTest(hash=value), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)
        self.set_index(dict(self.boot, docs=[]))
        with self.assertRaises(adapter.AdapterError):
            adapter.load_target(self.env)

    def test_consumer_bridge_binds_preserved_index_and_serving_frontend_without_exec(self):
        record = self.bridge()
        # Match native relative/absolute lexical row normalization after relocation.
        record['docs'][0]['path'] = str(self.index.parent / 'docs/./Prelude.jstg.json')
        # Receipt annotations are native-compatible metadata, never validation proof.
        record['validation'].update(reuse='validation-receipt', receipt_sha256='d' * 64)
        self.set_consumer(record)
        rc, stdout, stderr, execute = self.invoke(['--info'])
        self.assertEqual((rc, stderr), (0, ''))
        self.assertIn(hashlib.sha256(self.files[str(self.index)]).hexdigest(), stdout)
        self.assertEqual(json.loads(self.files[str(self.index)])['profile']['frontend_sha256'], 'b' * 64)
        execute.assert_not_called()

    def test_consumer_bridge_refuses_each_mismatched_live_binding(self):
        good = self.bridge()
        changes = [(['producer', 'frontend_sha256'], 'e' * 64),
                   (['producer', 'index_sha256'], 'e' * 64),
                   (['consumer', 'frontend_sha256'], 'e' * 64),
                   (['profile', 'ghc_version'], '9.12'),
                   (['profile', 'jstg_abi'], 'jstg-2'),
                   (['docs', 0, 'path'], 'docs/Wrong.jstg.json'),
                   (['docs', 0, 'sha256'], 'e' * 64)]
        for keys, value in changes:
            changed = copy.deepcopy(good)
            part = changed
            for key in keys[:-1]:
                part = part[key]
            part[keys[-1]] = value
            self.set_consumer(changed)
            with self.subTest(keys=keys), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)
        changed = copy.deepcopy(good)
        changed['docs'].reverse()
        self.set_consumer(changed)
        with self.assertRaisesRegex(adapter.AdapterError, 'bindings'):
            adapter.load_target(self.env)
        self.set_consumer(good)
        self.files[str(self.index)] += b'\n'  # parsed object unchanged, exact bytes differ
        with self.assertRaisesRegex(adapter.AdapterError, 'bindings'):
            adapter.load_target(self.env)

    def test_consumer_bridge_accepted_label_cannot_replace_actual_frontend_binding(self):
        self.bridge()
        self.files[str(self.frontend)] = b'a different serving frontend'
        with self.assertRaisesRegex(adapter.AdapterError, 'bindings'):
            adapter.load_target(self.env)

    def test_consumer_bridge_schema_sections_hashes_paths_and_declarations_refuse(self):
        good = self.bridge()
        changes = [(['schema'], True), (['schema'], 2), (['schema'], '1'),
                   (['extra'], 1), (['producer'], []), (['consumer'], None),
                   (['profile'], '9.14'), (['validation'], True), (['docs'], []),
                   (['docs'], [False]), (['docs', 0, 'path'], ''),
                   (['docs', 0, 'path'], 'docs/\0bad'),
                   (['docs', 0, 'sha256'], 'A' * 64),
                   (['producer', 'index_sha256'], False),
                   (['producer', 'frontend_sha256'], 'bad'),
                   (['consumer', 'frontend_sha256'], 'A' * 64),
                   (['validation', 'tool'], 'native'),
                   (['validation', 'result'], 'pending'),
                   (['validation', 'docs_validated'], True),
                   (['validation', 'docs_validated'], 2.0),
                   (['validation', 'docs_validated'], 1)]
        for keys, value in changes:
            changed = copy.deepcopy(good)
            part = changed
            for key in keys[:-1]:
                part = part[key]
            part[keys[-1]] = value
            self.set_consumer(changed)
            with self.subTest(keys=keys, value=value), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)

    def test_present_bad_consumer_refuses_even_for_matching_legacy_frontend(self):
        for raw in (b'{}', b'{"schema":1,"schema":1}', b'\xff', b'{"schema":NaN}',
                    b'x' * (adapter.MAX_METADATA + 1)):
            self.files[str(self.consumer)] = raw
            with self.subTest(size=len(raw)), self.assertRaises((adapter.AdapterError, UnicodeError)):
                adapter.load_target(self.env)

    def test_consumer_bridge_duplicate_nested_key_and_missing_fields_refuse(self):
        good = self.bridge()
        raw = json.dumps(good).replace('"consumer": {',
                                      '"consumer": {"frontend_sha256": "' + 'e' * 64 + '", ')
        self.files[str(self.consumer)] = raw.encode()
        with self.assertRaisesRegex(adapter.AdapterError, 'duplicate JSON key'):
            adapter.load_target(self.env)
        for keys in (['docs'], ['profile', 'jstg_abi'], ['producer', 'index_sha256'],
                     ['consumer', 'frontend_sha256'], ['validation', 'docs_validated']):
            changed = copy.deepcopy(good)
            part = changed
            for key in keys[:-1]:
                part = part[key]
            del part[keys[-1]]
            self.set_consumer(changed)
            with self.subTest(keys=keys), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)

    def test_consumer_record_only_genuine_absence_uses_legacy_binding(self):
        self.bridge()
        del self.files[str(self.consumer)]
        with self.assertRaisesRegex(adapter.AdapterError, 'frontend hash'):
            adapter.load_target(self.env)
        self.set_index(self.boot)
        with mock.patch.object(Path, 'lstat', return_value=SimpleNamespace()):
            # Present symlink whose read is ENOENT must not fall back to legacy.
            with self.assertRaises(FileNotFoundError):
                adapter.load_target(self.env)
        for error in (PermissionError('denied'), IsADirectoryError('directory')):
            with mock.patch.object(Path, 'lstat', side_effect=error):
                with self.subTest(error=error), self.assertRaises(type(error)):
                    adapter.load_target(self.env)

    def test_duplicate_invalid_utf8_and_oversize_metadata_refuse(self):
        for raw in (b'{"schema":1,"schema":1}', b'\xff', b'{"schema":NaN}',
                    b'x' * (adapter.MAX_METADATA + 1)):
            self.files[str(self.index)] = raw
            with self.subTest(size=len(raw)), self.assertRaises((adapter.AdapterError, UnicodeError)):
                adapter.load_target(self.env)

    def test_recorded_jdk_is_absolute_single_version_and_major25(self):
        for record in (b'', b'relative/jdk\n', b'/one\n/two'):
            self.files[str(self.jdk_record)] = record
            with self.subTest(record=record), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)
        self.files[str(self.jdk_record)] = str(self.jdk).encode()
        for release in (b'JAVA_VERSION="21.0.4"\n', b'JAVA_VERSION="125"\n',
                        b'JAVA_VERSION="25.0.3"\nJAVA_VERSION="25.0.3"\n', b'no version'):
            self.files[str(self.jdk / 'release')] = release
            with self.subTest(release=release), self.assertRaises(adapter.AdapterError):
                adapter.load_target(self.env)

    def test_queries_are_target_only_and_need_no_sandbox_profile(self):
        env = {adapter.COMPILER_ENV: str(self.compiler)}
        for option in ('--numeric-version', '--version', '--info'):
            rc, out, err, execute = self.invoke([option], env)
            self.assertEqual((rc, err), (0, ''))
            execute.assert_not_called()
            if option == '--numeric-version':
                self.assertEqual(out, '9.14\n')
            elif option == '--info':
                fields = dict(ast.literal_eval(out))
                self.assertEqual(fields['target platform string'], adapter.TARGET)
                self.assertEqual(fields['Have native code generator'], 'NO')
                self.assertNotIn('LibDir', fields)
                self.assertNotIn('Global Package DB', fields)
                self.assertNotIn('Host platform', fields)
            else:
                self.assertIn('matching frontend GHC 9.14', out)
                self.assertIn('initial normal/O0 recipe', out)

    def test_package_libdir_unknown_queries_never_proxy_host(self):
        for option in ('--print-libdir', '--print-global-package-db', '--supported-languages', '--bogus'):
            rc, out, err, execute = self.invoke([option])
            self.assertEqual((rc, out), (2, ''))
            self.assertIn('no host package/libdir fallback', err)
            execute.assert_not_called()

    def test_link_translation_preserves_output_order_source_and_per_test_opt(self):
        argv = ['--make', '-o', 'cgrun003', 'cgrun003.hs', '-O0', '-O1']
        self.assertEqual(adapter.compile_arguments(argv), argv[1:])
        self.assertEqual(adapter.compile_arguments(['-o', 'has space', 'Main.hs']),
                         ['-O0', '-o', 'has space', 'Main.hs'])

    def test_compile_only_lane_forwards_without_link_profile(self):
        # Batch 82 Slot 4c: upstream should_compile tests invoke
        # {{compiler}} -c src flags (testlib simple_build, non-link
        # branch). The exact token rides verbatim; the link profile
        # (exactly one .hs plus explicit -o) relaxes to the
        # compile-only profile (at least one .hs, -o optional), and
        # the harness -O0 default still applies exactly like link
        # mode. The installed CLI owns per-file compile-only
        # semantics; the adapter never drops or invents flags.
        self.assertEqual(adapter.compile_arguments(['-c', 'T11342a.hs']),
                         ['-O0', '-c', 'T11342a.hs'])
        self.assertEqual(
            adapter.compile_arguments(['-c', 'AutoDeriveTypeable.hs', '-O0']),
            ['-c', 'AutoDeriveTypeable.hs', '-O0'])
        self.assertEqual(
            adapter.compile_arguments(
                ['-c', 'BlockArguments.hs', '-O0', '-XBlockArguments']),
            ['-c', 'BlockArguments.hs', '-O0', '-XBlockArguments'])
        self.assertEqual(
            adapter.compile_arguments(['-c', 'T10518.hs', '-o', 'T10518.o']),
            ['-O0', '-c', 'T10518.hs', '-o', 'T10518.o'])
        self.assertEqual(
            adapter.compile_arguments(['-c', 'A.hs', 'B.hs', '-O1']),
            ['-c', 'A.hs', 'B.hs', '-O1'])
        # Batch 82 adapter mega-cluster: '-c Main' now rides as a
        # module target word (batch2 triad), so the non-source leg
        # uses a dotted file spelling instead.
        for args in (['-c'], ['-c', '-O0'], ['-c', '-o', 'out.o'],
                     ['-c', 'Main.hi', '-O0']):
            with self.subTest(args=args):
                rc, out, err, execute = self.invoke(args)
                self.assertEqual((rc, out), (2, ''))
                self.assertTrue(err)
                execute.assert_not_called()

    def test_exact_O2_preserves_every_optimization_order_and_repeat(self):
        for levels in product(('-O0', '-O1', '-O2'), repeat=3):
            args = ['--make', levels[0], '-o', 'NonNativeSwitch',
                    'NonNativeSwitch.hs', levels[1], '-v0', levels[2]]
            with self.subTest(levels=levels):
                self.assertEqual(adapter.compile_arguments(args), args[1:])
        for args in (['-O2', 'NonNativeSwitch.hs', '-o', 'NonNativeSwitch'],
                     ['NonNativeSwitch.hs', '-o', 'NonNativeSwitch', '-O2']):
            self.assertEqual(adapter.compile_arguments(args), args)
        self.assertEqual(adapter.compile_arguments(['Main.hs', '-o', 'program']),
                         ['-O0', 'Main.hs', '-o', 'program'])

    def test_O2_variants_and_missing_inputs_refuse_before_exec(self):
        # Batch 82 adapter mega-cluster: bare '-O' (GHC's documented
        # -O1 alias, driver compile rows) now rides, so it is covered
        # by the batch2 triad instead of this refusal pin.
        for option in ('-O3', '-O02', '-O20', '-O2=1', '-O2 ', '-O2\n',
                       '--opt-level=2', '-O2 -O0', '-O2\t-O0'):
            with self.subTest(option=option):
                rc, out, err, execute = self.invoke(['-o', 'prog', 'Main.hs', option])
                self.assertEqual((rc, out), (2, ''))
                self.assertIn('unsupported compiler flag', err)
                execute.assert_not_called()
        for args in (['-O2'], ['-O2', 'Main.hs'], ['-O2', '-o', 'prog'],
                     ['-O2', '-o', 'prog', 'Main.hs', 'Other.hs']):
            with self.subTest(args=args):
                rc, out, err, execute = self.invoke(args)
                self.assertEqual((rc, out), (2, ''))
                self.assertTrue(err)
                execute.assert_not_called()

    def test_O2_common_channels_and_original_per_test_flag_survive_shell_join(self):
        options = ['-O2', '-v0', '-dcore-lint', '-O0', '-dstg-lint',
                   '-O1', '-dcmm-lint', '-O2', '-dcore-lint']
        for channel in ('ghc_compiler_always_flags', 'TEST_HC_OPTS', 'EXTRA_HC_OPTS'):
            namespace, env = self.namespace(), dict(self.env)
            (namespace if channel == 'ghc_compiler_always_flags' else env)[channel] = shlex.join(options)
            adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py', env, [])
            config = namespace['config']
            # Keep testlib.simple_build's actual shell join and the original
            # all.T per-test -O2 after all common flags; no shell is executed.
            command = (config.compiler + ' -o NonNativeSwitch NonNativeSwitch.hs '
                       + ' '.join(config.compiler_always_flags) + ' -O2')
            args = shlex.split(command)[3:]
            self.assertEqual(args, ['-o', 'NonNativeSwitch', 'NonNativeSwitch.hs',
                                    '-O0', *options, '-O2'])
            self.assertEqual(adapter.compile_arguments(args), args)
        for token in ('-O2 -O0', '-O2\t-O1', '-O2;true'):
            namespace = self.namespace()
            namespace['ghc_compiler_always_flags'] = shlex.join([token])
            adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py', self.env, [])
            flags = shlex.split(' '.join(namespace['config'].compiler_always_flags))
            self.assertEqual(flags, ['-O0', token])
            with self.assertRaisesRegex(adapter.AdapterError, 'unsupported compiler flag'):
                adapter.compile_arguments(['Main.hs', '-o', 'program', *flags])

    def test_O2_reaches_exactly_one_sandbox_run_with_fixed_chrome_stripped(self):
        # Slot7 (job-0036/job-0074 ``should_fail`` stderr mismatches):
        # the testsuite seam runs (not execs) the bound compiler exactly
        # once so the fixed installed-CLI failure wrapper can be stripped
        # from stderr before the upstream driver golden-compare. Only
        # that chrome is removed: stdout is byte-verbatim, the raw
        # diagnostic and the exit code pass through 100% intact
        # (INV-TEST-003), and the CLI keeps its wrapper bytes on its own
        # lane (see test_native_cli_frontend_checks).
        args = ['-O0', '-v0', 'NonNativeSwitch.hs', '-o', 'NonNativeSwitch',
                '-dcore-lint', '-O2', '-dstg-lint', '-dcmm-lint', '-O2']
        proc = SimpleNamespace(returncode=1, stdout=b'Compiling NonNativeSwitch.hs\n',
                               stderr=(b'source-to-jar refused: frontend failed: '
                                       b'ProcExit 1\n--- stderr ---\n'
                                       b'NonNativeSwitch.hs: bad\n'))
        out, err = io.BytesIO(), io.BytesIO()
        with mock.patch.object(sys, 'stdout', SimpleNamespace(buffer=out)), \
                mock.patch.object(sys, 'stderr', SimpleNamespace(buffer=err)), \
                mock.patch.object(adapter, 'restore_python_signals') as restore, \
                mock.patch.object(adapter.subprocess, 'run',
                                  return_value=proc) as run:
            rc = adapter.main(args, self.env)
        self.assertEqual(rc, 1)
        restore.assert_called_once_with()
        run.assert_called_once()
        self.assertEqual(run.call_args.args[0],
                         [adapter.SANDBOX, '-f', str(self.profile),
                          str(self.compiler), *args])
        self.assertIs(run.call_args.kwargs['stdin'], sys.stdin)
        self.assertIs(run.call_args.kwargs['stdout'], adapter.subprocess.PIPE)
        self.assertIs(run.call_args.kwargs['stderr'], adapter.subprocess.PIPE)
        self.assertFalse(run.call_args.kwargs['check'])
        self.assertEqual(run.call_args.kwargs['env'],
                         adapter.compiler_environment(self.env, adapter.load_target(self.env)))
        self.assertEqual(out.getvalue(), b'Compiling NonNativeSwitch.hs\n')
        self.assertEqual(err.getvalue(), b'NonNativeSwitch.hs: bad\n')

    def test_exact_leased_installed_target_uses_one_direct_run(self):
        args = ['-O0', '-v0', 'cgrun003.hs', '-o', 'cgrun003', '-dcore-lint']
        env = dict(self.env, **{adapter.LEASE_ENV: '1',
                                adapter.INSTALLED_COMMAND_ENV: str(self.compiler)})
        proc = SimpleNamespace(returncode=0, stdout=b'Compiling cgrun003.hs\nLinking cgrun003\n',
                               stderr=b'')
        out, err = io.BytesIO(), io.BytesIO()
        with mock.patch.object(sys, 'stdout', SimpleNamespace(buffer=out)), \
                mock.patch.object(sys, 'stderr', SimpleNamespace(buffer=err)), \
                mock.patch.object(adapter, 'restore_python_signals') as restore, \
                mock.patch.object(adapter.subprocess, 'run',
                                  return_value=proc) as run:
            rc = adapter.main(args, env)
        self.assertEqual(rc, 0)
        restore.assert_called_once_with()
        run.assert_called_once()
        self.assertEqual(run.call_args.args[0], [str(self.compiler), *args])
        self.assertEqual(run.call_args.kwargs['env'],
                         adapter.compiler_environment(env, adapter.load_target(env)))
        # Clean stderr (no fixed wrapper) forwards byte-identically.
        self.assertEqual(out.getvalue(), b'Compiling cgrun003.hs\nLinking cgrun003\n')
        self.assertEqual(err.getvalue(), b'')

    def test_leased_route_refuses_malformed_marker_or_unbound_target_before_exec(self):
        for marker, configured in (("0", str(self.compiler)), ("true", str(self.compiler)),
                                   ("", str(self.compiler)), ("1", ""),
                                   ("1", "relative/compiler"),
                                   ("1", "/other/bin/" + adapter.COMPILER_NAME),
                                   ("1", str(self.compiler) + "\n")):
            env = dict(self.env, **{adapter.LEASE_ENV: marker,
                                    adapter.INSTALLED_COMMAND_ENV: configured})
            with self.subTest(marker=marker, configured=configured):
                rc, _out, err, execute = self.invoke(['-o', 'prog', 'Main.hs'], env)
                self.assertEqual(rc, 2)
                self.assertIn('ghc-testsuite compiler adapter:', err)
                execute.assert_not_called()

    def test_leased_route_still_requires_caller_bound_compiler_profile(self):
        env = dict(self.env, **{adapter.LEASE_ENV: '1',
                                adapter.INSTALLED_COMMAND_ENV: str(self.compiler),
                                adapter.PROFILE_ENV: '/__jvm_harness_memory__/missing.sb'})
        rc, _out, err, execute = self.invoke(['-o', 'prog', 'Main.hs'], env)
        self.assertEqual(rc, 2)
        self.assertIn('compiler sandbox profile is unavailable', err)
        execute.assert_not_called()

    def test_no_lease_preserves_single_sandbox_route_even_with_configured_target(self):
        args = ['-O0', 'Main.hs', '-o', 'prog']
        env = dict(self.env, **{adapter.INSTALLED_COMMAND_ENV: str(self.compiler)})
        proc = SimpleNamespace(returncode=0, stdout=b'', stderr=b'')
        out, err = io.BytesIO(), io.BytesIO()
        with mock.patch.object(sys, 'stdout', SimpleNamespace(buffer=out)), \
                mock.patch.object(sys, 'stderr', SimpleNamespace(buffer=err)), \
                mock.patch.object(adapter, 'restore_python_signals'), \
                mock.patch.object(adapter.subprocess, 'run',
                                  return_value=proc) as run:
            rc = adapter.main(args, env)
        self.assertEqual(rc, 0)
        run.assert_called_once()
        self.assertEqual(run.call_args.args[0],
                         [adapter.SANDBOX, '-f', str(self.profile),
                          str(self.compiler), *args])
        self.assertEqual((out.getvalue(), err.getvalue()), (b'', b''))

    def test_original_O2_source_action_and_golden_remain_upstream_owned(self):
        source = adapter.PINNED_SOURCE / 'testsuite/tests/primops/should_run'
        for name, expected in (
                ('NonNativeSwitch.hs', '509f2dafac2ca010aeb7cc61ab38a4b32e8429fc9b912a5ce81ce3ac567f0a03'),
                ('NonNativeSwitch.stdout', '73e484792cd59913f3a7f87c7165efa3cfddfbde18dc949b38c0ebe6e1e385c2'),
                ('all.T', 'fa26783a2e968ff3aaae431f99b5de9f9865863260ccb62461244526adccecac')):
            self.assertEqual(hashlib.sha256((source / name).read_bytes()).hexdigest(), expected)
        self.assertIn("test('NonNativeSwitch', normal, compile_and_run, ['-O2'])",
                      (source / 'all.T').read_text().splitlines())

    def test_exact_quiet_forwarding_preserves_order_repeats_and_default_opt(self):
        argv = ['-v0', '-O0', 'Main.hs', '-v0', '-o', 'program with spaces', '-O1', '-v0']
        self.assertEqual(adapter.compile_arguments(argv), argv)
        self.assertEqual(adapter.compile_arguments(['-v0', 'Main.hs', '-o', 'prog']),
                         ['-O0', '-v0', 'Main.hs', '-o', 'prog'])

    def test_quiet_run_is_literal_besides_fixed_chrome_strip(self):
        # Slot7: the seam adds no output of its own and bypasses no
        # profile; the only transformation is the fixed-chrome stderr
        # strip (here absent, so every byte is literal).
        args = ['-O0', '-v0', '-o', 'cgrun003', 'cgrun003.hs', '-v0']
        proc = SimpleNamespace(returncode=0, stdout=b'Compiling cgrun003.hs\n',
                               stderr=b'cgrun003.hs: all good\n')
        out, err = io.BytesIO(), io.BytesIO()
        with mock.patch.object(sys, 'stdout', SimpleNamespace(buffer=out)), \
                mock.patch.object(sys, 'stderr', SimpleNamespace(buffer=err)), \
                mock.patch.object(adapter, 'restore_python_signals') as restore, \
                mock.patch.object(adapter.subprocess, 'run',
                                  return_value=proc) as run:
            ordered = mock.Mock()
            ordered.attach_mock(restore, 'restore')
            ordered.attach_mock(run, 'run')
            rc = adapter.main(args, self.env)
        self.assertEqual(rc, 0)
        self.assertEqual([call[0] for call in ordered.mock_calls], ['restore', 'run'])
        self.assertEqual(run.call_args.args[0],
                         [adapter.SANDBOX, '-f', str(self.profile),
                          str(self.compiler), *args])
        self.assertEqual(out.getvalue(), b'Compiling cgrun003.hs\n')
        self.assertEqual(err.getvalue(), b'cgrun003.hs: all good\n')

    def test_qualified_quiet_flag_preserves_order_repeats_and_optimization_default(self):
        args = ['--make', '-v0', '-o', 'program', 'Main.hs', '-O1', '-v0', '-O0']
        self.assertEqual(adapter.compile_arguments(args), args[1:])
        self.assertEqual(adapter.compile_arguments(['-v0', 'Main.hs', '-o', 'program', '-v0']),
                         ['-O0', '-v0', 'Main.hs', '-o', 'program', '-v0'])

    def test_quiet_spelling_variants_refuse_without_exec_or_signal_restore(self):
        # Batch 82 adapter mega-cluster: exact '-v1' (driver multimod
        # rows) now rides, so it is covered by the batch2 triad.
        for option in ('-v', '-v00', '-v=0', '--quiet', '-v0 -O1'):
            with self.subTest(option=option):
                rc, out, err, execute = self.invoke(['-o', 'prog', 'Main.hs', option])
                self.assertEqual((rc, out), (2, ''))
                self.assertIn('unsupported compiler flag', err)
                execute.assert_not_called()

    def test_quiet_common_flags_preserve_every_channel_and_shell_token(self):
        options = ['-v0', '-dcore-lint', '-O1', '-dstg-lint', '-dcore-lint',
                   '-v0', '-dcmm-lint', '-O0']
        for channel in ('ghc_compiler_always_flags', 'TEST_HC_OPTS', 'EXTRA_HC_OPTS'):
            namespace, env = self.namespace(), dict(self.env)
            (namespace if channel == 'ghc_compiler_always_flags' else env)[channel] = shlex.join(options)
            adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py', env, [])
            flags = shlex.split(' '.join(namespace['config'].compiler_always_flags))
            self.assertEqual(flags, ['-O0', *options])
            self.assertEqual(adapter.compile_arguments(['Main.hs', '-o', 'program', *flags]),
                             ['Main.hs', '-o', 'program', *flags])

    def test_exact_lint_flags_preserve_order_repetition_and_optimization_default(self):
        options = ['-dstg-lint', '-dcore-lint', '-dcmm-lint', '-dstg-lint']
        args = ['--make', *options[:2], '-o', 'program', 'Main.hs', '-O1', *options[2:], '-v0']
        self.assertEqual(adapter.compile_arguments(args), args[1:])
        self.assertEqual(adapter.compile_arguments(['Main.hs', *options, '-o', 'program']),
                         ['-O0', 'Main.hs', *options, '-o', 'program'])

    def test_lint_spelling_variants_are_not_a_generic_ghc_argument_escape(self):
        # Batch 82 cluster 5 (test_pixel_adapter_batch5_triad)
        # forwards the evidenced '-ddump-simpl' (job-0100 singleton),
        # so it left this list; the sibling unbounded dumps and every
        # spelling variant still refuse.
        for option in ('-dcore-lint=yes', '-dstg-lint=1', '--dcmm-lint', '-dcmm-lint-all',
                       '-dcore-lint -dstg-lint', '-ddump-tc-trace', '-dasm-lint', '--ghc-arg'):
            with self.subTest(option=option):
                rc, out, err, execute = self.invoke(['Main.hs', '-o', 'program', option])
                self.assertEqual((rc, out), (2, ''))
                self.assertIn('unsupported compiler flag', err)
                execute.assert_not_called()

    def test_supplied_native_package_and_unknown_flags_refuse(self):
        # Batch 82 cluster 5 (test_pixel_adapter_batch5_triad)
        # forwards the upstream default TEST_HC_OPTS line verbatim
        # ('-rtsopts', '-no-user-package-db',
        # '-fshow-warning-groups', '-Werror=compat',
        # '-dno-debug-output', plus the rendering/dump siblings), so
        # those spellings left this list. Everything outside the
        # evidenced set still refuses.
        for option in ('-O3', '-package', '+RTS', '--home'):
            rc, out, err, execute = self.invoke(['-o', 'prog', 'Main.hs', option])
            self.assertEqual((rc, out), (2, ''))
            self.assertIn('unsupported', err)
            execute.assert_not_called()

    def test_only_exact_quiet_spelling_is_supported(self):
        # Batch 82 adapter mega-cluster: exact '-v1' now rides (batch2
        # triad); '-v0' stays the only other accepted verbosity.
        for option in ('-v', '-v00', '-v2', '-v0=1', '--v0', '-v0 ', '-v0 -O0'):
            with self.subTest(option=option):
                rc, out, err, execute = self.invoke(['-o', 'prog', 'Main.hs', option])
                self.assertEqual((rc, out), (2, ''))
                self.assertIn(f'unsupported compiler flag {option!r}', err)
                execute.assert_not_called()

    def test_malformed_or_multi_source_invocations_refuse(self):
        for args in ([], ['Main.hs'], ['-o'], ['-o', '', 'Main.hs'],
                     ['-o', 'a', 'Main.hs', 'Other.hs'], ['-o', 'a', '-o', 'b', 'Main.hs'],
                     ['-o', 'a', 'Main.lhs'], ['--make', '--make', '-o', 'a', 'Main.hs']):
            with self.subTest(args=args):
                rc, out, err, execute = self.invoke(args)
                self.assertEqual((rc, out), (2, ''))
                self.assertTrue(err)
                execute.assert_not_called()

    def test_missing_compiler_sandbox_fails_closed(self):
        for profile in ('', 'relative.sb', '/__jvm_harness_memory__/missing.sb'):
            rc, out, err, execute = self.invoke(['-v0', '-o', 'prog', 'Main.hs'],
                                              dict(self.env, **{adapter.PROFILE_ENV: profile}))
            self.assertEqual((rc, out), (2, ''))
            self.assertIn('profile', err.lower())
            self.assertNotIn('unsupported compiler flag', err)
            execute.assert_not_called()

    def test_run_is_single_sandbox_with_original_fds_status_and_chrome_only_filter(self):
        # Slot7: one sandboxed compiler run with the caller's original
        # fds/status semantics; stdout byte-verbatim, stderr with only
        # the fixed CLI wrapper stripped. Credential/loader/RTS
        # scrubbing is unchanged.
        env = dict(self.env, BENIGN_TEST_VALUE='kept', SSH_AUTH_SOCK='/private/agent',
                   OPENAI_API_KEY='not forwarded', NIX_CONFIG='not forwarded',
                   JAVA_TOOL_OPTIONS='not forwarded', GHCRTS='not forwarded',
                   DYLD_INSERT_LIBRARIES='not forwarded', JAVA_HOME='/ambient',
                   GHC_JVM_HOME='/ambient')
        proc = SimpleNamespace(returncode=2, stdout=b'',
                               stderr=(b'source-to-jar refused: frontend failed: '
                                       b'ProcExit 2\n--- stderr ---\n'
                                       b'cgrun003.hs: bad\n'))
        out, err = io.BytesIO(), io.BytesIO()
        with mock.patch.object(sys, 'stdout', SimpleNamespace(buffer=out)), \
                mock.patch.object(sys, 'stderr', SimpleNamespace(buffer=err)), \
                mock.patch.object(adapter, 'restore_python_signals') as restore, \
                mock.patch.object(adapter.subprocess, 'run',
                                  return_value=proc) as run:
            ordered = mock.Mock()
            ordered.attach_mock(restore, 'restore')
            ordered.attach_mock(run, 'run')
            rc = adapter.main(['-o', 'cgrun003', 'cgrun003.hs', '-O0'], env)
        self.assertEqual(rc, 2)
        self.assertEqual([call[0] for call in ordered.mock_calls], ['restore', 'run'])
        argv = run.call_args.args[0]
        child_env = run.call_args.kwargs['env']
        self.assertEqual(argv, ['/usr/bin/sandbox-exec', '-f', str(self.profile),
                                str(self.compiler), '-o', 'cgrun003', 'cgrun003.hs', '-O0'])
        self.assertEqual(out.getvalue(), b'')
        self.assertEqual(err.getvalue(), b'cgrun003.hs: bad\n')
        self.assertEqual(child_env['BENIGN_TEST_VALUE'], 'kept')
        self.assertEqual(child_env['JAVA_HOME'], str(self.jdk))
        self.assertEqual(child_env['GHC_JVM_HOME'], str(self.prefix))
        self.assertEqual(child_env['GHC_ENVIRONMENT'], '-')
        for key in ('SSH_AUTH_SOCK', 'OPENAI_API_KEY', 'NIX_CONFIG', 'JAVA_TOOL_OPTIONS',
                    'GHCRTS', 'DYLD_INSERT_LIBRARIES', adapter.COMPILER_ENV, adapter.PROFILE_ENV):
            self.assertNotIn(key, child_env)

    def test_run_error_is_refusal_not_success(self):
        # A failed compiler launch (missing sandbox route, denied
        # exec) is an adapter refusal (rc 2), never a pass.
        err = io.StringIO()
        with redirect_stderr(err), mock.patch.object(adapter, 'restore_python_signals'), \
                mock.patch.object(adapter.subprocess, 'run',
                                  side_effect=OSError('run refused')):
            self.assertEqual(adapter.main(['-o', 'prog', 'Main.hs'], self.env), 2)
        self.assertIn('ghc-testsuite compiler adapter:', err.getvalue())

    def test_qualified_options_reach_one_sandbox_run_with_chrome_only_strip(self):
        # Slot7: repeated lint/verbosity spellings ride verbatim in one
        # sandboxed run; clean compiler output forwards byte-identical
        # (no wrapper present, so the strip is the identity).
        args = ['-v0', '-dcore-lint', 'Main.hs', '-o', 'program', '-dstg-lint',
                '-dcmm-lint', '-dcore-lint', '-v0']
        proc = SimpleNamespace(returncode=0, stdout=b'dump\n', stderr=b'')
        out, err = io.BytesIO(), io.BytesIO()
        with mock.patch.object(sys, 'stdout', SimpleNamespace(buffer=out)), \
                mock.patch.object(sys, 'stderr', SimpleNamespace(buffer=err)), \
                mock.patch.object(adapter, 'restore_python_signals') as restore, \
                mock.patch.object(adapter.subprocess, 'run',
                                  return_value=proc) as run:
            rc = adapter.main(args, self.env)
        self.assertEqual(rc, 0)
        restore.assert_called_once_with()
        run.assert_called_once()
        self.assertEqual(run.call_args.args[0],
                         [adapter.SANDBOX, '-f', str(self.profile),
                          str(self.compiler), '-O0', *args])
        self.assertEqual(out.getvalue(), b'dump\n')
        self.assertEqual(err.getvalue(), b'')

    def test_restore_only_python_ignored_signal_cases_without_real_signal_changes(self):
        with mock.patch.object(adapter.signal, 'SIGXFZ', 10001, create=True), \
                mock.patch.object(adapter.signal, 'getsignal', return_value=adapter.signal.SIG_IGN), \
                mock.patch.object(adapter.signal, 'signal') as reset:
            adapter.restore_python_signals()
            self.assertEqual(reset.call_args_list, [
                mock.call(getattr(adapter.signal, name), adapter.signal.SIG_DFL)
                for name in ('SIGPIPE', 'SIGXFZ', 'SIGXFSZ')])

    def test_restore_preserves_default_and_caller_custom_handlers(self):
        for handler in (adapter.signal.SIG_DFL, lambda signum, frame: None):
            with self.subTest(handler=handler), \
                    mock.patch.object(adapter.signal, 'getsignal', return_value=handler), \
                    mock.patch.object(adapter.signal, 'signal') as reset:
                adapter.restore_python_signals()
                reset.assert_not_called()

    def test_registry_credentials_and_case_insensitive_vm_loader_injection_are_removed(self):
        target = adapter.load_target(self.env)
        names = ('NPM_TOKEN', 'CARGO_REGISTRY_TOKEN', 'CARGO_REGISTRIES_PRIVATE_TOKEN',
                 'cargo_registries_private_token', 'nix_config', 'NIX_REMOTE',
                 'JAVA_OPTIONS', 'java_options', 'JDK_ALTERNATE_VM', 'JRE_HOME',
                 '_JAVA_SR_SIGNUM', '_JAVA_LAUNCHER_DEBUG', 'LD_AUDIT', 'LD_DEBUG',
                 'LD_PROFILE', 'ld_library_path', 'ld_preload', 'dyld_insert_libraries')
        env = {name: 'must-not-reach-compiler' for name in names}
        env.update(BENIGN_TEST_VALUE='preserved', TEST_HC_OPTS='-O0', LANG='C.UTF-8')
        clean = adapter.compiler_environment(env, target)
        self.assertEqual({name for name in names if name in clean}, set())
        self.assertEqual(clean['BENIGN_TEST_VALUE'], 'preserved')
        self.assertEqual(clean['TEST_HC_OPTS'], '-O0')
        self.assertEqual(clean['LANG'], 'C.UTF-8')
        self.assertEqual((clean['GHC_JVM_HOME'], clean['JAVA_HOME'], clean['GHC_ENVIRONMENT']),
                         (str(self.prefix), str(self.jdk), '-'))

    def test_config_is_normal_cross_target_and_never_probes_host(self):
        namespace = self.namespace()
        adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py',
                                  self.env, ['runtests.py', '--way=normal'])
        config = namespace['config']
        self.assertEqual((config.platform, config.arch, config.os, config.wordsize),
                         (adapter.TARGET, 'jvm', 'java', '64'))
        self.assertTrue(config.cross)
        self.assertFalse(config.local)
        self.assertEqual(config.compiler_always_flags, ['-O0'])
        self.assertEqual((config.compile_ways, config.run_ways, config.cmdline_ways),
                         (['normal'], ['normal'], ['normal']))
        self.assertIs(namespace['get_compiler_info'](), config)
        self.assertEqual(namespace['prof_ways'], ['prof', 'profdyn', 'profdyn_no_auto', 'prof_no_auto', 'profasm',
                                                'profthreaded', 'prof_hc_hb', 'prof_hb', 'prof_hd',
                                                'prof_hy', 'prof_hr', 'profllvm', 'profoptllvm',
                                                'profthreadedllvm', 'ghci-ext-prof', 'nonmoving_prof',
                                                'nonmoving_thr_prof'])
        for field in ('have_ncg', 'have_interp', 'have_dynamic', 'have_profiling',
                      'target_has_smp', 'ghc_has_smp', 'have_RTS_linker', 'have_llvm'):
            self.assertFalse(getattr(config, field), field)

    def test_config_preserves_all_supplied_common_flags_for_forward_or_refusal(self):
        # Batch 82 cluster 5 (test_pixel_adapter_batch5_triad)
        # forwards '-rtsopts' (upstream default TEST_HC_OPTS), so the
        # still-refused example here is '-O3': configure_harness
        # passes every supplied token through, and compile_arguments
        # refuses exactly the out-of-contract ones.
        for channel in ('ghc_compiler_always_flags', 'TEST_HC_OPTS', 'EXTRA_HC_OPTS'):
            namespace, env = self.namespace(), dict(self.env)
            options = '-dcore-lint -O1 -O0 -O1 -O3'
            (namespace if channel == 'ghc_compiler_always_flags' else env)[channel] = options
            adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py', env, [])
            flags = namespace['config'].compiler_always_flags
            self.assertEqual(flags, ['-O0', '-dcore-lint', '-O1', '-O0', '-O1', '-O3'])
            with self.assertRaisesRegex(adapter.AdapterError, '-O3'):
                adapter.compile_arguments(['-o', 'prog', 'Main.hs', *flags])

    def test_common_quiet_flags_reach_native_in_order_once_with_default_opt(self):
        for channel in ('ghc_compiler_always_flags', 'TEST_HC_OPTS', 'EXTRA_HC_OPTS'):
            namespace, env = self.namespace(), dict(self.env)
            (namespace if channel == 'ghc_compiler_always_flags' else env)[channel] = '-v0 -O1 -v0'
            adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py', env, [])
            flags = shlex.split(' '.join(namespace['config'].compiler_always_flags))
            self.assertEqual(flags, ['-O0', '-v0', '-O1', '-v0'])
            argv = ['-o', 'prog', 'Main.hs', *flags]
            self.assertEqual(adapter.compile_arguments(argv), argv)

    def test_ambiguous_expanded_common_flags_refuse_instead_of_guessing(self):
        for values in (('-O1', '-O1', ''), ('-O1', '', '-O1'), ('', '-O1', '-O1')):
            namespace = self.namespace()
            namespace['ghc_compiler_always_flags'] = values[0]
            env = dict(self.env, TEST_HC_OPTS=values[1], EXTRA_HC_OPTS=values[2])
            with self.subTest(values=values), self.assertRaisesRegex(adapter.AdapterError, 'ambiguous'):
                adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py', env, [])

    def test_upstream_shell_join_preserves_single_supplied_tokens_and_refuses_them(self):
        for token in ('-O1 -O0', '-O1\t-O0', "-O1 ' -O0", '-O1;true', '-v0 -O0'):
            namespace = self.namespace()
            namespace['ghc_compiler_always_flags'] = shlex.join([token])
            adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py', self.env, [])
            config = namespace['config']
            # Exact testlib.simple_build boundary: ' '.join(common flags),
            # then shell argv. No shell or subprocess is actually executed.
            command = (config.compiler + ' -o cgrun003 cgrun003.hs '
                       + ' '.join(config.compiler_always_flags) + ' -O1')
            words = shlex.split(command)
            self.assertEqual(words[3:], ['-o', 'cgrun003', 'cgrun003.hs', '-O0', token, '-O1'])
            with self.assertRaisesRegex(adapter.AdapterError, 'unsupported compiler flag'):
                adapter.compile_arguments(words[3:])

    def test_explicit_other_ways_and_invalid_common_flags_refuse(self):
        for argv in (['--way=optasm'], ['--way', 'ghci'], ['--way']):
            with self.subTest(argv=argv), self.assertRaises(adapter.AdapterError):
                adapter.configure_harness(self.namespace(), SCRIPTS / 'ghc_testsuite_compiler_adapter.py',
                                          self.env, argv)
        namespace = self.namespace()
        namespace['ghc_compiler_always_flags'] = ['-O0']
        with self.assertRaises(adapter.AdapterError):
            adapter.configure_harness(namespace, SCRIPTS / 'ghc_testsuite_compiler_adapter.py', self.env, [])

    def test_config_file_loads_own_tree_despite_runtests_dunder_file(self):
        for arguments in (['--config-file', str(CONFIG)], ['--config-file=' + str(CONFIG)]):
            namespace = self.namespace()
            namespace['__file__'] = str(adapter.PINNED_SOURCE / 'testsuite/driver/runtests.py')
            with mock.patch.dict(os.environ, self.env, clear=True), \
                    mock.patch.object(sys, 'argv', ['runtests.py', *arguments]):
                exec(compile(CONFIG.read_bytes(), str(CONFIG), 'exec'), namespace)
            self.assertIn(str(SCRIPTS / 'ghc_testsuite_compiler_adapter.py'),
                          namespace['config'].compiler)
            self.assertEqual(namespace['config'].compiler_always_flags, ['-O0'])

    def test_original_first_case_and_upstream_configuration_binding(self):
        source = adapter.PINNED_SOURCE / 'testsuite/tests/codeGen/should_run'
        self.assertEqual(hashlib.sha256((source / 'cgrun003.hs').read_bytes()).hexdigest(),
                         '834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e')
        self.assertEqual((source / 'cgrun003.stdout').read_bytes(), b'42\n')
        self.assertEqual((source / 'all.T').read_text().splitlines()[6],
                         "test('cgrun003', normal, compile_and_run, [''])")
        raw = (adapter.PINNED_SOURCE / 'testsuite/config/ghc').read_bytes()
        self.assertEqual(hashlib.sha256(raw).hexdigest(), adapter.GHC_CONFIG_SHA256)

    def test_maintained_runner_binds_exact_adapter_and_unchanged_siblings(self):
        module = ast.parse((SCRIPTS / 'ghc_testsuite_run.py').read_text())
        helpers = next(ast.literal_eval(node.value) for node in module.body
                       if isinstance(node, ast.Assign)
                       and any(isinstance(target, ast.Name) and target.id == 'HELPERS'
                               for target in node.targets))
        self.assertEqual(helpers['scripts/ghc_testsuite_compiler_adapter.py'],
                         hashlib.sha256(Path(adapter.__file__).read_bytes()).hexdigest())
        # Batch 67 Slot 12 (commit 3dca184a2) legitimately extended the
        # wrapper with the cross-native ELF/PE + emulator route
        # (detect_target_kind, qemu/wine dispatch, fail-closed
        # GHC_TARGET_EMULATOR); the file at HEAD equals that
        # commit's blob, so this pin follows it. The older
        # 56b8a39a.../14afcca0... bindings predate that change.
        self.assertEqual(helpers['scripts/ghc_testsuite_target_wrapper.py'],
                         'f63fcf5e09699b5323067faddc6b23c34df3defc76b8b7c59e4bb6a7ea34c706')
        self.assertEqual(helpers['tests/ghc-testsuite/jvm-normal-config.py'],
                         hashlib.sha256(CONFIG.read_bytes()).hexdigest())


if __name__ == '__main__':
    unittest.main()
