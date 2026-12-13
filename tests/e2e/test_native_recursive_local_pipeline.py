#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned upstream local-list/list-comprehension source controls.

These tests verify maintained source, golden and action bindings only. They do
not launch GHC/JVM or turn a recorded compiler refusal into an acceptance.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
from pathlib import Path
import sys
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]
UPSTREAM_ROOT = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source')
UPSTREAM_TESTS = UPSTREAM_ROOT / 'testsuite'
LICENSE_SHA256 = 'e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1'
ALL_T_SHA256 = '27a623581b97cc2a8650293127ee76db78629b575c25d25b7a207b1e252b5352'
CASES = {
    'cgrun008': {
        'source': 'f6aa07adc44bb83acfdec15e831d42b9297890cf288ba486a706083512b67db9',
        'stdout': 'a1fb50e6c86fae1679ef3351296fd6713411a08cf8dd1790a4fd05fae8688164',
        'official_status': 'COMPILE_FAILURE',
    },
    'cgrun009': {
        'source': 'd812655ef46c6bdd17bce56eed277f037a627d2abd2995e7dd3abee9ae2cffcf',
        'stdout': 'f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06',
        'official_status': 'NOT_RUN',
    },
}
FRONTEND_SHA256 = '2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5'
CAPTURE_PROFILE_SHA256 = 'cb25088d1bb6437db086ec7e1d270bac651225159dedc1c9c7854559476e3ac4'
FRONTEND_TOOLS_SHA256 = '89ca76ca73f4ffc1398d1a84d6b314de906bc3a9e3d639c3bc5aad2fe9bdaa73'
CAPTURE_RESULT_SHA256 = {
    'cgrun008': '8878125e7f3750a0852231d16df14b1df80f59c6ece2e68c216cd6da4b07610f',
    'cgrun009': 'f0b4f46059dfbea75295f5f3c4d71adbeb2ad6ca2441686344ef1dc3b30e1820',
}
CAPTURE_INPUTS_SHA256 = {
    'cgrun008': 'c0d1a9b59ed720e564ebd83c5b7735fe0ab30648f19c4e92903333a86c671f77',
    'cgrun009': '5c5eafb145f1f4e728529c3c68595319bb9dbc16be847571d813606fb4510343',
}


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load('installed_cli_basics_for_recursive_list', ROOT / 'tests/e2e/test_native_installed_cli_basics.py')
common, demo = basics.common, basics.demo


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _top_bindings(doc: dict) -> list[dict]:
    return [binding for group in doc.get('bindings', []) if isinstance(group, dict)
            and group.get('kind') == 'bind' for binding in group.get('binds', [])]


def _walk(value):
    if isinstance(value, dict):
        yield value
        for child in value.values():
            yield from _walk(child)
    elif isinstance(value, list):
        for child in value:
            yield from _walk(child)


def _capture_document(test: unittest.TestCase, case: str) -> tuple[bytes, dict]:
    fixture = ROOT / f'tests/e2e/fixtures/upstream-{case}'
    evidence = json.loads((fixture / 'evidence.json').read_text())
    capture = evidence['frontend_capture']
    doc_bytes = (fixture / capture['document']).read_bytes()
    input_bytes = (fixture / capture['inputs']).read_bytes()
    result_bytes = (fixture / capture['result']).read_bytes()
    inputs, result = json.loads(input_bytes), json.loads(result_bytes)
    source_sha = CASES[case]['source']
    test.assertEqual(_sha(doc_bytes), capture['document_sha256'])
    test.assertEqual(_sha(input_bytes), capture['inputs_sha256'])
    test.assertEqual(_sha(result_bytes), capture['result_sha256'])
    test.assertEqual(_sha(result_bytes), CAPTURE_RESULT_SHA256[case])
    test.assertEqual(_sha(input_bytes), CAPTURE_INPUTS_SHA256[case])
    test.assertEqual(capture['status'], 'CAPTURED_O0')
    test.assertEqual(capture['kind'], 'qualified pinned frontend capture only; no backend/JAR acceptance')
    test.assertEqual(capture['implementation_commit'], '23819223d5ecfecdb7fd61d1120ae3eaec3f86b4')
    test.assertEqual(capture['ghc_revision'], '2c2ebfa8a18a017f023d3681efc98e6731281abd')
    test.assertEqual(capture['source_sha256'], source_sha)
    test.assertEqual(capture['frontend_sha256'], FRONTEND_SHA256)
    test.assertEqual(capture['profile_sha256'], CAPTURE_PROFILE_SHA256)
    test.assertEqual(capture['tools_record_sha256'], FRONTEND_TOOLS_SHA256)
    test.assertEqual(capture['returncode'], 0)
    test.assertEqual(inputs['source_sha256'], source_sha)
    test.assertEqual(result['source_sha256'], source_sha)
    test.assertEqual(inputs['argv'], result['argv'])
    test.assertIn('-O0', result['argv'])
    test.assertIn('--jstg-out', result['argv'])
    test.assertIn('-no-link', result['argv'])
    test.assertIn('-no-user-package-db', result['argv'])
    test.assertIn('-package-env', result['argv'])
    test.assertEqual(result['frontend_sha256'], FRONTEND_SHA256)
    test.assertEqual(result['profile_sha256'], CAPTURE_PROFILE_SHA256)
    test.assertEqual(result['returncode'], 0)
    test.assertEqual(result['documents'], {'Main.jstg.json': _sha(doc_bytes)})
    test.assertEqual(result['argv'][2], str((Path(result['output_root']) / 'jstg').resolve()))
    doc = json.loads(doc_bytes)
    test.assertEqual((doc.get('format'), doc.get('version'), doc.get('opt')),
                     ('jstg', '2.2-draft', '-O0'))
    test.assertEqual(doc.get('module'), {'unit': 'main', 'name': 'Main'})
    test.assertEqual(doc.get('profile', {}).get('jstg_abi'), 'jstg-2.2-draft')
    owner = [b for b in _top_bindings(doc)
             if b.get('binder', {}).get('id', {}).get('name') == 'main_sat']
    test.assertEqual(len(owner), 1)
    test.assertIs(owner[0]['binder'].get('exported'), False)
    return doc_bytes, owner[0]['rhs']


def _check_installed_capture(test: unittest.TestCase, capture: Path, jar: Path,
                             source: bytes, expected_doc_sha: str) -> None:
    test.assertTrue(capture.is_dir() and not capture.is_symlink())
    test.assertEqual({path.name for path in capture.iterdir()}, {'Main.jstg.json', 'receipt.json'})
    doc_path, receipt_path = capture / 'Main.jstg.json', capture / 'receipt.json'
    test.assertTrue(doc_path.is_file() and not doc_path.is_symlink())
    test.assertTrue(receipt_path.is_file() and not receipt_path.is_symlink())
    doc_bytes, receipt_bytes = doc_path.read_bytes(), receipt_path.read_bytes()
    test.assertLessEqual(len(doc_bytes), 1 << 20)
    test.assertEqual(_sha(doc_bytes), expected_doc_sha,
                     'installed compiler JSTG differs from qualified pinned O0 capture')
    receipt = json.loads(receipt_bytes)
    test.assertEqual(set(receipt), {'schema_version', 'phase', 'source_sha256', 'jstg_sha256', 'jar_sha256'})
    test.assertEqual((receipt.get('schema_version'), receipt.get('phase')), (1, 'assembled'))
    test.assertEqual(receipt.get('source_sha256'), _sha(source))
    test.assertEqual(receipt.get('jstg_sha256'), _sha(doc_bytes))
    test.assertEqual(receipt.get('jar_sha256'), _sha(jar.read_bytes()))
    with zipfile.ZipFile(jar) as archive:
        link_path = 'hs/main/Main.link.json'
        test.assertIn(link_path, archive.namelist())
        link = json.loads(archive.read(link_path))
        test.assertEqual((link.get('format'), link.get('version'), link.get('unit'), link.get('module')),
                         ('ghc-jvm-link', 3, 'main', 'Main'))
        local_identity = {'entity': 'binding', 'name': 'main_sat', 'ns': 'v', 'ord': 0}
        test.assertNotIn(local_identity, [row.get('id') for row in link.get('bindings', [])],
                         'private nested local thunk leaked into module link inventory')


def _run_cgrun008_pipeline(test: unittest.TestCase) -> None:
    case = 'cgrun008'
    fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun008'
    source_path = fixture / f'{case}.hs'
    golden_path = fixture / f'{case}.stdout'
    license_path = fixture / 'LICENSE'
    pinned_jstg = fixture / 'Main.jstg.json'
    frontend_inputs = fixture / 'frontend-inputs.json'
    frontend_result = fixture / 'frontend-result.json'
    source = source_path.read_bytes()
    expected = golden_path.read_bytes()
    test.assertEqual(_sha(source), CASES[case]['source'])
    test.assertEqual(_sha(expected), CASES[case]['stdout'])
    test.assertEqual(_sha(license_path.read_bytes()), LICENSE_SHA256)
    test.assertEqual(_sha(pinned_jstg.read_bytes()),
                     'ad081073ac69c050513cf29581bddd80565f6c7a97f8e1bc5d4f658f77ca256e')
    test.assertEqual(expected, b'12\n')

    pro = basics._prologue(test, 'recursive-local-cgrun008')
    work = {name: demo.fresh_work(test, f'recursive-local-cgrun008-{name}-')
            for name in ('installed', 'copy')}
    (work['installed'] / source_path.name).write_bytes(source)
    jar = work['installed'] / f'{case}.jar'
    copied = work['copy'] / jar.name
    capture = work['installed'] / 'capture'
    test.assertFalse(capture.exists() or capture.is_symlink())
    commands = {
        'installed_compile': [str(pro.cli), '+RTS', '-M384m', '-RTS', '-O0',
                              '--save-main-jstg', str(capture), source_path.name],
        'copied_jar_run': [str(pro.java), '-Xmx1g', '-XX:ActiveProcessorCount=4', '-jar', str(copied)],
    }
    files = basics._stable_files(pro) | {
        'test': Path(__file__), 'source': source_path, 'upstream_stdout': golden_path,
        'upstream_license': license_path, 'qualified_jstg': pinned_jstg,
        'frontend_inputs': frontend_inputs, 'frontend_result': frontend_result,
        'capture_provenance': fixture / 'evidence.json',
        'sandbox_helper': Path(common.jvm_sandbox.__file__),
        'sandbox_exec': Path(common.jvm_sandbox.SANDBOX_EXEC),
        'procgroup_helper': ROOT / 'scripts/procgroup.py',
        'env_helper': ROOT / 'scripts/agent_env.py', 'cpu_shell': Path('/bin/sh'),
    }
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = {'installed_compile': 'UNRUN', 'copied_jar_runs': [],
              'expected_stdout': expected.decode('ascii'), 'source_sha256': _sha(source),
              'jstg_sha256': _sha(pinned_jstg.read_bytes()),
              'claim': 'one cgrun008 O0 installed compile and copied-JAR comparison only'}
    try:
        print('[recursive-local-cgrun008] compile through installed compiler at original -O0', flush=True)
        compile_result = basics._compile(test, pro, 'installed-compile', commands['installed_compile'],
                                         work['installed'])
        demo.retain_build(pro.logdir, 'installed', work['installed'] / source_path.name, jar)
        demo.retain_build(pro.logdir, 'capture', capture / 'Main.jstg.json', capture / 'receipt.json')
        test.assertEqual(compile_result.returncode, 0,
                         'installed cgrun008 compile refused; no copied-JAR acceptance')
        test.assertEqual(compile_result.stdout, b'Compiling cgrun008.hs\nLinking cgrun008.jar\n')
        test.assertIn(compile_result.stderr, (b'', f'Java alias resolves to {pro.java.resolve()}\n'.encode()))
        test.assertTrue(jar.is_file())
        _check_installed_capture(test, capture, jar, source, _sha(pinned_jstg.read_bytes()))
        record['installed_compile'] = {'returncode': 0}

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work['copy'], pro.env)
        for attempt in (1, 2):
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            print(f'[recursive-local-cgrun008] copied-only JAR launch {attempt}', flush=True)
            run = basics._run_jar(test, pro, f'copied-jar-{attempt}', commands['copied_jar_run'],
                                  work['copy'])
            test.assertEqual((run.returncode, run.stdout, run.stderr), (0, expected, b''),
                             f'copied JAR launch {attempt} differs from upstream cgrun008 golden')
            record['copied_jar_runs'].append({'returncode': 0, 'stdout_sha256': _sha(run.stdout),
                                              'stderr_sha256': _sha(run.stderr)})
            marker_ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(marker_ok)
            test.assertEqual(pids, [], 'owned cgrun008 copied-JAR JVM remains live')
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
            test.assertEqual(list(work['copy'].iterdir()), [copied])
            test.assertEqual(_sha(copied.read_bytes()), _sha(jar.read_bytes()))
        basics._assert_file_bindings(test, bindings)
        record['acceptance'] = 'PASS'
    finally:
        (pro.logdir / 'recursive-local-cgrun008-comparison.json').write_text(
            json.dumps(record, sort_keys=True, indent=2) + '\n', encoding='utf-8')
        basics._assert_file_bindings(test, bindings)


def _run_cgrun009_pipeline(test: unittest.TestCase) -> None:
    case = 'cgrun009'
    fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun009'
    source_path = fixture / f'{case}.hs'
    golden_path = fixture / f'{case}.stdout'
    license_path = fixture / 'LICENSE'
    pinned_jstg = fixture / 'Main.jstg.json'
    frontend_inputs = fixture / 'frontend-inputs.json'
    frontend_result = fixture / 'frontend-result.json'
    source = source_path.read_bytes()
    expected = golden_path.read_bytes()
    test.assertEqual(_sha(source), CASES[case]['source'])
    test.assertEqual(_sha(expected), CASES[case]['stdout'])
    test.assertEqual(_sha(license_path.read_bytes()), LICENSE_SHA256)
    test.assertEqual(_sha(pinned_jstg.read_bytes()),
                     '8ac540b3d079695fe0f4d7d048d556f3000d34a02b1c825ac3573763e00f38eb')
    test.assertEqual(expected, b'5\n')

    pro = basics._prologue(test, 'recursive-local-cgrun009')
    work = {name: demo.fresh_work(test, f'recursive-local-cgrun009-{name}-')
            for name in ('installed', 'copy')}
    (work['installed'] / source_path.name).write_bytes(source)
    jar = work['installed'] / f'{case}.jar'
    copied = work['copy'] / jar.name
    capture = work['installed'] / 'capture'
    test.assertFalse(capture.exists() or capture.is_symlink())
    commands = {
        'installed_compile': [str(pro.cli), '+RTS', '-M384m', '-RTS', '-O0',
                              '--save-main-jstg', str(capture), source_path.name],
        'copied_jar_run': [str(pro.java), '-Xmx1g', '-XX:ActiveProcessorCount=4', '-jar', str(copied)],
    }
    files = basics._stable_files(pro) | {
        'test': Path(__file__), 'source': source_path, 'upstream_stdout': golden_path,
        'upstream_license': license_path, 'qualified_jstg': pinned_jstg,
        'frontend_inputs': frontend_inputs, 'frontend_result': frontend_result,
        'capture_provenance': fixture / 'evidence.json',
        'sandbox_helper': Path(common.jvm_sandbox.__file__),
        'sandbox_exec': Path(common.jvm_sandbox.SANDBOX_EXEC),
        'procgroup_helper': ROOT / 'scripts/procgroup.py',
        'env_helper': ROOT / 'scripts/agent_env.py', 'cpu_shell': Path('/bin/sh'),
    }
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = {'installed_compile': 'UNRUN', 'copied_jar_runs': [],
              'expected_stdout': expected.decode('ascii'), 'source_sha256': _sha(source),
              'jstg_sha256': _sha(pinned_jstg.read_bytes()),
              'claim': 'one cgrun009 O0 installed compile and copied-JAR comparison only'}
    try:
        print('[recursive-local-cgrun009] compile through installed compiler at original -O0', flush=True)
        compile_result = basics._compile(test, pro, 'installed-compile', commands['installed_compile'],
                                         work['installed'])
        demo.retain_build(pro.logdir, 'installed', work['installed'] / source_path.name, jar)
        demo.retain_build(pro.logdir, 'capture', capture / 'Main.jstg.json', capture / 'receipt.json')
        test.assertEqual(compile_result.returncode, 0,
                         'installed cgrun009 compile refused; no copied-JAR acceptance')
        test.assertEqual(compile_result.stdout, b'Compiling cgrun009.hs\nLinking cgrun009.jar\n')
        test.assertIn(compile_result.stderr, (b'', f'Java alias resolves to {pro.java.resolve()}\n'.encode()))
        test.assertTrue(jar.is_file())
        _check_installed_capture(test, capture, jar, source, _sha(pinned_jstg.read_bytes()))
        record['installed_compile'] = {'returncode': 0}

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work['copy'], pro.env)
        for attempt in (1, 2):
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            print(f'[recursive-local-cgrun009] copied-only JAR launch {attempt}', flush=True)
            run = basics._run_jar(test, pro, f'copied-jar-{attempt}', commands['copied_jar_run'],
                                  work['copy'])
            test.assertEqual((run.returncode, run.stdout, run.stderr), (0, expected, b''),
                             f'copied JAR launch {attempt} differs from upstream cgrun009 golden')
            record['copied_jar_runs'].append({'returncode': 0, 'stdout_sha256': _sha(run.stdout),
                                              'stderr_sha256': _sha(run.stderr)})
            marker_ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(marker_ok)
            test.assertEqual(pids, [], 'owned cgrun009 copied-JAR JVM remains live')
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
            test.assertEqual(list(work['copy'].iterdir()), [copied])
            test.assertEqual(_sha(copied.read_bytes()), _sha(jar.read_bytes()))
        basics._assert_file_bindings(test, bindings)
        record['acceptance'] = 'PASS'
    finally:
        (pro.logdir / 'recursive-local-cgrun009-comparison.json').write_text(
            json.dumps(record, sort_keys=True, indent=2) + '\n', encoding='utf-8')
        basics._assert_file_bindings(test, bindings)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


class RecursiveLocalSourceControls(unittest.TestCase):
    def test_fixture_bytes_match_pinned_upstream_and_license(self):
        license_bytes = (UPSTREAM_ROOT / 'LICENSE').read_bytes()
        self.assertEqual(_sha(license_bytes), LICENSE_SHA256)
        upstream_all_t = UPSTREAM_TESTS / 'tests/codeGen/should_run/all.T'
        all_t = upstream_all_t.read_bytes()
        self.assertEqual(_sha(all_t), ALL_T_SHA256)
        for case, pins in CASES.items():
            with self.subTest(case=case):
                fixture = ROOT / f'tests/e2e/fixtures/upstream-{case}'
                source = (fixture / f'{case}.hs').read_bytes()
                stdout = (fixture / f'{case}.stdout').read_bytes()
                self.assertEqual(_sha(source), pins['source'])
                self.assertEqual(_sha(stdout), pins['stdout'])
                self.assertEqual((fixture / 'LICENSE').read_bytes(), license_bytes)
                self.assertEqual(_sha((UPSTREAM_TESTS / f'tests/codeGen/should_run/{case}.hs').read_bytes()),
                                 pins['source'])
                self.assertEqual(_sha((UPSTREAM_TESTS / f'tests/codeGen/should_run/{case}.stdout').read_bytes()),
                                 pins['stdout'])
                evidence = json.loads((fixture / 'evidence.json').read_text())
                self.assertEqual(evidence['upstream_revision'],
                                 '2c2ebfa8a18a017f023d3681efc98e6731281abd')
                self.assertEqual(evidence['all_T_sha256'], ALL_T_SHA256)
                self.assertEqual(evidence['source_sha256'], pins['source'])
                self.assertEqual(evidence['stdout_sha256'], pins['stdout'])
                self.assertEqual(evidence['ghc_license_sha256'], LICENSE_SHA256)
                self.assertIn(evidence['declaration'], all_t.decode())
                self.assertEqual(evidence['compiler_action'], 'compile_and_run')
                self.assertEqual(evidence['test_options'], [])
                self.assertEqual(evidence['adapter_flags'], ['-O0'])
                attempt = evidence.get('official_attempt_at_fixture_preparation',
                                       evidence.get('official_run', evidence.get('official_attempt')))
                self.assertEqual(attempt['status'], pins['official_status'])

    def test_qualified_captures_bind_inputs_tools_and_frontend_outputs(self):
        for case in CASES:
            with self.subTest(case=case):
                _capture_document(self, case)

    def test_cgrun008_capture_preserves_list_comprehension_producer_shape(self):
        doc_bytes, rhs = _capture_document(self, 'cgrun008')
        nodes = list(_walk(rhs.get('body')))
        lets = [node for node in nodes if node.get('e') == 'let']
        recursive_closures = [binding for node in lets if node.get('rec') is True
                              for binding in node.get('binds', [])
                              if binding.get('rhs', {}).get('kind') == 'closure']
        self.assertEqual(len(lets), 7)
        self.assertEqual({binding.get('binder', {}).get('id', {}).get('name')
                          for binding in recursive_closures}, {'ds', 'ds5'})
        self.assertEqual({len(binding.get('rhs', {}).get('free', []))
                          for binding in recursive_closures}, {1, 4})
        local_thunks = [binding for node in lets for binding in node.get('binds', [])
                        if binding.get('binder', {}).get('id', {}).get('name') == 'main_sat'
                        and binding.get('binder', {}).get('id', {}).get('ord') == 0
                        and binding.get('rhs', {}).get('kind') == 'closure']
        self.assertEqual(len(local_thunks), 1)
        self.assertEqual((local_thunks[0]['rhs'].get('update'), local_thunks[0]['rhs'].get('free'),
                          local_thunks[0]['rhs'].get('args')),
                         ('updatable', [], []))
        cases = [node for node in nodes if node.get('e') == 'case']
        self.assertEqual(len(cases), 4)
        alt_names = [tuple(alt.get('con', {}).get('con', {}).get('name')
                           for alt in node.get('alts', [])) for node in cases]
        self.assertEqual(alt_names.count(('[]', ':')), 2)
        self.assertEqual(alt_names.count(('False', 'True')), 2)
        calls = {(node.get('fun', {}).get('module'), node.get('fun', {}).get('name'))
                 for node in nodes if node.get('e') == 'app'}
        self.assertIn(('GHC.Internal.Classes', '>='), calls)
        self.assertIn(('GHC.Internal.Classes', '<'), calls)
        self.assertIn(('GHC.Internal.Data.Foldable', 'length'), calls)
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun008'
        self.assertEqual(_sha(doc_bytes), 'ad081073ac69c050513cf29581bddd80565f6c7a97f8e1bc5d4f658f77ca256e')
        evidence = json.loads((fixture / 'evidence.json').read_text())
        doc = json.loads(doc_bytes)
        generated = [binding for binding in _top_bindings(doc)
                     if binding.get('binder', {}).get('id', {}).get('name', '').startswith('given_list')]
        self.assertEqual(len(generated), 18)
        self.assertEqual(evidence['official_attempt']['status'], 'COMPILE_FAILURE')
        self.assertEqual(evidence['official_attempt']['runtime_started'], False)
        self.assertEqual(evidence['official_attempt']['jar_published'], False)
        # The earlier installed --save-main-jstg attempt failed; the distinct
        # qualified frontend capture above is genuine and must remain present.
        self.assertEqual(evidence['official_attempt']['historical_source_capture_returncode'], 1)
        self.assertIn('capture directory empty', evidence['official_attempt']['source_capture'])
        self.assertTrue((fixture / 'Main.jstg.json').is_file())
        self.assertEqual(evidence['frontend_capture']['source_shape']['top_level_generated_list_bindings'],
                         'given_list through given_list17 (18 constructor bindings)')

    def test_cgrun009_capture_preserves_local_predicate_shape(self):
        _, rhs = _capture_document(self, 'cgrun009')
        nodes = list(_walk(rhs.get('body')))
        lets = [node for node in nodes if node.get('e') == 'let']
        local_bindings = [binding for node in lets for binding in node.get('binds', [])]
        self.assertEqual(len(lets), 21)
        self.assertTrue(all(len(node.get('binds', [])) == 1 for node in lets))
        ordinals = sorted(binding.get('binder', {}).get('id', {}).get('ord')
                           for binding in local_bindings)
        self.assertEqual(ordinals, list(range(21)))
        predicates = [binding for binding in local_bindings
                      if binding.get('binder', {}).get('id', {}).get('ord') == 19]
        self.assertEqual(len(predicates), 1)
        predicate = predicates[0]['rhs']
        self.assertEqual((predicate.get('kind'), predicate.get('update'), len(predicate.get('args', [])),
                          predicate.get('free')),
                         ('closure', 'reentrant', 1, []))
        calls = {(node.get('fun', {}).get('module'), node.get('fun', {}).get('name'))
                 for node in nodes if node.get('e') == 'app'}
        self.assertIn(('GHC.Internal.Classes', '<'), calls)
        self.assertIn(('GHC.Internal.List', 'takeWhile'), calls)
        self.assertIn(('GHC.Internal.Data.Foldable', 'length'), calls)
        evidence = json.loads((ROOT / 'tests/e2e/fixtures/upstream-cgrun009/evidence.json').read_text())
        self.assertEqual(evidence['official_attempt_at_fixture_preparation']['status'], 'NOT_RUN')
        self.assertEqual(evidence['frontend_capture']['source_shape']['singleton_let_bindings'], 21)

    def test_cgrun008_official_refusal_stays_separate_from_frontend_capture(self):
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun008'
        evidence = json.loads((fixture / 'evidence.json').read_text())
        self.assertTrue((fixture / 'Main.jstg.json').is_file())
        self.assertEqual(evidence['official_attempt']['runtime_started'], False)
        self.assertEqual(evidence['official_attempt']['jar_published'], False)
        self.assertIn('no JVM execution', evidence['official_attempt']['claim'])
        self.assertEqual(evidence['official_attempt']['historical_source_capture_returncode'], 1)
        self.assertIn('capture directory empty', evidence['official_attempt']['source_capture'])
        self.assertEqual(evidence['frontend_capture']['status'], 'CAPTURED_O0')
        self.assertIn('no backend/JAR acceptance', evidence['frontend_capture']['kind'])
        reference = evidence['native_reference']
        self.assertEqual(reference['status'], 'PASS')
        self.assertEqual(reference['stdout_hex'], '31320a')
        self.assertEqual(reference['stderr_bytes'], 0)
        self.assertEqual(reference['diagnostic_stg_is_normative_jstg'], False)

    def test_cgrun009_historical_preparation_and_current_official_result_are_separate(self):
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun009'
        evidence = json.loads((fixture / 'evidence.json').read_text())
        self.assertEqual(evidence['official_attempt_at_fixture_preparation']['status'], 'NOT_RUN')
        self.assertEqual(evidence['ways']['selected'], ['normal'])
        self.assertEqual(evidence['ways']['expected_normal_passes'], 1)
        self.assertEqual(evidence['ways']['expected_g1_skips'], 1)
        attempts = evidence['official_attempt_history']
        self.assertEqual([attempt['status'] for attempt in attempts], ['SETUP_REFUSED', 'COMPILE_FAILURE'])
        self.assertIsNone(attempts[0]['testcase_counts'])
        result = attempts[1]
        self.assertEqual(result['classification'], 'compile failure; no case execution')
        self.assertEqual(result['official_counts'], {
            'total_tests': 1, 'test_cases': 2, 'normal_cases': 1, 'g1_skipped': 1,
            'expected_passes': 0, 'unexpected_failures': 1, 'framework_failures': 0,
            'framework_warnings': 0, 'errors': 0})
        self.assertEqual(result['junit_case']['name'], 'cgrun009(normal)')
        self.assertEqual(result['junit_case']['message'], 'exit code non-0')
        self.assertFalse(result['runtime_started'])
        self.assertIsNone(result['jar'])
        self.assertIn('let is outside the producer scope', result['compiler_diagnostic'])


class NativeRecursiveLocalPipeline(unittest.TestCase):
    def test_cgrun008_installed_o0_and_two_copied_jar_runs(self):
        _run_cgrun008_pipeline(self)

    def test_cgrun009_installed_o0_and_two_copied_jar_runs(self):
        _run_cgrun009_pipeline(self)


def _nested_closure_plan(test: unittest.TestCase, case: str):
    """Planned local functions: nested closure-kind bindings in source order.

    The entry owner (top-level non-exported ``main_sat`` closure) is the
    public THUNK0 carrier, not a local function; every closure bound inside
    its body is a planned local, including closed/event-free ones.
    """
    doc_bytes, _ = _capture_document(test, case)
    doc = json.loads(doc_bytes)
    owners = [binding for binding in _top_bindings(doc)
              if binding.get('binder', {}).get('id', {}).get('name') == 'main_sat'
              and binding.get('binder', {}).get('id', {}).get('ord') == 0
              and binding.get('rhs', {}).get('kind') == 'closure']
    test.assertEqual(len(owners), 1)
    plan: list[dict] = []

    def visit(node) -> None:
        if isinstance(node, dict):
            if node.get('e') == 'let':
                for binding in node.get('binds', []):
                    rhs = binding.get('rhs', {})
                    if rhs.get('kind') == 'closure':
                        ident = binding.get('binder', {}).get('id', {})
                        plan.append({
                            'name': ident.get('name'), 'ord': ident.get('ord'),
                            'update': rhs.get('update'),
                            'args': [(arg.get('id', {}).get('name'), arg.get('id', {}).get('ord'))
                                     for arg in rhs.get('args', [])],
                            'free': [(free.get('name'), free.get('ord'))
                                     for free in rhs.get('free', [])],
                        })
            for child in node.values():
                visit(child)
        elif isinstance(node, list):
            for child in node:
                visit(child)

    visit(owners[0]['rhs'].get('body'))
    return owners[0], plan


def _place_owner_block(entry_label: int, unanchored_count: int, local_ids: list,
                       members_per_local: int = 2) -> dict:
    """Reference model of the approved anchor placement seam.

    Per owner: public entry -> unanchored entry-body lexical rows ->
    localFunction FUNCTION rows -> anchored member lexical rows. Locals are
    dense immediately after the unanchored range; members follow all locals.
    """
    unanchored = list(range(entry_label + 1, entry_label + 1 + unanchored_count))
    first_local = entry_label + unanchored_count + 1
    local_labels = {lid: first_local + i for i, lid in enumerate(local_ids)}
    cursor = first_local + len(local_ids) - 1 if local_ids else entry_label + unanchored_count
    member_rows = []
    for lid in local_ids:
        for role in ('thunk', 'resume')[:members_per_local]:
            cursor += 1
            member_rows.append({'anchor': lid, 'role': role, 'label': cursor,
                                'entry_label': local_labels[lid]})
    return {'entry': entry_label, 'unanchored': unanchored,
            'locals': local_labels, 'members': member_rows, 'block_end': cursor}


class LocalFunctionPlacementSourceControls(unittest.TestCase):
    def test_planned_locals_exact_source_order_cgrun008(self):
        _, plan = _nested_closure_plan(self, 'cgrun008')
        self.assertEqual(
            [(row['name'], row['ord'], row['update'], row['args'], row['free'])
             for row in plan],
            [('main_sat', 0, 'updatable', [], []),
             ('ds', 0, 'reentrant', [('ds1', 0)], [('ds', 0)]),
             ('ds5', 0, 'reentrant', [('ds6', 0)],
              [('ds3', 0), ('ds5', 0), ('ds4', 0), ('ds', 0)]),
             ('ds_main_sat', 2, 'updatable', [], [('ds9', 0), ('ds5', 0)])])

    def test_planned_locals_exact_source_order_cgrun009(self):
        _, plan = _nested_closure_plan(self, 'cgrun009')
        self.assertEqual(
            [(row['name'], row['ord'], row['update'], row['args'], row['free'])
             for row in plan],
            [('main_sat', 0, 'updatable', [], []),
             ('main_sat', 19, 'reentrant', [('x', 0)], [])])
        # Both locals capture nothing: the closed entry thunk and the local
        # predicate are event-free yet still planned local functions and must
        # keep their member anchors.
        self.assertEqual(plan[0]['free'], [])
        self.assertEqual(plan[1]['free'], [])

    def test_member_anchors_cover_all_planned_functions_in_source_order(self):
        expected = {
            'cgrun008': [('main_sat', 0), ('ds', 0), ('ds5', 0), ('ds_main_sat', 2)],
            'cgrun009': [('main_sat', 0), ('main_sat', 19)],
        }
        for case, anchors in expected.items():
            with self.subTest(case=case):
                _, plan = _nested_closure_plan(self, case)
                observed = [(row['name'], row['ord']) for row in plan]
                self.assertEqual(observed, anchors)
                self.assertEqual(len(set(observed)), len(observed),
                                 'member anchors must be unique per owner')
                # Constructor bindings are not functions and take no anchor.
                self.assertNotIn(('ds_main_sat', 0), observed)
                self.assertNotIn(('ds_main_sat', 1), observed)
                self.assertNotIn(('ds_main_sat', 3), observed)

    def test_placement_seam_entry_unanchored_locals_members(self):
        shapes = {
            'cgrun008': [('main_sat', 0), ('ds', 0), ('ds5', 0), ('ds_main_sat', 2)],
            'cgrun009': [('main_sat', 0), ('main_sat', 19)],
        }
        for case, local_ids in shapes.items():
            for unanchored_count in (0, 2):
                with self.subTest(case=case, unanchored=unanchored_count):
                    block = _place_owner_block(0, unanchored_count, local_ids)
                    ordered = sorted(block['locals'].values())
                    self.assertEqual(ordered, list(range(ordered[0], ordered[0] + len(local_ids))))
                    self.assertEqual(ordered[0], max([0] + block['unanchored']) + 1,
                                     'locals must be dense right after the unanchored range')
                    self.assertEqual([row['anchor'] for row in block['members']],
                                     [lid for lid in local_ids for _ in ('thunk', 'resume')])
                    for row in block['members']:
                        self.assertEqual(row['entry_label'], block['locals'][row['anchor']],
                                         'member resume must retain its exact anchor entry')
                        self.assertLess(row['entry_label'], row['label'],
                                        'member entry label must precede the member label')
                        self.assertGreater(row['label'], ordered[-1])
                    lexical = {0} | set(block['unanchored']) | {row['label'] for row in block['members']}
                    full = set(range(0, block['block_end'] + 1))
                    self.assertEqual(full - set(ordered), lexical,
                                     'lexical labels skip exactly the validated local indices')
                    self.assertEqual(full, lexical | set(ordered),
                                     'the physical block must be dense and globally unique')

    def test_placement_blocks_stay_globally_unique_across_owners(self):
        first = _place_owner_block(
            0, 1, [('main_sat', 0), ('ds', 0), ('ds5', 0), ('ds_main_sat', 2)])
        second = _place_owner_block(
            first['block_end'] + 1, 0, [('main_sat', 0), ('main_sat', 19)])
        seen = ([first['entry']] + first['unanchored'] + list(first['locals'].values())
                + [row['label'] for row in first['members']]
                + [second['entry']] + list(second['locals'].values())
                + [row['label'] for row in second['members']])
        self.assertEqual(sorted(seen), list(range(second['block_end'] + 1)),
                         'cross-owner bounds must account the entire physical block')


FINISHED_ENVELOPE_SHA256 = '2a4851900c2ea5a09bf7489c7b4b520cc2821efced7bc918e9f6d56ec8e5abce'
FINISHED_ENVELOPE_BYTES = 195913
FINISHED_ENVELOPE_METHOD_KINDS = (
    'thunk', 'thunk', 'function', 'function',
    'return-point', 'return-point', 'return-point', 'return-point',
    'thunk', 'thunk', 'thunk',
)


def _finished_envelope(test: unittest.TestCase) -> tuple[bytes, dict]:
    fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun008'
    raw = (fixture / 'finished-envelope-cgrun008.json').read_bytes()
    test.assertEqual(len(raw), FINISHED_ENVELOPE_BYTES)
    test.assertEqual(_sha(raw), FINISHED_ENVELOPE_SHA256)
    envelope = json.loads(raw.decode('utf-8'))
    return raw, envelope.get('envelope', envelope)


class NativeRecursiveLocalFinishedEnvelope(unittest.TestCase):
    """Source-bound real008 finished-envelope regression.

    Uses the byte-exact preserved native emission through the production
    collector and Loader path only. No Haskell semantics are executed and
    no official-run status is claimed here.
    """

    def test_envelope_is_byte_exact_preserved_emission(self):
        _finished_envelope(self)

    def test_envelope_is_bound_to_pinned_cgrun008_source_and_jstg(self):
        _, envelope = _finished_envelope(self)
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun008'
        source = (fixture / 'cgrun008.hs').read_bytes()
        jstg = (fixture / 'Main.jstg.json').read_bytes()
        self.assertEqual(_sha(source), CASES['cgrun008']['source'])
        self.assertEqual(envelope.get('source_sha256'), _sha(source))
        self.assertEqual(envelope.get('doc_sha256'), _sha(jstg))
        self.assertEqual(_sha(jstg),
                         'ad081073ac69c050513cf29581bddd80565f6c7a97f8e1bc5d4f658f77ca256e')

    def test_envelope_shape_matches_admitted_emission(self):
        _, envelope = _finished_envelope(self)
        methods = envelope.get('methods', [])
        lexical = envelope.get('lexical_infos', [])
        locals_ = envelope.get('local_function_infos', [])
        self.assertEqual([method.get('name') for method in methods],
                         [f'b{index}' for index in range(11)])
        kinds = [method.get('infos', [{}])[0].get('kind') for method in methods]
        self.assertEqual(tuple(kinds), FINISHED_ENVELOPE_METHOD_KINDS)
        self.assertEqual(len(lexical), 6)
        self.assertEqual(len(locals_), 2)
        self.assertEqual([(row.get('id', {}).get('name'), row.get('id', {}).get('ord'),
                           row.get('label'), row.get('info_index'))
                          for row in locals_],
                         [('ds', 0, 2, 2), ('ds5', 0, 3, 3)])
        self.assertEqual(envelope.get('entry_label'), 10)
        for method in methods:
            self.assertEqual(method.get('doc_sha256'), envelope.get('doc_sha256'))
            self.assertEqual(method.get('source_sha256'), envelope.get('source_sha256'))

    def test_production_collector_and_loader_path_is_bound(self):
        check = (ROOT / 'jvm/compiler/src/ghcjvm/compiler/finished'
                 / 'LocalFunctionEnvelopeCheck.java').read_text()
        self.assertIn('ModuleEnvelopeMain.buildEntries(source)', check)
        self.assertIn('new Loader(classes)', check)
        self.assertIn('.load(', check)
        self.assertIn("local_function_infos", check)


if __name__ == '__main__':
    unittest.main()
