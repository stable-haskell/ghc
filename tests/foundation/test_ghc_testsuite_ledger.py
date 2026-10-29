# SPDX-License-Identifier: Apache-2.0
import contextlib
import hashlib
import importlib.util
import io
import json
from pathlib import Path
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[2] / 'scripts/ghc_testsuite_ledger.py'
spec = importlib.util.spec_from_file_location('ghc_testsuite_ledger', SCRIPT)
ledger = importlib.util.module_from_spec(spec)
spec.loader.exec_module(ledger)
REPO = SCRIPT.parents[1]


def selection(test='cgrun003', suite='codeGen/should_run', way='normal', flags=None, profile_bytes=True):
    flags = flags or ['-O0']
    profiles = {'compiler': 'a' * 64, 'runtime': 'b' * 64} if profile_bytes else {'compiler': 'UNKNOWN: missing', 'runtime': 'UNKNOWN: missing'}
    phash = hashlib.sha256(json.dumps(profiles, sort_keys=True).encode()).hexdigest() if profile_bytes else 'UNKNOWN: profile incomplete'
    member = {'test': test, 'way': way, 'requested_flags': flags, 'effective_flags': flags,
              'compiler_arguments': ['-O0', '-DNAME=value with space'], 'profile_content_sha256': phash}
    material = {'name': f'official:{test}:{way}', 'upstream_revision': ledger.GHC_REV, 'suite': suite,
                'all_t_sha256': 'd' * 64, 'profile_bindings': profiles, 'members': [member]}
    sid = hashlib.sha256(json.dumps(material, sort_keys=True).encode()).hexdigest() if profile_bytes else 'UNKNOWN: profile incomplete'
    member['id'] = hashlib.sha256(json.dumps({'selection_id': sid, **member}, sort_keys=True).encode()).hexdigest() if profile_bytes else sid
    return {'id': sid, 'profile_content_sha256': phash, **material}


def event(outcome='PASS', *, test='cgrun003', suite='codeGen/should_run', flags=None,
          profile='p1', utc='2026-10-30T00:00:00+00:00', commit='a' * 40,
          way='normal', discovered=True, sid=None, mid=None):
    flags = flags or ['-O0']
    sel = selection(test, suite, way, flags)
    if profile != 'p1':
        sel['profile_content_sha256'] = hashlib.sha256(profile.encode()).hexdigest()
    selection_id = sid or sel['id']
    member_id = mid or sel['members'][0]['id']
    return {'test': test, 'suite': suite, 'way': way, 'effective_flags': flags,
            'compiler_arguments': ['-O0', '-DNAME=value with space'], 'profile': profile,
            'profile_content_sha256': sel['profile_content_sha256'], 'recipe': profile,
            'ghc_source_rev': ledger.GHC_REV, 'artifact_bindings': {'accepted_manifest_sha256': 'c' * 64},
            'outcome': outcome, 'failure_phase': 'NONE' if outcome == 'PASS' else 'COMPILE',
            'evidence': [{'path': '/tmp/result.json', 'sha256': 'd' * 64}],
            'implementation_commit': commit, 'implementation_dirty_state': 'UNKNOWN: install state not bound',
            'implementation_source_fingerprint': 'UNKNOWN: source fingerprint not captured',
            'harness_source_commit': 'f' * 40, 'harness_dirty_state': 'clean',
            'harness_source_fingerprint': 'sha256:harness', 'executed_at': utc,
            'executed_at_utc': utc, 'execution_timestamp_basis': 'UTC test fixture',
            'execution_id': 'e' * 64, 'execution_identity_basis': 'test fixture retained result/stdout/stderr hashes',
            'attempt_id': hashlib.sha256(f'{test}{outcome}{utc}'.encode()).hexdigest(),
            'selection_id': selection_id, 'selection_name': sel['name'], 'selection_definition': sel,
            'selection_member_id': member_id, 'selection_denominator_id': member_id,
            'upstream_all_t_sha256': 'd' * 64, 'source_membership': True, 'discovered': discovered,
            'request_selected': True}


class LedgerTest(unittest.TestCase):
    def test_logical_identity_keeps_suite_flags_profile_recipe_and_named_selection(self):
        base = event()
        different = [event(suite='primops/should_run'), event(flags=['-O2']),
                     event(profile='p2')]
        for item in different:
            self.assertNotEqual(ledger.identity(base), ledger.identity(item))
        self.assertEqual(ledger.identity(base), ledger.identity(event(sid='e' * 64)))

    def test_utc_latest_attempt_wins_even_when_appended_out_of_order(self):
        old_pass = event('PASS', utc='2026-10-29T15:00:00+00:00')
        later_fail = event('FAIL', utc='2026-10-30T01:00:00+00:00')
        report = ledger.report({'schema': 2, 'events': [later_fail, old_pass]}, 'f' * 40)
        self.assertEqual(report['latest'][0]['outcome'], 'FAIL')
        self.assertIn('stale', report['latest'][0]['freshness'])
        self.assertEqual(report['latest_attributable_implementation_commit'], 'a' * 40)

    def test_later_failure_in_a_different_cohort_supersedes_global_pass(self):
        first = event('PASS', sid='1' * 64, utc='2026-10-29T15:00:00+00:00')
        later = event('FAIL', sid='2' * 64, utc='2026-10-30T01:00:00+00:00')
        result = ledger.report({'schema': 2, 'events': [later, first]}, 'f' * 40)
        self.assertEqual(len(result['latest']), 1)
        self.assertEqual(result['latest'][0]['outcome'], 'FAIL')
        self.assertEqual(result['named_pinned_discovered_selection']['selection_count'], 2)

    def test_unknown_timestamps_do_not_arbitrarily_rank_attempts(self):
        first = event('PASS', utc='UNKNOWN: timestamp absent')
        second = event('FAIL', utc='UNKNOWN: timestamp absent')
        report = ledger.report({'schema': 2, 'events': [first, second]}, 'f' * 40)
        self.assertEqual(report['latest'][0]['outcome'], 'BLOCKED')
        self.assertIn('UNKNOWN:', report['latest'][0]['ordering_status'])

    def test_missing_artifact_provenance_and_evidence_hash_are_rejected(self):
        bad = event(commit='UNKNOWN: no accepted artifact source tip')
        self.assertTrue(ledger.validate(bad)['implementation_commit'].startswith('UNKNOWN:'))
        bad['evidence'] = ['/tmp/unhashed.log']
        with self.assertRaisesRegex(ValueError, 'evidence entries require'):
            ledger.validate(bad)

    def test_cli_ingest_is_idempotent_and_keeps_outer_error_separate(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); run = root / 'run'; run.mkdir()
            (run / 'invocation.json').write_text(json.dumps({'argv': [], 'env': {}}))
            stdout = ('=====> cgrun003(normal) 1 of 1 [0, 0, 0]\n'
                      "ghc_testsuite_compiler_adapter.py -o cgrun003 cgrun003.hs -v0 -O0 -dcore-lint -dstg-lint -dcmm-lint -DNAME='value with space'\n"
                      'SUMMARY for test run started at Fri Oct 30 01:00:00 2026\n'
                      '1 were skipped\n1 expected passes\n0 unexpected failures\n')
            (run / 'stdout.log').write_text(stdout)
            (run / 'stderr.log').write_text('ERROR: outer fixture assertion\n')
            (run / 'result.json').write_text(json.dumps({'exit_code': 1, 'wall_seconds': 5}))
            binds = root / 'accepted-bindings.json'
            binds.write_text(json.dumps({'source_tip': ledger.git_commit(REPO), 'files': {}}))
            profiles = {'compiler': 'a' * 64, 'runtime': 'b' * 64}
            named = selection('cgrun003', flags=['-O0'])
            (run / 'run-request.json').write_text(json.dumps({'ghc_revision': ledger.GHC_REV,
                'selected_requests': ['cgrun003'], 'selected_directory': 'codeGen/should_run',
                'attempt_started_at_utc': '2026-10-30T01:00:00+00:00', 'profile_bindings': profiles,
                'upstream_all_t_sha256': named['all_t_sha256'],
                'named_selection': named}))
            path, cursor = root / 'ledger.json', root / 'cursor.json'
            args = ['--ledger', str(path), 'ingest', str(run), '--bindings', str(binds),
                    '--repo', str(REPO), '--cursor', str(cursor)]
            with contextlib.redirect_stdout(io.StringIO()) as stdout_report:
                self.assertEqual(ledger.main(args), 0)
            summary = json.loads(stdout_report.getvalue())
            rows = json.loads(path.read_text())['events']
            self.assertEqual([e['outcome'] for e in rows], ['PASS', 'SKIPPED'])
            self.assertEqual(rows[0]['outer_postcheck'], 'ERROR')
            self.assertEqual(rows[1]['outcome'], 'SKIPPED')
            self.assertIn('single normal selector', rows[1]['skip_attribution_basis'])
            self.assertTrue(rows[0]['discovered'])
            self.assertEqual(rows[0]['effective_flags'], ['-v0', '-O0', '-dcore-lint', '-dstg-lint', '-dcmm-lint', '-DNAME=value with space'])
            self.assertEqual(len(rows[0]['selection_member_id']), 64)
            self.assertEqual(len(rows[0]['selection_definition']['members']), 1)
            self.assertEqual(summary['named_pinned_discovered_selection']['selections'][0]['N_over_M'], '1/1')
            self.assertEqual(summary['physical_test_way_executions']['count'], 1)
            self.assertEqual((summary['retained_records'], summary['active_test_way_records'],
                              summary['superseded_records']), (2, 2, 0))
            self.assertEqual(len(rows[0]['execution_id']), 64)
            alternate_bindings = root / 'accepted-bindings-alternate.json'
            alternate_bindings.write_text(json.dumps({'source_tip': 'UNRELATED: declared only', 'files': {}}))
            self.assertEqual(ledger.ingest(run, alternate_bindings, REPO)[0]['execution_id'], rows[0]['execution_id'])
            self.assertTrue(rows[0]['artifact_bindings']['driver'].startswith('UNKNOWN:'))
            self.assertEqual(len(rows[0]['evidence'][0]['sha256']), 64)
            count = len(rows)
            with contextlib.redirect_stdout(io.StringIO()):
                self.assertEqual(ledger.main(args), 0)
            self.assertEqual(len(json.loads(path.read_text())['events']), count)

    def test_pre_harness_requested_case_is_recorded_blocked(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); run = root / 'run'; run.mkdir()
            (run / 'result.json').write_text(json.dumps({'exit_code': 2, 'wall_seconds': 1}))
            (run / 'stdout.log').write_text('')
            (run / 'stderr.log').write_text('SETUP REFUSED\n')
            (run / 'inputs.json').write_text(json.dumps({'upstream_revision': ledger.GHC_REV,
                'selected_case': 'cgrun003', 'selected_directory': 'codeGen/should_run'}))
            events = ledger.ingest(run, None, REPO)
            self.assertEqual(len(events), 1)
            self.assertEqual(events[0]['outcome'], 'BLOCKED')
            self.assertFalse(events[0]['discovered'])

    def test_mixed_official_run_classifies_each_case_from_markers_and_summary(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); run = root / 'run'; run.mkdir()
            (run / 'invocation.json').write_text(json.dumps({'argv': [], 'env': {}}))
            (run / 'stdout.log').write_text(
                '=====> cgrun004(normal) 1 of 2 [0, 0, 0]\n'
                '*** unexpected failure for cgrun004(normal)\n'
                '=====> cgrun006(normal) 2 of 2 [0, 0, 0]\n'
                'SUMMARY for test run started at Fri Oct 30 01:00:00 2026\n'
                '1 expected passes\n1 unexpected failures\n1 were skipped\n')
            (run / 'stderr.log').write_text('')
            (run / 'result.json').write_text(json.dumps({'exit_code': 1, 'wall_seconds': 5}))
            request = {'ghc_revision': ledger.GHC_REV, 'selected_requests': ['cgrun004', 'cgrun006'],
                       'selected_directory': 'codeGen/should_run'}
            (run / 'run-request.json').write_text(json.dumps(request))
            rows = ledger.ingest(run, None, REPO)
            self.assertEqual([(e['test'], e['outcome']) for e in rows if e['way'] == 'normal'],
                             [('cgrun004', 'FAIL'), ('cgrun006', 'PASS')])
            self.assertFalse(any(e['way'] == 'g1' for e in rows))

    def test_installed_source_requires_exact_prefix_and_component_hashes(self):
        component_paths = ('bin/jvm-unknown-java25-ghc-native', 'bin/jvm-unknown-java25-ghc',
                           'libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar', 'libexec/ghc-jvm/jvm/ghc-jvm-rts.jar',
                           'libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend', 'libexec/ghc-jvm/module-envelope',
                           'libexec/ghc-jvm/metadata-planner', 'libexec/ghc-jvm/supervisor',
                           'share/ghc-jvm/boot-archive.jar')
        for wrong_prefix, wrong_component, missing_prefix in ((False, False, False), (True, False, False),
                                                               (False, True, False), (False, False, True)):
            with self.subTest(wrong_prefix=wrong_prefix, wrong_component=wrong_component, missing_prefix=missing_prefix), tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp); run = root / 'run'; run.mkdir(); prefix = root / 'good-prefix'
                (run / 'stdout.log').write_text(
                    '=====> cgrun003(normal) 1 of 1 [0, 0, 0]\n'
                    'ghc_testsuite_compiler_adapter.py -o cgrun003 cgrun003.hs -O0\n'
                    '1 expected passes\n0 unexpected failures\n')
                (run / 'result.json').write_text(json.dumps({'exit_code': 0}))
                actual_prefix = root / ('wrong-prefix' if wrong_prefix else 'good-prefix')
                invocation_env = {} if missing_prefix else {
                    'GHC_JVM_TEST_COMPILER': str(actual_prefix / 'bin/jvm-unknown-java25-ghc')}
                (run / 'invocation.json').write_text(json.dumps({'argv': [], 'env': invocation_env}))
                expected = {path: 'a' * 64 for path in component_paths}
                actual = dict(expected)
                if wrong_component:
                    actual['libexec/ghc-jvm/metadata-planner'] = 'b' * 64
                binding = root / 'accepted-bindings.json'
                binding.write_text(json.dumps({'prefix': str(prefix), 'source_tip': ledger.git_commit(REPO), 'files': expected}))
                (run / 'run-request.json').write_text(json.dumps({'ghc_revision': ledger.GHC_REV,
                    'selected_requests': ['cgrun003'], 'selected_directory': 'codeGen/should_run',
                    'attempt_started_at_utc': '2026-10-30T01:00:00+00:00',
                    'installation_provenance': {**({} if missing_prefix else {'prefix': str(prefix)}),
                        'installed_implementation_commit': ledger.git_commit(REPO),
                        'installed_component_bindings': actual}}))
                rows = ledger.ingest(run, binding, REPO)
                if not any((wrong_prefix, wrong_component, missing_prefix)):
                    self.assertEqual(rows[0]['implementation_commit'], ledger.git_commit(REPO))
                else:
                    self.assertTrue(rows[0]['implementation_commit'].startswith('UNKNOWN:'))

    def test_missing_components_cannot_attribute_an_installed_source_commit(self):
        import types
        import ghc_testsuite_run as runner
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            manifest = root / 'bindings.json'
            manifest.write_text(json.dumps({'prefix': str(root),
                'source_tip': ledger.git_commit(REPO), 'files': {}}))
            state = runner.installation_state(types.SimpleNamespace(prefix=root),
                {'GHC_JVM_TEST_ACCEPTED_BINDINGS': str(manifest)}, REPO, {})
            self.assertTrue(state['installed_implementation_commit'].startswith('UNKNOWN:'))

    def test_ingest_reconciles_actual_lint_flags_and_quoted_option_values(self):
        with tempfile.TemporaryDirectory() as tmp:
            run = Path(tmp)
            (run / 'result.json').write_text(json.dumps({'exit_code': 0, 'wall_seconds': 1}))
            (run / 'stdout.log').write_text(
                '=====> cgrun003(normal) 1 of 1 [0, 0, 0]\n'
                "ghc_testsuite_compiler_adapter.py -o cgrun003 cgrun003.hs -O0 -v0 -dcore-lint -dstg-lint -dcmm-lint -O0 -I 'path with spaces'\n"
                '1 expected passes\n0 unexpected failures\n')
            request = {'ghc_revision': ledger.GHC_REV, 'selected_requests': ['cgrun003'],
                'selected_directory': 'codeGen/should_run',
                'upstream_all_t_sha256': 'd' * 64,
                'attempt_started_at_utc': '2026-10-30T01:00:00+00:00',
                'profile_bindings': {'compiler': 'a' * 64, 'runtime': 'b' * 64},
                'named_selection': selection()}
            request['selected_requests'].append('cgrun003')  # requests retained; membership is distinct
            (run / 'run-request.json').write_text(json.dumps(request))
            rows = ledger.ingest(run, None, REPO)
            self.assertEqual(rows[0]['effective_flags'],
                ['-O0', '-v0', '-dcore-lint', '-dstg-lint', '-dcmm-lint', '-O0', '-I', 'path with spaces'])
            self.assertEqual(rows[0]['selection_definition']['members'][0]['requested_flags'], ['-O0'])
            self.assertEqual(len(rows[0]['selection_member_id']), 64)
            self.assertEqual(len(rows[0]['selection_definition']['members']), 1)
            self.assertEqual(ledger.report({'schema': 2, 'events': rows}, 'f' * 40)
                ['named_pinned_discovered_selection']['selections'][0]['N_over_M'], '1/1')

    def test_unzoned_upstream_clock_is_not_converted_using_import_host_timezone(self):
        utc, basis = ledger.execution_utc('Fri Oct 30 01:00:00 2026')
        self.assertTrue(utc.startswith('UNKNOWN:'))
        self.assertTrue(basis.startswith('UNKNOWN:'))
        self.assertEqual(ledger.execution_utc('2026-10-30T01:00:00+00:00')[0],
                         '2026-10-30T01:00:00+00:00')

    def test_retained_pytest_selector_preserves_pre_harness_attempt_as_blocked(self):
        with tempfile.TemporaryDirectory() as tmp:
            run = Path(tmp); (run / 'stdout.log').write_text(
                'test_cgrun003_normal (__main__.GhcTestsuiteOfficialSmoke.test_cgrun003_normal) ... ERROR\\n')
            (run / 'result.json').write_text(json.dumps({'exit_code': 2, 'wall_seconds': 1}))
            rows = ledger.ingest(run, None, REPO)
            self.assertEqual([(row['test'], row['outcome']) for row in rows], [('cgrun003', 'BLOCKED')])
            self.assertFalse(rows[0]['discovered'])

    def test_named_selection_is_reported_independently_of_unresolved_history(self):
        selected = event()
        legacy = event('FAIL', utc='UNKNOWN: timestamp missing', sid='UNKNOWN: old data', mid='UNKNOWN: old data')
        report = ledger.report({'schema': 2, 'events': [legacy, selected]}, 'f' * 40)
        named = report['named_pinned_discovered_selection']
        self.assertEqual(named['selection_count'], 1)
        self.assertEqual(named['selections'][0]['N_over_M'], '1/1')
        self.assertEqual(len(named['unresolved_historical_attempts']), 1)

    def test_report_cursor_reports_only_new_transition(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); path = root / 'ledger.json'; cursor = root / 'cursor.json'
            data = {'schema': 2, 'events': [event()]}
            path.write_text(json.dumps(data))
            args = ['--ledger', str(path), 'report', '--repo', 'CURRENT', '--cursor', str(cursor)]
            first = io.StringIO()
            with contextlib.redirect_stdout(first):
                self.assertEqual(ledger.main(args), 0)
            r1 = json.loads(first.getvalue())
            self.assertEqual(len(r1['since_previous_report']['new_passes']), 1)
            data['events'].append(event('FAIL', utc='2026-10-30T01:00:00+00:00'))
            path.write_text(json.dumps(data))
            second = io.StringIO()
            with contextlib.redirect_stdout(second):
                self.assertEqual(ledger.main(args), 0)
            r2 = json.loads(second.getvalue())
            self.assertEqual(len(r2['since_previous_report']['regressions']), 1)
            self.assertEqual(r2['since_previous_report']['new_passes'], [])


if __name__ == '__main__':
    unittest.main()
