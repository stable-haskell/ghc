#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Append-only, provenance-aware ledger for official upstream GHC testsuite runs."""
from __future__ import annotations

import argparse
from datetime import datetime, timezone
import hashlib
import json
from pathlib import Path
import re
import shlex
import subprocess
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
from ghc_testsuite_run import Refused, observed_compiler_arguments

DEFAULT = Path('state/ghc-testsuite/ledger.json')
DEFAULT_CURSOR = Path('.build/ghc-testsuite/ledger-report-cursor.json')
STATUSES = {'PASS', 'FAIL', 'BLOCKED', 'SKIPPED', 'NOT_RUN'}
GHC_REV = '2c2ebfa8a18a017f023d3681efc98e6731281abd'


def git_commit(repo: Path) -> str:
    try:
        return subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=repo, text=True).strip()
    except (OSError, subprocess.CalledProcessError):
        return 'UNKNOWN: git HEAD unavailable'


def validate(event: dict) -> dict:
    required = ('test', 'suite', 'way', 'profile', 'effective_flags', 'profile_content_sha256',
                'ghc_source_rev', 'artifact_bindings', 'outcome', 'evidence',
                'implementation_commit', 'executed_at', 'attempt_id', 'execution_id', 'execution_identity_basis')
    missing = [key for key in required if key not in event]
    if missing:
        raise ValueError('missing fields: ' + ', '.join(missing))
    if event['outcome'] not in STATUSES:
        raise ValueError('outcome must be one of ' + ', '.join(sorted(STATUSES)))
    for key in ('test', 'suite', 'way', 'profile', 'ghc_source_rev', 'implementation_commit', 'executed_at', 'attempt_id', 'execution_id', 'execution_identity_basis'):
        if not isinstance(event[key], str) or not event[key]:
            raise ValueError(f'{key} must be a non-empty string (use UNKNOWN: reason)')
    if not isinstance(event['artifact_bindings'], dict) or not isinstance(event['evidence'], list):
        raise ValueError('artifact_bindings must be an object and evidence a list')
    if any(not isinstance(item, dict) or not isinstance(item.get('path'), str)
           or not isinstance(item.get('sha256'), str) for item in event['evidence']):
        raise ValueError('evidence entries require path and sha256 fields')
    if not isinstance(event['effective_flags'], list):
        raise ValueError('effective_flags must be a list')
    return event


def read(path: Path) -> dict:
    if not path.exists():
        return {'schema': 2, 'events': []}
    data = json.loads(path.read_text())
    if data.get('schema') not in (1, 2) or not isinstance(data.get('events'), list):
        raise ValueError(f'invalid ledger: {path}')
    if data['schema'] in (1, 2):
        # Conservative migration preserves old rows while making their missing
        # provenance explicit; never synthesize hashes or source commits.
        for e in data['events']:
            e.setdefault('suite', 'UNKNOWN: legacy ledger omitted suite')
            e.setdefault('effective_flags', [])
            e.setdefault('profile_content_sha256', 'UNKNOWN: legacy profile recipe not content-bound')
            e.setdefault('attempt_id', hashlib.sha256(json.dumps(e, sort_keys=True).encode()).hexdigest())
            e['evidence'] = [{'path': item, 'sha256': 'UNKNOWN: legacy event did not bind evidence content'}
                             if isinstance(item, str) else item for item in e.get('evidence', [])]
            e.setdefault('selection_member_id', 'UNKNOWN: legacy event did not bind exact selection')
            e.setdefault('executed_at_utc', execution_utc(e.get('executed_at', ''))[0])
            e.setdefault('execution_timestamp_basis', 'UNKNOWN: legacy event timezone basis not retained')
            e.setdefault('implementation_dirty_state', e.pop('dirty_state', 'UNKNOWN: legacy event omitted dirty state'))
            e.setdefault('implementation_source_fingerprint', e.pop('source_fingerprint', 'UNKNOWN: legacy source fingerprint unavailable'))
            e.setdefault('harness_source_commit', 'UNKNOWN: legacy harness commit unavailable')
            e.setdefault('harness_dirty_state', 'UNKNOWN: legacy harness dirty state unavailable')
            e.setdefault('harness_source_fingerprint', 'UNKNOWN: legacy harness fingerprint unavailable')
            e.setdefault('selection_id', 'UNKNOWN: legacy selection was not explicitly named')
            e.setdefault('selection_name', 'UNKNOWN: legacy selection name unavailable')
            e.setdefault('selection_definition', {})
        data['schema'] = 2
    for event in data['events']:
        event.setdefault('execution_id', 'UNKNOWN: retained ledger record predates physical execution identity')
        event.setdefault('execution_identity_basis', 'UNKNOWN: execution identity was not captured for this record')
        source_fingerprint = event.get('implementation_source_fingerprint', '')
        if ('accepted artifact manifest sha256:' in str(source_fingerprint)
                or str(source_fingerprint).startswith('accepted-bindings:')):
            event.setdefault('artifact_bindings', {})['legacy_mislabelled_source_fingerprint'] = source_fingerprint
            event['implementation_source_fingerprint'] = 'UNKNOWN: retained value was an artifact manifest hash, not a source fingerprint'
        validate(event)
    return data


def sha(path: Path) -> str:
    h = hashlib.sha256()
    with path.open('rb') as f:
        for block in iter(lambda: f.read(1024 * 1024), b''):
            h.update(block)
    return h.hexdigest()


def execution_utc(raw: str) -> tuple[str, str]:
    """Use only a timestamp with an explicit offset; never guess historical TZ."""
    try:
        value = datetime.fromisoformat(raw.strip())
        if value.tzinfo is None:
            raise ValueError('timestamp has no timezone')
        return value.astimezone(timezone.utc).isoformat(), 'retained timestamp carries explicit timezone offset'
    except (ValueError, TypeError):
        return 'UNKNOWN: no retained timezone-qualified execution timestamp', 'UNKNOWN: timestamp timezone was not captured'


def exact_compiler_arguments(line: str, test: str) -> tuple[list[str], list[str]]:
    """Reuse the maintained runner's conservative shell-command parser."""
    try:
        tokens = shlex.split(line, posix=True)
        adapter = next(token for token in tokens if token.endswith('ghc_testsuite_compiler_adapter.py'))
        args = list(observed_compiler_arguments(line, adapter))
        flags = []
        skip_output = False
        for arg in args:
            if skip_output:
                skip_output = False
            elif arg == '-o':
                skip_output = True
            elif not arg.lower().endswith(('.hs', '.lhs', '.hsc', '.c', '.cmm')):
                flags.append(arg)
        return flags, args
    except (ValueError, StopIteration, Refused):
        return ['UNKNOWN: compiler arguments were not safely parseable'], []


def ingest(run: Path, binding_path: Path | None, repo: Path, request_path: Path | None = None) -> list[dict]:
    """Strict evidence importer used by the CLI; old ingest is retained for schema migration."""
    request_path = request_path or next((run / n for n in ('run-request.json', 'inputs.json') if (run / n).is_file()), run / 'run-request.json')
    request = json.loads(request_path.read_text()) if request_path.is_file() else {}
    inv_path, result_path, out_path, err_path = (run / name for name in ('invocation.json', 'result.json', 'stdout.log', 'stderr.log'))
    inv = json.loads(inv_path.read_text()) if inv_path.is_file() else {'argv': [], 'env': {}}
    result = json.loads(result_path.read_text())
    stdout = out_path.read_text(errors='replace') if out_path.is_file() else ''
    stderr = err_path.read_text(errors='replace') if err_path.is_file() else ''
    if request and (request.get('ghc_revision') or request.get('upstream_revision')) != GHC_REV:
        raise ValueError('request GHC revision does not match pinned upstream revision')
    selected = list(request.get('selected_requests', []))
    if not selected and request.get('selected_case'):
        selected = [request['selected_case']]
    selectors = re.findall(r'=====>\s+([A-Za-z0-9_.-]+)\(([^)]+)\)', stdout)
    if not selected and not selectors:
        # A retained pytest selector is sufficient to record a pre-harness
        # BLOCKED attempt, but never to claim discovery or a test outcome.
        argv_text = ' '.join(str(token) for token in inv.get('argv', []))
        selected = re.findall(r'test_([A-Za-z0-9_.-]+)_normal\b', argv_text)
        if not selected:
            selected = re.findall(r'test_([A-Za-z0-9_.-]+)_normal\s*\(', stdout + '\n' + stderr)
        selected = list(dict.fromkeys(selected))
    if not selectors and not selected:
        raise ValueError('no retained official selector or named request; cannot classify this run')
    if not binding_path:
        supplied = request.get('installation_provenance', {}).get('accepted_bindings_path')
        if supplied:
            binding_path = Path(supplied)
    manifest = json.loads(binding_path.read_text()) if binding_path and binding_path.is_file() else {}
    tip = manifest.get('source_tip', 'UNKNOWN: no accepted artifact source tip')
    files = manifest.get('files', {})
    artifact_paths = {'native_driver': 'bin/jvm-unknown-java25-ghc-native', 'driver': 'bin/jvm-unknown-java25-ghc',
                      'compiler_jar': 'libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar', 'rts_jar': 'libexec/ghc-jvm/jvm/ghc-jvm-rts.jar',
                      'frontend': 'libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend', 'module_envelope': 'libexec/ghc-jvm/module-envelope',
                      'planner': 'libexec/ghc-jvm/metadata-planner', 'supervisor': 'libexec/ghc-jvm/supervisor',
                      'boot_archive': 'share/ghc-jvm/boot-archive.jar'}
    artifact_bindings = {name: files.get(path, f'UNKNOWN: no accepted binding for {path}') for name, path in artifact_paths.items()}
    install_prov = request.get('installation_provenance', {})
    argv_text = ' '.join(map(str, inv.get('argv', [])))
    compiler_match = re.search(r'GHC_JVM_TEST_COMPILER=([^\s]+)', argv_text)
    compiler_path = compiler_match.group(1) if compiler_match else inv.get('env', {}).get('GHC_JVM_TEST_COMPILER', '')
    invocation_prefix = str(Path(compiler_path).resolve().parent.parent) if compiler_path else ''
    request_prefix = install_prov.get('prefix', '')
    expected_prefix = str(Path(manifest.get('prefix', '')).resolve()) if manifest.get('prefix') else ''
    has_actual_prefix_binding = bool(request_prefix or invocation_prefix)
    prefix_matches = bool(expected_prefix and has_actual_prefix_binding
                          and (not request_prefix or str(Path(request_prefix).resolve()) == expected_prefix)
                          and (not invocation_prefix or invocation_prefix == expected_prefix))
    captured = {}
    captured_components = install_prov.get('installed_component_bindings', {})
    if captured_components:
        captured = {str(k): v for k, v in captured_components.items()}
    elif isinstance(request.get('files'), dict):
        captured = {str(k).removeprefix('installed:'): (v.get('sha256') if isinstance(v, dict) else v)
                    for k, v in request['files'].items() if str(k).startswith('installed:')}
    elif prefix_matches and expected_prefix:
        # For legacy retained runs, bind current bytes only when every required
        # component is still present and matches the original accepted manifest.
        captured = {relative: sha(Path(expected_prefix) / relative) for relative in artifact_paths.values()
                    if (Path(expected_prefix) / relative).is_file()}
    component_match = bool(prefix_matches and all(
        path in files and files[path] == captured.get(path) for path in artifact_paths.values()))
    installed_commit = 'UNKNOWN: artifact prefix/component bytes do not verify against accepted manifest'
    if component_match:
        try:
            if str(tip).startswith('UNKNOWN:'):
                raise subprocess.CalledProcessError(128, ['git', 'rev-parse'])
            installed_commit = subprocess.check_output(['git', 'rev-parse', '--verify', str(tip) + '^{commit}'], cwd=repo, text=True, stderr=subprocess.DEVNULL).strip()
        except (OSError, subprocess.CalledProcessError):
            installed_commit = f'UNKNOWN: cannot resolve artifact source tip {tip!r}'
    binding_sha = sha(binding_path) if binding_path and binding_path.is_file() else 'UNKNOWN: original accepted-bindings.json missing'
    artifact_bindings['accepted_manifest_sha256'] = binding_sha
    artifact_bindings['accepted_manifest_provenance'] = manifest.get('provenance', 'accepted-bindings.json retained') if binding_path else 'UNKNOWN: no accepted manifest'
    request_hash = sha(request_path) if request_path.is_file() else 'UNKNOWN: no per-attempt request record'
    profile_bindings = request.get('profile_bindings', {})
    profiles = {'compiler': profile_bindings.get('compiler', 'UNKNOWN: compiler profile bytes not captured at attempt time'),
                'runtime': profile_bindings.get('runtime', 'UNKNOWN: runtime profile bytes not captured at attempt time')}
    profile_known = all(re.fullmatch(r'[0-9a-f]{64}', str(value)) for value in profiles.values())
    profile_sha = hashlib.sha256(json.dumps(profiles, sort_keys=True).encode()).hexdigest() if profile_known else 'UNKNOWN: incomplete profile-content binding'
    profile_paths = request.get('profile_paths', {})
    evidence_paths = [p for p in (inv_path, result_path, out_path, err_path, request_path) if p.is_file()]
    evidence = [{'path': str(p.resolve()), 'sha256': sha(p)} for p in evidence_paths]
    start_match = re.search(r'Beginning test run at (.+)', stdout)
    raw_time = start_match.group(1).strip() if start_match else 'UNKNOWN: upstream run start absent'
    utc_time, time_basis = execution_utc(request.get('attempt_started_at_utc', ''))
    suite_request = request.get('directory', '') or request.get('selected_directory', '')
    if suite_request in ('codeGen', 'primops'):
        suite_request += '/should_run'
    case_bindings = request.get('case_bindings', {})
    all_t_sha = request.get('upstream_all_t_sha256') or next((v for k, v in case_bindings.items() if k.endswith('/all.T')), '')
    requested_selection = request.get('named_selection', {})
    requested_members = requested_selection.get('members', [])
    named_selection_known = bool(requested_selection.get('name') and requested_members and all_t_sha)
    requested_by_test = {str(m.get('test')): m for m in requested_members}
    effective_by_test = {}
    for test, way in selectors:
        if way != 'normal':
            continue
        command = next((line for line in stdout.splitlines()
                        if 'ghc_testsuite_compiler_adapter.py' in line
                        and re.search(r'\s-o\s+' + re.escape(test) + r'(?:\s|$)', line)), '')
        effective_by_test[test] = exact_compiler_arguments(command, test) if command else (
            ['UNKNOWN: no compiler command'], [])
    profile_sha = hashlib.sha256(json.dumps(profiles, sort_keys=True).encode()).hexdigest() if profile_known else 'UNKNOWN: incomplete profile-content binding'
    selection_members = []
    for test in dict.fromkeys(selected or [str(m.get('test')) for m in requested_members]) if named_selection_known else []:
        requested_member = requested_by_test.get(test, {})
        flags, compiler_args = effective_by_test.get(test, (['UNKNOWN: test was not compiled'], []))
        selection_members.append({'test': test, 'way': 'normal',
                                  'requested_flags': requested_member.get('requested_flags', request.get('requested_flags', [])),
                                  'effective_flags': flags, 'compiler_arguments': compiler_args,
                                  'profile_content_sha256': profile_sha})
    selection_material = {'name': requested_selection.get('name', 'UNKNOWN: no named selection'),
                          'upstream_revision': GHC_REV, 'suite': suite_request or 'UNKNOWN: suite missing',
                          'all_t_sha256': all_t_sha or 'UNKNOWN: pinned all.T hash missing',
                          'profile_bindings': profiles, 'members': selection_members}
    selection_id = (hashlib.sha256(json.dumps(selection_material, sort_keys=True).encode()).hexdigest()
                    if named_selection_known and profile_known and selection_members else 'UNKNOWN: no explicit pinned selection or complete profile')
    selection = {**selection_material, 'id': selection_id}
    for member in selection['members']:
        member['id'] = hashlib.sha256(json.dumps({'selection_id': selection_id, **member}, sort_keys=True).encode()).hexdigest() if not selection_id.startswith('UNKNOWN:') else 'UNKNOWN: selection definition is incomplete'
    complete = []

    def make_event(test, way, index, outcome, flags, compiler_args, discovered, phase='NONE', detail=''):
        suite = suite_request or ('codeGen/should_run' if str(test).startswith('cgrun') else 'primops/should_run')
        all_t = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests') / suite / 'all.T'
        selection_all_t_sha = all_t_sha or (sha(all_t) if all_t.is_file() else 'UNKNOWN: no pinned all.T binding')
        source_member = bool(all_t.is_file() and re.search(r"test\s*\(\s*['\"]" + re.escape(str(test)) + r"['\"]", all_t.read_text(errors='replace')))
        recipe = {'way': way, 'flags': flags, 'compiler_arguments': compiler_args,
                  'profile_paths': profile_paths, 'profile_sha256': profile_sha}
        request_impl = request.get('implementation_provenance', request.get('implementation', {}))
        install_prov = request.get('installation_provenance', {})
        actual_selected = selected or [request.get('selected_case')]
        selection_for_event = selection
        member = next((m for m in selection.get('members', []) if m.get('test') == str(test) and m.get('way') == way), None)
        request_flags_match = bool(member and member.get('effective_flags') == flags
                                   and member.get('compiler_arguments') == compiler_args)
        member_id = (member.get('id') if member and profile_known and request_flags_match and way == 'normal'
                     else 'UNKNOWN: exact member recipe/profile is not reconciled')
        event_selection_id = selection_for_event.get('id', 'UNKNOWN: no retained named selection definition')
        if not profile_known or event_selection_id.startswith('UNKNOWN:'):
            event_selection_id = 'UNKNOWN: selection profile or definition is incomplete'
        event = {'test': str(test), 'suite': suite, 'way': way, 'effective_flags': flags,
                 'compiler_arguments': compiler_args, 'profile': json.dumps(recipe, sort_keys=True),
                 'profile_content_sha256': profile_sha, 'recipe': json.dumps(recipe, sort_keys=True),
                 'ghc_source_rev': GHC_REV, 'upstream_all_t_sha256': selection_all_t_sha,
                 'source_membership': source_member, 'discovered': bool(discovered and source_member),
                 'discovery_evidence': 'official test/way marker in retained run output' if discovered and source_member else 'UNKNOWN: request/source membership alone is not official discovery',
                 'artifact_bindings': {**artifact_bindings, 'accepted_files_manifest_sha256': hashlib.sha256(json.dumps(files, sort_keys=True).encode()).hexdigest() if files else 'UNKNOWN: no accepted artifact file map',
                                       'run_request_sha256': request_hash, 'request_bound_installed_files': request.get('files', {})},
                 'outcome': outcome, 'failure_phase': phase, 'failure_detail': detail,
                 'outer_postcheck': 'ERROR' if result.get('exit_code') not in (None, 0) and outcome == 'PASS' else ('PASS' if result.get('exit_code') == 0 else 'ERROR'),
                 'outer_status_scope': 'outer invocation result; independent from official test/way result',
                 'evidence': evidence, 'implementation_commit': installed_commit,
                 'implementation_dirty_state': (install_prov.get('dirty_state', manifest.get('dirty_state', 'UNKNOWN: install dirty state not retained'))
                                                if component_match else 'UNKNOWN: installation manifest not bound to actual compiler/components'),
                 'implementation_source_fingerprint': 'UNKNOWN: installed source-tree fingerprint was not retained',
                 'artifact_binding_verification': 'accepted manifest prefix and required component bytes matched' if component_match else 'UNKNOWN: actual prefix/component bytes not reconciled',
                 'harness_source_commit': request_impl.get('harness_source_commit', request_impl.get('implementation_commit', 'UNKNOWN: harness checkout commit not captured')),
                 'harness_dirty_state': request_impl.get('harness_dirty_state', request_impl.get('dirty_state', 'UNKNOWN: harness dirty state not captured')),
                 'harness_source_fingerprint': request_impl.get('harness_source_fingerprint', request_impl.get('source_fingerprint_sha256', 'UNKNOWN: harness source fingerprint not captured')),
                 'request_selected': str(test) in actual_selected,
                 'selection_name': selection.get('name', 'UNKNOWN: no named selection'),
                 'selection_id': event_selection_id, 'selection_definition': selection_for_event,
                 'selection_member_id': member_id,
                 'skip_attribution_basis': ('single normal selector and authoritative upstream skipped counter'
                                            if way == 'g1' else 'NOT_APPLICABLE'),
                 'executed_at': raw_time, 'executed_at_utc': utc_time, 'execution_timestamp_basis': time_basis,
                 'execution_seconds': result.get('wall_seconds'), 'harness_exit_code': result.get('exit_code'),
                 'official_summary': outcome, 'execution_id': 'UNKNOWN: no official selector observed',
                 'execution_identity_basis': 'UNKNOWN: physical test-way execution could not be bound',
                 'attempt_id': ''}
        run_result_hashes = {Path(item['path']).name: item['sha256'] for item in evidence
                             if Path(item['path']).name in ('result.json', 'stdout.log', 'stderr.log')}
        if discovered and {'result.json', 'stdout.log', 'stderr.log'} <= run_result_hashes.keys():
            execution_material = {'result_stdout_stderr_sha256': run_result_hashes,
                                  'test': str(test), 'way': way, 'occurrence': index}
            event['execution_id'] = hashlib.sha256(json.dumps(execution_material, sort_keys=True).encode()).hexdigest()
            event['execution_identity_basis'] = 'hash of retained result/stdout/stderr plus test, way and occurrence; excludes outcome and artifact manifest'
        identity_blob = {'test': str(test), 'suite': suite, 'way': way, 'outcome': outcome,
                         'evidence': evidence, 'selection': selection_for_event, 'accepted_bindings': binding_sha,
                         'ledger_interpretation_version': 2}
        event['attempt_id'] = hashlib.sha256(json.dumps(identity_blob, sort_keys=True).encode()).hexdigest()
        return event

    normal_count = sum(way == 'normal' for _, way in selectors)
    pass_count = int((re.search(r'(\d+) expected passes', stdout) or [None, '0'])[1])
    failed_cases = {(test, way) for test, way in selectors
                    if re.search(r'\*\*\* unexpected failure for ' + re.escape(test) + r'\(' + re.escape(way) + r'\)', stdout)}
    reconciled_pass_count = normal_count - sum(way == 'normal' for _, way in failed_cases)
    for index, (test, way) in enumerate(selectors):
        section_start = re.search(r'=====>\s+' + re.escape(test) + r'\(' + re.escape(way) + r'\)', stdout)
        section = stdout[section_start.start():] if section_start else ''
        end = re.search(r'=====>\s+[A-Za-z0-9_.-]+\([^)]+\)|SUMMARY for', section[1:])
        if end:
            section = section[:end.start() + 1]
        failed = (test, way) in failed_cases
        if way == 'normal' and not failed and pass_count == reconciled_pass_count:
            outcome = 'PASS'
        elif failed:
            outcome = 'FAIL'
        else:
            outcome = 'BLOCKED'
        phase, detail = 'NONE', ''
        if outcome == 'FAIL':
            if 'Compile failed' in section or 'source-to-jar refused' in section:
                phase = 'COMPILE'
            elif 'Wrong exit code' in section or 'runtime' in section.lower():
                phase = 'RUNTIME'
            else:
                phase = 'OFFICIAL_HARNESS_FAILURE'
            found = re.search(r'source-to-jar refused[^\n]*', section) or re.search(r'(?:Compile failed|Wrong exit code)[^\n]*', section)
            detail = found.group(0) if found else 'UNKNOWN: per-test reason absent'
        command = next((line for line in stdout.splitlines() if 'ghc_testsuite_compiler_adapter.py' in line and re.search(r'\s-o\s+' + re.escape(test) + r'(?:\s|$)', line)), '')
        flags, compiler_args = exact_compiler_arguments(command, test) if command else (['UNKNOWN: no compiler command'], [])
        record = make_event(test, way, index, outcome, flags, compiler_args, bool(section_start), phase, detail)
        complete.append(record)
        single_case_scope = (len(selectors) == 1 and normal_count == 1
                             and (not selected or selected == [test]))
        if single_case_scope and '1 were skipped' in stdout and way == 'normal':
            complete.append(make_event(test, 'g1', f'{index}:g1', 'SKIPPED', flags, compiler_args, False))
    observed = {test for test, _ in selectors}
    for index, test in enumerate(selected):
        if test in observed:
            continue
        status = 'BLOCKED' if result.get('exit_code') not in (None, 0) else 'NOT_RUN'
        complete.append(make_event(test, 'normal', f'notrun:{index}', status,
                                   ['UNKNOWN: test was not compiled'], [], False,
                                   'SETUP_OR_DISCOVERY', 'requested case did not reach official test marker'))
    return complete


def report(data: dict, current: str) -> dict:
    all_events = data['events']
    events = [e for e in all_events if not e.get('superseded_by')]
    # UTC wall-clock timestamps are comparable across process and host boots;
    # monotonic counters are retained for diagnostics only and never order runs.
    def timestamp(event):
        try:
            value = datetime.fromisoformat(event['executed_at_utc'])
            return value.timestamp()
        except (KeyError, ValueError, TypeError):
            return None
    groups = {}
    for position, event in enumerate(events):
        groups.setdefault(identity(event), []).append((position, event))
    def most_recent(records):
        dated = [(timestamp(e), position, e) for position, e in records if timestamp(e) is not None]
        if len(dated) == len(records):
            dated.sort(key=lambda x: x[0])
            selected = dict(dated[-1][2])
            if len(dated) > 1 and dated[-1][0] == dated[-2][0] and dated[-1][2]['outcome'] != dated[-2][2]['outcome']:
                selected['outcome'] = 'BLOCKED'
                selected['ordering_status'] = 'UNKNOWN: equal UTC timestamps cannot order conflicting attempts'
        elif len(records) == 1:
            selected = dict(records[0][1])
        else:
            selected = dict(records[-1][1])
            selected['outcome'] = 'BLOCKED'
            selected['ordering_status'] = 'UNKNOWN: one or more attempts lack comparable UTC time'
        selected['freshness'] = 'current' if selected['implementation_commit'] == current else 'carried/stale or unknown artifact commit'
        return selected
    latest = [most_recent(records) for records in groups.values()]
    counts = {status: sum(e['outcome'] == status for e in latest) for status in sorted(STATUSES)}
    chron = sorted(((timestamp(e), pos, e) for pos, e in enumerate(events) if timestamp(e) is not None), key=lambda x: x[0])
    latest_event = chron[-1][2] if chron else None
    attributable = latest_event['implementation_commit'] if latest_event else 'UNKNOWN: no event has a comparable absolute execution timestamp'
    # A cohort name must not hide a later result for the same test recipe.
    # Keep cohort snapshots separate from the global latest-result index.
    selection_events = {}
    unresolved_selection_attempts = [e for e in latest
        if not re.fullmatch(r'[0-9a-f]{64}', str(e.get('selection_id', '')))]
    for position, event in enumerate(events):
        sid = event.get('selection_id', 'UNKNOWN: no selection id')
        if re.fullmatch(r'[0-9a-f]{64}', str(sid)):
            selection_events.setdefault(sid, {}).setdefault(identity(event), []).append((position, event))
    selection_reports = []
    for sid, member_attempts in selection_events.items():
        rows = [most_recent(records) for records in member_attempts.values()]
        definition = next((e.get('selection_definition') for e in rows if e.get('selection_definition')), {})
        members = definition.get('members', [])
        row_by_member = {e.get('selection_member_id'): e for e in rows if re.fullmatch(r'[0-9a-f]{64}', str(e.get('selection_member_id', '')))}
        member_rows = []
        for member in members:
            row = row_by_member.get(member.get('id'))
            member_rows.append({'member': member, 'outcome': row.get('outcome') if row else 'NOT_RUN',
                                'discovered': bool(row and row.get('discovered')), 'implementation_commit': row.get('implementation_commit') if row else 'UNKNOWN: no attempt outcome',
                                'failure_phase': row.get('failure_phase') if row else 'NOT_RUN'})
        n = sum(item['outcome'] == 'PASS' for item in member_rows)
        m = len(members)
        complete_members = bool(m and len(member_rows) == m and all(item['discovered'] for item in member_rows)
                                and all(re.fullmatch(r'[0-9a-f]{64}', str(item['member'].get('profile_content_sha256', ''))) for item in member_rows)
                                and all(isinstance(item['member'].get('effective_flags'), list)
                                        and not any(str(flag).startswith('UNKNOWN:') for flag in item['member']['effective_flags'])
                                        for item in member_rows))
        selection_reports.append({'name': definition.get('name', 'UNKNOWN: selection name missing'), 'id': sid,
                                  'N_over_M': f'{n}/{m}' if complete_members else 'UNAVAILABLE: named members not all officially discovered with exact profile recipe',
                                  'passed': n, 'members': m, 'members_detail': member_rows,
                                  'all_t_sha256': definition.get('all_t_sha256', 'UNKNOWN: selection manifest omitted all.T hash')})
    known_execution_ids = {e.get('execution_id') for e in events if e.get('discovered') is True
                           and re.fullmatch(r'[0-9a-f]{64}', str(e.get('execution_id', '')))}
    unknown_execution_records = sum(e.get('discovered') is True
                                    and not re.fullmatch(r'[0-9a-f]{64}', str(e.get('execution_id', ''))) for e in events)
    overall_fraction = (selection_reports[0]['N_over_M'] if len(selection_reports) == 1 else
                        'UNAVAILABLE: no named pinned selection reconciled' if not selection_reports else
                        'UNAVAILABLE: report each named selection separately')
    return {'schema': 2, 'working_tree_head': current,
            'current_source_commit': current,
            'latest_attributable_implementation_commit': attributable,
            'known_attributable_implementation_commits': sorted({e['implementation_commit'] for e in events
                if re.fullmatch(r'[0-9a-f]{40}', str(e.get('implementation_commit', '')))}),
            'distinct_test_way_profile_count': sum(not str(e.get('profile_content_sha256', '')).startswith('UNKNOWN:') for e in latest),
            'unresolved_profile_attempts': sum(str(e.get('profile_content_sha256', '')).startswith('UNKNOWN:') for e in latest),
            'latest_outcomes_by_recipe_or_unresolved_attempt': counts,
            'retained_records': len(all_events), 'active_test_way_records': len(events),
            'superseded_records': len(all_events) - len(events),
            'physical_test_way_executions': {'count': len(known_execution_ids) if not unknown_execution_records else None,
                'known_execution_ids': len(known_execution_ids),
                'unknown_execution_records': unknown_execution_records,
                'status': 'COMPLETE' if not unknown_execution_records else 'PARTIAL: legacy or pre-harness records lack execution identity'},
            'record_count_semantics': 'retained_records counts immutable ledger event records, including superseded metadata revisions; it is not a run or execution count',
            'latest': latest,
            'known_discovered_normal_attempts': sum(e.get('discovered') is True and e.get('way') == 'normal' for e in events),
            'named_pinned_discovered_selection': {'N_over_M': overall_fraction,
                'selection_count': len(selection_reports), 'selections': selection_reports,
                'unresolved_historical_attempts': unresolved_selection_attempts,
                'basis': 'explicit named selection id and members, pinned all.T binding, official discovery marker, effective flags, and profile content'},
            'summary_note': 'Historical artifact outcomes are tied to per-attempt bindings; direct diagnostics are excluded. UNKNOWN bindings never qualify as current.'}


def identity(e):
    key = (e['ghc_source_rev'], e['suite'], e['test'], e['way'],
           tuple(e['effective_flags']), e['profile_content_sha256'], e.get('recipe', 'UNKNOWN: recipe not recorded'))
    if str(e['profile_content_sha256']).startswith('UNKNOWN:') or not re.fullmatch(r'[0-9a-f]{64}', str(e.get('selection_member_id', 'UNKNOWN'))):
        return key + (e['attempt_id'],)
    return key


def selection_identity(e):
    return (e['ghc_source_rev'], e['suite'], e['test'], e['way'], tuple(e['effective_flags']),
            e.get('profile_content_sha256', 'UNKNOWN'), e.get('recipe', 'UNKNOWN'))


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--ledger', type=Path, default=DEFAULT)
    sub = parser.add_subparsers(dest='command', required=True)
    add = sub.add_parser('add', help='append one validated event from a JSON file')
    add.add_argument('event', type=Path)
    imp = sub.add_parser('ingest', help='idempotently import retained official-run evidence')
    imp.add_argument('run', type=Path)
    imp.add_argument('--bindings', type=Path, help='accepted-bindings.json, when retained')
    imp.add_argument('--repo', type=Path, default=Path.cwd())
    imp.add_argument('--request', type=Path, help='retained run-request.json from scripts/ghc_testsuite_run.py')
    imp.add_argument('--cursor', type=Path)
    show = sub.add_parser('report', help='print cumulative machine-readable summary')
    show.add_argument('--repo', type=Path, default=Path.cwd())
    show.add_argument('--cursor', type=Path)
    args = parser.parse_args(argv)
    try:
        data = read(args.ledger)
        if getattr(args, 'repo', None) == Path('CURRENT'):
            args.repo = Path.cwd()
        if args.command == 'add':
            event = validate(json.loads(args.event.read_text()))
            candidates = [event]
        elif args.command == 'ingest':
            candidates = ingest(args.run, args.bindings, args.repo, args.request)
        else:
            candidates = []
        if candidates:
            args.ledger.parent.mkdir(parents=True, exist_ok=True)
            seen = {e['attempt_id'] for e in data['events']}
            for event in candidates:
                prior = next((e for e in data['events'] if e['attempt_id'] == event['attempt_id']), None)
                if prior is not None and json.dumps(prior, sort_keys=True) != json.dumps(event, sort_keys=True):
                    raise ValueError(f"attempt ID collision with different evidence: {event['attempt_id']}")
                if event['attempt_id'] not in seen:
                    data['events'].append(event)
                    seen.add(event['attempt_id'])
            args.ledger.write_text(json.dumps(data, indent=2, sort_keys=True) + '\n')
        if args.command in ('ingest', 'report'):
            current = git_commit(args.repo)
            result = report(data, current)
            latest = result['latest']
            cursor = args.cursor or DEFAULT_CURSOR
            previous = json.loads(cursor.read_text()) if cursor.exists() else {'events': 0, 'latest': {}}
            old = previous.get('latest', {})
            current_latest = {hashlib.sha256(json.dumps(identity(e), sort_keys=True).encode()).hexdigest(): e for e in latest}
            result['since_previous_report'] = {'new_passes': [], 'regressions': [],
                'comparison_basis': 'previous report cursor' if cursor.exists() else 'initial ledger baseline',
                'scope': 'newly visible ledger results; historical imports are not new implementation progress'}
            for k, e in current_latest.items():
                before = old.get(k)
                if e['outcome'] == 'PASS' and (not before or before.get('outcome') != 'PASS'):
                    result['since_previous_report']['new_passes'].append(e['test'])
                if before and before.get('outcome') == 'PASS' and e['outcome'] != 'PASS':
                    result['since_previous_report']['regressions'].append({'test': e['test'], 'outcome': e['outcome']})
            print(json.dumps(result, indent=2, sort_keys=True))
            cursor.parent.mkdir(parents=True, exist_ok=True)
            cursor.write_text(json.dumps({'events': len(data['events']), 'latest': current_latest}, indent=2, sort_keys=True) + '\n')
    except (OSError, json.JSONDecodeError, ValueError) as exc:
        print(f'ghc-testsuite-ledger: {exc}', file=sys.stderr)
        return 2
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
