#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Append-only, provenance-aware ledger for official upstream GHC testsuite runs."""
from __future__ import annotations

import argparse
from datetime import datetime, timezone
import json
from pathlib import Path
import subprocess
import sys

DEFAULT = Path('state/ghc-testsuite/ledger.json')
STATUSES = {'PASS', 'FAIL', 'BLOCKED', 'SKIPPED', 'NOT_RUN'}


def git_commit(repo: Path) -> str:
    try:
        return subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=repo, text=True).strip()
    except (OSError, subprocess.CalledProcessError):
        return 'UNKNOWN: git HEAD unavailable'


def validate(event: dict) -> dict:
    required = ('test', 'way', 'profile', 'ghc_source_rev', 'artifact_bindings',
                'outcome', 'evidence', 'implementation_commit', 'executed_at')
    missing = [key for key in required if key not in event]
    if missing:
        raise ValueError('missing fields: ' + ', '.join(missing))
    if event['outcome'] not in STATUSES:
        raise ValueError('outcome must be one of ' + ', '.join(sorted(STATUSES)))
    for key in ('test', 'way', 'profile', 'ghc_source_rev', 'implementation_commit', 'executed_at'):
        if not isinstance(event[key], str) or not event[key]:
            raise ValueError(f'{key} must be a non-empty string (use UNKNOWN: reason)')
    if not isinstance(event['artifact_bindings'], dict) or not isinstance(event['evidence'], list):
        raise ValueError('artifact_bindings must be an object and evidence a list')
    if not isinstance(event.get('effective_flags', []), list):
        raise ValueError('effective_flags must be a list')
    return event


def read(path: Path) -> dict:
    if not path.exists():
        return {'schema': 1, 'events': []}
    data = json.loads(path.read_text())
    if data.get('schema') != 1 or not isinstance(data.get('events'), list):
        raise ValueError(f'invalid ledger: {path}')
    for event in data['events']:
        validate(event)
    return data


def report(data: dict, current: str) -> dict:
    events = data['events']
    # Distinct identity includes way and exact recipe/profile. Latest event wins;
    # therefore a later failure cannot be hidden by an earlier pass.
    latest = {}
    for event in events:
        key = (event['ghc_source_rev'], event['test'], event['way'], event['profile'])
        latest[key] = event
    counts = {status: sum(e['outcome'] == status for e in latest.values()) for status in sorted(STATUSES)}
    transitions = {'new_passes': [], 'regressions': []}
    history = {}
    for e in events:
        k = (e['ghc_source_rev'], e['test'], e['way'], e['profile'])
        old = history.get(k)
        if e['outcome'] == 'PASS' and (old is None or old['outcome'] != 'PASS'):
            transitions['new_passes'].append({'test': e['test'], 'way': e['way'], 'profile': e['profile'], 'implementation_commit': e['implementation_commit']})
        if old is not None and old['outcome'] == 'PASS' and e['outcome'] != 'PASS':
            transitions['regressions'].append({'test': e['test'], 'way': e['way'], 'profile': e['profile'], 'outcome': e['outcome'], 'implementation_commit': e['implementation_commit']})
        history[k] = e
    attributed = next((e['implementation_commit'] for e in reversed(events)
                       if len(e['implementation_commit']) == 40
                       and all(c in '0123456789abcdef' for c in e['implementation_commit'].lower())),
                      'UNKNOWN: no ledger event has a full attributable implementation commit')
    return {'schema': 1, 'working_tree_head': current,
            'latest_attributable_implementation_commit': attributed,
            'distinct_test_way_profile_count': len(latest), 'latest_outcomes': counts,
            'events': len(events), 'latest': list(latest.values()), 'transitions': transitions,
            'summary_note': 'Historical records remain tied to their recorded commit/artifacts; unbound evidence is UNKNOWN and not current qualification.'}


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--ledger', type=Path, default=DEFAULT)
    sub = parser.add_subparsers(dest='command', required=True)
    add = sub.add_parser('add', help='append one validated event from a JSON file')
    add.add_argument('event', type=Path)
    show = sub.add_parser('report', help='print cumulative machine-readable summary')
    show.add_argument('--repo', type=Path, default=Path.cwd())
    args = parser.parse_args(argv)
    try:
        data = read(args.ledger)
        if args.command == 'add':
            event = validate(json.loads(args.event.read_text()))
            args.ledger.parent.mkdir(parents=True, exist_ok=True)
            data['events'].append(event)
            args.ledger.write_text(json.dumps(data, indent=2, sort_keys=True) + '\n')
        else:
            print(json.dumps(report(data, git_commit(args.repo)), indent=2, sort_keys=True))
    except (OSError, json.JSONDecodeError, ValueError) as exc:
        print(f'ghc-testsuite-ledger: {exc}', file=sys.stderr)
        return 2
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
