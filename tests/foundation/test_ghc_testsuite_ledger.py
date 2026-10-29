# SPDX-License-Identifier: Apache-2.0
import importlib.util
from pathlib import Path
import unittest

SCRIPT = Path(__file__).resolve().parents[2] / 'scripts/ghc_testsuite_ledger.py'
spec = importlib.util.spec_from_file_location('ledger', SCRIPT)
ledger = importlib.util.module_from_spec(spec)
spec.loader.exec_module(ledger)


def event(outcome='PASS', commit='abc'):
    return {'test': 'cgrun003', 'way': 'normal', 'profile': 'normal:-O0',
            'ghc_source_rev': '2c2ebfa8a18a017f023d3681efc98e6731281abd',
            'artifact_bindings': {'compiler': 'sha256:abc', 'rts': 'sha256:def'},
            'effective_flags': ['-O0'], 'outcome': outcome, 'evidence': ['/tmp/result.json'],
            'implementation_commit': commit, 'executed_at': '2026-10-30T00:00:00Z'}


class LedgerTest(unittest.TestCase):
    def test_latest_event_wins_and_recipe_profile_splits(self):
        data = {'schema': 1, 'events': [event(), event('FAIL'), {**event(), 'profile': 'normal:-O2'}]}
        out = ledger.report(data, 'newhead')
        self.assertEqual(out['events'], 3)
        self.assertEqual(out['distinct_test_way_profile_count'], 2)
        self.assertEqual(out['latest_outcomes']['FAIL'], 1)
        self.assertEqual(out['latest_outcomes']['PASS'], 1)

    def test_unknown_provenance_is_explicit_and_valid(self):
        e = event(commit='UNKNOWN: retained evidence does not bind source commit')
        self.assertTrue(ledger.validate(e)['implementation_commit'].startswith('UNKNOWN:'))

    def test_status_and_required_provenance_are_enforced(self):
        with self.assertRaises(ValueError):
            ledger.validate(event('MAYBE'))
        e = event()
        del e['artifact_bindings']
        with self.assertRaises(ValueError):
            ledger.validate(e)


if __name__ == '__main__':
    unittest.main()
