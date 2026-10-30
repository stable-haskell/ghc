#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned upstream local-list/list-comprehension source controls.

These tests verify maintained source, golden and action bindings only. They do
not launch GHC/JVM or turn a recorded compiler refusal into an acceptance.
"""
from __future__ import annotations

import hashlib
import json
from pathlib import Path
import unittest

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

    def test_cgrun008_failure_is_not_promoted_to_pass_or_jstg(self):
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun008'
        evidence = json.loads((fixture / 'evidence.json').read_text())
        self.assertFalse((fixture / 'Main.jstg.json').exists())
        self.assertEqual(evidence['official_attempt']['runtime_started'], False)
        self.assertEqual(evidence['official_attempt']['jar_published'], False)
        self.assertIn('no JVM execution', evidence['official_attempt']['claim'])
        reference = evidence['native_reference']
        self.assertEqual(reference['status'], 'PASS')
        self.assertEqual(reference['stdout_hex'], '31320a')
        self.assertEqual(reference['stderr_bytes'], 0)
        self.assertEqual(reference['diagnostic_stg_is_normative_jstg'], False)

    def test_cgrun009_is_only_a_pinned_candidate_until_official_run(self):
        fixture = ROOT / 'tests/e2e/fixtures/upstream-cgrun009'
        evidence = json.loads((fixture / 'evidence.json').read_text())
        self.assertEqual(evidence['official_attempt_at_fixture_preparation']['status'], 'NOT_RUN')
        self.assertEqual(evidence['ways']['selected'], ['normal'])
        self.assertEqual(evidence['ways']['expected_normal_passes'], 1)
        self.assertEqual(evidence['ways']['expected_g1_skips'], 1)


if __name__ == '__main__':
    unittest.main()
