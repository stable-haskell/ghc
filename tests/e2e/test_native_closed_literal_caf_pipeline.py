#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned upstream closed literal-CAF source controls for cgrun010.

These tests verify maintained source, golden, twin, capture and action
bindings only. They do not launch GHC/JVM and do not turn a recorded
compiler refusal into an acceptance. Fresh O0/installed/JAR acceptance
stays a separate Root-owned stage once the producer stage runs.

Decisive capture fact: GHC eliminates the cgrun010 source tuple pattern
before JSTG export. The captured document holds no (,) constructor and
no case expression; Main.main_sat is a closed updatable caf with two I#
INT-literal lets under a saturated lifted-external (+) tail.
"""
from __future__ import annotations

import hashlib
import json
from pathlib import Path
import unittest

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / 'tests/e2e/fixtures/upstream-cgrun010'
UPSTREAM_ROOT = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source')
UPSTREAM_CASE = UPSTREAM_ROOT / 'testsuite/tests/codeGen/should_run/cgrun010.hs'
UPSTREAM_STDOUT = UPSTREAM_ROOT / 'testsuite/tests/codeGen/should_run/cgrun010.stdout'
UPSTREAM_ALL_T = UPSTREAM_ROOT / 'testsuite/tests/codeGen/should_run/all.T'
UPSTREAM_LICENSE = UPSTREAM_ROOT / 'LICENSE'

SOURCE_SHA256 = '461806d9f0f46b8c38a61cf74accad2ce1aba32c67cb064c965d24d35b96358a'
STDOUT_SHA256 = '10159baf262b43a92d95db59dae1f72c645127301661e0a3ce4e38b295a97c58'
LICENSE_SHA256 = 'e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1'
DOCUMENT_SHA256 = '46eaf3f83490cc399906d0b3964fbf28f2a9ac27ff71679b578c7209567cc0aa'
INPUTS_SHA256 = 'ea8b9d09d08cb742286e6d40886698d45260b69850e318119b105ff6d27fe825'
DECLARATION = "test('cgrun010', normal, compile_and_run, [''])"
# The twin selects the second field: 5 + 6 = 11. Derived from the twin
# source arithmetic here, never copied from a golden.
TWIN_STDOUT = f'{5 + 6}\n'.encode()
ORIGINAL_STDOUT = f'{3 + 4}\n'.encode()


def _sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _walk(value):
    if isinstance(value, dict):
        yield value
        for child in value.values():
            yield from _walk(child)
    elif isinstance(value, list):
        for child in value:
            yield from _walk(child)


def _doc() -> dict:
    return json.loads((FIXTURE / 'Main.jstg.json').read_text())


class ClosedLiteralCafSourceControls(unittest.TestCase):
    def test_upstream_source_is_pinned(self) -> None:
        self.assertEqual(_sha(FIXTURE / 'cgrun010.hs'), SOURCE_SHA256)
        self.assertEqual(_sha(UPSTREAM_CASE), SOURCE_SHA256)

    def test_upstream_golden_is_pinned(self) -> None:
        self.assertEqual(_sha(FIXTURE / 'cgrun010.stdout'), STDOUT_SHA256)
        self.assertEqual(_sha(UPSTREAM_STDOUT), STDOUT_SHA256)
        self.assertEqual((FIXTURE / 'cgrun010.stdout').read_bytes(), ORIGINAL_STDOUT)

    def test_upstream_license_is_pinned(self) -> None:
        self.assertEqual(_sha(FIXTURE / 'LICENSE'), LICENSE_SHA256)
        self.assertEqual(_sha(UPSTREAM_LICENSE), LICENSE_SHA256)

    def test_testsuite_declaration_is_pinned(self) -> None:
        lines = UPSTREAM_ALL_T.read_text().splitlines()
        self.assertIn(DECLARATION, lines)
        evidence = json.loads((FIXTURE / 'evidence.json').read_text())
        self.assertEqual(evidence['declaration'], DECLARATION)
        self.assertEqual(evidence['all_T_sha256'], _sha(UPSTREAM_ALL_T))
        self.assertEqual(evidence['source_sha256'], SOURCE_SHA256)
        self.assertEqual(evidence['stdout_sha256'], STDOUT_SHA256)
        self.assertEqual(evidence['ghc_license_sha256'], LICENSE_SHA256)

    def test_capture_is_qualified(self) -> None:
        self.assertEqual(_sha(FIXTURE / 'Main.jstg.json'), DOCUMENT_SHA256)
        self.assertEqual(_sha(FIXTURE / 'frontend-inputs.json'), INPUTS_SHA256)
        evidence = json.loads((FIXTURE / 'evidence.json').read_text())
        capture = evidence['frontend_capture']
        self.assertEqual(capture['status'], 'CAPTURED_O0')
        self.assertEqual(capture['document_sha256'], DOCUMENT_SHA256)
        self.assertEqual(capture['inputs_sha256'], INPUTS_SHA256)
        self.assertEqual(evidence['official_attempt_history'], [])

    def test_twin_is_source_sensitive(self) -> None:
        twin = (FIXTURE / 'cgrun010-twin.hs').read_text()
        original = (FIXTURE / 'cgrun010.hs').read_text()
        self.assertNotEqual(twin, original)
        self.assertIn('(first, second) = (3 + 4, 5 + 6)', twin)
        self.assertIn('print second', twin)
        self.assertNotIn('print a', twin)
        self.assertEqual((FIXTURE / 'cgrun010-twin.stdout').read_bytes(), TWIN_STDOUT)

    def test_capture_holds_no_tuple_and_no_case(self) -> None:
        doc = _doc()
        cons = [node['con']['name'] for node in _walk(doc)
                if isinstance(node, dict) and node.get('e') == 'con'
                and isinstance(node.get('con'), dict)]
        self.assertNotIn('(,)', cons)
        kinds = [node.get('e') for node in _walk(doc) if isinstance(node, dict)]
        self.assertNotIn('case', kinds)
        self.assertIn('let', kinds)
        self.assertIn('app', kinds)

    def test_main_sat_is_closed_literal_caf(self) -> None:
        doc = _doc()
        sats = [node for group in doc['bindings'] if isinstance(group, dict)
                and group.get('kind') == 'bind' for node in group['binds']
                if node['binder']['id'].get('name') == 'main_sat']
        self.assertEqual(len(sats), 1)
        rhs = sats[0]['rhs']
        self.assertEqual((rhs.get('update'), rhs.get('ccs')), ('updatable', 'caf'))
        self.assertEqual((rhs.get('args'), rhs.get('free')), ([], []))
        self.assertEqual(rhs.get('type_reps'), ['lifted'])
        lits = [node['rhs']['args'][0]['lit']['value'] for node in _walk(rhs)
                if isinstance(node, dict) and isinstance(node.get('rhs'), dict)
                and node['rhs'].get('kind') == 'con'
                and node['rhs'].get('con', {}).get('name') == 'I#']
        self.assertEqual(lits, ['4', '3'])
        tails = [node for node in _walk(rhs) if isinstance(node, dict)
                 and node.get('e') == 'app']
        self.assertEqual(len(tails), 1)
        tail = tails[0]
        self.assertEqual(tail['fun'].get('name'), '+')
        self.assertEqual(tail['fun'].get('module'), 'GHC.Internal.Num')
        self.assertEqual([a.get('var', {}).get('name') for a in tail['args']],
                         ['$fNumInt', 'main_sat', 'main_sat'])

    def test_mains_are_bare_external_applications(self) -> None:
        doc = _doc()
        mains = [node['rhs'] for group in doc['bindings'] if isinstance(group, dict)
                 and group.get('kind') == 'bind' for node in group['binds']
                 if node['binder']['id'].get('name') == 'main'
                 and node['rhs'].get('kind') == 'closure']
        self.assertEqual(len(mains), 2)
        for body in mains:
            self.assertEqual(body.get('body', {}).get('e'), 'app')
        funs = sorted(body['body']['fun']['name'] for body in mains)
        self.assertEqual(funs, ['print', 'runMainIO'])

    def test_native_plan_module_exists(self) -> None:
        plan = ROOT / 'native-hs/plan-model/ModuleClosedLiteralCafPlan.hs'
        check = ROOT / 'native-hs/plan-model/ModuleClosedLiteralCafPlanCheck.hs'
        self.assertTrue(plan.is_file())
        self.assertTrue(check.is_file())
        text = plan.read_text()
        for symbol in ('closedLiteralCafShape', 'closedLiteralCafPlan',
                       'closedLiteralCafIndex', 'closedLiteralCafEntryInfo',
                       'lowerClosedLiteralCafMethods'):
            self.assertIn(symbol, text)

    @unittest.skip('pending producer stage: no fresh O0/installed/JAR run yet')
    def test_fresh_closed_caf_acceptance(self) -> None:
        raise AssertionError('unreachable')


if __name__ == '__main__':
    unittest.main()
