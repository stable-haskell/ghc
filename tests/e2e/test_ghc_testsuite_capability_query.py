# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Focused checks for the capability-query discriminator; pure and in-memory.

No compiler, harness, JVM, sandbox profile or exec is involved: targets are
constructed InstalledTarget records, and os.execve is mocked to fail the
test if anything ever tries to execute.
"""
from __future__ import annotations

import ast
import importlib.util
import os
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / 'scripts'
SPEC = importlib.util.spec_from_file_location(
    'ghc_testsuite_capability_query_checks', SCRIPTS / 'ghc_testsuite_capability_query.py')
assert SPEC is not None and SPEC.loader is not None
capability = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = capability
SPEC.loader.exec_module(capability)


def make_target(ghc_version='9.14', java_version='25.0.3'):
    return capability.InstalledTarget(
        compiler=Path('/installed/bin/jvm-unknown-java25-ghc'),
        prefix=Path('/installed'),
        java_home=Path('/installed-jdk25'),
        ghc_version=ghc_version,
        compiler_sha256='c' * 64,
        index_sha256='d' * 64,
        java_version=java_version,
    )


class CapabilityQueryTest(unittest.TestCase):
    def test_supported_queries_exact_option_strings(self):
        self.assertEqual(capability.SUPPORTED_QUERIES,
                         ('--numeric-version', '--version', '--info'))
        for option in capability.SUPPORTED_QUERIES:
            self.assertEqual(capability.classify_query(option), 'supported')

    def test_answers_come_from_installed_record_not_hardcoded(self):
        first, second = make_target('9.14', '25.0.3'), make_target('9.12', '25.1.1')
        self.assertEqual(capability.answer('--numeric-version', first), '9.14\n')
        self.assertEqual(capability.answer('--numeric-version', second), '9.12\n')
        self.assertIn('matching frontend GHC 9.12', capability.answer('--version', second))
        fields = dict(ast.literal_eval(capability.answer('--info', first)))
        self.assertEqual(fields['Project version'], '9.14')
        self.assertEqual(fields['JDK declared version'], '25.0.3')
        self.assertEqual(fields['target word size in bits'], '64')
        self.assertNotIn('LibDir', fields)
        self.assertNotIn('Global Package DB', fields)

    def test_answers_match_adapter_byte_for_byte_without_exec(self):
        target = make_target()
        with mock.patch.object(os, 'execve',
                               side_effect=AssertionError('must not exec')) as execute:
            for option in capability.SUPPORTED_QUERIES:
                self.assertEqual(
                    capability.answer(option, target),
                    str(capability._adapter.query(option, target)))
        execute.assert_not_called()

    def test_unknown_and_shifted_query_spellings_refuse(self):
        target = make_target()
        for option in ('--print-libdir', '--print-global-package-db',
                       '--print-user-package-db', '--supported-languages',
                       '--supported-extensions', '--bogus', '--INFO', '--Info',
                       '--info ', ' --info', '--numeric-version=1', '-v0', '--make',
                       '', 42, None, b'--info'):
            with self.subTest(option=option):
                if isinstance(option, str):
                    self.assertEqual(capability.classify_query(option), 'refused')
                    with self.assertRaises(capability.AdapterError):
                        capability.answer(option, target)
                else:
                    with self.assertRaises(capability.AdapterError):
                        capability.classify_query(option)

    def test_package_queries_refuse_without_host_fallback(self):
        for argv in (['ghc-pkg', 'field', 'Cabal', 'library-dirs'],
                     ['ghc-pkg-9.14', 'dump'],
                     ['ghc-pkg', 'list'],
                     ['ghc-pkg', 'describe', 'base'],
                     ['field', 'Cabal', 'library-dirs'],
                     ['dump'],
                     ['--global-package-db', 'list'],
                     ['--package-db=/some/db', 'list'],
                     ['ghc-pkg', 'recache']):
            with self.subTest(argv=argv):
                self.assertEqual(capability.classify_package_query(argv), 'refused')
                with mock.patch.object(os, 'execve',
                                       side_effect=AssertionError('must not exec')):
                    with self.assertRaisesRegex(capability.AdapterError,
                                                'no host ghc-pkg fallback'):
                        capability.refuse_package_query(argv)

    def test_non_package_argv_is_not_a_package_query(self):
        self.assertEqual(capability.classify_package_query(
            ['--make', '-o', 'prog', 'Main.hs']), 'not-a-package-query')
        self.assertEqual(capability.classify_package_query(['--info']), 'not-a-package-query')
        with self.assertRaises(capability.AdapterError):
            capability.classify_package_query([])

    def test_refusal_names_no_host_fallback(self):
        with self.assertRaisesRegex(capability.AdapterError, 'no host package/libdir fallback'):
            capability.answer('--print-libdir', make_target())


if __name__ == '__main__':
    unittest.main()
