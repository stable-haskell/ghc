# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""In-memory golden-input controls; no compiler, child, host probe or writes."""
from __future__ import annotations

import hashlib
import io
import os
from pathlib import Path
import stat
import sys
from types import SimpleNamespace
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'scripts'))
import ghc_testsuite_capture_inputs as inputs


class CaptureInputsTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path('/__official_capture_memory__/owned/tmp')
        self.work = self.tmp / 'official-cgrun003-a1_b2'
        self.discovery = self.work / 'discovery/codeGen/cgrun003.stdout'
        self.staged = self.work / 'tmp/ghctest-x9_z/test   spaces/codeGen/cgrun003.run/cgrun003.stdout'
        self.raws = [self.staged.with_name('cgrun003.run.stdout'),
                     self.staged.with_name('cgrun003.run.stderr'), self.work / 'capture.stdout']
        self.nodes, self.resolved, self.read_sizes = {}, {}, []
        self.payload = b'42\n'
        self.after_read = lambda: None
        self.original_resolve = Path.resolve
        for path in [self.discovery, self.staged, *self.raws]:
            for parent in [self.tmp, *reversed(path.relative_to(self.tmp).parents)]:
                candidate = parent if parent == self.tmp else self.tmp / parent
                self.node(candidate, stat.S_IFDIR | 0o700)
            self.node(path, stat.S_IFREG | 0o600, 3)
        self.node(inputs.ORACLE, stat.S_IFREG | 0o444, 3)
        self.node(self.discovery.parent, stat.S_IFLNK | 0o777)
        self.node(self.staged, stat.S_IFLNK | 0o777)
        self.resolved[self.discovery.parent] = inputs.ORACLE.parent
        self.resolved[self.discovery] = inputs.ORACLE
        self.resolved[self.staged] = inputs.ORACLE

        def resolve(path, strict=False):
            if path in self.resolved:
                value = self.resolved[path]
                if isinstance(value, BaseException):
                    raise value
                return value
            if str(path).startswith('/__official_capture_memory__/') or path == inputs.ORACLE:
                if path not in self.nodes:
                    raise FileNotFoundError(str(path))
                return path
            return self.original_resolve(path, strict=strict)

        def lstat(path):
            if path not in self.nodes:
                raise FileNotFoundError(str(path))
            return SimpleNamespace(**vars(self.nodes[path]))

        def opened(path, mode='r', *args, **kwargs):
            if path != inputs.ORACLE:
                raise AssertionError('only the bound oracle may be opened')
            self.assertEqual(mode, 'rb')
            owner = self

            class Stream(io.BytesIO):
                def read(self, size=-1):
                    owner.read_sizes.append(size)
                    data = super().read(size)
                    owner.after_read()
                    return data
            return Stream(self.payload)

        for patch in (mock.patch.object(Path, 'resolve', resolve),
                      mock.patch.object(Path, 'lstat', lstat),
                      mock.patch.object(Path, 'open', opened)):
            patch.start()
            self.addCleanup(patch.stop)

    def node(self, path, mode, size=0, *, uid=None):
        self.nodes[path] = SimpleNamespace(st_mode=mode, st_size=size,
            st_uid=os.geteuid() if uid is None else uid, st_dev=1,
            st_ino=len(self.nodes) + 10, st_mtime_ns=123, st_ctime_ns=456)

    def bound(self, path, *, tmp=None, oracle=None, sha=None):
        return inputs.is_bound_expected_input(path, self.tmp if tmp is None else tmp,
            inputs.ORACLE if oracle is None else oracle,
            inputs.ORACLE_SHA256 if sha is None else sha)

    def old_capture_check(self, paths):
        # Exact consequential predicate from the failed temp guard's internal
        # capture assertion; this does not execute that controller.
        return all(stat.S_ISREG(self.nodes[q].st_mode)
                   and not q.is_symlink() and q.resolve().is_relative_to(self.tmp) for q in paths)

    def test_original_capture_predicate_rejects_each_real_golden_role(self):
        self.assertFalse(self.old_capture_check([self.discovery]))
        self.assertFalse(self.old_capture_check([self.staged]))
        self.assertTrue(self.old_capture_check(self.raws))

    def test_discovery_parent_link_resolves_to_bound_oracle(self):
        self.assertTrue(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [4])

    def test_staged_testlib_input_link_resolves_to_bound_oracle(self):
        self.assertTrue(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [4])

    def test_capture_excludes_only_goldens_and_keeps_exact_raw_output_set(self):
        paths = [self.discovery, self.staged, *self.raws]
        captured = [q for q in paths if not self.bound(q)]
        self.assertEqual(captured, self.raws)
        self.assertTrue(self.old_capture_check(captured))

    def test_raw_output_links_are_not_excluded_even_if_target_is_oracle(self):
        for name in ('cgrun003.run.stdout', 'cgrun003.run.stderr', 'capture.stdout',
                     'cgrun003.stdout.bin', 'cgrun003.stderr'):
            path = self.staged.with_name(name)
            self.node(path, stat.S_IFLNK | 0o777)
            self.resolved[path] = inputs.ORACLE
            with self.subTest(name=name):
                self.assertFalse(self.bound(path))
                self.assertFalse(self.old_capture_check([path]))
        self.assertEqual(self.read_sizes, [])

    def test_nearby_roles_and_nonexact_three_spaces_are_not_excluded(self):
        relatives = ('official-cgrun003-a/discovery/codeGen/other.stdout',
            'official-cgrun003-a/discovery/should_run/cgrun003.stdout',
            'official-cgrun003-/discovery/codeGen/cgrun003.stdout',
            'official-cgrun002-a/discovery/codeGen/cgrun003.stdout',
            'other/official-cgrun003-a/discovery/codeGen/cgrun003.stdout',
            'official-cgrun003-a/tmp/ghctest-/test   spaces/codeGen/cgrun003.run/cgrun003.stdout',
            'official-cgrun003-a/tmp/ghctest-x/test  spaces/codeGen/cgrun003.run/cgrun003.stdout',
            'official-cgrun003-a/tmp/ghctest-x/test    spaces/codeGen/cgrun003.run/cgrun003.stdout',
            'official-cgrun003-a/tmp/ghctest-x/test   spaces/codeGen/cgrun004.run/cgrun003.stdout',
            'official-cgrun003-a/tmp/ghctest-x/test   spaces/codeGen/cgrun003.run/extra/cgrun003.stdout')
        for relative in relatives:
            with self.subTest(relative=relative):
                self.assertFalse(self.bound(self.tmp / relative))
        self.assertEqual(self.read_sizes, [])

    def test_unowned_relative_dotdot_and_aliased_tmp_are_not_excluded(self):
        for path in (Path('official-cgrun003-a/discovery/codeGen/cgrun003.stdout'),
                     Path('/elsewhere') / self.staged.relative_to(self.tmp),
                     self.tmp / '..' / self.staged.relative_to(self.tmp)):
            self.assertFalse(self.bound(path))
        self.resolved[self.tmp] = Path('/elsewhere/tmp')
        self.assertFalse(self.bound(self.discovery))

    def test_oracle_and_hash_arguments_must_be_exact_pins(self):
        for oracle in (Path('/elsewhere/cgrun003.stdout'), inputs.ORACLE.with_suffix('.stderr')):
            self.assertFalse(self.bound(self.discovery, oracle=oracle))
        for sha in ('', '0' * 64, inputs.ORACLE_SHA256.upper()):
            self.assertFalse(self.bound(self.discovery, sha=sha))
        self.assertEqual(self.read_sizes, [])

    def test_wrong_target_with_identical_bytes_is_not_a_bound_input(self):
        self.resolved[self.staged] = Path('/elsewhere/cgrun003.stdout')
        self.assertFalse(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [])

    def test_parent_symlinks_and_foreign_owned_directories_refuse(self):
        parent = self.staged.parent
        self.node(parent, stat.S_IFLNK | 0o777)
        self.assertFalse(self.bound(self.staged))
        self.node(parent, stat.S_IFDIR | 0o700, uid=os.geteuid() + 1)
        self.assertFalse(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [])

    def test_regular_owned_copy_is_not_a_current_symlink_recipe_input(self):
        self.node(self.staged, stat.S_IFREG | 0o444, 3)
        self.resolved[self.staged] = self.staged
        self.assertFalse(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [])

    def test_missing_dangling_and_cyclic_links_refuse(self):
        del self.nodes[self.staged.parent]
        self.assertFalse(self.bound(self.staged))
        self.node(self.staged.parent, stat.S_IFDIR | 0o700)
        for error in (FileNotFoundError('dangling'), RuntimeError('symlink cycle')):
            self.resolved[self.staged] = error
            self.assertFalse(self.bound(self.staged))

    def test_large_nonregular_oracle_refuses_without_reading(self):
        for mode, size in ((stat.S_IFREG | 0o444, 1 << 60), (stat.S_IFDIR | 0o555, 3),
                           (stat.S_IFLNK | 0o777, 3)):
            self.node(inputs.ORACLE, mode, size)
            self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [])

    def test_growth_short_read_and_wrong_bytes_refuse_with_four_byte_limit(self):
        for data in (b'42', b'43\n', b'42\nextra'):
            self.payload = data
            self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [4, 4, 4])

    def test_changed_oracle_metadata_or_target_during_read_refuses(self):
        self.after_read = lambda: setattr(self.nodes[inputs.ORACLE], 'st_mtime_ns', 124)
        self.assertFalse(self.bound(self.discovery))
        self.after_read = lambda: self.resolved.update({self.staged: Path('/elsewhere')})
        self.assertFalse(self.bound(self.staged))

    def test_missing_or_aliased_oracle_and_read_failure_refuse(self):
        self.resolved[inputs.ORACLE] = Path('/elsewhere/oracle')
        self.assertFalse(self.bound(self.discovery))
        self.resolved[inputs.ORACLE] = inputs.ORACLE
        del self.nodes[inputs.ORACLE]
        self.assertFalse(self.bound(self.discovery))
        self.node(inputs.ORACLE, stat.S_IFREG | 0o444, 3)
        with mock.patch.object(Path, 'open', side_effect=PermissionError('unreadable')):
            self.assertFalse(self.bound(self.discovery))

    def test_fixed_wire_expectation_is_exact_original_42_lf(self):
        self.assertEqual(inputs.ORACLE_BYTES, len(b'42\n'))
        self.assertEqual(inputs.ORACLE_SHA256, hashlib.sha256(b'42\n').hexdigest())


if __name__ == '__main__':
    unittest.main()
