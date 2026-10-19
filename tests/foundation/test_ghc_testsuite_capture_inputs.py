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


class _MemoryFiles:
    tmp_root = Path('/__official_capture_memory__/owned/tmp')
    case = 'cgrun003'
    work_prefix = None
    directory_alias = 'codeGen'
    oracle = inputs.ORACLE
    oracle_sha256 = inputs.ORACLE_SHA256
    payload_bytes = b'42\n'

    def setUp(self):
        self.tmp = self.tmp_root
        prefix = self.work_prefix or f'official-{self.case}'
        self.work = self.tmp / f'{prefix}-a1_b2'
        self.discovery = self.work / f'discovery/{self.directory_alias}/{self.case}.stdout'
        self.staged = self.work / f'tmp/ghctest-x9_z/test   spaces/{self.directory_alias}/{self.case}.run/{self.case}.stdout'
        self.raws = [self.staged.with_name(f'{self.case}.run.stdout'),
                     self.staged.with_name(f'{self.case}.run.stderr'), self.work / 'capture.stdout']
        self.nodes, self.resolved, self.read_sizes = {}, {}, []
        self.payload = self.payload_bytes
        self.after_read = lambda: None
        self.original_resolve = Path.resolve
        for path in [self.discovery, self.staged, *self.raws]:
            for parent in [self.tmp, *reversed(path.relative_to(self.tmp).parents)]:
                candidate = parent if parent == self.tmp else self.tmp / parent
                self.node(candidate, stat.S_IFDIR | 0o700)
            self.node(path, stat.S_IFREG | 0o600, len(self.payload))
        self.node(self.oracle, stat.S_IFREG | 0o444, len(self.payload))
        self.node(self.discovery.parent, stat.S_IFLNK | 0o777)
        self.node(self.staged, stat.S_IFLNK | 0o777)
        self.resolved[self.discovery.parent] = self.oracle.parent
        self.resolved[self.discovery] = self.oracle
        self.resolved[self.staged] = self.oracle

        def resolve(path, strict=False):
            if path in self.resolved:
                value = self.resolved[path]
                if isinstance(value, BaseException):
                    raise value
                return value
            if str(path).startswith('/__official_capture_memory__/') or path == self.oracle:
                if path not in self.nodes:
                    raise FileNotFoundError(str(path))
                return path
            return self.original_resolve(path, strict=strict)

        def lstat(path):
            if path not in self.nodes:
                raise FileNotFoundError(str(path))
            return SimpleNamespace(**vars(self.nodes[path]))

        def opened(path, mode='r', *args, **kwargs):
            if path != self.oracle:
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
            self.oracle if oracle is None else oracle,
            self.oracle_sha256 if sha is None else sha)

    def old_capture_check(self, paths):
        # Exact consequential predicate from the failed temp guard's internal
        # capture assertion; this does not execute that controller.
        return all(stat.S_ISREG(self.nodes[q].st_mode)
                   and not q.is_symlink() and q.resolve().is_relative_to(self.tmp) for q in paths)


class CaptureInputsTest(_MemoryFiles, unittest.TestCase):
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


class Cgrun004CaptureInputsTest(_MemoryFiles, unittest.TestCase):
    case = 'cgrun004'
    oracle = Path('/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests/'
                  'codeGen/should_run/cgrun004.stdout')
    oracle_sha256 = '2e6d31a5983a91251bfae5aefa1c0a19d8ba3cf601d0e8a706b4cfa9661a6b8a'
    payload_bytes = b'9\n'

    def test_both_exact_roles_resolve_to_the_original_9_lf(self):
        self.assertTrue(self.bound(self.discovery))
        self.assertTrue(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [3, 3])

    def test_failed_capture_predicate_keeps_all_produced_raw_outputs(self):
        self.assertFalse(self.old_capture_check([self.discovery]))
        self.assertFalse(self.old_capture_check([self.staged]))
        paths = [self.discovery, self.staged, *self.raws]
        self.assertEqual([path for path in paths if not self.bound(path)], self.raws)
        self.assertTrue(self.old_capture_check(self.raws))

    def test_fixed_golden_pins_are_exact_and_distinct_from_003(self):
        self.assertEqual(inputs.CGRUN004_ORACLE, self.oracle)
        self.assertEqual(inputs.CGRUN004_ORACLE_SHA256, hashlib.sha256(b'9\n').hexdigest())
        self.assertEqual(inputs.CGRUN004_ORACLE_BYTES, 2)
        for oracle, sha in ((inputs.ORACLE, self.oracle_sha256),
                            (self.oracle, inputs.ORACLE_SHA256),
                            (self.oracle, self.oracle_sha256.upper()),
                            (self.oracle, '0' * 64),
                            (Path('/elsewhere/cgrun004.stdout'), self.oracle_sha256)):
            self.assertFalse(self.bound(self.discovery, oracle=oracle, sha=sha))
        self.assertEqual(self.read_sizes, [])

    def test_cross_case_and_nearby_roles_never_exclude_outputs(self):
        relatives = ('official-cgrun003-a/discovery/codeGen/cgrun004.stdout',
            'official-cgrun004-a/discovery/codeGen/cgrun003.stdout',
            'official-cgrun004-/discovery/codeGen/cgrun004.stdout',
            'official-cgrun005-a/discovery/codeGen/cgrun004.stdout',
            'nested/official-cgrun004-a/discovery/codeGen/cgrun004.stdout',
            'official-cgrun004-a/tmp/ghctest-/test   spaces/codeGen/cgrun004.run/cgrun004.stdout',
            'official-cgrun004-a/tmp/ghctest-x/test  spaces/codeGen/cgrun004.run/cgrun004.stdout',
            'official-cgrun004-a/tmp/ghctest-x/test    spaces/codeGen/cgrun004.run/cgrun004.stdout',
            'official-cgrun004-a/tmp/ghctest-x/test   spaces/codeGen/cgrun003.run/cgrun004.stdout',
            'official-cgrun004-a/tmp/ghctest-x/test   spaces/codeGen/cgrun004.run/extra/cgrun004.stdout')
        for relative in relatives:
            with self.subTest(relative=relative):
                self.assertFalse(self.bound(self.tmp / relative))
        for path in [*self.raws, self.staged.with_name('cgrun004.stdout.bin'),
                     self.staged.with_name('cgrun004.stderr')]:
            self.node(path, stat.S_IFLNK | 0o777)
            self.resolved[path] = self.oracle
            self.assertFalse(self.bound(path))
            self.assertFalse(self.old_capture_check([path]))
        self.assertEqual(self.read_sizes, [])

    def test_nonowned_aliased_relative_and_dotdot_paths_refuse(self):
        for path in (Path('official-cgrun004-a/discovery/codeGen/cgrun004.stdout'),
                     Path('/elsewhere') / self.staged.relative_to(self.tmp),
                     self.tmp / '..' / self.staged.relative_to(self.tmp)):
            self.assertFalse(self.bound(path))
        self.resolved[self.tmp] = Path('/elsewhere/tmp')
        self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [])

    def test_copies_wrong_targets_and_parent_ownership_refuse(self):
        self.resolved[self.staged] = self.staged
        self.node(self.staged, stat.S_IFREG | 0o444, 2)
        self.assertFalse(self.bound(self.staged))
        self.resolved[self.staged] = inputs.ORACLE
        self.assertFalse(self.bound(self.staged))
        self.resolved[self.staged] = self.oracle
        for mode, uid in ((stat.S_IFLNK | 0o777, os.geteuid()),
                          (stat.S_IFDIR | 0o700, os.geteuid() + 1)):
            self.node(self.staged.parent, mode, uid=uid)
            self.assertFalse(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [])

    def test_bad_payloads_are_bounded_to_three_bytes(self):
        for payload in (b'9', b'8\n', b'9\nextra'):
            self.payload = payload
            self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [3, 3, 3])

    def test_huge_nonregular_missing_and_aliased_oracles_refuse_without_read(self):
        for mode, size in ((stat.S_IFREG | 0o444, 1 << 60),
                           (stat.S_IFDIR | 0o555, 2), (stat.S_IFLNK | 0o777, 2)):
            self.node(self.oracle, mode, size)
            self.assertFalse(self.bound(self.discovery))
        del self.nodes[self.oracle]
        self.assertFalse(self.bound(self.discovery))
        self.node(self.oracle, stat.S_IFREG | 0o444, 2)
        self.resolved[self.oracle] = Path('/elsewhere/oracle')
        self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [])

    def test_changed_oracle_and_staged_target_refuse_after_bounded_read(self):
        self.after_read = lambda: setattr(self.nodes[self.oracle], 'st_size', 3)
        self.assertFalse(self.bound(self.discovery))
        self.node(self.oracle, stat.S_IFREG | 0o444, 2)
        self.after_read = lambda: self.resolved.update({self.staged: inputs.ORACLE})
        self.assertFalse(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [3, 3])


class _MultiCaseControls(_MemoryFiles):
    work_prefix = 'official-cases-codeGen'
    directory_alias = 'cases'

    def test_both_multi_case_roles_use_the_exact_selected_oracle(self):
        self.assertTrue(self.bound(self.discovery))
        self.assertTrue(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [len(self.payload_bytes) + 1] * 2)

    def test_original_capture_failure_excludes_inputs_but_keeps_raw_outputs(self):
        self.assertFalse(self.old_capture_check([self.discovery, self.staged]))
        paths = [self.discovery, self.staged, *self.raws]
        self.assertEqual([path for path in paths if not self.bound(path)], self.raws)
        self.assertTrue(self.old_capture_check(self.raws))
        for path in [*self.raws, self.staged.with_name(self.case + '.stdout.bin')]:
            self.node(path, stat.S_IFLNK | 0o777)
            self.resolved[path] = self.oracle
            self.assertFalse(self.bound(path))
            self.assertFalse(self.old_capture_check([path]))

    def test_closed_constants_match_independent_fixed_golden_bytes(self):
        name = self.case.upper()
        self.assertEqual(getattr(inputs, name + '_ORACLE'), self.oracle)
        self.assertEqual(getattr(inputs, name + '_ORACLE_SHA256'),
                         hashlib.sha256(self.payload_bytes).hexdigest())
        self.assertEqual(getattr(inputs, name + '_ORACLE_BYTES'), len(self.payload_bytes))

    def test_wrong_hash_cross_case_and_unknown_oracle_pairs_refuse(self):
        other = Cgrun006CaptureInputsTest if self.case == 'cgrun005' else Cgrun005CaptureInputsTest
        pairs = ((self.oracle, '0' * 64), (self.oracle, self.oracle_sha256.upper()),
                 (self.oracle, other.oracle_sha256), (other.oracle, self.oracle_sha256),
                 (other.oracle, other.oracle_sha256), (inputs.ORACLE, inputs.ORACLE_SHA256),
                 (self.oracle.with_name('cgrun007.stdout'), self.oracle_sha256))
        for oracle, sha in pairs:
            with self.subTest(oracle=oracle, sha=sha):
                self.assertFalse(self.bound(self.discovery, oracle=oracle, sha=sha))
        self.assertEqual(self.read_sizes, [])

    def test_only_closed_multi_case_layout_and_safe_suffixes_are_inputs(self):
        case = self.case
        relatives = (
            f'official-{case}-a/discovery/cases/{case}.stdout',
            f'official-cases-codeGen-/discovery/cases/{case}.stdout',
            f'official-cases-primops-a/discovery/cases/{case}.stdout',
            f'official-cases-codeGen-a/discovery/codeGen/{case}.stdout',
            f'nested/official-cases-codeGen-a/discovery/cases/{case}.stdout',
            f'official-cases-codeGen-a/tmp/ghctest-/test   spaces/cases/{case}.run/{case}.stdout',
            f'official-cases-codeGen-a/tmp/ghctest-x/test  spaces/cases/{case}.run/{case}.stdout',
            f'official-cases-codeGen-a/tmp/ghctest-x/test    spaces/cases/{case}.run/{case}.stdout',
            f'official-cases-codeGen-a/tmp/ghctest-x/test   spaces/codeGen/{case}.run/{case}.stdout',
            f'official-cases-codeGen-a/tmp/ghctest-x/test   spaces/cases/cgrun004.run/{case}.stdout',
            f'official-cases-codeGen-a/tmp/ghctest-x/test   spaces/cases/{case}.run/extra/{case}.stdout',
        )
        for relative in relatives:
            with self.subTest(relative=relative):
                self.assertFalse(self.bound(self.tmp / relative))
        for suffix in ('é', 'a.b', 'a+b', 'a b', 'a;echo', 'a$HOME', 'a\n'):
            self.assertFalse(self.bound(self.tmp / f'official-cases-codeGen-{suffix}/discovery/cases/{case}.stdout'))
        self.assertEqual(self.read_sizes, [])

    def test_owned_copies_unowned_paths_and_parent_aliases_refuse(self):
        for path in (Path(str(self.discovery.relative_to(self.tmp))),
                     Path('/elsewhere') / self.discovery.relative_to(self.tmp),
                     self.tmp / '..' / self.discovery.relative_to(self.tmp)):
            self.assertFalse(self.bound(path))
        self.node(self.staged, stat.S_IFREG | 0o444, len(self.payload_bytes))
        self.resolved[self.staged] = self.staged
        self.assertFalse(self.bound(self.staged))
        self.resolved[self.staged] = self.oracle
        for mode, uid in ((stat.S_IFLNK | 0o777, os.geteuid()),
                          (stat.S_IFDIR | 0o700, os.geteuid() + 1)):
            self.node(self.staged.parent, mode, uid=uid)
            self.assertFalse(self.bound(self.staged))
        self.resolved[self.tmp] = Path('/elsewhere/tmp')
        self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [])

    def test_huge_nonregular_missing_and_aliased_oracles_never_read(self):
        for mode, size in ((stat.S_IFREG | 0o444, 1 << 60),
                           (stat.S_IFDIR | 0o555, len(self.payload_bytes)),
                           (stat.S_IFLNK | 0o777, len(self.payload_bytes))):
            self.node(self.oracle, mode, size)
            self.assertFalse(self.bound(self.discovery))
        del self.nodes[self.oracle]
        self.assertFalse(self.bound(self.discovery))
        self.node(self.oracle, stat.S_IFREG | 0o444, len(self.payload_bytes))
        self.resolved[self.oracle] = Path('/elsewhere/oracle')
        self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [])

    def test_short_wrong_and_growing_bytes_keep_per_oracle_read_limit(self):
        for payload in (self.payload_bytes[:-1], b'x' * len(self.payload_bytes),
                        self.payload_bytes + b'extra'):
            self.payload = payload
            self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [len(self.payload_bytes) + 1] * 3)

    def test_oracle_identity_and_target_repoint_during_read_refuse(self):
        self.after_read = lambda: setattr(self.nodes[self.oracle], 'st_ctime_ns', 457)
        self.assertFalse(self.bound(self.discovery))
        self.node(self.oracle, stat.S_IFREG | 0o444, len(self.payload_bytes))
        self.after_read = lambda: self.resolved.update({self.staged: inputs.ORACLE})
        self.assertFalse(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [len(self.payload_bytes) + 1] * 2)

    def test_missing_dangling_cyclic_and_unreadable_inputs_refuse(self):
        for error in (FileNotFoundError('dangling'), RuntimeError('symlink cycle')):
            self.resolved[self.staged] = error
            self.assertFalse(self.bound(self.staged))
        self.resolved[self.staged] = self.oracle
        with mock.patch.object(Path, 'open', side_effect=PermissionError('unreadable')):
            self.assertFalse(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [])


class Cgrun005CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun005'
    oracle = inputs.ORACLE.with_name('cgrun005.stdout')
    oracle_sha256 = 'a3aa43b3030cfe76e261cecfcbf8b1b6935f658f603751586e78439435498fee'
    payload_bytes = b'196596\n'


class Cgrun006CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun006'
    oracle = inputs.ORACLE.with_name('cgrun006.stdout')
    oracle_sha256 = '1a252402972f6057fa53cc172b52b9ffca698e18311facd0f3b06ecaaef79e17'
    payload_bytes = b'13\n'


class _RetainedInputControls(_MemoryFiles):
    tmp_root = Path('/__official_capture_memory__/capsule/retained-scratch/tmp')
    work_prefix = 'official-cases-codeGen'
    directory_alias = 'cases'

    def setUp(self):
        super().setUp()
        self.capsule = self.tmp.parent.parent
        self.original_tmp = self.capsule / 'scratch/tmp'
        self.original_target = (self.original_tmp / self.work.name
                                / 'discovery/cases' / (self.case + '.stdout'))
        for q in (self.capsule, self.tmp.parent, self.capsule / 'scratch'):
            self.node(q, stat.S_IFDIR | 0o700)
        self.resolved[self.staged] = FileNotFoundError('original scratch was cleaned')
        self.links = {self.staged: str(self.original_target),
                      self.discovery.parent: str(self.oracle.parent)}
        def readlink(q):
            value = self.links.get(q, FileNotFoundError(str(q)))
            if isinstance(value, BaseException):
                raise value
            return value
        patch = mock.patch.object(os, 'readlink', readlink)
        patch.start()
        self.addCleanup(patch.stop)

    def retained(self, path=None, *, tmp=None, original=None, oracle=None, sha=None):
        return inputs.is_bound_retained_expected_input(
            self.staged if path is None else path, self.tmp if tmp is None else tmp,
            self.original_tmp if original is None else original,
            self.oracle if oracle is None else oracle,
            self.oracle_sha256 if sha is None else sha)

    def test_positive_retained_link_proves_pinned_counterpart_and_counts_payload(self):
        self.assertFalse(self.bound(self.staged))
        self.assertTrue(self.retained())
        self.assertEqual(self.links[self.staged], str(self.original_target))
        self.assertGreater(len(os.fsencode(self.links[self.staged])), 0)
        self.assertEqual(self.read_sizes, [len(self.payload_bytes) + 1])

    def test_actual_outputs_copies_discovery_and_other_cases_never_qualify(self):
        for q in (*self.raws, self.discovery,
                  self.staged.with_name('cgrun004.stdout'),
                  self.staged.with_name(self.case + '.stdout.bin')):
            self.assertFalse(self.retained(q))
        self.node(self.staged, stat.S_IFREG | 0o600, len(self.payload_bytes))
        self.assertFalse(self.retained())
        self.assertEqual(self.read_sizes, [])

    def test_only_exact_same_capsule_original_mapping_is_proven(self):
        for original in (Path('relative/tmp'), Path('/elsewhere/scratch/tmp'),
                         self.capsule / 'other/tmp', self.original_tmp / '..' / 'tmp'):
            self.assertFalse(self.retained(original=original))
        for tmp in (Path('relative/tmp'), self.capsule / 'retained-other/tmp',
                    self.tmp / '..' / 'tmp'):
            self.assertFalse(self.retained(tmp=tmp))
        self.assertEqual(self.read_sizes, [])

    def test_original_link_spelling_is_exact_not_normalized(self):
        for target in (str(self.oracle), str(self.discovery),
                       str(self.original_target).replace('/discovery/', '/other/'),
                       str(self.original_target).replace('/discovery/', '/discovery/../discovery/'),
                       str(self.original_target).replace('/discovery/', '//discovery/'),
                       str(self.original_target.relative_to(self.capsule)),
                       str(self.original_target.with_name('cgrun004.stdout'))):
            self.links[self.staged] = target
            self.assertFalse(self.retained())
        self.assertEqual(self.read_sizes, [])

    def test_wrong_oracle_hash_and_unrelated_closed_pairs_refuse(self):
        other = Cgrun006RetainedInputTest if self.case == 'cgrun005' else Cgrun005RetainedInputTest
        for oracle, sha in ((self.oracle, '0' * 64), (self.oracle, self.oracle_sha256.upper()),
                            (other.oracle, other.oracle_sha256),
                            (inputs.ORACLE, inputs.ORACLE_SHA256)):
            self.assertFalse(self.retained(oracle=oracle, sha=sha))
        self.assertEqual(self.read_sizes, [])

    def test_retained_roots_and_staged_parents_must_be_real_and_owned(self):
        parents = (self.capsule, self.tmp.parent, self.tmp, self.work,
                   self.staged.parent, self.staged.parent.parent)
        for q in parents:
            before = self.nodes[q]
            for mode, uid in ((stat.S_IFLNK | 0o777, os.geteuid()),
                              (stat.S_IFDIR | 0o700, os.geteuid() + 1)):
                self.node(q, mode, uid=uid)
                self.assertFalse(self.retained())
            self.nodes[q] = before
        self.node(self.staged, stat.S_IFLNK | 0o777, uid=os.geteuid() + 1)
        self.assertFalse(self.retained())
        self.assertEqual(self.read_sizes, [])

    def test_discovery_alias_must_be_exact_pinned_directory_symlink(self):
        alias = self.discovery.parent
        before = self.nodes[alias]
        self.node(alias, stat.S_IFDIR | 0o700)
        self.assertFalse(self.retained())
        self.nodes[alias] = before
        for target in ('/elsewhere', str(self.oracle.parent) + '/.',
                       str(self.oracle.parent) + '/other/..'):
            self.links[alias] = target
            self.assertFalse(self.retained())
        self.links[alias] = str(self.oracle.parent)
        self.resolved[alias] = Path('/elsewhere')
        self.assertFalse(self.retained())

    def test_live_original_target_and_aliased_original_tree_refuse(self):
        parent = self.capsule / 'scratch'
        for component in self.original_target.relative_to(parent).parts[:-1]:
            parent = parent / component
            self.node(parent, stat.S_IFDIR | 0o700)
        self.node(self.original_target, stat.S_IFREG | 0o444, len(self.payload_bytes))
        self.assertFalse(self.retained())
        del self.nodes[self.original_target]
        self.node(self.original_tmp, stat.S_IFLNK | 0o777)
        self.assertFalse(self.retained())
        self.assertEqual(self.read_sizes, [])

    def test_link_text_identity_uid_or_parent_repoint_during_read_refuses(self):
        mutations = (
            lambda: self.links.update({self.staged: str(self.oracle)}),
            lambda: setattr(self.nodes[self.staged], 'st_ctime_ns', 789),
            lambda: setattr(self.nodes[self.staged], 'st_uid', os.geteuid() + 1),
            lambda: setattr(self.nodes[self.staged.parent], 'st_ino', 999),
            lambda: self.links.update({self.discovery.parent: '/elsewhere'}),
            lambda: self.resolved.update({self.work: Path('/elsewhere')}),
        )
        for mutate in mutations:
            with self.subTest(mutation=mutate):
                nodes = {q: SimpleNamespace(**vars(v)) for q, v in self.nodes.items()}
                resolved, links = dict(self.resolved), dict(self.links)
                self.after_read = mutate
                self.assertFalse(self.retained())
                self.nodes, self.resolved, self.links = nodes, resolved, links

    def test_changed_or_missing_counterpart_and_hash_bytes_refuse(self):
        self.payload = b'x' * len(self.payload_bytes)
        self.assertFalse(self.retained())
        self.payload = self.payload_bytes
        self.resolved[self.discovery] = FileNotFoundError('missing retained counterpart')
        self.assertFalse(self.retained())
        self.resolved[self.discovery] = self.oracle
        self.node(self.oracle, stat.S_IFREG | 0o444, 1 << 60)
        self.assertFalse(self.retained())

    def test_missing_cyclic_or_unreadable_retained_provenance_refuses(self):
        for error in (FileNotFoundError('missing link'), PermissionError('unreadable link'),
                      RuntimeError('cycle')):
            self.links[self.staged] = error
            self.assertFalse(self.retained())
        self.assertEqual(self.read_sizes, [])

    def test_success_never_identifies_arbitrary_dangling_input_roles(self):
        for q in (self.tmp / self.staged.relative_to(self.tmp).with_name('cgrun007.stdout'),
                  self.tmp / 'nested' / self.staged.relative_to(self.tmp),
                  self.tmp / '..' / self.staged.relative_to(self.tmp),
                  self.staged.with_name(self.case + '.run.stdout')):
            self.assertFalse(self.retained(q))
        self.assertFalse(self.retained(Path(str(self.staged.relative_to(self.tmp)))))
        self.assertEqual(self.read_sizes, [])


class Cgrun005RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun005'
    oracle = inputs.CGRUN005_ORACLE
    oracle_sha256 = inputs.CGRUN005_ORACLE_SHA256
    payload_bytes = b'196596\n'


class Cgrun006RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun006'
    oracle = inputs.CGRUN006_ORACLE
    oracle_sha256 = inputs.CGRUN006_ORACLE_SHA256
    payload_bytes = b'13\n'


class Cgrun008CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun008'
    oracle = inputs.ORACLE.with_name('cgrun008.stdout')
    oracle_sha256 = 'a1fb50e6c86fae1679ef3351296fd6713411a08cf8dd1790a4fd05fae8688164'
    payload_bytes = b'12\n'


class Cgrun008RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun008'
    oracle = inputs.ORACLE.with_name('cgrun008.stdout')
    oracle_sha256 = 'a1fb50e6c86fae1679ef3351296fd6713411a08cf8dd1790a4fd05fae8688164'
    payload_bytes = b'12\n'


class Cgrun009CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun009'
    oracle = inputs.ORACLE.with_name('cgrun009.stdout')
    oracle_sha256 = 'f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06'
    payload_bytes = b'5\n'


class Cgrun009RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun009'
    oracle = inputs.ORACLE.with_name('cgrun009.stdout')
    oracle_sha256 = 'f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06'
    payload_bytes = b'5\n'


class Cgrun010CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun010'
    oracle = inputs.ORACLE.with_name('cgrun010.stdout')
    oracle_sha256 = '10159baf262b43a92d95db59dae1f72c645127301661e0a3ce4e38b295a97c58'
    payload_bytes = b'7\n'


class Cgrun010RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun010'
    oracle = inputs.ORACLE.with_name('cgrun010.stdout')
    oracle_sha256 = '10159baf262b43a92d95db59dae1f72c645127301661e0a3ce4e38b295a97c58'
    payload_bytes = b'7\n'


class NextBatchCrossPairControls(_MemoryFiles, unittest.TestCase):
    case = 'cgrun008'
    work_prefix = 'official-cases-codeGen'
    directory_alias = 'cases'
    oracle = inputs.ORACLE.with_name('cgrun008.stdout')
    oracle_sha256 = 'a1fb50e6c86fae1679ef3351296fd6713411a08cf8dd1790a4fd05fae8688164'
    payload_bytes = b'12\n'

    def test_new_batch_oracle_hash_role_cross_products_refuse_before_read(self):
        rows = (Cgrun008CaptureInputsTest, Cgrun009CaptureInputsTest,
                Cgrun010CaptureInputsTest)
        for role in rows:
            path = self.discovery.with_name(role.case + '.stdout')
            for oracle in rows:
                for sha in rows:
                    if role is oracle and oracle is sha:
                        continue
                    with self.subTest(role=role.case, oracle=oracle.case, sha=sha.case):
                        self.assertFalse(self.bound(path, oracle=oracle.oracle,
                                                    sha=sha.oracle_sha256))
        self.assertEqual(self.read_sizes, [])


class Cgrun011CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun011'
    oracle = inputs.ORACLE.with_name('cgrun011.stdout')
    oracle_sha256 = '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0'
    payload_bytes = b'42\n'


class Cgrun011RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun011'
    oracle = inputs.ORACLE.with_name('cgrun011.stdout')
    oracle_sha256 = '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0'
    payload_bytes = b'42\n'


class Cgrun012CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun012'
    oracle = inputs.ORACLE.with_name('cgrun012.stdout')
    oracle_sha256 = '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0'
    payload_bytes = b'42\n'


class Cgrun012RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun012'
    oracle = inputs.ORACLE.with_name('cgrun012.stdout')
    oracle_sha256 = '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0'
    payload_bytes = b'42\n'


class EqualGoldenPathControls(_MemoryFiles, unittest.TestCase):
    # Three different pinned paths share 42LF. The digest alone grants no role.
    work_prefix = 'official-cases-codeGen'
    directory_alias = 'cases'
    case = 'cgrun011'
    oracle = inputs.ORACLE.with_name('cgrun011.stdout')
    oracle_sha256 = '084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0'
    payload_bytes = b'42\n'

    def test_equal_goldens_still_require_the_exact_case_path_and_role(self):
        self.assertEqual(inputs.CGRUN011_ORACLE_SHA256,
                         inputs.CGRUN012_ORACLE_SHA256)
        self.assertEqual(inputs.CGRUN011_ORACLE_SHA256, inputs.ORACLE_SHA256)
        for foreign in (inputs.CGRUN012_ORACLE, inputs.ORACLE):
            with self.subTest(oracle=foreign):
                self.assertNotEqual(self.oracle, foreign)
                self.assertFalse(self.bound(self.discovery, oracle=foreign))
                # Even the correct foreign role cannot point at our equal-byte oracle.
                path = self.discovery.with_name(foreign.name)
                self.node(path, stat.S_IFLNK | 0o777)
                self.resolved[path] = self.oracle
                self.assertFalse(self.bound(path, oracle=foreign))
        self.assertEqual(self.read_sizes, [])

    def test_adjacent_unselected_roles_and_raw_output_links_stay_captured(self):
        for name in ('cgrun007', 'cgrun013', 'cgrun014'):
            path = self.discovery.with_name(name + '.stdout')
            self.node(path, stat.S_IFLNK | 0o777)
            self.resolved[path] = self.oracle
            self.assertFalse(self.bound(path, oracle=self.oracle.with_name(name + '.stdout')))
        for path in self.raws:
            self.node(path, stat.S_IFLNK | 0o777)
            self.resolved[path] = inputs.CGRUN012_ORACLE
            self.assertFalse(self.bound(path, oracle=inputs.CGRUN012_ORACLE))
        self.assertEqual(self.read_sizes, [])


class Cgrun013CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun013'
    oracle = inputs.ORACLE.with_name('cgrun013.stdout')
    oracle_sha256 = 'e59660ee960c614fb40611beef4aa18a0589f7268737473eb924ea2c300b7460'
    payload_bytes = b'"43\\n"\n'


class Cgrun013RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun013'
    oracle = inputs.ORACLE.with_name('cgrun013.stdout')
    oracle_sha256 = 'e59660ee960c614fb40611beef4aa18a0589f7268737473eb924ea2c300b7460'
    payload_bytes = b'"43\\n"\n'


class Cgrun014CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun014'
    oracle = inputs.ORACLE.with_name('cgrun014.stdout')
    oracle_sha256 = 'a3a2cf633f4e293ab3c0b45cc91ba60141374788900a734449da87627c7e9c6f'
    payload_bytes = b'"-42.0 -42.0\\n"\n'


class Cgrun014RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun014'
    oracle = inputs.ORACLE.with_name('cgrun014.stdout')
    oracle_sha256 = 'a3a2cf633f4e293ab3c0b45cc91ba60141374788900a734449da87627c7e9c6f'
    payload_bytes = b'"-42.0 -42.0\\n"\n'


class Cgrun015CaptureInputsTest(_MultiCaseControls, unittest.TestCase):
    case = 'cgrun015'
    oracle = inputs.ORACLE.with_name('cgrun015.stdout')
    oracle_sha256 = '559aead08264d5795d3909718cdd05abd49572e84fe55590eef31a88a08fdffd'
    payload_bytes = b'A'

    def test_exact_a_has_no_newline_and_reads_at_most_two_bytes(self):
        self.assertTrue(self.bound(self.discovery))
        for payload in (b'', b'B', b'A\n', b'A\0', b'Aextra'):
            self.payload = payload
            self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [2] * 6)

    def test_source_path_cannot_supply_golden_input_provenance(self):
        source_role = self.staged.with_suffix('.hs')
        self.node(source_role, stat.S_IFLNK | 0o777)
        self.resolved[source_role] = self.oracle
        self.assertFalse(self.bound(source_role))
        self.resolved[self.staged] = self.oracle.with_suffix('.hs')
        self.assertFalse(self.bound(self.staged))
        self.assertEqual(self.read_sizes, [])

    def test_adjacent_case_and_previous_golden_pairs_stay_distinct(self):
        for row in (Cgrun013CaptureInputsTest, Cgrun014CaptureInputsTest):
            self.assertFalse(self.bound(self.discovery, oracle=row.oracle,
                                        sha=row.oracle_sha256))
            self.assertFalse(self.bound(self.discovery, sha=row.oracle_sha256))
        foreign = self.oracle.with_name('cgrun016.stdout')
        self.assertFalse(self.bound(self.discovery.with_name(foreign.name),
                                    oracle=foreign))
        self.assertEqual(self.read_sizes, [])


class Cgrun015RetainedInputTest(_RetainedInputControls, unittest.TestCase):
    case = 'cgrun015'
    oracle = inputs.ORACLE.with_name('cgrun015.stdout')
    oracle_sha256 = '559aead08264d5795d3909718cdd05abd49572e84fe55590eef31a88a08fdffd'
    payload_bytes = b'A'

    def test_source_counterpart_is_not_retained_golden_provenance(self):
        self.resolved[self.discovery] = self.oracle.with_suffix('.hs')
        self.assertFalse(self.retained())
        self.assertEqual(self.read_sizes, [])


class QuotedGoldenBoundaryControls(_MemoryFiles, unittest.TestCase):
    work_prefix = 'official-cases-codeGen'
    directory_alias = 'cases'
    case = 'cgrun014'
    oracle = inputs.ORACLE.with_name('cgrun014.stdout')
    oracle_sha256 = 'a3a2cf633f4e293ab3c0b45cc91ba60141374788900a734449da87627c7e9c6f'
    payload_bytes = b'"-42.0 -42.0\\n"\n'

    def test_longer_exact_golden_read_is_seventeen_bytes_not_a_generic_unbounded_read(self):
        self.assertEqual(len(self.payload_bytes), 16)
        self.assertTrue(self.bound(self.discovery))
        self.payload += b'extra'
        self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [17, 17])

    def test_haskell_show_quotes_and_escaped_newline_are_not_normalized(self):
        for payload in (b'-42.0 -42.0\n', b'"-42.0 -42.0\n"\n',
                        b'"-42.0 -42.0\\r"\n'):
            self.payload = payload
            self.assertFalse(self.bound(self.discovery))
        self.assertEqual(self.read_sizes, [17, 17, 17])

    def test_cross_pair_adjacent_foreign_case_and_raw_output_roles_stay_captured(self):
        for row in (Cgrun013CaptureInputsTest, Cgrun014CaptureInputsTest):
            wrong_role = 'cgrun014' if row.case == 'cgrun013' else 'cgrun013'
            self.assertFalse(self.bound(self.discovery.with_name(wrong_role + '.stdout'),
                                        oracle=row.oracle, sha=row.oracle_sha256))
        foreign = self.oracle.with_name('cgrun015.stdout')
        self.assertFalse(self.bound(self.discovery.with_name(foreign.name), oracle=foreign,
            sha='559aead08264d5795d3909718cdd05abd49572e84fe55590eef31a88a08fdffd'))
        for path in self.raws:
            self.node(path, stat.S_IFLNK | 0o777)
            self.resolved[path] = self.oracle
            self.assertFalse(self.bound(path))
        self.assertEqual(self.read_sizes, [])


if __name__ == '__main__':
    unittest.main()
