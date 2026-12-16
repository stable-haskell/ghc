#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: explicit pinned checked-C index refusal.

Regression: an unreadable/hash-drift ``GHC_JVM_TEST_C_INDEX`` was
silently dropped by provisioning and replaced by dynamic-only rows,
so the adapter never saw (and refused on) the supplied broken index.
Positive (+): no-index and healthy pinned indexes still provision
(merged dyn+pinned). Negative (-): unreadable and hash-drift pinned
indexes return ``""``, call no candidate/nix provisioning, and leave
the supplied index in env for adapter refusal. Pure mocks, offline.
"""
import hashlib
import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load(name, rel):
    spec = importlib.util.spec_from_file_location(name, ROOT / rel)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


R = _load("pin78_runner", "scripts/run_upstream_runtests.py")
INSTALLED = "/nix/store/" + "a" * 32 + "-ghc-jvm-pixel-c-companions"
PINNED_IMG = b"pinned-image"
DYN_IMG = b"dyn-image"


class FakeCheckedCError(Exception):
    pass


class FakeCompanion:
    CheckedCError = FakeCheckedCError

    def __init__(self, rows=None, exc=None):
        self.rows = rows or []
        self.exc = exc
        self.calls = []

    def load_index(self, path):
        self.calls.append(str(path))
        if self.exc is not None and len(self.calls) == 1:
            raise self.exc
        return self.rows


def pinned_row(good=True):
    digest = hashlib.sha256(PINNED_IMG).hexdigest()
    return {"sources": {"pinned_c.c": "c" * 64}, "image": "pinned.so",
            "sha256": digest if good else "0" * 64,
            "symbols": {"pinned_sym": "int32->void"}}


def dyn_row():
    return {"sources": {"dyn_c.c": "d" * 64}, "image": "dyn.so",
            "sha256": hashlib.sha256(DYN_IMG).hexdigest(),
            "symbols": {"dyn_sym": "int32->void"}}


class PinnedIndexRefusalTest(unittest.TestCase):
    def setUp(self):
        R._CHECKED_C_PROVISION_CACHE.clear()
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        root = Path(self.tmp.name)
        self.tests = root / "tests"
        self.tests.mkdir()
        (self.tests / "dyn_c.c").write_text("void dyn_sym(int x) { (void)x; }\n", encoding="utf-8")
        self.pinned_dir = root / "pinned"
        self.pinned_dir.mkdir()
        (self.pinned_dir / "pinned.so").write_bytes(PINNED_IMG)
        self.pinned_manifest = self.pinned_dir / "manifest.json"
        self.pinned_manifest.write_text("{}\n", encoding="utf-8")
        self.candidate_calls = []
        self.nix_calls = []
        self.captured = {}

    def _candidate(self, src, cc, workdir):
        self.candidate_calls.append(str(src))
        Path(workdir, "dyn.so").write_bytes(DYN_IMG)
        return dyn_row()

    def _fake_run(self, argv, **kwargs):
        self.nix_calls.append(list(argv))
        store_src = Path(argv[3])
        self.captured["manifest"] = json.loads((store_src / "manifest.json").read_text(encoding="utf-8"))
        self.captured["pinned_img"] = (store_src / "pinned.so").read_bytes() if (store_src / "pinned.so").is_file() else None
        self.captured["dyn_img"] = (store_src / "dyn.so").read_bytes() if (store_src / "dyn.so").is_file() else None
        return SimpleNamespace(returncode=0, stdout=INSTALLED + "\n", stderr="")

    def _provision(self, fake, env):
        with mock.patch.object(R, "_checked_c_companion_module", return_value=fake), \
             mock.patch.object(R, "checked_c_candidate_row", side_effect=self._candidate), \
             mock.patch.object(R.shutil, "which", return_value="/fake/nix"), \
             mock.patch.object(R.subprocess, "run", side_effect=self._fake_run):
            return R.provision_checked_c_index(str(self.tests), "/fake/cc", env=env)

    def test_negative_unreadable_pinned_index_refused_no_dynamic(self):
        env = {R.TEST_C_INDEX_ENV: str(self.pinned_manifest)}
        fake = FakeCompanion(exc=RuntimeError("unreadable"))
        self.assertEqual(self._provision(fake, env), "")
        self.assertEqual(self.candidate_calls, [])
        self.assertEqual(self.nix_calls, [])
        self.assertEqual(env[R.TEST_C_INDEX_ENV], str(self.pinned_manifest))

    def test_negative_hash_drift_pinned_index_refused_no_dynamic(self):
        env = {R.TEST_C_INDEX_ENV: str(self.pinned_manifest)}
        fake = FakeCompanion(rows=[pinned_row(good=False)])
        self.assertEqual(self._provision(fake, env), "")
        self.assertEqual(self.candidate_calls, [])
        self.assertEqual(self.nix_calls, [])
        self.assertEqual(env[R.TEST_C_INDEX_ENV], str(self.pinned_manifest))

    def test_negative_maybe_provision_keeps_supplied_index_for_adapter(self):
        env = {R.TEST_C_INDEX_ENV: str(self.pinned_manifest)}
        fake = FakeCompanion(exc=RuntimeError("unreadable"))
        with mock.patch.object(R, "_checked_c_companion_module", return_value=fake), \
             mock.patch.object(R, "checked_c_candidate_row", side_effect=self._candidate), \
             mock.patch.object(R, "resolve_test_cc", return_value="/fake/cc"), \
             mock.patch.object(R.shutil, "which", return_value="/fake/nix"), \
             mock.patch.object(R.subprocess, "run", side_effect=self._fake_run):
            self.assertEqual(R.maybe_provision_checked_c_index(str(self.tests), "/exe/ghc", env), "")
        self.assertEqual(env[R.TEST_C_INDEX_ENV], str(self.pinned_manifest))
        self.assertEqual(self.candidate_calls, [])
        self.assertEqual(self.nix_calls, [])

    def test_positive_no_index_provisions_dynamic(self):
        self.assertEqual(self._provision(FakeCompanion(), {}), INSTALLED + "/manifest.json")
        self.assertEqual(len(self.candidate_calls), 1)
        libs = self.captured["manifest"]["libraries"]
        self.assertEqual([sorted(r["sources"]) for r in libs], [["dyn_c.c"]])
        self.assertEqual(self.captured["dyn_img"], DYN_IMG)

    def test_positive_healthy_pinned_merges_with_dynamic(self):
        env = {R.TEST_C_INDEX_ENV: str(self.pinned_manifest)}
        fake = FakeCompanion(rows=[pinned_row(good=True)])
        self.assertEqual(self._provision(fake, env), INSTALLED + "/manifest.json")
        libs = self.captured["manifest"]["libraries"]
        self.assertEqual(sorted(sorted(r["sources"])[0] for r in libs), ["dyn_c.c", "pinned_c.c"])
        self.assertEqual(self.captured["pinned_img"], PINNED_IMG)
        self.assertEqual(self.captured["dyn_img"], DYN_IMG)

    def test_positive_maybe_provision_replaces_env_only_on_success(self):
        env = {R.TEST_C_INDEX_ENV: str(self.pinned_manifest)}
        fake = FakeCompanion(rows=[pinned_row(good=True)])
        with mock.patch.object(R, "_checked_c_companion_module", return_value=fake), \
             mock.patch.object(R, "checked_c_candidate_row", side_effect=self._candidate), \
             mock.patch.object(R, "resolve_test_cc", return_value="/fake/cc"), \
             mock.patch.object(R.shutil, "which", return_value="/fake/nix"), \
             mock.patch.object(R.subprocess, "run", side_effect=self._fake_run):
            self.assertEqual(
                R.maybe_provision_checked_c_index(str(self.tests), "/exe/ghc", env),
                INSTALLED + "/manifest.json")
        self.assertEqual(env[R.TEST_C_INDEX_ENV], INSTALLED + "/manifest.json")

    def test_legacy_no_exe_route_and_opt_out_untouched(self):
        env = {R.TEST_C_INDEX_ENV: str(self.pinned_manifest)}
        with mock.patch.object(R, "provision_checked_c_index") as prov:
            self.assertEqual(R.maybe_provision_checked_c_index(str(self.tests), "", env), "")
            self.assertEqual(R.maybe_provision_checked_c_index(
                str(self.tests), "/exe/ghc", {R._CHECKED_C_PROVISION_ENV: "0"}), "")
        prov.assert_not_called()
        self.assertEqual(env[R.TEST_C_INDEX_ENV], str(self.pinned_manifest))


if __name__ == "__main__":
    unittest.main(verbosity=2)
