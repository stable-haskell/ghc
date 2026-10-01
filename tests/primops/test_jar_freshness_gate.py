# SPDX-License-Identifier: Apache-2.0
"""B5A-3: jar freshness gate — stale bytecode must force a rebuild.

Ten-plus test modules shared an existence-only guard: when both jars were
present, ``_ensure_jars`` returned without rebuilding, so a source edit (or
mutant) made *after* the jar build was silently ignored and the test passed
on stale bytecode (review B5A-3: ``writeword8-offset-const0`` and
``touch-wrong-slot`` survived until ``rm -rf .build``).

The fix records a sha256 stamp of the jar inputs (``jvm/rts/src`` and
``jvm/compiler/src``) after every ``make jvm`` and rebuilds whenever the
jars are missing, the stamp is missing/corrupt, or the current input digest
differs. Fail-closed: any read error reports stale.

These tests are hermetic: each module under test is loaded by path, its
``ROOT``/``RTS_JAR``/``COMPILER_JAR`` globals are pointed at a scratch tree,
and ``subprocess.run`` (the ``make jvm`` invocation) is mocked, so no real
build runs. ``MODULES`` lists the gated modules; it grows with each fix
commit until it covers every carrier of the old guard.
"""

from __future__ import annotations

import importlib.util
import shutil
import subprocess
import tempfile
import unittest
from contextlib import ExitStack
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]

MODULES = (
    "tests/primops/test_writeword8_emitrun.py",
    "tests/primops/test_touch_keepalive.py",
    "tests/primops/test_readword8_admission.py",
    "tests/primops/test_readword8_emitrun.py",
    "tests/primops/test_writeword8_admission.py",
    "tests/primops/test_touch_admission.py",
    "tests/primops/test_touch_fence.py",
    "tests/primops/test_eqaddr_admission.py",
    "tests/primops/test_nulladdr_admission.py",
    "tests/primops/test_plusaddr_admission.py",
    "tests/primops/test_stablename_admission.py",
    "tests/primops/test_noduplicate_admission.py",
    "tests/primops/test_datatag_admission.py",
    "tests/primops/test_tagtoenum_admission.py",
    "tests/primops/test_widechar_admission.py",
    "tests/jstg_reader/test_reader_fe235.py",
)

_JAR_SRC_DIRS = ("jvm/rts/src", "jvm/compiler/src")
_STAMP_REL = Path(".build/jvm/.jar-inputs.sha256")


def _load(rel: str):
    path = ROOT / rel
    spec = importlib.util.spec_from_file_location("jar_gate_probe_" + path.stem, path)
    assert spec is not None and spec.loader is not None, rel
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _ok_result() -> subprocess.CompletedProcess:
    return subprocess.CompletedProcess(args=["make", "jvm"], returncode=0, stdout="", stderr="")


class JarFreshnessGate(unittest.TestCase):
    def _fake_tree(self, tmp: Path) -> None:
        for d in _JAR_SRC_DIRS:
            src = tmp / d
            src.mkdir(parents=True)
            (src / "Sample.java").write_text("class Sample {}\n", encoding="utf-8")

    def _run_with(self, mod, tmp: Path, run_mock: mock.Mock) -> None:
        rts = tmp / ".build" / "jvm" / "ghc-jvm-rts.jar"
        comp = tmp / ".build" / "jvm" / "ghc-jvm-compiler.jar"
        with ExitStack() as stack:
            stack.enter_context(mock.patch.object(mod, "ROOT", tmp))
            stack.enter_context(mock.patch.object(mod, "RTS_JAR", rts))
            stack.enter_context(mock.patch.object(mod, "COMPILER_JAR", comp))
            stack.enter_context(mock.patch("subprocess.run", run_mock))
            mod._ensure_jars()

    def _fresh_state(self, mod, tmp: Path, run_mock: mock.Mock) -> None:
        """Drive the module to a fresh state: one build, jars appear."""
        self._run_with(mod, tmp, run_mock)
        self.assertEqual(run_mock.call_count, 1)
        for name in ("ghc-jvm-rts.jar", "ghc-jvm-compiler.jar"):
            jar = tmp / ".build" / "jvm" / name
            jar.parent.mkdir(parents=True, exist_ok=True)
            jar.write_bytes(b"fake-jar")
        self._run_with(mod, tmp, run_mock)
        self.assertEqual(run_mock.call_count, 1, "fresh jars must skip make")

    def test_missing_jars_triggers_make(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                run_mock = mock.Mock(return_value=_ok_result())
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    self._run_with(mod, tmp, run_mock)
                    self.assertEqual(run_mock.call_count, 1)

    def test_fresh_tree_skips_make(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                run_mock = mock.Mock(return_value=_ok_result())
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    self._fresh_state(mod, tmp, run_mock)

    def test_changed_source_forces_rebuild(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                run_mock = mock.Mock(return_value=_ok_result())
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    self._fresh_state(mod, tmp, run_mock)
                    with (tmp / "jvm/rts/src/Sample.java").open("a", encoding="utf-8") as fh:
                        fh.write("// mutant\n")
                    self._run_with(mod, tmp, run_mock)
                    self.assertEqual(run_mock.call_count, 2, "stale source must rebuild")

    def test_added_source_forces_rebuild(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                run_mock = mock.Mock(return_value=_ok_result())
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    self._fresh_state(mod, tmp, run_mock)
                    (tmp / "jvm/compiler/src/New.java").write_text("class New {}\n", encoding="utf-8")
                    self._run_with(mod, tmp, run_mock)
                    self.assertEqual(run_mock.call_count, 2, "added source must rebuild")

    def test_removed_source_forces_rebuild(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                run_mock = mock.Mock(return_value=_ok_result())
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    self._fresh_state(mod, tmp, run_mock)
                    (tmp / "jvm/compiler/src/Sample.java").unlink()
                    self._run_with(mod, tmp, run_mock)
                    self.assertEqual(run_mock.call_count, 2, "removed source must rebuild")

    def test_missing_stamp_forces_rebuild(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                run_mock = mock.Mock(return_value=_ok_result())
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    self._fresh_state(mod, tmp, run_mock)
                    (tmp / _STAMP_REL).unlink()
                    self._run_with(mod, tmp, run_mock)
                    self.assertEqual(run_mock.call_count, 2, "missing stamp must rebuild")

    def test_corrupt_stamp_forces_rebuild(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                run_mock = mock.Mock(return_value=_ok_result())
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    self._fresh_state(mod, tmp, run_mock)
                    (tmp / _STAMP_REL).write_text("not-a-digest\n", encoding="utf-8")
                    self._run_with(mod, tmp, run_mock)
                    self.assertEqual(run_mock.call_count, 2, "corrupt stamp must rebuild")

    def test_missing_source_root_forces_rebuild(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                run_mock = mock.Mock(return_value=_ok_result())
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    self._fresh_state(mod, tmp, run_mock)
                    shutil.rmtree(tmp / "jvm/compiler/src")
                    self._run_with(mod, tmp, run_mock)
                    self.assertEqual(run_mock.call_count, 2, "missing source root must rebuild")

    def test_failed_make_raises_and_writes_no_stamp(self) -> None:
        for rel in MODULES:
            with self.subTest(module=rel):
                mod = _load(rel)
                bad = subprocess.CompletedProcess(args=["make", "jvm"], returncode=1, stdout="", stderr="boom")
                run_mock = mock.Mock(return_value=bad)
                with tempfile.TemporaryDirectory(prefix="jar-gate-") as td:
                    tmp = Path(td)
                    self._fake_tree(tmp)
                    with self.assertRaises(AssertionError):
                        self._run_with(mod, tmp, run_mock)
                    self.assertFalse((tmp / _STAMP_REL).exists(), "failed build must not stamp")

    def test_real_tree_digest_stable(self) -> None:
        mod = _load(MODULES[0])
        first = mod._jar_inputs_digest()
        self.assertIsNotNone(first)
        assert first is not None
        self.assertEqual(len(first), 64)
        int(first, 16)
        self.assertEqual(mod._jar_inputs_digest(), first)
