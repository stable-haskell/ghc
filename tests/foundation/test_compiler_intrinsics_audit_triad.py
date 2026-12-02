#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Compiler-intrinsics audit triad (lane ``compiler-intrinsics-audit``).

Owned scope: ``jvm/compiler/src/ghcjvm/compiler/{BigNatIntrinsic,
BytePackIntrinsic,ConcSyncIntrinsic,CStringIntrinsic,ForeignPtrIntrinsic,
AddrAbiLowering,ComprehensionSumLowering,FloatLaneLowering,
FoldShowLowering}.java`` + ``jvm/compiler/test/`` + this file.

* regression: the ``addForeignPtrConcFinalizer`` wrapper fast path in
  ``ForeignPtrIntrinsic`` used to convert every non-``FALLBACK`` dispatcher
  status to ``RETURN`` (pop the status, stage ``()``, answer ``RETURN``).
  After the ``Weak.mk`` CAS commits, ``addConcFinalizer`` can still answer
  ``YIELD`` (triggered weak pass) or ``FAULT`` (e.g. ``REFUSED: mkWeak#
  key must be a heap object``); the reference STG body propagates those,
  so swallowing them to ``RETURN`` drops a fault the program must raise.
  The fix converts only ``RETURN`` (stage ``()``) and returns every other
  status verbatim; the worker path is byte-identical. These legs fail on
  the pre-fix text (defect pattern present, ``RETURN`` branch absent, and
  the live Java check reports ``got=2 want=9``) and pass post-fix (53/53
  Java checks green, ``exec-wrapper-fault-passthrough`` returns ``FAULT``).
* positive (+): valid boundary and real-shape inputs across the audited
  surface -- the worker/wrapper/wrapper1 ``RETURN`` legs execute end to
  end through the real RTS, fallback execution leaves registers untouched,
  the lint gate reports zero findings on all 9 owned files, and every
  ``BigNatIntrinsic`` RTS method name resolves in ``BigNatOps`` (plus the
  other eight files' RTS entry points resolve).
* negative (-): malformed inputs fail closed deterministically -- unknown
  names, free variables, wrong arities/lanes/results, missing
  constructors, and wrong units/modules all refuse without emitting, and
  unevaluated contents fall through to the untouched reference body.
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRCROOT = ROOT / "jvm/compiler/src"
COMPILER_TESTROOT = ROOT / "jvm/compiler/test"
RTS_SRCROOT = ROOT / "jvm/rts/src"
COMPILER_SRC = COMPILER_SRCROOT / "ghcjvm/compiler"
COMPILER_TEST = COMPILER_TESTROOT / "ghcjvm/compiler"
RTS_SRC = RTS_SRCROOT / "ghcjvm/rts"

OWNED = [
    "BigNatIntrinsic.java",
    "BytePackIntrinsic.java",
    "ConcSyncIntrinsic.java",
    "CStringIntrinsic.java",
    "ForeignPtrIntrinsic.java",
    "AddrAbiLowering.java",
    "ComprehensionSumLowering.java",
    "FloatLaneLowering.java",
    "FoldShowLowering.java",
]

FIX_PATH = "jvm/compiler/src/ghcjvm/compiler/ForeignPtrIntrinsic.java"
# Distinctive marker introduced by the fix (used for pre-change resolution).
MARKER = "converts only RETURN"
CHECK_CLASS = "ghcjvm.compiler.ForeignPtrWrapperStatusCheck"
CHECK_SRC = COMPILER_TEST / "ForeignPtrWrapperStatusCheck.java"

EXPECTED_JAVA_CHECKS = 53


def _java_home() -> tuple[Path, Path]:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        javac = Path(java_home) / "bin" / "javac"
        java = Path(java_home) / "bin" / "java"
    else:
        javac = Path(shutil.which("javac") or "")
        java = Path(shutil.which("java") or "")
    assert javac.is_file(), "javac not found (JAVA_HOME or PATH): JDK 25 required"
    assert java.is_file(), "java not found (JAVA_HOME or PATH): JDK 25 required"
    return javac, java


def _run(cmd: list[str], cwd: Path, timeout: int = 300) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, timeout=timeout)


def _resolve_pre_change_parent(marker: str) -> str:
    """Parent commit before the marker, or HEAD when the fix is uncommitted.

    Mirrors the lane rule: ``git log --reverse --format=%P -S <marker>``
    (no ``-n 1``); the first hit is the commit that introduced the marker,
    so its first parent is the pre-change state. Empty output means the
    marker lives only in the working tree, so HEAD is the pre-change state.
    """
    proc = _run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", FIX_PATH],
        cwd=ROOT,
    )
    assert proc.returncode == 0, f"git log failed: {proc.stderr}"
    for line in proc.stdout.splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    head = _run(["git", "rev-parse", "HEAD"], cwd=ROOT)
    assert head.returncode == 0, f"git rev-parse failed: {head.stderr}"
    return head.stdout.strip()


def _show_blob(rev: str) -> str:
    proc = _run(["git", "show", f"{rev}:{FIX_PATH}"], cwd=ROOT)
    assert proc.returncode == 0, f"git show {rev} failed: {proc.stderr}"
    return proc.stdout


class CompilerIntrinsicsAuditTriad(unittest.TestCase):
    java_out: str = ""
    java_checks: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        javac, java = _java_home()
        tmp = Path(tempfile.mkdtemp(prefix="intrinsics-audit-"))
        cls._tmp = tmp
        classes = tmp / "classes"
        classes.mkdir()
        compile_proc = _run(
            [
                str(javac),
                "-Xlint:all",
                "-Werror",
                "-sourcepath",
                f"{RTS_SRCROOT}{os.pathsep}{COMPILER_SRCROOT}{os.pathsep}{COMPILER_TESTROOT}",
                "-d",
                str(classes),
                str(CHECK_SRC),
            ],
            cwd=ROOT,
            timeout=600,
        )
        assert compile_proc.returncode == 0, (
            "hermetic javac failed:\n" + compile_proc.stdout + compile_proc.stderr
        )
        run_proc = _run(
            [str(java), "-Xverify:all", "-Xmx1g", "-cp", str(classes), CHECK_CLASS],
            cwd=ROOT,
            timeout=600,
        )
        out = run_proc.stdout + run_proc.stderr
        cls.java_out = out
        assert run_proc.returncode == 0, f"Java check failed:\n{out}"
        for line in out.splitlines():
            if line.startswith("foreignptrwrapperstatus-checks "):
                cls.java_checks = int(line.rsplit(" ", 1)[1])
        assert cls.java_checks == EXPECTED_JAVA_CHECKS, (
            f"expected {EXPECTED_JAVA_CHECKS} Java checks, got {cls.java_checks}:\n{out}"
        )
        assert "\nFAIL " not in out and not out.startswith("FAIL "), (
            f"Java check reported failures:\n{out}"
        )

    # ---------------------------------------------------------- regression

    def test_regression_prefix_lacks_fix(self) -> None:
        parent = _resolve_pre_change_parent(MARKER)
        pre = _show_blob(parent)
        self.assertNotIn(MARKER, pre, f"marker unexpectedly present at {parent}")
        self.assertNotIn("cb.if_icmpne(direct)", pre,
                         f"RETURN branch unexpectedly present at {parent}")
        # The defect-era shape: a single FALLBACK branch, then unconditional
        # pop/stage/RETURN for the wrapper.
        self.assertIn("cb.if_icmpeq(fallback)", pre)
        self.assertIn("if (kind == Kind.WRAPPER)", pre)

    def test_regression_postfix_has_fix(self) -> None:
        post = (ROOT / FIX_PATH).read_text()
        self.assertIn(MARKER, post)
        self.assertIn("Label direct = cb.newLabel();", post)
        self.assertIn("cb.if_icmpne(direct)", post)
        # The worker path keeps the verbatim single-branch shape.
        self.assertIn("cb.if_icmpeq(fallback)", post)

    def test_regression_fault_passthrough_executes(self) -> None:
        self.assertIn("ok exec-wrapper-fault-passthrough", self.java_out)
        self.assertIn("ok exec-wrapper-fault-message", self.java_out)
        self.assertIn("ok exec-wrapper-fault-untouched", self.java_out)
        self.assertIn("ok exec-worker-fault-passthrough", self.java_out)
        self.assertIn("ok bytecode-wrapper-return-branch", self.java_out)
        self.assertIn("ok bytecode-wrapper1-return-branch", self.java_out)

    # ---------------------------------------------------------- positive (+)

    def test_positive_return_paths_execute(self) -> None:
        for leg in (
            "ok exec-worker-return",
            "ok exec-worker-weak",
            "ok exec-wrapper-return",
            "ok exec-wrapper-unit",
            "ok exec-wrapper1-return",
            "ok exec-wrapper1-unit",
            "ok exec-fallback-return",
            "ok exec-fallback-untouched",
            "ok exec-fallback-unforced",
        ):
            with self.subTest(leg=leg):
                self.assertIn(leg, self.java_out)

    def test_positive_lint_clean_on_owned_files(self) -> None:
        # Informational JSON mode (no --check: that gate also covers
        # unrelated files outside this lane). The lane-owned assertion is
        # zero findings on the 9 owned files.
        proc = _run(
            [sys.executable, "scripts/lint_ghc_quality.py", "--json", "/tmp/audit-lint.json",
             "jvm/compiler"],
            cwd=ROOT,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        findings = json.loads(Path("/tmp/audit-lint.json").read_text())["findings"]
        owned_hits = [
            f for f in findings
            if any(f["path"].endswith("/" + name) for name in OWNED)
        ]
        self.assertEqual(owned_hits, [], f"lint findings on owned files: {owned_hits}")

    def test_positive_bignat_rts_names_resolve(self) -> None:
        src = (COMPILER_SRC / "BigNatIntrinsic.java").read_text()
        methods = sorted(set(re.findall(r'new OpSpec\("([A-Za-z0-9_]+)"', src)))
        self.assertGreater(len(methods), 100, "OpSpec table unexpectedly small")
        rts_methods: set[str] = set()
        for path in RTS_SRC.glob("*.java"):
            text = path.read_text()
            rts_methods.update(re.findall(r"public static \S+ (\w+)\s*\(", text))
        missing = [m for m in methods if m not in rts_methods]
        self.assertEqual(missing, [], f"intrinsic methods missing from RTS: {missing}")

    def test_positive_rts_entries_resolve(self) -> None:
        entries = {
            "ByteStringPackOps.java": ["tryPackShort"],
            "ThreadObserveOps.java": ["byteStringIndexEvaluated", "listThreadsBoxed"],
            "CStringOps.java": ["tryUnpackCString", "tryUnpackNBytes", "tryFoldrCString"],
            "CharPredTables.java": ["isSpace", "isAscii"],
            "ForeignPtrOps.java": ["addConcFinalizer"],
            "Addr.java": ["plusAddr", "minusAddr", "eqAddr", "readInt64OffAt",
                          "writeInt64OffAt"],
        }
        for file, names in entries.items():
            text = (RTS_SRC / file).read_text()
            for name in names:
                with self.subTest(entry=f"{file}::{name}"):
                    self.assertIn(name, text)

    # ---------------------------------------------------------- negative (-)

    def test_negative_malformed_calls_refuse(self) -> None:
        for leg in (
            "ok emit-negUnknown",
            "ok emit-negFree",
            "ok emit-negArity",
            "ok emit-negWorkerResult",
            "ok emit-negWrapperVoid",
            "ok emit-negLane",
            "ok emit-negNoCFin",
            "ok emit-negUnit",
            "ok emit-negModule",
            "ok bytecode-negUnknown-silent",
            "ok bytecode-negFree-silent",
            "ok bytecode-negArity-silent",
            "ok bytecode-negWorkerResult-silent",
            "ok bytecode-negWrapperVoid-silent",
            "ok bytecode-negLane-silent",
        ):
            with self.subTest(leg=leg):
                self.assertIn(leg, self.java_out)

    def test_negative_fail_closed_idiom_present(self) -> None:
        # Each owned file's own fail-closed spelling: boolean-gate
        # intrinsics refuse with `return false`, JSTG-to-JSTG rewrites with
        # a `Bail` refusal, the FP peephole with `Optional.empty()`, and the
        # pure ABI helper takes no JSTG input at all (gating lives with its
        # Codegen caller, outside this lane).
        idioms = {
            "BigNatIntrinsic.java": ["return false"],
            "BytePackIntrinsic.java": ["return false"],
            "ConcSyncIntrinsic.java": ["return false"],
            "CStringIntrinsic.java": ["return false"],
            "ForeignPtrIntrinsic.java": ["return false"],
            "ComprehensionSumLowering.java": ["throw refuse", "noteRefusal"],
            "FoldShowLowering.java": ["throw refuse", "noteRefusal"],
            "FloatLaneLowering.java": ["Optional.empty()"],
        }
        for name in OWNED:
            text = (COMPILER_SRC / name).read_text()
            with self.subTest(file=name):
                if name == "AddrAbiLowering.java":
                    self.assertNotIn("Jstg", text)
                else:
                    self.assertTrue(
                        any(idiom in text for idiom in idioms[name]),
                        f"{name} has no fail-closed refusal path",
                    )


if __name__ == "__main__":
    unittest.main()