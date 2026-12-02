# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for lane rts-stack-decode-audit: explicit-stack decode audit.

The Java check class under test is ``ghcjvm.rts.StackDecodeCatchStmTagCheck``:
a deep audit of the lane-owned decode surface (``Stack``, ``StackBankPool``,
``StackCapture``, ``StackClone``, ``StackDecode*``, ``StackOverflowReportOps``,
``ContinuationCapture``, ``ContinuationOps``) against INV-STACK-001..005, plus
the one genuine defect the audit found and repaired: ``nativeTypeFor`` had no
arm for ``CatchStmFrame``, so a ``<catchStm>`` frame (``RETURN_POINT`` 0W/3R)
fell through to the generic return rule and was mislabeled ``TAG_RET_SMALL``
(30) with a fabricated small-bitmap layout. Native ground truth
(``rts/Exception.cmm`` ``CATCH_STM_FRAME``, cited by ``StmCatchOps``;
``ClosureTypes.hs`` declaration order ``ATOMICALLY_FRAME``,
``CATCH_RETRY_FRAME``, ``CATCH_STM_FRAME``) gives catch-STM its own frame
type, and the ``StackDecodeItbl`` contract states that STM frames map to
their native frame types. The repair adds ``TAG_CATCH_STM_FRAME`` (57) and
the ``CatchStmFrame`` identity arm.

INV-QUAL-007 triad mapping (static legs plus live ``javac``/``java`` legs):

* regression: the ``TAG_CATCH_STM_FRAME`` marker plus the ``CatchStmFrame``
  arm are present now and absent on the pre-change tree (the
  ``test_marker_absent_before_change`` leg resolves the pre-change parent via
  ``git log --reverse --format=%P -S <marker>`` without ``-n 1``, falling
  back to ``HEAD`` while uncommitted); the pinned ``cs:`` legs below fail
  first on the mistag (observed pre-fix: ``cs:catchstm-tag-57``,
  ``cs:catchstm-not-ret-small``, ``cs:catchstm-struct-tag``,
  ``cs:catchstm-layout-zero``, ``cs:catchstm-registry-roundtrip``) and pass
  after.
* positive (+): valid general and boundary inputs end to end — sibling STM
  tags (55/56/34/33/35), the generic 58/59 small/large boundary, STOP (36),
  an ordered three-STM stack with exact struct tags, canonical image reuse
  across calls, and registry round-trips — all green live via
  ``StackDecodeCatchStmTagCheck`` in default and fastRuntime modes with
  identical verdicts.
* negative (-): corrupt, out-of-range, and wrong-carrier inputs fail closed
  deterministically — unmapped THUNK/FUNCTION kinds, negative/mid-frame/
  end/past-end/huge offsets, null/non-segment/snapshot/frame carriers, and a
  null result fiber all raise ``CloneFailedException`` with unsullied banks —
  and the suite carries zero benchmark-name special-casing.

No ``.hs`` leg is fabricated: the tag oracle is the pinned native frame-type
order, corroborated live through real ``StackClone`` captures.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
CHECK = "StackDecodeCatchStmTagCheck.java"
MAIN = "ghcjvm.rts.StackDecodeCatchStmTagCheck"
FIX_FILE = "StackDecodeItbl.java"
MARKER = "TAG_CATCH_STM_FRAME"
# Lane-owned sources: the only production files this lane may change.
LANE_SOURCES = (
    "Stack.java",
    "StackBankPool.java",
    "StackCapture.java",
    "StackClone.java",
    "StackDecodeBitmapPool.java",
    "StackDecodeCursor.java",
    "StackDecodeFacade.java",
    "StackDecodeItbl.java",
    "StackDecodeLayout.java",
    "StackDecodeSmallBitmap.java",
    "StackDecodeWalk.java",
    "StackOverflowReportOps.java",
    "ContinuationCapture.java",
    "ContinuationOps.java",
)
# Behavioral owners this lane must never modify.
FORBIDDEN = (
    "Fiber.java",
    "UnderflowFrame.java",
    "Scheduler.java",
    "MaskFrame.java",
    "CatchFrame.java",
    "TVar.java",
    "StmTxn.java",
    "Linker.java",
    "Loader.java",
    "Pap.java",
    "Thunk.java",
    "MVar.java",
)
FORBIDDEN_SUFFIXES = ("Ops.java", "Frame.java")
FORBIDDEN_SUFFIX_ALLOW = ("StackOverflowReportOps.java", "ContinuationOps.java")

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)

BUILD_ROOT = Path(os.environ.get(
    "BUILD_ROOT", str(REPO_ROOT / ".build")))


def _read(name: str, base: Path = RTS_TEST) -> str:
    return (base / name).read_text(encoding="utf-8")


def _rts_dir() -> Path | None:
    for base in (BUILD_ROOT / "jvm", Path("/tmp/wo-sor-rts")):
        rts = base / "rts"
        if (rts / "ghcjvm" / "rts" / "Fiber.class").exists():
            return rts
    return None


def _javac() -> Path | None:
    if JAVA_HOME:
        cand = Path(str(JAVA_HOME)) / "bin" / "javac"
        if cand.exists():
            return cand
    found = shutil.which("javac")
    return Path(found) if found else None


def _java() -> Path | None:
    if JAVA_HOME:
        cand = Path(str(JAVA_HOME)) / "bin" / "java"
        if cand.exists():
            return cand
    found = shutil.which("java")
    return Path(found) if found else None


def _run_java(
    rts: Path, tst: Path, main: str, extra: list[str] | None = None,
) -> subprocess.CompletedProcess[str]:
    java = _java()
    cmd = [str(java)]
    if extra:
        cmd += extra
    cmd += ["-Xmx1g", "-XX:ActiveProcessorCount=4",
            "-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


def _marker_parent_commit() -> str | None:
    """Pre-change parent via ``git log --reverse --format=%P -S`` (no -n 1).

    Returns the parent commit of the earliest commit introducing the marker,
    or ``None`` when the marker is uncommitted (callers fall back to
    ``HEAD``).
    """
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", MARKER,
         "--", f"jvm/rts/src/ghcjvm/rts/{FIX_FILE}"],
        capture_output=True, text=True, cwd=REPO_ROOT, timeout=60,
    )
    for line in proc.stdout.splitlines():
        if line.strip():
            parents = line.split()
            return parents[0] if parents else None
    return None


def _show_at(rev: str, rel: str) -> str | None:
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, cwd=REPO_ROOT, timeout=60,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout


class AuditSourcesPresent(unittest.TestCase):
    """Static legs: the repair and the check exist with pinned shape."""

    def test_check_source_exists(self) -> None:
        self.assertTrue((RTS_TEST / CHECK).is_file())

    def test_fix_marker_defined_once(self) -> None:
        body = _read(FIX_FILE, base=RTS_SRC)
        self.assertEqual(body.count(MARKER), 2)  # constant + mapping arm

    def test_fix_marker_value(self) -> None:
        body = _read(FIX_FILE, base=RTS_SRC)
        self.assertIn("TAG_CATCH_STM_FRAME = 57", body)
        self.assertIn("if (info == CatchStmFrame.frame()) {", body)
        self.assertIn("return TAG_CATCH_STM_FRAME;", body)

    def test_fix_doc_names_catch_stm(self) -> None:
        body = _read(FIX_FILE, base=RTS_SRC)
        self.assertIn("CATCH_STM) map to their native frame types", body)

    def test_marker_absent_before_change(self) -> None:
        """Regression: the marker is new — absent on the pre-change tree."""
        parent = _marker_parent_commit()
        rel = f"jvm/rts/src/ghcjvm/rts/{FIX_FILE}"
        baseline = _show_at(parent, rel) if parent else _show_at("HEAD", rel)
        self.assertIsNotNone(baseline, "no pre-change baseline resolvable")
        assert baseline is not None
        self.assertNotIn(MARKER, baseline)
        self.assertNotIn("CatchStmFrame.frame())", baseline)

    def test_forbidden_files_untouched(self) -> None:
        for name in FORBIDDEN:
            with self.subTest(target=name):
                body = _read(name, base=RTS_SRC)
                self.assertNotIn("StackDecodeCatchStmTagCheck", body, name)
                self.assertNotIn("cs:catchstm", body, name)
                self.assertNotIn(MARKER, body, name)
        for name in sorted(p.name for p in RTS_SRC.glob("*.java")):
            if name in LANE_SOURCES or name in FORBIDDEN:
                continue
            if name.endswith(FORBIDDEN_SUFFIXES) and name not in FORBIDDEN_SUFFIX_ALLOW:
                with self.subTest(target=name):
                    body = _read(name, base=RTS_SRC)
                    self.assertNotIn("StackDecodeCatchStmTagCheck", body, name)
                    self.assertNotIn(MARKER, body, name)

    def test_lane_scope_clean(self) -> None:
        """Only lane files plus this triad may carry working-tree changes."""
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm", "tests"],
            capture_output=True, text=True, cwd=REPO_ROOT, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        allowed = {f"jvm/rts/src/ghcjvm/rts/{FIX_FILE}",
                   f"jvm/rts/test/ghcjvm/rts/{CHECK}",
                   "tests/foundation/test_rts_stack_decode_audit_triad.py"}
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            if not path or path.startswith(".build/"):
                continue
            with self.subTest(path=path):
                self.assertIn(path, allowed, f"out-of-lane change: {line}")

    def test_regression_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "cs:catchstm-tag-57",
            "cs:catchstm-not-ret-small",
            "cs:catchstm-struct-tag",
            "cs:catchstm-layout-zero",
            "cs:catchstm-registry-roundtrip",
            "cs:catchstm-info-identity",
            "cs:catchstm-extents",
        ):
            self.assertIn(token, check, token)

    def test_positive_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "cs:+atomically-55",
            "cs:+catch-retry-56",
            "cs:+catch-34",
            "cs:+update-33",
            "cs:+underflow-35",
            "cs:+generic58-small",
            "cs:+generic59-big",
            "cs:+stop-36",
            "cs:+stm-order-",
            "cs:+stm-canonical",
        ):
            self.assertIn(token, check, token)

    def test_negative_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "cs:-unmapped-",
            "cs:-offset-",
            "cs:-entry-offset-",
            "cs:-carrier-faults",
            "cs:-null-fiber-faults",
        ):
            self.assertIn(token, check, token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, symbol, or constant special-casing.
        for name, base in ((CHECK, RTS_TEST), (FIX_FILE, RTS_SRC)):
            body = _read(name, base=base)
            for token in ("nofib", "NoFib", "benchmark", "Benchmark", "criterion"):
                self.assertNotIn(token, body, f"{name}:{token}")

    def test_lane_lint_clean(self) -> None:
        """INV-QUAL-004: the lane files carry zero linter findings."""
        paths = [f"jvm/rts/src/ghcjvm/rts/{n}" for n in LANE_SOURCES]
        paths.append(f"jvm/rts/test/ghcjvm/rts/{CHECK}")
        proc = subprocess.run(
            ["python3", "scripts/lint_ghc_quality.py", "--check", *paths],
            capture_output=True, text=True, cwd=REPO_ROOT, timeout=180,
        )
        self.assertEqual(
            proc.returncode, 0,
            "lane lint failed:\n" + proc.stdout + "\n" + proc.stderr,
        )
        self.assertIn("0 findings", proc.stdout)


class DecodeLiveCheck(unittest.TestCase):
    """Live legs: strict-compile the check and run it in every mode."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _rts_dir()
        cls.javac = _javac()
        cls.java = _java()

    def _require_live(self) -> Path:
        if self.rts is None or self.javac is None or self.java is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts); static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _compile_and_run(self, extra: list[str] | None = None
                         ) -> subprocess.CompletedProcess[str]:
        rts = self._require_live()
        assert self.javac is not None
        with tempfile.TemporaryDirectory(prefix="csd-") as tmp:
            out = Path(tmp) / "classes"
            out.mkdir()
            comp = subprocess.run(
                [str(self.javac), "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", str(rts), "-d", str(out), str(RTS_TEST / CHECK)],
                capture_output=True, text=True, timeout=180,
            )
            self.assertEqual(
                comp.returncode, 0,
                "javac --release 25 -Xlint:all -Werror failed:\n"
                + comp.stdout + "\n" + comp.stderr,
            )
            return _run_java(rts, out, MAIN, extra=extra)

    def _assert_green(self, proc: subprocess.CompletedProcess[str]) -> int:
        self.assertEqual(
            proc.returncode, 0,
            f"{MAIN}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )
        self.assertNotIn("FAIL", proc.stdout + proc.stderr)
        passes = [ln for ln in proc.stdout.splitlines() if ln.startswith("PASS ")]
        self.assertGreaterEqual(len(passes), 40, f"too few PASS legs: {len(passes)}")
        for token in ("cs:catchstm-tag-57", "cs:+stop-36", "cs:-null-fiber-faults"):
            self.assertIn(token, proc.stdout, token)
        self.assertIn("StackDecodeCatchStmTagCheck:", proc.stdout)
        self.assertIn("checks passed", proc.stdout)
        return len(passes)

    def test_check_default(self) -> None:
        """Positive (+): full audit green in default mode."""
        self._assert_green(self._compile_and_run())

    def test_check_fast_runtime(self) -> None:
        """Positive (+): identical verdicts in fastRuntime mode."""
        fast = ["-Dghcjvm.fastRuntime=true", "-Dghcjvm.rts.fastRuntime=true"]
        oks_fast = self._assert_green(self._compile_and_run(extra=fast))
        oks_default = self._assert_green(self._compile_and_run())
        self.assertEqual(
            oks_fast, oks_default,
            f"mode verdict drift: default={oks_default} fast={oks_fast}",
        )

    def test_regression_mistag_closed(self) -> None:
        """Regression: no leg reports the pre-fix RET_SMALL mistag."""
        proc = self._compile_and_run()
        self._assert_green(proc)
        # The pre-fix tree failed exactly these five; all now pass.
        for token in (
            "PASS cs:catchstm-tag-57",
            "PASS cs:catchstm-not-ret-small",
            "PASS cs:catchstm-struct-tag",
            "PASS cs:catchstm-layout-zero",
            "PASS cs:catchstm-registry-roundtrip",
        ):
            self.assertIn(token, proc.stdout, token)

    def test_negative_legs_live(self) -> None:
        """Negative (-): every refusal leg passes live."""
        proc = self._compile_and_run()
        self._assert_green(proc)
        neg = [ln for ln in proc.stdout.splitlines() if ln.startswith("PASS cs:-")]
        self.assertGreaterEqual(len(neg), 15, f"too few negative legs: {len(neg)}")

    def test_neighboring_checks_stay_green(self) -> None:
        rts = self._require_live()
        tst = rts.parent / "rts-test"
        for main in (
            "ghcjvm.rts.StackDecodeItblCheck",
            "ghcjvm.rts.StackDecodeFacadeCheck",
            "ghcjvm.rts.StackDecodeBitmapPoolCheck",
            "ghcjvm.rts.StackDecodeWalkCheck",
            "ghcjvm.rts.StackCloneCheck",
            "ghcjvm.rts.ContinuationCheck",
            "ghcjvm.rts.StackOverflowReportCheck",
        ):
            with self.subTest(check=main):
                if not (tst / "ghcjvm" / "rts" / (main.rsplit(".", 1)[1] + ".class")).exists():
                    self.skipTest(f"{main} not built in this tree")
                proc = _run_java(rts, tst, main)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{main}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
                )


if __name__ == "__main__":
    unittest.main()
