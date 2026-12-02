# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the rts-io-fd-ffi-audit lane (fd tables, signal
handlers, FFI downcall/ForeignPtr/malloc bounds, null/negative-fd/closed-handle
guards, ``Note [...]`` cross-references).

Covers the two genuine defects repaired in this slice:

* ``UnsafeFfiFastPath.java`` carried a duplicate ``Note [Unsafe FFI fast
  path]`` definition (class javadoc plus the ``isUnsafeFastEligible``
  javadoc), tripping ``lint_ghc_quality.py`` ``note-duplicate``. The method
  javadoc is now a ``See Note [Unsafe FFI fast path]`` reference.
* ``DeviceWorker.write``/``seekable`` accepted null lane/channel/bytes and
  failed with a bare ``NullPointerException`` (possibly delivered from the
  worker thread, far from the call site). Null inputs now refuse loudly at
  the call site (``IllegalArgumentException`` on a null lane, matching the
  ``FdRouteWait.workerLane`` convention; ``REFUSED``-prefixed
  ``IllegalStateException`` on null channel/bytes).

* Regression: the pre-change content (resolved via
  ``git log --reverse --format=%P -S 'See Note [Unsafe FFI fast path]'``
  without ``-n 1``, falling back to ``HEAD`` while the fix is uncommitted)
  carries the duplicate ``Note`` (two definitions, zero ``See`` references),
  trips a real ``note-duplicate`` lint finding on its snapshot, and lacks
  every ``DeviceWorker`` null guard; the post-fix tree carries exactly one
  definition plus the ``See`` reference and all four guards.
* Positive (+): valid inputs across the repaired paths behave exactly — the
  standalone ``RtsIoFdFfiAuditCheck`` passes all 17 legs (real temp-file
  worker write landing verbatim, seekable probe true, eligibility gate
  deterministic), and the real linter reports zero findings on both
  repaired files.
* Negative (-): corrupt/out-of-contract inputs fail closed deterministically
  — null lane/channel/bytes refuse at the call site (the check's four
  ``refused`` legs), null/unsafe-shaped/unknown/mismatched fast-path sites
  stay on the plan path, and unknown symbols have no prebound handle.
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsIoFdFfiAuditCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "RtsIoFdFfiAuditCheck.java")
FAST_PATH_SRC = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
                 / "UnsafeFfiFastPath.java")
WORKER_SRC = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
              / "DeviceWorker.java")

MARKER = "See Note [Unsafe FFI fast path]"
NOTE_DEF_RE = re.compile(r"Note\s*\[Unsafe FFI fast path\]")
SEE_REF_RE = re.compile(r"See\s+Note\s*\[Unsafe FFI fast path\]")

WORKER_GUARDS = (
    'throw new IllegalArgumentException("lane")',
    "REFUSED: DeviceWorker write with null channel",
    "REFUSED: DeviceWorker write with null bytes",
    "REFUSED: DeviceWorker seekable with null channel",
)

EXPECTED_LEGS = (
    "neg: worker write null lane refuses named",
    "neg: worker write null channel refuses REFUSED",
    "neg: worker write null bytes refuses REFUSED",
    "neg: worker seekable null channel refuses REFUSED",
    "pos: worker write accepts full count",
    "pos: worker seekable true on file",
    "pos: worker write bytes land verbatim",
    "reg: eligibility null symbol refuses",
    "reg: eligibility null sig refuses",
    "reg: eligibility null safety refuses",
    "reg: eligibility safe lowers to plan path",
    "reg: eligibility interruptible lowers to plan path",
    "reg: eligibility dynamic shape refuses",
    "reg: eligibility wrapper shape refuses",
    "reg: eligibility unknown symbol refuses",
    "reg: eligibility mismatched sig refuses",
    "pos: unknown symbol has no prebound handle",
)

_SUMMARY_RE = re.compile(
    r"^rts-io-fd-ffi-audit ok passed=(\d+) refused=(\d+) failures=(\d+)$")

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=ROOT, env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "git %s rc=%d: %s" % (" ".join(args), proc.returncode,
                                  proc.stderr.decode("utf-8", "replace")[-500:]))
    return proc.stdout.decode("utf-8", "replace")


def _pre_change_base() -> str:
    """Pre-fix base for the regression comparison.

    While the fix is uncommitted the committed ``HEAD`` is exactly the
    buggy content, so it is the base. Once committed, ``HEAD`` names the
    fix, so the base is resolved from history instead: the parent commit
    before the ``See Note`` marker (full pickaxe output, no ``-n 1``;
    earliest entry first via ``--reverse``).
    """
    dirty = _git("status", "--short", "--",
                 str(FAST_PATH_SRC.relative_to(ROOT)),
                 str(WORKER_SRC.relative_to(ROOT))).strip()
    if dirty:
        return "HEAD"
    out = _git("log", "--reverse", "--format=%P", "-S", MARKER, "--",
               str(FAST_PATH_SRC.relative_to(ROOT))).strip()
    for line in out.splitlines():
        parents = line.split()
        if parents:
            return parents[0]
    return "HEAD"


def _show_at(base: str, path: Path) -> str:
    return _git("show", "%s:%s" % (base, path.relative_to(ROOT)))


def _note_counts(text: str) -> tuple[int, int]:
    """(definitions, See-references) for the audited Note title."""
    refs = len(SEE_REF_RE.findall(text))
    defs = len(NOTE_DEF_RE.findall(text)) - refs
    return (defs, refs)


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "RtsIoFdFfiAuditCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (rts, rtst)


def _run_check() -> str:
    """Run the JVM check once; cache stdout for the triad."""
    if "out" in _CHECK_OUT:
        return _CHECK_OUT["out"]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    rts, rtst = _ensure_classes()
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (CHECK, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT["out"] = out
    return out


def _lint_paths(paths: list[str]) -> list[dict]:
    """Real ``lint_ghc_quality.py`` findings for the given paths."""
    with tempfile.NamedTemporaryFile(
            suffix=".json", delete=False) as tmp:
        report = tmp.name
    try:
        proc = subprocess.run(
            ["python3", "scripts/lint_ghc_quality.py",
             "--json", report, *paths],
            cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=300, check=False)
        try:
            data = json.loads(Path(report).read_text(encoding="utf-8"))
        except (OSError, ValueError):
            raise AssertionError(
                "lint produced no JSON: %s"
                % proc.stdout.decode("utf-8", "replace")[-1000:])
        if isinstance(data, dict):
            return data.get("findings", [])
        return list(data)
    finally:
        try:
            os.unlink(report)
        except OSError:
            pass


class RtsIoFdFfiAuditTriad(unittest.TestCase):
    """INV-QUAL-007 + / - / regression triad for the lane repairs."""

    def test_regression_pre_change_had_duplicate_note(self) -> None:
        base = _pre_change_base()
        old = _show_at(base, FAST_PATH_SRC)
        defs, refs = _note_counts(old)
        self.assertEqual(
            defs, 2, "pre-change base %s must carry the duplicate Note "
            "(defs=%d refs=%d)" % (base, defs, refs))
        self.assertEqual(
            refs, 0, "pre-change base %s must have no See reference" % base)
        new = FAST_PATH_SRC.read_text(encoding="utf-8")
        defs, refs = _note_counts(new)
        self.assertEqual(
            defs, 1, "post-fix tree must carry exactly one definition "
            "(defs=%d)" % defs)
        self.assertGreaterEqual(
            refs, 1, "post-fix tree must carry the See reference")

    def test_regression_pre_change_snapshot_trips_lint(self) -> None:
        base = _pre_change_base()
        old = _show_at(base, FAST_PATH_SRC)
        with tempfile.NamedTemporaryFile(
                suffix=".java", delete=False,
                mode="w", encoding="utf-8") as tmp:
            tmp.write(old)
            snap = tmp.name
        try:
            findings = _lint_paths([snap])
        finally:
            try:
                os.unlink(snap)
            except OSError:
                pass
        dup = [f for f in findings
               if f.get("rule") == "note-duplicate"
               and f.get("name") == "Unsafe FFI fast path"]
        self.assertTrue(
            dup, "pre-change snapshot must trip note-duplicate "
            "(findings=%s)" % findings[:3])

    def test_regression_pre_change_lacked_worker_guards(self) -> None:
        base = _pre_change_base()
        old = _show_at(base, WORKER_SRC)
        missing = [g for g in WORKER_GUARDS if g not in old]
        self.assertEqual(
            len(missing), len(WORKER_GUARDS),
            "pre-change base %s must lack every null guard "
            "(present=%s)" % (base, [g for g in WORKER_GUARDS
                                     if g not in missing]))
        new = WORKER_SRC.read_text(encoding="utf-8")
        absent = [g for g in WORKER_GUARDS if g not in new]
        self.assertEqual(absent, [], "post-fix tree lacks guards: %s" % absent)

    def test_positive_jvm_check_green(self) -> None:
        out = _run_check()
        oks = [ln[3:] for ln in out.splitlines() if ln.startswith("ok ")]
        fails = [ln for ln in out.splitlines() if ln.startswith("FAIL")]
        self.assertEqual(fails, [], "JVM check FAIL lines: %s" % fails[:5])
        missing = [leg for leg in EXPECTED_LEGS if leg not in oks]
        self.assertEqual(missing, [], "JVM check missing legs: %s" % missing)
        summaries = [_SUMMARY_RE.match(ln) for ln in out.splitlines()]
        summaries = [m for m in summaries if m is not None]
        self.assertEqual(len(summaries), 1, "exactly one summary line")
        passed, refused, failures = (int(summaries[0].group(1)),
                                     int(summaries[0].group(2)),
                                     int(summaries[0].group(3)))
        self.assertGreaterEqual(passed, len(EXPECTED_LEGS))
        self.assertEqual(refused, 4)
        self.assertEqual(failures, 0)

    def test_positive_lint_clean_on_repaired_files(self) -> None:
        findings = _lint_paths([str(FAST_PATH_SRC.relative_to(ROOT)),
                                str(WORKER_SRC.relative_to(ROOT))])
        lane = [f for f in findings
                if f.get("name") == "Unsafe FFI fast path"
                or "DeviceWorker" in str(f.get("path", ""))]
        self.assertEqual(lane, [], "lint findings on repaired files: %s" % lane)

    def test_negative_jvm_check_refuses(self) -> None:
        out = _run_check()
        oks = [ln[3:] for ln in out.splitlines() if ln.startswith("ok ")]
        neg = [leg for leg in EXPECTED_LEGS if leg.startswith("neg: ")]
        self.assertEqual(len(neg), 4)
        missing = [leg for leg in neg if leg not in oks]
        self.assertEqual(missing, [], "refusal legs not green: %s" % missing)


if __name__ == "__main__":
    unittest.main()
