"""INV-QUAL-007 triad for the P0 quiet-carry upcall poll probe.

Goal/scope: ``perf-parity-100pct`` slice closing the ``ffi-downcall-upcall``
tail. JFR steady-state attribution of the exact callback round-trip shape
(safe static downcall of a ``(funptr, word32) -> word32`` trampoline through
a real FFM upcall stub into a saturated ``$direct`` ``Word32 -> IO Word32``
closure, JDK 25) shows the round trip dominated by pooled-fiber session
traffic: the checkin plus the per-callback checkout re-probe of the fiber's
async-poll state. On the quiet sequential path that re-probe always
re-derives the previous checkin-established state, so the checkout carries
it instead of re-proving it (fiber-private legs skipped, capability-inbox
leg always re-examined, every state-changing step preserved).

The remaining tail is structural and out of this lane: the per-callback
exit scrub lives in ``Fiber.resetForUpcallPoolReuse`` (owned by the Fiber
lane and explicitly off-limits here), the native transitions belong to the
JDK, and the compiled loop belongs to the compiler lane. This slice banks
the sound, general, in-lane fraction and hands off the rest with data.

Classes:
- ``TestQuietCarryLive`` reuses the one maintained Java check
  (``FfiDowncallP0QuietCarryCheck``) instead of duplicating its legs.
- ``TestQuietCarrySourcePins`` enforces the positive (mechanism present),
  negative (no leakage), and regression (pre-change tree lacks it) source
  shape.
- ``TestQuietCarryGitRegression`` resolves the pre-change revision with one
  pickaxe marker per file and asserts absence there / presence here. It
  skips cleanly when ``git`` or the ``.git`` dir is absent.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = "ghcjvm.rts.FfiDowncallP0QuietCarryCheck"
RTS_SRC = ROOT / "jvm" / "rts" / "src"
RTS_TEST = ROOT / "jvm" / "rts" / "test"
MALLOCOPS = RTS_SRC / "ghcjvm" / "rts" / "MallocOps.java"
CHECK_SRC = RTS_TEST / "ghcjvm" / "rts" / "FfiDowncallP0QuietCarryCheck.java"

MARKER = "upcallPollCarryHits"
NOTE = "Note [Quiet-carry upcall poll probe]"

MECHANISM_MARKERS = [
    "quietPollCarry",
    "quietFiber",
    "quietCapId",
    "clearUpcallQuietCarry",
    "upcallPollCarryHitsForTest",
    "throwToWaitIndex.isEmpty()",
    "slot.quietPollCarry = sub.pollFlags == 0",
]

# Any benchmark, symbol, library, or measured-constant token must never
# appear in the new P0 lines (INV-QUAL-006: zero benchmark overfitting).
FORBIDDEN_TOKENS = [
    "bench_transform",
    "bench_call_cb",
    "bench_noop",
    "bench-",
    "ffi-downcall-upcall",
    "createAdjustor",
    "mkCallback",
    "haskellFn",
    "w29",
    "W29",
]

PRODUCT_FLAG_RE = re.compile(r"getProperty\s*\(|getenv\s*\(|getBoolean\s*\(")


def _jdk() -> str | None:
    for candidate in ("javac", "java"):
        if shutil.which(candidate) is None:
            return None
    return shutil.which("javac")


def _git_available() -> bool:
    if shutil.which("git") is None:
        return False
    try:
        out = subprocess.run(
            ["git", "rev-parse", "--git-dir"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=30,
        )
    except (OSError, subprocess.SubprocessError):
        return False
    return out.returncode == 0


def _git(*args: str) -> str:
    out = subprocess.run(
        ["git", *args], cwd=ROOT, capture_output=True, text=True, timeout=120
    )
    if out.returncode != 0:
        raise AssertionError("git %s failed: %s" % (" ".join(args), out.stderr))
    return out.stdout


def _mechanism_keywords(line: str) -> bool:
    return (
        "quietPollCarry" in line
        or "quietFiber" in line
        or "quietCapId" in line
        or "PollCarry" in line
        or "p0-neg-" in line
        or "p0-pos-" in line
    )


def _new_lines(path: Path) -> list[str]:
    """Lines of *path* touching the P0 mechanism: the Note's own doc-comment
    block (bounded, so later ``See Note`` uses cannot leak unrelated lines
    in) plus the mechanism keyword lines."""
    lines = path.read_text(encoding="utf-8").splitlines()
    hits = [line for line in lines if _mechanism_keywords(line)]
    for i, line in enumerate(lines):
        if NOTE in line and "See Note" not in line:
            # The Note was merged into the pool slot's class doc; only the
            # Note text itself (anchor to block end) is new. Pre-existing
            # doc above the anchor is out of scope.
            end = i
            while end < len(lines) and "*/" not in lines[end]:
                end += 1
            hits.extend(lines[i : end + 1])
            break
    return hits


def _run_check(classes: Path, main: str) -> subprocess.CompletedProcess[str]:
    java = shutil.which("java")
    assert java is not None
    env = dict(os.environ)
    env["JAVA_TOOL_OPTIONS"] = "-Dfile.encoding=UTF-8"
    return subprocess.run(
        [
            java,
            "--enable-native-access=ALL-UNNAMED",
            "-Dghcjvm.fastRuntime=true",
            "-Dghcjvm.allowUserFfi=true",
            "-Xmx1g",
            "-Xverify:all",
            "-cp",
            str(classes),
            main,
        ],
        capture_output=True,
        text=True,
        timeout=900,
        env=env,
    )


class TestQuietCarryLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _jdk() is None:
            raise unittest.SkipTest("no JDK available")
        cls.tmp = ROOT / ".build" / "p0-quiet-carry-triadic"
        if cls.tmp.exists():
            shutil.rmtree(cls.tmp)
        (cls.tmp / "classes").mkdir(parents=True)
        javac = shutil.which("javac")
        assert javac is not None
        rc = subprocess.run(
            [
                javac,
                "--release",
                "25",
                "-Xlint:all",
                "-Werror",
                "-nowarn",
                "-d",
                str(cls.tmp / "classes"),
                "--source-path",
                os.pathsep.join([str(RTS_SRC), str(RTS_TEST)]),
                str(CHECK_SRC),
            ],
            capture_output=True,
            text=True,
            timeout=900,
        )
        if rc.returncode != 0:
            raise AssertionError("javac failed:\n%s\n%s" % (rc.stdout, rc.stderr))

    def test_live_check_green(self) -> None:
        """+ : the maintained Java check passes with zero failures."""
        proc = _run_check(self.tmp / "classes", CHECK)
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        fails = [l for l in proc.stdout.splitlines() if l.startswith("FAIL ")]
        self.assertEqual(fails, [])
        oks = [l for l in proc.stdout.splitlines() if l.startswith("ok ")]
        self.assertGreater(len(oks), 30, msg=proc.stdout[-2000:])

    def test_live_carry_engages(self) -> None:
        """+ : the carry engages on every quiet checkout after install."""
        proc = _run_check(self.tmp / "classes", CHECK)
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        m = re.search(r"ok p0-pos-quiet-carry-hits", proc.stdout)
        self.assertIsNotNone(m, msg=proc.stdout[-2000:])

    def test_live_negative_legs_green(self) -> None:
        """- : abort/retire/top-level-refusal legs all report ok."""
        proc = _run_check(self.tmp / "classes", CHECK)
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        for leg in (
            "p0-neg-abort-returns-null",
            "p0-neg-abort-propagated",
            "p0-neg-abort-next-correct",
            "p0-neg-abort-carry-resumes",
            "p0-neg-retire-warm-carry",
            "p0-neg-retire-next-correct",
            "p0-neg-retire-carry-frozen",
            "p0-neg-retire-carry-resumes",
            "p0-neg-topraise-refuses",
        ):
            self.assertIn("ok " + leg, proc.stdout, msg=proc.stdout[-2000:])


class TestQuietCarrySourcePins(unittest.TestCase):
    def test_note_anchor_once(self) -> None:
        """regression: the Note anchor is defined exactly once (See Note
        uses excluded)."""
        lines = MALLOCOPS.read_text(encoding="utf-8").splitlines()
        anchors = [
            line
            for line in lines
            if NOTE in line and "see note [quiet-carry" not in line.lower()
        ]
        self.assertEqual(len(anchors), 1, msg=str(anchors))

    def test_note_see_refs(self) -> None:
        """+ : every new mechanism site cross-references the Note."""
        src = MALLOCOPS.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            src.count("See Note [Quiet-carry upcall poll probe]"), 5
        )

    def test_mechanism_markers_present(self) -> None:
        """+ : all mechanism identifiers are present in MallocOps."""
        src = MALLOCOPS.read_text(encoding="utf-8")
        for marker in MECHANISM_MARKERS:
            self.assertIn(marker, src, msg="missing: " + marker)

    def test_no_benchmark_tokens(self) -> None:
        """- : no benchmark/symbol/constant leaks into the new lines."""
        for path in (MALLOCOPS, CHECK_SRC):
            for line in _new_lines(path):
                lowered = line.lower()
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(
                        token.lower(), lowered, msg="%s: %s" % (path.name, line)
                    )

    def test_no_new_product_flags(self) -> None:
        """- : the new lines read no product flags (INV-QUAL-006)."""
        for path in (MALLOCOPS, CHECK_SRC):
            for line in _new_lines(path):
                self.assertIsNone(
                    PRODUCT_FLAG_RE.search(line), msg="%s: %s" % (path.name, line)
                )


class TestQuietCarryGitRegression(unittest.TestCase):
    def _content_at(self, rev: str, rel: str) -> str | None:
        out = subprocess.run(
            ["git", "show", "%s:%s" % (rev, rel)],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
        return out.stdout if out.returncode == 0 else None

    def test_marker_absent_prechange(self) -> None:
        """regression: the marker is new with this slice — absent in the
        pre-change content, present in the working tree. Skips cleanly
        without git/.git. Pre-commit the pre-change content is HEAD;
        post-commit it is the introducing revision's first parent."""
        if not _git_available():
            self.skipTest("no git or .git available")
        for rel in (
            "jvm/rts/src/ghcjvm/rts/MallocOps.java",
            "jvm/rts/test/ghcjvm/rts/FfiDowncallP0QuietCarryCheck.java",
        ):
            post = Path(ROOT, rel).read_text(encoding="utf-8")
            self.assertIn(MARKER, post, msg=rel)
            status = _git("status", "--short", "--", rel)
            if status.strip():
                pre = self._content_at("HEAD", rel)
                if rel.endswith("FfiDowncallP0QuietCarryCheck.java"):
                    # New file: absent at HEAD is the pre-change state.
                    self.assertIsNone(pre, msg=rel)
                else:
                    self.assertIsNotNone(pre, msg=rel)
                    self.assertNotIn(MARKER, pre or "", msg=rel)
            else:
                out = _git("log", "--reverse", "--format=%P", "-S", MARKER, "--", rel)
                first_parents = [
                    line.strip().split()[0]
                    for line in out.splitlines()
                    if line.strip().split()
                ]
                self.assertEqual(len(first_parents), 1, msg=rel)
                pre = self._content_at(first_parents[0], rel)
                self.assertIsNotNone(pre, msg=rel)
                self.assertNotIn(MARKER, pre or "", msg=rel)

    def test_working_tree_scoped(self) -> None:
        """regression: only this slice's three files may differ from HEAD."""
        if not _git_available():
            self.skipTest("no git or .git available")
        out = _git("status", "--short")
        allowed = {
            "jvm/rts/src/ghcjvm/rts/MallocOps.java",
            "jvm/rts/test/ghcjvm/rts/FfiDowncallP0QuietCarryCheck.java",
            "tests/bench/test_perf_ffi_downcall_p0_triad.py",
        }
        dirty = [
            line[3:]
            for line in out.splitlines()
            if line.strip() and not line.startswith("??")
        ]
        self.assertEqual(set(dirty) <= allowed, True, msg=out)


if __name__ == "__main__":
    unittest.main()
