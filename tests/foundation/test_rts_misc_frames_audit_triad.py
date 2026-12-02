# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-misc-frames-audit.

Audits the owned misc frame/shim surface (``jvm/rts/src/ghcjvm/rts``:
``AnnotateStackFrame``, ``ApplyFrame``, ``CaptureFrame``,
``PromptFrame``, ``ProfileFrame``, ``StackageFfiShims``) for fail-closed
null/bounds/frame-tag checks, continuation/prompt-tag mismatches, FFI
shim safety (INV-FFI-002), and canonical ``See`` cross-references
(``lint_ghc_quality.py --check jvm/rts``). Three genuine findings were
repaired, all in ``StackageFfiShims``; the five frame files were
audited clean and are pinned by anchor legs:

1. SQLite statement lifetime: ``Stmt`` operations after ``MemDb.close()``
   silently kept operating on the retired database (an INSERT even
   committed). Every statement entry point now fails closed with
   ``ShimException`` once its database is closed.
2. Compression-stream lifetime: ``DeflateStream``/``InflateStream`` use
   after ``close()`` escaped the raw JDK ``IllegalStateException``,
   violating the documented fail-closed-with-``ShimException`` contract.
   Both streams now refuse ``addInput``/``finish`` after close; ``close``
   itself stays idempotent.
3. Canonical anchor hygiene: seven single-line lowercase ``see [Title]``
   references (six in the shim source, one in its check) were parsed by
   the quality linter as second definitions; they now use the canonical
   capital form, matching the sibling pap-apply repair.

Frame audit outcome: ``ApplyFrame`` null callees already fail closed via
``Apply`` delegation; prompt-tag payloads are type-checked fail-closed
at every walk site and the producer validates non-null; no payload
reader dereferences annotate/profile labels; geometries, reserve
discipline, and pop symmetry check out. No hot-path defect found.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix failures are reproduced --
  use-after-close legs fail against the pre-change sources resolved per
  the lane rule (parent of the introducing commit via ``git log
  --reverse --format=%P -S <marker>``, falling back to ``HEAD`` while
  the fix is uncommitted; a synthesis fallback replays the same pre-fix
  bytes when history is unavailable), and the linter reports
  ``note-duplicate`` for the owned files on the restored pre-fix
  spelling.
* positive (+): valid lifecycles keep exact behavior (SQLite
  insert/select/reset/rebind, deflate/inflate roundtrips, stream
  double-close idempotence and double-finish refusal, frame anchors),
  and the existing shim/frame battery plus ``SelfCheck`` stay green.
* negative (-): use-after-close across every statement/stream entry
  point refuses deterministically with ``ShimException``, the lane
  touches only its owned paths, and no benchmark/symbol special-casing
  is introduced (INV-QUAL-006, INV-TEST-004).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

SHIMS = ROOT / "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java"
ANNOTATE = ROOT / "jvm/rts/src/ghcjvm/rts/AnnotateStackFrame.java"
APPLY_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/ApplyFrame.java"
CAPTURE = ROOT / "jvm/rts/src/ghcjvm/rts/CaptureFrame.java"
PROMPT = ROOT / "jvm/rts/src/ghcjvm/rts/PromptFrame.java"
PROFILE = ROOT / "jvm/rts/src/ghcjvm/rts/ProfileFrame.java"
OWNED = (ANNOTATE, APPLY_FRAME, CAPTURE, PROMPT, PROFILE, SHIMS)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsMiscFramesAuditTriadCheck.java"
EXISTING_CHECKS = (
    ROOT / "jvm/rts/test/ghcjvm/rts/StackageFfiShimsCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/AnnotateStackCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/PromptCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/PromptTagCheck.java",
)

# New-state markers introduced by the lifetime fixes. The sqlite
# refusal message intentionally reuses the pre-existing closed-database
# wording, so history resolution keys on the stream marker, which is
# unique to this fix commit (zero occurrences pre-fix).
SQLITE_GUARD_MARKER = "sqlite: database is closed"
STREAM_GUARD_MARKER = "stream is closed"
FIX_MARKER = STREAM_GUARD_MARKER

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "thunk-sieve",
    "higher-order-pap",
    "nqueens",
    "wheel-sieve",
    "real/eff",
)

# Paths this lane may touch: the six owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/AnnotateStackFrame.java",
    "jvm/rts/src/ghcjvm/rts/ApplyFrame.java",
    "jvm/rts/src/ghcjvm/rts/CaptureFrame.java",
    "jvm/rts/src/ghcjvm/rts/PromptFrame.java",
    "jvm/rts/src/ghcjvm/rts/ProfileFrame.java",
    "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java",
    "jvm/rts/test/",
    "tests/foundation/test_rts_misc_frames_audit_triad.py",
)

TRIAD_TALLY = "ok rts-misc-frames-audit-triad (54 checks)"
TRIAD_NEG_LEGS = (
    "ok misc-frames-neg-sqlite-step-after-close",
    "ok misc-frames-neg-sqlite-bind-after-close",
    "ok misc-frames-neg-sqlite-bindtext-after-close",
    "ok misc-frames-neg-sqlite-reset-after-close",
    "ok misc-frames-neg-sqlite-clear-after-close",
    "ok misc-frames-neg-sqlite-columncount-after-close",
    "ok misc-frames-neg-sqlite-select-after-close",
    "ok misc-frames-neg-sqlite-column-after-close",
    "ok misc-frames-neg-sqlite-reset-select-after-close",
    "ok misc-frames-neg-deflate-add-after-close",
    "ok misc-frames-neg-deflate-finish-after-close",
    "ok misc-frames-neg-inflate-add-after-close",
    "ok misc-frames-neg-inflate-finish-after-close",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for the owned shim source.

    Lane rule: the parent commit before the introducing commit
    (``git log --reverse --format=%P -S <marker>`` without ``-n 1``,
    so the oldest matching commit -- the one that first minted the
    marker -- comes first), falling back to ``HEAD`` while the fix is
    still uncommitted. Returns ``None`` when history is unavailable
    (shallow/filtered clones); callers then replay the pre-fix bytes
    by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--",
                     "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S",
                   FIX_MARKER, "--",
                   "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java")
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, checks, and harnesses are in place."""
        for path in (*OWNED, TRIAD_CHECK, *EXISTING_CHECKS):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            dirty = _git("status", "--short")
        except RuntimeError:
            dirty = ""
        if dirty:
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        else:
            try:
                out = _git("log", "--reverse", "--format=%H", "-S",
                           FIX_MARKER, "--",
                           "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java")
            except RuntimeError:
                out = ""
            fix = out.splitlines()[0].strip() if out.splitlines() else ""
            if fix:
                names.update(
                    line for line in
                    _git("show", "--name-only", "--format=", fix).splitlines()
                    if line.strip())
        # The triad module itself is always expected in the diff; anything
        # else must sit under an allowed prefix.
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name)

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workloads."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in OWNED:
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The lifetime guards and the canonical anchor form are present."""
        shims = SHIMS.read_text(encoding="utf-8")
        self.assertIn("if (db.closed) {", shims, "db-closed guard missing")
        self.assertIn(SQLITE_GUARD_MARKER, shims, "sqlite guard message missing")
        self.assertIn(STREAM_GUARD_MARKER, shims, "stream guard message missing")
        self.assertEqual(shims.count("private boolean closed;"), 4,
                         "expected MemDb/Stmt plus one closed flag per stream")
        self.assertEqual(
            shims.count("    private boolean finished;\n"
                        "    private boolean closed;"), 2,
            "expected one closed flag per stream")
        self.assertEqual(shims.count("stream is closed"), 4,
                         "expected addInput/finish refusals on both streams")
        single_lower = re.compile(r"see Note \[[^\[\]\n]*\]")
        self.assertEqual(single_lower.findall(shims), [],
                         "lowercase single-line anchor still present")
        check_src = EXISTING_CHECKS[0].read_text(encoding="utf-8")
        self.assertEqual(single_lower.findall(check_src), [],
                         "lowercase single-line anchor still present in check")

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings in the owned files."""
        # Full `jvm/rts` scope (the lane gate): cross-file definitions
        # elsewhere in the tree must resolve.
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names]
        self.assertEqual(own, [], "owned-file note findings: %r" % (own,))

    def test_prefix_anchors_are_lint_duplicates(self) -> None:
        """Failing-first: the pre-fix anchor spelling is a duplicate."""
        pre = SHIMS.read_text(encoding="utf-8")
        anchor_lines = [
            "}; See Note [Unsigned 64-bit CBOR integers]) from its raw",
            "pattern (See Note [Unsigned 64-bit CBOR integers]).",
            "width (See Note [CBOR binary floats]): NaN as",
            "// value (See Note [Unsigned 64-bit CBOR integers]).",
            "value (See Note [Unsigned 64-bit CBOR integers]); refused for",
            "// Code-point order (See Note [Code-point directory order]):",
        ]
        for line in anchor_lines:
            self.assertIn(line, pre, "canonical anchor moved: " + line)
            pre = pre.replace(line, line.replace("See Note [", "see Note ["), 1)
        self.assertNotIn("See Note [Unsigned 64-bit CBOR integers]", pre)
        with tempfile.TemporaryDirectory(
                prefix="misc-frames-audit-prefix-") as tmp:
            probe = Path(tmp) / "StackageFfiShims.java"
            probe.write_text(pre, encoding="utf-8")
            findings, _ = lint.lint_roots([str(probe)])
        dups = [f for f in findings if f["rule"] == "note-duplicate"]
        # The linter flags the six restored pre-fix lines (four
        # unsigned-64 references, one binary-floats, one directory
        # order), proving this leg would have caught the shipped defect.
        self.assertEqual(len(dups), 6,
                         "expected six duplicate findings, got %r" % (findings,))


def _build(classes: Path, sources: tuple = (TRIAD_CHECK, *EXISTING_CHECKS)) -> None:
    """Strict-javac the triad check plus the owned battery."""
    javac = shutil.which("javac")
    assert javac, "no javac on PATH"
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *[str(p) for p in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *extra_props, "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


GRANT = ("-Dghcjvm.fastRuntime=true", "-Dghcjvm.rts.fastRuntime=true")

TRIAD_MAIN = "ghcjvm.rts.RtsMiscFramesAuditTriadCheck"
EXISTING_MAINS = (
    "ghcjvm.rts.StackageFfiShimsCheck",
    "ghcjvm.rts.AnnotateStackCheck",
    "ghcjvm.rts.PromptCheck",
    "ghcjvm.rts.PromptTagCheck",
)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix StackageFfiShims.java bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "StackageFfiShims.java":
                _show(base, "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java"),
        }
    except RuntimeError:
        return None


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes when history is unavailable."""
    shims = SHIMS.read_text(encoding="utf-8")
    sqlite_guard = (
        "      // A statement dies with its database: stepping, binding, or reading\n"
        "      // columns after MemDb.close() fails closed instead of silently\n"
        "      // operating on a retired database.\n"
        "      if (db.closed) {\n"
        '        throw new ShimException("sqlite: database is closed");\n'
        "      }\n"
    )
    assert sqlite_guard in shims, "sqlite guard changed; update the synthesis replay"
    shims_pre = shims.replace(sqlite_guard, "")
    stream_closed_checks = [
        ('      if (closed) {\n'
         '        throw new ShimException("DeflateStream: stream is closed");\n'
         '      }\n', 2),
        ('      if (closed) {\n'
         '        throw new ShimException("InflateStream: stream is closed");\n'
         '      }\n', 2),
    ]
    for block, count in stream_closed_checks:
        assert shims_pre.count(block) == count, \
            "stream guard changed; update the synthesis replay: " + block[:60]
        shims_pre = shims_pre.replace(block, "")
    stream_flag = ("    private boolean finished;\n"
                   "    private boolean closed;\n")
    assert shims_pre.count(stream_flag) == 2, \
        "stream flags changed; update the synthesis replay"
    shims_pre = shims_pre.replace(
        stream_flag, "    private boolean finished;\n")
    for end_call in ("def.end();", "inf.end();"):
        mark = "      closed = true;\n      " + end_call
        assert shims_pre.count(mark) == 1, \
            "stream close mark changed; update the synthesis replay"
        shims_pre = shims_pre.replace(mark, "      " + end_call)
    return {"StackageFfiShims.java": shims_pre}


def _build_prefix(tmp: Path, sources: dict[str, str]) -> Path:
    """Compile the triad check against pre-fix overlay sources."""
    overlay = tmp / "overlay-src" / "ghcjvm" / "rts"
    overlay.mkdir(parents=True)
    for name, text in sources.items():
        (overlay / name).write_text(text, encoding="utf-8")
    classes = tmp / "prefix-classes"
    classes.mkdir()
    javac = shutil.which("javac")
    assert javac, "no javac on PATH"
    build = subprocess.run(
        [javac, "--release", "25", "-d", str(classes),
         "--source-path",
         "%s%s%s" % (overlay.parent.parent, ":",
                      ROOT / "jvm/rts/src"),
         str(TRIAD_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "prefix javac failed:\n" + build.stderr[-4000:]
    return classes


class JavaMiscFramesAuditTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="misc-frames-audit-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        _build(cls.classes)

    # -- regression: pre-fix sources fail the new legs --------------------

    def _assert_prefix_fails(self, sources: dict[str, str], label: str) -> None:
        tmp = Path(self._tmp.name) / label
        tmp.mkdir(exist_ok=True)
        prefix_classes = _build_prefix(tmp, sources)
        proc = _run(prefix_classes, TRIAD_MAIN)
        self.assertNotEqual(
            proc.returncode, 0,
            "pre-fix sources unexpectedly pass (%s):\n%s" % (
                label, proc.stdout[-4000:]))
        for leg in TRIAD_NEG_LEGS:
            neg = leg.replace("ok misc-frames-", "FAIL misc-frames-")
            self.assertIn(neg, proc.stdout,
                          "pre-fix run lacks failing leg %s (%s):\n%s" % (
                              neg, label, proc.stdout[-4000:]))

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources fail the use-after-close legs."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if FIX_MARKER in sources["StackageFfiShims.java"]:
            self.skipTest("base already carries the guard")
        self._assert_prefix_fails(sources, "history")

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes fail the use-after-close legs."""
        self._assert_prefix_fails(_prefix_sources_synthesized(), "synth")

    # -- positive (+): valid behavior passes end to end --------------------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in both runtime modes."""
        for props in ((), GRANT):
            proc = _run(self.classes, TRIAD_MAIN, props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                          "missing tally:\n" + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed:\n" + proc.stdout[-4000:])

    def test_positive_existing_checks(self) -> None:
        """The existing shim/frame battery stays green in both modes."""
        for main in EXISTING_MAINS:
            for props in ((), GRANT):
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (
                                     main, proc.stdout[-4000:]))

    # -- negative (-): malformed inputs refuse deterministically -----------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = _run(self.classes, TRIAD_MAIN)
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in (*TRIAD_NEG_LEGS,
                    "ok misc-frames-sqlite-prepare-after-close",
                    "ok misc-frames-deflate-double-finish",
                    "ok misc-frames-inflate-double-finish"):
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)


if __name__ == "__main__":
    unittest.main()
