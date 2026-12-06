# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane w157-wave27-pure-init.

A real RTS/conformance regression caught on ``darwin-5`` (``job-1465``):
``$MAKE compiler-wave27-check`` failed
``wave27-pure-init-coalesced-alloc-cases 3`` with::

    failed: [w27: Con.make registers post-construction,
             w27: Con.makeOwned registers post-construction,
             w27: Con.ofTrustedArrays registers post-construction]

Root cause: the ``perf(con-info-b3)`` lane-kind family dispatch (commit
``1f6c9aeab9``) outlined the post-construction static-pointer tail of
``Con.make`` / ``Con.makeOwned`` / ``Con.ofTrustedArrays`` into the
``noteConstructedIfMultiWord`` helper. Behavior was identical, but the
Wave27 pure-``<init>`` leg observes a *direct* ``noteConstructed`` edge
in each factory's bytecode, so all three legs went red while every
``<init>`` stayed pure.

Fix (owned: ``jvm/rts/src/ghcjvm/rts/Con.java`` only): the three
factories spell the ``wordCount() >= 2 -> noteConstructed`` tail inline
again (exact pre-B3 shape, constructors untouched and still 100% pure
for C2/Graal PEA); the helper is retained as the identical outlined
copy measured under the B3 hot-method inline budget, documented by
``Note [W27 Post-Construction Registration]``. The Wave27 check file is
deliberately *not* weakened: it still demands the direct edge.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the pre-fix ``Con.java`` bytes (B3 blob from git history
  via the lane rule, plus a synthesis replay) fail the direct-edge
  predicate at both source level and compiled-bytecode level
  (``javap``), proving this test catches the shipped defect.
* positive (+): the fixed source carries the direct edge in all three
  factories with exactly one ``Note`` definition; the compiled
  ``.build`` classes show the direct edge; the full
  ``Wave27PureInitAndCoalescedAllocCheck`` gate and the B3 inline-budget
  gate (``PerfConInfoB3Check``) both pass end to end.
* negative (-): no ``Con`` ``<init>`` references ``noteConstructed`` or
  any static/fence call (bytecode purity, mirroring the Java check);
  negative tags refuse deterministically at runtime; null lanes stay
  total. The Wave27 check file itself is pinned unmodified.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

CON = ROOT / "jvm/rts/src/ghcjvm/rts/Con.java"
WAVE27_CHECK = ROOT / (
    "jvm/compiler/test/ghcjvm/compiler/"
    "Wave27PureInitAndCoalescedAllocCheck.java"
)

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"
COMPILER = BUILD_ROOT / "jvm" / "compiler"
COMPILER_TEST = BUILD_ROOT / "jvm" / "compiler-test"

NOTE_TITLE = "W27 Post-Construction Registration"
FACTORIES = ("make", "makeOwned", "ofTrustedArrays")
# Shapes the Wave27 check itself enumerates for <init> purity.
CON_SHAPES = (
    "C0", "W1", "W2", "W3", "W4", "R1", "R2", "R3", "R4", "R5", "R6",
    "R7", "R8", "W1R1", "W1R2", "W1R3", "W1R4", "W2R1", "W2R2",
    "W2R3", "W3R1", "ConN",
)
# Only these two paths may appear in this lane's diff.
ALLOWED_LANE = (
    "jvm/rts/src/ghcjvm/rts/Con.java",
    "tests/foundation/test_rts_w157_wave27_con_triad.py",
)
# Marker introduced by this fix; the commit changing its count is ours.
FIX_MARKER = "Note [%s]" % NOTE_TITLE

DIRECT_EDGE = re.compile(r"\bnoteConstructed\s*\(")


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _jdk_bin(name: str) -> str | None:
    jh = os.environ.get("JAVA_HOME")
    if jh:
        cand = Path(jh) / "bin" / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _java_runs() -> bool:
    java = _jdk_bin("java")
    javac = _jdk_bin("javac")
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
        raise RuntimeError(
            "git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _extract_factory_body(source: str, kind: str, name: str) -> str:
    """Return the brace-matched body of ``static <kind> <name>(``."""
    sig = re.compile(
        r"static\s+%s\s+%s\s*\(" % (re.escape(kind), re.escape(name)))
    m = sig.search(source)
    assert m, "factory %s not found" % name
    open_brace = source.index("{", m.end())
    depth = 0
    for pos in range(open_brace, len(source)):
        ch = source[pos]
        if ch == "{":
            depth += 1
        elif ch == "}":
            depth -= 1
            if depth == 0:
                return source[open_brace:pos + 1]
    raise AssertionError("unbalanced braces in %s" % name)


def _factory_edges(source: str) -> dict[str, bool]:
    """Direct ``noteConstructed(`` edge per factory (source level)."""
    kinds = {"make": "Con", "makeOwned": "Con", "ofTrustedArrays": "ConN"}
    return {
        name: bool(DIRECT_EDGE.search(
            _extract_factory_body(source, kinds[name], name)))
        for name in FACTORIES
    }


def _pre_fix_source_from_history() -> str | None:
    """B3 (helper-routed) Con.java bytes from git history (lane rule)."""
    try:
        dirty = _git("status", "--short", "-uno", "--",
                     "jvm/rts/src/ghcjvm/rts/Con.java")
    except RuntimeError:
        return None
    if dirty:
        base = "HEAD"
    else:
        try:
            fix = _git("log", "-n", "1", "--format=%H",
                       "-S", FIX_MARKER, "--",
                       "jvm/rts/src/ghcjvm/rts/Con.java")
        except RuntimeError:
            return None
        if not fix:
            return None
        base = "%s~1" % fix
    try:
        return _git("show", "%s:jvm/rts/src/ghcjvm/rts/Con.java" % base)
    except RuntimeError:
        return None


INLINE_TAIL = """\
    if (c.wordCount() >= 2) {
      noteConstructed(c, c.word(0), c.word(1));
    }
"""


def _pre_fix_source_synthesized() -> str:
    """Replay the helper-routed pre-fix bytes from the fixed source.

    The identical tail also lives in the retained
    ``noteConstructedIfMultiWord`` helper, so the replay replaces it per
    factory body rather than globally.
    """
    kinds = {"make": "Con", "makeOwned": "Con", "ofTrustedArrays": "ConN"}
    pre = CON.read_text(encoding="utf-8")
    for name in FACTORIES:
        body = _extract_factory_body(pre, kinds[name], name)
        if INLINE_TAIL not in body:
            raise AssertionError(
                "inline tail changed in %s; update the synthesis replay"
                % name)
        pre = pre.replace(
            body, body.replace(
                INLINE_TAIL, "    noteConstructedIfMultiWord(c);\n"))
    edges = _factory_edges(pre)
    if any(edges.values()):
        raise AssertionError(
            "synthesized pre-fix still carries a direct edge: %r" % (edges,))
    return pre


def _javac_overlay(tmp: Path, con_source: str) -> Path:
    """Compile Con.java overlay against the RTS source tree."""
    overlay = tmp / "overlay-src" / "ghcjvm" / "rts"
    overlay.mkdir(parents=True)
    (overlay / "Con.java").write_text(con_source, encoding="utf-8")
    classes = tmp / "prefix-classes"
    classes.mkdir()
    javac = _jdk_bin("javac")
    assert javac, "no javac available"
    build = subprocess.run(
        [javac, "--release", "25", "-d", str(classes),
         "--source-path",
         "%s%s%s" % (overlay.parent.parent, os.pathsep,
                      ROOT / "jvm/rts/src"),
         str(overlay / "Con.java")],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "overlay javac failed:\n" + build.stderr[-4000:]
    return classes


def _javap(classes: Path, dotted: str) -> str:
    javap = _jdk_bin("javap")
    assert javap, "no javap available"
    proc = subprocess.run(
        [javap, "-c", "-p", "-classpath", str(classes), dotted],
        cwd=str(ROOT), capture_output=True, text=True, timeout=120)
    assert proc.returncode == 0, "javap failed for %s:\n%s" % (
        dotted, proc.stderr[-2000:])
    return proc.stdout


def _is_javap_header(line: str) -> bool:
    """True for a ``javap -c -p`` member header (never a code line).

    Headers start in column 2 (code/comment lines are indented deeper);
    method and constructor headers carry a parameter list, the class
    initializer is ``static {};``. Field declarations have no parens.
    """
    if not line.startswith("  ") or (len(line) > 2 and line[2] == " "):
        return False
    s = line.strip()
    return "(" in s or s in ("static {};", "static {}")


def _method_sections(disasm: str) -> dict[str, str]:
    """Split ``javap -c -p`` output into per-method sections."""
    sections: dict[str, list[str]] = {}
    current: list[str] | None = None
    for line in disasm.splitlines():
        if line.strip() == "":
            current = None
            continue
        if _is_javap_header(line):
            current = sections.setdefault(line.strip(), [])
            continue
        if current is not None:
            current.append(line)
    return {k: "\n".join(v) for k, v in sections.items()}


def _section_of(sections: dict[str, str], method: str) -> str:
    """Join every overload section whose header names ``method``."""
    hits = [body for head, body in sections.items()
            if re.search(r"\b%s\s*\(" % re.escape(method), head)]
    assert hits, "no %s section in disassembly" % method
    return "\n".join(hits)


def _bytecode_edges(classes: Path) -> dict[str, bool]:
    """Direct ``noteConstructed`` invoke per factory (bytecode level)."""
    sections = _method_sections(_javap(classes, "ghcjvm.rts.Con"))
    out = {}
    for name in FACTORIES:
        body = _section_of(sections, name)
        # Same-class invokes print as ``// Method noteConstructed:(...)``
        # without an owner prefix; the ``:`` pins the exact name (not the
        # helper), mirroring the Java check's method-name match.
        out[name] = bool(re.search(r"\bnoteConstructed:\(", body))
    return out


def _ctor_heads(sections: dict[str, str], dotted: str) -> dict[str, str]:
    """Constructor sections: ``javap`` prints them under the class name.

    The header's pre-paren token is the dotted class itself (e.g.
    ``protected ghcjvm.rts.Con(ghcjvm.rts.Info);``), never a method name.
    """
    ctors: dict[str, str] = {}
    for head, body in sections.items():
        pre = head.split("(")[0].strip()
        token = pre.split()[-1] if pre.split() else ""
        if token == dotted:
            ctors[head] = body
    return ctors


def _init_sections(classes: Path) -> dict[str, str]:
    """Every constructor section of Con and its Wave27 flat shapes."""
    dotted = ["ghcjvm.rts.Con"] + [
        "ghcjvm.rts.Con$%s" % shape for shape in CON_SHAPES]
    inits: dict[str, str] = {}
    for cls in dotted:
        sections = _method_sections(_javap(classes, cls))
        for head, body in _ctor_heads(sections, cls).items():
            inits["%s %s" % (cls, head)] = body
    assert inits, "no <init> sections found"
    return inits


def _run_gate(main: str, cp: str, extra_env: dict | None = None) -> "subprocess.CompletedProcess[str]":
    java = _jdk_bin("java")
    assert java, "no java available"
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx2g",
         "-cp", cp, main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600,
        env=env)


class LaneScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (CON, WAVE27_CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))
        for rel in ("jvm/rts/src", "jvm/compiler/test"):
            self.assertTrue((ROOT / rel).is_dir(), "missing tree: " + rel)

    def test_lane_touches_only_owned_paths(self) -> None:
        try:
            dirty_lane = _git("status", "--short", "-uno", "--", *ALLOWED_LANE)
            dirty = _git("status", "--short", "-uno") if dirty_lane.strip() else ""
        except RuntimeError:
            self.skipTest("git unavailable")
        names: set[str] = set()
        if dirty.strip():
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        else:
            try:
                fix = _git("log", "-n", "1", "--format=%H", "-S",
                           FIX_MARKER, "--",
                           "jvm/rts/src/ghcjvm/rts/Con.java")
            except RuntimeError:
                fix = ""
            if not fix:
                self.skipTest("no lane diff to scope")
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                name in ALLOWED_LANE,
                "out-of-lane touch: " + name)

    def test_wave27_check_unweakened(self) -> None:
        """The Wave27 check still demands the direct edge (never weakened)."""
        text = WAVE27_CHECK.read_text(encoding="utf-8")
        for name in FACTORIES:
            self.assertIn(
                'methodReferences(base, "%s", "noteConstructed")' % name,
                text, "direct-edge assertion lost for " + name)
        self.assertIn("never registers", text)
        try:
            touched = _git("diff", "--name-only", "--",
                           str(WAVE27_CHECK.relative_to(ROOT)))
        except RuntimeError:
            touched = ""
        self.assertNotIn(WAVE27_CHECK.name, touched,
                         "Wave27 check file must stay unmodified")


class RegressionPrefix(unittest.TestCase):
    def test_regression_source_edges_missing_history(self) -> None:
        pre = _pre_fix_source_from_history()
        if pre is None:
            self.skipTest("no git history available for pre-fix replay")
        edges = _factory_edges(pre)
        self.assertEqual(
            edges, {name: False for name in FACTORIES},
            "pre-fix bytes unexpectedly carry a direct edge: %r" % (edges,))

    def test_regression_source_edges_missing_synthesized(self) -> None:
        edges = _factory_edges(_pre_fix_source_synthesized())
        self.assertEqual(
            edges, {name: False for name in FACTORIES},
            "synthesized pre-fix unexpectedly carries a direct edge")

    @unittest.skipUnless(_java_runs(), "no working java+javac on PATH")
    def test_regression_bytecode_edges_missing(self) -> None:
        pre = _pre_fix_source_from_history()
        if pre is None:
            pre = _pre_fix_source_synthesized()
        with tempfile.TemporaryDirectory(
                prefix="w157-wave27-prefix-") as tmp:
            classes = _javac_overlay(Path(tmp), pre)
            edges = _bytecode_edges(classes)
        self.assertEqual(
            edges, {name: False for name in FACTORIES},
            "pre-fix bytecode unexpectedly carries a direct edge: %r"
            % (edges,))


class PositivePostFix(unittest.TestCase):
    def test_positive_source_edges_present(self) -> None:
        edges = _factory_edges(CON.read_text(encoding="utf-8"))
        self.assertEqual(
            edges, {name: True for name in FACTORIES},
            "fixed source lacks a direct edge: %r" % (edges,))

    def test_positive_note_anchor_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        own = [f for f in findings
               if f["name"] == NOTE_TITLE
               and Path(f["path"]).name == "Con.java"]
        self.assertEqual(own, [],
                         "Note findings for fixed title: %r" % (own,))
        text = CON.read_text(encoding="utf-8")
        self.assertEqual(text.count(FIX_MARKER), 5,
                         "expected 1 definition + 4 canonical references")

    @unittest.skipUnless(_java_runs(), "no working java+javac on PATH")
    def test_positive_bytecode_edges_present(self) -> None:
        if not (RTS / "ghcjvm" / "rts" / "Con.class").is_file():
            self.skipTest("no built RTS classes; run rts-build-fast first")
        edges = _bytecode_edges(RTS)
        self.assertEqual(
            edges, {name: True for name in FACTORIES},
            "built bytecode lacks a direct edge: %r" % (edges,))

    @unittest.skipUnless(_java_runs(), "no working java+javac on PATH")
    def test_positive_wave27_gate_green(self) -> None:
        for d in (RTS, COMPILER, COMPILER_TEST):
            if not d.is_dir():
                self.skipTest("missing build dir %s" % d)
        proc = _run_gate(
            "ghcjvm.compiler.Wave27PureInitAndCoalescedAllocCheck",
            os.pathsep.join(str(d) for d in (RTS, COMPILER, COMPILER_TEST)))
        self.assertEqual(proc.returncode, 0,
                         "Wave27 gate failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))
        self.assertIn("wave27-pure-init-coalesced-alloc-cases 0",
                      proc.stdout, "Wave27 tally missing:\n" + proc.stdout[-4000:])

    @unittest.skipUnless(_java_runs(), "no working java+javac on PATH")
    def test_positive_b3_budget_green(self) -> None:
        """The restored inline tails stay under the B3 inline budget."""
        for d in (RTS, RTS_TEST):
            if not d.is_dir():
                self.skipTest("missing build dir %s" % d)
        proc = _run_gate("ghcjvm.rts.PerfConInfoB3Check",
                         os.pathsep.join(str(d) for d in (RTS, RTS_TEST)))
        self.assertEqual(proc.returncode, 0,
                         "B3 budget gate failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))
        self.assertIn("perf-con-info-b3-cases ok", proc.stdout,
                      "B3 tally missing:\n" + proc.stdout[-4000:])


PROBE = """\
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Info;
public final class Wave27ConTriadProbe {
  public static void main(String[] args) {
    int bad = 0;
    try {
      Con.of0(-1);
      System.out.println("of0-neg: no-throw");
      bad++;
    } catch (IllegalArgumentException e) {
      System.out.println("of0-neg: refused");
    }
    try {
      Con.of(-5, new Object[0], new long[0]);
      System.out.println("of-neg: no-throw");
      bad++;
    } catch (IllegalArgumentException e) {
      System.out.println("of-neg: refused");
    }
    Info two = Info.constructor(null, 7,
        new byte[] {Abi.REP_WORD, Abi.REP_WORD});
    Con made = Con.make(two, new long[] {1L, 2L}, new Object[0]);
    System.out.println(
        "make-w2: " + made.getClass().getSimpleName()
        + " words=" + made.wordCount());
    Con trusted = Con.ofTrustedArrays(two, new long[] {3L, 4L}, null);
    System.out.println(
        "trusted-w2: " + trusted.getClass().getSimpleName()
        + " words=" + trusted.wordCount());
    Con empty = Con.make(two, null, null);
    System.out.println("make-null-lanes: " + (empty != null ? "ok" : "null"));
    if (bad != 0) {
      System.out.println("probe-bad=" + bad);
      System.exit(1);
    }
    System.out.println("probe-ok");
  }
}
"""


class NegativeRefusals(unittest.TestCase):
    @unittest.skipUnless(_java_runs(), "no working java+javac on PATH")
    def test_negative_inits_never_register(self) -> None:
        """Bytecode purity: no <init> may register (Wave27 never weakened)."""
        if not (RTS / "ghcjvm" / "rts" / "Con.class").is_file():
            self.skipTest("no built RTS classes; run rts-build-fast first")
        banned = ("noteConstructed", "MallocOps", "VarHandle",
                  "canonicalEnv", "invokestatic", "invokeinterface",
                  "invokedynamic", "putstatic")
        violations = []
        for head, body in _init_sections(RTS).items():
            for token in banned:
                if token in body:
                    violations.append("%s: %s" % (head, token))
            for line in body.splitlines():
                if "invokevirtual" in line and "clone" not in line:
                    violations.append("%s: %s" % (head, line.strip()))
        self.assertEqual(violations, [],
                         "impure <init> bodies: %r" % (violations,))

    @unittest.skipUnless(_java_runs(), "no working java+javac on PATH")
    def test_negative_runtime_refusals_and_totals(self) -> None:
        """Malformed tags refuse; valid boundary shapes stay total."""
        if not (RTS / "ghcjvm" / "rts" / "Con.class").is_file():
            self.skipTest("no built RTS classes; run rts-build-fast first")
        java = _jdk_bin("java")
        javac = _jdk_bin("javac")
        assert java and javac
        with tempfile.TemporaryDirectory(
                prefix="w157-wave27-probe-") as tmp:
            src = Path(tmp) / "Wave27ConTriadProbe.java"
            src.write_text(PROBE, encoding="utf-8")
            build = subprocess.run(
                [javac, "--release", "25", "-d", tmp, "-cp", str(RTS),
                 str(src)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=180)
            self.assertEqual(build.returncode, 0,
                             "probe javac failed:\n" + build.stderr[-4000:])
            proc = subprocess.run(
                [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
                 "-cp", "%s%s%s" % (tmp, os.pathsep, RTS),
                 "Wave27ConTriadProbe"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=180)
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))
        for leg in ("of0-neg: refused", "of-neg: refused",
                    "make-w2: W2 words=2", "trusted-w2: ConN words=2",
                    "make-null-lanes: ok", "probe-ok"):
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing probe leg %s:\n%s" % (
                              leg, proc.stdout[-4000:]))


if __name__ == "__main__":
    unittest.main()
