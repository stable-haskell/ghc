# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-dispatcher-info-apply-opt.

The saturated direct-entry probes (``Apply.tryDirect*`` behind the shared
``directGuard``, and the ``ApplyBootstrap.fast*`` / ``tryDirect*`` PIC
pairs) read the captured lane image twice per probe: once inside the
guard for the arity check and once more in the probe body for the
lane-shape dispatch (JFR ``job-0805``: ``Dispatcher.runInner`` 7.91%,
``Info.invokeDirectR3`` 4.52%, ``ApplyFrame.run`` 2.26%). They now read
the sealed-``shapeTag`` tableswitch pair once: every probe precomputes
``(cw, cr)`` for the dispatch it already needs and the guard derives the
saturated image with integer adds. The async/checking gate likewise
evaluates ``directGateOpen`` once per probe instead of twice (the slow
path reuses the value). Link-time ``invokedynamic`` wiring (the nine
bootstrap shape checks plus the nine site-constructor fallbacks) reuses
hoisted ``MethodType`` constants instead of allocating one per linked
site. See ``Note [Saturated Direct-Entry Single-Pass Counts]`` in
``Apply.java`` for the contract: identical branch order, fuel, register,
explicit-stack, and BLOCK/leaveDirect discipline (INV-STACK-001..005,
INV-RTS-001..004 unchanged).

The ``Info.invokeDirect*`` bridges, the ``Dispatcher.runInner``
per-block safe-point reads, and the ``ApplyFrame`` saturated shortcut
were audited and deliberately kept (``Note [Direct-Entry Trampoline
Shape]``, ``Note [RunInner Safe-Point Cost Ladder]``, ``Note
[ApplyFrame Saturated Shortcut]``): monomorphic generated overrides
already inline through the virtual, and each retained volatile/flag read
maps to a semantic delivery or bounding requirement. No benchmark,
symbol, or constant special-casing anywhere (INV-QUAL-006); no
benchmark kernels touched (INV-TEST-004).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the pre-change ``Apply.java`` / ``ApplyBootstrap.java``
  sources (resolved per the lane rule -- parent of the introducing commit
  via ``git log --reverse --format=%P -S <marker>``, falling back to
  ``HEAD`` while the fix is uncommitted; a synthesis fallback replays the
  same pre-fix bytes when history is unavailable) carry the narrow guard
  and probe signatures, the inline link types, and the double lane-count
  reads, so the 25 ``dio-*`` legs fail first and pass after.
* positive (+): the new ``RtsDispatcherInfoApplyOptTriadCheck`` is green
  in both runtime modes (exact saturated register images through every
  probe including the R3 hotspot shape, PIC fast-path agreement, the
  dispatcher DONE leg, and the ApplyFrame shortcut legs), and the
  retained battery (``SelfCheck``, ``Wave42PapSaturationFastpathCheck``,
  ``Wave10PapApplyCheck``, ``RtsPapApplyAuditTriadCheck``) stays green.
* negative (-): malformed inputs refuse deterministically (bad link
  types, non-function direct entries, formal-0 function values,
  oversaturation, null fibers, closed gates), the lane touches only its
  owned paths, and no benchmark/symbol special-casing is introduced
  (INV-QUAL-006, INV-TEST-004).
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

APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"
APPLY_BOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java"
APPLY_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/ApplyFrame.java"
DISPATCHER = ROOT / "jvm/rts/src/ghcjvm/rts/Dispatcher.java"
INFO = ROOT / "jvm/rts/src/ghcjvm/rts/Info.java"
OWNED = (APPLY, APPLY_BOOTSTRAP, APPLY_FRAME, DISPATCHER, INFO)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsDispatcherInfoApplyOptTriadCheck.java"
SELF_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SelfCheck.java"
RETAINED_CHECKS = (
    ROOT / "jvm/rts/test/ghcjvm/rts/Wave42PapSaturationFastpathCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/Wave10PapApplyCheck.java",
    ROOT / "jvm/rts/test/ghcjvm/rts/RtsPapApplyAuditTriadCheck.java",
)

# New-state marker introduced by the single-pass guard; the commit that
# changes its occurrence count is the fix commit.
SINGEPASS_MARKER = "Note [Saturated Direct-Entry Single-Pass Counts]"

# The 25 regression legs: the guard shape plus its bytecode contract, the
# seven widened PIC probe signatures, and the sixteen hoisted link types.
REGRESSION_LEGS = (
    "ok dio-guard-arity-shape",
    "ok dio-guard-nocounts",
    "ok dio-pic-void",
    "ok dio-pic-ref",
    "ok dio-pic-word",
    "ok dio-pic-rr",
    "ok dio-pic-rw",
    "ok dio-pic-wr",
    "ok dio-pic-ww",
    "ok dio-linkconst-void",
    "ok dio-linkconst-ref",
    "ok dio-linkconst-word",
    "ok dio-linkconst-rr",
    "ok dio-linkconst-rw",
    "ok dio-linkconst-wr",
    "ok dio-linkconst-ww",
    "ok dio-linkconst-site-void",
    "ok dio-linkconst-site-ref",
    "ok dio-linkconst-site-word",
    "ok dio-linkconst-site-rr",
    "ok dio-linkconst-site-rw",
    "ok dio-linkconst-site-wr",
    "ok dio-linkconst-site-ww",
    "ok dio-linkconst-site-rv",
    "ok dio-linkconst-site-wv",
)

TRIAD_TALLY = "ok rts-dispatcher-info-apply-opt-triad (49 checks)"

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "thunk-sieve",
    "thunk_sieve",
    "nqueens",
    "tak",
    "primes",
    "collatz",
    "nofib",
)

# Paths this lane may touch: the five owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Dispatcher.java",
    "jvm/rts/src/ghcjvm/rts/Info.java",
    "jvm/rts/src/ghcjvm/rts/Apply.java",
    "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/ApplyFrame.java",
    "jvm/rts/test/",
    "tests/bench/test_rts_dispatcher_info_apply_opt_triad.py",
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
    """Resolve the pre-fix base for the owned sources per the lane rule.

    While the fix is uncommitted the working tree is dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``SINGEPASS_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--", "jvm/rts/src/ghcjvm/rts/Apply.java")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", SINGEPASS_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/Apply.java")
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
        for path in (*OWNED, TRIAD_CHECK, SELF_CHECK, *RETAINED_CHECKS):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", SINGEPASS_MARKER,
                       "--", "jvm/rts/src/ghcjvm/rts/Apply.java")
            fix = out.splitlines()[0].strip() if out.splitlines() else ""
        except RuntimeError:
            fix = ""
        if fix:
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        else:
            try:
                dirty = _git("status", "--short")
            except RuntimeError:
                dirty = ""
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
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
                # Word-boundary match: short workload ids such as `tak`
                # must not match unrelated identifiers (`stack`, `taken`).
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        apply = APPLY.read_text(encoding="utf-8")
        self.assertIn(SINGEPASS_MARKER, apply, "single-pass note missing")
        self.assertEqual(apply.count(SINGEPASS_MARKER), 9,
                         "expected 1 definition + 8 canonical references")
        self.assertNotIn("see Note [Saturated Direct-Entry Single-Pass Counts]",
                         apply, "lowercase `see Note` present")
        bootstrap = APPLY_BOOTSTRAP.read_text(encoding="utf-8")
        self.assertIn("See Note [Saturated Direct-Entry Single-Pass Counts]",
                      bootstrap, "bootstrap See Note missing")

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings in the owned files."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names]
        self.assertEqual(own, [], "owned-file note findings: %r" % (own,))


def _build(classes: Path, extra_sources: tuple = ()) -> None:
    """Strict-javac the whole RTS test tree against the RTS sources.

    The full tree (not just the triad check) is compiled so package-mate
    references (e.g. ``SelfCheck`` -> sibling checks) resolve exactly as
    the repo's own ``rts-test-build`` does; the tree is strict-clean.
    """
    javac = shutil.which("javac")
    assert javac, "no javac on PATH"
    sources = sorted(
        str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java")) + list(extra_sources)
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"),
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *sources],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           *extra_props, "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


GRANT = ("-Dghcjvm.fastRuntime=true", "-Dghcjvm.rts.fastRuntime=true")

TRIAD_CHECK_MAIN = "ghcjvm.rts.RtsDispatcherInfoApplyOptTriadCheck"
RETAINED_MAINS = (
    "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
    "ghcjvm.rts.Wave10PapApplyCheck",
    "ghcjvm.rts.RtsPapApplyAuditTriadCheck",
)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix Apply.java + ApplyBootstrap.java bytes from git history."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "Apply.java": _show(base, "jvm/rts/src/ghcjvm/rts/Apply.java"),
            "ApplyBootstrap.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java"),
        }
    except RuntimeError:
        return None


def _synth_apply(apply: str) -> str:
    """Replay the pre-fix Apply.java guard/probe bytes (synthesis fallback).

    Reverses the single-pass guard edit: the narrow four-argument guard
    with its own double lane-count reads, and every probe reading its own
    image before calling it. The result must compile (the prefix build
    asserts it) and must fail the guard/PIC regression legs.
    """
    orig = apply
    pairs = [
        ("  private static Info directGuard(Fiber f, Pap pap, int cw, int cr, int addW,"
         " int addR) {\n"
         "    boolean gateOpen = directGateOpen(f);\n"
         "    boolean fast = FAST_RUNTIME && gateOpen;",
         "  private static Info directGuard(Fiber f, Pap pap, int addW, int addR) {\n"
         "    boolean fast = drainGateOpen(f);"),
        ("      if (!fun.slowDirectEligible() || !gateOpen) {",
         "      if (!fun.slowDirectEligible() || !directGateOpen(f)) {"),
        ("    int nw = cw + addW;\n    int nr = cr + addR;",
         "    int nw = wordCountOf(pap) + addW;\n    int nr = refCountOf(pap) + addR;"),
        ("    int nw = wordCountOf(pap);\n"
         "    int nr = refCountOf(pap);\n"
         "    Info fun = directGuard(f, pap, nw, nr, 0, 0);",
         "    Info fun = directGuard(f, pap, 0, 0);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int nw = wordCountOf(pap);\n"
         "    int nr = refCountOf(pap);"),
        ("    int cw = wordCountOf(pap);\n"
         "    int cr = refCountOf(pap);\n"
         "    Info fun = directGuard(f, pap, cw, cr, 1, 0);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int nw = cw + 1;",
         "    Info fun = directGuard(f, pap, 1, 0);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int cr = refCountOf(pap);\n"
         "    int nw = wordCountOf(pap) + 1;"),
        ("    int cw = wordCountOf(pap);\n"
         "    int cr = refCountOf(pap);\n"
         "    Info fun = directGuard(f, pap, cw, cr, 0, 1);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int nr = cr + 1;",
         "    Info fun = directGuard(f, pap, 0, 1);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int cw = wordCountOf(pap);\n"
         "    int nr = refCountOf(pap) + 1;"),
        ("    int cw = wordCountOf(pap);\n"
         "    int cr = refCountOf(pap);\n"
         "    Info fun = directGuard(f, pap, cw, cr, 2, 0);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int nw = cw + 2;",
         "    Info fun = directGuard(f, pap, 2, 0);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int cr = refCountOf(pap);\n"
         "    int nw = wordCountOf(pap) + 2;"),
        ("    int cw = wordCountOf(pap);\n"
         "    int cr = refCountOf(pap);\n"
         "    Info fun = directGuard(f, pap, cw, cr, 1, 1);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int nw = cw + 1;\n"
         "    int nr = cr + 1;",
         "    Info fun = directGuard(f, pap, 1, 1);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int nw = wordCountOf(pap) + 1;\n"
         "    int nr = refCountOf(pap) + 1;"),
        ("    int cw = wordCountOf(pap);\n"
         "    int cr = refCountOf(pap);\n"
         "    Info fun = directGuard(f, pap, cw, cr, 0, 2);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int nr = cr + 2;",
         "    Info fun = directGuard(f, pap, 0, 2);\n"
         "    if (fun == null) {\n"
         "      return Integer.MIN_VALUE;\n"
         "    }\n"
         "    int cw = wordCountOf(pap);\n"
         "    int nr = refCountOf(pap) + 2;"),
    ]
    pre = apply
    for fixed, old in pairs:
        assert fixed in pre, "enter shape changed; update the synthesis replay"
        pre = pre.replace(fixed, old)
    # The void probe hoists its count reads above the guard in the new
    # state; restore the historical guard-first order and drop the
    # already-consumed duplicate null-guard the pair above introduced.
    pre = pre.replace(
        "    Info fun = directGuard(f, pap, 0, 0);\n"
        "    if (fun == null) {\n"
        "      return Integer.MIN_VALUE;\n"
        "    }\n"
        "    int nw = wordCountOf(pap);\n"
        "    int nr = refCountOf(pap);\n"
        "    if (fun == null) {\n"
        "      return Integer.MIN_VALUE;\n"
        "    }",
        "    Info fun = directGuard(f, pap, 0, 0);\n"
        "    if (fun == null) {\n"
        "      return Integer.MIN_VALUE;\n"
        "    }\n"
        "    int nw = wordCountOf(pap);\n"
        "    int nr = refCountOf(pap);")
    # The synthesis keeps documentation comments; they do not affect the
    # bytecode the regression legs inspect.
    assert "private static Info directGuard(Fiber f, Pap pap, int addW, int addR)" in pre
    assert "directGuard(f, pap, cw, cr" not in pre, \
        "synthesis left new-state guard calls"
    assert pre != orig
    return pre


def _synth_bootstrap(bootstrap: str) -> str:
    """Replay the pre-fix ApplyBootstrap.java behavior (synthesis fallback).

    Narrows the seven PIC ``tryDirect*`` signatures (dropping the
    precomputed counts), restores each probe's own lane-count reads and
    each fast* caller's narrow call, and restores the inline link-time
    method types (the orphaned hoisted declarations are renamed away so
    the linkconst legs fail as on the true pre-fix bytes). Must compile;
    must fail the PIC/linkconst regression legs.
    """
    orig = bootstrap
    pairs = [
        ("  private static int tryDirectVoid(Fiber f, Pap p, Info fun, int tw, int tr) {\n"
         "    if (!isDirectShape(tw, tr)",
         "  private static int tryDirectVoid(Fiber f, Pap p, Info fun) {\n"
         "    int tw = Apply.wordCountOf(p);\n"
         "    int tr = Apply.refCountOf(p);\n"
         "    if (!isDirectShape(tw, tr)"),
        ("      int direct = tryDirectVoid(f, p, fun, cw, cr);",
         "      int direct = tryDirectVoid(f, p, fun);"),
        ("  private static int tryDirectRef(Fiber f, Pap p, Info fun, int cw, int cr,"
         " Object arg) {\n"
         "    int tw = cw;\n"
         "    int tr = cr + 1;",
         "  private static int tryDirectRef(Fiber f, Pap p, Info fun, Object arg) {\n"
         "    int tw = Apply.wordCountOf(p);\n"
         "    int tr = Apply.refCountOf(p) + 1;"),
        ("    int direct = tryDirectRef(f, p, fun, cw, cr, arg);",
         "    int direct = tryDirectRef(f, p, fun, arg);"),
        ("  private static int tryDirectWord(Fiber f, Pap p, Info fun, int cw, int cr,"
         " long arg) {\n"
         "    int tw = cw + 1;\n"
         "    int tr = cr;",
         "  private static int tryDirectWord(Fiber f, Pap p, Info fun, long arg) {\n"
         "    int tw = Apply.wordCountOf(p) + 1;\n"
         "    int tr = Apply.refCountOf(p);"),
        ("    int direct = tryDirectWord(f, p, fun, cw, cr, arg);",
         "    int direct = tryDirectWord(f, p, fun, arg);"),
        ("  private static int tryDirectRR(Fiber f, Pap p, Info fun, int cw, int cr,"
         " Object a0, Object a1) {\n"
         "    int tw = cw;\n"
         "    int tr = cr + 2;",
         "  private static int tryDirectRR(Fiber f, Pap p, Info fun, Object a0, Object a1) {\n"
         "    int tw = Apply.wordCountOf(p);\n"
         "    int tr = Apply.refCountOf(p) + 2;"),
        ("    int direct = tryDirectRR(f, p, fun, cw, cr, a0, a1);",
         "    int direct = tryDirectRR(f, p, fun, a0, a1);"),
        ("  private static int tryDirectRW(Fiber f, Pap p, Info fun, int cw, int cr,"
         " Object a0, long a1) {\n"
         "    int tw = cw + 1;\n"
         "    int tr = cr + 1;",
         "  private static int tryDirectRW(Fiber f, Pap p, Info fun, Object a0, long a1) {\n"
         "    int tw = Apply.wordCountOf(p) + 1;\n"
         "    int tr = Apply.refCountOf(p) + 1;"),
        ("    int direct = tryDirectRW(f, p, fun, cw, cr, a0, a1);",
         "    int direct = tryDirectRW(f, p, fun, a0, a1);"),
        ("  private static int tryDirectWR(Fiber f, Pap p, Info fun, int cw, int cr,"
         " long a0, Object a1) {\n"
         "    int tw = cw + 1;\n"
         "    int tr = cr + 1;",
         "  private static int tryDirectWR(Fiber f, Pap p, Info fun, long a0, Object a1) {\n"
         "    int tw = Apply.wordCountOf(p) + 1;\n"
         "    int tr = Apply.refCountOf(p) + 1;"),
        ("    int direct = tryDirectWR(f, p, fun, cw, cr, a0, a1);",
         "    int direct = tryDirectWR(f, p, fun, a0, a1);"),
        ("  private static int tryDirectWW(Fiber f, Pap p, Info fun, int cw, int cr,"
         " long a0, long a1) {\n"
         "    int tw = cw + 2;\n"
         "    int tr = cr;",
         "  private static int tryDirectWW(Fiber f, Pap p, Info fun, long a0, long a1) {\n"
         "    int tw = Apply.wordCountOf(p) + 2;\n"
         "    int tr = Apply.refCountOf(p);"),
        ("    int direct = tryDirectWW(f, p, fun, cw, cr, a0, a1);",
         "    int direct = tryDirectWW(f, p, fun, a0, a1);"),
        ("    expect(type, MT_LINK_VOID);",
         "    expect(type, MethodType.methodType(int.class, Fiber.class, Object.class));"),
        ("    expect(type, MT_LINK_REF);",
         "    expect(type, MethodType.methodType(int.class, Fiber.class, Object.class,"
         " Object.class));"),
        ("    expect(type, MT_LINK_WORD);",
         "    expect(type, MethodType.methodType(int.class, Fiber.class, Object.class,"
         " long.class));"),
        ("    expect(type, MT_LINK_RR);",
         "    expect(type,\n"
         "        MethodType.methodType(\n"
         "            int.class, Fiber.class, Object.class, Object.class, Object.class));"),
        ("    expect(type, MT_LINK_RW);",
         "    expect(type,\n"
         "        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class,"
         " long.class));"),
        ("    expect(type, MT_LINK_WR);",
         "    expect(type,\n"
         "        MethodType.methodType(int.class, Fiber.class, Object.class, long.class,"
         " Object.class));"),
        ("    expect(type, MT_LINK_WW);",
         "    expect(type,\n"
         "        MethodType.methodType(int.class, Fiber.class, Object.class, long.class,"
         " long.class));"),
        ("            \"fallbackVoid\",\n            MT_SITE_VOID);",
         "            \"fallbackVoid\",\n"
         "            MethodType.methodType(int.class, VoidPic.class, Fiber.class,"
         " Object.class));"),
        ("            \"fallbackRef\",\n            MT_SITE_REF);",
         "            \"fallbackRef\",\n"
         "            MethodType.methodType(\n"
         "                int.class, RefPic.class, Fiber.class, Object.class, Object.class));"),
        ("            \"fallbackWord\",\n            MT_SITE_WORD);",
         "            \"fallbackWord\",\n"
         "            MethodType.methodType(\n"
         "                int.class, WordPic.class, Fiber.class, Object.class, long.class));"),
        ("            \"fallbackRR\",\n            MT_SITE_RR);",
         "            \"fallbackRR\",\n"
         "            MethodType.methodType(\n"
         "                int.class,\n"
         "                RRPic.class,\n"
         "                Fiber.class,\n"
         "                Object.class,\n"
         "                Object.class,\n"
         "                Object.class));"),
        ("            \"fallbackRW\",\n            MT_SITE_RW);",
         "            \"fallbackRW\",\n"
         "            MethodType.methodType(\n"
         "                int.class,\n"
         "                RWPic.class,\n"
         "                Fiber.class,\n"
         "                Object.class,\n"
         "                Object.class,\n"
         "                long.class));"),
        ("            \"fallbackWR\",\n            MT_SITE_WR);",
         "            \"fallbackWR\",\n"
         "            MethodType.methodType(\n"
         "                int.class,\n"
         "                WRPic.class,\n"
         "                Fiber.class,\n"
         "                Object.class,\n"
         "                long.class,\n"
         "                Object.class));"),
        ("            \"fallbackWW\",\n            MT_SITE_WW);",
         "            \"fallbackWW\",\n"
         "            MethodType.methodType(\n"
         "                int.class,\n"
         "                WWPic.class,\n"
         "                Fiber.class,\n"
         "                Object.class,\n"
         "                long.class,\n"
         "                long.class));"),
        ("            \"fallbackRV\",\n            MT_SITE_RV);",
         "            \"fallbackRV\",\n"
         "            MethodType.methodType(\n"
         "                int.class, RVPic.class, Fiber.class, Object.class, Object.class));"),
        ("            \"fallbackWV\",\n            MT_SITE_WV);",
         "            \"fallbackWV\",\n"
         "            MethodType.methodType(\n"
         "                int.class, WVPic.class, Fiber.class, Object.class, long.class));"),
    ]
    pre = bootstrap
    for fixed, old in pairs:
        assert fixed in pre, "probe shape changed; update the synthesis replay"
        pre = pre.replace(fixed, old)
    # The hoisted declarations are now orphaned (compiles: javac does not
    # flag unused private fields); rename them away so the linkconst legs
    # fail exactly as on the true pre-fix bytes.
    pre = pre.replace("MT_LINK_", "MT_PRE_LINK_")
    pre = pre.replace("MT_SITE_", "MT_PRE_SITE_")
    assert "tryDirectVoid(f, p, fun, cw, cr)" not in pre, \
        "synthesis left new-state PIC calls"
    assert "MT_LINK_" not in pre and "MT_SITE_" not in pre, \
        "synthesis left hoisted link types"
    assert pre != orig
    return pre


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes when history is unavailable."""
    return {
        "Apply.java": _synth_apply(APPLY.read_text(encoding="utf-8")),
        "ApplyBootstrap.java": _synth_bootstrap(
            APPLY_BOOTSTRAP.read_text(encoding="utf-8")),
    }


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
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "prefix javac failed:\n" + build.stderr[-4000:]
    return classes


class JavaDispatcherInfoApplyOptTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="dio-apply-opt-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        _build(cls.classes)

    # -- regression: pre-fix sources fail the single-pass legs ----------

    def _assert_prefix_fails(self, sources: dict[str, str], label: str) -> None:
        tmp = Path(self._tmp.name) / label
        tmp.mkdir(exist_ok=True)
        prefix_classes = _build_prefix(tmp, sources)
        proc = _run(prefix_classes, TRIAD_CHECK_MAIN)
        self.assertNotEqual(
            proc.returncode, 0,
            "pre-fix sources unexpectedly pass (%s):\n%s" % (
                label, proc.stdout[-4000:]))
        for leg in REGRESSION_LEGS:
            neg = leg.replace("ok dio-", "FAIL dio-")
            self.assertIn(neg, proc.stdout,
                          "pre-fix run lacks failing leg %s (%s):\n%s" % (
                              neg, label, proc.stdout[-4000:]))

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources fail the single-pass legs."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if SINGEPASS_MARKER in sources["Apply.java"]:
            self.skipTest("base already carries the single-pass guard")
        self._assert_prefix_fails(sources, "history")

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes fail the single-pass legs."""
        self._assert_prefix_fails(_prefix_sources_synthesized(), "synth")

    # -- positive (+): valid behavior passes end to end -------------------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in both runtime modes."""
        for props in ((), GRANT):
            proc = _run(self.classes, TRIAD_CHECK_MAIN, props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertIn(TRIAD_TALLY, proc.stdout.splitlines(),
                          "missing tally:\n" + proc.stdout[-4000:])
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed:\n" + proc.stdout[-4000:])

    def test_positive_retained_checks(self) -> None:
        """The retained dispatcher/apply battery stays green in both modes."""
        for main in RETAINED_MAINS:
            for props in ((), GRANT):
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (
                                     main, proc.stdout[-4000:]))

    def test_positive_self_check(self) -> None:
        """SelfCheck stays green."""
        proc = _run(self.classes, "ghcjvm.rts.SelfCheck")
        self.assertEqual(proc.returncode, 0,
                         "SelfCheck failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ---------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = _run(self.classes, TRIAD_CHECK_MAIN)
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in ("ok dio-neg-bootstrap-void-type",
                    "ok dio-neg-bootstrap-ref-type",
                    "ok dio-neg-directentry-nonfunction",
                    "ok dio-neg-offunction-formal0",
                    "ok dio-neg-oversat-extend",
                    "ok dio-neg-null-fiber",
                    "ok dio-neg-gate-checking",
                    "ok dio-neg-gate-delivering",
                    "ok dio-neg-gate-alloclimit"):
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)


if __name__ == "__main__":
    unittest.main()
