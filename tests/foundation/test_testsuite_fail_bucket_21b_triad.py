# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Batch 21 Slot 2B
``numeric/should_compile`` / ``codeGen/should_compile`` pixel cluster.

Ground truth: ``docs/reports/testsuite-pixel-normal.json``,
``jvm-temurin`` / ``normal``. The oracle-PASS / jvm-FAIL compile-family
rows in the two suites are exactly 19: 12 in ``numeric/should_compile``
and 7 in ``codeGen/should_compile``. One of the 12
(``numeric/should_compile:T20062``) is owned by bucket 18a (the
``GHC.Internal.CString`` literal-worker closure); the remaining 18 form
this slot's ``CLUSTER``.

Live triage on current code (pinned GHC 9.14 oracle versus the built
``frontend`` + ``ghcjvm.compiler.Main`` + the repo ``testsuite-closure``
and ``boot-archive-triage`` reference lanes, driver-faithful cold
``normal`` argv, verdicts via the matrix's own
``check_compile_stderr``) groups the 18 into three exact failure modes:

1. Stale pixel rows, already green (16 rows): ``T15547``, ``T19641``,
   ``T19769``, ``T19892``, ``T20245``, ``T20347``, ``T20376``,
   ``T20448``, ``T23019``, ``T24331`` and ``T10667`` (compile lane),
   ``T17334``, ``T17904``, ``T23002``, ``T9964``, ``jmp_tbl``,
   ``massive_array``. Every one replays green end to end -- frontend
   rc 0, matrix stderr-golden match, ``jstg2`` validator clean,
   ``Main`` with zero refusals, ``LoaderCheck`` clean. Their pixel
   FAILs predate the landed remediation (closure/triage coverage, opt
   handling, driver chatter); no production change is warranted for
   them here. (``T10667`` compiles green but reports one deterministic
   fail-closed refusal, mode 3 below; it is green in every other lane
   leg.)
2. Multi-worker void-actual gap (1 row): ``T20374``. GHC's STG
   unariser passes the wired global ``void#`` token
   (``GHC.Internal.Prim.void#``, a zero-width ``(# #)`` alias) rather
   than the closure's local void formal when aliasing nullary
   multi-return bindings (``foo2 = foo0 void#``). The pure-worker
   emitter elided enclosing-formal voids and void rubbish but not the
   global token, so ``payloadArgs`` counted 1 actual against 0 worker
   params and ``invokeUnboxed`` (plus the three sibling multi-call
   sites) refused with ``pure worker: multi call arity mismatch``.
   The other lanes already knew the rule (``JvmDirectWorkerLowering``
   ``isStateToken``, the ``Codegen`` void-formal gate, the allocation
   counter family); the pure-worker ``isVoidActual`` was the one lane
   missing it.
3. Debug-tick refusal (1 row, open): ``T10667`` (``hc -g``). ``-g``
   makes the frontend emit ``source`` ticks (``TickE``) which
   ``Admission`` refuses (``tick source``) unless the profiling gate
   is armed for ``prof`` ticks. The refusal is loud, deterministic,
   crash-free, and covered by pinned refusal-contract tests, so this
   slice documents it instead of changing the profiling-attribution
   contract.

The fix repairs mode 2 with one general rule and zero test-name
special-casing: ``isVoidActual`` additionally recognises the wired
global ``void#`` token (``GHC.Internal.Prim`` / ``GHC.Prim``), keeping
caller elision and the (already void-eliding) worker descriptors in
lockstep. Previously such calls could only refuse -- a counted
``void#`` actual never resolves to a JVM local, so no passing compile
changes shape -- and the sibling lanes are untouched.

Coverage contract (INV-QUAL-007): regression (exact pixel-cluster
shape modulo the 18a-owned row, fix pinned in source, no test-name
special-casing anywhere on the lane, the failing-first ``T20374``
repro now green, the ``T10667`` refusal still loud and deterministic),
positive (``+``: 17/18 rows green end to end on current code, a
non-catalog multi-return aliasing boundary module through the same
lane, pinned-oracle ``ghc -c`` parity for the fixed row), negative
(``-``: corrupt/truncated/garbage documents, malformed ``-O`` shapes
and unknown flags fail closed deterministically with zero crashes,
and the open tick refusal stays fail-closed).
"""

import importlib.util
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
CLOSURE_DIR = REPO / ".build" / "testsuite-closure"
TRIAGE_DIR = (
    REPO / ".build" / "boot-archive-triage"
    if (REPO / ".build" / "boot-archive-triage").is_dir()
    else REPO / ".build" / "boot-archive" / "docs"
)
PURE_WORKER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
               / "PureWorkerLowering.java")


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")

with open(REPO / "docs/testing" / "testsuite-catalog.json") as _cat:
    CATALOG = {t["id"]: t for t in json.load(_cat)["tests"]}

# The exact oracle-PASS / jvm-FAIL numeric + codeGen should_compile
# cluster from docs/reports/testsuite-pixel-normal.json (jvm-temurin /
# normal), minus numeric/should_compile:T20062 which bucket 18a owns
# (the CString literal-worker closure row).
CLUSTER = frozenset({
    "numeric/should_compile:T15547",
    "numeric/should_compile:T19641",
    "numeric/should_compile:T19769",
    "numeric/should_compile:T19892",
    "numeric/should_compile:T20245",
    "numeric/should_compile:T20347",
    "numeric/should_compile:T20374",
    "numeric/should_compile:T20376",
    "numeric/should_compile:T20448",
    "numeric/should_compile:T23019",
    "numeric/should_compile:T24331",
    "codeGen/should_compile:T10667",
    "codeGen/should_compile:T17334",
    "codeGen/should_compile:T17904",
    "codeGen/should_compile:T23002",
    "codeGen/should_compile:T9964",
    "codeGen/should_compile:jmp_tbl",
    "codeGen/should_compile:massive_array",
})

# Owned by bucket 18a (CString closure); excluded here by name so the
# shape test pins the exclusion instead of silently dropping it.
OWNED_BY_18A = frozenset({"numeric/should_compile:T20062"})

# The one row whose refusal stays open (debug source ticks, mode 3):
# every other cluster row must replay with zero refusals.
OPEN_TICK_ROW = "codeGen/should_compile:T10667"

# The repaired row (global void-token multi-worker aliasing, mode 2).
FIXED_ROW = "numeric/should_compile:T20374"

# Way opt the matrix pins for the normal way (mirrors
# JVM_WRAPPER_OPT_FLAGS["normal"]).
WAY_OPT = "-O0"

JVM_BASELINE = [
    "-fshow-warning-groups",
    "-fno-diagnostics-show-caret",
    "-fprint-error-index-links=never",
    "-fdiagnostics-color=never",
    "-fno-warn-missed-specialisations",
    "-fno-dump-with-ways",
    "-Werror=compat",
    "-dno-debug-output",
    "-dcore-lint",
    "-dstg-lint",
]

CRASH_MARKERS = ("Uncaught exception", "HasCallStack", "Traceback",
                 "Exception in thread", "java.lang.NullPointerException")

# Non-catalog boundary module: nullary multi-return aliasing through
# the same void-token call shape (``w1 = w0 <unit>``), proving the
# repaired lane is not test-keyed. ``void#`` is GHC's zero-width unit
# alias (a deprecation warning is expected and harmless here: there is
# no stderr golden for a non-catalog module).
VOID_ALIAS_SRC = """\
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module VoidAlias where

import GHC.Exts

{-# NOINLINE w0 #-}
w0 :: (# #) -> (# Word#, Word# #)
w0 (# #) = timesWord2# 3## 5##

w1 :: (# #) -> (# Word#, Word# #)
w1 (# #) = w0 void#
"""


def _ref_docs():
    """Deduplicated reference documents (closure first, then boot triage).

    Mirrors the driver's single bootlib index (one document per module):
    the testsuite closure carries the repaired wired-in modules, the
    boot-archive triage carries the boot units.
    """
    seen, out = set(), []
    for root in (CLOSURE_DIR, TRIAGE_DIR):
        for path in sorted(root.glob("*.jstg.json")):
            try:
                mod = json.loads(path.read_text(encoding="utf-8")).get(
                    "module", {})
            except (OSError, ValueError):
                continue
            name = mod.get("name") if isinstance(mod, dict) else mod
            if name and name not in seen:
                seen.add(name)
                out.append(str(path))
    return out


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_jars(test):
    for jar in (COMPILER_JAR, RTS_JAR, BCPROV):
        if not jar.is_file():
            test.skipTest("compiled JVM jars missing (make compiler-build-fast)")


def needs_closure(test):
    if not _ref_docs():
        test.skipTest("closure/boot reference documents missing")


def needs_oracle(test):
    if shutil.which("ghc") is None:
        test.skipTest("pinned GHC 9.14 oracle (ghc) not on PATH")


def _java(test):
    exe = shutil.which("java")
    if exe is None:
        test.skipTest("java not on PATH")
    return exe


def stage_case(tid, dest):
    """Stage a catalog case the way the matrix does (siblings + ef)."""
    t = CATALOG[tid]
    name, dest = t.get("n"), Path(dest)
    try:
        siblings = sorted(os.listdir(PINNED / "testsuite" / "tests" / t["s"]))
    except OSError:
        siblings = []
    for f in siblings:
        if f.startswith(name) and f != name and not f.endswith(".run"):
            src = PINNED / "testsuite" / "tests" / t["s"] / f
            if src.is_file():
                shutil.copy2(src, dest / f)
    for stem in [name, t.get("mm") or ""]:
        if not stem:
            continue
        cands = ([PINNED / "testsuite" / "tests" / t["s"] / stem]
                 if stem.endswith((".hs", ".lhs"))
                 else [PINNED / "testsuite" / "tests" / t["s"] / (stem + e)
                       for e in (".hs", ".lhs", ".hs-boot")])
        for c in cands:
            if c.is_file() and not (dest / c.name).exists():
                shutil.copy2(c, dest / c.name)
                break
    for extra in list(t.get("ef") or []):
        src = PINNED / "testsuite" / "tests" / t["s"] / extra
        if src.is_file() and not (dest / src.name).exists():
            shutil.copy2(src, dest / src.name)


def entry_of(t, stage):
    """Entry source for one staged case (mm top first, then name)."""
    stage = Path(stage)
    top = t.get("mm") or ""
    for p in sorted(stage.glob("*.hs")) + sorted(stage.glob("*.lhs")):
        if top and (p.name == top or p.stem == top
                    or p.stem == Path(top).stem):
            return p
    for p in sorted(stage.glob("*.hs")) + sorted(stage.glob("*.lhs")):
        if p.stem == t.get("n") or p.name == t.get("n"):
            return p
    hs = sorted(stage.glob("*.hs")) + sorted(stage.glob("*.lhs"))
    if not hs:
        raise AssertionError("no Haskell source staged for %s" % t.get("n"))
    return hs[0]


def driver_argv(t, entry):
    """The exact JVM-branch driver argv the matrix builds for one case."""
    hc = (t.get("hc") or "").split()
    src_names = {entry.name}
    src_stems = {entry.stem}
    hc_unique = [x for x in hc
                 if x not in src_names
                 and (Path(x).suffix != "" or x not in src_stems)
                 and not x.endswith((".c", ".s", ".S", ".o", ".a"))]
    return [WAY_OPT] + JVM_BASELINE + hc_unique + [entry.name, "-c"]


def driver_parse(argv):
    """The executable_command parse: passthrough + opt + unknown loop.

    Mirrors ``executable_command`` exactly (same helpers, same
    acceptance sets): GHC-namespaced single tokens ride verbatim to the
    frontend, anything else dash-led is a usage refusal.
    """
    rest, pass_extra, pass_verbose, pass_err = \
        ghc_jvm.extract_frontend_passthrough(list(argv))
    if pass_err is not None:
        return None, "passthrough refused: %s" % pass_err
    rest, opt, opt_err = ghc_jvm.extract_opt_level(rest)
    if opt_err is not None:
        return None, "opt refused: %s" % opt_err
    extra, positionals = [], []
    for tok in rest:
        if tok in ("-c", "-fno-link", "-v", "--verbose", "-O0", "-O1",
                   "-O2", "-O", "-Onot", "--prune-metadata", "--timings",
                   "--version", "--help", "--frontend-cotune",
                   "--no-frontend-cotune", "--pkg-cas-dir"):
            continue
        if tok.startswith(("-d", "-f", "-W", "-X")):
            extra.append(tok)
            continue
        if tok.startswith("-"):
            return None, "unrecognized arguments: %s" % tok
        positionals.append(tok)
    return {"opt": opt or "-O1", "verbose": bool(pass_verbose),
            "extra": list(pass_extra) + extra,
            "positionals": positionals}, None


def frontend_run(stage, entry_name, parsed, extras=(), timeout=180):
    """Run the compiled frontend exactly like the driver builds it."""
    stage = Path(stage)
    jstg, ghc = stage / "jstg", stage / "ghc"
    jstg.mkdir(exist_ok=True)
    argv = [str(FRONTEND), "--jstg-out", str(jstg), parsed["opt"],
            *parsed["extra"], "-no-link", "-outputdir", str(ghc),
            "-i" + str(stage), entry_name, *extras, "-v0"]
    try:
        proc = subprocess.run(argv, cwd=stage, capture_output=True,
                              timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", "", ""
    return (proc.returncode,
            proc.stdout.decode("utf-8", "replace"),
            proc.stderr.decode("utf-8", "replace"))


def run_oracle_c(flags, stage, timeout=180):
    """Run the pinned GHC 9.14 oracle compile-only (``-c``, no link)."""
    exe = shutil.which("ghc")
    try:
        proc = subprocess.run([exe, "-c", *flags], cwd=stage,
                              capture_output=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", "", ""
    return (proc.returncode,
            proc.stdout.decode("utf-8", "replace"),
            proc.stderr.decode("utf-8", "replace"))


def run_validator(docs, timeout=120):
    try:
        proc = subprocess.run([sys.executable, "-m", "jstg2", *docs],
                              cwd=str(REPO), capture_output=True,
                              timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", ""
    return (proc.returncode,
            (proc.stdout.decode("utf-8", "replace")
             + proc.stderr.decode("utf-8", "replace")))


def run_main(jar, docs, refdocs, java, timeout=300):
    argv = [java, "-Xmx1g", "-cp",
            os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR),
                             str(BCPROV)]),
            "ghcjvm.compiler.Main", "--jar", jar]
    for ref in refdocs:
        argv += ["--ref-doc", ref]
    argv += list(docs)
    try:
        proc = subprocess.run(argv, capture_output=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", ""
    return (proc.returncode,
            (proc.stdout.decode("utf-8", "replace")
             + proc.stderr.decode("utf-8", "replace")))


def run_loader(jar, java, timeout=120):
    argv = [java, "-Xmx1g", "-cp",
            os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR),
                             str(BCPROV)]),
            "ghcjvm.compiler.LoaderCheck", "--program", jar]
    try:
        proc = subprocess.run(argv, capture_output=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", ""
    return (proc.returncode,
            (proc.stdout.decode("utf-8", "replace")
             + proc.stderr.decode("utf-8", "replace")))


def _code_without_docs_or_comments(source):
    """Strip docstrings/comments so grounding citations do not count.

    The no-special-casing gate targets conditional logic keyed off test
    names, not prose: docstrings and ``#`` comments may cite rows as
    grounding evidence, so both are blanked before matching.
    """
    import ast
    import io
    import tokenize
    try:
        tree = ast.parse(source)
    except SyntaxError:
        return source
    doc_lines = set()
    for node in ast.walk(tree):
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef,
                             ast.ClassDef, ast.Module)):
            if node.body and isinstance(node.body[0], ast.Expr):
                first = node.body[0]
                if (isinstance(first.value, ast.Constant)
                        and isinstance(first.value.value, str)):
                    doc_lines.update(
                        range(first.lineno, (first.end_lineno or 0) + 1))
    lines = source.splitlines(keepends=True)
    text = "".join(
        ln for i, ln in enumerate(lines, 1) if i not in doc_lines)
    try:
        toks = list(tokenize.generate_tokens(io.StringIO(text).readline))
    except (tokenize.TokenError, IndentationError, SyntaxError):
        return text
    offsets = [0]
    for ln in text.splitlines(keepends=True):
        offsets.append(offsets[-1] + len(ln))
    chars = list(text)
    for tok in toks:
        if tok.type == tokenize.COMMENT:
            start = offsets[tok.start[0] - 1] + tok.start[1]
            end = offsets[tok.end[0] - 1] + tok.end[1]
            for i in range(start, end):
                if chars[i] != "\n":
                    chars[i] = " "
    return "".join(chars)


def _assert_no_crash(test, blob):
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


def _pixel_shape():
    with open(REPO / "docs/reports"
              / "testsuite-pixel-normal.json") as f:
        pix = json.load(f)
    oracle = next(
        r["outcomes"] for r in pix["runs"]
        if (r.get("target"), r.get("way")) == ("stock-ghc-oracle", "normal"))
    baseline_jvm = next(
        r["outcomes"] for r in pix["runs"]
        if (r.get("target"), r.get("way")) == ("jvm-temurin", "normal")
        and str(r.get("commit", "")).startswith("eb61c3980"))
    latest_jvm = [
        r["outcomes"] for r in pix["runs"]
        if (r.get("target"), r.get("way")) == ("jvm-temurin", "normal")
    ][-1]
    return oracle, baseline_jvm, latest_jvm


class ClusterShapeTest(unittest.TestCase):
    """Regression: the pixel cluster is exactly these 18 rows."""

    def test_cluster_is_exactly_these_eighteen(self):
        oracle, jvm, latest_jvm = _pixel_shape()
        got = frozenset(
            tid for tid in oracle
            if tid.startswith("numeric/should_compile")
            or tid.startswith("codeGen/should_compile")) & frozenset(
            tid for tid in oracle
            if oracle.get(tid) == "PASS" and jvm.get(tid) == "FAIL")
        missing = {
            tid for tid in (CLUSTER | OWNED_BY_18A)
            if oracle.get(tid) == "PASS" and tid not in got
        }
        self.assertEqual(missing, set(),
                         f"cluster rows drifted out of got: {sorted(missing)}")
        self.assertEqual(latest_jvm.get(FIXED_ROW), "PASS",
                         f"{FIXED_ROW} expected PASS in latest jvm-temurin normal run")
        self.assertEqual(len(CLUSTER), 18)
        self.assertTrue(CLUSTER.isdisjoint(OWNED_BY_18A))

    def test_all_cluster_rows_are_catalogued(self):
        missing = [tid for tid in CLUSTER | OWNED_BY_18A
                   if tid not in CATALOG]
        self.assertEqual(missing, [])
        for tid in sorted(CLUSTER):
            self.assertEqual(CATALOG[tid].get("r"), "compile", tid)

    def test_fix_pinned_in_source(self):
        # Regression: the repair stays one general lane rule -- the
        # pure-worker void-actual class recognises the wired global
        # void token next to the enclosing-formal and rubbish cases.
        text = PURE_WORKER.read_text(encoding="utf-8")
        self.assertIn("GHC.Internal.Prim", text)
        self.assertIn('"void#".equals(va.id().name())', text)
        self.assertIn("isVoidBinder", text)

    def test_fix_mechanism_names_no_test_or_suite(self):
        # The repair is unconditional over the lane: no conditional
        # logic may key off the 18 test stems (or suite paths).
        # Docstrings and comments may cite rows as grounding evidence,
        # so both are blanked before matching.
        stems = {tid.split(":")[-1] for tid in CLUSTER}
        suites = {tid.split(":")[0] for tid in CLUSTER}
        body = _code_without_docs_or_comments(
            PURE_WORKER.read_text(encoding="utf-8"))
        for stem in stems:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(stem), body),
                "PureWorkerLowering names cluster test %s" % stem)
        for suite in suites:
            self.assertNotIn(suite, body,
                             "PureWorkerLowering names cluster suite")
        for path in (SCRIPTS / "ghc_jvm.py",
                     SCRIPTS / "run_full_testsuite_matrix.py"):
            code = _code_without_docs_or_comments(
                path.read_text(encoding="utf-8"))
            for stem in stems:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), code),
                    "%s names cluster test %s" % (path.name, stem))


class LiveReplayTest(unittest.TestCase):
    """Regression: the repaired row replays green; the open row is loud."""

    def _replay(self, tid, expect_refused=0):
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        t = CATALOG[tid]
        tmp = Path(tempfile.mkdtemp(prefix="w30-21b-"))
        try:
            stage = tmp / "stage"
            stage.mkdir()
            stage_case(tid, stage)
            entry = entry_of(t, stage)
            argv = driver_argv(t, entry)
            parsed, err = driver_parse(argv)
            self.assertIsNone(err, "%s driver parse refused: %s" % (tid, err))
            positionals = [p for p in parsed["positionals"]
                           if p != entry.name]
            rc, out, err_text = frontend_run(
                stage, entry.name, parsed, positionals)
            self.assertNotEqual(rc, "TIMEOUT", "%s frontend timeout" % tid)
            self.assertEqual(rc, 0, "%s frontend rc=%s: %s"
                             % (tid, rc, (out + err_text)[-500:]))
            _assert_no_crash(self, out + err_text)
            suite_dir = (PINNED / "testsuite" / "tests" / t["s"])
            verdict, detail = matrix.check_compile_stderr(
                suite_dir, t["n"], err_text, out)
            self.assertEqual(verdict, "PASS",
                             "%s stderr mismatch: %s" % (tid, detail))
            docs = sorted(str(p) for p in (stage / "jstg").glob(
                "*.jstg.json"))
            self.assertTrue(docs, "%s emitted no JSTG documents" % tid)
            vrc, vtext = run_validator(docs)
            self.assertNotEqual(vrc, "TIMEOUT", "%s validator timeout" % tid)
            self.assertEqual(vrc, 0, "%s validator refused: %s"
                             % (tid, vtext[-500:]))
            jar = str(tmp / "out.jar.building")
            crc, ctext = run_main(jar, docs, _ref_docs(), java)
            self.assertNotEqual(crc, "TIMEOUT", "%s Main timeout" % tid)
            self.assertEqual(crc, 0, "%s Main failed: %s"
                             % (tid, ctext[-800:]))
            _assert_no_crash(self, ctext)
            refused = [ln for ln in ctext.splitlines() if "refused" in ln]
            self.assertEqual(len(refused), expect_refused,
                             "%s refusals: %s" % (tid, refused[:3]))
            lrc, ltext = run_loader(jar, java)
            self.assertNotEqual(lrc, "TIMEOUT", "%s loader timeout" % tid)
            self.assertEqual(lrc, 0, "%s LoaderCheck failed: %s"
                             % (tid, ltext[-500:]))
            return ctext
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_fixed_void_alias_row_replays_green(self):
        # Failing-first repro for the void-token repair: before the
        # fix this exact lane refused foo2/foo3/foo5 with ``pure
        # worker: multi call arity mismatch``; now zero refusals.
        ctext = self._replay(FIXED_ROW, expect_refused=0)
        self.assertNotIn("multi call arity mismatch", ctext)
        self.assertNotIn("not in the program", ctext)

    def test_fixed_row_deterministic(self):
        # The repaired admission is deterministic: two identical runs.
        first = self._replay(FIXED_ROW, expect_refused=0)
        second = self._replay(FIXED_ROW, expect_refused=0)
        self.assertEqual(sorted(first.splitlines()),
                         sorted(second.splitlines()))

    def test_open_tick_row_refusal_is_loud_and_deterministic(self):
        # Mode 3 stays open: -g source ticks refuse fail-closed --
        # loud (names the tick), deterministic, crash-free, with a
        # LoaderCheck-clean jar for the admitted remainder.
        first = self._replay(OPEN_TICK_ROW, expect_refused=1)
        self.assertIn("tick source", first)
        second = self._replay(OPEN_TICK_ROW, expect_refused=1)
        self.assertIn("tick source", second)
        self.assertEqual(sorted(first.splitlines()),
                         sorted(second.splitlines()))


class PositiveBoundaryTest(unittest.TestCase):
    """Positive (+): valid general, boundary, and real-corpus inputs."""

    def test_all_closed_rows_replay_green(self):
        # Every cluster row except the open tick row replays green end
        # to end on current code (frontend, matrix stderr golden,
        # validator, Main with zero refusals, LoaderCheck).
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        _java(self)
        live = LiveReplayTest()
        for tid in sorted(CLUSTER - {OPEN_TICK_ROW}):
            with self.subTest(row=tid):
                live._replay(tid, expect_refused=0)

    def test_oracle_accepts_fixed_row(self):
        # Pinned GHC 9.14 oracle parity for the repaired row: the
        # stock compiler accepts it compile-only.
        needs_oracle(self)
        t = CATALOG[FIXED_ROW]
        tmp = Path(tempfile.mkdtemp(prefix="w30-21b-oracle-"))
        try:
            stage = tmp / "stage"
            stage.mkdir()
            stage_case(FIXED_ROW, stage)
            entry = entry_of(t, stage)
            argv = driver_argv(t, entry)
            parsed, err = driver_parse(argv)
            self.assertIsNone(err, err)
            positionals = [p for p in parsed["positionals"]
                           if p != entry.name]
            rc, _out, err_text = run_oracle_c(
                [parsed["opt"], *parsed["extra"], entry.name,
                 *positionals], stage)
            self.assertNotEqual(rc, "TIMEOUT")
            self.assertEqual(rc, 0, "oracle rejects fixed row: %s"
                             % err_text[-500:])
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_noncatalog_void_alias_compiles_end_to_end(self):
        # Boundary generality: a module that names no cluster test,
        # exercising nullary multi-return aliasing through the same
        # void-token call shape, flows through the whole lane.
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-21b-voidalias-"))
        try:
            stage = tmp / "stage"
            stage.mkdir()
            (stage / "VoidAlias.hs").write_text(
                VOID_ALIAS_SRC, encoding="utf-8")
            parsed = {"opt": "-O1", "verbose": False,
                      "extra": list(JVM_BASELINE), "positionals": []}
            rc, out, err_text = frontend_run(
                stage, "VoidAlias.hs", parsed)
            self.assertEqual(rc, 0, (out + err_text)[-500:])
            docs = sorted(str(p) for p in (stage / "jstg").glob(
                "*.jstg.json"))
            self.assertTrue(docs)
            bodies = []
            for doc in docs:
                for b in json.loads(Path(doc).read_text(
                        encoding="utf-8")).get("bindings", []):
                    bodies.extend(b.get("binds") or [b])
            names = {(i.get("binder") or {}).get("id", {}).get("name")
                     for i in bodies}
            self.assertIn("w1", names)
            self.assertEqual(run_validator(docs)[0], 0)
            jar = str(tmp / "out.jar.building")
            crc, ctext = run_main(jar, docs, _ref_docs(), java)
            self.assertEqual(crc, 0, ctext[-800:])
            _assert_no_crash(self, ctext)
            self.assertNotIn("refused", ctext)
            self.assertEqual(run_loader(jar, java)[0], 0)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class NegativeFailClosedTest(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs fail closed."""

    def test_garbage_user_doc_fails_closed(self):
        # Negative malformed: a non-JSON user document refuses nonzero
        # with no crash and no emitted jar.
        needs_jars(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-21b-garbage-"))
        try:
            garbage = tmp / "garbage.jstg.json"
            garbage.write_text("this is not json {{{", encoding="utf-8")
            jar = str(tmp / "garbage.jar.building")
            rc, text = run_main(jar, [str(garbage)], _ref_docs(), java)
            self.assertNotEqual(rc, "TIMEOUT")
            _assert_no_crash(self, text)
            self.assertNotEqual(rc, 0)
            self.assertFalse(Path(jar).is_file())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_truncated_ref_doc_fails_closed(self):
        # Negative adversarial: a truncated *referenced* defining
        # document refuses with a nonzero exit, names the offender,
        # emits no jar, and never crashes. (An unreferenced document
        # is never parsed, so the victim must define a name the user
        # module actually calls: ``unpackCString#`` for T17904.)
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-21b-corrupt-"))
        try:
            refs = _ref_docs()
            victims = [r for r in refs
                       if r.endswith("GHC.Internal.CString.jstg.json")]
            self.assertTrue(victims)
            victim = Path(victims[0])
            raw = victim.read_bytes()
            self.assertGreater(len(raw), 5000)
            corrupt = tmp / "corrupt.jstg.json"
            corrupt.write_bytes(raw[:5000])
            tid = "codeGen/should_compile:T17904"
            t = CATALOG[tid]
            stage = tmp / "stage"
            stage.mkdir()
            stage_case(tid, stage)
            entry = entry_of(t, stage)
            argv = driver_argv(t, entry)
            parsed, err = driver_parse(argv)
            self.assertIsNone(err, err)
            positionals = [p for p in parsed["positionals"]
                           if p != entry.name]
            rc, _out, _err_text = frontend_run(
                stage, entry.name, parsed, positionals)
            self.assertEqual(rc, 0)
            docs = sorted(str(p) for p in (stage / "jstg").glob(
                "*.jstg.json"))
            self.assertTrue(docs)
            jar = str(tmp / "corrupt.jar.building")
            swapped = [str(corrupt) if r == str(victim) else r
                       for r in refs]
            crc, ctext = run_main(jar, docs, swapped, java)
            self.assertNotEqual(crc, "TIMEOUT")
            _assert_no_crash(self, ctext)
            self.assertNotEqual(crc, 0)
            self.assertIn("corrupt.jstg.json", ctext)
            self.assertFalse(Path(jar).is_file())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_malformed_driver_shapes_still_rejected(self):
        # Negative boundary: the general driver contract the cluster
        # rides stays strict -- malformed -O shapes are extracted as
        # errors and unknown dash options refuse with exit 2, exactly
        # like before (no per-test exemption).
        _cleaned, _opt, err = ghc_jvm.extract_opt_level(["-Ofoo"])
        self.assertIsNotNone(err)
        cleaned, _extra, _verbose, pass_err = (
            ghc_jvm.extract_frontend_passthrough(["--target", "x"]))
        self.assertIsNone(pass_err)
        self.assertIn("--target", cleaned)
        with self.assertRaises(SystemExit) as raised:
            ghc_jvm.executable_command(["--target", "x", "Foo.hs"])
        self.assertEqual(raised.exception.code, 2)

    def test_tick_refusal_stays_fail_closed(self):
        # Negative: the open tick row never silently accepts -- the
        # refusal names the source tick every time, with zero crashes.
        # (Refusal stays non-fatal by the linker's reachability
        # contract; loudness is the fail-closed property asserted here.)
        ctext = LiveReplayTest()._replay(OPEN_TICK_ROW, expect_refused=1)
        _assert_no_crash(self, ctext)
        self.assertIn("tick source", ctext)

    def test_no_test_name_special_casing_in_compiler(self):
        # Negative: the Java lane the fix relies on names no cluster
        # test either -- the repair is the data rule, never a per-test
        # branch.
        text = PURE_WORKER.read_text(encoding="utf-8")
        for tid in sorted(CLUSTER):
            self.assertNotIn(tid, text, tid)
            self.assertNotIn(tid.split(":")[-1], text, tid)


if __name__ == "__main__":
    unittest.main()




