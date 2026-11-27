# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Batch 23 Slot 2B
``perf/compiler`` / ``safeHaskell/flags`` / ``codeGen/should_compile``
pixel cluster.

Ground truth: ``docs/reports/testsuite-pixel-normal.json``,
``jvm-temurin`` / ``normal`` at baseline commit ``eb61c3980``. The
jvm-FAIL rows in the three slot suites are exactly 47: 31 in
``perf/compiler``, 9 in ``safeHaskell/flags``, 7 in
``codeGen/should_compile`` (triaged oracle-PASS / jvm-FAIL under the
matrix-sourced stock row; the re-ingested junit-sourced stock row
covers the 15 ``safeHaskell``/``codeGen`` rows but no ``perf``
rows and drops ``T17334``, so the shape lock pins that absent set
exactly).

Live triage on current code (pinned GHC 9.14 oracle versus the built
``frontend`` + ``ghcjvm.compiler.Main`` + the repo ``testsuite-closure``
and ``boot-archive-triage`` reference lanes, driver-faithful cold
``normal`` argv, verdicts via the matrix's own
``check_compile_stderr``) groups the 47 into three exact modes:

1. Stale pixel rows, already green (42 rows): 27 ``perf/compiler``
   rows, 8 ``safeHaskell/flags`` ``compile_fail`` rows (which refuse
   exactly like the oracle: ``Incompatible Safe Haskell flags!`` /
   ``Can't be safely imported!`` with matching goldens),
   ``SafeFlags20`` (``compile``, ``-trust base``), and 6
   ``codeGen/should_compile`` rows. Every one replays green end to
   end -- frontend rc 0 (or the oracle-matching refusal for
   ``compile_fail``), matrix stderr-golden match, ``jstg2`` validator
   clean, ``Main`` with zero refusals, ``LoaderCheck`` clean. Their
   pixel FAILs predate the landed remediation (bare ``-O`` handling,
   TEST_HC_OPTS baseline, hiefile spellings, CString/Types closure,
   driver chatter, the Slot 2A void-actual repair); no production
   change is warranted for them here.
2. External-package closure gap (3 rows, repaired here):
   ``T13253``, ``T9630``, ``T21839c`` reference ``bytestring`` /
   ``binary`` internals (``$tcByteString`` / ``$fShowByteString1``,
   ``$tcBuilder``, ``$fGSumGet`` / ``toLazyByteString``) whose
   defining documents were never built: the closure spec list already
   named the modules, but the on-disk closure in
   out-of-tree-source-less environments held only in-tree units, and
   the builder silently skipped the rest. ``Main`` refused each
   reference as ``not in the program`` and dropped the bindings.
3. Open refusals (2 rows, documented): ``T4801`` (a 23G-alloc
   single-expression literal) emits a ~10k-deep JSTG document that
   overflows the compiler's expression-depth recursion; ``Main``
   refuses fail-closed (rc 3, ``nests too deeply``). ``T10667``
   (``hc -g``) emits ``source`` ticks which ``Admission`` refuses
   (``tick source``) unless the profiling gate is armed for ``prof``
   ticks; ``Main`` stays rc 0 with exactly one loud refusal line and
   a clean ``LoaderCheck``. Iterative traversal of every compile-stage
   recursion and the profiling-attribution contract are out of scope
   for this slice; both refusals stay loud, deterministic, and
   crash-free.

The fix repairs mode 2 with one general rule and zero test-name
special-casing: when an out-of-tree unit's ambient nix store sources
are absent, ``build_testsuite_closure`` backs the unit from its
pinned offline hackage tarball (fixed-output store bytes, never a
download) instead of skipping it, and any spec with no source
anywhere is reported on stderr instead of silently dropped.

Coverage contract (INV-QUAL-007): regression (exact 47-row
pixel-cluster shape, fix pinned in source, no test-name
special-casing anywhere on the lane, the failing-first repros refuse
deterministically without their defining documents and go green with
them, both open refusals still loud and deterministic), positive
(``+``: 45/47 rows green end to end on current code, a non-catalog
``bytestring`` boundary module through the same lane, pinned-oracle
``ghc --make -no-link`` parity for the fixed rows), negative (``-``:
corrupt/truncated/garbage documents, malformed ``-O`` shapes and
unknown flags fail closed deterministically with zero crashes, the
tarball-missing path returns ``None`` instead of inventing sources,
and both open refusals stay fail-closed).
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
TRIAGE_DIR = REPO / ".build" / "boot-archive-triage"
# On master the boot reference lane lives at `.build/boot-archive/docs`
# (matching boot-archive-triage); consult it whenever the triage
# directory is absent so the helper works cleanly on both trees.
BOOT_DOCS_DIR = REPO / ".build" / "boot-archive" / "docs"
CLOSURE_BUILDER = SCRIPTS / "build_testsuite_closure.py"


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

# The exact oracle-PASS / jvm-FAIL rows for the three slot suites from
# docs/reports/testsuite-pixel-normal.json (jvm-temurin / normal).
CLUSTER = frozenset({
    "perf/compiler:CoOpt_Read",
    "perf/compiler:CoOpt_Singletons",
    "perf/compiler:LargeRecord",
    "perf/compiler:MultilineStringsPerf",
    "perf/compiler:T10421",
    "perf/compiler:T10421a",
    "perf/compiler:T11545",
    "perf/compiler:T13253",
    "perf/compiler:T13253-spj",
    "perf/compiler:T15164",
    "perf/compiler:T15304",
    "perf/compiler:T15703",
    "perf/compiler:T16875",
    "perf/compiler:T17516",
    "perf/compiler:T18140",
    "perf/compiler:T18223",
    "perf/compiler:T18282",
    "perf/compiler:T18304",
    "perf/compiler:T18923",
    "perf/compiler:T1969",
    "perf/compiler:T21839c",
    "perf/compiler:T24582",
    "perf/compiler:T24984",
    "perf/compiler:T4801",
    "perf/compiler:T5642",
    "perf/compiler:T783",
    "perf/compiler:T8095",
    "perf/compiler:T9630",
    "perf/compiler:T9961",
    "perf/compiler:WWRec",
    "perf/compiler:hard_hole_fits",
    "safeHaskell/flags:SafeFlags05",
    "safeHaskell/flags:SafeFlags06",
    "safeHaskell/flags:SafeFlags10",
    "safeHaskell/flags:SafeFlags13",
    "safeHaskell/flags:SafeFlags14",
    "safeHaskell/flags:SafeFlags17",
    "safeHaskell/flags:SafeFlags18",
    "safeHaskell/flags:SafeFlags20",
    "safeHaskell/flags:SafeFlags30",
    "codeGen/should_compile:T10667",
    "codeGen/should_compile:T17334",
    "codeGen/should_compile:T17904",
    "codeGen/should_compile:T23002",
    "codeGen/should_compile:T9964",
    "codeGen/should_compile:jmp_tbl",
    "codeGen/should_compile:massive_array",
})

# The repaired rows (external-package closure gap, mode 2).
FIXED_ROWS = frozenset({
    "perf/compiler:T13253",
    "perf/compiler:T9630",
    "perf/compiler:T21839c",
})

# Rows whose refusals stay open (modes 3a/3b, documented not repaired).
OPEN_DEPTH_ROW = "perf/compiler:T4801"
OPEN_TICK_ROW = "codeGen/should_compile:T10667"

# Rows fully green end to end on current code (the positive set).
CLOSED_ROWS = CLUSTER - {OPEN_DEPTH_ROW, OPEN_TICK_ROW}

# Defining closure documents each fixed row needs (out_name stems in
# .build/testsuite-closure). Dropping these from the ref-doc set is
# the failing-first repro: Main must refuse naming the module.
DEFINING_DOCS = {
    "perf/compiler:T13253": (
        "bytestring-0.12.2.0_Data.ByteString.Internal.Type.jstg.json",
    ),
    "perf/compiler:T9630": (
        "bytestring-0.12.2.0_Data.ByteString.Builder.Internal.jstg.json",
        "bytestring-0.12.2.0_Data.ByteString.Internal.Type.jstg.json",
    ),
    "perf/compiler:T21839c": (
        "binary-0.8.9.3_Data.Binary.Generic.jstg.json",
        "bytestring-0.12.2.0_Data.ByteString.Builder.Internal.jstg.json",
    ),
}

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

# Non-catalog boundary module: a program that names no cluster test,
# exercising bytestring Typeable/TyCon references (``$tcByteString``)
# through the same closure lane the fix completes. Uses ``typeOf``,
# not ``typeRep``: pinned GHC 9.14's ``typeRep`` takes a proxy
# argument (GHC-25897), so the pointfree ``show . typeRep`` form no
# longer typechecks.
BS_REP_SRC = """\
module BsRep where

import Data.ByteString (ByteString, pack)
import Data.Typeable (Typeable, typeOf)

rep :: Typeable a => a -> String
rep = show . typeOf

bsRep :: ByteString -> String
bsRep = rep

bsEmpty :: ByteString
bsEmpty = pack []
"""


def _ref_docs():
    """Deduplicated reference documents (closure first, then boot triage).

    Mirrors the driver's single bootlib index (one document per module):
    the testsuite closure carries the repaired wired-in modules, the
    boot-archive triage carries the boot units (falling back to
    `.build/boot-archive/docs`, the master lane layout, when the
    triage directory is absent).
    """
    seen, out = set(), []
    roots = [CLOSURE_DIR]
    roots += [d for d in (TRIAGE_DIR, BOOT_DOCS_DIR) if d.is_dir()]
    for root in roots:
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


def setUpModule():
    """Hermetic closure: build any missing closure docs, then proceed.

    The mode-2 fix lives in the closure builder's tarball fallback, so
    the fixed rows only replay green once the defining bytestring /
    binary documents exist. Ensuring here (a no-op when complete)
    keeps the test self-contained instead of skipping in exactly the
    environments that need the coverage.
    """
    builder = _load("build_testsuite_closure")
    builder.ensure_testsuite_closure(REPO / ".build")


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
    """Run the pinned GHC 9.14 oracle compile-only (no link).

    ``--make -no-link`` rather than one-shot ``-c``: the oracle
    wrapper's one-shot home-module search finds no sibling sources
    (even ``ghc -c A.hs B.hs`` with both targets present refuses the
    import), while make mode discovers and accepts them. Either form
    proves the same contract -- the stock compiler accepts the row
    without linking.
    """
    exe = shutil.which("ghc")
    try:
        proc = subprocess.run([exe, "--make", "-no-link", *flags],
                              cwd=stage, capture_output=True,
                              timeout=timeout)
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


# The intended jvm-temurin/normal baseline commit the cluster was
# triaged against. The pixel file carries several same-(target, way)
# rows (longitudinal ingests), so the baseline MUST be selected by
# explicit commit -- a {(target, way): outcomes} dict would silently
# clobber to whichever row ingested last. The stock oracle row is
# unique per (target, way), but its junit-sourced re-ingest
# (``stock-ghc-9.14.1``) records no ``perf/compiler`` PASS rows and
# drops ``codeGen/should_compile:T17334``, so the oracle-PASS side of
# the lock binds only the rows that row still covers, with the absent
# set pinned exactly below.
BASELINE_JVM_COMMIT = "eb61c3980"


def _pixel_shape():
    with open(REPO / "docs/reports"
              / "testsuite-pixel-normal.json") as f:
        pix = json.load(f)
    oracle_rows = [r["outcomes"] for r in pix["runs"]
                   if (r["target"], r["way"])
                   == ("stock-ghc-oracle", "normal")]
    if len(oracle_rows) != 1:
        raise AssertionError(
            "expected one stock-ghc-oracle/normal row, found %d"
            % len(oracle_rows))
    jvm_rows = [r["outcomes"] for r in pix["runs"]
                if (r["target"], r["way"], r.get("commit"))
                == ("jvm-temurin", "normal", BASELINE_JVM_COMMIT)]
    if len(jvm_rows) != 1:
        raise AssertionError(
            "expected one jvm-temurin/normal row at commit %s, found %d"
            % (BASELINE_JVM_COMMIT, len(jvm_rows)))
    latest_jvm = [r["outcomes"] for r in pix["runs"]
                  if (r["target"], r["way"])
                  == ("jvm-temurin", "normal")][-1]
    return oracle_rows[0], jvm_rows[0], latest_jvm


class ClusterShapeTest(unittest.TestCase):
    """Regression: the slot pixel cluster is exactly these 47 rows."""

    def test_cluster_is_exactly_forty_seven(self):
        oracle, jvm, latest_jvm = _pixel_shape()
        # Pixel-FAIL side: every triaged row still reads FAIL at the
        # triage baseline commit.
        for tid in sorted(CLUSTER):
            with self.subTest(row=tid):
                self.assertEqual(jvm.get(tid), "FAIL", tid)
        self.assertEqual(len(CLUSTER), 47)
        # Oracle-PASS side: bound to the rows the junit-sourced stock
        # row still covers; the absent set is pinned exactly (all 31
        # perf rows plus T17334) so any future oracle-coverage change
        # fails first instead of silently hollowing the lock.
        perf = {t for t in CLUSTER if t.startswith("perf/compiler:")}
        self.assertEqual(len(perf), 31)
        self.assertEqual(
            frozenset(t for t in CLUSTER if t not in oracle),
            perf | {"codeGen/should_compile:T17334"})
        for tid in sorted(CLUSTER - perf
                          - {"codeGen/should_compile:T17334"}):
            with self.subTest(row=tid):
                self.assertEqual(oracle.get(tid), "PASS", tid)
        # The repaired rows read PASS in the latest ingested
        # jvm-temurin/normal run: the remediation stuck downstream.
        for tid in sorted(FIXED_ROWS):
            with self.subTest(row=tid):
                self.assertEqual(latest_jvm.get(tid), "PASS", tid)
        perf = {t for t in CLUSTER if t.startswith("perf/compiler:")}
        flags = {t for t in CLUSTER if t.startswith("safeHaskell/flags:")}
        codegen = {t for t in CLUSTER
                   if t.startswith("codeGen/should_compile:")}
        self.assertEqual((len(perf), len(flags), len(codegen)), (31, 9, 7))

    def test_all_cluster_rows_are_catalogued(self):
        missing = [tid for tid in CLUSTER | FIXED_ROWS
                   if tid not in CATALOG]
        self.assertEqual(missing, [])
        kinds = {}
        for tid in sorted(CLUSTER):
            kinds.setdefault(CATALOG[tid].get("r"), []).append(tid)
        self.assertEqual(
            set(kinds), {"compile", "compile_fail", "multimod_compile"})
        # Only the safeHaskell flags rows refuse by contract; the
        # compile_fail set is exactly those 8, SafeFlags20 compiles.
        self.assertEqual(
            set(kinds["compile_fail"]),
            {t for t in CLUSTER if t.startswith("safeHaskell/flags:")
             and t != "safeHaskell/flags:SafeFlags20"})
        # The multimod_compile set is exactly the six multi-module
        # perf rows (mm top first, siblings staged alongside).
        self.assertEqual(
            set(kinds["multimod_compile"]),
            {"perf/compiler:LargeRecord",
             "perf/compiler:T10421",
             "perf/compiler:T10421a",
             "perf/compiler:T15703",
             "perf/compiler:T17516",
             "perf/compiler:T9630"})
        self.assertIn(OPEN_DEPTH_ROW, CLUSTER)
        self.assertIn(OPEN_TICK_ROW, CLUSTER)
        self.assertTrue(FIXED_ROWS <= CLUSTER)
        self.assertTrue(FIXED_ROWS.isdisjoint(
            {OPEN_DEPTH_ROW, OPEN_TICK_ROW}))

    def test_fix_pinned_in_source(self):
        # Regression: the repair stays one general builder rule -- the
        # out-of-tree fallback consults pinned hackage tarballs when
        # ambient store sources are absent, and skips report loudly.
        text = CLOSURE_BUILDER.read_text(encoding="utf-8")
        self.assertIn("OOT_TARBALLS", text)
        self.assertIn('"bytestring-0.12.2.0"', text)
        self.assertIn('"binary-0.8.9.3"', text)
        self.assertIn("def _oot_tarball_root", text)
        self.assertIn("fallback_roots", text)
        self.assertIn("build_testsuite_closure: skipped", text)

    def test_fix_mechanism_names_no_test_or_suite(self):
        # The repair is unconditional over the lane: no conditional
        # logic may key off the 47 row stems (or suite paths).
        # Docstrings and comments may cite rows as grounding evidence,
        # so both are blanked before matching.
        stems = {tid.split(":")[-1] for tid in CLUSTER}
        suites = {tid.split(":")[0] for tid in CLUSTER}
        body = _code_without_docs_or_comments(
            CLOSURE_BUILDER.read_text(encoding="utf-8"))
        for stem in stems:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(stem), body),
                "builder names cluster test %s" % stem)
        for suite in suites:
            self.assertNotIn(suite, body,
                             "builder names cluster suite")
        for path in (SCRIPTS / "ghc_jvm.py",
                     SCRIPTS / "run_full_testsuite_matrix.py"):
            code = _code_without_docs_or_comments(
                path.read_text(encoding="utf-8"))
            for stem in stems:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), code),
                    "%s names cluster test %s" % (path.name, stem))


class LiveReplayTest(unittest.TestCase):
    """Regression: the repaired rows replay green; opens stay loud."""

    def _replay(self, tid, refdocs=None, expect_refused=0,
                expect_main_rc=0):
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        t = CATALOG[tid]
        tmp = Path(tempfile.mkdtemp(prefix="w30-23b-"))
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
            if t.get("r") in ("compile_fail",):
                self.assertNotEqual(rc, 0, "%s unexpectedly compiled" % tid)
                suite_dir = (PINNED / "testsuite" / "tests" / t["s"])
                verdict, detail = matrix.check_compile_stderr(
                    suite_dir, t["n"], err_text, out)
                self.assertEqual(verdict, "PASS",
                                 "%s stderr mismatch: %s" % (tid, detail))
                return ""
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
            refs = _ref_docs() if refdocs is None else list(refdocs)
            jar = str(tmp / "out.jar.building")
            crc, ctext = run_main(jar, docs, refs, java)
            self.assertNotEqual(crc, "TIMEOUT", "%s Main timeout" % tid)
            self.assertEqual(crc, expect_main_rc,
                             "%s Main rc=%s: %s" % (tid, crc, ctext[-800:]))
            _assert_no_crash(self, ctext)
            refused = [ln for ln in ctext.splitlines() if "refused" in ln]
            self.assertEqual(len(refused), expect_refused,
                             "%s refusals: %s" % (tid, refused[:3]))
            if expect_main_rc == 0:
                lrc, ltext = run_loader(jar, java)
                self.assertNotEqual(lrc, "TIMEOUT",
                                    "%s loader timeout" % tid)
                self.assertEqual(lrc, 0, "%s LoaderCheck failed: %s"
                                 % (tid, ltext[-500:]))
            else:
                self.assertFalse(Path(jar).is_file(),
                                 "%s failed Main still emitted a jar" % tid)
            return ctext
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def _without_defining_docs(self, tid):
        refs = [r for r in _ref_docs()
                if Path(r).name not in DEFINING_DOCS[tid]]
        self.assertLess(len(refs), len(_ref_docs()),
                        "%s defining docs missing from closure" % tid)
        return refs

    def test_fixed_rows_replay_green(self):
        # The repaired admission: every fixed row flows through the
        # whole lane with zero refusals once the defining bytestring /
        # binary documents exist.
        live = self
        for tid in sorted(FIXED_ROWS):
            with self.subTest(row=tid):
                ctext = live._replay(tid, expect_refused=0)
                self.assertNotIn("not in the program", ctext)

    def test_fixed_rows_deterministic(self):
        # The repaired admission is deterministic: two identical runs.
        for tid in sorted(FIXED_ROWS):
            with self.subTest(row=tid):
                first = self._replay(tid, expect_refused=0)
                second = self._replay(tid, expect_refused=0)
                self.assertEqual(sorted(first.splitlines()),
                                 sorted(second.splitlines()))

    def test_fixed_rows_refuse_without_defining_docs(self):
        # Failing-first repro for the closure repair: without their
        # defining documents the fixed rows refuse deterministically,
        # naming the absent module (the exact pre-fix symptom); with
        # them the lane is green (previous leg).
        expect_lines = {
            "perf/compiler:T13253": 3,
            "perf/compiler:T9630": 2,
            "perf/compiler:T21839c": 10,
        }
        for tid in sorted(FIXED_ROWS):
            with self.subTest(row=tid):
                refs = self._without_defining_docs(tid)
                ctext = self._replay(tid, refdocs=refs,
                                     expect_refused=expect_lines[tid])
                self.assertIn("not in the program", ctext)
                for doc in DEFINING_DOCS[tid]:
                    mod = doc.replace(".jstg.json", "").split(
                        "_", 1)[-1].replace("_", ".")
                    self.assertIn(mod, ctext)

    def test_open_depth_row_refusal_is_loud_and_deterministic(self):
        # Mode 3a stays open: the deep document refuses fail-closed --
        # nonzero Main exit, names the document and the depth guard,
        # no jar, no crash -- deterministically across two runs.
        first = self._replay(OPEN_DEPTH_ROW, expect_main_rc=3,
                             expect_refused=0)
        self.assertIn("nests too deeply", first)
        self.assertIn("Main.jstg.json", first)
        second = self._replay(OPEN_DEPTH_ROW, expect_main_rc=3,
                              expect_refused=0)
        self.assertIn("nests too deeply", second)
        self.assertEqual(sorted(first.splitlines()),
                         sorted(second.splitlines()))

    def test_open_tick_row_refusal_is_loud_and_deterministic(self):
        # Mode 3b stays open: -g source ticks refuse fail-closed --
        # loud (names the tick), deterministic, crash-free, with a
        # clean LoaderCheck on the emitted jar, across two runs.
        for run in (1, 2):
            with self.subTest(run=run):
                ctext = self._replay(OPEN_TICK_ROW, expect_refused=1)
                self.assertIn("tick source", ctext)
                _assert_no_crash(self, ctext)


class PositiveBoundaryTest(unittest.TestCase):
    """Positive (+): valid general, boundary, and real-corpus inputs."""

    def test_all_closed_rows_replay_green(self):
        # Every cluster row except the two open refusals replays green
        # end to end on current code (frontend, matrix stderr golden,
        # validator, Main with zero refusals, LoaderCheck), including
        # the compile_fail flags rows via their oracle-matching
        # refusal goldens.
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        _java(self)
        live = LiveReplayTest()
        for tid in sorted(CLOSED_ROWS):
            with self.subTest(row=tid):
                live._replay(tid, expect_refused=0)

    def test_oracle_accepts_fixed_rows(self):
        # Pinned GHC 9.14 oracle parity for the repaired rows: the
        # stock compiler accepts them compile-only, and identifies as
        # the pinned 9.14 series.
        needs_oracle(self)
        proc = subprocess.run([shutil.which("ghc"), "--version"],
                              capture_output=True, timeout=60)
        self.assertIn(
            "9.14", proc.stdout.decode("utf-8", "replace"))
        for tid in sorted(FIXED_ROWS):
            with self.subTest(row=tid):
                t = CATALOG[tid]
                tmp = Path(tempfile.mkdtemp(prefix="w30-23b-oracle-"))
                try:
                    stage = tmp / "stage"
                    stage.mkdir()
                    stage_case(tid, stage)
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

    def test_noncatalog_bytestring_module_compiles_end_to_end(self):
        # Boundary generality: a module that names no cluster test,
        # exercising bytestring TyCon references (``$tcByteString``)
        # through the same closure lane, flows through the whole lane
        # with zero refusals.
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-23b-bsrep-"))
        try:
            stage = tmp / "stage"
            stage.mkdir()
            (stage / "BsRep.hs").write_text(
                BS_REP_SRC, encoding="utf-8")
            parsed = {"opt": "-O1", "verbose": False,
                      "extra": list(JVM_BASELINE), "positionals": []}
            rc, out, err_text = frontend_run(
                stage, "BsRep.hs", parsed)
            self.assertEqual(rc, 0, (out + err_text)[-500:])
            docs = sorted(str(p) for p in (stage / "jstg").glob(
                "*.jstg.json"))
            self.assertTrue(docs)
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
        tmp = Path(tempfile.mkdtemp(prefix="w30-23b-garbage-"))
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

    def test_truncated_defining_doc_fails_closed(self):
        # Negative adversarial: a truncated *defining* document -- the
        # bytestring TyCon module a fixed row needs -- refuses with a
        # nonzero exit, names the offender, emits no jar, and never
        # crashes. (An unreferenced document is never parsed, so the
        # victim must define a name the user module actually calls:
        # ``$tcByteString`` for T13253.)
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-23b-corrupt-"))
        try:
            refs = _ref_docs()
            victims = [r for r in refs if r.endswith(
                "bytestring-0.12.2.0_Data.ByteString.Internal.Type.jstg.json")]
            self.assertTrue(victims)
            victim = Path(victims[0])
            raw = victim.read_bytes()
            self.assertGreater(len(raw), 5000)
            corrupt = tmp / "corrupt.jstg.json"
            corrupt.write_bytes(raw[:5000])
            tid = "perf/compiler:T13253"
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

    def test_tarball_missing_path_returns_none(self):
        # Negative: the fallback invents no sources -- an absent unit
        # tarball (or an absent tarball directory) resolves to None,
        # so the caller reports the skip loudly instead of compiling
        # phantoms.
        builder = _load("build_testsuite_closure")
        self.assertIsNone(builder._oot_tarball_root(
            "no-such-unit-0.0", Path("/tmp")))
        saved = builder.HACKAGE_TARBALL_DIR
        try:
            builder.HACKAGE_TARBALL_DIR = Path(
                "/tmp/w30-23b-no-such-tarball-dir")
            self.assertIsNone(builder._oot_tarball_root(
                "bytestring-0.12.2.0", Path("/tmp")))
        finally:
            builder.HACKAGE_TARBALL_DIR = saved

    def test_open_refusals_stay_fail_closed(self):
        # Negative: neither open row ever silently accepts -- the
        # depth refusal names the guard and the tick refusal names the
        # source tick every time, with zero crashes and no silent jar
        # for the depth row.
        depth = LiveReplayTest()._replay(
            OPEN_DEPTH_ROW, expect_main_rc=3, expect_refused=0)
        _assert_no_crash(self, depth)
        self.assertIn("nests too deeply", depth)
        tick = LiveReplayTest()._replay(OPEN_TICK_ROW, expect_refused=1)
        _assert_no_crash(self, tick)
        self.assertIn("tick source", tick)

    def test_no_test_name_special_casing_in_builder(self):
        # Negative: the builder the fix relies on names no cluster
        # test either -- the repair is the data rule (tarball-backed
        # units), never a per-test branch.
        text = CLOSURE_BUILDER.read_text(encoding="utf-8")
        for tid in sorted(CLUSTER):
            self.assertNotIn(tid, text, tid)
            self.assertNotIn(tid.split(":")[-1], text, tid)


if __name__ == "__main__":
    unittest.main()
