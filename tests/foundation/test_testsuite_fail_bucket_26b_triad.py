# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Batch 31 Slot 2A
``th`` / ``quotes`` / ``typecheck`` / ``pmcheck`` / ``corelint`` /
``ffi`` / ``determinism`` / ``callarity`` / ``arityanal`` / ``perf`` /
``plugins`` pixel cluster.

Ground truth: ``docs/reports/testsuite-pixel-normal.json``,
``jvm-temurin`` / ``normal`` at baseline commit ``eb61c3980``. The
oracle-PASS / jvm-FAIL rows in the 14 slot suites whose JVM-branch
argv the Batch 28 Slot 2B WIP changes are exactly the 205
``CLUSTER`` rows: file-wide ``setTestOpts`` flags dropped by the old
catalog-only argv (``th`` / ``quotes`` / ``typecheck`` /
``pmcheck/complete_sigs`` / ``corelint`` / ``callarity/unittest`` /
``determinism`` / ``ffi``), static fragments of ``'<flags> ' +
config.<dynamic>`` runner concatenations (``arityanal``,
``perf/T4321``, ``plugins05``, ``pmcheck``), and glued
``-opt<phase>`` spellings (``ffi`` ``-optc-Wno-implicit``).

Live triage on current code (pinned GHC 9.14 oracle versus the built
``frontend`` + ``ghcjvm.compiler.Main`` + the repo ``testsuite-closure``
and ``boot-archive`` reference lanes, driver-faithful cold ``normal``
argv, verdicts via the matrix's own ``check_compile_stderr`` with the
test's own ``extra_errmsg_normaliser`` filters) groups the 205 into
five exact modes:

1. Faithful argv rows, green end to end: every row replays green --
   frontend rc 0, matrix stderr-golden match (with the ``.T``'s own
   ``grep_errmsg`` filters where the test states them), ``jstg2``
   validator clean, ``Main`` with zero refusals, ``LoaderCheck``
   clean. Their pixel FAILs predate the landed remediation
   (file-wide flags, static fragments, glued ``-opt`` handling,
   closure/triage coverage, opt handling, driver chatter); no
   production change is warranted for them beyond the argv/driver
   fidelity repair itself.
2. Glued ``-opt`` driver gap (1 row, repaired here):
   ``ffi/should_compile:cc017`` carries the file-wide glued flag
   ``-optc-Wno-implicit``. The driver's ``extract_frontend_passthrough``
   treated every ``-opt*`` token as the bare flag plus a separate
   value, so the glued spelling ate the following source operand as
   its value. GHC ``HasArg`` accepts the glued
   (``-optc-Wno-implicit``) and ``=``-joined spellings as single
   tokens; only the bare flag takes a separate value. ``cc017``
   now replays green end to end with zero refusals.
3. Open FFI refusal (1 row, documented): ``ffi/should_compile:T11983``
   links a real C source whose two foreign operations have no JVM
   implementation yet. ``Main`` refuses both loudly and
   deterministically with zero crashes; the native-FFI boundary is
   out of scope for this slice.
4. Open backend-admission refusals (5 rows, documented):
   ``quotes:T6062``, ``quotes/TH_spliceViewPat:TH_spliceViewPat``,
   ``corelint:T21152``, ``determinism/determ001:determinism001``
   and ``plugins:plugins05``. The compile lane is faithful
   (frontend rc 0, golden match-or-absent, validator clean,
   LoaderCheck clean) but ``Main`` refuses out-of-program
   references outside this slice -- TemplateHaskell splice/eval
   against ``ghc-internal``, a profiling tick source, and
   ``ghc``/``ghc-9.14``-unit calls. Each refusal is loud, rc 0 and
   deterministic; the admission boundary is out of scope here.
5. Open replay-lane limits (2 rows, documented):
   ``pmcheck/complete_sigs:Completesig03`` builds clean (frontend
   rc 0, validator clean, ``Main`` zero refusals, LoaderCheck clean)
   but its ``.stderr`` golden records upstream ``[i of n]
   Compiling`` progress the frontend never emits;
   ``callarity/unittest:CallArity1`` builds clean but its
   ``.stderr`` golden is program output from the run lane (never
   executed in this slice) and the program itself needs the ``ghc``
   package at runtime (``Main`` refuses 42 references loudly with
   rc 0 -- direct ``ghc-9.14``-unit refusals plus order-dependent
   use-of-refused-binding cascades, so the count is pinned and the
   set is not).

The fix repairs mode 2 with two general rules and zero test-name
special-casing: the matrix resolves file-wide ``setTestOpts`` flags
and static ``+``-concat fragments from each test's own ``.T`` file
(``testsuite_t_parser`` static extraction, dynamic halves resolve to
nothing), and the driver rides glued/``=``-joined ``-opt<phase>``
tokens whole (``_OPT_BARE_FLAGS`` mirrors
``compiler/GHC/Driver/Session.hs``).

Coverage contract (INV-QUAL-007): regression (exact 205-row
pixel-cluster shape as the token-level argv-changed set plus the
fragment-machinery concat/name shape, fix pinned in source, no
test-name special-casing anywhere on the lane, the glued ``-opt``
repro now keeps its source positional and replays green, every open
row pins its exact boundary behavior), positive (``+``: sampled
green rows end to end on current code including the glued row, the
open rows' compile lane clean to the boundary, pinned-oracle
``ghc --make -no-link`` parity for sampled rows, a non-catalog
TemplateHaskell boundary module through the same lane), negative
(``-``: corrupt/truncated/garbage documents, malformed ``-O``
shapes and unknown flags fail closed deterministically with zero
crashes, and every open refusal stays loud, counted and
deterministic).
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


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")
sys.path.insert(0, str(SCRIPTS))
import testsuite_t_parser as parser  # noqa: E402

with open(REPO / "docs/testing" / "testsuite-catalog.json") as _cat:
    CATALOG = {t["id"]: t for t in json.load(_cat)["tests"]}

# The exact oracle-PASS / jvm-FAIL rows whose JVM-branch argv the Batch
# 28 Slot 2B WIP changes (file-wide setTestOpts flags, static
# ``+``-concat fragments, module-level string constants, glued
# ``-opt<phase>`` spellings), from
# docs/reports/testsuite-pixel-normal.json (jvm-temurin / normal).
CLUSTER = frozenset({
    "arityanal/should_compile:T21755",
    "arityanal/should_compile:T24296b",
    "callarity/unittest:CallArity1",
    "corelint:LintEtaExpand",
    "corelint:T21115b",
    "corelint:T21152",
    "determinism/determ001:determinism001",
    "ffi/should_compile:cc017",
    "ffi/should_compile:T11983",
    "perf/should_run:T4321",
    "plugins:plugins05",
    "pmcheck/complete_sigs:Completesig03",
    "pmcheck/complete_sigs:T25115",
    "pmcheck/should_compile:pmc009",
    "pmcheck/should_compile:T11245",
    "pmcheck/should_compile:T11336b",
    "pmcheck/should_compile:T12957",
    "pmcheck/should_compile:T12957a",
    "pmcheck/should_compile:T15305",
    "pmcheck/should_compile:T15450",
    "pmcheck/should_compile:T17218",
    "pmcheck/should_compile:T17646",
    "pmcheck/should_compile:T18572",
    "pmcheck/should_compile:T18708",
    "pmcheck/should_compile:T20642",
    "pmcheck/should_compile:T22964",
    "pmcheck/should_compile:T23520",
    "pmcheck/should_compile:T24234",
    "pmcheck/should_compile:TooManyDeltas",
    "quotes:T20893",
    "quotes:T24750",
    "quotes:T2931",
    "quotes:T3572",
    "quotes:T4056",
    "quotes:T4169",
    "quotes:T4170",
    "quotes:T5721",
    "quotes:T6062",
    "quotes:T8455",
    "quotes:T8633",
    "quotes:T8759a",
    "quotes:T9824",
    "quotes:TH_abstractFamily",
    "quotes:TH_bracket1",
    "quotes:TH_bracket2",
    "quotes:TH_bracket3",
    "quotes:TH_localname",
    "quotes:TH_ppr1",
    "quotes:TH_reifyType1",
    "quotes:TH_reifyType2",
    "quotes:TH_repE1",
    "quotes:TH_repE3",
    "quotes:TH_scope",
    "quotes:TH_typed_csp",
    "quotes/TH_spliceViewPat:TH_spliceViewPat",
    "th:Lift_ByteArray",
    "th:T10267",
    "th:T10620",
    "th:T10638",
    "th:T10697_decided_1",
    "th:T10697_decided_2",
    "th:T10697_decided_3",
    "th:T10697_source",
    "th:T10704",
    "th:T10734",
    "th:T10796a",
    "th:T10796b",
    "th:T10819",
    "th:T10820",
    "th:T10891",
    "th:T11345",
    "th:T11463",
    "th:T11484",
    "th:T12073",
    "th:T12403",
    "th:T12478_1",
    "th:T12478_2",
    "th:T13473",
    "th:T13618",
    "th:T13885",
    "th:T13887",
    "th:T14060",
    "th:T14741",
    "th:T14869",
    "th:T14888",
    "th:T15738",
    "th:T15843",
    "th:T16326_TH",
    "th:T16881",
    "th:T16976",
    "th:T16976f",
    "th:T16976z",
    "th:T16980a",
    "th:T18102b",
    "th:T1830_3",
    "th:T1835",
    "th:T19363",
    "th:T19373",
    "th:T20185",
    "th:T20454",
    "th:T20711",
    "th:T20842",
    "th:T20868",
    "th:T21723",
    "th:T21920",
    "th:T21942",
    "th:T22818",
    "th:T22819",
    "th:T23309",
    "th:T23829_hasty",
    "th:T23829_tardy",
    "th:T23927",
    "th:T23954",
    "th:T23962",
    "th:T23968",
    "th:T23971",
    "th:T23986",
    "th:T24111",
    "th:T24190",
    "th:T24308",
    "th:T24997",
    "th:T25083",
    "th:T25252",
    "th:T25256",
    "th:T3177",
    "th:T3177a",
    "th:T3899",
    "th:T3920",
    "th:T5217",
    "th:T5379",
    "th:T5410",
    "th:T5700",
    "th:T5984",
    "th:T6018th",
    "th:T7064",
    "th:T7910",
    "th:T8186",
    "th:T8807",
    "th:T9022",
    "th:TH_BytesShowEqOrd",
    "th:TH_class1",
    "th:TH_dataD1",
    "th:TH_ExplicitForAllRules",
    "th:TH_finalizer2",
    "th:TH_implicitParams",
    "th:TH_lookupName",
    "th:TH_MultilineStrings",
    "th:TH_namePackage",
    "th:TH_nameSpace",
    "th:TH_recover",
    "th:TH_recursiveDo",
    "th:TH_reifyDecl1",
    "th:TH_reifyDecl2",
    "th:TH_reifyExplicitForAllFams",
    "th:TH_reifyInstances",
    "th:TH_reifyLinear",
    "th:TH_reifyMkName",
    "th:TH_repE2",
    "th:TH_repGuard",
    "th:TH_repGuardOutput",
    "th:TH_repPatSig",
    "th:TH_repPatSigTVar",
    "th:TH_repPrim",
    "th:TH_repPrim2",
    "th:TH_repPrimOutput",
    "th:TH_repPrimOutput2",
    "th:TH_sections",
    "th:TH_spliceD2",
    "th:TH_spliceDecl1",
    "th:TH_spliceDecl2",
    "th:TH_spliceDecl3",
    "th:TH_spliceE1",
    "th:TH_spliceE3",
    "th:TH_spliceE4",
    "th:TH_spliceE5",
    "th:TH_spliceExpr1",
    "th:TH_StringPrimL",
    "th:TH_tf1",
    "th:TH_tf3",
    "th:TH_tuple1",
    "th:TH_typed1",
    "th:TH_typed2",
    "th:TH_typed5",
    "th:TH_unresolvedInfix",
    "th:TH_unresolvedInfix2",
    "th:TH_viewPatPrint",
    "th:TH_where",
    "th/overloaded:T17839",
    "th/overloaded:TH_overloaded_csp",
    "th/overloaded:TH_overloaded_extract",
    "typecheck/should_compile:abstract_refinement_hole_fits",
    "typecheck/should_compile:DfltProb1",
    "typecheck/should_compile:InstanceWarnings",
    "typecheck/should_compile:T10504",
    "typecheck/should_compile:T15242",
    "typecheck/should_compile:T16141",
    "typecheck/should_compile:T16312",
    "typecheck/should_compile:T17343",
    "typecheck/should_compile:T21558",
    "typecheck/should_compile:T22141g",
    "typecheck/should_compile:T22985a",
    "typecheck/should_compile:T6018",
    "typecheck/should_compile:tc159",
    "typecheck/should_compile:valid_hole_fits",
    "typecheck/should_compile:holes2",
})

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

NON_HASKELL_SUFFIXES = (".c", ".s", ".S", ".cmm", ".o", ".a")

# File-wide ``extra_hc_opts`` the fix resolves, by suite layout (the
# static values the parser extracts from each suite's own ``.T`` file;
# asserted row-by-row in ArgvFidelityTest, never trusted blindly).
EXPECTED_FILE_FLAGS = {
    "th": ["-XTemplateHaskell", "-package", "template-haskell"],
    "th/overloaded": ["-XTemplateHaskell", "-package", "template-haskell"],
    "quotes": ["-XTemplateHaskellQuotes", "-package", "template-haskell"],
    "quotes/TH_spliceViewPat": ["-XTemplateHaskell", "-package",
                                "template-haskell"],
    "typecheck/should_compile": ["-fno-warn-incomplete-patterns"],
    "pmcheck/complete_sigs": ["-Wincomplete-patterns"],
    "corelint": ["-package", "ghc"],
    "callarity/unittest": ["-package", "ghc"],
    "determinism/determ001": ["-package", "ghc"],
    "ffi/should_compile": ["-XForeignFunctionInterface",
                           "-optc-Wno-implicit"],
}

# Rows whose ``.T`` runner flags are static fragments of a
# ``'<flags> ' + <dynamic>`` concatenation or a module-level string
# constant (catalog line ``None``: the old catalog builder kept only
# plain constants). The dynamic halves live in testlib/``config`` and
# resolve to nothing statically, by design: only the stated fragments
# ride. The ``pmcheck`` rows prepend the file's
# ``overlapping_incomplete`` constant
# (``'-Woverlapping-patterns -Wincomplete-patterns '``).
_OVERLAP = ["-Woverlapping-patterns", "-Wincomplete-patterns"]
# The arityanal file's ``dump_simpl_opts`` constant
# (``' -dno-typeable-binds -ddump-simpl -dppr-cols=99999
# -dsuppress-uniques '``); the ``perf`` file's ``sse2_opts`` is
# platform-conditional (``if``-nested) and stays dynamic by design.
_DUMP_SIMPL = ["-dno-typeable-binds", "-ddump-simpl",
               "-dppr-cols=99999", "-dsuppress-uniques"]
EXPECTED_FRAGMENTS = {
    "arityanal/should_compile:T21755": ["-fno-worker-wrapper"] + _DUMP_SIMPL,
    "arityanal/should_compile:T24296b": ["-fpedantic-bottoms"] + _DUMP_SIMPL,
    "perf/should_run:T4321": ["-O"],
    "plugins:plugins05": ["-package", "ghc"],
    "pmcheck/should_compile:T11245": _OVERLAP,
    "pmcheck/should_compile:T11336b": _OVERLAP,
    "pmcheck/should_compile:T12957": _OVERLAP + [
        "-Wincomplete-record-updates"],
    "pmcheck/should_compile:T12957a": _OVERLAP + [
        "-fdefer-type-errors", "-Wincomplete-record-updates"],
    "pmcheck/should_compile:T15305": _OVERLAP,
    "pmcheck/should_compile:T15450": _OVERLAP,
    "pmcheck/should_compile:T17218": _OVERLAP,
    "pmcheck/should_compile:T17646": _OVERLAP,
    "pmcheck/should_compile:T18572": _OVERLAP + [
        "-Wincomplete-uni-patterns"],
    "pmcheck/should_compile:T18708": _OVERLAP,
    "pmcheck/should_compile:T20642": _OVERLAP,
    "pmcheck/should_compile:T22964": _OVERLAP,
    "pmcheck/should_compile:T23520": _OVERLAP + [
        "-Wincomplete-record-updates"],
    "pmcheck/should_compile:T24234": _OVERLAP + [
        "-Wincomplete-uni-patterns"],
    "pmcheck/should_compile:TooManyDeltas": _OVERLAP + [
        "-fmax-pmcheck-models=0"],
    "pmcheck/should_compile:pmc009": _OVERLAP + ["-package", "ghc"],
}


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


def resolved_hc_extra(test):
    """The fixed JVM-branch ``hc`` argv for one catalog case.

    File-wide ``setTestOpts`` flags first (upstream ``executeSetups``
    order), then the per-test flags: parser fragments when the ``.T``
    states them, else the catalog line unchanged.
    """
    file_flags, test_frags = matrix._t_file_hc_opts(
        test, PINNED)
    file_toks = [str(x) for frag in file_flags for x in frag.split()]
    if test_frags is None:
        test_toks = [str(x) for x in ((test.get("hc") or "").split()
                                      if isinstance(test.get("hc"), str)
                                      else [])]
    else:
        test_toks = [str(x) for frag in test_frags for x in frag.split()]
    return file_toks + test_toks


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
    """Entry source for one staged case (name match, then first)."""
    stage = Path(stage)
    for p in sorted(stage.glob("*.hs")) + sorted(stage.glob("*.lhs")):
        if p.stem == t.get("n") or p.name == t.get("n"):
            return p
    hs = sorted(stage.glob("*.hs")) + sorted(stage.glob("*.lhs"))
    if not hs:
        raise AssertionError("no Haskell source staged for %s" % t.get("n"))
    return hs[0]


def driver_argv(t, entry, staged):
    """The exact fixed JVM-branch driver argv the matrix builds."""
    hc_extra = resolved_hc_extra(t)
    c_inputs = [s for s in staged
                if s.suffix in NON_HASKELL_SUFFIXES
                and matrix._arch_match(s.name)]
    entry_unique = matrix.jvm_entry_unique(
        hc_extra, entry, c_inputs, False)
    return [WAY_OPT] + JVM_BASELINE + entry_unique + [entry.name, "-c"]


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
    wrapper's one-shot home-module search finds no sibling sources,
    while make mode discovers and accepts them. Either form proves
    the same contract -- the stock compiler accepts the row without
    linking.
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
# unique per (target, way).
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
    return oracle_rows[0], jvm_rows[0]


# Bounded live sample: one row per argv-fidelity shape (file-wide,
# plus-concat fragment, glued -opt, plain suite flag). Full 205-row
# end-to-end replay is the campaign's job; the triad pins the full
# set cheaply via token-level argv checks and replays this sample
# live. Rows whose lane is green end to end live in SAMPLED_GREEN;
# rows that stop at a documented out-of-slice boundary live in
# OPEN_ROWS with their exact pinned behavior (the fragment/argv lane
# is still exercised: driver parse plus frontend rc 0).
SAMPLED_GREEN = (
    "th:T10620",
    "typecheck/should_compile:tc159",
    "pmcheck/should_compile:T12957",
    "arityanal/should_compile:T21755",
    "perf/should_run:T4321",
    "ffi/should_compile:cc017",
)

# Rows that stay open: the compile lane is faithful (driver-faithful
# cold ``normal`` argv, frontend rc 0, ``jstg2`` validator clean,
# ``LoaderCheck`` clean) but the row stops at an out-of-slice
# boundary. Each entry pins the exact refusal count, the invariant
# substrings of which every refusal line carries at least one
# (direct out-of-program references, or use-of-refused-binding
# cascades when admission order puts the use first), and the
# compile-output golden policy: ``"pass"`` (no stderr oracle, or
# the golden matches) or ``"gap:<reason>"`` where the golden is
# unreachable in a compile-only replay (``Completesig03``: its
# ``.stderr`` golden records upstream ``[i of n] Compiling``
# progress the frontend never emits; ``CallArity1``: its
# ``.stderr`` golden is program output from the run lane, which this
# slice never executes, and the program itself needs the ``ghc``
# package at runtime, refused in admission order). An optional
# fourth entry element ``False`` marks rows whose refusal SET
# varies across runs (only ``CallArity1``): the stable count is
# pinned on both runs instead of the set.
OPEN_ROWS = {
    "quotes:T6062": (1, ("mkNameG_d", "ghc-internal"), "pass"),
    "quotes/TH_spliceViewPat:TH_spliceViewPat":
        (2, ("$fQuoteQ", "ghc-internal"), "pass"),
    "pmcheck/complete_sigs:Completesig03": (0, (), "gap:progress"),
    "corelint:T21152": (1, ("tick source",), "pass"),
    "callarity/unittest:CallArity1":
        (42, ("ghc-9.14", "use of refused binding"),
         "gap:program-output", False),
    "determinism/determ001:determinism001":
        (1, ("stronglyConnCompFromEdgedVerticesOrd", "ghc-9.14"),
         "pass"),
    "plugins:plugins05": (4, ("HomePackagePlugin", "ghc-9.14"), "pass"),
}

# The glued-flag repair flagship: file-wide ``-optc-Wno-implicit``
# must ride whole, never eat the source operand (``cc017`` replays
# green with zero refusals).
GLUED_OPT_ROW = "ffi/should_compile:cc017"

# The one row whose refusal stays open: ``T11983`` links a real C
# source (``T11983.c``) whose foreign operations (``intptr_example``,
# ``uintptr_example``) have no JVM implementation yet. ``Main``
# refuses both loudly and deterministically with zero crashes.
OPEN_FFI_ROW = "ffi/should_compile:T11983"

# Non-catalog boundary module: TemplateHaskell through the same file
# flag shape (``-XTemplateHaskell``), proving the lane is general.
TH_BOUNDARY_SRC = """\
{-# LANGUAGE TemplateHaskell #-}

module ThBoundary where

import Language.Haskell.TH.Syntax (Exp (..), Lit (..))

mkAnswer :: Int
mkAnswer = $(return (LitE (IntegerL 42)))
"""


class ClusterShapeTest(unittest.TestCase):
    """Regression: the pixel cluster is exactly these 205 rows."""

    def test_cluster_is_exactly_argv_changed_rows(self):
        # Token-level definition: oracle PASS + jvm FAIL at baseline
        # in the 14 slot suites whose resolved JVM argv (file-wide
        # flags first, then parser fragments else the catalog line)
        # differs from the catalog line, or whose runner flags ride
        # the static-fragment ``+`` concat / module-level-name shape
        # (``overlapping_incomplete``, ``dump_simpl_opts``,
        # ``'-package ghc ' + config.*``): the fragment machinery owns
        # those rows' argv even when the resolved tokens equal the
        # catalog line. The shape is read off the parsed arg AST (a
        # top-level ``+`` or a bare name), never by substring, so a
        # ``+`` inside a plain literal (``'+RTS -M1G -RTS'``) does not
        # count.
        oracle, jvm = _pixel_shape()
        suites = {tid.split(":")[0] for tid in CLUSTER}
        self.assertEqual(len(CLUSTER), 205)

        def resolved(t):
            file_flags, test_frags = matrix._t_file_hc_opts(
                t, PINNED)
            file_toks = [str(x) for frag in file_flags
                         for x in frag.split()]
            if test_frags is None:
                test_toks = [str(x) for x in ((t.get("hc") or "").split()
                             if isinstance(t.get("hc"), str) else [])]
            else:
                test_toks = [str(x) for frag in test_frags
                             for x in frag.split()]
            return file_toks + test_toks

        def catalog_toks(t):
            return [str(x) for x in ((t.get("hc") or "").split()
                    if isinstance(t.get("hc"), str) else [])]

        def concat_shape(t):
            import ast
            rec = matrix._t_file_test_record(t, PINNED)
            if not rec:
                return False
            try:
                tree = ast.parse(rec.get("args_src") or "",
                                 mode="eval")
            except SyntaxError:
                return False
            for node in ast.walk(tree):
                if isinstance(node, ast.BinOp) and isinstance(
                        node.op, ast.Add):
                    return True
                if isinstance(node, ast.Name):
                    return True
            return False

        got = frozenset(
            tid for tid in oracle
            if oracle.get(tid) == "PASS"
            and jvm.get(tid) == "FAIL"
            and tid.split(":")[0] in suites
            and tid in CATALOG
            and (resolved(CATALOG[tid]) != catalog_toks(CATALOG[tid])
                 or concat_shape(CATALOG[tid])))
        self.assertEqual(got, CLUSTER,
                         "drift: missing %s extra %s"
                         % (sorted(CLUSTER - got)[:5],
                            sorted(got - CLUSTER)[:5]))

    def test_all_cluster_rows_are_catalogued(self):
        missing = [tid for tid in CLUSTER if tid not in CATALOG]
        self.assertEqual(missing, [])

    def test_file_flags_match_expected(self):
        # Row-by-row: every cluster row's file-wide flags equal the
        # stated suite table (split to tokens by the resolver).
        for tid in sorted(CLUSTER):
            t = CATALOG[tid]
            file_flags, _frags = matrix._t_file_hc_opts(t, PINNED)
            toks = [str(x) for frag in file_flags for x in frag.split()]
            self.assertEqual(toks, EXPECTED_FILE_FLAGS.get(
                t["s"], []), tid)

    def test_fragments_match_expected(self):
        # Rows with static ``+``-concat fragments resolve to the
        # stated fragments; multimod rows with a fully dynamic
        # flag half resolve to None (file flags alone change the
        # argv); every other cluster row's fragments reproduce the
        # catalog line (file flags provide the change).
        for tid, want in EXPECTED_FRAGMENTS.items():
            self.assertIn(tid, CLUSTER, tid)
            _file_flags, frags = matrix._t_file_hc_opts(
                CATALOG[tid], PINNED)
            self.assertIsNotNone(frags, tid)
            toks = [str(x) for frag in frags for x in frag.split()]
            self.assertEqual(toks, want, tid)
        for tid in ("quotes/TH_spliceViewPat:TH_spliceViewPat",
                    "th:TH_lookupName"):
            _file_flags, frags = matrix._t_file_hc_opts(
                CATALOG[tid], PINNED)
            self.assertIsNone(frags, tid)
            self.assertIsNone(CATALOG[tid].get("hc"), tid)
        # Every other cluster row resolves fragments (the parser
        # states the runner flags, statically or as static heads of
        # dynamic concats); the token-level shape test above pins
        # the exact argv change.
        for tid in sorted(CLUSTER):
            if tid in EXPECTED_FRAGMENTS:
                continue
            if tid in ("quotes/TH_spliceViewPat:TH_spliceViewPat",
                       "th:TH_lookupName"):
                continue
            _file_flags, frags = matrix._t_file_hc_opts(
                CATALOG[tid], PINNED)
            self.assertIsNotNone(frags, tid)

    def test_fix_pinned_in_source(self):
        # Regression: the repair stays two general rules -- static
        # fragment/file-flag extraction in the parser, resolution in
        # the matrix, glued -opt handling in the driver.
        parser_src = (SCRIPTS / "testsuite_t_parser.py").read_text(
            encoding="utf-8")
        self.assertIn("_static_str_fragments", parser_src)
        self.assertIn("_file_hc_opt_nodes", parser_src)
        self.assertIn("file_hc_opts", parser_src)
        matrix_src = (SCRIPTS / "run_full_testsuite_matrix.py"
                      ).read_text(encoding="utf-8")
        self.assertIn("_t_file_hc_opts", matrix_src)
        driver_src = (SCRIPTS / "ghc_jvm.py").read_text(
            encoding="utf-8")
        self.assertIn("_OPT_BARE_FLAGS", driver_src)
        self.assertIn("tok not in _OPT_BARE_FLAGS", driver_src)

    def test_fix_mechanism_names_no_test_or_suite(self):
        # The repair is unconditional over the lane: no conditional
        # logic may key off the 205 test stems (or suite segments).
        # Docstrings and comments may cite rows as grounding
        # evidence, so both are blanked before matching. Suites are
        # matched per path segment with word boundaries (a bare
        # substring check would false-positive on English).
        stems = {tid.split(":")[-1] for tid in CLUSTER}
        segments = {seg for tid in CLUSTER
                    for seg in tid.split(":")[0].split("/")}
        for path in (SCRIPTS / "ghc_jvm.py",
                     SCRIPTS / "run_full_testsuite_matrix.py",
                     SCRIPTS / "testsuite_t_parser.py"):
            code = _code_without_docs_or_comments(
                path.read_text(encoding="utf-8"))
            for stem in sorted(stems):
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), code),
                    "%s names cluster test %s" % (path.name, stem))
            for seg in sorted(segments):
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(seg), code),
                    "%s names cluster suite segment %s"
                    % (path.name, seg))


class ArgvFidelityTest(unittest.TestCase):
    """Regression: the fixed JVM-branch argv parses clean."""

    def test_all_cluster_argv_parse_clean(self):
        # Every cluster row's fixed driver argv (way opt +
        # baseline + resolved hc + entry + -c) parses with no
        # refusal: the passthrough + opt + unknown loop accepts
        # every flag shape the fix introduces.
        for tid in sorted(CLUSTER):
            with self.subTest(row=tid):
                t = CATALOG[tid]
                with tempfile.TemporaryDirectory(
                        prefix="w30-26b-argv-") as tmp:
                    stage = Path(tmp) / "stage"
                    stage.mkdir()
                    stage_case(tid, stage)
                    entry = entry_of(t, stage)
                    argv = driver_argv(
                        t, entry,
                        [p for p in stage.iterdir() if p.is_file()])
                    parsed, err = driver_parse(argv)
                    self.assertIsNone(err, "%s refused: %s" % (tid, err))
                    self.assertIn(entry.name, parsed["positionals"],
                                  tid)

    def test_glued_opt_flag_rides_whole(self):
        # Failing-first repro for the glued ``-opt`` gap: before the
        # fix ``-optc-Wno-implicit`` ate the source operand as its
        # value; now the source stays positional and the flag rides
        # in extra whole.
        argv = ["-O0", "-fshow-warning-groups",
                "-XForeignFunctionInterface", "-optc-Wno-implicit",
                "T11983.hs", "-c"]
        rest, extra, _verbose, err = (
            ghc_jvm.extract_frontend_passthrough(list(argv)))
        self.assertIsNone(err, err)
        self.assertIn("T11983.hs", rest)
        self.assertIn("-optc-Wno-implicit", extra)
        self.assertNotIn("T11983.hs", extra)

    def test_bare_opt_flag_still_takes_value(self):
        # The separate spelling keeps consuming its value (no
        # over-correction to lone-ride).
        argv = ["-O0", "-optc", "-O2", "Foo.hs", "-c"]
        rest, extra, _verbose, err = (
            ghc_jvm.extract_frontend_passthrough(list(argv)))
        self.assertIsNone(err, err)
        self.assertEqual(extra, ["-optc", "-O2"])
        self.assertIn("Foo.hs", rest)

    def test_plus_concat_fragments_ride(self):
        # Static halves of ``'<flags> ' + config.<dynamic>``
        # concatenations ride; the dynamic half is dropped, never
        # guessed. Module-level string constants (``dump_simpl_opts``)
        # resolve; platform-conditional names (``sse2_opts``) do not.
        t = CATALOG["arityanal/should_compile:T21755"]
        _file_flags, frags = matrix._t_file_hc_opts(t, PINNED)
        self.assertIsNotNone(frags)
        toks = [str(x) for frag in frags for x in frag.split()]
        self.assertEqual(toks, ["-fno-worker-wrapper"] + _DUMP_SIMPL)
        t4321 = CATALOG["perf/should_run:T4321"]
        _ff, frags4321 = matrix._t_file_hc_opts(t4321, PINNED)
        self.assertIsNotNone(frags4321)
        toks4321 = [str(x) for frag in frags4321 for x in frag.split()]
        self.assertEqual(toks4321, ["-O"])


class LiveReplayTest(unittest.TestCase):
    """Regression: the sampled rows replay green end to end."""

    def _run_lane(self, tid):
        # One row's full cold lane (driver-faithful ``normal`` argv
        # through frontend, validator, ``Main`` and ``LoaderCheck``).
        # Asserts the lane preconditions every policy shares and
        # returns the stage record; golden-vs-refusal policy asserts
        # belong to the caller. Upstream ``testlib`` applies the
        # test's own ``extra_errmsg_normaliser`` before comparing, so
        # the catalog ``em`` filters (triage fields, see
        # ``test_committed_catalog_carries_triage_fields``) ride the
        # golden comparison exactly like the matrix's own
        # ``check_compile_stderr`` call.
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        t = CATALOG[tid]
        tmp = Path(tempfile.mkdtemp(prefix="w30-26b-"))
        try:
            stage = tmp / "stage"
            stage.mkdir()
            stage_case(tid, stage)
            entry = entry_of(t, stage)
            staged = [p for p in stage.iterdir() if p.is_file()]
            argv = driver_argv(t, entry, staged)
            parsed, err = driver_parse(argv)
            self.assertIsNone(err, "%s driver parse refused: %s"
                              % (tid, err))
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
                suite_dir, t["n"], err_text, out,
                filters=t.get("em"))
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
            lrc, ltext = run_loader(jar, java)
            self.assertNotEqual(lrc, "TIMEOUT", "%s loader timeout" % tid)
            self.assertEqual(lrc, 0, "%s LoaderCheck failed: %s"
                             % (tid, ltext[-500:]))
            return {"tid": tid, "out": out, "err": err_text,
                    "verdict": verdict, "detail": detail,
                    "crc": crc, "ctext": ctext}
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @staticmethod
    def _refused(ctext):
        return [ln for ln in ctext.splitlines() if "refused" in ln]

    def _replay(self, tid, expect_refused=0):
        rec = self._run_lane(tid)
        self.assertEqual(rec["verdict"], "PASS",
                         "%s stderr mismatch: %s" % (tid, rec["detail"]))
        refused = self._refused(rec["ctext"])
        self.assertEqual(len(refused), expect_refused,
                         "%s refusals: %s" % (tid, refused[:3]))
        return rec["ctext"]

    def _replay_open(self, tid, expect_refused, invariants,
                     golden, deterministic=True):
        # Open-row lane: the compile lane is faithful but the row
        # stops at a documented out-of-slice boundary (backend
        # admission gap, or a golden unreachable in a compile-only
        # replay). Pins the exact refusal count and requires every
        # refusal line to carry at least one of the invariant
        # substrings (a direct out-of-program reference, or a
        # use-of-refused-binding cascade when admission order puts
        # the use first). Deterministic rows additionally pin the
        # sorted refusal set across a second run; rows whose
        # admission order varies (``CallArity1``) pin the stable
        # count on the second run instead of the set.
        rec = self._run_lane(tid)
        if golden == "pass":
            self.assertEqual(
                rec["verdict"], "PASS",
                "%s stderr mismatch: %s" % (tid, rec["detail"]))
        else:
            self.assertEqual(
                rec["verdict"], "FAIL:STDERR_MISMATCH",
                "%s golden unexpectedly matched: %s"
                % (tid, rec["detail"]))
            self.assertIn(tid.split(":")[1], rec["detail"])
            self.assertEqual(
                rec["out"] + rec["err"], "",
                "%s lane now emits output: %r"
                % (tid, (rec["out"] + rec["err"])[:200]))
        refused = self._refused(rec["ctext"])
        self.assertEqual(len(refused), expect_refused,
                         "%s refusals: %s" % (tid, refused[:5]))
        for ln in refused:
            self.assertTrue(
                not invariants
                or any(inv in ln for inv in invariants),
                "%s refusal carries no invariant %r: %s"
                % (tid, invariants, ln))
        second = self._refused(self._run_lane(tid)["ctext"])
        self.assertEqual(len(second), expect_refused)
        if deterministic:
            self.assertEqual(sorted(refused), sorted(second))

    def test_glued_opt_row_replays_green(self):
        # Failing-first repro for the glued-flag repair: with the
        # old driver the source operand vanished into the flag
        # value; now the full lane runs green.
        self._replay(GLUED_OPT_ROW, expect_refused=0)

    def test_sampled_rows_replay_green(self):
        for tid in SAMPLED_GREEN:
            with self.subTest(row=tid):
                self._replay(tid, expect_refused=0)

    def test_open_rows_stay_loud_and_deterministic(self):
        # The open rows stay open: each stops at its documented
        # boundary (``OPEN_ROWS``) loudly and deterministically --
        # exact refusal count, invariant substrings, golden policy --
        # crash-free, with a LoaderCheck-clean jar for the admitted
        # remainder. Any change in backend admission or lane chatter
        # fails here and prompts re-triage.
        for tid, spec in sorted(OPEN_ROWS.items()):
            with self.subTest(row=tid):
                self._replay_open(tid, spec[0], spec[1], spec[2],
                                  *spec[3:])

    def test_open_ffi_row_refusal_is_loud_and_deterministic(self):
        # The open row stays open: ``T11983`` links a real C source
        # whose two foreign operations have no JVM implementation.
        # ``Main`` refuses both loudly every time, crash-free, with
        # a LoaderCheck-clean jar for the admitted remainder.
        first = self._replay(OPEN_FFI_ROW, expect_refused=2)
        self.assertIn("foreign operation intptr_example", first)
        self.assertIn("foreign operation uintptr_example", first)
        second = self._replay(OPEN_FFI_ROW, expect_refused=2)
        self.assertIn("foreign operation intptr_example", second)
        self.assertEqual(sorted(first.splitlines()),
                         sorted(second.splitlines()))

    def test_sampled_replay_deterministic(self):
        first = self._replay("pmcheck/should_compile:T12957",
                             expect_refused=0)
        second = self._replay("pmcheck/should_compile:T12957",
                              expect_refused=0)
        self.assertEqual(sorted(first.splitlines()),
                         sorted(second.splitlines()))


class PositiveBoundaryTest(unittest.TestCase):
    """Positive (+): valid general, boundary, and real-corpus inputs."""

    def test_oracle_accepts_sampled_rows(self):
        # Pinned GHC 9.14 oracle parity for the repaired argv: the
        # stock compiler accepts the sampled rows compile-only.
        needs_oracle(self)
        for tid in ("ffi/should_compile:T11983",
                    "pmcheck/should_compile:T12957",
                    "arityanal/should_compile:T21755"):
            with self.subTest(row=tid):
                t = CATALOG[tid]
                tmp = Path(tempfile.mkdtemp(prefix="w30-26b-oracle-"))
                try:
                    stage = tmp / "stage"
                    stage.mkdir()
                    stage_case(tid, stage)
                    entry = entry_of(t, stage)
                    staged = [p for p in stage.iterdir() if p.is_file()]
                    argv = driver_argv(t, entry, staged)
                    parsed, err = driver_parse(argv)
                    self.assertIsNone(err, err)
                    positionals = [p for p in parsed["positionals"]
                                   if p != entry.name]
                    rc, _out, err_text = run_oracle_c(
                        [parsed["opt"], *parsed["extra"], entry.name,
                         *positionals], stage)
                    self.assertNotEqual(rc, "TIMEOUT")
                    self.assertEqual(rc, 0, "oracle rejects %s: %s"
                                     % (tid, err_text[-500:]))
                finally:
                    shutil.rmtree(tmp, ignore_errors=True)

    def test_noncatalog_th_module_compiles_end_to_end(self):
        # Boundary generality: a module that names no cluster test,
        # exercising TemplateHaskell through the same file-flag
        # shape, flows through the whole lane.
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-26b-thbound-"))
        try:
            stage = tmp / "stage"
            stage.mkdir()
            (stage / "ThBoundary.hs").write_text(
                TH_BOUNDARY_SRC, encoding="utf-8")
            parsed = {"opt": "-O1", "verbose": False,
                      "extra": list(JVM_BASELINE) + [
                          "-XTemplateHaskell", "-package",
                          "template-haskell"],
                      "positionals": []}
            rc, out, err_text = frontend_run(
                stage, "ThBoundary.hs", parsed)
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
        tmp = Path(tempfile.mkdtemp(prefix="w30-26b-garbage-"))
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
        # emits no jar, and never crashes.
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-26b-corrupt-"))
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
            tid = GLUED_OPT_ROW
            t = CATALOG[tid]
            stage = tmp / "stage"
            stage.mkdir()
            stage_case(tid, stage)
            entry = entry_of(t, stage)
            staged = [p for p in stage.iterdir() if p.is_file()]
            argv = driver_argv(t, entry, staged)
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

    def test_no_test_name_special_casing_in_scripts(self):
        # Negative: the lanes the fix rides name no cluster test
        # either -- the repair is the data rule, never a per-test
        # branch.
        for path in (SCRIPTS / "ghc_jvm.py",
                     SCRIPTS / "run_full_testsuite_matrix.py",
                     SCRIPTS / "testsuite_t_parser.py"):
            text = path.read_text(encoding="utf-8")
            code = _code_without_docs_or_comments(text)
            for tid in sorted(CLUSTER):
                stem = tid.split(":")[-1]
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), code),
                    "%s names cluster test %s" % (path.name, stem))


if __name__ == "__main__":
    unittest.main()
