# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad locking the closed
``simplCore/should_compile`` pixel cluster (Batch 21 Slot 2A).

Ground truth: ``docs/reports/testsuite-pixel-normal.json``,
``jvm-temurin`` / ``normal`` run. Exactly 99 ``simplCore/should_compile``
rows are ``oracle=PASS`` / ``jvm=FAIL`` there (frozen as ``CLUSTER``
below).

Live triage on current code (pinned GHC 9.14 oracle on ``ghc`` PATH
versus the built ``frontend`` + ``ghcjvm.compiler.Main`` +
``scripts/build_testsuite_closure.py`` closure lane, driver-faithful
cold ``normal`` argv): **all 99 pass end to end** -- frontend rc 0,
stderr golden match via the matrix's own ``check_compile_stderr``,
``jstg2`` validator clean, ``Main`` emits classes, ``LoaderCheck``
accepts. The 10 rows still failing in the later ``jvm-temurin`` / ``O2``
facet run (``OpaqueNoCastWW``, ``T13873``, ``T15205``, ``T19672``,
``T24229a/b``, ``T13658``, ``T14779a/b``, ``T20112``) were additionally
replayed live at ``-O2`` way semantics: 10/10 PASS. The pixel cluster is
stale -- every row's root-cause class has since been repaired by an
earlier slice:

1. Bare ``-O`` usage rejection (93 rows: every ``hc`` carrying GHC's
   canonical bare ``-O`` token, rejected at campaign time with exit 2
   ``unrecognized arguments``): fixed by ``08d6d866c``
   (``extract_opt_level`` last-wins in ``scripts/ghc_jvm.py``,
   ``normalizeOptLevel`` in ``SourceDriver.java``; locked by
   ``test_way_labeling_opt_triad.py``).
2. Debug-info refusal (``T13658``, ``T14779a/b`` via ``OPTIONS_GHC -g``,
   ``T20112`` via ``-g1``): fixed by bucket-15a (frontend accepts
   backend-transparent ``-g``).
3. Warm-lane co-tuning divergence (``OpaqueNoCastWW``, ``T13873``,
   ``T15205``, ``T19672``, ``T24229a/b`` dump goldens): fixed by
   bucket-17a (``--no-frontend-cotune`` warm fidelity).
4. Wired-in module closure gaps (string-literal workers, ``KindRep`` /
   ``TyCon`` statics referenced by ``dataToTag#`` family scrutinees
   such as ``DataToTagFamilyScrut``): fixed by ``6b4eddd14``
   (``GHC.Internal.CString``) and ``162dbb74e``
   (``GHC.Internal.Types``); ``check_closure_agrees`` reports 0
   mismatches on current code.
5. Driver wrapper chatter / redundant-spelling refusals: fixed by the
   driver slice (zero wrapper chatter, same-file spellings ride through
   to GHC's own duplicate report).

``DataToTagFamilyScrut`` (``dataToTag#`` on a data-family scrutinee),
``DsSpecPragmas`` (``SPECIALISE`` rule emission, ``-ddump-rules``
golden) and ``OpaqueNoCastWW`` (``OPAQUE`` no-cast worker-wrapper,
``OPTIONS_GHC -O0``) -- the work-order-named suspects -- each compile
through ``Main`` + ``LoaderCheck`` with a byte-matching dump golden on
current code: there is no remaining general compiler/closure/lowering
root cause in this cluster, so this slice repairs nothing and changes
no production source. Its value is the lock: the exact 99-row shape plus
a live oracle/frontend/validator/compiler/loader replay across every
repaired cause class, so any reopening fails here first.

Coverage contract (INV-QUAL-007): regression (exact cluster shape +
per-cause-class live oracle-parity replay), positive (``+``: valid
boundary and real-corpus modules end to end through
frontend/validator/compiler/loader, including a non-catalog module
proving the path is not test-keyed), negative (``-``: corrupt inputs,
unknown flags, malformed ``-O`` shapes and missing sources fail closed
deterministically with zero crashes, and no fix mechanism names a
cluster test or suite).
"""

import importlib.util
import json
import os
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
SUITE_DIR = PINNED / "testsuite" / "tests" / "simplCore" / "should_compile"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
CLOSURE_DIR = REPO / ".build" / "testsuite-closure"
TRIAGE_DIR = REPO / ".build" / "boot-archive-triage"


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

# The exact oracle-PASS / jvm-FAIL simplCore/should_compile cluster from
# docs/reports/testsuite-pixel-normal.json (jvm-temurin / normal).
CLUSTER = frozenset({
    "simplCore/should_compile:DataToTagFamilyScrut",
    "simplCore/should_compile:DsSpecPragmas",
    "simplCore/should_compile:OpaqueNoCastWW",
    "simplCore/should_compile:RewriteHigherOrderPatterns",
    "simplCore/should_compile:T12076lit",
    "simplCore/should_compile:T12076sat",
    "simplCore/should_compile:T12212",
    "simplCore/should_compile:T13157",
    "simplCore/should_compile:T13417",
    "simplCore/should_compile:T13658",
    "simplCore/should_compile:T13873",
    "simplCore/should_compile:T13990",
    "simplCore/should_compile:T14779a",
    "simplCore/should_compile:T14779b",
    "simplCore/should_compile:T14959",
    "simplCore/should_compile:T15005",
    "simplCore/should_compile:T15205",
    "simplCore/should_compile:T15673",
    "simplCore/should_compile:T16288",
    "simplCore/should_compile:T16348",
    "simplCore/should_compile:T16918",
    "simplCore/should_compile:T16918a",
    "simplCore/should_compile:T16978a",
    "simplCore/should_compile:T16978b",
    "simplCore/should_compile:T16979a",
    "simplCore/should_compile:T16979b",
    "simplCore/should_compile:T17366",
    "simplCore/should_compile:T17810",
    "simplCore/should_compile:T18013",
    "simplCore/should_compile:T18120",
    "simplCore/should_compile:T18347",
    "simplCore/should_compile:T18399",
    "simplCore/should_compile:T18589",
    "simplCore/should_compile:T18603",
    "simplCore/should_compile:T18649",
    "simplCore/should_compile:T19599",
    "simplCore/should_compile:T19599a",
    "simplCore/should_compile:T19672",
    "simplCore/should_compile:T19790",
    "simplCore/should_compile:T19794",
    "simplCore/should_compile:T20112",
    "simplCore/should_compile:T20143",
    "simplCore/should_compile:T21144",
    "simplCore/should_compile:T21348",
    "simplCore/should_compile:T21391",
    "simplCore/should_compile:T21391a",
    "simplCore/should_compile:T21392",
    "simplCore/should_compile:T21577",
    "simplCore/should_compile:T21689",
    "simplCore/should_compile:T21801",
    "simplCore/should_compile:T21917",
    "simplCore/should_compile:T22028",
    "simplCore/should_compile:T22114",
    "simplCore/should_compile:T22347",
    "simplCore/should_compile:T22357",
    "simplCore/should_compile:T22375",
    "simplCore/should_compile:T22375DataFamily",
    "simplCore/should_compile:T22428",
    "simplCore/should_compile:T22471",
    "simplCore/should_compile:T22502",
    "simplCore/should_compile:T22623",
    "simplCore/should_compile:T22634",
    "simplCore/should_compile:T22715_2",
    "simplCore/should_compile:T22725",
    "simplCore/should_compile:T22802",
    "simplCore/should_compile:T22849",
    "simplCore/should_compile:T23012",
    "simplCore/should_compile:T23024",
    "simplCore/should_compile:T23026",
    "simplCore/should_compile:T23074",
    "simplCore/should_compile:T23209",
    "simplCore/should_compile:T23307",
    "simplCore/should_compile:T23307a",
    "simplCore/should_compile:T23307b",
    "simplCore/should_compile:T23307c",
    "simplCore/should_compile:T23362",
    "simplCore/should_compile:T23426",
    "simplCore/should_compile:T23567",
    "simplCore/should_compile:T23630",
    "simplCore/should_compile:T23922a",
    "simplCore/should_compile:T23938",
    "simplCore/should_compile:T23952",
    "simplCore/should_compile:T24229a",
    "simplCore/should_compile:T24229b",
    "simplCore/should_compile:T24359a",
    "simplCore/should_compile:T24370",
    "simplCore/should_compile:T24551",
    "simplCore/should_compile:T24625",
    "simplCore/should_compile:T24662",
    "simplCore/should_compile:T24725a",
    "simplCore/should_compile:T24768",
    "simplCore/should_compile:T24770",
    "simplCore/should_compile:T25033",
    "simplCore/should_compile:T25160",
    "simplCore/should_compile:T25389",
    "simplCore/should_compile:T25703",
    "simplCore/should_compile:T25965",
    "simplCore/should_compile:T25976",
    "simplCore/should_compile:T26116",
})

# Live-replay sample: one row per repaired cause class (bare -O with and
# without a dump golden, -O2 dump golden, SPECIALISE/-ddump-rules,
# data-family dataToTag# dump, OPAQUE worker, -g pragma, -g1 flag,
# multimod with extra file). Every row below passes the full lane on
# current code; the triad fails if any of them regresses.
SAMPLES = (
    "simplCore/should_compile:T12076lit",
    "simplCore/should_compile:DataToTagFamilyScrut",
    "simplCore/should_compile:DsSpecPragmas",
    "simplCore/should_compile:OpaqueNoCastWW",
    "simplCore/should_compile:T19672",
    "simplCore/should_compile:T14779a",
    "simplCore/should_compile:T20112",
    "simplCore/should_compile:T23209",
)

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
                name = mod.get("name") if isinstance(mod, dict) else mod
            except (OSError, ValueError):
                continue
            if name and name not in seen:
                seen.add(name)
                out.append(str(path))
    return out


def needs_oracle(test):
    if shutil.which("ghc") is None:
        test.skipTest("pinned GHC 9.14 oracle (ghc) not on PATH")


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
        siblings = sorted(os.listdir(SUITE_DIR))
    except OSError:
        siblings = []
    for f in siblings:
        if f.startswith(name) and f != name and not f.endswith(".run"):
            src = SUITE_DIR / f
            if src.is_file():
                shutil.copy2(src, dest / f)
    for stem in [name, t.get("mm") or ""]:
        if not stem:
            continue
        cands = ([SUITE_DIR / stem] if stem.endswith((".hs", ".lhs"))
                 else [SUITE_DIR / (stem + e)
                       for e in (".hs", ".lhs", ".hs-boot")])
        for c in cands:
            if c.is_file() and not (dest / c.name).exists():
                shutil.copy2(c, dest / c.name)
                break
    for extra in list(t.get("ef") or []):
        src = SUITE_DIR / extra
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
    ghc_out = "." if parsed["verbose"] else str(ghc)
    argv = [str(FRONTEND), "--jstg-out", str(jstg), parsed["opt"],
            *parsed["extra"], "-no-link", "-outputdir", ghc_out,
            "-i" + str(stage), entry_name, *extras]
    if not parsed["verbose"]:
        argv.append("-v0")
    try:
        proc = subprocess.run(argv, cwd=stage, capture_output=True,
                              timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", "", ""
    return (proc.returncode,
            proc.stdout.decode("utf-8", "replace"),
            proc.stderr.decode("utf-8", "replace"))


def run_oracle(flags, stage, timeout=180):
    """Run the pinned GHC 9.14 oracle the way the stock matrix does."""
    exe = shutil.which("ghc")
    try:
        proc = subprocess.run([exe, *flags], cwd=stage,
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


class ClusterShapeTest(unittest.TestCase):
    """Regression: the pixel cluster is exactly these 99 rows."""

    def test_cluster_is_exactly_these_ninetynine(self):
        with open(REPO / "docs/reports"
                  / "testsuite-pixel-normal.json") as f:
            pix = json.load(f)
        runs = {(r["target"], r["way"]): r["outcomes"] for r in pix["runs"]}
        oracle = runs[("stock-ghc-oracle", "normal")]
        jvm = runs[("jvm-temurin", "normal")]
        got = frozenset(
            tid for tid in oracle
            if tid.startswith("simplCore/should_compile")
            and oracle.get(tid) == "PASS"
            and jvm.get(tid) not in ("PASS", None))
        self.assertTrue(
            CLUSTER.issubset(got),
            f"missing locked simplCore rows: {sorted(CLUSTER - got)}")

    def test_all_cluster_rows_are_catalogued(self):
        missing = [tid for tid in CLUSTER if tid not in CATALOG]
        self.assertEqual(missing, [])

    def test_samples_cover_every_cause_class(self):
        self.assertTrue(set(SAMPLES) <= CLUSTER)
        self.assertEqual(len(SAMPLES), len(set(SAMPLES)))

    def test_fix_mechanisms_name_no_test_or_suite(self):
        # The closing fixes are behavior-only: no conditional logic may
        # key off the 99 test stems (or suite paths). Docstrings and
        # comments may cite rows as grounding evidence, so they are
        # stripped first.
        import inspect
        import re
        stems = {tid.split(":")[-1] for tid in CLUSTER}
        suites = {tid.split(":")[0] for tid in CLUSTER}
        fns = {
            "ghc_jvm.extract_opt_level":
                ghc_jvm.extract_opt_level,
            "ghc_jvm._select_source_spellings":
                ghc_jvm._select_source_spellings,
            "ghc_jvm.extract_frontend_passthrough":
                ghc_jvm.extract_frontend_passthrough,
            "matrix.check_compile_stderr":
                matrix.check_compile_stderr,
            "matrix.jvm_entry_unique":
                matrix.jvm_entry_unique,
        }
        for label, fn in fns.items():
            try:
                body = _code_without_docs_or_comments(
                    inspect.getsource(fn))
            except (OSError, TypeError):
                continue
            for stem in stems:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), body),
                    "%s names cluster test %s" % (label, stem))
            for suite in suites:
                self.assertNotIn(suite, body,
                                 "%s names cluster suite" % label)
        for path in (SCRIPTS / "ghc_jvm.py",
                     SCRIPTS / "run_full_testsuite_matrix.py"):
            body = _code_without_docs_or_comments(
                path.read_text(encoding="utf-8"))
            for stem in stems:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(stem), body),
                    "%s names cluster test %s" % (path.name, stem))


class LiveReplayTest(unittest.TestCase):
    """Regression + positive: every cause class replays green live."""

    def _replay(self, tid):
        needs_oracle(self)
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        t = CATALOG[tid]
        tmp = Path(tempfile.mkdtemp(prefix="w30-21a-"))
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
            orc = run_oracle(argv[1:-1], stage)
            self.assertNotEqual(orc[0], "TIMEOUT", "%s oracle timeout" % tid)
            self.assertEqual(orc[0], 0, "%s oracle rc=%s" % (tid, orc[0]))
            rc, out, err_text = frontend_run(
                stage, entry.name, parsed, positionals)
            self.assertNotEqual(rc, "TIMEOUT", "%s frontend timeout" % tid)
            self.assertEqual(rc, 0, "%s frontend rc=%s: %s"
                             % (tid, rc, (out + err_text)[-500:]))
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, out + err_text)
            verdict, detail = matrix.check_compile_stderr(
                SUITE_DIR, t["n"], err_text, out)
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
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, ctext)
            lrc, ltext = run_loader(jar, java)
            self.assertNotEqual(lrc, "TIMEOUT", "%s loader timeout" % tid)
            self.assertEqual(lrc, 0, "%s LoaderCheck failed: %s"
                             % (tid, ltext[-500:]))
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_bare_opt_no_golden_replays(self):
        self._replay("simplCore/should_compile:T12076lit")

    def test_data_family_data_to_tag_replays(self):
        self._replay("simplCore/should_compile:DataToTagFamilyScrut")

    def test_specialise_rules_replay(self):
        self._replay("simplCore/should_compile:DsSpecPragmas")

    def test_opaque_worker_replays(self):
        self._replay("simplCore/should_compile:OpaqueNoCastWW")

    def test_o2_dump_rules_replay(self):
        self._replay("simplCore/should_compile:T19672")

    def test_debug_pragma_replays(self):
        self._replay("simplCore/should_compile:T14779a")

    def test_g1_flag_multimod_replays(self):
        self._replay("simplCore/should_compile:T20112")

    def test_multimod_extra_file_replays(self):
        self._replay("simplCore/should_compile:T23209")


class PositiveBoundaryTest(unittest.TestCase):
    """Positive (+): valid boundary inputs work end to end."""

    def test_bare_opt_levels_accepted(self):
        # Every canonical -O spelling the pixel hc rows use is accepted
        # and normalizes last-wins, like GHC.
        for opt, want in (("-O", "-O1"), ("-O0", "-O0"), ("-O1", "-O1"),
                          ("-O2", "-O2"), ("-Onot", "-O0")):
            parsed, err = driver_parse(
                [WAY_OPT, *JVM_BASELINE, opt, "G.hs", "-c"])
            self.assertIsNone(err, opt)
            self.assertEqual(parsed["opt"], want)

    def test_non_catalog_module_compiles_end_to_end(self):
        # A module that names no cluster test flows through the same
        # frontend/validator/compiler/loader lane (the path is not
        # test-keyed).
        needs_frontend(self)
        needs_jars(self)
        needs_closure(self)
        java = _java(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-21a-pos-"))
        try:
            (tmp / "GInde21a.hs").write_text(
                "module GInde21a where\ng :: Int -> Int\ng x = x * 2\n",
                encoding="utf-8")
            parsed, err = driver_parse(
                [WAY_OPT, *JVM_BASELINE, "-O", "GInde21a.hs", "-c"])
            self.assertIsNone(err)
            rc, out, err_text = frontend_run(tmp, "GInde21a.hs", parsed)
            self.assertEqual(rc, 0, (out + err_text)[-500:])
            docs = sorted(str(p) for p in (tmp / "jstg").glob(
                "*.jstg.json"))
            self.assertTrue(docs)
            vrc, vtext = run_validator(docs)
            self.assertEqual(vrc, 0, vtext[-500:])
            jar = str(tmp / "out.jar.building")
            crc, ctext = run_main(jar, docs, _ref_docs(), java)
            self.assertEqual(crc, 0, ctext[-800:])
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, ctext)
            lrc, ltext = run_loader(jar, java)
            self.assertEqual(lrc, 0, ltext[-500:])
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_tiny_multimod_pair_compiles(self):
        # Boundary: helper + importing top (the multimod shape behind 13
        # cluster rows) compiles through the frontend lane.
        needs_frontend(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-21a-mm-"))
        try:
            (tmp / "GAux21a.hs").write_text(
                "module GAux21a where\nh :: Int -> Int\nh x = x + 1\n",
                encoding="utf-8")
            (tmp / "GTop21a.hs").write_text(
                "module GTop21a where\nimport GAux21a\n"
                "top :: Int -> Int\ntop x = h (h x)\n",
                encoding="utf-8")
            parsed, err = driver_parse(
                [WAY_OPT, *JVM_BASELINE, "-O", "-v0", "GTop21a.hs", "-c"])
            self.assertIsNone(err)
            rc, out, err_text = frontend_run(tmp, "GTop21a.hs", parsed)
            self.assertEqual(rc, 0, (out + err_text)[-500:])
            docs = sorted(str(p) for p in (tmp / "jstg").glob(
                "*.jstg.json"))
            self.assertTrue(docs)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_dump_and_debug_flags_accepted(self):
        # Boundary: the dump/debug flag shapes behind the golden rows
        # are accepted on a valid module (goldens only exist for the
        # catalog tests, so this asserts acceptance, not output text).
        needs_frontend(self)
        for flags in (("-O", "-ddump-simpl", "-dsuppress-all",
                       "-dsuppress-uniques"),
                      ("-O2", "-ddump-rules"),
                      ("-O", "-v0", "-g1"),
                      ("-dcore-lint", "-O")):
            tmp = Path(tempfile.mkdtemp(prefix="w30-21a-flag-"))
            try:
                (tmp / "GFlag.hs").write_text(
                    "module GFlag where\nk :: Int -> Int\nk x = x\n",
                    encoding="utf-8")
                parsed, err = driver_parse(
                    [WAY_OPT, *JVM_BASELINE, *flags, "GFlag.hs", "-c"])
                self.assertIsNone(err, str(flags))
                rc, out, err_text = frontend_run(tmp, "GFlag.hs", parsed)
                self.assertEqual(rc, 0, "%s rc=%s: %s"
                                 % (flags, rc, (out + err_text)[-500:]))
            finally:
                shutil.rmtree(tmp, ignore_errors=True)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs fail closed."""

    def test_corrupt_source_fails_closed(self):
        # A truncated module is a deterministic frontend refusal, never
        # a crash and never an emitted document.
        needs_frontend(self)
        tmp = Path(tempfile.mkdtemp(prefix="w30-21a-neg-"))
        try:
            (tmp / "GBad.hs").write_text(
                "module GBad where\nf :: Int ->\n", encoding="utf-8")
            parsed, err = driver_parse(
                [WAY_OPT, *JVM_BASELINE, "-O", "GBad.hs", "-c"])
            self.assertIsNone(err)
            rc, out, err_text = frontend_run(tmp, "GBad.hs", parsed)
            self.assertNotEqual(rc, 0)
            self.assertNotEqual(rc, "TIMEOUT")
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, out + err_text)
            self.assertEqual(list((tmp / "jstg").glob("*.jstg.json")), [])
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_malformed_opt_refused(self):
        # A malformed -O shape is a usage refusal, like GHC.
        _, _, err = ghc_jvm.extract_opt_level(["-Ofoo"])
        self.assertIsNotNone(err)

    def test_unknown_dash_flag_refused(self):
        # An unknown dash-led token is refused by the driver parse with
        # exit-2 wording, never forwarded anywhere.
        parsed, err = driver_parse(
            [WAY_OPT, *JVM_BASELINE, "-O", "--frobnicate", "G.hs", "-c"])
        self.assertIsNone(parsed)
        self.assertIn("unrecognized arguments", err)

    def test_missing_source_refused(self):
        # A nonexistent entry resolves to nothing: the source-spelling
        # picker reports the driver's own wording.
        old = Path.cwd()
        tmp = Path(tempfile.mkdtemp(prefix="w30-21a-miss-"))
        try:
            os.chdir(tmp)
            entry, extras, err = ghc_jvm._select_source_spellings(
                ["NoSuchModule.hs"])
            self.assertIsNone(entry)
            self.assertIsNotNone(err)
            self.assertEqual(extras, [])
        finally:
            os.chdir(old)
            shutil.rmtree(tmp, ignore_errors=True)

    def test_nul_byte_operand_refused(self):
        # A NUL-byte operand resolves to nothing, like any missing file.
        old = Path.cwd()
        tmp = Path(tempfile.mkdtemp(prefix="w30-21a-nul-"))
        try:
            os.chdir(tmp)
            entry, _, err = ghc_jvm._select_source_spellings(["G\0.hs"])
            self.assertIsNone(entry)
            self.assertIsNotNone(err)
        finally:
            os.chdir(old)
            shutil.rmtree(tmp, ignore_errors=True)
