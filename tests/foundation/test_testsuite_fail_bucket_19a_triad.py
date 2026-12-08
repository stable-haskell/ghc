# SPDX-License-Identifier: Apache-2.0
"""Batch 19 Slot 2A: `driver` Pixel Matrix FAIL cluster (oracle-PASS / JVM-FAIL).

Ground truth: ``docs/reports/testsuite-pixel-normal.json``,
``jvm-temurin`` / ``normal`` run. Exactly these 20 ``driver/*`` rows
are ``oracle=PASS`` / ``jvm=FAIL``::

    driver:MultiRootsErr
    driver/T12062:T12062
    driver/T20030/test2:T20030_test2
    driver/should_fail:T10895
    driver/should_fail:T11789a
    driver/should_fail:T11789b
    driver:T11429a
    driver:T11429c
    driver:T12056a
    driver:T12056b
    driver:T12056c
    driver:T12625
    driver:T12752pass
    driver:T18369
    driver:T22048
    driver:T7130
    driver:T8101
    driver:inline-check
    driver:json2
    driver:json_dump

Live triage (pinned GHC 9.14 oracle on ``ghc`` PATH versus
``scripts/ghc_testsuite_compiler_adapter.py``, ``scripts/ghc_jvm.py``,
``frontend/app/Main.hs``, and ``jvm/.../SourceDriver.java``) shows the
failing cluster is three general, test-name-free driver/frontend
capability gaps plus already-repaired parity both lanes now hold:

1. Verbose wrapper chatter: the frontend printed a
   ``ghc-jvm-frontend: wrote N documents`` stderr summary plus the
   drivers printed their own ``Compiling`` / ``Linking`` lines, and the
   GHC ``-outputdir`` was an absolute owned scratch dir -- so every
   verbose golden (``driver:T20030/test2``: GHC's own ``[i of n]``
   progress with relative object paths) mismatched. Fixed: zero wrapper
   chatter in every mode (GHC's own progress is the only verbose
   output) and a verbosity-dependent ``-outputdir`` (quiet keeps the
   owned scratch where rendering is invisible; verbose uses the
   invocation directory itself, exactly like ``ghc --make``).
2. Redundant same-file source spellings (``ghc A.hs A``): both drivers
   refused the second positional with exit 2, and the matrix harness
   stripped the ``hc``-named entry duplicate for every lane -- so
   ``driver:MultiRootsErr`` could never reproduce stock ``GHC-29235``.
   Fixed: the drivers resolve every positional (GHC-style stem
   guessing), forward all spellings resolving to the single entry file,
   and keep refusing distinct files; the harness keeps entry dups for
   compile lanes (which never link) and keeps stripping them for link
   lanes (false duplicate-main protection). No test or suite names
   condition any of it.
3. Already-green parity the triad locks: every other row's frontend
   stage already matches the oracle (rc plus golden stderr) on current
   code -- repaired by earlier slices (``-j0``/``-v1``/``-rtsopts=``
   forwarding, ``ghc:``-identical diagnostics, ``-fno-code``
   typecheck-only). The triad replays them so a regression fails here.
   ``driver/should_fail:T10895`` documents the one out-of-profile row:
   stock ``ghc -c -o`` succeeds exactly like our ``-c`` lane (parity
   holds); the golden's link-phase ``GHC-95379`` (``--make -o``
   without ``Main``) is unreachable from ``-c`` semantics on either
   lane, so it stays a known harness-mapping limitation.

The ``scripts/ghc_testsuite_compiler_adapter.py`` initial profile is
deliberately out of scope: its exact-spelling refusals (``-c``,
multi-source, ``-Werror=compat``, ``-rtsopts``, ``-package``) are
pinned by ``tests/e2e/test_ghc_testsuite_compiler_adapter.py`` and
unchanged by this slice; the pixel matrix exercises the driver route.

Coverage contract (INV-QUAL-007): regression (exact cluster shape +
per-row oracle-parity replay), positive (valid boundary inputs work
end to end through frontend/validator/compiler/loader), negative
(corrupt inputs, unknown flags, distinct second sources fail closed
with exit 2+ and zero wrapper framing).
"""

import argparse
import importlib.util
import io
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import contextmanager, redirect_stderr, redirect_stdout
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN = PINNED / "testsuite" / "tests" / "driver"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, REPO / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")
ghc_jvm = _load("ghc_jvm")

with open(REPO / "docs/testing" / "testsuite-catalog.json") as _cat:
    CATALOG = {t["id"]: t for t in json.load(_cat)["tests"]}

# The exact oracle-PASS / jvm-FAIL driver cluster from
# docs/reports/testsuite-pixel-normal.json (jvm-temurin / normal).
CLUSTER = frozenset({
    "driver:MultiRootsErr",
    "driver/T12062:T12062",
    "driver/T20030/test2:T20030_test2",
    "driver/should_fail:T10895",
    "driver/should_fail:T11789a",
    "driver/should_fail:T11789b",
    "driver:T11429a",
    "driver:T11429c",
    "driver:T12056a",
    "driver:T12056b",
    "driver:T12056c",
    "driver:T12625",
    "driver:T12752pass",
    "driver:T18369",
    "driver:T22048",
    "driver:T7130",
    "driver:T8101",
    "driver:inline-check",
    "driver:json2",
    "driver:json_dump",
})

# driver/* oracle-PASS / jvm-FAIL rows whose runner expects failure.
COMPILE_FAIL_ROWS = frozenset({
    "driver:MultiRootsErr",
    "driver/T12062:T12062",
    "driver/should_fail:T10895",
    "driver/should_fail:T11789a",
    "driver/should_fail:T11789b",
    "driver:T12625",
    "driver:T7130",
    "driver:T11429c",
    "driver:json_dump",
})

CRASH_MARKERS = ("Uncaught exception", "HasCallStack", "Traceback",
                 "failed: frontend exited", "--- stderr ---")


def needs_oracle(test):
    if shutil.which("ghc") is None:
        test.skipTest("pinned GHC 9.14 oracle (ghc) not on PATH")


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_jars(test):
    if not (COMPILER_JAR.is_file() and RTS_JAR.is_file()):
        test.skipTest("compiled JVM jars missing (make compiler-build-fast)")


def suite_dir_of(tid):
    parts = tid.split(":")[0].split("/")
    return PIN if len(parts) == 1 else PINNED / "testsuite" / "tests" / "/".join(parts)


def stage_case(tid, dest):
    """Stage a catalog case the way the matrix does (siblings + ef)."""
    t = CATALOG[tid]
    name, dest = t.get("n"), Path(dest)
    sd = suite_dir_of(tid)
    staged = []
    try:
        siblings = sorted(os.listdir(sd))
    except OSError:
        siblings = []
    for f in siblings:
        if f.startswith(name) and f != name and not f.endswith(".run"):
            src = sd / f
            if src.is_file():
                shutil.copy2(src, dest / f)
                staged.append(dest / f)
    for stem in [name, t.get("mm") or ""]:
        if not stem:
            continue
        cands = ([sd / stem] if stem.endswith((".hs", ".lhs"))
                 else [sd / (stem + e) for e in (".hs", ".lhs", ".hs-boot")])
        for c in cands:
            if c.is_file() and (dest / c.name) not in staged:
                shutil.copy2(c, dest / c.name)
                staged.append(dest / c.name)
                break
    for extra in list(t.get("ef") or []):
        src = sd / extra
        if src.is_file() and (dest / src.name) not in staged:
            shutil.copy2(src, dest / src.name)
            staged.append(dest / src.name)
    return t, staged


def entry_of(t, staged):
    top = t.get("mm") or ""
    for p in staged:
        if top and (p.name == top or p.stem == top or p.stem == Path(top).stem):
            return p
    for p in staged:
        if p.stem == t.get("n") or p.name == t.get("n"):
            return p
    return next(p for p in staged if p.suffix in (".hs", ".lhs"))


def matrix_driver_argv(t, entry):
    """The exact JVM-branch driver argv the matrix builds for one case."""
    hc = (t.get("hc") or "").split()
    hc_unique = matrix.jvm_entry_unique(hc, entry, [], False)
    return (["-O0"] + list(matrix.JVM_BASELINE_FLAGS)
            + hc_unique + [entry.name, "-c"])


# Flags taking a separate value in executable_command's argparse: the
# value is skipped along with the flag, exactly like parse_known_args.
_VALUE_FLAGS = frozenset({
    "-o", "--output", "--home", "--timeout", "--bundle", "--entry",
    "--args", "--expected", "--t1-encoder-bin", "--plan-encoder-bin",
    "--plan-method-name", "--worker-lowering", "--plan-lowering"})
_BARE_FLAGS = frozenset({
    "-c", "-fno-link", "-v", "--verbose", "-O0", "-O1", "-O2",
    "--prune-metadata", "--timings", "--version", "--help",
    "--frontend-cotune", "--no-frontend-cotune", "--pkg-cas-dir",
    "-O", "-Onot"})


def driver_parse(argv):
    """The executable_command parse: passthrough + opt + unknown loop."""
    rest, extra, verbose, perr = ghc_jvm.extract_frontend_passthrough(list(argv))
    if perr is not None:
        return None, f"passthrough refused: {perr}"
    rest, opt, oerr = ghc_jvm.extract_opt_level(rest)
    if oerr is not None:
        return None, f"opt refused: {oerr}"
    positionals = []
    skip_next = False
    for tok in rest:
        if skip_next:
            skip_next = False
            continue
        if tok in _VALUE_FLAGS:
            skip_next = True
            continue
        if tok in _BARE_FLAGS:
            continue
        if tok.startswith("-"):
            if tok[:2] in ("-d", "-f", "-W", "-X"):
                extra.append(tok)
                continue
            return None, f"unrecognized arguments: {tok}"
        positionals.append(tok)
    entry, extras, serr = ghc_jvm._select_source_spellings(positionals)
    if serr is not None:
        return None, serr
    return {"opt": opt or "-O1", "verbose": verbose, "extra": extra,
            "entry": entry, "extras": extras}, None


def parse_in_stage(t, entry, stage):
    """Driver-faithful parse with the stage as invocation directory.

    Source-spelling resolution (GHC-style stem guessing) runs against
    the driver's invocation cwd, which the matrix sets to the staged
    case directory -- so the parse must too. Without this the
    single-file entry never resolves and every replay refuses.
    """
    old = Path.cwd()
    try:
        os.chdir(stage)
        return driver_parse(matrix_driver_argv(t, entry))
    finally:
        os.chdir(old)


def frontend_run(stage, entry_name, parsed, timeout=300):
    """Run the compiled frontend exactly like the driver builds it."""
    jstg, ghc = stage / "jstg", stage / "ghc"
    jstg.mkdir(exist_ok=True)
    ghc_out = "." if parsed["verbose"] else str(ghc)
    argv = [str(FRONTEND), "--jstg-out", str(jstg), parsed["opt"],
            *parsed["extra"], "-no-link", "-outputdir", ghc_out,
            "-i" + str(stage), entry_name, *parsed["extras"]]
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


def run_oracle(flags, stage, timeout=300):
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


def run_frontend(flags, stage, timeout=300):
    try:
        proc = subprocess.run([str(FRONTEND), *flags], cwd=stage,
                              capture_output=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        return "TIMEOUT", "", ""
    return (proc.returncode,
            proc.stdout.decode("utf-8", "replace"),
            proc.stderr.decode("utf-8", "replace"))


def dup_stem(entry):
    return entry.stem if entry.suffix else entry.name


def _code_without_docs_or_comments(source):
    """Strip docstrings/comments so grounding citations don't count.

    The no-special-casing gate targets conditional logic keyed off
    test names, not prose: docstrings and ``#`` comments may cite rows
    as grounding evidence (the module docstring says so explicitly),
    so both are blanked before matching. ``tokenize`` blanking keeps
    line numbers stable for failure messages.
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


def java_home():
    jh = os.environ.get("JAVA_HOME")
    if jh:
        return jh
    return str(Path(java_exe()).resolve().parents[1])


def java_exe():
    exe = shutil.which("java")
    if exe is None:
        raise unittest.SkipTest("java not on PATH")
    return exe


def make_fake_home(home):
    """Assemble a minimal install tree pointing at checkout artifacts.

    Enough for ``executable_command`` failure-path lanes (frontend
    failure returns before validation/compilation): real frontend
    binary, real jars, a sha-valid single-doc bootlib index (never
    parsed on the failure path), and the validator records the driver
    pre-validates.
    """
    home = Path(home)
    lib = home / "libexec" / "ghc-jvm"
    share = home / "share" / "ghc-jvm"
    (lib / "frontend" / "bin").mkdir(parents=True)
    (lib / "jvm").mkdir(parents=True)
    (lib / "deps").mkdir(parents=True)
    (lib / "jvm" / "rts").mkdir(parents=True)
    (lib / "native").mkdir(parents=True)
    (lib / "licenses").mkdir(parents=True)
    (lib / "jstg2").mkdir(parents=True)
    (lib / "schemas").mkdir(parents=True)
    os.symlink(FRONTEND, lib / "frontend" / "bin" / "ghc-jvm-frontend")
    os.symlink(COMPILER_JAR, lib / "jvm" / "ghc-jvm-compiler.jar")
    os.symlink(RTS_JAR, lib / "jvm" / "ghc-jvm-rts.jar")
    os.symlink(BCPROV, lib / "deps" / "bcprov-jdk18on-1.83.jar")
    (lib / "validator-pythonpath.txt").write_text("")
    os.symlink(REPO / "schemas" / "jstg-v2.schema.json",
               lib / "schemas" / "jstg-v2.schema.json")
    (lib / "frontend-tools-path.txt").write_text("/usr/bin")
    try:
        jh = str(Path(java_exe()).resolve().parents[1])
    except unittest.SkipTest:
        jh = "/usr"
    (lib / "jdk-home.txt").write_text(jh)
    doc = {"schema": "boot-doc-stub", "module": "Boot.Stub"}
    raw = json.dumps(doc).encode()
    (share).mkdir(parents=True)
    (share / "boot-stub.jstg.json").write_bytes(raw)
    import hashlib
    (share / "bootlib.index.json").write_text(json.dumps({
        "schema": 1,
        "docs": [{"path": "boot-stub.jstg.json",
                  "sha256": hashlib.sha256(raw).hexdigest()}]}))
    return home


def run_driver(home, argv, stage, env_extra=None, timeout=600):
    """Run the real ``executable_command`` lane with a fake HOME."""
    env = dict(os.environ)
    env.pop("GHC_JVM_HOME", None)
    env.update(env_extra or {})
    out, err = io.StringIO(), io.StringIO()
    with redirect_stdout(out), redirect_stderr(err):
        old = Path.cwd()
        try:
            os.chdir(stage)
            rc = ghc_jvm.executable_command(
                ["--home", str(home), *argv], prog="jvm-unknown-java25-ghc")
        finally:
            os.chdir(old)
    return out.getvalue(), err.getvalue(), rc


class ClusterShapeTest(unittest.TestCase):
    """Regression: the cluster is exactly these 20 rows, nothing else."""

    def test_cluster_is_exactly_these_twenty(self):
        with open(REPO / "docs/reports" / "testsuite-pixel-normal.json") as f:
            pix = json.load(f)
        runs = {(r["target"], r["way"]): r["outcomes"] for r in pix["runs"]}
        oracle = runs[("stock-ghc-oracle", "normal")]
        jvm = runs[("jvm-temurin", "normal")]
        got = frozenset(
            tid for tid in oracle
            if tid.startswith("driver") and oracle.get(tid) == "PASS"
            and jvm.get(tid) not in ("PASS", None))
        self.assertEqual(got, CLUSTER)

    def test_all_cluster_rows_are_catalogued(self):
        missing = [tid for tid in CLUSTER if tid not in CATALOG]
        self.assertEqual(missing, [])

    def test_fix_mechanisms_name_no_test_or_suite(self):
        # The fix's core is behavior-only: no conditional logic may key
        # off the 20 test stems (or suite paths). Docstrings and comments
        # may cite rows as grounding evidence, so they are stripped
        # first; matches inside longer flag words (the genuine GHC flag
        # ``-dinline-check`` versus the ``driver:inline-check`` stem) do
        # not count either -- hence the boundary-aware match.
        import inspect
        import re
        stems = {tid.split(":")[-1] for tid in CLUSTER}
        suites = {tid.split(":")[0] for tid in CLUSTER}
        fns = {
            "ghc_jvm._select_source_spellings":
                ghc_jvm._select_source_spellings,
            "ghc_jvm._resolve_source_operand":
                ghc_jvm._resolve_source_operand,
            "ghc_jvm.executable_frontend_argv":
                ghc_jvm.executable_frontend_argv,
            "matrix.jvm_entry_unique": matrix.jvm_entry_unique,
        }
        for label, fn in fns.items():
            code = _code_without_docs_or_comments(inspect.getsource(fn))
            for stem in stems:
                self.assertIsNone(
                    re.search(r"(?<![-\w])" + re.escape(stem) + r"(?![\w-])",
                              code),
                    f"{label} keys off {stem}")
            for suite in suites:
                self.assertNotIn(f'"{suite}"', code, f"{label} names {suite}")


class CompileFailParityTest(unittest.TestCase):
    """Regression: failure rows reproduce the oracle's rc + golden stderr.

    Each row runs the driver-faithful parse plus the compiled frontend
    with the exact driver argv (opt level, forwarded flags, ``-no-link``,
    verbosity-dependent ``-outputdir``, ``-i`` dir, caller spelling).
    """

    def _check(self, tid):
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="b19a-fail-") as tmp:
            t, staged = stage_case(tid, tmp)
            entry = entry_of(t, staged)
            parsed, err = parse_in_stage(t, entry, tmp)
            self.assertIsNone(err, f"{tid}: driver must accept: {err}")
            rc, out, ferr = frontend_run(Path(tmp), entry.name, parsed)
            self.assertNotEqual(rc, 0, f"{tid}: oracle fails this compile")
            combined = out + ferr
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, combined)
            self.assertNotIn("ghc-jvm-frontend: wrote ", combined)
            golden = suite_dir_of(tid) / (t["n"] + ".stderr")
            self.assertTrue(golden.is_file(), f"{tid}: golden missing")
            self.assertTrue(
                matrix.stderr_match(combined, golden.read_text()),
                f"{tid}: frontend stderr must match the golden")

    def test_T11429c(self):
        self._check("driver:T11429c")

    def test_T12625(self):
        self._check("driver:T12625")

    def test_T7130(self):
        self._check("driver:T7130")

    def test_T12062(self):
        self._check("driver/T12062:T12062")

    def test_T11789a(self):
        self._check("driver/should_fail:T11789a")

    def test_T11789b(self):
        self._check("driver/should_fail:T11789b")

    def test_json_dump(self):
        self._check("driver:json_dump")


class CompileOkFrontendParityTest(unittest.TestCase):
    """Regression: success rows typecheck/export cleanly with golden stderr.

    The frontend stage (the slice's fix surface) matches the oracle; the
    downstream JVM assembly of real-corpus modules stays covered by the
    flagship suites that own a boot closure.
    """

    def _check(self, tid, expect_docs=True):
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="b19a-ok-") as tmp:
            t, staged = stage_case(tid, tmp)
            entry = entry_of(t, staged)
            parsed, err = parse_in_stage(t, entry, tmp)
            self.assertIsNone(err, f"{tid}: driver must accept: {err}")
            rc, out, ferr = frontend_run(Path(tmp), entry.name, parsed)
            self.assertEqual(rc, 0, f"{tid}: oracle compiles this cleanly")
            combined = out + ferr
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, combined)
            self.assertNotIn("ghc-jvm-frontend: wrote ", combined)
            golden = suite_dir_of(tid) / (t["n"] + ".stderr")
            if golden.is_file():
                self.assertTrue(
                    matrix.stderr_match(combined, golden.read_text()),
                    f"{tid}: frontend stderr must match the golden")
            else:
                # No golden: the oracle itself defines the expected
                # output. Dump-flag cases (``-ddump-simpl`` prints
                # Tidy Core to stdout on every lane) make "empty"
                # wrong, so mirror the exact frontend flags through
                # stock ghc and require identical streams.
                needs_oracle(self)
                oghc = Path(tmp) / "oghc"
                oghc.mkdir(exist_ok=True)
                oargv = [parsed["opt"], *parsed["extra"], "-no-link",
                         "-outputdir", str(oghc), "-i" + str(Path(tmp)),
                         entry.name, *parsed["extras"]]
                if not parsed["verbose"]:
                    oargv.append("-v0")
                orc, oout, oerr = run_oracle(oargv, Path(tmp))
                self.assertEqual(orc, rc, f"{tid}: oracle rc must match")
                self.assertEqual(oerr, ferr,
                                 f"{tid}: stderr must match the oracle")
                self.assertEqual(oout, out,
                                 f"{tid}: stdout must match the oracle")
            docs = list((Path(tmp) / "jstg").glob("*.jstg.json"))
            if expect_docs:
                self.assertTrue(docs, f"{tid}: frontend must export JSTG")
                self.assertEqual(
                    subprocess.run(
                        [sys.executable, "-B", "-m", "jstg2",
                         *(str(d) for d in docs)],
                        cwd=REPO, capture_output=True, timeout=300
                    ).returncode, 0, f"{tid}: exported docs must validate")
            else:
                self.assertEqual(docs, [],
                                 f"{tid}: typecheck-only emits no documents")

    def test_T11429a(self):
        self._check("driver:T11429a")

    def test_T12056a(self):
        self._check("driver:T12056a")

    def test_T12056b(self):
        self._check("driver:T12056b")

    def test_T12056c(self):
        self._check("driver:T12056c")

    def test_T12752pass(self):
        self._check("driver:T12752pass")

    def test_T18369(self):
        self._check("driver:T18369")

    def test_T22048(self):
        self._check("driver:T22048")

    def test_T8101_typecheck_only(self):
        # -fno-code: success with no documents (the -c lane returns 0
        # before validation/compilation, exactly like `ghc -fno-code`).
        self._check("driver:T8101", expect_docs=False)

    def test_inline_check(self):
        self._check("driver:inline-check")

    def test_json2(self):
        self._check("driver:json2")


class RedundantDuplicateTest(unittest.TestCase):
    """Positive (+) + regression: ``ghc A.hs A`` reproduces stock GHC-29235."""

    def test_matrix_keeps_entry_dup_for_compile_lanes(self):
        entry = Path("MultiRootsErr.hs")
        kept = matrix.jvm_entry_unique(["MultiRootsErr"], entry, [], False)
        self.assertEqual(kept, ["MultiRootsErr"])
        stripped = matrix.jvm_entry_unique(["MultiRootsErr"], entry, [], True)
        self.assertEqual(stripped, [])
        # The C-input strip is untouched in both lanes.
        c = matrix.jvm_entry_unique(["T11983.c"], Path("T11983.hs"),
                                    [Path("T11983.c")], False)
        self.assertEqual(c, [])

    def test_select_entry_and_extras(self):
        with tempfile.TemporaryDirectory(prefix="b19a-sel-") as tmp:
            cwd, old = Path(tmp), Path.cwd()
            try:
                os.chdir(cwd)
                (cwd / "A.hs").write_text("module A where\n")
                (cwd / "B.hs").write_text("module B where\n")
                self.assertEqual(
                    ghc_jvm._select_source_spellings(["A.hs", "A"]),
                    ("A.hs", ["A"], None))
                self.assertEqual(
                    ghc_jvm._select_source_spellings(["A", "A.hs"]),
                    ("A.hs", ["A"], None))
                self.assertEqual(
                    ghc_jvm._select_source_spellings(["A.hs", "A.hs"]),
                    ("A.hs", ["A.hs"], None))
                # Triple spelling forwards every redundant operand in
                # typed order for GHC's own duplicate report.
                self.assertEqual(
                    ghc_jvm._select_source_spellings(["A.hs", "A", "A.hs"]),
                    ("A.hs", ["A", "A.hs"], None))
                # NUL bytes never resolve: fail closed with the
                # missing-file wording, never GHC's.
                self.assertEqual(
                    ghc_jvm._select_source_spellings(["A.hs", "A\0x"]),
                    (None, [], "need one existing .hs file, got: A\0x"))
                self.assertEqual(
                    ghc_jvm._select_source_spellings(["A.hs", "B.hs"]),
                    (None, [], "only one source file is supported, got: B.hs"))
                self.assertEqual(
                    ghc_jvm._select_source_spellings(["A.hs", "Nope.hs"]),
                    (None, [], "need one existing .hs file, got: Nope.hs"))
                self.assertEqual(
                    ghc_jvm._select_source_spellings(["Nope.hs"]),
                    (None, [], "need one existing .hs file, got: Nope.hs"))
                self.assertEqual(ghc_jvm._select_source_spellings([]),
                                 (None, [], None))
            finally:
                os.chdir(old)

    def test_frontend_reports_duplicate_like_oracle(self):
        needs_frontend(self)
        needs_oracle(self)
        with tempfile.TemporaryDirectory(prefix="b19a-dup-") as tmp:
            t, staged = stage_case("driver:MultiRootsErr", tmp)
            entry = entry_of(t, staged)
            parsed, err = parse_in_stage(t, entry, tmp)
            self.assertIsNone(err, f"driver must accept the dup: {err}")
            self.assertEqual(parsed["entry"], entry.name)
            self.assertEqual(len(parsed["extras"]), 1)
            rc, out, ferr = frontend_run(Path(tmp), entry.name, parsed)
            self.assertEqual(rc, 1)
            combined = out + ferr
            golden = suite_dir_of("driver:MultiRootsErr") / "MultiRootsErr.stderr"
            self.assertTrue(matrix.stderr_match(combined, golden.read_text()))
            # Same operands through the oracle fail the same way (GHC-29235).
            grc, gout, gerr = run_oracle(
                ["--make", entry.name, dup_stem(entry)], Path(tmp))
            self.assertNotEqual(grc, 0)
            self.assertIn("GHC-29235", gout + gerr)

    def test_executable_command_dup_end_to_end(self):
        # The real driver lane (parse + frontend + verbatim return) on a
        # fake install tree: rc 1 with golden stderr, no wrapper framing.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="b19a-e2e-") as tmp:
            t, staged = stage_case("driver:MultiRootsErr", tmp)
            entry = entry_of(t, staged)
            home = make_fake_home(Path(tmp) / "home")
            argv = matrix_driver_argv(t, entry)
            stdout, stderr, rc = run_driver(
                home, argv, Path(tmp),
                {"GHC_JVM_HOME": str(home), "JAVA_HOME": java_home()})
            self.assertEqual(rc, 1)
            combined = stdout + stderr
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, combined)
            golden = suite_dir_of("driver:MultiRootsErr") / "MultiRootsErr.stderr"
            self.assertTrue(matrix.stderr_match(combined, golden.read_text()))

    def test_executable_command_failure_row_end_to_end(self):
        # A second failure row through the same real lane (rc + golden).
        needs_frontend(self)
        tid = "driver:T12625"
        with tempfile.TemporaryDirectory(prefix="b19a-e2e2-") as tmp:
            t, staged = stage_case(tid, tmp)
            entry = entry_of(t, staged)
            home = make_fake_home(Path(tmp) / "home")
            argv = matrix_driver_argv(t, entry)
            stdout, stderr, rc = run_driver(
                home, argv, Path(tmp),
                {"GHC_JVM_HOME": str(home), "JAVA_HOME": java_home()})
            self.assertEqual(rc, 1)
            combined = stdout + stderr
            golden = suite_dir_of(tid) / (t["n"] + ".stderr")
            self.assertTrue(matrix.stderr_match(combined, golden.read_text()))

    def test_java_driver_dup_end_to_end(self):
        # The Java lane resolves the same shape: two spellings, one file.
        needs_frontend(self)
        self._run_java_dup(["MultiRootsErr.hs", "MultiRootsErr"], 1, "GHC-29235")
        self._run_java_dup(["MultiRootsErr", "MultiRootsErr.hs"], 1, "GHC-29235")

    def _run_java_dup(self, spellings, want_rc, want_text):
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="b19a-jdup-") as tmp:
            stage = Path(tmp)
            shutil.copy2(PIN / "MultiRootsErr.hs", stage / "MultiRootsErr.hs")
            home = make_fake_home(stage / "home")
            env = dict(os.environ)
            env["JAVA_HOME"] = java_home()
            env["GHC_JVM_HOME"] = str(home)
            exe = [java_exe(), "-Xmx1g",
                   "-cp", str(COMPILER_JAR),
                   "ghcjvm.compiler.SourceDriver",
                   "-O0", "-c", *spellings]
            try:
                proc = subprocess.run(exe, cwd=stage, env=env,
                                      capture_output=True, timeout=600)
            except (OSError, subprocess.TimeoutExpired) as exc:
                self.fail(f"java driver probe failed: {exc}")
            combined = (proc.stdout.decode("utf-8", "replace")
                        + proc.stderr.decode("utf-8", "replace"))
            self.assertEqual(proc.returncode, want_rc,
                             f"java driver rc for {spellings}: {combined[:800]}")
            self.assertIn(want_text, combined)

    def test_distinct_second_source_still_refused(self):
        with tempfile.TemporaryDirectory(prefix="b19a-neg-") as tmp:
            cwd, old = Path(tmp), Path.cwd()
            try:
                os.chdir(cwd)
                (cwd / "Foo.hs").write_text("module Foo where\n")
                (cwd / "Bar.hs").write_text("module Bar where\n")
                _, _, err = ghc_jvm._select_source_spellings(["Foo.hs", "Bar.hs"])
                self.assertEqual(err, "only one source file is supported, got: Bar.hs")
            finally:
                os.chdir(old)


class VerboseProgressParityTest(unittest.TestCase):
    """Positive (+): verbose builds render GHC's own progress, stock-identical."""

    def test_verbose_outputdir_is_invocation_dir(self):
        args = argparse.Namespace(opt="-O0", verbose=True, source="O.hs",
                                  extra_frontend_args=["-v1"],
                                  extra_source_spellings=["O"])
        argv = ghc_jvm.executable_frontend_argv(args, {"frontend": Path("/f")},
                                                Path("O.hs"), Path("/tmp/x"))
        outdir = argv[argv.index("-outputdir") + 1]
        self.assertEqual(outdir, ".")
        self.assertLess(argv.index("O.hs"), argv.index("O"))

    def test_quiet_outputdir_stays_owned_scratch(self):
        args = argparse.Namespace(opt="-O0", verbose=False, source="T.hs",
                                  extra_frontend_args=[])
        argv = ghc_jvm.executable_frontend_argv(args, {"frontend": Path("/f")},
                                                Path("T.hs"), Path("/tmp/x"))
        outdir = argv[argv.index("-outputdir") + 1]
        self.assertEqual(outdir, str(Path("/tmp/x/ghc")))
        self.assertEqual(argv[-1], "-v0")

    def test_T20030_test2_matches_golden(self):
        needs_frontend(self)
        tid = "driver/T20030/test2:T20030_test2"
        with tempfile.TemporaryDirectory(prefix="b19a-v-") as tmp:
            t, staged = stage_case(tid, tmp)
            entry = entry_of(t, staged)
            self.assertEqual(entry.name, "O.hs")
            parsed, err = parse_in_stage(t, entry, tmp)
            self.assertIsNone(err, f"driver must accept: {err}")
            self.assertTrue(parsed["verbose"])
            rc, out, ferr = frontend_run(Path(tmp), entry.name, parsed)
            self.assertEqual(rc, 0)
            combined = out + ferr
            self.assertNotIn("ghc-jvm-frontend: wrote ", combined)
            golden = suite_dir_of(tid) / "T20030_test2.stderr"
            self.assertTrue(matrix.stderr_match(combined, golden.read_text()))

    def test_no_driver_progress_chatter_in_source(self):
        import inspect
        build_src = inspect.getsource(ghc_jvm.executable_build)
        self.assertNotIn("vprint", build_src)
        self.assertNotIn('"Compiling "', build_src)
        self.assertNotIn('"Linking "', build_src)
        pipe = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "driver" / "DriverPipeline.java")
        text = pipe.read_text(encoding="utf-8")
        self.assertNotIn('"Compiling " + Path.of', text)
        self.assertNotIn('System.out.println("Linking ', text)


class NoCodeTypecheckOnlyTest(unittest.TestCase):
    """Positive (+): ``-fno-code`` stays a quiet typecheck-only success."""

    def test_frontend_emits_no_documents(self):
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="b19a-nc-") as tmp:
            stage = Path(tmp)
            shutil.copy2(PIN / "T8101.hs", stage / "T8101.hs")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, ferr = run_frontend(
                ["--jstg-out", str(jstg), "-O0", "-Wall", "-fno-code",
                 "-no-link", "-outputdir", str(stage / "ghc"),
                 "-i" + str(stage), "T8101.hs", "-v0"],
                stage)
            self.assertEqual(rc, 0)
            self.assertIn("incomplete-patterns", out + ferr)
            self.assertEqual(list(jstg.glob("*.jstg.json")), [])

    def test_java_driver_typecheck_only_stays_quiet(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="b19a-jnc-") as tmp:
            stage = Path(tmp)
            shutil.copy2(PIN / "T8101.hs", stage / "T8101.hs")
            home = make_fake_home(stage / "home")
            env = dict(os.environ)
            env["JAVA_HOME"] = java_home()
            env["GHC_JVM_HOME"] = str(home)
            exe = [java_exe(), "-Xmx1g",
                   "-cp", str(COMPILER_JAR),
                   "ghcjvm.compiler.SourceDriver",
                   "-O0", "-c", "-fno-code", "-Wall", "T8101.hs"]
            try:
                proc = subprocess.run(exe, cwd=stage, env=env,
                                      capture_output=True, timeout=600)
            except (OSError, subprocess.TimeoutExpired) as exc:
                self.fail(f"java driver probe failed: {exc}")
            combined = (proc.stdout.decode("utf-8", "replace")
                        + proc.stderr.decode("utf-8", "replace"))
            self.assertEqual(proc.returncode, 0, combined[:800])
            self.assertIn("incomplete-patterns", combined)


class EmptyModuleEndToEndTest(unittest.TestCase):
    """Positive (+): a spare module composes frontend/validator/compiler/loader."""

    def test_empty_module_c_lane(self):
        needs_frontend(self)
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="b19a-empty-") as tmp:
            stage = Path(tmp)
            (stage / "Empty.hs").write_text("module Empty where\n")
            parsed = {"opt": "-O0", "verbose": False,
                      "extra": ["-Wfoo", "-DUNIT_EMPTY=1"], "entry": "Empty.hs",
                      "extras": []}
            rc, out, ferr = frontend_run(stage, "Empty.hs", parsed)
            self.assertEqual(rc, 0, out + ferr)
            docs = list((stage / "jstg").glob("*.jstg.json"))
            self.assertEqual(len(docs), 1)
            self.assertEqual(
                subprocess.run(
                    [sys.executable, "-B", "-m", "jstg2", str(docs[0])],
                    cwd=REPO, capture_output=True, timeout=300).returncode, 0)
            jar = stage / "Empty.jar"
            cargs = [java_exe(), "-Xmx1g", "-cp",
                     str(COMPILER_JAR) + os.pathsep + str(RTS_JAR)
                     + os.pathsep + str(BCPROV),
                     "ghcjvm.compiler.Main", "--jar", str(jar), str(docs[0])]
            try:
                cproc = subprocess.run(cargs, cwd=stage, capture_output=True,
                                       timeout=600)
            except (OSError, subprocess.TimeoutExpired) as exc:
                self.fail(f"compiler probe failed: {exc}")
            self.assertEqual(cproc.returncode, 0,
                             cproc.stderr.decode("utf-8", "replace")[:800])
            self.assertTrue(jar.is_file())
            try:
                lproc = subprocess.run(
                    [java_exe(), "-Xmx1g", "-cp",
                     str(COMPILER_JAR) + os.pathsep + str(RTS_JAR)
                     + os.pathsep + str(BCPROV),
                     "ghcjvm.compiler.LoaderCheck", "--program", str(jar)],
                    cwd=stage, capture_output=True, timeout=600)
            except (OSError, subprocess.TimeoutExpired) as exc:
                self.fail(f"loader probe failed: {exc}")
            self.assertEqual(lproc.returncode, 0)


class NegativeFailClosedTest(unittest.TestCase):
    """Negative (-): corrupt inputs and unknown shapes fail closed."""

    def test_corrupt_jstg_doc_refused(self):
        # A truncated document must fail closed (nonzero, bounded, no
        # crash markers, no artifact) rather than hang or miscompile.
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="b19a-corrupt-") as tmp:
            stage = Path(tmp)
            bad = stage / "Bad.jstg.json"
            bad.write_text('{"abi": "mstg-3.0", "module": "Bad", "binds": [')
            jar = stage / "Bad.jar"
            cargs = [java_exe(), "-Xmx1g", "-cp",
                     str(COMPILER_JAR) + os.pathsep + str(RTS_JAR)
                     + os.pathsep + str(BCPROV),
                     "ghcjvm.compiler.Main", "--jar", str(jar), str(bad)]
            try:
                proc = subprocess.run(cargs, cwd=stage, capture_output=True,
                                      timeout=600)
            except subprocess.TimeoutExpired:
                self.fail("compiler hung on a truncated document")
            except OSError as exc:
                self.fail(f"compiler probe failed: {exc}")
            self.assertNotEqual(proc.returncode, 0)
            combined = (proc.stdout.decode("utf-8", "replace")
                        + proc.stderr.decode("utf-8", "replace"))
            self.assertNotIn("Uncaught exception", combined)
            self.assertFalse(jar.is_file())

    def test_unknown_flag_refused_with_exit_2(self):
        with self.assertRaises(SystemExit) as ctx:
            ghc_jvm.executable_command(
                ["--frobnicate", "Foo.hs"], prog="jvm-unknown-java25-ghc")
        self.assertEqual(ctx.exception.code, 2)

    def test_java_driver_unknown_flag_refused(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="b19a-jneg-") as tmp:
            stage = Path(tmp)
            (stage / "Foo.hs").write_text("module Foo where\n")
            env = dict(os.environ)
            env["JAVA_HOME"] = java_home()
            exe = [java_exe(), "-Xmx1g",
                   "-cp", str(COMPILER_JAR),
                   "ghcjvm.compiler.SourceDriver",
                   "-O0", "-c", "--frobnicate", "Foo.hs"]
            try:
                proc = subprocess.run(exe, cwd=stage, env=env,
                                      capture_output=True, timeout=600)
            except (OSError, subprocess.TimeoutExpired) as exc:
                self.fail(f"java driver probe failed: {exc}")
            self.assertEqual(proc.returncode, 2)

    def test_java_driver_distinct_second_source_refused(self):
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="b19a-jneg2-") as tmp:
            stage = Path(tmp)
            (stage / "Foo.hs").write_text("module Foo where\n")
            (stage / "Bar.hs").write_text("module Bar where\n")
            env = dict(os.environ)
            env["JAVA_HOME"] = java_home()
            exe = [java_exe(), "-Xmx1g",
                   "-cp", str(COMPILER_JAR),
                   "ghcjvm.compiler.SourceDriver",
                   "-O0", "-c", "Foo.hs", "Bar.hs"]
            try:
                proc = subprocess.run(exe, cwd=stage, env=env,
                                      capture_output=True, timeout=600)
            except (OSError, subprocess.TimeoutExpired) as exc:
                self.fail(f"java driver probe failed: {exc}")
            self.assertEqual(proc.returncode, 2)
            combined = (proc.stdout.decode("utf-8", "replace")
                        + proc.stderr.decode("utf-8", "replace"))
            self.assertIn("only one source file is supported", combined)


class T10895DocumentedTest(unittest.TestCase):
    """Documents the one out-of-profile row: ``--make -o`` without ``Main``.

    Stock ``ghc -c -o dummy`` succeeds exactly like our ``-c`` lane, so
    exit-code parity holds; the golden's link-phase ``GHC-95379`` is
    unreachable from ``-c`` semantics on either lane (the frontend never
    links, by design). This test pins the parity half and records the
    harness-mapping limitation.
    """

    def test_c_lane_parity_holds(self):
        needs_frontend(self)
        needs_oracle(self)
        with tempfile.TemporaryDirectory(prefix="b19a-10895-") as tmp:
            t, staged = stage_case("driver/should_fail:T10895", tmp)
            entry = entry_of(t, staged)
            parsed, err = parse_in_stage(t, entry, tmp)
            self.assertIsNone(err, f"driver must accept: {err}")
            rc, _, _ = frontend_run(Path(tmp), entry.name, parsed)
            self.assertEqual(rc, 0)
            grc, _, _ = run_oracle(["-c", "-o", "dummy", entry.name], Path(tmp))
            self.assertEqual(grc, 0)


if __name__ == "__main__":
    unittest.main()
