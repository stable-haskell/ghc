# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for lane ``perf-self-compile-b2`` P0.

Owns ``jvm/compiler/src/ghcjvm/compiler/JarAsm.java``,
``jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java``,
``jvm/compiler/test/ghcjvm/compiler/SelfCompileAssemblySpeedCheck.java``
and this file. ``jvm/rts/``, ``Codegen.java``, optimizer passes,
``native-hs/``, and ``benchmarks/suite/**`` are explicitly out of scope
and untouched.

Link/jar-assembly throughput slice (INV-QUAL-006: zero benchmark, symbol,
or constant special-casing — every path is workload-independent; the same
scan, buffer, and refusal order serve every entry):

* ``JarAsm.java``: file-backed entries stream straight from disk into the
  deflate buffer through one reused 64 KiB copy buffer instead of being
  retained as ``readAllBytes`` resizing copies in a ``TreeMap<byte[]>``
  (Note [Assembly Streaming]: peak staging memory is bounded by the
  largest single entry instead of the whole program+RTS+deps sum); the
  ``assembleAndSha256`` overload observes the published bytes while they
  stream so the printed SHA costs no second full pass (Note [Assembly
  Digest Reuse]); dependency/entry screening scans names in place with
  identical accept/refuse outcomes, including the ``parseInt``-exact
  multi-release version scan (Note [Allocation-Free Entry Screening]).
* ``AssembleExecutable.java``: ``extractProgram`` creates each parent
  directory once and streams entries straight from jar to disk (no
  ``readAllBytes`` copies); ``validateGeneratedClasses`` walks the stage
  once and checks each generated class with bounded memory instead of
  retaining every class (Note [Assembly Throughput]). Every refusal
  (unsafe, duplicate, or ambiguous entries; namespace mismatches) is
  unchanged.
* Refusal order, entry order, entry times, compression level, and every
  diagnostic are unchanged, so assembled artifacts are byte-identical
  pre/post change (proven below by SHA equality on real outputs).

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* Corpus: real committed fixture documents — a multi-module graph set
  (first doc per module name, unique namespaces so the whole batch links
  into one program jar) plus the real ``json-parse-render`` program
  (``BenchmarkHarness`` + ``Jstg.Json`` + ``Main``) for the assembly leg:
  the same shape as ``compile-module-graph`` (many modules, one link)
  and ``self-compile-hello`` (JSTG -> program jar -> executable jar).
* Regression: the pre-change sources (resolved from git history via the
  parent-before-marker rule, falling back to ``HEAD`` when uncommitted)
  lack all four ``Note`` anchors while the tree carries them; the
  committed Java check run against pre-change overlay classes exits
  nonzero (the ``assembleAndSha256``/streaming overloads are absent);
  and the same program jar assembled by pre-change vs post-change
  classes must be byte-identical (deterministic emission preserved).
* Positive (``+``): the committed Java check passes under
  ``-Xverify:all`` (screening/versioned/streaming/digest/validation/
  concurrency legs); the corpus compiles and assembles under generous
  absolute ceilings with a wide new-vs-old tripwire cap; and a 40 MB
  synthetic RTS assembles to the identical SHA inside a 24 MB heap —
  the retaining path dies with ``OutOfMemoryError`` there (bounded
  staging memory, not a wall-clock claim).
* Negative (``-``): via the real CLIs, a truncated program jar, a
  duplicate-entry program jar, and a ``..``-escape program jar all make
  ``AssembleExecutable`` exit nonzero with no emitted output and a
  one-line diagnostic; a classfile-magic binary via ``Main --jar``
  exits 3 with an empty stdout and the standard one-line diagnostic.
"""

from __future__ import annotations

import hashlib
import shutil
import subprocess
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
JARASM = REPO / "jvm/compiler/src/ghcjvm/compiler/JarAsm.java"
ASSEMBLE = REPO / "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java"
CHECK = REPO / "jvm/compiler/test/ghcjvm/compiler/SelfCompileAssemblySpeedCheck.java"

MARKERS = (
    (JARASM, "Note [Assembly Streaming]", "collectTree"),
    (JARASM, "Note [Assembly Digest Reuse]", "assembleAndSha256"),
    (JARASM, "Note [Allocation-Free Entry Screening]", "hasDotDotSegment"),
    (ASSEMBLE, "Note [Assembly Throughput]", "createdParents"),
)

# Real committed fixture documents, first doc per module name (unique
# module namespaces so the whole batch links into one program jar).
GRAPH_DOCS = (
    "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivInt64Ok.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivWord64Ok.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivWord32Ok.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivWord16Ok.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/memmove-copy/MemmoveCopyOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/stable/StableFreeOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/h0-string-addr/H0Str.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/annotatereg/AnnotateRegOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/clock-monotonic/ClockMonotonicOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/clone/CloneOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/overflow/HeapOverflowOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/term/TermEchoOk.jstg.json",
)

# Real program for the assembly leg (carries Main/main entry).
PROGRAM_DOCS = (
    "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/BenchmarkHarness.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json",
)

CRASH_MARKERS = (
    "Traceback (most recent call last)",
    "Uncaught exception",
    "Exception in thread",
    "NullPointerException",
    "ClassCastException",
    "IndexOutOfBoundsException",
    "NumberFormatException",
    "panic:",
    "Segmentation fault",
)

COMPILE_TIMEOUT = 600
ASSEMBLE_TIMEOUT = 600
CHECK_TIMEOUT = 300
# Absolute ceilings (generous tripwires: the legs prove the graph links
# and assembles far below any timeout, not a benchmark claim).
COMPILE_CEIL_S = 420.0
ASSEMBLE_CEIL_S = 300.0
TIGHT_HEAP_CEIL_S = 300.0
# Wide new-vs-old tripwire cap (shared noisy host; both sides min-of-N
# so one stalled sample cannot fail the gate).
NEW_VS_OLD_MAX = 2.0
REPEATS_NEW = 3
REPEATS_OLD = 2


def _java() -> str:
    exe = shutil.which("java")
    if exe is None:
        raise AssertionError("java not on PATH")
    return exe


def _javac() -> str:
    exe = shutil.which("javac")
    if exe is None:
        raise AssertionError("javac not on PATH")
    return exe


def _cp(extra: list = ()) -> str:
    parts = [str(p) for p in extra] + [
        str(REPO / ".build/jvm/rts"),
        str(REPO / ".build/jvm/compiler"),
        str(REPO / ".build/jvm/compiler-test"),
        str(REPO / ".build/jvm/validator"),
        str(REPO / ".build/deps/bcprov-jdk18on-1.83.jar"),
    ]
    missing = [p for p in parts if not Path(p).exists()]
    if missing:
        raise AssertionError("missing build artifacts: %s" % missing)
    return ":".join(parts)


def _pre_change_ref(marker: str, rel: Path) -> str:
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", rel.as_posix()],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=60,
    )
    if proc.returncode != 0:
        raise AssertionError(proc.stderr)
    for line in proc.stdout.splitlines():
        tokens = line.strip().split()
        if tokens:
            return tokens[0]
    return "HEAD"


def _pre_change_text(ref: str, rel: Path) -> str:
    show = subprocess.run(
        ["git", "show", "%s:%s" % (ref, rel.as_posix())],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=60,
    )
    if show.returncode != 0:
        raise AssertionError(show.stderr)
    return show.stdout


def _no_crash(blob: bytes, where: str) -> None:
    text = blob.decode("utf-8", "replace")
    for marker in CRASH_MARKERS:
        if marker in text:
            raise AssertionError("%s carries crash marker %r" % (where, marker))


def _build_old_overlay(tmp: Path) -> Path:
    """Compile pre-change JarAsm+AssembleExecutable against new classes."""
    out = tmp / "old-classes"
    out.mkdir(exist_ok=True)
    sentinel = out / "ghcjvm/compiler/JarAsm.class"
    if sentinel.is_file():
        return out
    src = tmp / "old-src"
    src.mkdir(exist_ok=True)
    for path, marker in ((JARASM, "Note [Assembly Streaming]"),
                          (ASSEMBLE, "Note [Assembly Throughput]")):
        rel = path.relative_to(REPO)
        ref = _pre_change_ref(marker, rel)
        (src / path.name).write_text(_pre_change_text(ref, rel), encoding="utf-8")
    comp = subprocess.run(
        [_javac(), "-cp", _cp(), "-d", str(out)]
        + [str(p) for p in src.glob("*.java")],
        cwd=str(REPO),
        capture_output=True,
        timeout=CHECK_TIMEOUT,
    )
    if comp.returncode != 0:
        raise AssertionError(comp.stderr.decode()[-3000:])
    if not sentinel.is_file():
        raise AssertionError("old overlay lacks JarAsm.class")
    return out


def _run_main(cp: str, jar: Path, docs: list) -> tuple[int, float, bytes, bytes]:
    start = time.monotonic()
    proc = subprocess.run(
        [_java(), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-Xverify:all",
         "-cp", cp, "ghcjvm.compiler.Main",
         "--jar", str(jar)] + [str(d) for d in docs],
        cwd=str(REPO),
        capture_output=True,
        timeout=COMPILE_TIMEOUT,
    )
    return proc.returncode, time.monotonic() - start, proc.stdout, proc.stderr


def _run_assemble(cp: str, program: Path, out: Path,
                  extra: tuple = (), rts: Path | None = None) -> tuple[int, float, bytes, bytes]:
    start = time.monotonic()
    proc = subprocess.run(
        [_java(), *extra, "-XX:ActiveProcessorCount=4", "-Xverify:all",
         "-cp", cp, "ghcjvm.compiler.AssembleExecutable",
         "--program", str(program),
         "--rts", str(rts if rts is not None else REPO / ".build/jvm/rts"),
         "--out", str(out)],
        cwd=str(REPO),
        capture_output=True,
        timeout=ASSEMBLE_TIMEOUT,
    )
    return proc.returncode, time.monotonic() - start, proc.stdout, proc.stderr


class Corpus:
    """One shared multi-module corpus plus one real entry-carrying program."""

    _ready = False
    graph_docs: list = []
    program_jar: Path | None = None

    @classmethod
    def ensure(cls) -> tuple[list, Path]:
        if cls._ready:
            assert cls.program_jar is not None
            return cls.graph_docs, cls.program_jar
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-"))
        docs = []
        for rel in GRAPH_DOCS:
            src = REPO / rel
            assert src.is_file(), "missing fixture %s" % rel
            docs.append(src)
        program = tmp / "program.jar"
        rc, _, stdout, stderr = _run_main(_cp(), program, [REPO / d for d in PROGRAM_DOCS])
        _no_crash(stdout + stderr, "Main --jar program")
        if rc != 0:
            raise AssertionError(
                "Main --jar exited %d:\n%s" % (rc, (stdout + stderr).decode()[-3000:]))
        if not program.is_file():
            raise AssertionError("Main --jar emitted no program jar")
        cls.graph_docs = docs
        cls.program_jar = program
        cls._ready = True
        return docs, program


class RegressionTests(unittest.TestCase):
    """Regression: the failing-first markers and byte-identical emission."""

    def test_markers_absent_pre_change_present_post_change(self):
        for path, marker, pin in MARKERS:
            rel = path.relative_to(REPO)
            ref = _pre_change_ref(marker, rel)
            old = _pre_change_text(ref, rel)
            self.assertNotIn(marker, old, "pre-change %s already carried the Note" % rel)
            self.assertNotIn(pin, old, "pre-change %s already had %s" % (rel, pin))
            tree = path.read_text(encoding="utf-8")
            self.assertIn(marker, tree, "post-change %s lacks the Note" % rel)
            self.assertIn(pin, tree, "post-change %s lacks %s" % (rel, pin))

    def test_java_check_source_covers_triad(self):
        text = CHECK.read_text(encoding="utf-8")
        for pin in ("normalize", "versioned", "streamed", "digest",
                    "namespace-less", "concurrent",
                    "Allocation-Free Entry Screening",
                    "Assembly Digest Reuse", "Assembly Streaming",
                    "Assembly Throughput"):
            self.assertIn(pin, text, "Java check lacks %r" % pin)

    def test_java_check_fails_on_pre_change_classes(self):
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-regression-"))
        try:
            overlay = _build_old_overlay(tmp)
            proc = subprocess.run(
                [_java(), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-Xverify:all",
                 "-cp", _cp([overlay]), "ghcjvm.compiler.SelfCompileAssemblySpeedCheck"],
                cwd=str(REPO),
                capture_output=True,
                timeout=CHECK_TIMEOUT,
            )
            blob = proc.stdout + proc.stderr
            self.assertNotEqual(proc.returncode, 0,
                                "pre-change classes unexpectedly passed the new check")
            self.assertIn(b"FAIL", blob, "pre-change run reports no failing leg")
            self.assertNotIn(b"failures=0", blob, "pre-change run reports zero failures")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_assembly_byte_identical_pre_vs_post(self):
        _, program = Corpus.ensure()
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-identity-"))
        try:
            overlay = _build_old_overlay(tmp)
            new_out = tmp / "new.jar"
            rc, _, stdout, stderr = _run_assemble(_cp(), program, new_out)
            _no_crash(stdout + stderr, "new assemble")
            if rc != 0:
                raise AssertionError(
                    "new assemble exited %d:\n%s" % (rc, (stdout + stderr).decode()[-2000:]))
            old_out = tmp / "old.jar"
            rc, _, stdout, stderr = _run_assemble(_cp([overlay]), program, old_out)
            _no_crash(stdout + stderr, "old assemble")
            if rc != 0:
                raise AssertionError(
                    "old assemble exited %d:\n%s" % (rc, (stdout + stderr).decode()[-2000:]))
            self.assertEqual(new_out.read_bytes(), old_out.read_bytes(),
                             "assembled executable differs pre/post change")
            with zipfile.ZipFile(new_out) as archive:
                names = archive.namelist()
            self.assertIn("META-INF/MANIFEST.MF", names)
            self.assertTrue(any(n.endswith(".link.json") for n in names),
                            "assembled jar lacks link manifests")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


def _min_assemble(cp: str, program: Path, repeats: int) -> tuple[float, Path]:
    tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-timing-"))
    best = float("inf")
    best_jar: Path | None = None
    for i in range(repeats):
        out = tmp / ("exe-%d.jar" % i)
        rc, elapsed, stdout, stderr = _run_assemble(cp, program, out)
        _no_crash(stdout + stderr, "AssembleExecutable")
        if rc != 0:
            raise AssertionError(
                "assemble exited %d:\n%s" % (rc, (stdout + stderr).decode()[-2000:]))
        if elapsed < best:
            best = elapsed
            best_jar = out
    assert best_jar is not None
    return best, best_jar


class PositiveTests(unittest.TestCase):
    """Positive (``+``): the check passes and the graph links fast."""

    def test_committed_java_check_passes(self):
        proc = subprocess.run(
            [_java(), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-Xverify:all",
             "-cp", _cp(), "ghcjvm.compiler.SelfCompileAssemblySpeedCheck"],
            cwd=str(REPO),
            capture_output=True,
            timeout=CHECK_TIMEOUT,
        )
        blob = proc.stdout + proc.stderr
        _no_crash(blob, "SelfCompileAssemblySpeedCheck")
        self.assertEqual(proc.returncode, 0, blob.decode()[-2000:])
        self.assertIn(b"failures=0", proc.stdout)

    def test_graph_compiles_and_assembles_under_ceiling(self):
        docs, program = Corpus.ensure()
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-positive-"))
        try:
            overlay = _build_old_overlay(tmp)
            compile_out = tmp / "graph.jar"
            rc, compile_elapsed, stdout, stderr = _run_main(
                _cp(), compile_out, [str(d) for d in docs])
            _no_crash(stdout + stderr, "Main --jar graph")
            if rc != 0:
                raise AssertionError(
                    "Main --jar exited %d:\n%s" % (rc, (stdout + stderr).decode()[-3000:]))
            print("graph compile %.2fs over %d docs" % (compile_elapsed, len(docs)))
            self.assertLess(compile_elapsed, COMPILE_CEIL_S,
                            "graph compile %.2fs exceeds ceiling" % compile_elapsed)
            new_min, new_jar = _min_assemble(_cp(), program, REPEATS_NEW)
            old_min, _ = _min_assemble(_cp([overlay]), program, REPEATS_OLD)
            print("assemble old_min=%.2fs new_min=%.2fs" % (old_min, new_min))
            self.assertLess(new_min, ASSEMBLE_CEIL_S,
                            "assembly %.2fs exceeds ceiling" % new_min)
            self.assertLessEqual(new_min, old_min * NEW_VS_OLD_MAX,
                                 "new %.2fs exceeds %.1fx old %.2fs"
                                 % (new_min, NEW_VS_OLD_MAX, old_min))
            new_sha = hashlib.sha256(new_jar.read_bytes()).hexdigest()
            self.assertRegex(new_sha, r"\A[0-9a-f]{64}\Z")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_tight_heap_big_assembly_matches_roomy_control(self):
        """Bounded staging: 40 MB of inputs assemble in a 24 MB heap.

        The retaining path dies with ``OutOfMemoryError`` under the same
        cap; the streaming path must succeed with byte-identical output
        to a roomy-heap control (same inputs, same code).
        """
        _, program = Corpus.ensure()
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-tightheap-"))
        try:
            big_rts = tmp / "big-rts"
            rts_src = REPO / ".build/jvm/rts/ghcjvm"
            self.assertTrue(rts_src.is_dir(), "missing built RTS classes")
            for i in range(8):
                dest = big_rts / ("copy%d" % i) / "ghcjvm"
                dest.parent.mkdir(parents=True, exist_ok=True)
                shutil.copytree(rts_src, dest, dirs_exist_ok=True)
            tight_out = tmp / "tight.jar"
            start = time.monotonic()
            proc = subprocess.run(
                [_java(), "-Xmx24m", "-XX:ActiveProcessorCount=4", "-Xverify:all",
                 "-cp", _cp(), "ghcjvm.compiler.AssembleExecutable",
                 "--program", str(program),
                 "--rts", str(big_rts),
                 "--out", str(tight_out)],
                cwd=str(REPO),
                capture_output=True,
                timeout=TIGHT_HEAP_CEIL_S,
            )
            elapsed = time.monotonic() - start
            blob = proc.stdout + proc.stderr
            _no_crash(blob, "tight-heap assemble")
            self.assertEqual(proc.returncode, 0, blob.decode()[-2000:])
            self.assertLess(elapsed, TIGHT_HEAP_CEIL_S)
            roomy_out = tmp / "roomy.jar"
            rc, _, stdout, stderr = _run_assemble(
                _cp(), program, roomy_out, ("-Xmx1g",), big_rts)
            _no_crash(stdout + stderr, "roomy-heap control")
            if rc != 0:
                raise AssertionError(
                    "control assemble exited %d:\n%s"
                    % (rc, (stdout + stderr).decode()[-2000:]))
            # Same inputs, same code, different heap caps: the outputs
            # must be byte-identical (streaming changes retention only).
            self.assertEqual(tight_out.read_bytes(), roomy_out.read_bytes(),
                             "tight-heap output differs from roomy control")
            with zipfile.ZipFile(tight_out) as archive:
                names = archive.namelist()
            self.assertIn("META-INF/MANIFEST.MF", names)
            print("tight-heap big-RTS assembly %.2fs, %d bytes, %d entries"
                  % (elapsed, tight_out.stat().st_size, len(names)))
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class NegativeTests(unittest.TestCase):
    """Negative (``-``): corrupt program jars fail closed via the CLI."""

    def _assemble_blob(self, name: str, blob: bytes) -> tuple[int, bytes, bytes]:
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-negative-"))
        try:
            program = tmp / (name + ".jar")
            program.write_bytes(blob)
            out = tmp / "out.jar"
            rc, _, stdout, stderr = _run_assemble(_cp(), program, out)
            _no_crash(stdout + stderr, name)
            self.assertFalse(out.exists(), "%s emitted output despite refusal" % name)
            return rc, stdout, stderr
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def _good_program_bytes(self) -> bytes:
        _, program = Corpus.ensure()
        return program.read_bytes()

    def test_truncated_program_refused(self):
        blob = self._good_program_bytes()
        rc, stdout, stderr = self._assemble_blob("truncated", blob[: len(blob) // 2])
        self.assertNotEqual(rc, 0, "truncated program jar accepted")
        self.assertEqual(stdout, b"", "refusal must not print OUT")
        self.assertTrue(stderr, "refusal must name the cause on stderr")

    def test_duplicate_entry_refused(self):
        blob = self._good_program_bytes()
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-dup-"))
        try:
            src = tmp / "src.jar"
            src.write_bytes(blob)
            dup = tmp / "dup.jar"
            with zipfile.ZipFile(src) as zin, zipfile.ZipFile(dup, "w") as zout:
                for item in zin.infolist():
                    zout.writestr(item, zin.read(item.filename))
                first = zin.infolist()[0]
                zout.writestr(first.filename, zin.read(first.filename))
            rc, stdout, stderr = self._assemble_blob("duplicate", dup.read_bytes())
            self.assertNotEqual(rc, 0, "duplicate program jar accepted")
            self.assertEqual(stdout, b"")
            self.assertIn(b"duplicate", stderr, stderr.decode()[-500:])
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_escape_entry_refused(self):
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-escape-"))
        try:
            evil = tmp / "evil.jar"
            with zipfile.ZipFile(evil, "w") as zout:
                zout.writestr("../evil.txt", b"evil")
            rc, stdout, stderr = self._assemble_blob("escape", evil.read_bytes())
            self.assertNotEqual(rc, 0, "escape program jar accepted")
            self.assertEqual(stdout, b"")
            self.assertTrue(stderr)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_bad_magic_jstg_refused(self):
        tmp = Path(tempfile.mkdtemp(prefix="selfcompile-b2-badmagic-"))
        try:
            source = tmp / "bad.jstg.json"
            source.write_bytes(b"\xca\xfe\xba\xbe" + b"\x00" * 64)
            output = tmp / "program.jar"
            proc = subprocess.run(
                [_java(), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-Xverify:all",
                 "-cp", _cp(), "ghcjvm.compiler.Main",
                 "--jar", str(output), str(source)],
                cwd=str(REPO),
                capture_output=True,
                timeout=COMPILE_TIMEOUT,
            )
            _no_crash(proc.stdout + proc.stderr, "bad-magic")
            self.assertEqual(proc.returncode, 3,
                             "bad magic exited %d" % proc.returncode)
            self.assertEqual(proc.stdout, b"")
            self.assertTrue(proc.stderr.startswith(
                ("ghc-jvm-compiler: %s: " % source.name).encode()),
                proc.stderr.decode()[-500:])
            self.assertFalse(output.exists())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
