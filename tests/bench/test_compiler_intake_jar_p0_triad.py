# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for lane ``perf-bytecode-emit-cold`` P0.

Owns ``jvm/compiler/src/ghcjvm/compiler/DocMemo.java``,
the ``Main.java`` intake/writeJar hunks,
``jvm/compiler/test/ghcjvm/compiler/DocMemoIntakeCheck.java``,
the ``CompilerAbiCheck`` wiring line, and this file.

Intake/jar-write throughput slice (INV-QUAL-006: zero benchmark, symbol,
or constant special-casing — every cache is keyed purely by document
content hash or natural entry order):

* ``DocMemo.java``: one per-thread cached SHA-256 digest plus one shared
  ``HexFormat`` replace the per-hash JCA provider lookup, digest
  allocation, and formatter allocation; callers that already hold the
  document bytes hash once via ``hashOf`` and share the hex across the
  parse and optimizer memos, so each document pays exactly one SHA-256
  pass instead of two. Memo keys, hit/miss behavior, refusal
  propagation, eviction, and the unavailable-algorithm verdict are
  unchanged (Note [Intake Memo Hash Reuse]).
* ``Main.java``: the boot loop and the parallel ``prepareOne`` path hash
  each document once and share the hex across both memos;
  ``writeJar`` sinks the zip stream through a ``BufferedOutputStream``
  (the JarAsm precedent: only write chunking changes, never entry
  bytes, order, times, or level) and iterates a naturally-sorted
  ``TreeMap`` directly instead of copying it through a fresh re-sort.
  Any other map (or a custom comparator) still sorts exactly as before,
  so entry order, times, and bytes are identical on every lane
  (Note [Program JAR Write Throughput]).

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* Corpus: one generated ``ScaleP0`` module (240 scalar ``Int#``
  bindings across every word/ref lane shape with call chains so the
  memo, admission, emission, and jar-write paths all engage) plus real
  committed fixture documents (first doc per module name) compiled
  together in one ``Main --jar`` invocation: a real multi-module graph.
* Regression: the pre-change sources (resolved from git history via the
  parent-before-marker rule, falling back to ``HEAD`` when uncommitted)
  lack both ``Note`` anchors while the tree carries them; the committed
  Java check run against pre-change overlay classes exits nonzero (the
  single-hash API is absent); and the same corpus compiled by
  pre-change vs post-change classes must be byte-identical
  (deterministic emission and jar writing preserved).
* Positive (``+``): the committed Java check passes under
  ``-Xverify:all`` (hash/oracle equality, memo identity, 8-thread
  stability, writeJar byte/order contracts, refusal contracts); the
  corpus compiles under ``-Xverify:all`` (verifier-clean classes,
  ``cafebabe`` magic, bounded jars); wall times stay under generous
  absolute ceilings with a wide new-vs-old tripwire cap.
* Negative (``-``): via the real ``Main --jar`` CLI, a truncated
  document, classfile-magic binary input, and a negative-arity document
  all exit 3 with an empty stdout, a one-line
  ``ghc-jvm-compiler: <file>: <diagnostic>`` stderr, no emitted output,
  and zero crash markers; at the Java level, corrupt intake bytes are
  refused and never cached.
"""

from __future__ import annotations

import hashlib
import json as _json
import shutil
import subprocess
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
DOCMEMO = REPO / "jvm/compiler/src/ghcjvm/compiler/DocMemo.java"
MAIN = REPO / "jvm/compiler/src/ghcjvm/compiler/Main.java"
CHECK = REPO / "jvm/compiler/test/ghcjvm/compiler/DocMemoIntakeCheck.java"
ABI_CHECK = REPO / "jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java"

MARKER_DOCMEMO = "Note [Intake Memo Hash Reuse]"
MARKER_MAIN = "Note [Program JAR Write Throughput]"
PIN_DOCMEMO = "SHA256_CACHED"
PIN_MAIN = "BufferedOutputStream"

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

# Real committed fixture documents, first doc per module name (unique
# module namespaces so the whole batch links into one jar).
REAL_DOCS = (
    "tests/bench/fixtures/slice_i_direct_leaf/SliceI-A.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivInt64Ok.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivWord64Ok.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivWord32Ok.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/memmove-copy/MemmoveCopyOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/stable/StableFreeOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/h0-string-addr/H0Str.jstg.json",
    # NOTE: addrpointer/APReadOk.jstg.json is excluded: it carries a
    # trailing newline the V1.1 document reader refuses ("trailing input"),
    # and no in-tree Main consumer compiles it either.
    "jvm/compiler/test/ghcjvm/compiler/fixtures/annotatereg/AnnotateRegOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/clock-monotonic/ClockMonotonicOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/clone/CloneOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/overflow/HeapOverflowOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/posix-fd/FdWriteSafeOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/iconv/IconvConvertOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/ipe-foreign/IpeForeignOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/libdw-disabled/LibdwOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/md5-foreign/Md5ForeignOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/strlen-cstring/StrlenOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/term/TermEchoOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/store/StoreTimerOk.jstg.json",
)

SCALE_MODULE = "ScaleP0"
SCALE_UNIT = "scale"
# (words, refs) lane shapes to cover; word lanes use Int# reps. Every
# shape keeps at least one word lane: a word-free body would feed a primop
# only constant literals, which Admission refuses.
SCALE_SHAPES = ((1, 0), (2, 0), (3, 0), (1, 1), (2, 1), (1, 2))
SCALE_PER_SHAPE = 40

COMPILE_TIMEOUT = 600
CHECK_TIMEOUT = 300
# Absolute ceilings (generous tripwires: the testsuite-pixel timeout leg
# is "the graph compiles far below any timeout", not a benchmark claim).
COMPILE_CEIL_S = 420.0
# Wide new-vs-old tripwire cap (shared noisy host; both sides min-of-N so
# one stalled sample cannot fail the gate).
NEW_VS_OLD_MAX = 2.0
REPEATS_NEW = 2
REPEATS_OLD = 1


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


# --------------------------------------------------------------------------
# Scaled synthetic module (generated at runtime; engages every fused path).
# --------------------------------------------------------------------------

def _binding_id(name: str, reps: list) -> dict:
    return {
        "entity": "binding",
        "module": SCALE_MODULE,
        "name": name,
        "ns": "v",
        "unit": SCALE_UNIT,
    }


def _local(name: str, reps: list) -> dict:
    return {"entity": "binding", "name": name, "ns": "v"}


def _binder(ident: dict, reps: list, exported: bool) -> dict:
    return {"exported": exported, "id": ident, "reps": list(reps)}


def _var(name: str) -> dict:
    return {"var": {"entity": "binding", "name": name, "ns": "v"}}


def _lit(value: str) -> dict:
    return {"lit": {"l": "number", "type": "int", "value": value}}


def _op(name: str, args: list, result_reps: list) -> dict:
    return {
        "args": args,
        "e": "op",
        "op": {"k": "primop", "name": name},
        "result_reps": list(result_reps),
    }


def _app(fun: str, args: list) -> dict:
    return {
        "args": args,
        "e": "app",
        "fun": {
            "entity": "binding",
            "module": SCALE_MODULE,
            "name": fun,
            "ns": "v",
            "unit": SCALE_UNIT,
        },
    }


def _closure(args: list, body: dict, rep: str = "int") -> dict:
    return {
        "args": args,
        "body": body,
        "ccs": "none",
        "free": [],
        "kind": "closure",
        "type_reps": [rep],
        "update": "reentrant",
    }


def _scale_doc() -> dict:
    binds: list = []
    names: list = []
    for wi, (words, refs) in enumerate(SCALE_SHAPES):
        for i in range(SCALE_PER_SHAPE):
            leaf = "s%d_%d" % (wi, i)
            params: list = []
            reps: list = []
            for w in range(words):
                params.append(_binder(_local("%s_x%d" % (leaf, w), ["int"]), ["int"], False))
                reps.append("int")
            for r in range(refs):
                params.append(
                    _binder(_local("%s_r%d" % (leaf, r), ["lifted"]), ["lifted"], False)
                )
                reps.append("lifted")
            if words == 1:
                body: dict = _op("+#", [_var("%s_x0" % leaf), _lit("7")], ["int"])
            else:
                body = _op(
                    "+#",
                    [_var("%s_x0" % leaf), _var("%s_x%d" % (leaf, words - 1))],
                    ["int"],
                )
            rep = "lifted" if refs and not words else "int"
            binds.append(
                {
                    "binder": _binder(_binding_id(leaf, [rep]), [rep], True),
                    "rhs": _closure(params, body, rep),
                }
            )
            names.append(leaf)
    # Call chain over the (1,0) leaves so same-module direct-call emission
    # (and its memo/intake engagement) covers linked calls too.
    prev = names[0]
    for j, leaf in enumerate(names[1:]):
        if not leaf.startswith("s0_"):
            continue
        caller = "c%d" % j
        callee_body = _app(prev, [_var("%s_a" % caller)])
        binds.append(
            {
                "binder": _binder(_binding_id(caller, ["int"]), ["int"], True),
                "rhs": _closure(
                    [_binder(_local("%s_a" % caller, ["int"]), ["int"], False)],
                    callee_body,
                ),
            }
        )
        prev = caller
    binds.append(
        {
            "binder": _binder(_binding_id("entry", ["int"]), ["int"], True),
            "rhs": _closure(
                [_binder(_local("entry_n", ["int"]), ["int"], False)],
                _app(prev, [_var("entry_n")]),
            ),
        }
    )
    return {
        "bindings": [{"binds": binds, "kind": "bind", "rec": True}],
        "constructors": [],
        "externals": [],
        "format": "jstg",
        "interface": {"hash": "0" * 32, "imports": []},
        "module": {"name": SCALE_MODULE, "unit": SCALE_UNIT},
        "opt": "-O1",
        "opt_flags": [],
        "producer": {"frontend": "ghc-jvm-frontend", "ghc": "9.14"},
        "profile": {
            "jstg_abi": "jstg-2.2-draft",
            "machine_model": "jvm64",
            "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14",
            "word_bits": 64,
        },
        "requires": [],
        "tycons": [],
        "version": "2.2-draft",
    }


class Corpus:
    """One shared multi-module corpus (real fixtures + scaled module)."""

    _ready = False
    docs: list = []
    tmp: Path | None = None

    @classmethod
    def ensure(cls) -> list:
        if cls._ready:
            return cls.docs
        tmp = Path(tempfile.mkdtemp(prefix="intake-jar-p0-"))
        cls.tmp = tmp
        seen_modules: set = set()
        docs: list = []
        for rel in REAL_DOCS:
            src = REPO / rel
            assert src.is_file(), "missing fixture %s" % rel
            raw = src.read_bytes()
            try:
                module = _json.loads(raw)["module"]["name"]
            except (ValueError, KeyError) as e:
                raise AssertionError("unreadable fixture %s: %s" % (rel, e))
            if module in seen_modules:
                continue
            seen_modules.add(module)
            dst = tmp / ("%s.jstg.json" % module)
            dst.write_bytes(raw)
            docs.append(dst)
        scale = tmp / (SCALE_MODULE + ".jstg.json")
        scale.write_bytes(
            _json.dumps(_scale_doc(), sort_keys=True, separators=(",", ":")).encode()
        )
        cls.docs = docs + [scale]
        cls._ready = True
        return cls.docs


def _build_old_overlay(tmp: Path) -> Path:
    """Compile pre-change DocMemo+Main against new classes."""
    out = tmp / "old-classes"
    out.mkdir(exist_ok=True)
    sentinel = out / "ghcjvm/compiler/DocMemo.class"
    if sentinel.is_file():
        return out
    src = tmp / "old-src"
    src.mkdir(exist_ok=True)
    for rel, marker in (
        (DOCMEMO.relative_to(REPO), MARKER_DOCMEMO),
        (MAIN.relative_to(REPO), MARKER_MAIN),
    ):
        ref = _pre_change_ref(marker, rel)
        (src / Path(rel).name).write_text(_pre_change_text(ref, rel), encoding="utf-8")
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
        raise AssertionError("old overlay lacks DocMemo.class")
    if not (out / "ghcjvm/compiler/Main.class").is_file():
        raise AssertionError("old overlay lacks Main.class")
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


def _class_bytes(jar: Path) -> dict:
    with zipfile.ZipFile(jar) as archive:
        return {
            name: archive.read(name)
            for name in archive.namelist()
            if name.startswith("hs/") and name.endswith(".class")
        }


def _min_compile(cp: str, docs: list, repeats: int) -> tuple[float, Path]:
    tmp = Path(tempfile.mkdtemp(prefix="intake-jar-timing-"))
    best = float("inf")
    best_jar: Path | None = None
    for i in range(repeats):
        jar = tmp / ("batch-%d.jar" % i)
        rc, elapsed, out, err = _run_main(cp, jar, docs)
        _no_crash(out + err, "Main --jar")
        if rc != 0:
            raise AssertionError(
                "Main --jar exited %d:\n%s" % (rc, (out + err).decode()[-3000:])
            )
        if elapsed < best:
            best = elapsed
            best_jar = jar
    assert best_jar is not None
    return best, best_jar


class IntakeRegressionTests(unittest.TestCase):
    """Regression: the failing-first markers and byte-identical emission."""

    def test_markers_absent_pre_change_present_post_change(self):
        for rel, marker, pin in (
            (DOCMEMO.relative_to(REPO), MARKER_DOCMEMO, PIN_DOCMEMO),
            (MAIN.relative_to(REPO), MARKER_MAIN, PIN_MAIN),
        ):
            ref = _pre_change_ref(marker, rel)
            old = _pre_change_text(ref, rel)
            self.assertNotIn(marker, old, "pre-change %s already carried the Note" % rel)
            self.assertNotIn(pin, old, "pre-change %s already had %s" % (rel, pin))
            tree = (REPO / rel).read_text(encoding="utf-8")
            self.assertIn(marker, tree, "post-change %s lacks the Note" % rel)
            self.assertIn(pin, tree, "post-change %s lacks %s" % (rel, pin))

    def test_java_check_source_covers_triad(self):
        text = CHECK.read_text(encoding="utf-8")
        for pin in ("memoized", "stable under concurrent use",
                    "refuses", "Intake Memo Hash Reuse",
                    "Program JAR Write Throughput", "hashOf"):
            self.assertIn(pin, text, "Java check lacks %r" % pin)
        abi = ABI_CHECK.read_text(encoding="utf-8")
        self.assertIn("DocMemoIntakeCheck", abi,
                      "CompilerAbiCheck does not wire in DocMemoIntakeCheck")

    def test_java_check_fails_on_pre_change_classes(self):
        tmp = Path(tempfile.mkdtemp(prefix="intake-jar-regression-"))
        try:
            overlay = _build_old_overlay(tmp)
            proc = subprocess.run(
                [_java(), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-Xverify:all",
                 "-cp", _cp([overlay]), "ghcjvm.compiler.DocMemoIntakeCheck"],
                cwd=str(REPO),
                capture_output=True,
                timeout=CHECK_TIMEOUT,
            )
            blob = proc.stdout + proc.stderr
            _no_crash(blob, "pre-change check run")
            self.assertNotEqual(proc.returncode, 0,
                                "pre-change classes unexpectedly passed the new check")
            self.assertIn(b"FAIL", blob, "pre-change run reports no failing leg")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_emission_byte_identical_pre_vs_post(self):
        docs = Corpus.ensure()
        tmp = Path(tempfile.mkdtemp(prefix="intake-jar-identity-"))
        try:
            overlay = _build_old_overlay(tmp)
            _, new_jar = _min_compile(_cp(), docs, 1)
            _, old_jar = _min_compile(_cp([overlay]), docs, 1)
            new_classes = _class_bytes(new_jar)
            old_classes = _class_bytes(old_jar)
            self.assertTrue(new_classes, "no generated classes in new jar")
            self.assertEqual(set(new_classes), set(old_classes),
                             "generated class sets differ pre/post change")
            for name, new_bytes in new_classes.items():
                self.assertEqual(
                    new_bytes, old_classes[name],
                    "class %s differs pre/post change" % name)
            with zipfile.ZipFile(new_jar) as new_zip, zipfile.ZipFile(old_jar) as old_zip:
                self.assertEqual(sorted(new_zip.namelist()), sorted(old_zip.namelist()),
                                 "jar entry sets differ pre/post change")
                for name in new_zip.namelist():
                    self.assertEqual(new_zip.read(name), old_zip.read(name),
                                     "jar entry %s differs pre/post change" % name)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class IntakePositiveTests(unittest.TestCase):
    """Positive (``+``): the check passes and the graph compiles fast."""

    def test_committed_java_check_passes(self):
        proc = subprocess.run(
            [_java(), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-Xverify:all",
             "-cp", _cp(), "ghcjvm.compiler.DocMemoIntakeCheck"],
            cwd=str(REPO),
            capture_output=True,
            timeout=CHECK_TIMEOUT,
        )
        blob = proc.stdout + proc.stderr
        _no_crash(blob, "DocMemoIntakeCheck")
        self.assertEqual(proc.returncode, 0, blob.decode()[-2000:])
        self.assertIn(b"failures=0", proc.stdout)

    def test_multi_module_graph_compiles_under_ceiling(self):
        docs = Corpus.ensure()
        tmp = Path(tempfile.mkdtemp(prefix="intake-jar-positive-"))
        try:
            overlay = _build_old_overlay(tmp)
            new_min, new_jar = _min_compile(_cp(), docs, REPEATS_NEW)
            old_min, _ = _min_compile(_cp([overlay]), docs, REPEATS_OLD)
            print("compile-module-graph old_min=%.2fs new_min=%.2fs over %d docs"
                  % (old_min, new_min, len(docs)))
            self.assertLess(new_min, COMPILE_CEIL_S,
                            "multi-module compile %.2fs exceeds ceiling %.2fs"
                            % (new_min, COMPILE_CEIL_S))
            self.assertLessEqual(new_min, old_min * NEW_VS_OLD_MAX,
                                 "new %.2fs exceeds %.1fx old %.2fs"
                                 % (new_min, NEW_VS_OLD_MAX, old_min))
            new_classes = _class_bytes(new_jar)
            self.assertTrue(new_classes, "no generated classes")
            for name, raw in new_classes.items():
                self.assertTrue(raw.startswith(b"\xca\xfe\xba\xbe"),
                                "%s lacks classfile magic" % name)
            size = new_jar.stat().st_size
            self.assertTrue(0 < size <= 64 * 1024 * 1024, size)
            with zipfile.ZipFile(new_jar) as archive:
                names = archive.namelist()
            self.assertTrue(any(n.endswith(".link.json") for n in names),
                            "program jar lacks link manifests")
            self.assertEqual(names, sorted(names), "program jar entries not sorted")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class IntakeNegativeTests(unittest.TestCase):
    """Negative (``-``): corrupt inputs fail closed via the CLI."""

    def _refuses(self, name: str, blob: bytes) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="intake-jar-negative-"))
        try:
            source = tmp / (name + ".jstg.json")
            source.write_bytes(blob)
            output = tmp / "program.jar"
            proc = subprocess.run(
                [_java(), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-Xverify:all",
                 "-cp", _cp(), "ghcjvm.compiler.Main",
                 "--jar", str(output), str(source)],
                cwd=str(REPO),
                capture_output=True,
                timeout=COMPILE_TIMEOUT,
            )
            _no_crash(proc.stdout + proc.stderr, name)
            self.assertEqual(proc.returncode, 3,
                             "%s exited %d: %r" % (
                                 name, proc.returncode,
                                 (proc.stdout + proc.stderr).decode()[-500:]))
            self.assertEqual(proc.stdout, b"", name)
            expected = ("ghc-jvm-compiler: %s: " % source.name).encode()
            self.assertTrue(proc.stderr.startswith(expected),
                            proc.stderr.decode()[-500:])
            self.assertFalse(output.exists(), name)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def _control_bytes(self) -> bytes:
        docs = Corpus.ensure()
        return Path(docs[-1]).read_bytes()

    def _poly_bytes(self) -> bytes:
        doc = _scale_doc()
        bind = doc["bindings"][0]["binds"][0]
        scrutinee = bind["rhs"]["body"]
        bind["rhs"]["body"] = {
            "alt_type": {"t": "poly"},
            "alts": [
                {
                    "binders": [],
                    "con": {"c": "default"},
                    "rhs": scrutinee,
                }
            ],
            "binder": {
                "entity": "binding",
                "name": "scrut",
                "ns": "v",
            },
            "e": "case",
            "scrut": scrutinee,
        }
        return _json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()

    def test_truncated_refused(self):
        blob = self._control_bytes()
        self._refuses("truncated", blob[: len(blob) // 2])

    def test_bad_magic_refused(self):
        self._refuses("bad-magic", b"\xca\xfe\xba\xbe" + b"\x00" * 64)

    def test_negative_arity_refused(self):
        blob = self._poly_bytes()
        mutated = blob.replace(b'"t":"poly"', b'"arity":-1,"t":"multi"')
        self.assertNotEqual(mutated, blob)
        self._refuses("negative-arity", mutated)


if __name__ == "__main__":
    unittest.main()
