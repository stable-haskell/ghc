# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for lane ``perf-driver-boot-publish-speed-p0``.

Owns ``jvm/compiler/src/ghcjvm/compiler/driver/BootArchive.java``,
``jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java``,
``jvm/compiler/src/ghcjvm/compiler/driver/Publish.java``,
``jvm/compiler/src/ghcjvm/compiler/driver/Resources.java``,
``jvm/compiler/src/ghcjvm/compiler/driver/SourceCompile.java``,
``jvm/compiler/test/ghcjvm/compiler/driver/DriverBootPublishSpeedCheck.java``
and this file. ``Publish.java`` (single atomic rename, hashed before the
move) and ``SourceCompile.java`` (pure argv assembly, zero file I/O) were
audited and needed no logic change: neither performs index scans,
digest passes, or temp copies on the build path.

Driver-throughput slice (INV-QUAL-006: zero benchmark, symbol, or
constant special-casing — every hash reads the exact current bytes of
whatever path it is given, keyed by content alone, with no size/mtime
memo and no fixture-name branches):

* ``Resources.java``: ``sha256Hex(Path)`` streams through a 64 KiB
  buffer (byte-identical hex, no ``readAllBytes`` resizing copies of
  multi-megabyte jars); ``loadBootlibDocs`` hashes the boot documents
  in parallel while existence checks and digest comparison stay
  sequential in index order (first-failure attribution deterministic);
  ``toolHashes`` hashes the five independent tool files in parallel and
  assembles in the fixed key order. Fail-closed behavior is identical
  (same messages, same missing/changed refusals).
* ``BootArchive.java``: jar and index digests stream through the shared
  hasher (no heap copy of the archive); every mismatch still resolves
  to absent (fail-open to the full compile, never an exception).
* ``DriverPipeline.java``: ``hashDocuments`` hashes independent fresh
  documents in parallel in document order through the streaming hasher;
  the SHA-256 probe preserves the exact refusal contract.
* ``Publish.java`` / ``SourceCompile.java``: anchor-only (the publish
  digest already delegates to the streaming hasher; source-compile
  performs no I/O).

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* Corpus: real committed fixture documents (opaque hash input, never
  compiled) plus deterministic buffer-boundary blobs (0 B .. 3 MiB
  around the 64 KiB streaming window) — a real multi-file hashing
  graph, not a benchmark kernel.
* Regression: the pre-change sources (resolved from git history via the
  parent-before-marker rule, falling back to ``HEAD`` when uncommitted)
  lack the ``Note [Driver boot publish throughput]`` anchor while the
  tree carries it, and still materialize full buffers in the hot hash
  paths; the committed Java check run against the post-change tree
  exits 0 (structural pins fail first on the old shape).
* Positive (``+``): the committed Java check passes under
  ``-Xverify:all`` (streaming == one-shot digests, ordered and
  hammer-stable multi-document hashing, bound-archive discovery over a
  fake install tree, atomic publish with the true digest); repeat runs
  are byte-identical modulo OS-assigned temp names; wall times stay
  under generous absolute ceilings.
* Negative (``-``): a tampered jar, wrong manifest version, missing
  sidecar, drifted index, and skewed producer binding all resolve to
  absent; missing/changed boot inputs refuse loudly; no leg prints a
  crash marker.
"""

from __future__ import annotations

import hashlib
import importlib.util as _importlib_util
import shutil
import subprocess
import sys as _sys
import tempfile
import time
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
DRIVER = REPO / "jvm/compiler/src/ghcjvm/compiler/driver"
OWNED = (
    "BootArchive.java",
    "DriverPipeline.java",
    "Publish.java",
    "Resources.java",
    "SourceCompile.java",
)
CHECK = REPO / "jvm/compiler/test/ghcjvm/compiler/driver/DriverBootPublishSpeedCheck.java"

MARKER = "Note [Driver boot publish throughput]"
SEE_MARKER = "See Note [Driver boot publish throughput]"
STREAM_PIN = "newInputStream"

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

# Real committed fixture documents, hashed as opaque bytes (never compiled).
REAL_DOCS = (
    "jvm/compiler/test/ghcjvm/compiler/fixtures/stable/StableFreeOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/memmove-copy/MemmoveCopyOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/annotatereg/AnnotateRegOk.jstg.json",
    "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivInt64Ok.jstg.json",
)

CHECK_TIMEOUT = 300
# Absolute ceiling (generous tripwire: the check hashes kilobytes, so
# anything near this bound means a hang, not a regression).
CHECK_CEIL_S = 240.0


def _java() -> str:
    exe = shutil.which("java")
    if exe is None:
        raise AssertionError("java not on PATH (lane requires JDK 25)")
    return exe


def _cp() -> str:
    parts = [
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


def _schema_file(tmp: Path) -> Path:
    # Sparse checkouts may not materialize schemas/; provision the exact
    # HEAD blob bytes (byte-identical to the tree) for the fake install
    # tree the Java check discovers.
    proc = subprocess.run(
        ["git", "show", "HEAD:schemas/jstg-v2.schema.json"],
        cwd=str(REPO),
        capture_output=True,
        timeout=60,
    )
    if proc.returncode != 0 or not proc.stdout:
        raise AssertionError("cannot provision schema blob: %s" % proc.stderr.decode()[-500:])
    out = tmp / "jstg-v2.schema.json"
    out.write_bytes(proc.stdout)
    return out


def _run_check() -> tuple[int, float, bytes, bytes]:
    start = time.monotonic()
    with tempfile.TemporaryDirectory(prefix="dbps-schema-") as tmp:
        schema = _schema_file(Path(tmp))
        proc = subprocess.run(
            [_java(), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-Xverify:all",
             "-cp", _cp(), "ghcjvm.compiler.driver.DriverBootPublishSpeedCheck",
             str(schema)],
            cwd=str(REPO),
            capture_output=True,
            timeout=CHECK_TIMEOUT,
        )
    return proc.returncode, time.monotonic() - start, proc.stdout, proc.stderr


class RegressionTests(unittest.TestCase):
    """Regression: the failing-first structural pins."""

    def test_markers_absent_pre_change_present_post_change(self):
        for name in OWNED:
            rel = Path("jvm/compiler/src/ghcjvm/compiler/driver") / name
            ref = _pre_change_ref(MARKER, rel)
            old = _pre_change_text(ref, rel)
            self.assertNotIn(
                MARKER, old, "pre-change %s already carried the Note" % name)
            tree = (REPO / rel).read_text(encoding="utf-8")
            self.assertIn(MARKER, tree, "post-change %s lacks the Note" % name)
            if name == "Resources.java":
                self.assertIn(MARKER, tree)
            else:
                self.assertIn(SEE_MARKER, tree)

    def test_hot_paths_stream_post_change(self):
        tree = (DRIVER / "Resources.java").read_text(encoding="utf-8")
        self.assertIn(STREAM_PIN, tree, "file hasher streams post-change")
        for name, pins in (
            ("BootArchive.java",
             ("Resources.sha256Hex(jar)", "Resources.sha256Hex(resources.bootlibIndex())")),
            ("DriverPipeline.java", ("Resources.sha256Hex(documents.get(i))",)),
        ):
            text = (DRIVER / name).read_text(encoding="utf-8")
            for pin in pins:
                self.assertIn(pin, text, "post-change %s lacks %s" % (name, pin))
        # The old shape materialized full buffers in the hot hash paths.
        for name, shape in (
            ("Resources.java", "Files.readAllBytes(file)"),
            ("BootArchive.java", "sha256Hex(jarBytes)"),
            ("DriverPipeline.java", "Files.readAllBytes(document)"),
        ):
            rel = Path("jvm/compiler/src/ghcjvm/compiler/driver") / name
            ref = _pre_change_ref(MARKER, rel)
            old = _pre_change_text(ref, rel)
            self.assertIn(shape, old,
                          "pre-change %s materialized full buffers" % name)

    def test_check_file_present(self):
        self.assertTrue(CHECK.is_file(), "committed Java check present")


class PositiveTests(unittest.TestCase):
    """Positive (+): the committed check passes, deterministically."""

    def test_java_check_green(self):
        rc, elapsed, out, err = _run_check()
        _no_crash(out + err, "DriverBootPublishSpeedCheck")
        self.assertEqual(
            rc, 0, "check exited %d:\n%s" % (rc, (out + err).decode()[-3000:]))
        text = out.decode("utf-8", "replace")
        self.assertIn("DriverBootPublishSpeedCheck: 7/7 legs green", text)
        for leg in ("regression anchors", "regression streaming",
                    "positive digests", "positive hashDocuments",
                    "positive discover+publish", "negative discover",
                    "negative refusals"):
            self.assertIn(leg, text, "leg line missing: %s" % leg)
        self.assertLess(elapsed, CHECK_CEIL_S,
                        "check took %.1fs (ceiling %.0fs)" % (elapsed, CHECK_CEIL_S))

    def test_repeat_runs_byte_identical(self):
        first = _run_check()
        second = _run_check()
        self.assertEqual(first[0], 0, (first[2] + first[3]).decode()[-2000:])
        self.assertEqual(second[0], 0, (second[2] + second[3]).decode()[-2000:])
        # OS-assigned temp names (createTempDirectory suffix, nanoTime fake
        # homes) vary per run; only long digit runs differ, so redact them
        # before comparing. Every leg line must otherwise match exactly.
        import re as _re

        def _normalized(blob: bytes) -> bytes:
            return _re.sub(rb"\d{5,}", b"#", blob)

        self.assertEqual(_normalized(first[2]), _normalized(second[2]),
                         "repeat runs must print identical stdout")

    def test_real_fixtures_stable_under_hashlib(self):
        # Independent read-stability probe over the same committed corpus
        # the Java check hashes: two reads, identical digests, 64-hex shape.
        for rel in REAL_DOCS:
            src = REPO / rel
            self.assertTrue(src.is_file(), "missing committed fixture %s" % rel)
            first = hashlib.sha256(src.read_bytes()).hexdigest()
            second = hashlib.sha256(src.read_bytes()).hexdigest()
            self.assertEqual(first, second, "unstable read: %s" % rel)
            self.assertRegex(first, r"^[0-9a-f]{64}$")


class NegativeTests(unittest.TestCase):
    """Negative (-): mismatching inputs refuse without crashes."""

    def test_refusal_legs_run_without_crash_markers(self):
        rc, _, out, err = _run_check()
        self.assertEqual(rc, 0, (out + err).decode()[-2000:])
        _no_crash(out + err, "DriverBootPublishSpeedCheck")
        text = out.decode("utf-8", "replace")
        for line in ("tampered jar refuses open", "wrong manifest version refuses open",
                     "missing sidecar refuses open", "drifted index refuses open",
                     "producer skew refuses open", "missing doc refuses",
                     "changed doc refuses"):
            self.assertIn(line, text, "refusal evidence missing: %s" % line)
        self.assertNotIn("FAILED", text)

    def test_non_json_manifest_refuses_open(self):
        # A manifest that is not JSON at all must resolve to absent, never
        # throw: the committed Java check drives this exact shape through
        # the real discovery entry point.
        rc, _, out, _ = _run_check()
        self.assertEqual(rc, 0)
        self.assertIn("non-JSON manifest refuses open",
                      out.decode("utf-8", "replace"))


def _load(name: str):
    spec = _importlib_util.spec_from_file_location(
        name, REPO / "scripts" / (name + ".py"))
    mod = _importlib_util.module_from_spec(spec)
    _sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


class AuditTests(unittest.TestCase):
    """Audit: the lint oracle reports no Note findings in owned files."""

    def test_lint_note_graph_clean(self):
        # Lint the whole compiler tree so cross-file See Note targets
        # (e.g. PkgCasDriverCache) resolve, then judge only owned files —
        # the same scoping sibling triads use.
        findings, _ = lint.lint_roots([str(REPO / "jvm" / "compiler")])
        owned_names = {*OWNED, CHECK.name, Path(__file__).name}
        offenders = [f for f in findings
                     if f["rule"] in ("note-duplicate", "note-dangling")
                     and Path(f["path"]).name in owned_names]
        self.assertEqual(offenders, [])


if __name__ == "__main__":
    unittest.main()
