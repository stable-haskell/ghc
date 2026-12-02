# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the JSTG Reader
fail-closed audit (lane ``compiler-frontend-jstg-audit``).

Owned scope: ``jvm/compiler/src/ghcjvm/compiler/Reader.java`` (expression
front door), ``jvm/compiler/test/ghcjvm/compiler/ReaderFailClosedCheck.java``
and this file. ``Jstg.java`` (model), ``ghcjvm.rts.Json`` (canonical JSON)
and ``driver/DriverPipeline.java`` were audited and needed no change:
negative numbers, truncation, bad-magic bytes, and every other unknown tag
already refuse with typed diagnostics; the two genuine gaps closed here are
(1) an unknown alternative tag (``"c":"bogus-tag"``) silently accepted into
an ``Alt`` with null payloads, and (2) contradictory extra keys on literal
and alt-type shapes (a ``number`` carrying ``bits``, a ``poly`` carrying
``arity``, a ``default`` carrying ``lit``) silently ignored.

* regression: the pre-change ``Reader.java`` (resolved from git history via
  the parent-before-marker rule, falling back to ``HEAD`` when uncommitted)
  contains neither the ``V6.4: unknown alt con`` refusal nor the
  ``V7.2 literal`` / ``V6.4 alt type`` / ``V6.4 alt con`` key discipline,
  while the repaired tree contains all four; the committed
  ``ReaderFailClosedCheck`` fails on the old tree
  (``unknown alt con: corrupt input was accepted``) and passes on the new
  one (67 checks).
* positive (``+``): the committed Java check passes end to end (valid
  control plus every boundary shape: all alternative tags and alt-types,
  every literal payload, vec reps, version-gated ``dead_end``/empty-alts/
  opt-facts), and the real ``Main --jar`` CLI compiles a valid control
  document to a bounded JAR holding a real ``cafebabe`` class, quietly.
* negative (``-``): via the real ``Main --jar`` CLI, the unknown-alt-con
  and literal-extra-keys mutants, a truncated document, classfile-magic
  binary input, and a negative-arity document all exit 3 with an empty
  stdout, a one-line ``ghc-jvm-compiler: <file>: <diagnostic>`` stderr, no
  emitted output, and zero crash markers; negative numbers refuse at the
  JSON layer (canonical JSON has no ``-``), never as an uncaught exception.
"""

from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
READER = REPO / "jvm/compiler/src/ghcjvm/compiler/Reader.java"
CHECK = (
    REPO / "jvm/compiler/test/ghcjvm/compiler/ReaderFailClosedCheck.java"
)
MARKER = "V6.4: unknown alt con "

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

MODULE = "ReaderTriadProbe"
CLASSDIR = "hs/main/%s.class" % MODULE


def _java() -> str:
    exe = shutil.which("java")
    if exe is None:
        raise AssertionError("java not on PATH")
    return exe


def _cp() -> str:
    parts = [
        REPO / ".build/jvm/rts",
        REPO / ".build/jvm/compiler",
        REPO / ".build/jvm/compiler-test",
    ]
    missing = [str(p) for p in parts if not p.is_dir()]
    if missing:
        raise AssertionError("missing built classes: %s" % missing)
    return ":".join(str(p) for p in parts)


def _global(name: str) -> dict:
    return {
        "entity": "binding",
        "module": MODULE,
        "name": name,
        "ns": "v",
        "unit": "main",
    }


def _local(name: str, ord: int) -> dict:
    return {"entity": "binding", "name": name, "ns": "v", "ord": ord}


def _number(value: str) -> dict:
    return {"l": "number", "type": "int", "value": value}


def _binder(ident: dict, reps: list, exported: bool) -> dict:
    return {"exported": exported, "id": ident, "reps": list(reps)}


def _poly_default_body() -> dict:
    rhs = {"e": "lit", "lit": _number("1")}
    alt = {"binders": [], "con": {"c": "default"}, "rhs": rhs}
    scrut = {"e": "lit", "lit": _number("42")}
    return {
        "alt_type": {"t": "poly"},
        "alts": [alt],
        "binder": _binder(_local("scrut", 0), ["lifted"], False),
        "e": "case",
        "scrut": scrut,
    }


def _doc(version: str = "2.0-draft") -> dict:
    closure = {
        "args": [_binder(_local("seed", 1), ["int"], False)],
        "body": _poly_default_body(),
        "ccs": "dont-care",
        "free": [],
        "kind": "closure",
        "type_reps": ["int"],
        "update": "reentrant",
    }
    group = {
        "binds": [
            {
                "binder": _binder(_global("entry"), ["lifted"], True),
                "rhs": closure,
            }
        ],
        "kind": "bind",
        "rec": False,
    }
    return {
        "bindings": [group],
        "constructors": [],
        "externals": [],
        "format": "jstg",
        "interface": {"hash": "a" * 32, "imports": []},
        "module": {"name": MODULE, "unit": "main"},
        "opt": "-O0",
        "opt_flags": [],
        "producer": {"frontend": "reader-audit-triad", "ghc": "probe"},
        "profile": {
            "jstg_abi": "jstg-" + version,
            "machine_model": "jvm64",
            "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14",
            "word_bits": 64,
        },
        "requires": [],
        "tycons": [],
        "version": version,
    }


def _render(doc: dict) -> bytes:
    return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()


def _closure(doc: dict) -> dict:
    return doc["bindings"][0]["binds"][0]["rhs"]


def _case(doc: dict) -> dict:
    return _closure(doc)["body"]


def _run_main(source: Path, output: Path) -> subprocess.CompletedProcess:
    return subprocess.run(
        [
            _java(),
            "-Xmx1g",
            "-XX:ActiveProcessorCount=4",
            "-cp",
            _cp(),
            "ghcjvm.compiler.Main",
            "--jar",
            str(output),
            str(source),
        ],
        cwd=str(REPO),
        capture_output=True,
        timeout=180,
    )


def _no_crash(blob: bytes, where: str) -> None:
    text = blob.decode("utf-8", "replace")
    for marker in CRASH_MARKERS:
        if marker in text:
            raise AssertionError("%s carries crash marker %r" % (where, marker))


class ReaderAuditRegressionTests(unittest.TestCase):
    """Regression: the exact failing-first reproducer and its marker."""

    def test_marker_absent_pre_change_present_post_change(self):
        proc = subprocess.run(
            ["git", "log", "-n", "1", "--reverse", "--format=%P",
             "-S", MARKER, "--", str(READER)],
            cwd=str(REPO),
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        parent = proc.stdout.strip().split()[:1]
        ref = parent[0] if parent else "HEAD"
        show = subprocess.run(
            ["git", "show", "%s:%s" % (
                ref, READER.relative_to(REPO).as_posix())],
            cwd=str(REPO),
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(show.returncode, 0, show.stderr)
        self.assertNotIn(MARKER, show.stdout,
                         "pre-change Reader already refused unknown alt cons")
        tree = READER.read_text(encoding="utf-8")
        for pin in (MARKER, "V7.2 literal", "V6.4 alt type",
                    "V6.4 alt con"):
            self.assertIn(pin, tree, "post-change Reader lacks %r" % pin)

    def test_java_check_source_covers_triad(self):
        text = CHECK.read_text(encoding="utf-8")
        for pin in ("unknown alt con", "V7.2 literal: keys ",
                    "negative arity", "bad-magic", "truncated document",
                    "Main status3/empty stdout/field diagnostic"):
            self.assertIn(pin, text, "Java check lacks %r" % pin)


class ReaderAuditPositiveTests(unittest.TestCase):
    """Positive (``+``): valid and boundary inputs compile cleanly."""

    def test_committed_java_check_passes(self):
        proc = subprocess.run(
            [_java(), "-Xmx256m", "-XX:ActiveProcessorCount=4",
             "-cp", _cp(), "ghcjvm.compiler.ReaderFailClosedCheck"],
            cwd=str(REPO),
            capture_output=True,
            timeout=300,
        )
        blob = proc.stdout + proc.stderr
        _no_crash(blob, "ReaderFailClosedCheck")
        self.assertEqual(proc.returncode, 0, blob.decode()[-2000:])
        self.assertIn(b"checks passed", proc.stdout)

    def test_main_cli_compiles_valid_control_quietly(self):
        tmp = Path(tempfile.mkdtemp(prefix="reader-triad-positive-"))
        try:
            source = tmp / "control.jstg.json"
            source.write_bytes(_render(_doc()))
            output = tmp / "program.jar"
            proc = _run_main(source, output)
            _no_crash(proc.stdout + proc.stderr, "valid control")
            self.assertEqual(proc.returncode, 0, proc.stderr.decode())
            self.assertEqual(proc.stdout, b"")
            self.assertEqual(proc.stderr, b"")
            self.assertTrue(output.is_file())
            size = output.stat().st_size
            self.assertTrue(0 < size <= 1_048_576, size)
            with zipfile.ZipFile(output) as archive:
                names = archive.namelist()
            self.assertIn(CLASSDIR, names)
            with zipfile.ZipFile(output) as archive:
                magic = archive.read(CLASSDIR)[:4]
            self.assertEqual(magic, b"\xca\xfe\xba\xbe")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class ReaderAuditNegativeTests(unittest.TestCase):
    """Negative (``-``): corrupt inputs fail closed via the CLI."""

    def _refuses(
        self, name: str, blob: bytes, fragment: str, exact: bool = False
    ) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="reader-triad-negative-"))
        try:
            source = tmp / (name + ".jstg.json")
            source.write_bytes(blob)
            output = tmp / "absent-parent" / "program.jar"
            self.assertFalse((tmp / "absent-parent").exists())
            proc = _run_main(source, output)
            _no_crash(proc.stdout + proc.stderr, name)
            self.assertEqual(proc.returncode, 3,
                             "%s exited %d: %r" % (
                                 name, proc.returncode,
                                 (proc.stdout + proc.stderr).decode()[-500:]))
            self.assertEqual(proc.stdout, b"", name)
            expected = ("ghc-jvm-compiler: %s: %s\n" % (
                source.name, fragment)).encode()
            if exact:
                self.assertEqual(proc.stderr, expected,
                                 proc.stderr.decode()[-500:])
            else:
                self.assertTrue(proc.stderr.startswith(expected[:-1]),
                                proc.stderr.decode()[-500:])
            self.assertFalse((tmp / "absent-parent").exists(), name)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_unknown_alt_con_refused(self):
        doc = _doc()
        _case(doc)["alts"][0]["con"] = {"c": "bogus-tag"}
        self._refuses("unknown-alt-con", _render(doc),
                       "V6.4: unknown alt con bogus-tag", exact=True)

    def test_literal_extra_keys_refused(self):
        doc = _doc()
        _case(doc)["scrut"]["lit"] = {
            "bits": "00",
            "l": "number",
            "type": "int",
            "value": "42",
        }
        self._refuses("number-extra-bits", _render(doc),
                       "V7.2 literal: keys ")

    def test_truncated_refused(self):
        blob = _render(_doc())
        self._refuses("truncated", blob[: len(blob) // 2], "V1.1: ")

    def test_bad_magic_refused(self):
        self._refuses("bad-magic", b"\xca\xfe\xba\xbe" + b"\x00" * 64,
                       "V1.1: ")

    def test_negative_arity_refused(self):
        blob = _render(_doc()).replace(b'"t":"poly"', b'"arity":-1,"t":"multi"')
        self.assertNotEqual(blob, _render(_doc()))
        self._refuses("negative-arity", blob, "V1.1: ")


if __name__ == "__main__":
    unittest.main()
