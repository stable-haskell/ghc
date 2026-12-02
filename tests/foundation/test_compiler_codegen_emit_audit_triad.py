# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the compiler-codegen
emit audit (lane ``compiler-codegen-emit-audit``).

Owned scope: ``jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java``
(shared width/constant-divisor emitters),
``jvm/compiler/test/ghcjvm/compiler/CodegenEmitAuditCheck.java`` and this
file. ``Codegen.java`` (limit enforcement), ``CodegenCtx.java``,
``ClassLimits.java``, ``ColdArmOutlining.java`` and ``FrameBridge.java``
were audited and needed no change: method/pool/method-count guards are
enforced pre-build and measured post-build, cold-arm lifting stays inline
unless every free reference resolves, and the frame bridge already fails
unreadable sidecars closed. The one lint-scoped ``dangling See`` in
``Codegen.java`` is a subtree artefact (its target Note lives in
``ghcjvm.rts.Thunk``, outside the ``jvm/compiler`` lint scope), not a
missing anchor.

* regression: the pre-change ``EmitterSupport.java`` (resolved from git
  history via the parent-before-marker rule, falling back to ``HEAD``
  when uncommitted) contains neither the
  ``Note [Constant-Divisor and Width Preconditions]`` anchor nor the
  width/divisor refusals, while the repaired tree contains all five;
  the committed ``CodegenEmitAuditCheck`` run against the pre-change
  emitter exits nonzero (out-of-contract widths silently accepted, a
  zero divisor escaping as a bare ``ArithmeticException``) and passes
  on the new one.
* positive (``+``): the committed Java check passes end to end (every
  valid width/divisor emits verifier-clean bytecode executed through
  hidden classes: signed quot/rem/floor-div/floor-mod over 15 divisors
  x 13 dividends, word power-of-two quot/rem, and exact narrowing over
  7 widths x both signs x 9 values), the refusal is atomic (a refused
  emitter leaves the builder usable), and the real ``Main --jar`` CLI
  compiles a valid control document to a bounded JAR holding a real
  ``cafebabe`` class, quietly.
* negative (``-``): via the real ``Main --jar`` CLI, a truncated
  document, classfile-magic binary input, and a negative-arity document
  all exit 3 with an empty stdout, a one-line
  ``ghc-jvm-compiler: <file>: <diagnostic>`` stderr, no emitted output,
  and zero crash markers; at the emitter level every out-of-contract
  width and divisor is refused with ``IllegalArgumentException`` (never
  a bare ``ArithmeticException`` or silent wrong code).
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
EMITTER = REPO / "jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java"
CHECK = REPO / "jvm/compiler/test/ghcjvm/compiler/CodegenEmitAuditCheck.java"
ABI_CHECK = REPO / "jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java"
MARKER = "Note [Constant-Divisor and Width Preconditions]"

GUARDS = (
    "outside 1..64",
    "must satisfy isMagicDivisor",
    "zero divisor must keep the raising ldiv emitter",
    "must satisfy isPow2Divisor",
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

MODULE = "EmitAuditTriadProbe"
CLASSDIR = "hs/main/%s.class" % MODULE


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
    ]
    missing = [p for p in parts if not Path(p).is_dir()]
    if missing:
        raise AssertionError("missing built classes: %s" % missing)
    return ":".join(parts)


def _pre_change_ref() -> str:
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", MARKER, "--", str(EMITTER.relative_to(REPO))],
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


def _pre_change_text(ref: str) -> str:
    show = subprocess.run(
        ["git", "show", "%s:%s" % (ref, EMITTER.relative_to(REPO).as_posix())],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=60,
    )
    if show.returncode != 0:
        raise AssertionError(show.stderr)
    return show.stdout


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


def _doc() -> dict:
    import json as _json

    closure = {
        "args": [_binder(_local("seed", 1), ["int"], False)],
        "body": {
            "alt_type": {"t": "poly"},
            "alts": [
                {
                    "binders": [],
                    "con": {"c": "default"},
                    "rhs": {"e": "lit", "lit": _number("1")},
                }
            ],
            "binder": _binder(_local("scrut", 0), ["lifted"], False),
            "e": "case",
            "scrut": {"e": "lit", "lit": _number("42")},
        },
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
        "producer": {"frontend": "emit-audit-triad", "ghc": "probe"},
        "profile": {
            "jstg_abi": "jstg-2.0-draft",
            "machine_model": "jvm64",
            "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14",
            "word_bits": 64,
        },
        "requires": [],
        "tycons": [],
        "version": "2.0-draft",
    }


def _render(doc: dict) -> bytes:
    import json as _json

    return _json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()


def _run_main(source: Path, output: Path) -> "subprocess.CompletedProcess[bytes]":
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


def _run_check(cp: str) -> "subprocess.CompletedProcess[bytes]":
    return subprocess.run(
        [
            _java(),
            "-Xmx1g",
            "-XX:ActiveProcessorCount=4",
            "-cp",
            cp,
            "ghcjvm.compiler.CodegenEmitAuditCheck",
        ],
        cwd=str(REPO),
        capture_output=True,
        timeout=300,
    )


def _no_crash(blob: bytes, where: str) -> None:
    text = blob.decode("utf-8", "replace")
    for marker in CRASH_MARKERS:
        if marker in text:
            raise AssertionError("%s carries crash marker %r" % (where, marker))


class EmitAuditRegressionTests(unittest.TestCase):
    """Regression: the exact failing-first reproducer and its marker."""

    def test_marker_absent_pre_change_present_post_change(self):
        ref = _pre_change_ref()
        old = _pre_change_text(ref)
        self.assertNotIn(MARKER, old,
                         "pre-change EmitterSupport already carried the audit Note")
        for guard in GUARDS:
            self.assertNotIn(guard, old,
                             "pre-change EmitterSupport already refused: %r" % guard)
        tree = EMITTER.read_text(encoding="utf-8")
        self.assertIn(MARKER, tree, "post-change EmitterSupport lacks the Note")
        for guard in GUARDS:
            self.assertIn(guard, tree, "post-change EmitterSupport lacks %r" % guard)

    def test_java_check_source_covers_triad(self):
        text = CHECK.read_text(encoding="utf-8")
        for pin in ("magicFor(0) refuses", "emitQuotWordPow2(",
                    "emitRemWordPow2(", "zero constant divisor",
                    "Constant-Divisor and Width Preconditions",
                    "refused narrow leaves a usable builder",
                    "defineHiddenClass"):
            self.assertIn(pin, text, "Java check lacks %r" % pin)
        abi = ABI_CHECK.read_text(encoding="utf-8")
        self.assertIn("CodegenEmitAuditCheck", abi,
                      "CompilerAbiCheck does not wire in CodegenEmitAuditCheck")

    def test_java_check_fails_on_pre_change_emitter(self):
        ref = _pre_change_ref()
        tmp = Path(tempfile.mkdtemp(prefix="emit-audit-regression-"))
        try:
            src = tmp / "EmitterSupport.java"
            src.write_text(_pre_change_text(ref), encoding="utf-8")
            out = tmp / "old-classes"
            out.mkdir()
            comp = subprocess.run(
                [_javac(), "-cp", str(REPO / ".build/jvm/compiler"),
                 "-d", str(out), str(src)],
                cwd=str(REPO),
                capture_output=True,
                timeout=180,
            )
            self.assertEqual(comp.returncode, 0, comp.stderr.decode()[-2000:])
            proc = _run_check(_cp([out]))
            blob = proc.stdout + proc.stderr
            _no_crash(blob, "pre-change check run")
            self.assertNotEqual(
                proc.returncode, 0,
                "pre-change emitter unexpectedly passed the new check")
            self.assertIn(b"FAIL", blob,
                          "pre-change run reports no failing leg")
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class EmitAuditPositiveTests(unittest.TestCase):
    """Positive (``+``): valid and boundary inputs emit exact code."""

    def test_committed_java_check_passes(self):
        proc = _run_check(_cp())
        blob = proc.stdout + proc.stderr
        _no_crash(blob, "CodegenEmitAuditCheck")
        self.assertEqual(proc.returncode, 0, blob.decode()[-2000:])
        self.assertIn(b"failures=0", proc.stdout)

    def test_main_cli_compiles_valid_control_quietly(self):
        tmp = Path(tempfile.mkdtemp(prefix="emit-audit-positive-"))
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


class EmitAuditNegativeTests(unittest.TestCase):
    """Negative (``-``): corrupt inputs fail closed via the CLI."""

    def _refuses(
        self, name: str, blob: bytes, fragment: str, exact: bool = False
    ) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="emit-audit-negative-"))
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
