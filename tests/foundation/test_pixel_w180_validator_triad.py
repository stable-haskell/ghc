# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for w180-14 (validator opt-facts).

Owns only ``jvm/validator/`` behavior, exercised end to end through the
compiled Java engine (``ghcjvm.validator.Validator``) against byte-level
documents built by the in-test canonical renderer below.

Regression: a mistyped 2.3-draft optimization fact (``tag_sig: 42``) used
to be refused one phase early as ``V5.1`` by the structure walk, while the
normative oracle (``jstg2/validate.py``, which strips every reference to a
non-leaf definition via ``validate._strip``) validates fact values only in
semantics as ``V-opt``. The exact pre-fix reproducer must now come back as
an ordered refusal carrying ``V-opt`` at the fact path. See
Note [Stripped opt-fact values] in ``jvm/validator/src/ghcjvm/validator/JstgSchema.java``.

Positive (``+``): the valid corpus is preserved -- minimal documents for
every accepted contract version (``2.0-draft`` through ``2.3-draft``), a
``2.3-draft`` top-level binding carrying every valid optimization fact,
and a let-nested binding carrying valid facts all validate clean.

Negative (``-``): every mistyped, misplaced, mis-sized, or mis-versioned
fact is refused fail-closed as ``V-opt`` at the fact path with zero
uncaught exceptions -- no ``THREW`` marker, no ``Exception in thread``,
no ``NullPointerException``/``IndexOutOfBounds`` text, no nonzero driver
exit. In particular a non-array ``one_shot`` (where the oracle duck-types
strings and throws ``TypeError`` on numbers) and a bare-string
``strictness`` (which the oracle would duck-type character by character)
are refused: the spec fixes arrays of booleans / ``S``-``L``-``A`` tokens.
Stripping is value-only: an unknown key on a binds[] entry is still
refused structurally as ``V5.1``.

Bounds: ``javac``/``java`` lanes only, ``/tmp`` scratch, no network, no
fixture writes. Per-case java heap<=2g, ActiveProcessorCount=4.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SOURCES = REPO / "jvm" / "validator" / "src"

JAVAC_TIMEOUT = 240
JAVA_TIMEOUT = 180

DRIVER = """\
import ghcjvm.validator.Finding;
import ghcjvm.validator.Validation;
import ghcjvm.validator.Validator;

public class W180ValidatorDriver {
  private static String esc(String s) {
    return s.replace("\\\\", "\\\\\\\\").replace("\\t", "\\\\t").replace("\\n", "\\\\n")
        .replace("\\r", "\\\\r");
  }

  public static void main(String[] args) throws Exception {
    byte[] data = java.nio.file.Files.readAllBytes(java.nio.file.Path.of(args[0]));
    try {
      Validation v = Validator.validate(data);
      System.out.println(v.isValid() ? "VALID" : "INVALID");
      for (Finding f : v.findings()) {
        System.out.println(esc(f.rule()) + "\\t" + esc(f.path()));
      }
    } catch (Throwable t) {
      System.out.println("THREW " + t);
    }
  }
}
"""

CRASH_MARKERS = (
    "THREW",
    "Exception in thread",
    "java.lang.NullPointerException",
    "java.lang.IndexOutOfBoundsException",
    "StringIndexOutOfBoundsException",
)


def render(value) -> bytes:
    """Minimal canonical-JSON renderer (ASCII-only test content)."""
    if isinstance(value, bool):
        return b"true" if value else b"false"
    if isinstance(value, int):
        assert 0 <= value < 2**31, value
        return str(value).encode("ascii")
    if isinstance(value, str):
        out = ['"'.encode("ascii")]
        for ch in value:
            code = ord(ch)
            assert code < 0x80, ch
            if ch == '"':
                out.append(b'\\"')
            elif ch == "\\":
                out.append(b"\\\\")
            elif code < 0x20:
                out.append(("\\u%04x" % code).encode("ascii"))
            else:
                out.append(ch.encode("ascii"))
        out.append(b'"')
        return b"".join(out)
    if isinstance(value, list):
        return b"[" + b",".join(render(item) for item in value) + b"]"
    if isinstance(value, dict):
        items = sorted(value.items(), key=lambda kv: kv[0])
        return b"{" + b",".join(render(k) + b":" + render(v) for k, v in items) + b"}"
    raise AssertionError("no canonical form for %r" % (value,))


def lib_doc(version="2.2-draft"):
    """Minimal document the engine accepts (mirrors the parity harness)."""
    return {
        "bindings": [], "constructors": [], "externals": [], "format": "jstg",
        "interface": {"hash": "0" * 32, "imports": []},
        "module": {"name": "M", "unit": "main"},
        "opt": "-O1", "opt_flags": [],
        "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-" + version, "machine_model": "jvm64",
                    "profile_id": "stable-ghc-9.14",
                    "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "requires": [], "tycons": [], "version": version,
    }


def glob_ident(name):
    return {"entity": "binding", "module": "M", "name": name, "ns": "v",
            "unit": "main"}


def local_ident(name, ord=0):
    return {"entity": "binding", "name": name, "ns": "v", "ord": ord}


def app_body(fun):
    return {"args": [], "e": "app", "fun": dict(fun)}


def closure_rhs(body, args=()):
    return {"args": list(args),
            "body": body, "ccs": "dont-care", "free": [], "kind": "closure",
            "update": "reentrant"}


def bind_group(iid, rhs=None, extra=None):
    bind = {"binder": {"exported": True, "id": iid, "reps": ["lifted"]},
            "rhs": rhs or closure_rhs(app_body(iid))}
    if extra:
        bind.update(extra)
    return {"binds": [bind], "kind": "bind", "rec": False}


def unescape(field: str) -> str:
    out: list[str] = []
    i = 0
    while i < len(field):
        c = field[i]
        if c == "\\" and i + 1 < len(field):
            nxt = field[i + 1]
            out.append({"t": "\t", "n": "\n", "r": "\r", "\\": "\\"}.get(nxt, nxt))
            i += 2
        else:
            out.append(c)
            i += 1
    return "".join(out)


class W180Validator(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        javac = shutil.which("javac")
        java = shutil.which("java")
        if javac is None or java is None:
            raise unittest.SkipTest("pinned JDK toolchain not on PATH")
        cls.java = java
        cls.scratch = Path(tempfile.mkdtemp(prefix="validator-w180-", dir="/tmp"))
        cls.classes = cls.scratch / "classes"
        cls.classes.mkdir()
        (cls.scratch / "W180ValidatorDriver.java").write_text(DRIVER, encoding="utf-8")
        env = dict(os.environ)
        env["TMPDIR"] = str(cls.scratch)
        sources = [str(p) for p in SOURCES.rglob("*.java")]
        proc = subprocess.run(
            [javac, "-d", str(cls.classes), *sources,
             str(cls.scratch / "W180ValidatorDriver.java")],
            capture_output=True, text=True, timeout=JAVAC_TIMEOUT, env=env)
        if proc.returncode != 0:
            raise AssertionError("lane javac failed:\n%s" % proc.stderr)
        cls.env = env

    def run_java(self, data: bytes) -> tuple[str, list[tuple[str, str]]]:
        case = self.scratch / "case.bin"
        case.write_bytes(data)
        proc = subprocess.run(
            [self.java, "-Xmx2g", "-XX:ActiveProcessorCount=4",
             "-cp", str(self.classes), "W180ValidatorDriver", str(case)],
            capture_output=True, text=True, timeout=JAVA_TIMEOUT, env=self.env)
        self.assertEqual(proc.returncode, 0, "java driver crashed:\n%s" % proc.stderr[-2000:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, proc.stdout, "uncaught exception leaked for %r" % data[:80])
        self.assertNotIn("Exception", proc.stderr)
        lines = proc.stdout.split("\n")
        self.assertTrue(lines[-1] == "" and lines[0] in ("VALID", "INVALID"))
        out: list[tuple[str, str]] = []
        for line in lines[1:-1]:
            rule, path = (unescape(f) for f in line.split("\t"))
            out.append((rule, path))
        return lines[0], out

    def assert_refused(self, data: bytes, rules) -> list[tuple[str, str]]:
        verdict, findings = self.run_java(data)
        self.assertEqual(verdict, "INVALID", "corrupt input accepted: %r" % data[:120])
        self.assertTrue(findings, "refusal without findings: %r" % data[:120])
        for rule, _ in findings:
            self.assertTrue(rule.startswith("V"), "non-attributed finding: %r" % rule)
        if rules is not None:
            self.assertEqual([f[0] for f in findings], rules)
        return findings

    # -- regression leg: the pre-fix V5.1 mis-attribution ------------------

    def test_regression_mistyped_tag_sig_refused_as_vopt(self) -> None:
        # Repro (INV-QUAL-007 regression leg): pre-fix, the structure walk
        # resolved the optTagSig reference and refused ``tag_sig: 42`` as
        # ``V5.1``; the oracle strips fact values and reports ``V-opt``.
        doc = lib_doc("2.3-draft")
        doc["bindings"] = [bind_group(glob_ident("f"), extra={"tag_sig": 42})]
        verdict, findings = self.run_java(render(doc))
        self.assertEqual(verdict, "INVALID")
        self.assertEqual([(f[0], f[1]) for f in findings],
                         [("V-opt", "#/bindings/0/binds/0/tag_sig")])

    # -- positive legs: the valid corpus is preserved ---------------------

    def test_positive_minimal_documents_validate_clean(self) -> None:
        # Positive (+) leg: every accepted contract version validates clean.
        for version in ("2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"):
            verdict, findings = self.run_java(render(lib_doc(version)))
            self.assertEqual((verdict, findings), ("VALID", []), version)

    def test_positive_valid_opt_facts_top_level(self) -> None:
        # Positive (+) leg: every valid fact on a 2.3 top-level binding.
        doc = lib_doc("2.3-draft")
        arg = {"id": local_ident("a"), "reps": ["lifted"]}
        rhs = closure_rhs(app_body(glob_ident("f")), args=[arg])
        doc["bindings"] = [bind_group(
            glob_ident("f"), rhs=rhs,
            extra={"tag_sig": "whnf", "cpr": "none",
                   "one_shot": [True], "strictness": ["S"]})]
        verdict, findings = self.run_java(render(doc))
        self.assertEqual((verdict, findings), ("VALID", []), findings)

    def test_positive_valid_opt_facts_let_nested(self) -> None:
        # Positive (+) leg: valid facts on a let-nested binding.
        body = app_body(glob_ident("f"))
        let_bind = {"binder": {"id": local_ident("x"), "reps": ["lifted"]},
                    "rhs": closure_rhs(dict(body)),
                    "tag_sig": "con_tag_3", "one_shot": [], "strictness": []}
        doc = lib_doc("2.3-draft")
        doc["bindings"] = [bind_group(glob_ident("f"))]
        doc["bindings"][0]["binds"][0]["rhs"]["body"] = {
            "e": "let", "rec": False, "binds": [let_bind], "body": body}
        verdict, findings = self.run_java(render(doc))
        self.assertEqual((verdict, findings), ("VALID", []), findings)

    # -- negative legs: mistyped facts refuse fail-closed as V-opt --------

    def test_negative_mistyped_fact_values_refused_as_vopt(self) -> None:
        # Negative (-) leg: mistyped values refuse under V-opt at the fact
        # path (never V5.1/V6.1, never a throw).
        mutants = [
            ({"tag_sig": 42}, "tag_sig"),
            ({"tag_sig": "bogus"}, "tag_sig"),
            ({"cpr": "bogus"}, "cpr"),
            ({"cpr": 7}, "cpr"),
            ({"one_shot": [True, "x"]}, "one_shot"),
            ({"strictness": ["S", "Q"]}, "strictness"),
        ]
        for extra, key in mutants:
            with self.subTest(extra=extra):
                doc = lib_doc("2.3-draft")
                doc["bindings"] = [bind_group(glob_ident("f"), extra=extra)]
                findings = self.assert_refused(render(doc), ["V-opt"])
                self.assertEqual(findings[0][1], "#/bindings/0/binds/0/" + key)

    def test_negative_non_array_facts_refused_fail_closed(self) -> None:
        # Negative (-) leg: non-array one_shot/strictness refuse fail-closed.
        # The oracle duck-types strings here (and throws TypeError on
        # numbers); the spec fixes arrays, so V-opt refuses either shape.
        for extra, key in [({"one_shot": "x"}, "one_shot"),
                           ({"one_shot": 42}, "one_shot"),
                           ({"strictness": "S"}, "strictness")]:
            with self.subTest(extra=extra):
                doc = lib_doc("2.3-draft")
                doc["bindings"] = [bind_group(glob_ident("f"), extra=extra)]
                findings = self.assert_refused(render(doc), ["V-opt"])
                self.assertEqual(findings[0][1], "#/bindings/0/binds/0/" + key)

    def test_negative_fact_arity_refused_as_vopt(self) -> None:
        # Negative (-) leg: a fact array whose length misses the closure
        # arity refuses under V-opt (no extra type finding piles on).
        doc = lib_doc("2.3-draft")
        doc["bindings"] = [bind_group(glob_ident("f"), extra={"one_shot": [True]})]
        findings = self.assert_refused(render(doc), ["V-opt"])
        self.assertEqual(findings[0][1], "#/bindings/0/binds/0/one_shot")

    def test_negative_facts_on_old_version_gate_per_key(self) -> None:
        # Negative (-) leg: facts on a 2.2 document refuse once per present
        # key at the fact path, with no value findings behind the gate.
        doc = lib_doc("2.2-draft")
        doc["bindings"] = [bind_group(
            glob_ident("f"),
            extra={"tag_sig": "whnf", "cpr": "none"})]
        verdict, findings = self.run_java(render(doc))
        self.assertEqual(verdict, "INVALID")
        self.assertEqual(findings, [
            ("V-opt", "#/bindings/0/binds/0/tag_sig"),
            ("V-opt", "#/bindings/0/binds/0/cpr")])

    def test_negative_one_shot_on_con_rhs_needs_closure(self) -> None:
        # Negative (-) leg: one_shot on a constructor RHS refuses (closure
        # placement), against a fully valid constructor table.
        tid = {"entity": "tycon", "module": "M", "name": "T", "ns": "t",
               "unit": "main"}
        cid = {"entity": "constructor", "module": "M", "name": "C", "ns": "d",
               "unit": "main"}
        doc = lib_doc("2.3-draft")
        doc["tycons"] = [{"id": tid, "constructors": [{"id": cid, "tag": 1}]}]
        doc["constructors"] = [{"id": cid, "rep_arity": 0, "tag": 1,
                                "tycon": tid, "field_reps": []}]
        rhs = {"args": [], "ccs": "dont-care", "con": cid, "kind": "con"}
        doc["bindings"] = [bind_group(glob_ident("f"), rhs=rhs,
                                      extra={"one_shot": [True]})]
        findings = self.assert_refused(render(doc), ["V-opt"])
        self.assertEqual(findings[0][1], "#/bindings/0/binds/0/one_shot")

    def test_negative_unknown_bind_key_still_structural(self) -> None:
        # Negative (-) leg: stripping is value-only -- an unknown key on a
        # binds[] entry is still refused structurally as V5.1.
        doc = lib_doc("2.3-draft")
        doc["bindings"] = [bind_group(glob_ident("f"), extra={"zzz": 1})]
        findings = self.assert_refused(render(doc), ["V5.1"])
        self.assertEqual(findings[0][1], "#/bindings/0/binds/0")


if __name__ == "__main__":
    unittest.main()
