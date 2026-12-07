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

Fail-closed inputs (w194-06 hardening, Note [Fail-closed inputs] in
``jvm/validator/src/ghcjvm/validator/Validator.java``): the validator is
the gate every untrusted input crosses, so malformed or oversized inputs
are refused with attributed findings and never escape as exceptions. The
JSTG contract is a tree of JSON values, so validator-domain analogues of
classfile hazards apply: null bytes are not a JSON object (``V1.3``),
corrupt/truncated/non-canonical bytes refuse as ``V1.1``/``V1.3``,
over-deep nesting exhausts the heap and refuses under the ``V1.1``
resource gate instead of leaking ``OutOfMemoryError``. (Reference-identity
cycles cannot occur: every reference is a by-value identity table entry,
and 30k-iteration mutation fuzzing plus wide/deep/large shape probes found
no other escape.) Regression legs pin the two pre-fix escapes (null
``NullPointerException``, deep-nesting ``OutOfMemoryError``); positive
legs keep large-but-sane documents (1500 bindings, 800-deep valid lets)
validating clean; negative legs sweep corrupt and truncated bytes.

Bounds: ``javac``/``java`` lanes only, ``/tmp`` scratch, no network, no
fixture writes. Per-case java heap<=2g, ActiveProcessorCount=4. The
harness links nothing native, so no ``-optl-lcrypto``/CAS flag is needed
on either macOS or Linux; it runs under ``nix develop --offline`` on both.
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
    byte[] data = "@NULL@".equals(args[0])
        ? null
        : java.nio.file.Files.readAllBytes(java.nio.file.Path.of(args[0]));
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

    def run_java(self, data: bytes | None) -> tuple[str, list[tuple[str, str]]]:
        # A None input exercises Validator.validate(null) via the @NULL@
        # driver sentinel; anything else is validated from a case file.
        # No native linking happens on either lane (pure javac/java), so no
        # platform crypto flags are needed on macOS or Linux.
        if data is None:
            argv = "@NULL@"
        else:
            case = self.scratch / "case.bin"
            case.write_bytes(data)
            argv = str(case)
        proc = subprocess.run(
            [self.java, "-Xmx2g", "-XX:ActiveProcessorCount=4",
             "-cp", str(self.classes), "W180ValidatorDriver", argv],
            capture_output=True, text=True, timeout=JAVA_TIMEOUT, env=self.env)
        self.assertEqual(proc.returncode, 0, "java driver crashed:\n%s" % proc.stderr[-2000:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, proc.stdout, "uncaught exception leaked for %r" % (data[:80] if data is not None else None,))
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

    # -- fail-closed inputs: regression legs (pre-fix escapes) -----------

    def test_regression_null_input_refused_fail_closed(self) -> None:
        # Repro (INV-QUAL-007 regression leg): pre-fix, Validator.validate
        # threw NullPointerException on a null argument and the driver
        # printed THREW. A null input is not a JSON object, so it must now
        # refuse as V1.3 at the document root with no exception text.
        verdict, findings = self.run_java(None)
        self.assertEqual(verdict, "INVALID")
        self.assertEqual(findings, [("V1.3", "#")])

    def test_regression_deep_nesting_refused_as_v11(self) -> None:
        # Repro (INV-QUAL-007 regression leg): pre-fix, a valid-shaped
        # document nested 40000 lets deep escaped the validator as an
        # uncaught OutOfMemoryError (eager per-level path strings retain
        # ~quadratic live state, past the 2g per-case heap long before
        # Depth.MAX_DEPTH could fire). It must now refuse under the V1.1
        # resource gate at the document root: INVALID, one finding, no
        # THREW, zero driver exit. The verdict is heap-relative by design
        # (as with the StackOverflowError arm); the harness pins -Xmx2g.
        deep = deep_lets_document(40000, valid_binds=False)
        verdict, findings = self.run_java(deep)
        self.assertEqual(verdict, "INVALID")
        self.assertEqual(findings, [("V1.1", "#")])

    # -- fail-closed inputs: positive legs (large-but-sane stays valid) ---

    def test_positive_large_binding_table_validates_clean(self) -> None:
        # Positive (+) leg: a valid 1500-binding table (~0.5MB) validates
        # clean well inside the per-case heap: oversized-input handling must
        # not refuse sane documents.
        doc = lib_doc("2.3-draft")
        doc["bindings"] = [bind_group(glob_ident("g%d" % k)) for k in range(1500)]
        verdict, findings = self.run_java(render(doc))
        self.assertEqual((verdict, findings), ("VALID", []), findings)

    def test_positive_deep_valid_lets_validate_clean(self) -> None:
        # Positive (+) leg: 800-deep lets with exactly one well-formed bind
        # each (distinct binder, trivial closure rhs) validate clean: depth
        # alone is not a refusal below the resource gate.
        deep = deep_lets_document(800, valid_binds=True)
        verdict, findings = self.run_java(deep)
        self.assertEqual((verdict, findings), ("VALID", []), findings)

    # -- fail-closed inputs: negative legs (corrupt/truncated bytes) ------

    def test_negative_corrupt_bytes_refused_fail_closed(self) -> None:
        # Negative (-) leg: corrupt byte-level inputs refuse with attributed
        # V1.1/V1.3 findings and zero uncaught exceptions. Rule pins below
        # are the engine's deterministic verdicts (probed pre-commit).
        mutants = [
            (b"", "V1.3"), (b"{", "V1.3"), (b"\x00", "V1.3"),
            (b"null", "V1.3"), (b"-1", "V1.3"), (b"1.5", "V1.3"),
            (b"1e3", "V1.3"), (b"2147483648", "V1.3"),
            (b"\xef\xbb\xbf{}", "V1.1"), (b"{}\n", "V1.1"),
            (b" ", "V1.3"), (b'"\xff"', "V1.3"), (b'"\xc3', "V1.3"),
            (b'{"a":1,"a":1}', "V1.1"), (b'{"b":1,"a":1}', "V1.1"),
        ]
        for data, rule in mutants:
            with self.subTest(data=data):
                findings = self.assert_refused(data, [rule])
                self.assertEqual(findings[0][1], "#")

    def test_negative_truncated_valid_prefix_refused(self) -> None:
        # Negative (-) leg: every strict prefix of a valid canonical
        # document is itself refused fail-closed (never VALID, never a
        # throw): a cut document is either non-canonical or not an object.
        doc = lib_doc("2.3-draft")
        doc["bindings"] = [bind_group(glob_ident("f"))]
        whole = render(doc)
        cuts = {1, len(whole) // 4, len(whole) // 2, 3 * len(whole) // 4, len(whole) - 1}
        for cut in sorted(cuts):
            with self.subTest(cut=cut):
                self.assert_refused(whole[:cut], None)


def deep_lets_document(depth: int, valid_binds: bool) -> bytes:
    """Render a ``depth``-deep let-nesting around a trivial body.

    Built iteratively at the byte level (no deep Python recursion): the
    shallow document renders once, then the rendered body value is wrapped
    in ``depth`` let layers by splicing exact canonical fragments. With
    ``valid_binds`` each layer carries exactly one well-formed bind
    (distinct ``x<k>`` binder, trivial closure rhs, innermost body an app
    of the global); otherwise each layer carries empty binds. Key order in
    every spliced fragment is canonical (binds < body < e < rec).
    """
    gid = glob_ident("g")
    inner = render(app_body(gid))
    anchor = b'"body":' + inner
    doc = lib_doc("2.3-draft")
    doc["bindings"] = [bind_group(gid)]
    base = render(doc)
    assert base.count(anchor) == 1, "body anchor must be unique"
    if valid_binds:
        rhs = render(closure_rhs(app_body(gid)))

        def pre(k: int) -> bytes:
            return (b'{"binds":[{"binder":{"id":'
                    b'{"entity":"binding","name":"x' + str(k).encode("ascii")
                    + b'","ns":"v","ord":0},"reps":["lifted"]},"rhs":'
                    + rhs + b'}],"body":')
    else:
        def pre(k: int) -> bytes:  # noqa: ARG001
            return b'{"binds":[],"body":'
    post = b',"e":"let","rec":false}'
    body = inner
    for k in range(depth):
        body = pre(k) + body + post
    return base.replace(anchor, b'"body":' + body, 1)


if __name__ == "__main__":
    unittest.main()
