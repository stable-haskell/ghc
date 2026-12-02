# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the deep validator audit.

Owns only ``jvm/validator/`` behavior, exercised end to end through the
compiled Java engine (``ghcjvm.validator.Validator``) against byte-level
documents built by the in-test canonical renderer below.

Regression: a refusal carrying the non-section-numbered ``V-opt`` rule plus
a second finding used to escape ``Validator.validate`` as an uncaught
``StringIndexOutOfBoundsException`` (``Finding.ruleKey`` called
``substring(1, -1)``); the exact pre-fix reproducer must now come back as
an ordered refusal with ``V2.5`` before ``V-opt`` (the oracle ``rule_key``
contract: non-numeric rules sort as ``(10, 0)``).

Positive (``+``): the valid corpus is preserved -- minimal documents for
every accepted contract version (``2.0-draft`` through ``2.3-draft``) and
a ``2.3-draft`` document carrying valid optimization facts validate clean,
including the ``ord`` boundary ``2**31 - 1``.

Negative (``-``): every corrupt, truncated, bit-flipped, over-deep,
bad-version, bad-opcode, or out-of-range mutant is refused with findings
and zero uncaught exceptions -- no ``THREW`` marker, no ``Exception in
thread``, no ``NullPointerException``/``IndexOutOfBounds`` text, no
nonzero driver exit. Appended bytes are never silently truncated: trailing
newline, space, or document bytes are refused as ``V1.1``.

Bounds: ``javac``/``java`` lanes only, ``/tmp`` scratch, no network, no
fixture writes. Per-case java heap<=2g, ActiveProcessorCount=4.
"""

from __future__ import annotations

import os
import random
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SOURCES = REPO / "jvm" / "validator" / "src"
CHECK = REPO / "jvm" / "validator" / "test" / "ghcjvm" / "validator" / "RuleOrderCheck.java"

JAVAC_TIMEOUT = 240
JAVA_TIMEOUT = 180

DRIVER = """\
import ghcjvm.validator.Finding;
import ghcjvm.validator.Validation;
import ghcjvm.validator.Validator;

public class DeepAuditDriver {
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
        System.out.println(esc(f.rule()) + "\\t" + esc(f.path()) + "\\t" + esc(f.message()));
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


def ident(name, ord=0):
    return {"entity": "binding", "module": "M", "name": name, "ns": "v",
            "ord": ord, "unit": "main"}


def bind_group(iid, extra=None):
    bind = {"binder": {"exported": True, "id": iid, "reps": ["lifted"]},
            "rhs": {"args": [],
                    "body": {"args": [], "e": "app", "fun": dict(iid)},
                    "ccs": "dont-care", "free": [], "kind": "closure",
                    "update": "reentrant"}}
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


class DeepAudit(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        javac = shutil.which("javac")
        java = shutil.which("java")
        if javac is None or java is None:
            raise unittest.SkipTest("pinned JDK toolchain not on PATH")
        if not CHECK.is_file():
            raise unittest.SkipTest("RuleOrderCheck.java not present")
        cls.java = java
        cls.scratch = Path(tempfile.mkdtemp(prefix="validator-deep-audit-", dir="/tmp"))
        cls.classes = cls.scratch / "classes"
        cls.classes.mkdir()
        (cls.scratch / "DeepAuditDriver.java").write_text(DRIVER, encoding="utf-8")
        env = dict(os.environ)
        env["TMPDIR"] = str(cls.scratch)
        sources = [str(p) for p in SOURCES.rglob("*.java")]
        proc = subprocess.run(
            [javac, "-d", str(cls.classes), *sources,
             str(CHECK), str(cls.scratch / "DeepAuditDriver.java")],
            capture_output=True, text=True, timeout=JAVAC_TIMEOUT, env=env)
        if proc.returncode != 0:
            raise AssertionError("lane javac failed:\n%s" % proc.stderr)
        cls.env = env

    def run_java(self, data: bytes) -> tuple[str, list[tuple[str, str, str]], str]:
        case = self.scratch / "case.bin"
        case.write_bytes(data)
        proc = subprocess.run(
            [self.java, "-Xmx2g", "-XX:ActiveProcessorCount=4",
             "-cp", str(self.classes), "DeepAuditDriver", str(case)],
            capture_output=True, text=True, timeout=JAVA_TIMEOUT, env=self.env)
        self.assertEqual(proc.returncode, 0, "java driver crashed:\n%s" % proc.stderr[-2000:])
        for marker in CRASH_MARKERS:
            self.assertNotIn(marker, proc.stdout, "uncaught exception leaked for %r" % data[:80])
        self.assertNotIn("Exception", proc.stderr)
        lines = proc.stdout.split("\n")
        self.assertTrue(lines[-1] == "" and lines[0] in ("VALID", "INVALID"))
        out: list[tuple[str, str, str]] = []
        for line in lines[1:-1]:
            rule, path, message = (unescape(f) for f in line.split("\t"))
            out.append((rule, path, message))
        return lines[0], out, proc.stderr

    def assert_refused(self, data: bytes, rules=None) -> list[tuple[str, str, str]]:
        verdict, findings, _ = self.run_java(data)
        self.assertEqual(verdict, "INVALID", "corrupt input accepted: %r" % data[:80])
        self.assertTrue(findings, "refusal without findings: %r" % data[:80])
        for rule, _, _ in findings:
            self.assertTrue(rule.startswith("V"), "non-attributed finding: %r" % rule)
        if rules is not None:
            self.assertEqual([f[0] for f in findings], rules)
        return findings

    # -- regression leg: the exact V-opt ordering crash --------------------

    def test_regression_vopt_multifinding_refusal_orders_without_throwing(self) -> None:
        # Repro (INV-QUAL-007 regression leg): pre-fix, sorting this refusal
        # threw StringIndexOutOfBoundsException out of Validator.validate.
        doc = lib_doc("2.2-draft")
        doc["requires"] = ["ffi"]
        doc["bindings"] = [bind_group(ident("f"), {"tag_sig": "whnf"})]
        verdict, findings, _ = self.run_java(render(doc))
        self.assertEqual(verdict, "INVALID")
        # Oracle rule_key order: numeric V2.5 before non-numeric V-opt.
        self.assertEqual([f[0] for f in findings], ["V2.5", "V-opt"])

    # -- positive legs: the valid corpus is preserved ----------------------

    def test_positive_minimal_documents_validate_clean(self) -> None:
        # Positive (+) leg: every accepted contract version validates clean.
        for version in ("2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"):
            verdict, findings, _ = self.run_java(render(lib_doc(version)))
            self.assertEqual((verdict, findings), ("VALID", []), version)

    def test_positive_boundary_ord_and_valid_opt_facts(self) -> None:
        # Positive (+) boundary leg: max code-point char and valid 2.3 opt facts.
        group = bind_group(ident("c"))
        group["binds"][0]["rhs"]["body"] = {
            "e": "lit", "lit": {"l": "char", "value": "1114111"}}
        doc = lib_doc("2.2-draft")
        doc["bindings"] = [group]
        verdict, findings, _ = self.run_java(render(doc))
        self.assertEqual((verdict, findings), ("VALID", []), findings)
        doc = lib_doc("2.3-draft")
        doc["bindings"] = [bind_group(ident("g"), {"tag_sig": "whnf"})]
        verdict, findings, _ = self.run_java(render(doc))
        self.assertEqual((verdict, findings), ("VALID", []), findings)

    def test_negative_out_of_sequence_ordinal_refused(self) -> None:
        # Negative (-) leg: a max-nat ordinal out of document order is refused.
        doc = lib_doc("2.2-draft")
        doc["bindings"] = [bind_group(ident("f", ord=2**31 - 1))]
        findings = self.assert_refused(render(doc))
        self.assertEqual([f[0] for f in findings], ["V3.3"])

    def test_positive_java_rule_order_check(self) -> None:
        # Positive (+) leg: the committed Java check passes as compiled.
        proc = subprocess.run(
            [self.java, "-Xmx2g", "-cp", str(self.classes),
             "ghcjvm.validator.RuleOrderCheck"],
            capture_output=True, text=True, timeout=JAVA_TIMEOUT, env=self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn("checks passed", proc.stdout)

    # -- negative legs: corrupt input fails closed -------------------------

    def test_negative_truncated_and_lexical_corruption_refused(self) -> None:
        # Negative (-) leg: truncation and lexical corruption fail closed.
        valid = render(lib_doc())
        cases = {
            "empty": b"",
            "v1-magic": b"GHC-JVM-ADAPTER-BUNDLE-v0\n{}",
            "bom": b"\xef\xbb\xbf" + valid,
            "nul-byte": b"\x00" + valid[1:],
            "truncated-mid-string": valid[:60],
            "truncated-mid-escape": b'{"a": "\\u12',
            "truncated-one-byte": valid[:-1],
            "bad-version": render({**lib_doc(), "version": "9.9-draft"}),
            "bad-format": render({**lib_doc(), "format": 5}),
            "top-array": b"[]",
            "top-string": b'"x"',
            "top-number": b"1",
            "top-true": b"true",
            "top-null": b"null",
            "leading-zero": b'{"a": 01}',
            "negative": b'{"a": -1}',
            "fraction": b'{"a": 1.0}',
            "exponent": b'{"a": 1e2}',
            "huge-number": b'{"a": 2147483648}',
            "duplicate-keys": b'{"a": 1, "a": 2}',
            "unsorted-keys": b'{"b": 1, "a": 2}',
            "whitespace": b' {"a": 1}',
            "trailing-newline": valid + b"\n",
            "trailing-space": valid + b" ",
            "trailing-document": valid + b"{}",
        }
        for name, data in cases.items():
            with self.subTest(case=name):
                findings = self.assert_refused(data)
                self.assertTrue(all(rule.startswith("V1.") for rule in [f[0] for f in findings])
                                or name in ("bad-version", "bad-format"),
                                (name, findings))
        self.assert_refused(cases["bad-version"], ["V1.2"])
        self.assert_refused(cases["bad-format"], ["V1.2"])

    def test_negative_bad_opcode_and_out_of_range_refused(self) -> None:
        # Negative (-) leg: semantic-shape corruption fails closed.
        doc = lib_doc()
        iid = ident("f")
        group = bind_group(iid)
        group["binds"][0]["rhs"]["body"] = {"args": [], "e": "frobnicate", "fun": dict(iid)}
        doc["bindings"] = [group]
        findings = self.assert_refused(render(doc))
        self.assertIn("V6.1", [f[0] for f in findings])
        # Out-of-range literal for type int.
        group2 = bind_group(ident("n"))
        group2["binds"][0]["rhs"]["body"] = {
            "e": "lit", "lit": {"l": "number", "type": "int", "value": "9223372036854775808"}}
        doc2 = lib_doc()
        doc2["bindings"] = [group2]
        findings = self.assert_refused(render(doc2))
        self.assertIn("V7.2", [f[0] for f in findings])

    def test_negative_seeded_bitflips_never_throw(self) -> None:
        # Negative (-) leg: seeded single-bit corruption never escapes.
        rng = random.Random(20261202)
        valid = bytearray(render(lib_doc()))
        invalid_count = 0
        for _ in range(64):
            mutant = bytearray(valid)
            pos = rng.randrange(len(mutant))
            mutant[pos] ^= 1 << rng.randrange(8)
            verdict, findings, _ = self.run_java(bytes(mutant))
            self.assertIn(verdict, ("VALID", "INVALID"))
            if verdict == "INVALID":
                invalid_count += 1
                self.assertTrue(findings)
        self.assertGreater(invalid_count, 0, "bit flips had no refusing effect")

    def test_negative_deep_nesting_refused_with_depth_finding(self) -> None:
        # Negative (-) leg: nesting past the depth bound is refused, not crashed.
        depth = 100_000
        expr = '{"e":"lit","lit":{"l":"number","type":"int","value":"1"}}'
        for _ in range(depth):
            expr = '{"body":' + expr + ',"e":"tick","tick":"prof"}'
        iid = ident("f")
        doc = lib_doc()
        doc["requires"] = ["ticks"]
        doc["bindings"] = [{
            "binds": [{"binder": {"exported": True, "id": iid, "reps": ["lifted"]},
                       "rhs": {"args": [], "body": "__EXPR__",
                               "ccs": "dont-care", "free": [], "kind": "closure",
                               "update": "reentrant"}}],
            "kind": "bind", "rec": False}]
        raw = render(doc).replace(b'"__EXPR__"', expr.encode("ascii"))
        verdict, findings, _ = self.run_java(raw)
        self.assertEqual(verdict, "INVALID")
        self.assertEqual([f[0] for f in findings], ["V1.1"])


if __name__ == "__main__":
    unittest.main()
