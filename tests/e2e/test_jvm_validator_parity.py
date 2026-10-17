# SPDX-License-Identifier: Apache-2.0
"""JVM validator parity for five normative-attribution repairs.

Differential tests: each case runs the same bytes through the Python oracle
(jstg2.validate) and the Java engine (jvm/validator, compiled with the pinned
javac into /tmp scratch) and asserts identical findings. The discriminators
pin the five repaired defects:

1. altType prim rep is stripped (any), checked by the walk (V8.1);
2. oneOf messages attribute to the relative branch (no generic fallback);
3. integer literals accept a trailing LF exactly like Python int;
4. ordinal scopes key on the (ns, parent, name) triple (no NUL collision);
5. header format/version report every unequal value as V1.2, and the lenient
   probe matches Python json on escapes, numbers, and NaN/Infinity (V1.1 vs
   V1.3 attribution).

Bounds: javac/java lanes only, /tmp scratch, no network, existing fixtures
are read far (never written). Per-case java heap<=2g, ActiveProcessorCount=4.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
from jstg2 import canonical, validate  # noqa: E402

FIXTURES = ROOT / "jstg2" / "fixtures"
SOURCES = ROOT / "jvm" / "validator" / "src"

JAVAC_TIMEOUT = 240
JAVA_TIMEOUT = 120

DRIVER = """\
import ghcjvm.validator.Finding;
import ghcjvm.validator.Validation;
import ghcjvm.validator.Validator;

public class ParityDriver {
  private static String esc(String s) {
    return s.replace("\\\\", "\\\\\\\\").replace("\\t", "\\\\t").replace("\\n", "\\\\n").replace("\\r", "\\\\r");
  }

  public static void main(String[] args) throws Exception {
    byte[] data = java.nio.file.Files.readAllBytes(java.nio.file.Path.of(args[0]));
    Validation v = Validator.validate(data);
    for (Finding f : v.findings()) {
      System.out.println(esc(f.rule()) + "\\t" + esc(f.path()) + "\\t" + esc(f.message()));
    }
    System.out.println(v.isValid() ? "VALID" : "INVALID");
  }
}
"""


def lib_doc() -> dict:
    """Minimal JSTG document the oracle accepts with empty sections."""
    return {
        "bindings": [], "constructors": [], "externals": [], "format": "jstg",
        "interface": {"hash": "0" * 32, "imports": []},
        "module": {"name": "M", "unit": "main"},
        "opt": "-O1", "opt_flags": [],
        "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
                    "profile_id": "stable-ghc-9.14",
                    "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "requires": [], "tycons": [], "version": "2.2-draft",
    }


def ident(name: str, parent: str | None = None, ns: str = "v") -> dict:
    out = {"entity": "binding", "module": "M", "name": name, "ns": ns,
           "ord": 0, "unit": "main"}
    if parent is not None:
        out["parent"] = parent
    return out


def bind_group(iid: dict) -> dict:
    return {"binds": [{"binder": {"exported": True, "id": iid, "reps": ["lifted"]},
             "rhs": {"args": [],
                     "body": {"args": [], "e": "app", "fun": dict(iid)},
                     "ccs": "dont-care", "free": [], "kind": "closure",
                     "update": "reentrant"}}],
            "kind": "bind", "rec": False}


def case_group(iid: dict, rep: str) -> dict:
    return {"binds": [{"binder": {"exported": True, "id": iid, "reps": ["lifted"]},
             "rhs": {"args": [{"id": {"entity": "binding", "name": "x",
                                              "ns": "v", "ord": 0},
                                       "reps": ["int"]}],
                     "body": {"alt_type": {"rep": rep, "t": "prim"},
                              "alts": [{"binders": [], "con": {"c": "default"},
                                        "rhs": {"e": "lit", "lit": {
                                            "l": "number", "type": "int",
                                            "value": "1"}}}],
                              "binder": {"id": {"entity": "binding",
                                                "name": "w", "ns": "v",
                                                "ord": 0},
                                         "reps": ["int"]},
                              "e": "case",
                              "scrut": {"args": [], "e": "app",
                                        "fun": {"entity": "binding",
                                                "name": "x", "ns": "v",
                                                "ord": 0}}},
                     "ccs": "dont-care", "free": [], "kind": "closure",
                     "update": "reentrant"}}],
            "kind": "bind", "rec": False}


def lit_group(iid: dict, lit: dict) -> dict:
    return {"binds": [{"binder": {"exported": True, "id": iid, "reps": ["lifted"]},
             "rhs": {"args": [],
                     "body": {"e": "lit", "lit": lit},
                     "ccs": "dont-care", "free": [], "kind": "closure",
                     "update": "reentrant"}}],
            "kind": "bind", "rec": False}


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


class Parity(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        javac = shutil.which("javac")
        java = shutil.which("java")
        if javac is None or java is None:
            raise unittest.SkipTest("pinned JDK toolchain not on PATH")
        cls.java = java
        cls.scratch = Path(tempfile.mkdtemp(prefix="validator-parity-", dir="/tmp"))
        cls.classes = cls.scratch / "classes"
        cls.classes.mkdir()
        (cls.scratch / "ParityDriver.java").write_text(DRIVER, encoding="utf-8")
        # The pinned JDK segfaults under a scrubbed environment, so inherit
        # the caller env with scratch TMPDIR; the lane uses no network.
        env = dict(os.environ)
        env["TMPDIR"] = str(cls.scratch)
        sources = [str(p) for p in SOURCES.rglob("*.java")]
        proc = subprocess.run(
            [javac, "-d", str(cls.classes), *sources,
             str(cls.scratch / "ParityDriver.java")],
            capture_output=True, text=True, timeout=JAVAC_TIMEOUT, env=env)
        if proc.returncode != 0:
            raise AssertionError(f"lane javac failed:\n{proc.stderr}")
        cls.env = env

    def run_py(self, data: bytes) -> list[tuple[str, str, str]]:
        return [(f.rule, f.path, f.message) for f in validate.validate(data)]

    def run_java(self, data: bytes) -> list[tuple[str, str, str]]:
        case = self.scratch / "case.bin"
        case.write_bytes(data)
        proc = subprocess.run(
            [self.java, "-Xmx2g", "-XX:ActiveProcessorCount=4",
             "-cp", str(self.classes), "ParityDriver", str(case)],
            capture_output=True, text=True, timeout=JAVA_TIMEOUT, env=self.env)
        self.assertEqual(proc.returncode, 0, f"java driver failed:\n{proc.stderr[-2000:]}")
        lines = proc.stdout.split("\n")
        self.assertTrue(lines[-1] == "" and lines[-2] in ("VALID", "INVALID"))
        out: list[tuple[str, str, str]] = []
        for line in lines[:-2]:
            rule, path, message = (unescape(f) for f in line.split("\t"))
            out.append((rule, path, message))
        return out

    def assert_parity(self, data: bytes) -> list[tuple[str, str, str]]:
        expected = self.run_py(data)
        self.assertEqual(self.run_java(data), expected)
        return expected

    def test_harness_control_valid(self) -> None:
        self.assertEqual(self.assert_parity(canonical.render(lib_doc())), [])

    def test_alt_type_prim_rep_stripped(self) -> None:
        doc = lib_doc()
        doc["bindings"] = [case_group(ident("cc"), "bogus")]
        findings = self.assert_parity(canonical.render(doc))
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0][0], "V8.1")
        self.assertTrue(findings[0][1].endswith("/alt_type/rep"))

    def test_oneof_message_attribution(self) -> None:
        doc = lib_doc()
        doc["bindings"] = [lit_group(
            ident("n"), {"l": "number", "type": "int", "value": "1x"})]
        findings = self.assert_parity(canonical.render(doc))
        self.assertEqual(len(findings), 1)
        self.assertTrue(findings[0][2].startswith("at /value: "), findings[0][2])
        fixture = (FIXTURES / "V7.2.neg.float-bits-length.json").read_bytes()
        findings = self.assert_parity(fixture)
        self.assertEqual(len(findings), 1)
        self.assertTrue(findings[0][2].startswith("at /bits: "), findings[0][2])

    def test_trailing_lf_literals(self) -> None:
        doc = lib_doc()
        doc["bindings"] = [lit_group(
            ident("n"), {"l": "number", "type": "int", "value": "1\n"})]
        self.assertEqual(self.assert_parity(canonical.render(doc)), [])
        doc = lib_doc()
        doc["bindings"] = [lit_group(
            ident("c"), {"l": "char", "value": "65\n"})]
        self.assertEqual(self.assert_parity(canonical.render(doc)), [])
        doc = lib_doc()
        doc["bindings"] = [lit_group(
            ident("o"), {"l": "number", "type": "int",
                         "value": "99999999999999999999999\n"})]
        findings = self.assert_parity(canonical.render(doc))
        self.assertEqual([f[0] for f in findings], ["V7.2"])

    def test_ordinal_nul_collision(self) -> None:
        doc = lib_doc()
        doc["bindings"] = [bind_group(ident("c", "a\0b", ns="f")),
                           bind_group(ident("b\0c", "a", ns="f"))]
        self.assertEqual(self.assert_parity(canonical.render(doc)), [])

    def test_header_nonstring_format_version(self) -> None:
        doc = lib_doc()
        doc["format"] = 5
        findings = self.assert_parity(canonical.render(doc))
        self.assertEqual([(f[0], f[1]) for f in findings], [("V1.2", "#/format")])
        doc = lib_doc()
        doc["version"] = 5
        findings = self.assert_parity(canonical.render(doc))
        self.assertEqual([(f[0], f[1]) for f in findings], [("V1.2", "#/version")])

    def test_lenient_nan_infinity_vs_garbage(self) -> None:
        for raw in (b'{"a": NaN}', b'{"a": Infinity}', b'{"a": -Infinity}'):
            self.assertEqual(
                [(r, p) for r, p, _ in self.assert_parity(raw)],
                [("V1.1", "#")])
        for raw in (b'{"a": "\\q"}', b'{"a": "\\u12gz"}', b'{"a": 1e}',
                    b'{"a": -}', b'[01]', b'[1.]'):
            self.assertEqual(
                [(r, p) for r, p, _ in self.assert_parity(raw)],
                [("V1.3", "#")])


if __name__ == "__main__":
    unittest.main()
