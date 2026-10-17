# SPDX-License-Identifier: Apache-2.0
"""Standalone ValidatorCli deadline acceptance (narrow lane, read-only oracle).

Compiles ONLY the validator sources plus the new compiler-owned
``ValidatorCli`` with strict ``javac --release 25`` into /tmp scratch, then:

1. parity: every ``jstg2/fixtures`` doc is read-only through the Python oracle
   (``jstg2.validate``) and through the CLI itself (one subprocess, generous
   deadline); valid docs must print VALID, every invalid-class doc must print
   REFUSED with matching rule/path attribution. No oracle/corpus file is
   written.
2. contract: the schema hash from ``Validator.java`` appears in ``--help``
   and ``--version`` output.
3. deadline: the CLI itself run as a subprocess with an absurd 1ms budget
   must exit promptly and nonzero with a validator-timeout refusal and leave
   no process behind (wait returns, exit code recorded, pid gone).

Bounds: heap<=2g, /tmp scratch only, no network. Mutated-schema-file
refusal wiring stays integrator-owned and is not exercised here.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
from jstg2 import validate  # noqa: E402

FIXTURES = ROOT / "jstg2" / "fixtures"
VALIDATOR_SRC = ROOT / "jvm" / "validator" / "src"
CLI_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "driver" / "ValidatorCli.java"

JAVAC_TIMEOUT = 240
JAVA_TIMEOUT = 120
CLI_TIMEOUT_MS = "300000"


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


def is_valid_fixture(name: str) -> bool:
    return name.startswith("pos.") or ".pos." in name


class ValidatorCliDeadline(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        javac = shutil.which("javac")
        java = shutil.which("java")
        if javac is None or java is None:
            raise unittest.SkipTest("pinned JDK toolchain not on PATH")
        cls.java = java
        cls.scratch = Path(tempfile.mkdtemp(prefix="validator-cli-", dir="/tmp"))
        cls.classes = cls.scratch / "classes"
        cls.classes.mkdir()
        env = dict(os.environ)
        env["TMPDIR"] = str(cls.scratch)
        sources = [str(p) for p in VALIDATOR_SRC.rglob("*.java")] + [str(CLI_SRC)]
        proc = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(cls.classes), *sources],
            capture_output=True, text=True, timeout=JAVAC_TIMEOUT, env=env)
        if proc.returncode != 0:
            raise AssertionError(f"strict lane javac failed:\n{proc.stderr[-4000:]}")
        cls.env = env
        text = (VALIDATOR_SRC / "ghcjvm" / "validator" / "Validator.java").read_text(
            encoding="utf-8")
        match = re.search(r'SCHEMA_SHA256\s*=\s*"([0-9a-f]{64})"', text)
        assert match is not None, "contract hash not found in Validator.java"
        cls.contract_hash = match.group(1)

    def run_cli(self, *args: str, timeout: int = JAVA_TIMEOUT) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [self.java, "-Xmx2g", "-XX:ActiveProcessorCount=4",
             "-cp", str(self.classes),
             "ghcjvm.compiler.driver.ValidatorCli", *args],
            capture_output=True, text=True, timeout=timeout, env=self.env)

    def parse_lines(self, stdout: str) -> dict[str, tuple[str, ...]]:
        rows: dict[str, tuple[str, ...]] = {}
        for line in stdout.split("\n"):
            if not line:
                continue
            parts = tuple(unescape(f) for f in line.split("\t"))
            self.assertGreaterEqual(len(parts), 2, f"malformed CLI line: {line!r}")
            self.assertIn(parts[0], ("VALID", "REFUSED"), f"malformed CLI line: {line!r}")
            rows[parts[1]] = parts
        return rows

    def test_contract_hash_in_help_and_version(self) -> None:
        for flag in ("--help", "--version"):
            proc = self.run_cli(flag)
            self.assertEqual(proc.returncode, 0, f"{flag} failed:\n{proc.stderr[-2000:]}")
            self.assertIn(self.contract_hash, proc.stdout,
                          f"contract hash missing from {flag} output")

    def test_corpus_parity_read_only(self) -> None:
        # INDEX.json/PROVENANCE.json are the corpus index and provenance
        # metadata, not JSTG documents; every other file is a corpus member.
        docs = sorted(p for p in FIXTURES.iterdir()
                      if p.is_file() and p.name not in ("INDEX.json", "PROVENANCE.json"))
        self.assertGreater(len(docs), 100, "corpus unexpectedly small")
        before = {p: (p.stat().st_mtime_ns, p.stat().st_size) for p in docs}
        proc = self.run_cli("--deadline-ms", CLI_TIMEOUT_MS,
                            *[str(p.resolve()) for p in docs])
        self.assertEqual(proc.returncode, 1,
                         f"corpus run should refuse (neg fixtures present):\n{proc.stderr[-2000:]}")
        rows = self.parse_lines(proc.stdout)
        self.assertEqual(len(rows), len(docs), "one line per document required")
        for doc in docs:
            data = doc.read_bytes()
            expected = [(f.rule, f.path) for f in validate.validate(data)]
            row = rows[str(doc.resolve())]
            if is_valid_fixture(doc.name):
                self.assertEqual(expected, [], f"oracle rejects valid fixture {doc.name}")
                self.assertEqual(row[0], "VALID", f"CLI refuses valid fixture {doc.name}: {row}")
            else:
                self.assertNotEqual(expected, [], f"oracle accepts invalid fixture {doc.name}")
                self.assertEqual(row[0], "REFUSED",
                                 f"CLI accepts invalid fixture {doc.name}")
                self.assertGreaterEqual(len(row), 5, f"refusal lacks attribution: {row}")
                self.assertEqual((row[2], row[3]), expected[0],
                                 f"attribution mismatch on {doc.name}")
                self.assertTrue(row[4], f"empty refusal message on {doc.name}")
        after = {p: (p.stat().st_mtime_ns, p.stat().st_size) for p in docs}
        self.assertEqual(before, after, "corpus mutated during parity run")

    def test_deadline_enforced_no_process_left(self) -> None:
        docs = sorted(str((FIXTURES / name).resolve()) for name in
                      ("pos.C1Prim-O1.json", "pos.C2Data-O1.json", "pos.C3Clos-O1.json",
                       "pos.C4Rec-O1.json", "pos.C5Unar-O1.json", "pos.C6Xmod-O1.json"))
        for name in docs:
            self.assertTrue(Path(name).is_file(), f"missing probe doc {name}")
        start = time.monotonic()
        proc = subprocess.Popen(
            [self.java, "-Xmx2g", "-XX:ActiveProcessorCount=4",
             "-cp", str(self.classes),
             "ghcjvm.compiler.driver.ValidatorCli",
             "--deadline-ms", "1", *docs],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, env=self.env)
        try:
            stdout, _ = proc.communicate(timeout=JAVA_TIMEOUT)
        except subprocess.TimeoutExpired:
            proc.kill()
            self.fail("1ms-budget CLI did not exit promptly; killed")
        elapsed = time.monotonic() - start
        self.assertLess(elapsed, 60.0, f"1ms-budget CLI exited slowly: {elapsed:.1f}s")
        rc = proc.returncode
        self.assertIsNotNone(rc, "waitFor did not return an exit code")
        self.assertNotEqual(rc, 0, "1ms-budget CLI must exit nonzero")
        self.assertIn("TIMEOUT", stdout, "no TIMEOUT refusal under 1ms budget")
        self.assertIn("validator-timeout", stdout, "no validator-timeout message")
        self.assertIsNotNone(proc.poll(), "process still live after wait")
        try:
            os.kill(proc.pid, 0)
            alive = True
        except ProcessLookupError:
            alive = False
        except PermissionError:
            alive = False
        self.assertFalse(alive, f"CLI pid {proc.pid} still live after exit")


if __name__ == "__main__":
    unittest.main()
