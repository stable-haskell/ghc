# SPDX-License-Identifier: Apache-2.0
"""Acceptance for the v1 frontend producer seed record emit script.

Pins ``scripts/emit_frontend_producer_seeds.py`` (read-only reference;
this module never edits the script):

  happy path: the emitted record is byte-exact (trailing newline
      included), its first line matches ``^frontend [0-9a-f]{64}$``,
      and every root line matches
      ``^/nix/store/[a-z0-9]+-[A-Za-z0-9._-]+$``.
  refusals: a bad SHA, a non-store root, zero roots, and 65 roots
      each exit nonzero with a clear stderr message and write nothing.

No Nix, no GHC, no network: the only child process is the script
itself, run with the current ``sys.executable`` over an owned temp dir.
"""
from __future__ import annotations

import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "emit_frontend_producer_seeds.py"

#: v1 grammar pins, as loose parser-grammar regexes over emitted text.
FRONTEND_LINE = re.compile(r"^frontend [0-9a-f]{64}$")
STORE_ROOT_LINE = re.compile(r"^/nix/store/[a-z0-9]+-[A-Za-z0-9._-]+$")

SHA_A = "a" * 64
ROOT_A = "/nix/store/" + "a" * 32 + "-coreutils-9.11"
ROOT_B = "/nix/store/" + "b" * 32 + "-gmp-6.3.0"


def valid_roots(n: int) -> list[str]:
    """Mint n distinct valid top-level store roots."""
    return ["/nix/store/" + "a" * 32 + f"-n{i}" for i in range(1, n + 1)]


class FrontendProducerRecordTests(unittest.TestCase):
    """Emit-script contract for the v1 producer seed record."""

    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="frontend-producer-")
        self.addCleanup(tmp.cleanup)
        self.work = Path(tmp.name)
        self.out = self.work / "frontend-producer-seeds.txt"

    def run_emit(self, *argv: str) -> subprocess.CompletedProcess[str]:
        """Run the emit script with the fixed argv (text mode)."""
        return subprocess.run(
            [sys.executable, str(SCRIPT), *argv],
            capture_output=True,
            text=True,
            timeout=120,
        )

    def emit(self, sha: str, roots: list[str]) -> subprocess.CompletedProcess[str]:
        """Emit a record for (sha, roots) into the owned output path."""
        return self.run_emit(
            "--frontend",
            str(self.work / "ghc-jvm-frontend"),
            "--frontend-sha",
            sha,
            "--roots",
            *roots,
            "--out",
            str(self.out),
        )

    def test_happy_path_byte_exact(self) -> None:
        """The happy path writes the exact v1 bytes, trailing newline in."""
        proc = self.emit(SHA_A, [ROOT_A, ROOT_B])
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        raw = self.out.read_bytes()
        self.assertEqual(
            raw, f"frontend {SHA_A}\n{ROOT_A}\n{ROOT_B}\n".encode("ascii")
        )
        self.assertTrue(raw.endswith(b"\n"))

    def test_happy_path_grammar_regexes(self) -> None:
        """Emitted lines match the parser-grammar regexes."""
        proc = self.emit(SHA_A, [ROOT_A, ROOT_B])
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        text = self.out.read_text(encoding="utf-8")
        self.assertTrue(text.endswith("\n"))
        lines = text.split("\n")[:-1]
        self.assertTrue(
            FRONTEND_LINE.match(lines[0]) is not None,
            msg=f"first line breaks the frontend grammar: {lines[0]!r}",
        )
        self.assertEqual(len(lines), 3)
        for line in lines[1:]:
            self.assertTrue(
                STORE_ROOT_LINE.match(line) is not None,
                msg=f"root line breaks the store grammar: {line!r}",
            )

    def test_refuse_short_sha(self) -> None:
        """A 63-char SHA refuses with a clear message and writes nothing."""
        proc = self.emit(SHA_A[:63], [ROOT_A])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("sha", proc.stderr.lower())
        self.assertFalse(self.out.exists())

    def test_refuse_uppercase_sha(self) -> None:
        """An uppercase SHA refuses (grammar is lowercase hex only)."""
        proc = self.emit(SHA_A.upper(), [ROOT_A])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("sha", proc.stderr.lower())
        self.assertFalse(self.out.exists())

    def test_refuse_non_hex_sha(self) -> None:
        """A 64-char non-hex SHA refuses."""
        proc = self.emit("z" * 64, [ROOT_A])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("sha", proc.stderr.lower())
        self.assertFalse(self.out.exists())

    def test_refuse_non_store_root(self) -> None:
        """A root outside /nix/store/ refuses with a clear message."""
        proc = self.emit(SHA_A, ["/etc/passwd"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("store", proc.stderr.lower())
        self.assertFalse(self.out.exists())

    def test_refuse_relative_root(self) -> None:
        """A relative root refuses."""
        proc = self.emit(SHA_A, ["nix/store/abc-name"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertFalse(self.out.exists())

    def test_refuse_zero_roots(self) -> None:
        """Zero roots refuse (the record wants 1..64 roots)."""
        proc = self.emit(SHA_A, [])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("root", proc.stderr.lower())
        self.assertFalse(self.out.exists())

    def test_refuse_65_roots(self) -> None:
        """65 individually valid roots refuse on the 64-root bound."""
        roots = valid_roots(65)
        for root in roots:
            self.assertTrue(
                STORE_ROOT_LINE.match(root) is not None, msg=root
            )
        proc = self.emit(SHA_A, roots)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("64", proc.stderr)
        self.assertFalse(self.out.exists())

    def test_refuse_64_roots_pass(self) -> None:
        """64 roots are the bound maximum and still emit."""
        proc = self.emit(SHA_A, valid_roots(64))
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        lines = self.out.read_text(encoding="utf-8").split("\n")[:-1]
        self.assertEqual(len(lines), 65)


if __name__ == "__main__":
    unittest.main()
