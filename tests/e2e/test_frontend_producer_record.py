# SPDX-License-Identifier: Apache-2.0
"""Acceptance for the v1 frontend producer seed record emit script.

Pins ``scripts/emit_frontend_producer_seeds.py`` (read-only reference;
this module never edits the script):

  happy path: the emitted record is byte-exact (trailing newline
      included), its first line matches ``^frontend [0-9a-f]{64}$``,
      and every root line matches
      ``^/nix/store/[a-z0-9]+-[A-Za-z0-9._-]+$``.
  emit hardening: ``--frontend-sha`` must equal the SHA-256 of the
      actual ``--frontend`` file bytes; a mismatch refuses with exit 2
      and leaves any prior ``--out`` bytes untouched; writes are atomic.
  validate mode: ``--validate PATH`` exits 0 iff the file is strict v1
      (one refusal case per grammar class, plus missing-final-newline
      acceptance and ``?``-root byte-exactness).
  refusals: a bad SHA, a missing frontend file, a non-store root, zero
      roots, and 65 roots each exit 2 with a clear message and write
      nothing.

No Nix, no GHC, no network: the only child process is the script
itself, run with the current ``sys.executable`` over an owned temp dir.
"""
from __future__ import annotations

import hashlib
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

FRONTEND_BYTES = b"test-frontend-binary-bytes-v1\n"
SHA_A = "a" * 64
ROOT_A = "/nix/store/" + "a" * 32 + "-coreutils-9.11"
ROOT_B = "/nix/store/" + "b" * 32 + "-gmp-6.3.0"
ROOT_Q = "/nix/store/" + "c" * 32 + "-libfoo?bar=baz"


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
        self.frontend = self.work / "ghc-jvm-frontend"
        self.frontend.write_bytes(FRONTEND_BYTES)
        self.frontend_sha = hashlib.sha256(FRONTEND_BYTES).hexdigest()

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
            str(self.frontend),
            "--frontend-sha",
            sha,
            "--roots",
            *roots,
            "--out",
            str(self.out),
        )

    def run_validate(self, path: Path) -> subprocess.CompletedProcess[str]:
        """Validate one record file (text mode)."""
        return subprocess.run(
            [sys.executable, str(SCRIPT), "--validate", str(path)],
            capture_output=True,
            text=True,
            timeout=120,
        )

    def write_record(self, name: str, data: bytes) -> Path:
        """Write raw record bytes under the owned work dir."""
        path = self.work / name
        path.write_bytes(data)
        return path

    def record_bytes(self, sha: str, roots: list[str]) -> bytes:
        """Render the exact v1 bytes for (sha, roots)."""
        return (
            "frontend " + sha + "\n" + "".join(r + "\n" for r in roots)
        ).encode("ascii")

    def assert_refuses(
        self, proc: subprocess.CompletedProcess[str], *fragments: str
    ) -> None:
        """Refusals exit 2 with a clear stderr message."""
        self.assertEqual(proc.returncode, 2, msg=proc.stderr)
        lowered = proc.stderr.lower()
        for fragment in fragments:
            self.assertIn(fragment, lowered, msg=proc.stderr)

    def test_happy_path_byte_exact(self) -> None:
        """The happy path writes the exact v1 bytes, trailing newline in."""
        proc = self.emit(self.frontend_sha, [ROOT_A, ROOT_B])
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        raw = self.out.read_bytes()
        self.assertEqual(
            raw,
            f"frontend {self.frontend_sha}\n{ROOT_A}\n{ROOT_B}\n".encode(
                "ascii"
            ),
        )
        self.assertTrue(raw.endswith(b"\n"))

    def test_happy_path_grammar_regexes(self) -> None:
        """Emitted lines match the parser-grammar regexes."""
        proc = self.emit(self.frontend_sha, [ROOT_A, ROOT_B])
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
        self.assert_refuses(proc, "sha")
        self.assertFalse(self.out.exists())

    def test_refuse_uppercase_sha(self) -> None:
        """An uppercase SHA refuses (grammar is lowercase hex only)."""
        proc = self.emit(SHA_A.upper(), [ROOT_A])
        self.assert_refuses(proc, "sha")
        self.assertFalse(self.out.exists())

    def test_refuse_non_hex_sha(self) -> None:
        """A 64-char non-hex SHA refuses."""
        proc = self.emit("z" * 64, [ROOT_A])
        self.assert_refuses(proc, "sha")
        self.assertFalse(self.out.exists())

    def test_refuse_non_store_root(self) -> None:
        """A root outside /nix/store/ refuses with a clear message."""
        proc = self.emit(self.frontend_sha, ["/etc/passwd"])
        self.assert_refuses(proc, "store")
        self.assertFalse(self.out.exists())

    def test_refuse_relative_root(self) -> None:
        """A relative root refuses."""
        proc = self.emit(self.frontend_sha, ["nix/store/abc-name"])
        self.assert_refuses(proc, "absolute")
        self.assertFalse(self.out.exists())

    def test_refuse_zero_roots(self) -> None:
        """Zero roots refuse (the record wants 1..64 roots)."""
        proc = self.emit(self.frontend_sha, [])
        self.assert_refuses(proc, "root")
        self.assertFalse(self.out.exists())

    def test_refuse_65_roots(self) -> None:
        """65 individually valid roots refuse on the 64-root bound."""
        roots = valid_roots(65)
        for root in roots:
            self.assertTrue(
                STORE_ROOT_LINE.match(root) is not None, msg=root
            )
        proc = self.emit(self.frontend_sha, roots)
        self.assert_refuses(proc, "64")
        self.assertFalse(self.out.exists())

    def test_refuse_64_roots_pass(self) -> None:
        """64 roots are the bound maximum and still emit."""
        proc = self.emit(self.frontend_sha, valid_roots(64))
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        lines = self.out.read_text(encoding="utf-8").split("\n")[:-1]
        self.assertEqual(len(lines), 65)

    def test_emit_sha_mismatch_preserves_prior_out(self) -> None:
        """A stale SHA refuses exit 2 and keeps the prior --out bytes."""
        sentinel = b"prior-bytes-keep-me\n"
        self.out.write_bytes(sentinel)
        proc = self.emit("b" * 64, [ROOT_A])
        self.assert_refuses(proc, "mismatch")
        self.assertEqual(self.out.read_bytes(), sentinel)

    def test_emit_refuse_missing_frontend(self) -> None:
        """A missing --frontend file refuses (nothing hashed, nothing out)."""
        proc = self.run_emit(
            "--frontend",
            str(self.work / "no-such-frontend"),
            "--frontend-sha",
            self.frontend_sha,
            "--roots",
            ROOT_A,
            "--out",
            str(self.out),
        )
        self.assert_refuses(proc, "cannot read")
        self.assertFalse(self.out.exists())

    def test_emit_question_mark_root_byte_exact(self) -> None:
        """A '?'/'=' store tail emits byte-exact and validates."""
        proc = self.emit(self.frontend_sha, [ROOT_Q])
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        self.assertEqual(
            self.out.read_bytes(), self.record_bytes(self.frontend_sha, [ROOT_Q])
        )
        check = self.run_validate(self.out)
        self.assertEqual(check.returncode, 0, msg=check.stderr)

    def test_validate_accept(self) -> None:
        """A freshly emitted record validates with exit 0."""
        proc = self.emit(self.frontend_sha, [ROOT_A, ROOT_B])
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        check = self.run_validate(self.out)
        self.assertEqual(check.returncode, 0, msg=check.stderr)

    def test_validate_accepts_missing_final_newline(self) -> None:
        """A record without the trailing newline still validates."""
        path = self.write_record(
            "no-final-lf.txt",
            self.record_bytes(self.frontend_sha, [ROOT_A])[:-1],
        )
        check = self.run_validate(path)
        self.assertEqual(check.returncode, 0, msg=check.stderr)

    def test_validate_refuse_empty(self) -> None:
        """An empty file refuses."""
        path = self.write_record("empty.txt", b"")
        self.assert_refuses(self.run_validate(path), "empty")

    def test_validate_refuse_oversize(self) -> None:
        """A file over 65536 bytes refuses on the total bound."""
        path = self.write_record("huge.txt", b"x" * 65537)
        self.assert_refuses(self.run_validate(path), "65536")

    def test_validate_refuse_bad_first_line(self) -> None:
        """A non-frontend first line refuses."""
        path = self.write_record(
            "bad-line1.txt",
            b"frontend " + b"A" * 64 + b"\n" + ROOT_A.encode("ascii") + b"\n",
        )
        self.assert_refuses(self.run_validate(path), "first line")

    def test_validate_refuse_zero_roots(self) -> None:
        """A frontend line with no roots refuses."""
        path = self.write_record(
            "zero-roots.txt", f"frontend {self.frontend_sha}\n".encode("ascii")
        )
        self.assert_refuses(self.run_validate(path), "seed root")

    def test_validate_refuse_65_roots(self) -> None:
        """65 valid roots refuse on the 64-root bound."""
        path = self.write_record(
            "many-roots.txt",
            self.record_bytes(self.frontend_sha, valid_roots(65)),
        )
        self.assert_refuses(self.run_validate(path), "64")

    def test_validate_refuse_overlong_root(self) -> None:
        """A 513-byte root refuses on the per-line bound."""
        long_root = "/nix/store/" + "a" * 32 + "-" + "n" * 469
        self.assertEqual(len(long_root.encode("ascii")), 513)
        path = self.write_record(
            "long-root.txt",
            self.record_bytes(self.frontend_sha, [long_root]),
        )
        self.assert_refuses(self.run_validate(path), "512")

    def test_validate_refuse_blank_line(self) -> None:
        """A blank root line refuses."""
        path = self.write_record(
            "blank.txt",
            self.record_bytes(self.frontend_sha, [ROOT_A]) + b"\n",
        )
        self.assert_refuses(self.run_validate(path), "blank")

    def test_validate_refuse_whitespace_root(self) -> None:
        """A root with an interior space refuses."""
        bad = "/nix/store/" + "a" * 32 + "-na me"
        path = self.write_record(
            "space.txt", self.record_bytes(self.frontend_sha, [bad])
        )
        self.assert_refuses(self.run_validate(path), "whitespace")

    def test_validate_refuse_cr_root(self) -> None:
        """A CR-terminated root line refuses (no whitespace of any kind)."""
        data = self.record_bytes(self.frontend_sha, [ROOT_A])[:-1] + b"\r\n"
        path = self.write_record("cr.txt", data)
        self.assert_refuses(self.run_validate(path), "whitespace")

    def test_validate_refuse_non_ascii_root(self) -> None:
        """A non-ASCII root refuses."""
        data = (
            f"frontend {self.frontend_sha}\n/nix/store/".encode("ascii")
            + b"a" * 32
            + "caf\xe9".encode("utf-8")
            + b"\n"
        )
        path = self.write_record("non-ascii.txt", data)
        self.assert_refuses(self.run_validate(path), "ascii")

    def test_validate_refuse_relative_root(self) -> None:
        """A relative root refuses."""
        path = self.write_record(
            "relative.txt",
            self.record_bytes(self.frontend_sha, ["nix/store/abc-name"]),
        )
        self.assert_refuses(self.run_validate(path), "absolute")

    def test_validate_refuse_non_canonical_root(self) -> None:
        """A root with a /./ component refuses as non-canonical."""
        bad = "/nix/store/" + "a" * 32 + "-n1/./n2"
        path = self.write_record(
            "dot.txt", self.record_bytes(self.frontend_sha, [bad])
        )
        self.assert_refuses(self.run_validate(path), "canonical")

    def test_validate_refuse_outside_store(self) -> None:
        """A canonical absolute root outside /nix/store/ refuses."""
        path = self.write_record(
            "outside.txt",
            self.record_bytes(self.frontend_sha, ["/etc/passwd"]),
        )
        self.assert_refuses(self.run_validate(path), "store")

    def test_validate_refuse_bad_store_hash(self) -> None:
        """A store hash with 'e' (outside nix-base32) refuses."""
        bad = "/nix/store/" + "e" * 32 + "-name-1.0"
        path = self.write_record(
            "bad-hash.txt", self.record_bytes(self.frontend_sha, [bad])
        )
        self.assert_refuses(self.run_validate(path), "store name")

    def test_validate_refuse_missing_dash_and_empty_name(self) -> None:
        """A dash-less name and an empty tail both refuse."""
        for bad in (
            "/nix/store/" + "a" * 32,
            "/nix/store/" + "a" * 32 + "-",
        ):
            with self.subTest(root=bad):
                path = self.write_record(
                    "bad-name.txt",
                    self.record_bytes(self.frontend_sha, [bad]),
                )
                self.assert_refuses(self.run_validate(path), "store name")

    def test_validate_refuse_duplicate_roots(self) -> None:
        """Duplicated roots refuse."""
        path = self.write_record(
            "dup.txt", self.record_bytes(self.frontend_sha, [ROOT_A, ROOT_A])
        )
        self.assert_refuses(self.run_validate(path), "duplicate")

    def test_validate_refuse_nul(self) -> None:
        """A record carrying NUL refuses."""
        data = (
            f"frontend {self.frontend_sha}\n/nix/store/".encode("ascii")
            + b"a" * 32
            + b"-\x00bad\n"
        )
        path = self.write_record("nul.txt", data)
        self.assert_refuses(self.run_validate(path), "nul")

    def test_validate_refuse_oversize_record_bounded(self) -> None:
        """An oversize well-formed record refuses on the total bound."""
        prefix = self.record_bytes(self.frontend_sha, [ROOT_A])
        oversize = prefix + b"x" * (65536 + 1 - len(prefix))
        self.assertGreater(len(oversize), 65536)
        path = self.write_record("oversize-bounded.txt", oversize)
        self.assert_refuses(self.run_validate(path), "65536")

    def test_validate_refuses_emit_flags(self) -> None:
        """--validate with any explicit emit flag refuses (exit 2)."""
        path = self.write_record(
            "valid.txt", self.record_bytes(self.frontend_sha, [ROOT_A])
        )
        cases = [
            ["--frontend", str(self.frontend)],
            ["--frontend-sha", self.frontend_sha],
            ["--roots"],
            ["--roots", ROOT_A],
            ["--out", str(self.out)],
        ]
        for extra in cases:
            with self.subTest(extra=extra):
                proc = subprocess.run(
                    [sys.executable, str(SCRIPT), "--validate", str(path), *extra],
                    capture_output=True,
                    text=True,
                    timeout=120,
                )
                self.assert_refuses(proc, "validate")


if __name__ == "__main__":
    unittest.main()
