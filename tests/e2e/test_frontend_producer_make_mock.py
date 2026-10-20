# SPDX-License-Identifier: Apache-2.0
"""Mock-Make acceptance for the maintained frontend producer seed setup.

Exercises the ACTUAL Make recipes (not just the isolated emit grammar):
``prepare-demo-producer-seeds`` emits a strict record from an existing
bound producer with the frozen helper CLI, and ``install-tool-runtime-roots``
(TOOL_RUNTIME_NIX stubbed) validates the record BEFORE the closure query,
calls the query with exact per-root argv (a ``?`` root must arrive
unexpanded), preserves old records on any refusal, and never invokes the
query on invalid/stale input.

Only local shell/Python/Make run here: the ``nix`` binary is a logging
stub, the JDK/tools/sha256sum bindings are existing read-only store
paths (never executed beyond existence checks, except the recorded
sha256sum which only hashes the small fixture frontend). No GHC, no JVM,
no Nix daemon, no network.
"""
from __future__ import annotations

import glob
import hashlib
import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "emit_frontend_producer_seeds.py"
MAKEFILE = ROOT / "Makefile"

STORE_HASH_RE = re.compile(r"^/nix/store/[0-9a-z]{32}-")


def first_exe(pattern: str) -> Path:
    """First executable matching a /nix/store glob (loud when absent)."""
    for cand in sorted(glob.glob(pattern)):
        if os.access(cand, os.X_OK):
            return Path(cand)
    raise AssertionError(f"mock needs an executable matching {pattern}")


def store_root(path: Path) -> str:
    """Top-level /nix/store root owning a store subpath."""
    text = str(path)
    head, _, _ = text[len("/nix/store/"):].partition("/")
    root = f"/nix/store/{head}"
    if not STORE_HASH_RE.match(root + "-"):
        raise AssertionError(f"not a store subpath: {text}")
    return root


class ProducerMakeMockTests(unittest.TestCase):
    """The maintained setup through its real Make entry points."""

    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory(prefix="producer-make-mock-")
        self.addCleanup(tmp.cleanup)
        self.work = Path(tmp.name)
        self.sha_bin = first_exe("/nix/store/*/bin/sha256sum")
        self.java_bin = first_exe("/nix/store/*jdk*/bin/java")
        self.tools_dir = self.sha_bin.parent
        self.tools_root = store_root(self.sha_bin)
        self.jdk_root = store_root(self.java_bin)
        tail = self.tools_root[len("/nix/store/"):]
        digest, _, name = tail.partition("-")
        self.question_root = f"/nix/store/{digest}-{name[:-1]}?"
        self.nix_log = self.work / "nix-argv.log"
        self.stub = self.work / "stub-nix"
        self.stub.write_text(
            "#!/bin/sh\n"
            'for a in "$@"; do printf "<%s>\\n" "$a" >> "$NIX_LOG"; '
            'case "$a" in /nix/store/*) printf "%s\\n" "$a";; esac; done\n'
        )
        os.chmod(self.stub, 0o755)

    def write_exe(self, path: Path, content: bytes = b"fixture") -> Path:
        """Create an executable fixture file."""
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(content)
        os.chmod(path, 0o755)
        return path

    def install_tree(
        self,
        record: bytes | None,
        frontend_content: bytes = b"frontend-bytes",
    ) -> tuple[Path, Path]:
        """Build a fake validated prefix; return (prefix, libdir)."""
        prefix = self.work / "prefix"
        lib = prefix / "libexec" / "ghc-jvm"
        fe = self.write_exe(
            lib / "frontend" / "bin" / "ghc-jvm-frontend", frontend_content
        )
        (lib / "jdk-home.txt").write_text(str(self.java_bin.parent.parent) + "\n")
        (lib / "frontend-tools-path.txt").write_text(str(self.tools_dir) + "\n")
        (lib / "sha256sum-path.txt").write_text(str(self.sha_bin) + "\n")
        if record is not None:
            (lib / "frontend-producer-seeds.txt").write_bytes(record)
        for old in ("tool-runtime-read-roots.txt", "tool-runtime-read-seeds.txt"):
            (lib / old).write_text("SENTINEL-OLD-RECORD\n")
        return prefix, lib

    def frontend_sha(self, lib: Path) -> str:
        """Real SHA-256 of the fixture frontend (established hashlib)."""
        data = (lib / "frontend" / "bin" / "ghc-jvm-frontend").read_bytes()
        return hashlib.sha256(data).hexdigest()

    def good_record(self, lib: Path, roots: list[str]) -> bytes:
        """A strict v1 record bound to the fixture frontend."""
        return (
            f"frontend {self.frontend_sha(lib)}\n"
            + "".join(r + "\n" for r in roots)
        ).encode("ascii")

    def run_make(self, target: str, args: list[str]) -> subprocess.CompletedProcess[str]:
        """Run one Make target with fixture overrides (bounded)."""
        env = dict(os.environ)
        env["NIX_LOG"] = str(self.nix_log)
        return subprocess.run(
            ["make", target, *args],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
            env=env,
        )

    def run_install(self, prefix: Path) -> subprocess.CompletedProcess[str]:
        """Run the runtime-roots target against the fake prefix."""
        return self.run_make(
            "install-tool-runtime-roots",
            [f"PREFIX={prefix}", f"TOOL_RUNTIME_NIX={self.stub}"],
        )

    def logged_argv(self) -> list[str]:
        """Exact argv words the stub received (empty when never called)."""
        if not self.nix_log.exists():
            return []
        return re.findall(r"^<(.*)>$", self.nix_log.read_text(), re.MULTILINE)

    # -- passing case: exact argv, ? root verbatim, old records replaced --

    def test_install_pass_exact_argv_and_question_root(self) -> None:
        """Valid record: query runs once with exact roots, outputs land."""
        roots = sorted({self.tools_root, self.jdk_root, self.question_root})
        prefix, lib = self.install_tree(None)
        (lib / "frontend-producer-seeds.txt").write_bytes(
            self.good_record(lib, roots)
        )
        proc = self.run_install(prefix)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        argv = self.logged_argv()
        self.assertTrue(argv, msg="query must run on valid input")
        self.assertEqual(argv.count(self.question_root), 1)
        seeds = (lib / "tool-runtime-read-seeds.txt").read_text().split()
        self.assertEqual(sorted(seeds), roots)
        self.assertIn(self.question_root, seeds)
        closure = (lib / "tool-runtime-read-roots.txt").read_text().split()
        self.assertEqual(sorted(closure), roots)
        raw = lib / "tool-runtime-read-roots.txt.raw"
        self.assertFalse(raw.exists(), msg="query scratch must be reaped")
        for old in ("tool-runtime-read-roots.txt", "tool-runtime-read-seeds.txt"):
            self.assertNotIn("SENTINEL", (lib / old).read_text())

    # -- refusal cases: no query, old records byte-identical --

    def refusal_case(self, record: bytes | None, frontend_content: bytes = b"frontend-bytes") -> tuple[subprocess.CompletedProcess[str], Path]:
        """Run install with one record variant; return (proc, libdir)."""
        prefix, lib = self.install_tree(record, frontend_content)
        return self.run_install(prefix), lib

    def assert_refused(self, proc: subprocess.CompletedProcess[str], lib: Path) -> None:
        """Refusal: nonzero exit, query never ran, old outputs preserved."""
        self.assertNotEqual(proc.returncode, 0, msg=proc.stdout)
        self.assertEqual(self.logged_argv(), [])
        for old in ("tool-runtime-read-roots.txt", "tool-runtime-read-seeds.txt"):
            self.assertEqual(
                (lib / old).read_bytes(), b"SENTINEL-OLD-RECORD\n"
            )
        for scratch in ("tool-runtime-read-roots.txt.raw",):
            self.assertFalse((lib / scratch).exists())

    def test_refuse_missing_record(self) -> None:
        """A missing record refuses before any query."""
        proc, lib = self.refusal_case(None)
        self.assertIn("no frontend-producer-seeds record", proc.stderr)
        self.assert_refused(proc, lib)

    def test_refuse_bad_header(self) -> None:
        """A record without the frontend line refuses with no query."""
        prefix, lib = self.install_tree(b"bogus line\n" + self.tools_root.encode() + b"\n")
        proc = self.run_install(prefix)
        self.assertIn("strict v1 validation", proc.stderr)
        self.assert_refused(proc, lib)

    def test_refuse_zero_roots(self) -> None:
        """Header-only record refuses (want 1..64 roots)."""
        prefix, lib = self.install_tree(None)
        rec = f"frontend {self.frontend_sha(lib)}\n".encode()
        (lib / "frontend-producer-seeds.txt").write_bytes(rec)
        proc = self.run_install(prefix)
        self.assert_refused(proc, lib)

    def test_refuse_65_roots(self) -> None:
        """65 individually valid roots refuse on the 64-root bound."""
        prefix, lib = self.install_tree(None)
        digest = self.tools_root[len("/nix/store/"):].partition("-")[0]
        many = [f"/nix/store/{digest}-n{i}" for i in range(1, 66)]
        (lib / "frontend-producer-seeds.txt").write_bytes(
            self.good_record(lib, many)
        )
        proc = self.run_install(prefix)
        self.assert_refused(proc, lib)

    def test_refuse_duplicate_roots(self) -> None:
        """Duplicated roots refuse instead of silently deduping."""
        prefix, lib = self.install_tree(None)
        (lib / "frontend-producer-seeds.txt").write_bytes(
            self.good_record(lib, [self.tools_root, self.tools_root])
        )
        proc = self.run_install(prefix)
        self.assert_refused(proc, lib)

    def test_refuse_blank_line(self) -> None:
        """An empty body line refuses (header-newline-body can mean zero roots)."""
        prefix, lib = self.install_tree(None)
        rec = (
            f"frontend {self.frontend_sha(lib)}\n\n{self.tools_root}\n"
        ).encode()
        (lib / "frontend-producer-seeds.txt").write_bytes(rec)
        proc = self.run_install(prefix)
        self.assert_refused(proc, lib)

    def test_refuse_whitespace_root(self) -> None:
        """A whitespace-split root refuses instead of splitting."""
        prefix, lib = self.install_tree(None)
        rec = (
            f"frontend {self.frontend_sha(lib)}\n"
            f"{self.tools_root} {self.jdk_root}\n"
        ).encode()
        (lib / "frontend-producer-seeds.txt").write_bytes(rec)
        proc = self.run_install(prefix)
        self.assert_refused(proc, lib)

    def test_refuse_nul_byte(self) -> None:
        """A record carrying NUL refuses."""
        prefix, lib = self.install_tree(None)
        rec = (
            f"frontend {self.frontend_sha(lib)}\n{self.tools_root}\x00\n"
        ).encode("utf-8", "surrogateescape")
        (lib / "frontend-producer-seeds.txt").write_bytes(rec)
        proc = self.run_install(prefix)
        self.assert_refused(proc, lib)

    def test_refuse_non_store_root(self) -> None:
        """A non-store root refuses."""
        prefix, lib = self.install_tree(None)
        (lib / "frontend-producer-seeds.txt").write_bytes(
            self.good_record(lib, ["/etc/passwd"])
        )
        proc = self.run_install(prefix)
        self.assert_refused(proc, lib)

    def test_refuse_stale_sha_before_query(self) -> None:
        """A well-formed record for another binary refuses as stale."""
        prefix, lib = self.install_tree(None)
        rec = ("frontend " + "0" * 64 + f"\n{self.tools_root}\n").encode()
        (lib / "frontend-producer-seeds.txt").write_bytes(rec)
        proc = self.run_install(prefix)
        self.assertIn("stale", proc.stderr)
        self.assert_refused(proc, lib)

    # -- prepare target: real CLI from an existing bound producer --

    def test_prepare_emits_from_existing_producer(self) -> None:
        """prepare-demo-producer-seeds emits (no rebuild) and validates."""
        build = self.work / "b"
        (build / "demo-bootlib").mkdir(parents=True)
        fe = self.write_exe(self.work / "fe-bin", b"existing-frontend")
        expected = hashlib.sha256(b"existing-frontend").hexdigest()
        proc = self.run_make(
            "prepare-demo-producer-seeds",
            [
                f"BUILD_ROOT={build}",
                f"PROD_FRONTEND_BIN={fe}",
                f"PROD_FRONTEND_ROOT={self.tools_root}",
                f"PROD_ORACLE_ROOT={self.jdk_root}",
            ],
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        out = build / "demo-bootlib" / "frontend-producer-seeds.txt"
        raw = out.read_bytes()
        want = sorted({self.jdk_root, self.tools_root})
        self.assertEqual(
            raw,
            ("frontend " + expected + "\n" + "".join(r + "\n" for r in want)).encode(),
        )
        check = subprocess.run(
            [sys.executable, str(SCRIPT), "--validate", str(out)],
            capture_output=True,
            timeout=120,
        )
        self.assertEqual(check.returncode, 0, msg=check.stderr)

    def test_prepare_refuses_missing_frontend(self) -> None:
        """prepare refuses a missing producer binary (no implicit build)."""
        build = self.work / "b2"
        (build / "demo-bootlib").mkdir(parents=True)
        proc = self.run_make(
            "prepare-demo-producer-seeds",
            [
                f"BUILD_ROOT={build}",
                f"PROD_FRONTEND_BIN={self.work / 'absent-fe'}",
            ],
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("missing frontend binary", proc.stderr)


if __name__ == "__main__":
    unittest.main()
