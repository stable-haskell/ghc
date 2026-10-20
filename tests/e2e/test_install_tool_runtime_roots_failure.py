# SPDX-License-Identifier: Apache-2.0
"""Failure-path acceptance for `make install-tool-runtime-roots`.

Two legs pin the closure-query failure contract of the
install-tool-runtime-roots Makefile recipe (read-only reference; this
module never edits the recipe):

  leg 1 (partial-output exit 1): a fake `nix` (via TOOL_RUNTIME_NIX)
      prints one store line to the raw capture, then exits 1. The
      recipe must exit 2, name the query failure on stderr, preserve
      any pre-existing records byte-identically, and leave no
      .raw/.new leftovers.
  leg 2 (non-store-line exit 0): the fake `nix` exits 0 but prints a
      non-/nix/store/ line. The recipe must exit 2, name the
      non-store refusal on stderr, and preserve/leave-no-trace exactly
      like leg 1.

Fixture design (anti-vacuity): the recipe derives query roots
TEXTUALLY from seed paths and requires EVERY seed to match
`/nix/store/*/*` BEFORE the fake nix ever runs. An owned fixture dir
of symlinks (e.g. /tmp/.../frontend-tools/sha256sum) passes the
frontend-tools checks but fails the seed-subpath gate, so both legs
would PASS VACUOUSLY -- asserting failure markers the recipe emitted
for the wrong reason, without ever exercising the query-failure path.
Hence frontend-tools-path.txt points at the AMBIENT store bin dir
holding the resolved sha256sum (java bindir as fallback), and the
fixture LOUDLY SKIPS unless that dir exists with >= 1 executable
regular file. Each leg additionally proves the query path was
reached: the fake nix touches a marker file, and the test asserts the
marker exists and stderr carries the query-failure marker (never the
seed-subpath refusal). The producer record names one existing tool
seed root, so the merged query seeds are unchanged and the query path
stays identical.

No network, no real nix, no GHC, no Java execution: the sha256sum and
java binaries are referenced by store path only, never executed; the
only child processes are `make` (recipe shell) and the fake-nix shell
script. Skips are LOUD and attributed, never silent acceptance.
"""
from __future__ import annotations

import hashlib
import os
import shlex
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

TAG = "[install-tool-runtime-roots-failure]"
SENTINEL_ROOTS = b"tool-runtime-roots-failure sentinel roots v1\n"
SENTINEL_SEEDS = b"tool-runtime-roots-failure sentinel seeds v1\n"

LEG1_STDERR_MARKER = "closure query failed"
LEG2_STDERR_MARKER = "closure query returned non-store paths"
SEED_REFUSAL_MARKER = "seed tool is not a Nix store subpath"

LEG1_PAYLOAD = "/nix/store/00000000000000000000000000000000-fake-partial"
LEG2_PAYLOAD = "/tmp/install-tool-runtime-roots-fake-nix-nonstore"


class _FixtureSkip(Exception):
    pass


def _loud_skip(test: unittest.TestCase, reason: str) -> None:
    print(f"{TAG} SKIP (NOT ACCEPTANCE): {reason}", flush=True)
    test.skipTest(f"SKIP (NOT ACCEPTANCE): {reason}")


def _resolve_store_executable(prog: str) -> str:
    found = shutil.which(prog)
    if not found:
        raise _FixtureSkip(f"{prog!r} not found on PATH")
    if found.startswith("/nix/store/"):
        # Keep the store path unresolved: applet symlinks (sha256sum ->
        # coreutils) dispatch on the invocation name, and resolving to
        # the multicall binary breaks hashing.
        real = found
    else:
        real = os.path.realpath(found)
    if not real.startswith("/nix/store/"):
        raise _FixtureSkip(f"{prog!r} resolves to {real!r}, outside /nix/store")
    if not (os.path.isfile(real) and os.access(real, os.X_OK)):
        raise _FixtureSkip(f"{real!r} is not an executable regular file")
    return real


def _ambient_fixture() -> tuple[str, str, str]:
    """Return (tools_dir, sha_bin, jdk_home) or raise _FixtureSkip."""
    if not os.path.isdir("/nix/store"):
        raise _FixtureSkip("no /nix/store on this host")
    try:
        sha = _resolve_store_executable("sha256sum")
    except _FixtureSkip:
        sha = None
    java = _resolve_store_executable("java")
    if sha is not None:
        tools_dir = os.path.dirname(sha)
    else:
        tools_dir = os.path.dirname(java)
    if not tools_dir.startswith("/nix/store/"):
        raise _FixtureSkip(f"ambient tools dir {tools_dir!r} outside /nix/store")
    if sha is None:
        candidate = os.path.join(tools_dir, "sha256sum")
        if os.path.isfile(candidate) and os.access(candidate, os.X_OK):
            sha = candidate
        else:
            raise _FixtureSkip(
                "sha256sum not resolvable to a store executable "
                f"(and none beside java in {tools_dir!r})")
    try:
        entries = os.listdir(tools_dir)
    except OSError as exc:
        raise _FixtureSkip(f"cannot list {tools_dir!r}: {exc}")
    execs = [e for e in entries
             if os.path.isfile(os.path.join(tools_dir, e))
             and os.access(os.path.join(tools_dir, e), os.X_OK)]
    if not execs:
        raise _FixtureSkip(f"no executable regular files in {tools_dir!r}")
    if len(execs) + 2 > 1024:
        raise _FixtureSkip(
            f"too many executables in {tools_dir!r} ({len(execs)}; "
            "recipe seed cap is 1024)")
    if (os.path.basename(java) != "java"
            or os.path.basename(os.path.dirname(java)) != "bin"):
        raise _FixtureSkip(
            f"store java {java!r} is not in a <jdk-home>/bin layout")
    jdk_home = os.path.dirname(os.path.dirname(java))
    return tools_dir, sha, jdk_home


def _fake_nix_script(marker: str, payload: str, exit_code: int) -> str:
    return (
        "#!/bin/sh\n"
        f": > {shlex.quote(marker)}\n"
        f"printf '%s\\n' {shlex.quote(payload)}\n"
        f"exit {exit_code}\n"
    )


class InstallToolRuntimeRootsFailure(unittest.TestCase):
    def _run_leg(self, payload: str, exit_code: int,
                 stderr_marker: str) -> None:
        try:
            tools_dir, sha_bin, jdk_home = _ambient_fixture()
        except _FixtureSkip as exc:
            _loud_skip(self, str(exc))
            return
        if shutil.which("make") is None:
            _loud_skip(self, "make not found on PATH")
            return
        print(f"{TAG} tools-dir={tools_dir} sha={sha_bin} "
              f"jdk-home={jdk_home}", flush=True)
        with tempfile.TemporaryDirectory(
                prefix="tool-runtime-roots-failure-") as tmp:
            libexec = os.path.join(tmp, "prefix", "libexec", "ghc-jvm")
            os.makedirs(libexec)
            with open(os.path.join(libexec, "jdk-home.txt"), "w",
                      encoding="utf-8") as fh:
                fh.write(jdk_home + "\n")
            with open(os.path.join(libexec, "sha256sum-path.txt"), "w",
                      encoding="utf-8") as fh:
                fh.write(sha_bin + "\n")
            with open(os.path.join(libexec, "frontend-tools-path.txt"),
                      "w", encoding="utf-8") as fh:
                fh.write(tools_dir + "\n")
            frontend = os.path.join(
                libexec, "frontend", "bin", "ghc-jvm-frontend")
            os.makedirs(os.path.dirname(frontend))
            with open(frontend, "wb") as fh:
                fh.write(b"inert-fixture-frontend\n")
            os.chmod(frontend, 0o755)
            sha_root = ("/nix/store/"
                        + sha_bin.split("/nix/store/", 1)[1].split("/", 1)[0])
            frontend_sha = hashlib.sha256(
                b"inert-fixture-frontend\n").hexdigest()
            with open(os.path.join(
                    libexec, "frontend-producer-seeds.txt"),
                    "w", encoding="utf-8") as fh:
                fh.write(f"frontend {frontend_sha}\n{sha_root}\n")
            roots_record = os.path.join(
                libexec, "tool-runtime-read-roots.txt")
            seeds_record = os.path.join(
                libexec, "tool-runtime-read-seeds.txt")
            with open(roots_record, "wb") as fh:
                fh.write(SENTINEL_ROOTS)
            with open(seeds_record, "wb") as fh:
                fh.write(SENTINEL_SEEDS)
            marker = os.path.join(tmp, "fake-nix-invoked")
            fake_nix = os.path.join(tmp, "fake-nix")
            with open(fake_nix, "w", encoding="utf-8") as fh:
                fh.write(_fake_nix_script(marker, payload, exit_code))
            os.chmod(fake_nix, 0o755)
            proc = subprocess.run(
                ["make", "install-tool-runtime-roots",
                 f"PREFIX={os.path.join(tmp, 'prefix')}",
                 f"TOOL_RUNTIME_NIX={fake_nix}"],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=180)
            self.assertTrue(
                os.path.isfile(marker),
                "fake nix never ran: the query-failure path was not "
                "exercised (vacuous PASS)")
            self.assertEqual(
                proc.returncode, 2,
                f"stdout={proc.stdout!r} stderr={proc.stderr!r}")
            self.assertIn(stderr_marker, proc.stderr, proc.stderr)
            self.assertNotIn(SEED_REFUSAL_MARKER, proc.stderr,
                             proc.stderr)
            with open(roots_record, "rb") as fh:
                self.assertEqual(fh.read(), SENTINEL_ROOTS)
            with open(seeds_record, "rb") as fh:
                self.assertEqual(fh.read(), SENTINEL_SEEDS)
            for leftover in ("tool-runtime-read-roots.txt.raw",
                             "tool-runtime-read-roots.txt.new",
                             "tool-runtime-read-seeds.txt.new"):
                self.assertFalse(
                    os.path.exists(os.path.join(libexec, leftover)),
                    leftover)

    def test_partial_output_exit_1(self) -> None:
        self._run_leg(LEG1_PAYLOAD, 1, LEG1_STDERR_MARKER)

    def test_non_store_line_exit_0(self) -> None:
        self._run_leg(LEG2_PAYLOAD, 0, LEG2_STDERR_MARKER)


if __name__ == "__main__":
    unittest.main()
