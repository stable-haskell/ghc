# SPDX-License-Identifier: Apache-2.0
"""Flagship ghcup CLI acceptance triad: ``+`` / ``-`` / regression.

Lane 8 wires the ``ghcup`` flagship leg into ``scripts/eco_ghcup.py`` as a
live ``--check`` differential CLI acceptance, following the slice 3
(``255a23687``) and lane 40 real-compilation pattern:

* ``ghcup-cli`` (owner ``ghcup``): a real base-only Haskell CLI probe
  (``GHCUP_CLI_PROBE_HS``) with PVP/SemVer ordering, strict ``key: value``
  metadata parsing, base-only SHA-256 download-plan verification, and a
  ``--version`` / ``list`` / ``metadata`` / ``show`` / ``help``
  subcommand surface. Every binary under test is compiled from the exact
  embedded ``.hs`` source (``INV-TEST-004``); no Python ships in the
  binary (``INV-COMP-006``).

``+`` legs verify the live acceptance: ``eco_ghcup.py --check`` exits 0,
every valid subcommand is byte-identical between the compiled binary and
the Python reference oracle, and the ``jvm-unknown-java25-ghc`` leg runs
when that toolchain is installed (otherwise the skip names the
native-oracle-only evidence).

``-`` legs verify fail-closed behavior: malformed versions/YAML, SHA
conflicts and tampered payloads, invalid subcommands, missing required
arguments, unknown tools, and corrupt/unreadable metadata files are all
refused deterministically (mirrored in Python and self-checked by the
Haskell binary).

Regression legs pin the CLI/stdout contract for tool 1.1 (subcommand
set, exact stdout bytes, determinism, base-only probe provenance) and
record the previously failing case: ``--check`` was an unrecognized
argument (exit 2) before lane 8.
"""
from __future__ import annotations

import hashlib
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import eco_ghcup as E

ECO_GHCUP = ROOT / "scripts/eco_ghcup.py"

#: Pinned stdout canaries (exact CLI bytes; guarded against joint drift of
#: the Haskell probe and the Python oracle together).
EXPECTED_VERSION = b"ghcup 0.1.9\n"
EXPECTED_LIST = (b"ghcup-list ok tools=3 "
                 b"selected=ghc-9.14.1,cabal-install-3.17.0.0,hls-2.9.0.1\n")
EXPECTED_METADATA = (b"tool: ghc\n"
                     b"version: 9.14.1\n"
                     b"url: https://downloads.haskell.org/ghc-9.14.1.tar.xz\n"
                     b"sha256: bc454e0c97058a9d66a762a99dd4a88b6ac693cdb60"
                     b"43843d84ea415f3391117\n")
EXPECTED_SHOW = {
    "ghc": b"ghc: 9.14.1\n",
    "cabal-install": b"cabal-install: 3.17.0.0\n",
    "hls": b"hls: 2.9.0.1\n",
}
EXPECTED_HELP = (b"usage: ghcup-cli [--version] <command>\n"
                 b"\n"
                 b"commands:\n"
                 b"  list\n"
                 b"  metadata [--file PATH]\n"
                 b"  show <tool>\n"
                 b"  help\n")

#: One compiled probe per test-session process (native ghc, INV-TEST-004).
_CLI_EXE: Path | None = None


def _native_cli() -> Path:
    """Compile the embedded probe with native ``ghc`` (cached per session)."""
    global _CLI_EXE
    if _CLI_EXE is not None and _CLI_EXE.is_file():
        return _CLI_EXE
    ghc = shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("native ghc not on PATH; "
                                "native-oracle parity unavailable")
    work = Path(tempfile.mkdtemp(prefix="flag-ghcup-cli-"))
    src = work / "Main.hs"
    src.write_text(E.GHCUP_CLI_PROBE_HS, encoding="utf-8")
    exe = work / "ghcup-cli"
    try:
        proc = subprocess.run(
            [ghc, "-O1", "--make", str(src), "-o", str(exe)],
            cwd=work, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            timeout=300)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(f"probe compile timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        tail = (proc.stderr + proc.stdout).decode(
            "utf-8", "replace").strip().splitlines()
        raise AssertionError("probe compile failed: "
                             + "; ".join(tail[-4:]))
    _CLI_EXE = exe
    return exe


def _run_cli(exe: Path, argv: list[str],
             timeout: float = 60.0) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run([str(exe), *argv], cwd=exe.parent,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout)


class TestGHCupCheckPositive(unittest.TestCase):
    def test_check_exits_zero(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(ECO_GHCUP), "--check"],
            cwd=ROOT, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            timeout=600)
        self.assertEqual(proc.returncode, 0,
                         (proc.stdout + proc.stderr).decode(
                             "utf-8", "replace")[-2000:])
        self.assertIn(b"--check PASS", proc.stdout)

    def test_valid_subcommands_byte_identical(self) -> None:
        exe = _native_cli()
        cases: list[tuple[list[str], bytes]] = [
            (["--version"], EXPECTED_VERSION),
            (["list"], EXPECTED_LIST),
            (["metadata"], EXPECTED_METADATA),
            (["--help"], EXPECTED_HELP),
            (["help"], EXPECTED_HELP),
        ]
        for argv, pinned in cases:
            with self.subTest(argv=argv):
                oracle = E.check_cli_expected(argv)
                self.assertEqual(oracle, pinned)
                rec = _run_cli(exe, argv)
                self.assertEqual(rec.returncode, 0, argv)
                self.assertTrue(
                    E.check_stdout_equal(pinned, rec.stdout), argv)

    def test_show_tools_byte_identical(self) -> None:
        exe = _native_cli()
        for tool, pinned in EXPECTED_SHOW.items():
            with self.subTest(tool=tool):
                oracle = E.check_cli_expected(["show", tool])
                self.assertEqual(oracle, pinned)
                rec = _run_cli(exe, ["show", tool])
                self.assertEqual(rec.returncode, 0, tool)
                self.assertTrue(
                    E.check_stdout_equal(pinned, rec.stdout), tool)

    def test_metadata_file_byte_identical(self) -> None:
        exe = _native_cli()
        with tempfile.TemporaryDirectory(prefix="flag-ghcup-meta-") as tmp:
            good = Path(tmp) / "good.meta"
            good.write_text(E.GHCUP_CHECK_META, encoding="utf-8")
            argv = ["metadata", "--file", str(good)]
            oracle = E.check_cli_expected(argv)
            self.assertEqual(oracle, EXPECTED_METADATA)
            rec = _run_cli(exe, argv)
            self.assertEqual(rec.returncode, 0)
            self.assertTrue(
                E.check_stdout_equal(EXPECTED_METADATA, rec.stdout))

    def test_python_oracle_plan_parity(self) -> None:
        plan = E.ghcup_check_resolve_plan()
        self.assertEqual(dict(plan), {"ghc": "9.14.1",
                                     "cabal-install": "3.17.0.0",
                                     "hls": "2.9.0.1"})
        rendered = ",".join(f"{name}-{ver}" for name, ver in plan)
        self.assertIn(rendered, EXPECTED_LIST.decode("utf-8"))
        meta = E.ghcup_check_parse_yaml(E.GHCUP_CHECK_META)
        self.assertEqual(meta["tool"], "ghc")
        self.assertEqual(meta["version"], "9.14.1")
        for _name, _ver, payload, pin in E.GHCUP_CHECK_INDEX:
            if pin:
                self.assertEqual(E.ghcup_check_sha256hex(payload), pin,
                                 _name)

    def test_probe_source_provenance(self) -> None:
        digest = E.probe_source_sha(E.GHCUP_CLI_PROBE_HS)
        self.assertRegex(digest, r"^[0-9a-f]{64}$")
        self.assertEqual(digest, hashlib.sha256(
            E.GHCUP_CLI_PROBE_HS.encode("utf-8")).hexdigest())
        try:
            import run_flagship_apps_matrix as M
        except ImportError:
            self.skipTest("run_flagship_apps_matrix unavailable")
        else:
            self.assertEqual(list(E.GHCUP_CHECK_INDEX), list(M.GHCUP_INDEX))
            self.assertEqual(E.GHCUP_CHECK_META, M.GHCUP_SAMPLE_META)

    def test_jvm_backend_parity_when_available(self) -> None:
        jvm = shutil.which("jvm-unknown-java25-ghc")
        if jvm is None:
            self.skipTest("jvm-unknown-java25-ghc not installed; "
                          "native-oracle parity only")
        with tempfile.TemporaryDirectory(prefix="flag-ghcup-jvm-") as tmp:
            work = Path(tmp)
            src = work / "Main.hs"
            src.write_text(E.GHCUP_CLI_PROBE_HS, encoding="utf-8")
            exe = work / "ghcup-cli-jvm"
            comp = subprocess.run(
                [jvm, "-O1", "--make", str(src), "-o", str(exe)],
                cwd=work, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                timeout=600)
            self.assertEqual(comp.returncode, 0)
            for argv, pinned in ((["--version"], EXPECTED_VERSION),
                                 (["list"], EXPECTED_LIST)):
                rec = subprocess.run(
                    [str(exe), *argv], cwd=work,
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    timeout=120)
                self.assertTrue(
                    E.check_stdout_equal(pinned, rec.stdout), argv)


class TestGHCupCheckNegative(unittest.TestCase):
    def test_malformed_versions_refused(self) -> None:
        for bad in ("9.x", "3", "1.0-", "1.0-a b", "", "ghc-9.14.1"):
            with self.assertRaises(E.CheckError, msg=bad):
                E.ghcup_check_parse_version(bad)

    def test_prerelease_orders_below_release(self) -> None:
        rel = E.ghcup_check_parse_version("9.14.1")
        pre = E.ghcup_check_parse_version("9.14.1-rc1")
        self.assertEqual(E.ghcup_check_cmp_versions(pre, rel), -1)
        self.assertEqual(E.ghcup_check_cmp_versions(rel, pre), 1)
        self.assertEqual(E.ghcup_check_cmp_versions(rel, rel), 0)
        self.assertEqual(E.ghcup_check_cmp_versions(
            E.ghcup_check_parse_version("9.12.2"), rel), -1)

    def test_malformed_yaml_refused(self) -> None:
        with self.assertRaises(E.CheckError):
            E.ghcup_check_parse_yaml("tool ghc\n")
        with self.assertRaises(E.CheckError):
            E.ghcup_check_parse_yaml(": novalue\n")

    def test_sha_conflict_refused(self) -> None:
        index = [("ghc", "9.14.1", "payload-a", "0" * 64),
                 ("ghc", "9.14.1", "payload-b", "1" * 64)]
        with self.assertRaises(E.CheckError) as ctx:
            E.ghcup_check_resolve_plan(index)
        self.assertIn("sha-conflict", str(ctx.exception))

    def test_tampered_payload_refused(self) -> None:
        good_pin = E.GHCUP_CHECK_INDEX[1][3]
        index = [("ghc", "9.14.1",
                  "ghc-9.14.1-linux-aarch64-tarball-seed-v1",
                  "f" + good_pin[1:])]
        with self.assertRaises(E.CheckError) as ctx:
            E.ghcup_check_resolve_plan(index)
        self.assertIn("sha-mismatch", str(ctx.exception))

    def test_cli_invalid_subcommand_refused(self) -> None:
        exe = _native_cli()
        rec = _run_cli(exe, ["frobnicate"])
        self.assertEqual(rec.returncode, 1)
        self.assertIn(b"unknown command", rec.stderr)

    def test_cli_missing_arg_refused(self) -> None:
        exe = _native_cli()
        for argv in ([], ["show"], ["metadata", "--file"]):
            with self.subTest(argv=argv):
                rec = _run_cli(exe, argv)
                self.assertEqual(rec.returncode, 2, argv)
                self.assertTrue(rec.stderr, argv)

    def test_cli_unknown_tool_refused(self) -> None:
        exe = _native_cli()
        rec = _run_cli(exe, ["show", "no-such-tool"])
        self.assertEqual(rec.returncode, 1)
        self.assertIn(b"unknown tool", rec.stderr)

    def test_cli_corrupt_metadata_file_refused(self) -> None:
        exe = _native_cli()
        with tempfile.TemporaryDirectory(prefix="flag-ghcup-bad-") as tmp:
            bad = Path(tmp) / "bad.meta"
            bad.write_text("tool ghc\n", encoding="utf-8")
            rec = _run_cli(exe, ["metadata", "--file", str(bad)])
            self.assertEqual(rec.returncode, 1)
            self.assertIn(b"malformed-yaml-line", rec.stderr)
            rec = _run_cli(exe, ["metadata", "--file",
                                 str(Path(tmp) / "absent.meta")])
            self.assertEqual(rec.returncode, 1)
            self.assertIn(b"cannot read file", rec.stderr)

    def test_oracle_mirrors_cli_refusals(self) -> None:
        for argv in ([], ["show"], ["metadata", "--file"],
                     ["frobnicate"], ["show", "no-such-tool"]):
            with self.subTest(argv=argv):
                with self.assertRaises(E.CheckError, msg=str(argv)):
                    E.check_cli_expected(argv)

    def test_mutated_stdout_rejected(self) -> None:
        self.assertFalse(E.check_stdout_equal(EXPECTED_LIST,
                                             EXPECTED_LIST + b" "))
        self.assertFalse(E.check_stdout_equal(EXPECTED_LIST, b""))
        self.assertFalse(E.check_stdout_equal(EXPECTED_LIST,
                                             EXPECTED_LIST[:-1]))
        self.assertFalse(E.check_stdout_equal(b"", b""))


class TestGHCupCheckRegression(unittest.TestCase):
    def test_check_flag_registered(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(ECO_GHCUP), "--help"],
            cwd=ROOT, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            timeout=60)
        self.assertEqual(proc.returncode, 0)
        self.assertIn(b"--check", proc.stdout)

    def test_stdout_canaries_pinned(self) -> None:
        self.assertEqual(E.check_cli_expected(["--version"]),
                         EXPECTED_VERSION)
        self.assertEqual(E.check_cli_expected(["list"]), EXPECTED_LIST)
        self.assertEqual(E.check_cli_expected(["metadata"]),
                         EXPECTED_METADATA)
        self.assertEqual(E.ghcup_check_usage(), EXPECTED_HELP)
        for tool, pinned in EXPECTED_SHOW.items():
            self.assertEqual(E.check_cli_expected(["show", tool]), pinned)

    def test_tool_identity_pinned(self) -> None:
        self.assertEqual(E.TOOL, "eco_ghcup.py")
        self.assertEqual(E.TOOL_VERSION, "1.1")
        self.assertEqual(E.SCHEMA, 1)
        for key in ("ghc_source", "ghc_source_profile", "jstg_abi",
                    "rts_abi", "jvm", "jvm_version", "machine",
                    "machine_model", "profiles"):
            self.assertTrue(E.COMPAT_PROFILE[key], key)

    def test_cli_deterministic(self) -> None:
        exe = _native_cli()
        first = _run_cli(exe, ["list"])
        second = _run_cli(exe, ["list"])
        self.assertEqual(first.returncode, 0)
        self.assertEqual(first.stdout, second.stdout)
        self.assertTrue(E.check_stdout_equal(first.stdout, second.stdout))

    def test_probe_is_pure_haskell_base_only(self) -> None:
        # INV-COMP-006: no Python (or shell) in the shipped probe source.
        lowered = E.GHCUP_CLI_PROBE_HS.lower()
        self.assertNotIn("python", lowered)
        self.assertNotIn("subprocess", lowered)
        self.assertIn("module Main (main) where", E.GHCUP_CLI_PROBE_HS)
        allowed_roots = ("Control", "Data", "System")
        for line in E.GHCUP_CLI_PROBE_HS.splitlines():
            stripped = line.strip()
            if stripped.startswith("import "):
                root = stripped.split()[1].split(".")[0]
                self.assertIn(root, allowed_roots, stripped)


if __name__ == "__main__":
    unittest.main()
