# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for Wave-3 flagship builds (``pandoc``, ``ghcup``).

``scripts/run_flagship_wave3_real.py`` drives the real upstream
``pandoc``/``ghcup`` tools through the Wave-1/2 offline, fail-closed
pipeline (``INV-FFI-004``): hash-verified pinned sdists are built with
the pinned native compiler per variant when pins exist; otherwise a
real nix-built store binary gets live functional checks
(``prebuilt-store-binary``); otherwise an honest
``MISSING_OFFLINE_SOURCE`` is recorded (never fabricated, never a
Haskell reimplementation).

``+`` legs verify real-source provenance (fixture pins + digests),
store-only toolchains, deterministic prebuilt selection, the live
functional canaries (fixture binaries plus the real store ``pandoc``
when present), the generic ``ghc --make`` harness path with the real
stock compiler, and ``--dry-run`` plans for both hosts.

``-`` legs verify fail-closed refusal: corrupt/unpinned sources,
Homebrew/``/usr/local`` compilers (``INV-FFI-004``), missing tarball
dirs, unsafe tar members, broken canary binaries, tampered receipts,
and cross-host ``--check`` mislabeling.

Regression legs pin the CLI/schema contract, atomic receipt bytes,
secret-env scrubbing, child timeout records, version tiebreaks, the
``.cabal`` parser edge cases, and the suite descriptors.
"""
from __future__ import annotations

import io
import json
import os
import platform
import sys
import tarfile
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_wave3_real as M

PANDOC_SPEC = next(s for s in M.TOOLS if s["name"] == "pandoc")
GHCUP_SPEC = next(s for s in M.TOOLS if s["name"] == "ghcup")

FAKE_PANDOC_VERSION = "pandoc 3.7.0.2"
FAKE_GHCUP_VERSION = "ghcup 0.1.50.0"


def _write_exe(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    path.chmod(0o755)
    return path


def _fake_pandoc(path: Path, version: str = FAKE_PANDOC_VERSION,
                 broken: bool = False) -> Path:
    """Fixture ``pandoc``: ``--version`` names pandoc, stdin md -> html."""
    body = (
        "#!/bin/sh\n"
        'if [ "$1" = "--version" ]; then\n'
        f'  echo "{version}"; exit 0\n'
        "fi\n"
    )
    if broken:
        body += "echo 'cannot convert'; exit 1\n"
    else:
        body += ("cat > /dev/null\n"
                 'printf "<h1 id=\\"wave3\\">Wave3</h1>\\n'
                 '<p>Hello <em>world</em></p>\\n"\n'
                 "exit 0\n")
    return _write_exe(path, body)


def _fake_ghcup(path: Path, version: str = FAKE_GHCUP_VERSION,
                broken: str | None = None) -> Path:
    """Fixture ``ghcup`` with offline-safe ``--version``/``--numeric``
    /``--help``. ``broken`` names the flag that misbehaves."""
    ver_out = "not-a-toolchain-manager" if broken == "version" else version
    num_out = "abc" if broken == "numeric" else "0.1.50.0"
    help_out = ("nothing to see here" if broken == "help"
                else "ghcup: the Haskell toolchain installer\\n"
                     "install ghc|cabal|hls|stack for a toolchain\\n")
    body = (
        "#!/bin/sh\n"
        'if [ "$1" = "--version" ]; then\n'
        f'  printf "{ver_out}\\n"; exit 0\n'
        "fi\n"
        'if [ "$1" = "--numeric-version" ]; then\n'
        f'  printf "{num_out}\\n"; exit 0\n'
        "fi\n"
        'if [ "$1" = "--help" ]; then\n'
        f'  printf "{help_out}"; exit 0\n'
        "fi\n"
        "exit 1\n"
    )
    return _write_exe(path, body)


def _make_store_dir() -> tempfile.TemporaryDirectory:
    """Fixture Nix store with two pandoc versions and one ghcup."""
    tmp = tempfile.TemporaryDirectory(prefix="wave3-store-")
    root = Path(tmp.name)
    _fake_pandoc(root / "aaaa-pandoc-cli-3.6" / "bin" / "pandoc",
                 version="pandoc 3.6")
    _fake_pandoc(root / "bbbb-pandoc-cli-3.7.0.2" / "bin" / "pandoc")
    _fake_ghcup(root / "cccc-ghcup-0.1.50.0" / "bin" / "ghcup")
    return tmp


def _make_sdist(tmpdir: Path, stem: str, with_suite: bool = False) -> Path:
    """Minimal real-looking sdist tarball (harness fixture, not upstream)."""
    top = tmpdir / stem
    (top).mkdir(parents=True, exist_ok=True)
    exe_name = stem.rsplit("-", 1)[0]
    cabal = (f"cabal-version: 2.4\nname: {exe_name}\nversion: 0\n"
             f"executable {exe_name}\n  main-is: Main.hs\n"
             f"  default-language: Haskell2010\n")
    if with_suite:
        cabal += ("test-suite spec\n  type: exitcode-stdio-1.0\n"
                  "  main-is: Spec.hs\n  default-language: Haskell2010\n")
    (top / f"{exe_name}.cabal").write_text(cabal, encoding="utf-8")
    (top / "Main.hs").write_text(
        "module Main where\n\nmain :: IO ()\n"
        'main = putStrLn "wave3-fixture-ok"\n',
        encoding="utf-8")
    tarball = tmpdir / f"{stem}.tar.gz"
    with tarfile.open(tarball, "w:gz") as tf:
        tf.add(top, arcname=stem)
    return tarball


def _fixture_pins(tarball: Path) -> dict:
    stem = tarball.name[: -len(".tar.gz")]
    digest = M._sha256_file(tarball)
    return {stem: {"url": f"https://example.invalid/{stem}.tar.gz",
                   "nix_sha256": "0" * 52, "sha256": digest}}


class _StoreEnv:
    """Point ``NIX_STORE_DIR`` at a fixture store for one test."""

    def __init__(self, path: str) -> None:
        self.path = path
        self.old = os.environ.get("NIX_STORE_DIR")

    def __enter__(self) -> str:
        os.environ["NIX_STORE_DIR"] = self.path
        return self.path

    def __exit__(self, *exc: object) -> None:
        if self.old is None:
            del os.environ["NIX_STORE_DIR"]
        else:
            os.environ["NIX_STORE_DIR"] = self.old


class TestWave3RealSourcePositive(unittest.TestCase):
    def test_pins_absent_degrades_to_missing_not_crash(self) -> None:
        pins, problem = M._load_pins()
        if M.PINS_FILE.is_file():
            self.assertEqual(problem, None)
            self.assertTrue(pins)
        else:
            self.assertEqual(pins, {})
            self.assertTrue(problem)
            self.assertIn("pins file absent", problem)
        with tempfile.TemporaryDirectory() as tmp:
            src, tb = M._verify_tool_source(PANDOC_SPEC, Path(tmp), pins)
            self.assertEqual(src["status"], "MISSING_OFFLINE_SOURCE")
            self.assertTrue(src["reason"])
            self.assertIsNone(tb)

    def test_fixture_source_verifies_against_fixture_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tarball = _make_sdist(tmpdir, "pandoc-9.9.9")
            pins = _fixture_pins(tarball)
            src, tb = M._verify_tool_source(
                {"name": "pandoc", "tarball_glob": "pandoc-*.tar.gz"},
                tmpdir, pins)
            self.assertEqual(src["status"], "VERIFIED")
            self.assertEqual(src["sha256"], pins["pandoc-9.9.9"]["sha256"])
            self.assertRegex(src["sha256"], r"^[0-9a-f]{64}$")
            self.assertEqual(tb, tarball)

    def test_nix_b32_decoder_matches_nix_hash(self) -> None:
        self.assertEqual(
            M._nix_b32_decode(
                "1b8m03r63zqhnjf7l5wnldhh7c134ap5vpj0850ymkq1iyzicy5s"
            ).hex(),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f200"
            "15ad")
        with self.assertRaises(ValueError):
            M._nix_b32_decode("!!!!")

    def test_prebuilt_selection_prefers_newest(self) -> None:
        store = _make_store_dir()
        try:
            with _StoreEnv(store.name):
                binary, cands = M._select_prebuilt(PANDOC_SPEC)
                self.assertIsNotNone(binary)
                assert binary is not None
                self.assertIn("3.7.0.2", str(binary))
                self.assertEqual(len(cands), 2)
                self.assertEqual(cands, sorted(cands))
                gbinary, gcands = M._select_prebuilt(GHCUP_SPEC)
                self.assertIsNotNone(gbinary)
                self.assertEqual(len(gcands), 1)
        finally:
            store.cleanup()

    def test_prebuilt_tiebreak_is_lexicographic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for tag in ("aaaa-pandoc-cli-3.7.0.2", "zzzz-pandoc-cli-3.7.0.2"):
                _fake_pandoc(root / tag / "bin" / "pandoc")
            with _StoreEnv(str(root)):
                binary, cands = M._select_prebuilt(PANDOC_SPEC)
                self.assertIsNotNone(binary)
                assert binary is not None
                self.assertIn("zzzz-pandoc-cli-3.7.0.2", str(binary))
                self.assertEqual(len(cands), 2)

    def test_pandoc_canary_passes_on_fixture_binary(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            binary = _fake_pandoc(tmpdir / "bin" / "pandoc")
            functional, problems = M._check_pandoc(
                binary, tmpdir / "work", os.environ.get("PATH", ""))
            self.assertEqual(problems, [])
            self.assertEqual(
                (functional["passed"], functional["failed"],
                 functional["total"]), (2, 0, 2))
            self.assertRegex(functional["binary_sha256"], r"^[0-9a-f]{64}$")
            self.assertRegex(functional["render_sha256"], r"^[0-9a-f]{64}$")
            self.assertIn("pandoc 3.7.0.2", functional["version"])

    def test_ghcup_canary_passes_on_fixture_binary(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            binary = _fake_ghcup(tmpdir / "bin" / "ghcup")
            functional, problems = M._check_ghcup(
                binary, tmpdir / "work", os.environ.get("PATH", ""))
            self.assertEqual(problems, [])
            self.assertEqual(
                (functional["passed"], functional["failed"],
                 functional["total"]), (3, 0, 3))
            self.assertRegex(functional["binary_sha256"], r"^[0-9a-f]{64}$")

    def test_generic_build_with_real_stock_ghc(self) -> None:
        try:
            ghc, _version = M._resolve_compiler("stock", None)
        except SystemExit as exc:
            self.skipTest(f"stock compiler unavailable: {exc}")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tarball = _make_sdist(tmpdir, "wave3fixture-0.1")
            dest = tmpdir / "unpacked"
            dest.mkdir()
            top = M._safe_unpack(tarball, dest)
            out_bin = tmpdir / "wave3fixture"
            build = M._build_generic(top, ghc, out_bin, tmpdir / "autogen")
            self.assertEqual(build["exit_code"], 0)
            self.assertFalse(build["timed_out"])
            self.assertTrue(out_bin.is_file())
            rec = M._run_child([str(out_bin)], cwd=tmpdir,
                               timeout=M.SHORT_TIMEOUT)
            self.assertEqual(rec["exit_code"], 0)
            self.assertIn("wave3-fixture-ok", rec["stdout"])

    def test_dry_run_plan_schema_both_hosts(self) -> None:
        for host in ("local", "x86_64-linux-9", "linux-9"):
            with self.subTest(host=host):
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = M.main(["--dry-run", "--host", host])
                self.assertEqual(rc, 0)
                plan = json.loads(buf.getvalue())
                for key in ("tool", "mode", "compat", "host", "compilers",
                            "tool_bins", "sources", "prebuilt", "suites"):
                    with self.subTest(key=key):
                        self.assertIn(key, plan)
                self.assertEqual(plan["mode"], "dry-run")
                self.assertEqual(plan["host"]["name"],
                                 M._normalize_host(host))
                expected = (host == "local" or
                            (sys.platform.startswith("linux")
                             and platform.machine() == "x86_64"))
                self.assertEqual(plan["host"]["can_execute_here"], expected)

    def test_full_check_writes_receipt_consistent_with_validation(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "sub" / "wave3-receipt.json"
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = M.main(["--check", "--receipt", str(receipt)])
            self.assertIn(rc, (0, 1))
            self.assertTrue(receipt.is_file())
            self.assertEqual(list(Path(tmp).rglob("*.tmp")), [])
            doc = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(doc["overall"],
                             "pass" if not doc["problems"] else "fail")
            for problem in M.validate_receipt(doc):
                self.assertIn(problem, doc["problems"])
            # An honest MISSING entry has no version to report; only
            # kinds that ran a binary must name it.
            self.assertFalse(any("version missing" in p
                                 for p in M.validate_receipt(doc)))
            # Discovery outcome must match what the driver itself sees.
            pandoc_binary, _ = M._select_prebuilt(PANDOC_SPEC)
            expected_kind = ("prebuilt-store-binary"
                             if pandoc_binary is not None
                             else "missing-offline-source")
            self.assertEqual(doc["tools"]["pandoc"]["kind"], expected_kind)
            ghcup_binary, _ = M._select_prebuilt(GHCUP_SPEC)
            expected_ghcup = ("prebuilt-store-binary"
                              if ghcup_binary is not None
                              else "missing-offline-source")
            self.assertEqual(doc["tools"]["ghcup"]["kind"], expected_ghcup)
            if expected_kind == "prebuilt-store-binary":
                for variant in ("stock", "stock-stable-ghc"):
                    rec = doc["tools"]["pandoc"]["variants"][variant]
                    self.assertEqual(rec["status"], "PREBUILT_VERIFIED")
                    self.assertTrue(rec["shared_binary"])


class TestWave3FailClosedNegative(unittest.TestCase):
    def test_homebrew_and_usrlocal_compilers_refused(self) -> None:
        for bad in ("/opt/homebrew/bin/ghc", "/usr/local/bin/ghc",
                    "/usr/bin/ghc", "ghc"):
            with self.subTest(compiler=bad):
                with self.assertRaises(SystemExit):
                    M._refuse_unless_store(bad, what="stock compiler")
                with self.assertRaises(SystemExit):
                    M._resolve_compiler("stock", bad)

    def test_corrupt_source_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tarball = _make_sdist(tmpdir / "orig", "pandoc-9.9.9")
            pins = _fixture_pins(tarball)
            data = bytearray(tarball.read_bytes())
            data[100] ^= 0xFF
            dirty = tmpdir / "pandoc-9.9.9.tar.gz"
            dirty.write_bytes(bytes(data))
            src, tb = M._verify_tool_source(
                {"name": "pandoc", "tarball_glob": "pandoc-*.tar.gz"},
                tmpdir, pins)
            self.assertEqual(src["status"], "CORRUPT")
            self.assertIsNone(tb)
            self.assertIn("mismatch", src["reason"])
            # End to end through collect_status with a fixture pins file:
            # the dirty tarball matches no pin stem and refuses closed.
            pins_file = tmpdir / "hackage-tarballs.nix"
            pins_file.write_text(
                '{ fetchurl }: {\n'
                '  "other-1.0" = fetchurl {\n'
                '    url = "https://example.invalid/other-1.0.tar.gz";\n'
                '    sha256 = "'
                + "0" * 52 + '";\n  };\n}\n',
                encoding="utf-8")
            old_pins = M.PINS_FILE
            M.PINS_FILE = pins_file
            try:
                with tempfile.TemporaryDirectory() as scratch:
                    doc, problems = M.collect_status(
                        tarball_dir=tmpdir, stock_ghc=None, oracle_ghc=None,
                        scratch=Path(scratch))
            finally:
                M.PINS_FILE = old_pins
            self.assertEqual(
                doc["tools"]["pandoc"]["source"]["status"], "CORRUPT")
            self.assertTrue(problems)
            self.assertEqual(doc["overall"], "fail")
            # A corrupt sdist stays CORRUPT on the receipt (never
            # relabeled MISSING by the prebuilt fallback) and fails
            # validation even though the prebuilt canary itself passed.
            self.assertTrue(any("corrupt offline source" in p
                                for p in M.validate_receipt(doc)))

    def test_unpinned_stem_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            _make_sdist(tmpdir, "pandoc-9.9.9")
            src, tb = M._verify_tool_source(
                {"name": "pandoc", "tarball_glob": "pandoc-*.tar.gz"},
                tmpdir, {})
            # Empty pins: honestly unverifiable, never built.
            self.assertEqual(src["status"], "MISSING_OFFLINE_SOURCE")
            self.assertIsNone(tb)
            src2, _ = M._verify_tool_source(
                {"name": "pandoc", "tarball_glob": "pandoc-*.tar.gz"},
                tmpdir, {"other-1.0": {"url": "x", "nix_sha256": "y",
                                       "sha256": "z"}})
            self.assertEqual(src2["status"], "CORRUPT")
            self.assertIn("no pin", src2["reason"])

    def test_unsafe_tar_member_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            evil = tmpdir / "evil.tar.gz"
            with tarfile.open(evil, "w:gz") as tf:
                info = tarfile.TarInfo(name="../evil.hs")
                payload = b"evil"
                info.size = len(payload)
                import io as _io
                tf.addfile(info, _io.BytesIO(payload))
            dest = tmpdir / "out"
            dest.mkdir()
            with self.assertRaises(ValueError):
                M._safe_unpack(evil, dest)

    def test_broken_pandoc_canary_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            binary = _fake_pandoc(tmpdir / "bin" / "pandoc", broken=True)
            _functional, problems = M._check_pandoc(
                binary, tmpdir / "work", os.environ.get("PATH", ""))
            self.assertTrue(problems)
            self.assertTrue(any("canary" in p for p in problems))
            bad_ver = _fake_pandoc(tmpdir / "bin2" / "pandoc",
                                   version="not a converter")
            _functional2, problems2 = M._check_pandoc(
                bad_ver, tmpdir / "work2", os.environ.get("PATH", ""))
            self.assertTrue(any("--version" in p for p in problems2))

    def test_broken_ghcup_flags_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            for broken, needle in (("version", "--version"),
                                   ("numeric", "--numeric-version"),
                                   ("help", "toolchain")):
                with self.subTest(broken=broken):
                    binary = _fake_ghcup(tmpdir / broken / "ghcup",
                                         broken=broken)
                    _functional, problems = M._check_ghcup(
                        binary, tmpdir / f"work-{broken}",
                        os.environ.get("PATH", ""))
                    self.assertTrue(problems)
                    self.assertTrue(any(needle in p for p in problems))

    def test_missing_tarball_dir_recorded_not_crashing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "no-such-dir"
            with tempfile.TemporaryDirectory() as scratch:
                doc, problems = M.collect_status(
                    tarball_dir=missing, stock_ghc=None, oracle_ghc=None,
                    scratch=Path(scratch))
            self.assertTrue(problems)
            self.assertEqual(doc["overall"], "fail")
            for name in ("pandoc", "ghcup"):
                for variant in ("stock", "stock-stable-ghc"):
                    self.assertIn(
                        doc["tools"][name]["variants"][variant]["status"],
                        ("MISSING_OFFLINE_SOURCE", "BLOCKED_COMPILER",
                         "PREBUILT_VERIFIED", "PREBUILT_FAILED"))

    def test_receipt_validation_catches_tampering(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "r.json"
            with redirect_stdout(io.StringIO()):
                M.main(["--check", "--receipt", str(receipt)])
            doc = json.loads(receipt.read_text(encoding="utf-8"))
        doctored = json.loads(json.dumps(doc))
        doctored["tools"]["pandoc"]["kind"] = "prebuilt-store-binary"
        doctored["tools"]["pandoc"]["version"] = ""
        self.assertTrue(any("version missing" in p
                            for p in M.validate_receipt(doctored)))
        doctored2 = json.loads(json.dumps(doc))
        doctored2["tools"]["ghcup"]["variants"]["stock"][
            "status"] = "PROBED"
        self.assertTrue(M.validate_receipt(doctored2))
        doctored3 = json.loads(json.dumps(doc))
        doctored3["tools"]["pandoc"]["kind"] = "kernel-probe"
        self.assertTrue(any("probe" in p
                            for p in M.validate_receipt(doctored3)))
        doctored4 = json.loads(json.dumps(doc))
        doctored4["tools"]["pandoc"]["variants"]["stock"].update({
            "status": "PREBUILT_VERIFIED", "shared_binary": True,
            "binary": "/opt/homebrew/bin/pandoc",
            "binary_sha256": "0" * 64})
        doctored4["tools"]["pandoc"]["functional"] = {
            "binary": "/opt/homebrew/bin/pandoc",
            "binary_sha256": "0" * 64,
            "passed": 2, "failed": 0, "total": 2}
        self.assertTrue(any("INV-FFI-004" in p
                            for p in M.validate_receipt(doctored4)))
        doctored5 = json.loads(json.dumps(doc))
        doctored5["host"] = {"name": "mars-9", "platform": "x",
                             "machine": "y", "store_dir": "/nix/store"}
        self.assertTrue(any("host" in p
                            for p in M.validate_receipt(doctored5)))
        doctored6 = json.loads(json.dumps(doc))
        doctored6["tools"]["ghcup"]["suite"] = {"runner": "kernel-probe"}
        self.assertTrue(M.validate_receipt(doctored6))

    def test_check_linux9_mismatch_fails_closed(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            M._check_host_gate("x86_64-linux-9",
                               plat="darwin", mach="arm64")
        self.assertIn("remote_ssh.sh", str(ctx.exception.code))
        with self.assertRaises(SystemExit):
            M._check_host_gate("linux-9", plat="darwin", mach="arm64")
        self.assertEqual(
            M._check_host_gate("x86_64-linux-9",
                               plat="linux", mach="x86_64"),
            "x86_64-linux-9")
        self.assertEqual(
            M._check_host_gate("local", plat="darwin", mach="arm64"),
            "local")

    def test_check_gate_enforced_before_builds(self) -> None:
        if sys.platform.startswith("linux") and platform.machine(
        ) == "x86_64":
            self.skipTest("runs only off the Linux-9 builder")
        buf = io.StringIO()
        with redirect_stderr(buf):
            rc = M.main(["--check", "--host", "x86_64-linux-9"])
        self.assertEqual(rc, 2)
        self.assertIn("x86_64-linux-9", buf.getvalue())

    def test_unknown_host_and_flag_combos_rejected(self) -> None:
        with self.assertRaises(SystemExit):
            M._check_host_gate("mars-9")
        buf = io.StringIO()
        with redirect_stderr(buf):
            self.assertEqual(M.main(["--dry-run", "--host", "bogus"]), 2)
        with redirect_stderr(io.StringIO()):
            self.assertEqual(M.main(["--check", "--dry-run"]), 2)


class TestWave3HarnessDefectRegression(unittest.TestCase):
    def test_no_check_returns_usage_error(self) -> None:
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = M.main([])
        self.assertEqual(rc, 2)

    def test_tool_identity_and_variant_keys_pinned(self) -> None:
        self.assertEqual(M.TOOL, "run_flagship_wave3_real.py")
        self.assertEqual(M.TOOL_VERSION, "1.0")
        self.assertEqual(M.SCHEMA, 1)
        self.assertEqual(M.VARIANTS, ("stock", "stock-stable-ghc",
                                      "temurin-jar"))
        self.assertEqual([t["name"] for t in M.TOOLS],
                         ["pandoc", "ghcup"])
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = M.main(["--dry-run"])
        self.assertEqual(rc, 0)
        plan = json.loads(buf.getvalue())
        self.assertEqual(plan["tool"], M.TOOL)
        self.assertNotIn("probe", json.dumps(plan).lower())

    def test_receipt_bytes_deterministic_and_atomic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "r.json"
            doc = {"schema": 1, "b": [1, 2], "a": "x"}
            raw1 = M._atomic_write_json(receipt, doc)
            raw2 = M._atomic_write_json(receipt, doc)
            self.assertEqual(raw1, raw2)
            self.assertEqual(
                receipt.read_bytes(),
                (json.dumps(doc, indent=2, sort_keys=True) + "\n").encode())
            self.assertEqual(list(Path(tmp).rglob("*.tmp")), [])

    def test_secret_env_scrubbed(self) -> None:
        os.environ["WAVE3_TEST_TOKEN"] = "s3cr3t"
        os.environ["WAVE3_TEST_PASSWORD"] = "hunter2"
        try:
            env = M._sanitized_env({"EXTRA": "1"})
            self.assertNotIn("WAVE3_TEST_TOKEN", env)
            self.assertNotIn("WAVE3_TEST_PASSWORD", env)
            self.assertEqual(env["LC_ALL"], "C")
            self.assertEqual(env["TZ"], "UTC")
            self.assertEqual(env["EXTRA"], "1")
        finally:
            del os.environ["WAVE3_TEST_TOKEN"]
            del os.environ["WAVE3_TEST_PASSWORD"]

    def test_child_timeout_record_shape(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rec = M._run_child(
                [sys.executable, "-c", "import time; time.sleep(30)"],
                cwd=Path(tmp), timeout=0.2)
            self.assertTrue(rec["timed_out"])
            self.assertIsNone(rec["exit_code"])
            self.assertEqual(rec["stderr"], "timeout-expired")
            self.assertIn("command", rec)
            self.assertIn("wall_seconds", rec)

    def test_store_root_env_override(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            marker = Path(tmp) / "dir-foo"
            marker.mkdir()
            (marker / "sentinel").write_text("x", encoding="utf-8")
            with _StoreEnv(tmp):
                self.assertEqual(M._store_root(), Path(tmp))
                hits = M._store_glob("/nix/store/*-foo")
                self.assertIn(str(marker), hits)
                self.assertEqual(
                    M._refuse_unless_store(str(marker / "sentinel"),
                                           what="fixture"),
                    marker / "sentinel")
                with self.assertRaises(SystemExit):
                    M._refuse_unless_store("/nix/store/x", what="fixture")
        self.assertEqual(M._store_root(), Path("/nix/store"))

    def test_cabal_exe_info_edge_cases(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(tmpdir)
            pkg = tmpdir / "weird.cabal"
            pkg.write_text("name: weird\nversion: 0\n"
                           "executable weird\n  main-is: Main.hs\n"
                           "  default-language: Brainfuck\n",
                           encoding="utf-8")
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(tmpdir)
            pkg.write_text("name: weird\nversion: 0\n"
                           "library\n  exposed-modules: W\n",
                           encoding="utf-8")
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(tmpdir)
            pkg.write_text("name: nodlang\nversion: 0\n"
                           "executable nodlang\n  main-is: Main.hs\n",
                           encoding="utf-8")
            # Empty/absent default-language is Cabal's own default.
            self.assertEqual(M._cabal_exe_info(tmpdir),
                             ("weird.cabal", "Main.hs", "-XHaskell2010"))

    def test_suite_descriptors(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tarball = _make_sdist(tmpdir, "ghcup-9.9.9", with_suite=True)
            dest = tmpdir / "unpacked"
            dest.mkdir()
            top = M._safe_unpack(tarball, dest)
            suite = M._describe_suite(top, "ghcup")
            self.assertEqual(suite["runner"], "upstream-cabal-tests")
            self.assertEqual(suite["shipped_test_drivers"], ["spec"])
            bare = tmpdir / "bare"
            bare.mkdir()
            suite2 = M._describe_suite(bare, "ghcup")
            self.assertEqual(suite2["runner"], "unavailable")

    def test_agreement_key_contract(self) -> None:
        self.assertEqual(
            M._agreement_key("pandoc", {"render_sha256": "ab" * 32}),
            "ab" * 32)
        self.assertEqual(M._agreement_key("pandoc", {}), "")
        key = M._agreement_key("ghcup", {"version": "ghcup 0.1"})
        self.assertRegex(key, r"^[0-9a-f]{64}$")

    def test_linux9_alias_normalizes(self) -> None:
        self.assertEqual(M._normalize_host("linux-9"), "x86_64-linux-9")
        self.assertEqual(M._normalize_host("x86_64-linux-9"),
                         "x86_64-linux-9")
        self.assertEqual(M._normalize_host("local"), "local")


if __name__ == "__main__":
    unittest.main()
