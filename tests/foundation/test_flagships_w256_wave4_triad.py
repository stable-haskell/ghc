# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for Wave-4 flagship builds (``simplex-chat``, ``cardano-node``).

``scripts/run_flagship_wave4_real.py`` drives the real upstream
``simplex-chat`` (``6.2.0``) and ``cardano-node`` (``10.5.2``) tools
through the Wave-1/2/3 offline, fail-closed pipeline
(``INV-FFI-004``): hash-verified pinned sdists are built with the
pinned native compiler per variant when pins exist; otherwise a real
nix-built store binary gets live sanity checks
(``prebuilt-store-binary``); otherwise an honest
``MISSING_OFFLINE_SOURCE`` is recorded (never fabricated, never a
Haskell reimplementation). The ``cardano-node`` leg additionally
gates on the ``iohk-nix`` crypto triple (``blst``/``secp256k1``/
VRF ``libsodium`` via ``iohkNix.overlays.crypto``): stock-nixpkgs
``libsodium`` and missing pins fail closed (``BLOCKED_CRYPTO``).

``+`` legs verify real-source provenance (fixture pins + digests),
deterministic prebuilt selection (incl. mixed numeric/word version
tails), the live sanity canaries (fixture binaries), the generic
``ghc --make`` harness path with the real stock compiler, the
``iohk-nix`` provenance acceptance for a well-formed triple,
``--dry-run`` plans for all hosts, and the atomic ``--check``
receipt consistent with validation.

``-`` legs verify fail-closed refusal: corrupt/unpinned sources,
Homebrew/``/usr/local``/``/opt/local`` compilers (``INV-FFI-004``),
stock-nixpkgs ``libsodium`` backing cardano (overlay, linkage, and
pkg-config shapes), missing iohk-nix pins, missing tarball dirs,
unsafe tar members, broken canary binaries, Hadrian argv, cross-host
``--check`` mislabeling, and tampered receipts.

Regression legs pin the CLI/schema contract, forbid hardcoded
``/nix/store`` hashes and any ``nix develop``/``nix-shell``
invocation (tests running inside an active Nix shell must never
spawn nested Nix evaluations), secret-env scrubbing, child timeout
records, version tiebreaks, the ``.cabal`` parser edge cases, and
the suite descriptors.
"""
from __future__ import annotations

import inspect
import io
import json
import os
import platform
import re
import shutil
import sys
import tarfile
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_wave4_real as M  # noqa: E402

SIMPLEX_SPEC = next(s for s in M.TOOLS if s["name"] == "simplex-chat")
CARDANO_SPEC = next(s for s in M.TOOLS if s["name"] == "cardano-node")

FAKE_SIMPLEX_VERSION = "simplex-chat v6.2.0"
FAKE_CARDANO_VERSION = "cardano-node 10.5.2 - linux-x86_64 - ghc-9.6"


def _write_exe(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    path.chmod(0o755)
    return path


def _fake_simplex_chat(path: Path, version: str = FAKE_SIMPLEX_VERSION,
                       broken: str | None = None) -> Path:
    """Fixture ``simplex-chat``: offline-safe ``--version``/``--help``.

    ``broken`` names the misbehaving surface: ``"version"`` (nonzero
    exit), ``"wrong-version"`` (wrong tool/version string),
    ``"help"`` (empty ``--help`` output).
    """
    if broken == "version":
        body = ("#!/bin/sh\n"
                'if [ "$1" = "--version" ]; then\n'
                "  echo 'cannot start'; exit 1\n"
                "fi\n"
                'echo "simplex-chat usage: start|init|--help"\n'
                "exit 0\n")
    elif broken == "wrong-version":
        body = ("#!/bin/sh\n"
                'if [ "$1" = "--version" ]; then\n'
                '  echo "totally-different-tool 1.0"; exit 0\n'
                "fi\n"
                'echo "simplex-chat usage: start|init|--help"\n'
                "exit 0\n")
    elif broken == "help":
        body = ("#!/bin/sh\n"
                'if [ "$1" = "--version" ]; then\n'
                f'  echo "{FAKE_SIMPLEX_VERSION}"; exit 0\n'
                "fi\n"
                "exit 0\n")
    else:
        body = ("#!/bin/sh\n"
                'if [ "$1" = "--version" ]; then\n'
                f'  echo "{version}"; exit 0\n'
                "fi\n"
                'echo "simplex-chat usage: start|init|--help"\n'
                "exit 0\n")
    return _write_exe(path, body)


def _fake_cardano_node(path: Path, version: str = FAKE_CARDANO_VERSION,
                       broken: str | None = None) -> Path:
    """Fixture ``cardano-node``: offline-safe ``--version``/``--help``.

    ``cardano-node run`` is never modeled here (it needs a topology
    and a database); only the offline canary surface exists.
    """
    if broken == "version":
        body = ("#!/bin/sh\n"
                'if [ "$1" = "--version" ]; then\n'
                "  echo 'cannot start'; exit 1\n"
                "fi\n"
                'echo "cardano-node usage: run|version|--help"\n'
                "exit 0\n")
    elif broken == "wrong-version":
        body = ("#!/bin/sh\n"
                'if [ "$1" = "--version" ]; then\n'
                '  echo "mystery-node 0.0"; exit 0\n'
                "fi\n"
                'echo "cardano-node usage: run|version|--help"\n'
                "exit 0\n")
    elif broken == "help":
        body = ("#!/bin/sh\n"
                'if [ "$1" = "--version" ]; then\n'
                f'  echo "{FAKE_CARDANO_VERSION}"; exit 0\n'
                "fi\n"
                "exit 0\n")
    else:
        body = ("#!/bin/sh\n"
                'if [ "$1" = "--version" ]; then\n'
                f'  echo "{version}"; exit 0\n'
                "fi\n"
                'echo "cardano-node usage: run|version|--help"\n'
                "exit 0\n")
    return _write_exe(path, body)


def _make_store_dir() -> tempfile.TemporaryDirectory:
    """Fixture Nix store with two simplex-chat versions + cardano-node."""
    tmp = tempfile.TemporaryDirectory(prefix="wave4-store-")
    root = Path(tmp.name)
    _fake_simplex_chat(root / "aaaa-simplex-chat-6.1.0" / "bin" / "simplex-chat",
                       version="simplex-chat v6.1.0")
    _fake_simplex_chat(root / "bbbb-simplex-chat-6.2.0" / "bin" / "simplex-chat")
    _fake_cardano_node(root / "cccc-cardano-node-10.5.2" / "bin" / "cardano-node")
    return tmp


def _make_sdist(tmpdir: Path, stem: str, exe: str,
                with_suite: bool = False) -> Path:
    """Minimal real-looking sdist tarball (harness fixture, not upstream)."""
    top = tmpdir / stem
    top.mkdir(parents=True, exist_ok=True)
    cabal = (f"cabal-version: 2.4\nname: {exe}\nversion: 0\n"
             f"executable {exe}\n  main-is: Main.hs\n"
             f"  default-language: Haskell2010\n")
    if with_suite:
        cabal += ("test-suite spec\n  type: exitcode-stdio-1.0\n"
                  "  main-is: Spec.hs\n  default-language: Haskell2010\n")
    (top / f"{exe}.cabal").write_text(cabal, encoding="utf-8")
    (top / "Main.hs").write_text(
        "module Main where\n\nmain :: IO ()\n"
        'main = putStrLn "wave4-fixture-ok"\n',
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


def _good_crypto_report() -> dict:
    return {
        "overlay": M.CRYPTO_OVERLAY,
        "refuses_stock_nixpkgs_libsodium_for_cardano": True,
        "realized_store_paths": {
            "libsodium-vrf": ["/nix/store/x-libsodium-vrf"],
            "secp256k1": ["/nix/store/x-secp256k1"],
            "blst": ["/nix/store/x-blst"],
        },
    }


class TestWave4Positive(unittest.TestCase):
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
            src, tb = M._verify_tool_source(SIMPLEX_SPEC, Path(tmp), pins)
            self.assertEqual(src["status"], "MISSING_OFFLINE_SOURCE")
            self.assertTrue(src["reason"])
            self.assertIsNone(tb)

    def test_fixture_source_verifies_against_fixture_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tarball = _make_sdist(tmpdir, "simplex-chat-6.2.0",
                                  "simplex-chat")
            pins = _fixture_pins(tarball)
            src, tb = M._verify_tool_source(
                {"name": "simplex-chat",
                 "tarball_glob": "simplex-chat-*.tar.gz"},
                tmpdir, pins)
            self.assertEqual(src["status"], "VERIFIED")
            self.assertEqual(src["sha256"], pins["simplex-chat-6.2.0"]["sha256"])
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
                binary, cands = M._select_prebuilt(SIMPLEX_SPEC)
                self.assertIsNotNone(binary)
                assert binary is not None
                self.assertIn("6.2.0", str(binary))
                self.assertEqual(len(cands), 2)
                self.assertEqual(cands, sorted(cands))
                gbinary, gcands = M._select_prebuilt(CARDANO_SPEC)
                self.assertIsNotNone(gbinary)
                self.assertEqual(len(gcands), 1)
        finally:
            store.cleanup()

    def test_prebuilt_tiebreak_is_lexicographic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for tag in ("aaaa-simplex-chat-6.2.0", "zzzz-simplex-chat-6.2.0"):
                _fake_simplex_chat(root / tag / "bin" / "simplex-chat")
            with _StoreEnv(str(root)):
                binary, cands = M._select_prebuilt(SIMPLEX_SPEC)
                self.assertIsNotNone(binary)
                assert binary is not None
                self.assertIn("zzzz-simplex-chat-6.2.0", str(binary))
                self.assertEqual(len(cands), 2)

    def test_mixed_numeric_word_tails_sort_deterministically(self) -> None:
        # Regression: naive int/str tuple comparison raised TypeError
        # when a non-versioned store dir shared the tool glob.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _fake_simplex_chat(root / "mmmm-simplex-chat" / "bin"
                               / "simplex-chat")
            _fake_simplex_chat(root / "nnnn-simplex-chat-6.2.0" / "bin"
                               / "simplex-chat")
            with _StoreEnv(str(root)):
                binary, cands = M._select_prebuilt(SIMPLEX_SPEC)
                self.assertIsNotNone(binary)
                assert binary is not None
                self.assertIn("6.2.0", str(binary))
                self.assertEqual(len(cands), 2)

    def test_simplex_canary_passes_on_fixture_binary(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            binary = _fake_simplex_chat(tmpdir / "bin" / "simplex-chat")
            functional, problems = M._check_simplex_chat(
                binary, tmpdir / "work", os.environ.get("PATH", ""))
            self.assertEqual(problems, [])
            self.assertEqual(
                (functional["passed"], functional["failed"],
                 functional["total"]), (2, 0, 2))
            self.assertRegex(functional["binary_sha256"], r"^[0-9a-f]{64}$")
            self.assertIn("6.2.0", functional["version"])
            self.assertEqual([c["name"] for c in functional["cases"]],
                             ["--version", "--help"])

    def test_cardano_canary_passes_with_good_crypto(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            binary = _fake_cardano_node(tmpdir / "bin" / "cardano-node")
            ok, detail = M.crypto_provenance_ok(_good_crypto_report())
            self.assertTrue(ok)
            functional, problems = M._check_cardano_node(
                binary, tmpdir / "work", os.environ.get("PATH", ""),
                crypto_ok=ok, crypto_detail=detail)
            self.assertEqual(problems, [])
            self.assertEqual(
                (functional["passed"], functional["failed"],
                 functional["total"]), (3, 0, 3))
            self.assertRegex(functional["binary_sha256"], r"^[0-9a-f]{64}$")
            self.assertIn("10.5.2", functional["version"])
            self.assertTrue(functional["crypto_provenance"]["ok"])
            self.assertEqual([c["name"] for c in functional["cases"]],
                             ["--version", "--help", "crypto-provenance"])

    def test_generic_build_with_real_stock_ghc(self) -> None:
        try:
            ghc, _version = M._resolve_compiler("stock", None)
        except SystemExit as exc:
            self.skipTest(f"stock compiler unavailable: {exc}")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tarball = _make_sdist(tmpdir, "wave4fixture-0.1", "wave4fixture")
            dest = tmpdir / "unpacked"
            dest.mkdir()
            top = M._safe_unpack(tarball, dest)
            out_bin = tmpdir / "wave4fixture"
            build = M._build_exe_from_sdist(top, ghc, out_bin)
            self.assertEqual(build["exit_code"], 0)
            self.assertFalse(build["timed_out"])
            self.assertTrue(out_bin.is_file())
            rec = M._run_child([str(out_bin)], cwd=tmpdir,
                               timeout=M.SHORT_TIMEOUT)
            self.assertEqual(rec["exit_code"], 0)
            self.assertIn("wave4-fixture-ok", rec["stdout"])

    def test_dry_run_plan_schema_all_hosts(self) -> None:
        for host in ("local", "x86_64-linux-9", "linux-9"):
            with self.subTest(host=host):
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = M.main(["--dry-run", "--host", host])
                self.assertEqual(rc, 0)
                plan = json.loads(buf.getvalue())
                for key in ("tool", "mode", "compat", "host", "compilers",
                            "tool_bins", "sources", "prebuilt_binaries",
                            "crypto", "inv"):
                    with self.subTest(key=key):
                        self.assertIn(key, plan)
                self.assertEqual(plan["mode"], "dry-run")
                self.assertEqual(plan["inv"], "INV-FFI-004")
                self.assertEqual(plan["host"]["name"],
                                 M._normalize_host(host))
                self.assertEqual(plan["crypto"]["crypto_provenance"]["overlay"],
                                 M.CRYPTO_OVERLAY)
                expected = (host == "local" or
                            (sys.platform.startswith("linux")
                             and platform.machine() == "x86_64"))
                self.assertEqual(plan["host"]["can_execute_here"], expected)
                if not expected:
                    self.assertIn("remote_ssh.sh",
                                  plan["host"]["remote_command"])

    def test_full_check_writes_receipt_consistent_with_validation(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "sub" / "wave4-receipt.json"
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = M.main(["--check", "--receipt", str(receipt)])
            self.assertIn(rc, (0, 1))
            self.assertTrue(receipt.is_file())
            # Atomic write: no temp-file leftovers beside the receipt.
            leftovers = [p for p in receipt.parent.iterdir()
                         if p.name.startswith(receipt.name + ".")]
            self.assertEqual(leftovers, [])
            doc = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(doc["overall"],
                             "pass" if not doc["problems"] else "fail")
            for problem in M.validate_receipt(doc):
                self.assertIn(problem, doc["problems"])
            # Discovery outcome must match what the driver itself sees.
            simplex_binary, _ = M._select_prebuilt(SIMPLEX_SPEC)
            expected_kind = ("prebuilt-store-binary"
                             if simplex_binary is not None
                             else "missing-offline-source")
            self.assertEqual(doc["tools"]["simplex-chat"]["kind"],
                             expected_kind)
            cardano_binary, _ = M._select_prebuilt(CARDANO_SPEC)
            expected_cardano = ("prebuilt-store-binary"
                                if cardano_binary is not None
                                else "missing-offline-source")
            self.assertEqual(doc["tools"]["cardano-node"]["kind"],
                             expected_cardano)
            # cardano always carries its crypto gate report.
            self.assertIn("crypto", doc["tools"]["cardano-node"])
            self.assertIn("crypto", doc)

    def test_good_iohk_triple_provenance_accepted(self) -> None:
        ok, detail = M.crypto_provenance_ok(_good_crypto_report())
        self.assertTrue(ok)
        self.assertIn(M.CRYPTO_OVERLAY, detail)

    def test_crypto_gate_requires_flake_pin_not_just_store_paths(self) -> None:
        # Note [pin-gated crypto_ok]: a realized store triple without
        # the iohk-nix flake pin proves nothing about provenance.
        pinned = {"flake_nix_has_iohk_nix_input": True,
                  "flake_nix_has_iohk_url": True,
                  "flake_lock_has_iohk_nix_node": True,
                  "flake_lock_rev": "abc123",
                  "overlay_wired": True,
                  "pinned": True}
        unpinned = dict(pinned, pinned=False,
                        flake_lock_has_iohk_nix_node=False)
        realized = {lib: [f"/nix/store/x-{lib}"] for lib in M.CRYPTO_LIBS}
        with mock.patch.object(M, "flake_pin_report",
                               return_value=pinned), \
             mock.patch.object(M, "realized_crypto_paths",
                               return_value=realized), \
             mock.patch.object(M, "stock_nixpkgs_libsodium_paths",
                               return_value=[]), \
             mock.patch.object(M, "check_link_env_clean",
                               return_value=[]):
            report, problems = M.check_crypto_gate()
            self.assertTrue(report["crypto_ok"])
            self.assertEqual(problems, [])
        with mock.patch.object(M, "flake_pin_report",
                               return_value=unpinned), \
             mock.patch.object(M, "realized_crypto_paths",
                               return_value=realized), \
             mock.patch.object(M, "stock_nixpkgs_libsodium_paths",
                               return_value=[]), \
             mock.patch.object(M, "check_link_env_clean",
                               return_value=[]):
            report2, problems2 = M.check_crypto_gate()
            self.assertFalse(report2["crypto_ok"])
            self.assertTrue(any("flake pin missing" in p
                                for p in problems2))

    def test_describe_suite_contract(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tarball = _make_sdist(tmpdir, "simplex-chat-6.2.0",
                                  "simplex-chat", with_suite=True)
            dest = tmpdir / "unpacked"
            dest.mkdir()
            top = M._safe_unpack(tarball, dest)
            suite = M._describe_suite(top, "simplex-chat")
            self.assertEqual(suite["runner"], "upstream-cabal-tests")
            self.assertIn("spec", suite["shipped_test_drivers"])
            self.assertIn(suite["runner"], M.KNOWN_SUITE_RUNNERS)


class TestWave4FailClosedNegative(unittest.TestCase):
    def test_homebrew_and_usrlocal_compilers_refused(self) -> None:
        for bad in ("/opt/homebrew/bin/ghc", "/usr/local/bin/ghc",
                    "/opt/local/bin/ghc", "/usr/bin/ghc", "ghc"):
            with self.subTest(compiler=bad):
                with self.assertRaises(SystemExit):
                    M._refuse_unless_store(bad, what="stock compiler")
                with self.assertRaises(SystemExit):
                    M._resolve_compiler("stock", bad)

    def test_corrupt_source_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tarball = _make_sdist(tmpdir / "orig", "simplex-chat-6.2.0",
                                  "simplex-chat")
            pins = _fixture_pins(tarball)
            data = bytearray(tarball.read_bytes())
            data[100] ^= 0xFF
            dirty = tmpdir / "simplex-chat-6.2.0.tar.gz"
            dirty.write_bytes(bytes(data))
            src, tb = M._verify_tool_source(
                {"name": "simplex-chat",
                 "tarball_glob": "simplex-chat-*.tar.gz"},
                tmpdir, pins)
            self.assertEqual(src["status"], "CORRUPT")
            self.assertIsNone(tb)
            self.assertIn("mismatch", src["reason"])

    def test_unpinned_stem_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            _make_sdist(tmpdir, "cardano-node-10.5.2", "cardano-node")
            src, tb = M._verify_tool_source(
                {"name": "cardano-node",
                 "tarball_glob": "cardano-node-*.tar.gz"},
                tmpdir, {})
            # Empty pins: honestly unverifiable, never built.
            self.assertEqual(src["status"], "MISSING_OFFLINE_SOURCE")
            self.assertIsNone(tb)
            src2, _ = M._verify_tool_source(
                {"name": "cardano-node",
                 "tarball_glob": "cardano-node-*.tar.gz"},
                tmpdir, {"other-1.0": {"url": "x", "nix_sha256": "y",
                                       "sha256": "z"}})
            self.assertEqual(src2["status"], "CORRUPT")
            self.assertIn("no pin", src2["reason"])

    def test_unsafe_tar_member_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            for evil_name in ("../evil.hs", "/abs/evil.hs"):
                evil = tmpdir / "evil.tar.gz"
                if evil.exists():
                    evil.unlink()
                with tarfile.open(evil, "w:gz") as tf:
                    info = tarfile.TarInfo(name=evil_name)
                    payload = b"evil"
                    info.size = len(payload)
                    import io as _io
                    tf.addfile(info, _io.BytesIO(payload))
                dest = tmpdir / "out"
                if dest.exists():
                    shutil.rmtree(dest)
                dest.mkdir()
                with self.assertRaises(ValueError):
                    M._safe_unpack(evil, dest)

    def test_broken_simplex_canary_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            binary = _fake_simplex_chat(tmpdir / "bin" / "simplex-chat",
                                       broken="version")
            _functional, problems = M._check_simplex_chat(
                binary, tmpdir / "work", os.environ.get("PATH", ""))
            self.assertTrue(problems)
            self.assertTrue(any("--version" in p for p in problems))
            wrong = _fake_simplex_chat(tmpdir / "bin2" / "simplex-chat",
                                      broken="wrong-version")
            _functional2, problems2 = M._check_simplex_chat(
                wrong, tmpdir / "work2", os.environ.get("PATH", ""))
            self.assertTrue(any("--version" in p for p in problems2))
            nohelp = _fake_simplex_chat(tmpdir / "bin3" / "simplex-chat",
                                       broken="help")
            _functional3, problems3 = M._check_simplex_chat(
                nohelp, tmpdir / "work3", os.environ.get("PATH", ""))
            self.assertTrue(any("--help" in p for p in problems3))

    def test_broken_cardano_canary_fails_closed(self) -> None:
        ok, detail = M.crypto_provenance_ok(_good_crypto_report())
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            binary = _fake_cardano_node(tmpdir / "bin" / "cardano-node",
                                       broken="version")
            _functional, problems = M._check_cardano_node(
                binary, tmpdir / "work", os.environ.get("PATH", ""),
                crypto_ok=ok, crypto_detail=detail)
            self.assertTrue(any("--version" in p for p in problems))
            # A failed crypto gate fails the provenance case even when
            # the binary itself answers both flags.
            good = _fake_cardano_node(tmpdir / "bin2" / "cardano-node")
            _functional2, problems2 = M._check_cardano_node(
                good, tmpdir / "work2", os.environ.get("PATH", ""),
                crypto_ok=False, crypto_detail="missing iohk-nix triple")
            self.assertTrue(any("crypto provenance refused" in p
                                for p in problems2))
            cases = _functional2["cases"]
            crypto_case = next(c for c in cases
                               if c["name"] == "crypto-provenance")
            self.assertFalse(crypto_case["pass"])

    def test_stock_nixpkgs_libsodium_never_backs_cardano(self) -> None:
        # Overlay renamed to stock nixpkgs: refused even with paths present.
        bad = _good_crypto_report()
        bad["overlay"] = "nixpkgs:libsodium"
        ok, detail = M.crypto_provenance_ok(bad)
        self.assertFalse(ok)
        self.assertIn("overlay", detail)
        # Refusal flag absent: refused.
        bad2 = _good_crypto_report()
        bad2["refuses_stock_nixpkgs_libsodium_for_cardano"] = False
        ok2, detail2 = M.crypto_provenance_ok(bad2)
        self.assertFalse(ok2)
        self.assertIn("refusal", detail2)
        # Missing triple member: refused.
        bad3 = _good_crypto_report()
        bad3["realized_store_paths"] = dict(bad3["realized_store_paths"])
        bad3["realized_store_paths"]["blst"] = []
        ok3, detail3 = M.crypto_provenance_ok(bad3)
        self.assertFalse(ok3)
        self.assertIn("blst", detail3)
        # Linkage shapes: stock sodium refused, VRF fork accepted.
        self.assertTrue(M._check_no_stock_sodium(
            ["/nix/store/abc-libsodium-1.0.20/lib/libsodium.so"]))
        self.assertEqual(
            M._check_no_stock_sodium(
                ["/nix/store/abc-libsodium-vrf/lib/libsodium.so"]), [])

    def test_missing_iohk_pin_fails_closed(self) -> None:
        with mock.patch.object(
                M, "flake_pin_report",
                return_value={"flake_nix_has_iohk_nix_input": False,
                              "flake_nix_has_iohk_url": False,
                              "flake_lock_has_iohk_nix_node": False,
                              "flake_lock_rev": None,
                              "overlay_wired": False,
                              "pinned": False}), \
             mock.patch.object(M, "realized_crypto_paths",
                               return_value={lib: [] for lib in M.CRYPTO_LIBS}), \
             mock.patch.object(M, "stock_nixpkgs_libsodium_paths",
                               return_value=[]):
            report, problems = M.check_crypto_gate()
            self.assertFalse(report["crypto_ok"])
            self.assertTrue(any("iohk-nix" in p for p in problems))
            self.assertTrue(any("flake.lock" in p for p in problems))

    def test_homebrew_link_env_fails_closed(self) -> None:
        with mock.patch.dict(os.environ,
                             {"LD_LIBRARY_PATH": "/opt/homebrew/lib:/x"}):
            problems = M.check_link_env_clean()
            self.assertTrue(any("/opt/homebrew" in p for p in problems))
        with mock.patch.dict(os.environ,
                             {"C_INCLUDE_PATH": "/usr/local/include"}):
            problems = M.check_link_env_clean()
            self.assertTrue(any("/usr/local" in p for p in problems))

    def test_hadrian_invocation_refused(self) -> None:
        with self.assertRaises(ValueError):
            M.assert_hadrian_free(["hadrian", "--build"])
        with self.assertRaises(ValueError):
            M.assert_hadrian_free(["/nix/store/x/bin/hadrian"])
        with self.assertRaises(ValueError):
            M._run_child(["hadrian", "--help"], cwd=Path("/tmp"),
                         timeout=5.0)
        # Ordinary Cabal-stage argv passes the guard.
        M.assert_hadrian_free(["ghc", "--make", "-O1"])

    def test_missing_tarball_dir_recorded_not_crashing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "no-such-dir"
            with tempfile.TemporaryDirectory() as scratch:
                doc, problems = M.collect_status(
                    tarball_dir=missing, stock_ghc=None, oracle_ghc=None,
                    scratch=Path(scratch))
            self.assertTrue(problems)
            self.assertEqual(doc["overall"], "fail")
            for name in ("simplex-chat", "cardano-node"):
                for variant in ("stock", "stock-stable-ghc"):
                    self.assertIn(
                        doc["tools"][name]["variants"][variant]["status"],
                        ("MISSING_OFFLINE_SOURCE", "BLOCKED_COMPILER",
                         "BLOCKED_CRYPTO", "PREBUILT_VERIFIED",
                         "PREBUILT_FAILED"))

    def test_cross_host_check_mislabeling_refused(self) -> None:
        with self.assertRaises(SystemExit):
            M._check_host_gate("x86_64-linux-9", plat="darwin",
                               mach="arm64")
        with self.assertRaises(SystemExit):
            M._check_host_gate("mars-9")
        self.assertEqual(M._normalize_host("linux-9"), "x86_64-linux-9")
        self.assertEqual(M._normalize_host("local"), "local")

    def test_receipt_validation_catches_tampering(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "r.json"
            with redirect_stdout(io.StringIO()):
                M.main(["--check", "--receipt", str(receipt)])
            doc = json.loads(receipt.read_text(encoding="utf-8"))
        doctored = json.loads(json.dumps(doc))
        doctored["tools"]["simplex-chat"]["version"] = ""
        self.assertTrue(any("version drift" in p
                            for p in M.validate_receipt(doctored)))
        doctored2 = json.loads(json.dumps(doc))
        doctored2["tools"]["cardano-node"]["variants"]["stock"][
            "status"] = "PROBED"
        self.assertTrue(M.validate_receipt(doctored2))
        doctored3 = json.loads(json.dumps(doc))
        doctored3["tools"]["simplex-chat"]["kind"] = "kernel-probe"
        self.assertTrue(any("probe" in p
                            for p in M.validate_receipt(doctored3)))
        doctored4 = json.loads(json.dumps(doc))
        doctored4["tools"]["simplex-chat"]["variants"]["stock"].update({
            "status": "PREBUILT_VERIFIED", "shared_binary": True,
            "binary": "/opt/homebrew/bin/simplex-chat",
            "binary_sha256": "0" * 64})
        doctored4["tools"]["simplex-chat"]["functional"] = {
            "binary": "/opt/homebrew/bin/simplex-chat",
            "binary_sha256": "0" * 64,
            "passed": 2, "failed": 0, "total": 2,
            "cases": [{"name": "--version", "pass": True, "exit_code": 0},
                      {"name": "--help", "pass": True, "exit_code": 0}]}
        self.assertTrue(any("INV-FFI-004" in p
                            for p in M.validate_receipt(doctored4)))
        doctored5 = json.loads(json.dumps(doc))
        doctored5["host"] = {"name": "mars-9", "platform": "x",
                             "machine": "y", "store_dir": "/nix/store"}
        self.assertTrue(any("host" in p
                            for p in M.validate_receipt(doctored5)))
        doctored6 = json.loads(json.dumps(doc))
        doctored6["tools"]["cardano-node"]["suite"] = {
            "runner": "kernel-probe", "reason": "x"}
        self.assertTrue(M.validate_receipt(doctored6))
        doctored7 = json.loads(json.dumps(doc))
        del doctored7["tools"]["cardano-node"]["crypto"]
        self.assertTrue(any("crypto" in p
                            for p in M.validate_receipt(doctored7)))


class TestWave4Regression(unittest.TestCase):
    def test_cli_contract(self) -> None:
        with redirect_stdout(io.StringIO()):
            self.assertEqual(M.main([]), 2)
        with redirect_stderr(io.StringIO()):
            self.assertEqual(M.main(["--check", "--dry-run"]), 2)
        ap_help = self._parser_help()
        for flag in ("--dry-run", "--check", "--host", "--receipt"):
            self.assertIn(flag, ap_help)
        self.assertEqual(M.TOOL, "run_flagship_wave4_real.py")
        self.assertEqual(M.TOOL_VERSION, "1.0")
        self.assertEqual(M.SCHEMA, 1)

    def _parser_help(self) -> str:
        buf = io.StringIO()
        with redirect_stdout(buf):
            try:
                M.main(["--help"])
            except SystemExit:
                pass
        return buf.getvalue()

    def test_tool_and_crypto_pins_stable(self) -> None:
        by_name = {s["name"]: s for s in M.TOOLS}
        self.assertEqual(by_name["simplex-chat"]["version"], "6.2.0")
        self.assertEqual(by_name["cardano-node"]["version"], "10.5.2")
        self.assertEqual(by_name["simplex-chat"]["exe"], "simplex-chat")
        self.assertEqual(by_name["cardano-node"]["exe"], "cardano-node")
        self.assertEqual(M.CRYPTO_OVERLAY, "iohkNix.overlays.crypto")
        self.assertEqual(M.IOHK_NIX_SOURCE, "input-output-hk/iohk-nix")
        self.assertEqual(M.CRYPTO_LIBS,
                         ("libsodium-vrf", "secp256k1", "blst"))
        self.assertEqual(M.HOST_LINUX_9, "x86_64-linux-9")
        self.assertEqual(tuple(M.VARIANTS),
                         ("stock", "stock-stable-ghc", "temurin-jar"))
        for spec in M.TOOLS:
            self.assertIn(spec["name"], M.CHECKERS)

    def test_no_hardcoded_nix_store_hashes(self) -> None:
        text = (ROOT / "scripts"
                / "run_flagship_wave4_real.py").read_text(
                    encoding="utf-8")
        hits = re.findall(r"/nix/store/[a-z0-9]{32}-", text)
        self.assertEqual(hits, [])

    def test_no_nix_develop_or_shell_invocation(self) -> None:
        # Tests may run inside an active Nix shell: the driver must
        # never spawn a nested Nix evaluation via a Nix shell entry
        # point (direct /nix/store resolution only). The driver
        # documents this guarantee without naming the literals.
        text = (ROOT / "scripts"
                / "run_flagship_wave4_real.py").read_text(
                    encoding="utf-8")
        self.assertNotIn("nix develop", text)
        self.assertNotIn("nix-shell", text)
        self.assertIn("never spawns a Nix shell evaluation", text)

    def test_run_child_enforces_hadrian_guard(self) -> None:
        src = inspect.getsource(M._run_child)
        self.assertIn("assert_hadrian_free(argv)", src)

    def test_secret_env_scrubbing(self) -> None:
        with mock.patch.dict(os.environ,
                             {"WAVE4_TEST_TOKEN": "shh",
                              "WAVE4_TEST_SECRET": "shh",
                              "WAVE4_PLAIN": "visible"}):
            env = M._sanitized_env()
            self.assertNotIn("WAVE4_TEST_TOKEN", env)
            self.assertNotIn("WAVE4_TEST_SECRET", env)
            self.assertEqual(env.get("WAVE4_PLAIN"), "visible")
            self.assertEqual(env.get("LC_ALL"), "C")
            self.assertEqual(env.get("TZ"), "UTC")

    def test_child_timeout_record_shape(self) -> None:
        rec = M._run_child(
            [sys.executable, "-c", "import time; time.sleep(30)"],
            cwd=ROOT, timeout=0.5)
        self.assertTrue(rec["timed_out"])
        self.assertIsNone(rec["exit_code"])
        self.assertIn("wall_seconds", rec)
        self.assertEqual(rec["stderr"], "timeout-expired")

    def test_cabal_parser_edge_cases(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            top = tmpdir / "notahaskell"
            top.mkdir()
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(top)
            (top / "x.cabal").write_text("library\n  exposed-modules: X\n",
                                         encoding="utf-8")
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(top)
            (top / "x.cabal").write_text(
                "executable foo\n  default-language: Haskell2010\n",
                encoding="utf-8")
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(top)
            (top / "x.cabal").write_text(
                "executable foo\n  main-is: Main.hs\n"
                "  default-language: Brainfuck\n",
                encoding="utf-8")
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(top)


if __name__ == "__main__":
    unittest.main()
