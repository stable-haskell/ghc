# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for Flagships Wave 2 (w255-13).

``scripts/run_flagship_wave2_real.py`` drives the Wave 2 slice
(``ShellCheck`` 0.11.0, ``cabal-install`` 3.17.0.1): pinned offline
tarball verification with fail-closed checksums, ``ghc --make``
from-source rebuilds when a verified sdist exists (no meta-build
system), live functional canaries against hash-verified nix-built
store binaries (a real checked-in script plus a synthetic corpus for
``shellcheck``; ``cabal --version`` plus an offline solver dry run
for ``cabal``), ``--host x86_64-linux-9`` offload via
``scripts/remote_ssh.sh``, and honest ``MISSING_OFFLINE_SOURCE`` /
``BLOCKED_*`` records where the offline store has no source.

``+`` legs verify real-source provenance (synthetic pin round-trips,
nix-base32 ground truth, store-only toolchains) and the live canaries
against the real store binaries (skipped where the store is absent).

``-`` legs verify fail-closed refusal: corrupt sources, Homebrew /
``/usr/local`` compilers (``INV-FFI-004``), missing tarball dirs and
missing pins, unsafe tar members, cross-host ``--check`` refusal, and
tampered receipts.

Regression legs pin the CLI/schema contract and the exact defects
repaired during implementation: the ShellCheck ``-f json`` top-level
array with numeric codes, the cabal dry run's mandatory pinned
``--with-compiler`` (without it the scrubbed environment fails
closed with ``Cabal-7620``), and the missing-oracle-manifest
``OSError`` that used to crash ``collect_status`` instead of
recording ``BLOCKED_COMPILER``.
"""
from __future__ import annotations

import hashlib
import io
import json
import sys
import tarfile
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_wave2_real as W

#: nix-base32 ground truth (``nix-hash --to-base16`` of ``abc``).
B32_HELLO = "1b8m03r63zqhnjf7l5wnldhh7c134ap5vpj0850ymkq1iyzicy5s"
HEX_HELLO = ("ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f200"
             "15ad")


def _synthetic_pins(extra: dict[str, str] | None = None) -> Path:
    """Write a minimal pins file; return its path (caller-owned tmp dir).

    ``extra`` maps tarball stem -> hex sha256; entries encode with the
    verified ``_nix_b32_decode`` inverse baked in via a fixed vector.
    Only ``B32_HELLO``/``HEX_HELLO`` round-trips exactly; other digests
    are stored via a precomputed nix-base32 literal supplied by callers.
    """
    tmp = Path(tempfile.mkdtemp(prefix="wave2-pins-"))
    lines = ["{ fetchurl }:", "{"]
    lines.append(
        '  "probe-0.1.tar.gz-ignored" = fetchurl { url = "https://x/y"; '
        f'sha256 = "{B32_HELLO}"; }};')
    for stem, hex_digest in (extra or {}).items():
        lines.append(
            f'  "{stem}" = fetchurl {{ url = "https://hackage.haskell.org/x"; '
            f'sha256 = "{hex_digest}"; }};')
    lines.append("}")
    pins = tmp / "pins.nix"
    pins.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return pins


def _nix_b32_encode(raw: bytes) -> str:
    """Inverse of ``W._nix_b32_decode`` (test-local fixture helper)."""
    bits = 0
    nbits = 0
    out: list[str] = []
    for byte in raw:
        bits |= byte << nbits
        nbits += 8
        while nbits >= 5:
            out.append(W._NIX_B32[bits & 31])
            bits >>= 5
            nbits -= 5
    if nbits:
        out.append(W._NIX_B32[bits & 31])
    return "".join(reversed(out))


def _make_tarball(directory: Path, stem: str,
                  files: dict[str, bytes]) -> Path:
    """Create ``<stem>.tar.gz`` with a single top dir (test fixture)."""
    top = directory / stem
    top.mkdir(parents=True, exist_ok=True)
    for name, payload in files.items():
        (top / name).write_bytes(payload)
    tb = directory / f"{stem}.tar.gz"
    with tarfile.open(tb, "w:gz") as tf:
        tf.add(top, arcname=stem)
    return tb


def _store_shellcheck() -> Path | None:
    p = W._resolve_store_bin("/nix/store/*-ShellCheck-0.11.0/bin",
                             "shellcheck")
    return p if p is not None and "0.11.0" in str(p) else None


def _store_cabal() -> Path | None:
    return W._resolve_store_bin("/nix/store/*-cabal-install-3.17.0.1/bin",
                                "cabal")


def _store_stock_ghc() -> Path | None:
    try:
        ghc, _version = W._resolve_compiler("stock", None)
    except SystemExit:
        return None
    return ghc


class TestWave2Positive(unittest.TestCase):
    def test_pins_parse_and_nix_base32_ground_truth(self) -> None:
        pins = _synthetic_pins()
        parsed = W._parse_pins(pins)
        self.assertIn("probe-0.1.tar.gz-ignored", parsed)
        self.assertEqual(parsed["probe-0.1.tar.gz-ignored"]["sha256"],
                         HEX_HELLO)
        self.assertEqual(W._nix_b32_decode(B32_HELLO).hex(), HEX_HELLO)
        with self.assertRaises(ValueError):
            W._nix_b32_decode("!!!!")

    def test_nix_b32_round_trip(self) -> None:
        for raw in (b"abc", hashlib.sha256(b"wave2").digest()):
            self.assertEqual(W._nix_b32_decode(_nix_b32_encode(raw)), raw)

    def test_compilers_resolve_to_pinned_store_paths(self) -> None:
        stock = _store_stock_ghc()
        if stock is None:
            self.skipTest("no stock ghc-9.14.1 in store")
        assert stock is not None
        self.assertTrue(str(stock).startswith("/nix/store/"))

    def test_verify_source_verified_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tb = _make_tarball(
                tmpdir, "cabal-install-3.17.0.1",
                {"cabal-install.cabal":
                 b"cabal-version: 3.0\nname: cabal-install\n"
                 b"version: 3.17.0.1\nexecutable cabal\n"
                 b"  main-is: Main.hs\n"
                 b"  default-language: Haskell2010\n"})
            digest = W._sha256_file(tb)
            pins = _synthetic_pins(
                {"cabal-install-3.17.0.1":
                 _nix_b32_encode(bytes.fromhex(digest))})
            parsed = W._parse_pins(pins)
            self.assertEqual(parsed["cabal-install-3.17.0.1"]["sha256"],
                             digest)
            record, top = W._verify_source(
                name="cabal-install",
                tarball="cabal-install-3.17.0.1.tar.gz",
                pin_stem="cabal-install-3.17.0.1",
                tarball_dir=tmpdir, pins=parsed,
                scratch=tmpdir / "scratch")
            self.assertEqual(record["status"], "VERIFIED")
            self.assertEqual(record["sha256"], digest)
            self.assertIsNotNone(top)
            assert top is not None
            self.assertEqual(top.name, "cabal-install-3.17.0.1")

    def test_verify_source_honest_missing_for_wave2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            pins = W._parse_pins(_synthetic_pins())
            record, top = W._verify_source(
                name="ShellCheck", tarball=None, pin_stem=None,
                tarball_dir=tmpdir, pins=pins,
                scratch=tmpdir / "scratch")
            self.assertEqual(record["status"], "MISSING_OFFLINE_SOURCE")
            self.assertIsNone(top)
            record, top = W._verify_source(
                name="cabal-install",
                tarball="cabal-install-3.17.0.1.tar.gz",
                pin_stem="cabal-install-3.17.0.1",
                tarball_dir=tmpdir, pins=pins,
                scratch=tmpdir / "scratch")
            self.assertEqual(record["status"], "MISSING_OFFLINE_SOURCE")
            self.assertIn("no pin", record["reason"])
            self.assertIsNone(top)

    def test_cabal_exe_info_parses_real_stanza(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            top = Path(tmp) / "cabal-install-3.17.0.1"
            top.mkdir()
            (top / "cabal-install.cabal").write_text(
                "cabal-version: 3.0\nname: cabal-install\n"
                "version: 3.17.0.1\nexecutable cabal\n"
                "  main-is: Main.hs\n"
                "  default-language: Haskell2010\n"
                "  build-depends: base\n",
                encoding="utf-8")
            cabal_file, main_is, flag = W._cabal_exe_info(top)
            self.assertEqual(cabal_file, "cabal-install.cabal")
            self.assertEqual(main_is, "Main.hs")
            self.assertEqual(flag, "-XHaskell2010")

    def test_no_meta_build_in_driver_or_commands(self) -> None:
        source = Path(W.__file__).read_text(encoding="utf-8")
        self.assertNotIn("hadrian", source.lower())

    def test_dry_run_plan_contract(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pins = _synthetic_pins()
            with mock.patch.object(W, "PINS_FILE", pins):
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = W.main(["--dry-run", "--tarball-dir", tmp,
                                 "--host", "linux-9"])
        self.assertEqual(rc, 0)
        plan = json.loads(buf.getvalue())
        self.assertEqual(plan["tool"], "run_flagship_wave2_real.py")
        self.assertEqual(plan["mode"], "dry-run")
        self.assertEqual(plan["linux_builder"], "x86_64-linux-9")
        self.assertIn("ghc --make", plan["build_system"])
        host = plan["host"]
        self.assertEqual(host["name"], "x86_64-linux-9")
        self.assertFalse(host["can_execute_here"])
        self.assertIn("scripts/remote_ssh.sh", host["remote_command"])
        self.assertIn("--host x86_64-linux-9", host["remote_command"])
        self.assertEqual(
            plan["sources"]["ShellCheck"]["status"],
            "MISSING_OFFLINE_SOURCE")
        self.assertEqual(
            plan["sources"]["cabal-install"]["status"],
            "MISSING_OFFLINE_SOURCE")


class TestWave2LiveCanary(unittest.TestCase):
    @unittest.skipUnless(_store_shellcheck() is not None,
                         "no ShellCheck 0.11.0 in store")
    def test_live_shellcheck_corpus_passes(self) -> None:
        binary = _store_shellcheck()
        assert binary is not None
        self.assertIn("0.11.0", str(binary))
        with tempfile.TemporaryDirectory() as tmp:
            functional, problems = W._check_shellcheck(
                binary, Path(tmp) / "work", ":/usr/bin:/bin")
        self.assertEqual(problems, [])
        self.assertIn("version: 0.11.0", functional["version"])
        self.assertRegex(functional["binary_sha256"], r"^[0-9a-f]{64}$")
        self.assertGreater(functional["total"], 0)
        self.assertEqual(functional["failed"], 0)
        self.assertEqual(functional["passed"], functional["total"])
        names = [c["name"] for c in functional["cases"]]
        self.assertIn(str(W.REAL_SCRIPT_CANARY), names)
        real = next(c for c in functional["cases"]
                    if c.get("real_script"))
        self.assertTrue(real["pass"])
        args_case = next(c for c in functional["cases"]
                         if c["name"] == "args.sh")
        self.assertIn("SC2086", args_case["codes"])

    @unittest.skipUnless(_store_cabal() is not None
                         and _store_stock_ghc() is not None,
                         "no cabal 3.17.0.1 or stock ghc in store")
    def test_live_cabal_canary_passes(self) -> None:
        binary = _store_cabal()
        ghc = _store_stock_ghc()
        assert binary is not None and ghc is not None
        with tempfile.TemporaryDirectory() as tmp:
            functional, problems = W._check_cabal(
                binary, ghc, Path(tmp) / "work", ":/usr/bin:/bin")
        self.assertEqual(problems, [])
        self.assertIn("cabal-install version 3.17.0.1",
                      functional["version"])
        self.assertTrue(functional["dry_run_plan_line_present"])
        self.assertIn("wave2canary",
                      functional["dry_run_stdout_tail"])
        self.assertEqual(functional["network"],
                         "never-invoked (no cabal update; --offline only)")
        dry_cmd = " ".join(functional["dry_run_record"]["command"])
        self.assertIn("--offline", dry_cmd)
        self.assertIn(f"--with-compiler={ghc}", dry_cmd)


class TestWave2FailClosedNegative(unittest.TestCase):
    def test_homebrew_and_usrlocal_refused(self) -> None:
        for bad in ("/opt/homebrew/bin/ghc", "/usr/local/bin/ghc",
                    "/usr/bin/ghc", "ghc",
                    "/opt/homebrew/bin/shellcheck",
                    "/usr/local/bin/cabal"):
            with self.subTest(path=bad):
                with self.assertRaises(SystemExit):
                    W._refuse_unless_store(bad, what="wave2 toolchain")
                with self.assertRaises(SystemExit):
                    W._resolve_compiler("stock", bad)

    def test_corrupt_tarball_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tb = _make_tarball(tmpdir, "cabal-install-3.17.0.1",
                               {"cabal-install.cabal": b"name: x\n"})
            digest = W._sha256_file(tb)
            pins = W._parse_pins(_synthetic_pins(
                {"cabal-install-3.17.0.1":
                 _nix_b32_encode(bytes.fromhex(digest))}))
            data = bytearray(tb.read_bytes())
            data[100] ^= 0xFF
            tb.write_bytes(bytes(data))
            record, top = W._verify_source(
                name="cabal-install",
                tarball="cabal-install-3.17.0.1.tar.gz",
                pin_stem="cabal-install-3.17.0.1",
                tarball_dir=tmpdir, pins=pins,
                scratch=tmpdir / "scratch")
            self.assertEqual(record["status"], "CORRUPT")
            self.assertIn("digest mismatch", record["reason"])
            self.assertIsNone(top)

    def test_missing_tarball_dir_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            missing = tmpdir / "no-such-dir"
            pins = _synthetic_pins()
            with mock.patch.object(W, "PINS_FILE", pins):
                with tempfile.TemporaryDirectory() as scratch:
                    doc, problems = W.collect_status(
                        tarball_dir=missing, stock_ghc=None,
                        oracle_ghc=None, scratch=Path(scratch))
        self.assertTrue(problems)
        self.assertEqual(doc["overall"], "fail")
        self.assertTrue(any("offline tarball dir missing" in p
                            for p in problems))

    def test_missing_pins_file_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as scratch:
            doc, problems = W.collect_status(
                tarball_dir=None, stock_ghc=None, oracle_ghc=None,
                scratch=Path(scratch),
                pins_file=Path(scratch) / "no-such-pins.nix")
        self.assertEqual(doc, {})
        self.assertTrue(any("pin parse failed" in p for p in problems))

    def test_unsafe_tar_member_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            evil = tmpdir / "evil.tar.gz"
            with tarfile.open(evil, "w:gz") as tf:
                info = tarfile.TarInfo(name="../evil.hs")
                payload = b"evil"
                info.size = len(payload)
                tf.addfile(info, io.BytesIO(payload))
            dest = tmpdir / "out"
            dest.mkdir()
            with self.assertRaises(ValueError):
                W._safe_unpack(evil, dest)

    def test_cross_host_check_refused(self) -> None:
        with self.assertRaises(SystemExit):
            W._check_host_gate("x86_64-linux-9",
                               plat="darwin", mach="arm64")
        with self.assertRaises(SystemExit):
            W._check_host_gate("no-such-host")
        self.assertEqual(
            W._check_host_gate("linux-9", plat="linux",
                               mach="x86_64"), "x86_64-linux-9")

    def test_cabal_stanza_without_exe_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            top = Path(tmp) / "lib-only-1.0"
            top.mkdir()
            (top / "lib-only.cabal").write_text(
                "cabal-version: 3.0\nname: lib-only\nversion: 1.0\n"
                "library\n  exposed-modules: Foo\n",
                encoding="utf-8")
            with self.assertRaises(SystemExit):
                W._cabal_exe_info(top)


def _minimal_passing_doc(pins_file: Path) -> dict:
    """Smallest receipt that validates clean (tamper-test baseline)."""
    tools: dict[str, dict] = {}
    for name, version in (("ShellCheck", "0.11.0"),
                          ("cabal-install", "3.17.0.1")):
        functional = {
            "binary": "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"
                      f"-{name.lower()}/bin/x",
            "binary_sha256": "a" * 64,
            "version": f"{name} {version}",
            "passed": 1, "failed": 0, "total": 1,
            "cases": [{"name": "canary", "pass": True}],
        }
        variants = {
            "stock": {"status": "PREBUILT_VERIFIED",
                      "shared_binary": True, "functional_ref": True,
                      "note": "n",
                      "reason": "n/a prebuilt"},
            "stock-stable-ghc": {"status": "PREBUILT_VERIFIED",
                                 "shared_binary": True,
                                 "functional_ref": True, "note": "n",
                                 "reason": "n/a prebuilt"},
            "temurin-jar": {"status": "BLOCKED_JVM_COMPILER",
                            "reason": "no JVM-hosted compiler"},
        }
        tools[name] = {
            "name": name, "package": name, "version": version,
            "kind": "prebuilt-store-binary",
            "pin_stem": ("cabal-install-3.17.0.1"
                         if name == "cabal-install" else None),
            "tarball": ("cabal-install-3.17.0.1.tar.gz"
                        if name == "cabal-install" else None),
            "source": {"status": "MISSING_OFFLINE_SOURCE",
                       "reason": "absent offline"},
            "functional": functional,
            "variants": variants,
        }
    return {
        "schema": 1, "tool": "run_flagship_wave2_real.py",
        "tool_version": "1.0",
        "compat": W._compat_profile(),
        "host": {"name": "local", "platform": "darwin",
                 "machine": "arm64", "store_dir": "/nix/store"},
        "oracle": {"compiler": None, "version": None},
        "variants": [{"key": k} for k in W.VARIANTS],
        "pins_file": str(pins_file),
        "tarball_dir": None,
        "tools": tools,
        "overall": "pass",
        "problems": [],
    }


class TestWave2ReceiptValidationNegative(unittest.TestCase):
    def test_clean_baseline_validates(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            doc = _minimal_passing_doc(_synthetic_pins())
            self.assertEqual(W.validate_receipt(doc), [])

    def test_receipt_validation_catches_tampering(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pins = _synthetic_pins()
            doc = _minimal_passing_doc(pins)
            doctored = json.loads(json.dumps(doc))
            doctored["tools"]["ShellCheck"]["version"] = "9.9.9"
            self.assertTrue(any("version drift" in p for p in
                                W.validate_receipt(doctored)))
            doctored = json.loads(json.dumps(doc))
            doctored["tools"]["ShellCheck"]["variants"]["stock"] = {
                "status": "PROBED", "reason": "x"}
            problems = W.validate_receipt(doctored)
            self.assertTrue(any("bad status" in p for p in problems))
            doctored = json.loads(json.dumps(doc))
            doctored["tools"]["cabal-install"]["variants"]["stock"][
                "compiler"] = {"path": "/opt/homebrew/bin/ghc",
                               "version": "x"}
            problems = W.validate_receipt(doctored)
            self.assertTrue(any("INV-FFI-004" in p for p in problems))
            doctored = json.loads(json.dumps(doc))
            doctored["tools"]["ShellCheck"]["functional"]["passed"] = 9
            problems = W.validate_receipt(doctored)
            self.assertTrue(any("inconsistent functional counts" in p
                                for p in problems))
            doctored = json.loads(json.dumps(doc))
            doctored["tools"]["ShellCheck"]["functional"]["cases"][0][
                "pass"] = False
            problems = W.validate_receipt(doctored)
            self.assertTrue(any("canary case failed" in p for p in
                                problems))

    def test_receipt_pin_reverification_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            tb = _make_tarball(tmpdir, "cabal-install-3.17.0.1",
                               {"cabal-install.cabal": b"name: x\n"})
            digest = W._sha256_file(tb)
            pins = _synthetic_pins(
                {"cabal-install-3.17.0.1":
                 _nix_b32_encode(bytes.fromhex(digest))})
            doc = _minimal_passing_doc(pins)
            doc["tools"]["cabal-install"]["kind"] = "real-upstream-build"
            doc["tools"]["cabal-install"]["source"] = {
                "status": "VERIFIED", "sha256": digest}
            self.assertEqual(W.validate_receipt(doc), [])
            doctored = json.loads(json.dumps(doc))
            doctored["tools"]["cabal-install"]["source"]["sha256"] = (
                "0" * 64)
            problems = W.validate_receipt(doctored)
            self.assertTrue(any("mismatch with pin" in p for p in
                                problems))


class TestWave2HarnessDefectRegression(unittest.TestCase):
    def test_shellcheck_list_shape_with_int_codes(self) -> None:
        # Regression guard: a harvester that assumed a
        # ``{"comments": [...]}`` object would fail every corpus case;
        # pinned 0.11.0 emits a top-level array with numeric codes.
        self.assertEqual(
            W._parse_shellcheck_codes(
                '[{"code": 2086}, {"code": "SC2006"}, {"code": 1073}]'),
            frozenset({"SC2086", "SC2006", "SC1073"}))
        self.assertEqual(W._parse_shellcheck_codes("[]"), frozenset())

    def test_shellcheck_malformed_shapes_refused(self) -> None:
        for bad in ('{"comments": []}',
                    '[{"noco": 1}]',
                    '[{"code": null}]',
                    '"just-a-string"',
                    ""):
            with self.subTest(payload=bad[:20]):
                with self.assertRaises(ValueError):
                    W._parse_shellcheck_codes(bad)

    def test_cabal_dry_run_always_names_store_compiler(self) -> None:
        # Regression guard (w255-13): without ``--with-compiler`` the
        # scrubbed store-first PATH leaves cabal with no ``ghc`` and
        # the canary fails closed with ``Cabal-7620`` (observed live).
        # The driver must always pass the pinned store compiler.
        seen: list[list[str]] = []

        def _fake_run_child(argv: list[str], **kwargs) -> dict:
            seen.append([str(a) for a in argv])
            if argv[:2] == ["CABAL", "--version"]:
                return {"command": argv, "exit_code": 0,
                        "stdout": "cabal-install version 3.17.0.1\n",
                        "stderr": "", "wall_seconds": 0.0,
                        "timed_out": False}
            return {"command": argv, "exit_code": 0,
                    "stdout": "In order, the following would be built:\n"
                              " - wave2canary\n",
                    "stderr": "", "wall_seconds": 0.0,
                    "timed_out": False}

        ghc = Path("/nix/store/ffff-ghc-9.14.1/bin/ghc")
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(W, "_run_child",
                                   side_effect=_fake_run_child):
                with mock.patch.object(W, "_system_libs",
                                       return_value=([], "x")):
                    with mock.patch.object(W, "_store_hash",
                                           return_value="y"):
                        with mock.patch.object(
                                W, "_sha256_file",
                                return_value="b" * 64):
                            _functional, problems = W._check_cabal(
                                Path("CABAL"), ghc, Path(tmp), "/x")
        self.assertEqual(problems, [])
        dry_argv = [a for a in seen if "build" in a]
        self.assertEqual(len(dry_argv), 1)
        self.assertIn("--offline", dry_argv[0])
        self.assertIn(f"--with-compiler={ghc}", dry_argv[0])
        self.assertTrue(str(ghc).startswith("/nix/store/"))

    @unittest.skipUnless(_store_cabal() is not None
                         and _store_stock_ghc() is not None,
                         "no cabal 3.17.0.1 or stock ghc in store")
    def test_missing_oracle_manifest_records_blocked(self) -> None:
        # Regression guard (w255-13): with no oracle manifest (sparse
        # checkouts) ``collect_status`` must record
        # ``BLOCKED_COMPILER`` for ``stock-stable-ghc``, never raise.
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            pins = _synthetic_pins()
            with mock.patch.object(W, "PINS_FILE", pins):
                with mock.patch.object(
                        W, "ORACLE_MANIFEST",
                        tmpdir / "no-such-manifest.json"):
                    with tempfile.TemporaryDirectory() as scratch:
                        doc, problems = W.collect_status(
                            tarball_dir=tmpdir, stock_ghc=None,
                            oracle_ghc=None,
                            scratch=Path(scratch))
        self.assertTrue(any("stock-stable-ghc" in p for p in problems))
        # The shared prebuilt binary still verifies (Wave 1 honors the
        # same split); only the compiler record itself is blocked.
        self.assertEqual(doc["tools"]["cabal-install"]["variants"]
                         ["stock-stable-ghc"]["status"],
                         "PREBUILT_VERIFIED")

    def test_tool_identity_and_variant_keys_pinned(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pins = _synthetic_pins()
            doc = _minimal_passing_doc(pins)
            self.assertEqual(doc["tool"], "run_flagship_wave2_real.py")
            self.assertEqual(doc["tool_version"], "1.0")
            self.assertEqual(doc["schema"], 1)
            self.assertEqual([v["key"] for v in doc["variants"]],
                             ["stock", "stock-stable-ghc", "temurin-jar"])
            self.assertEqual(doc["tools"]["ShellCheck"]["version"],
                             "0.11.0")
            self.assertEqual(doc["tools"]["cabal-install"]["version"],
                             "3.17.0.1")


class TestWave2CliContractRegression(unittest.TestCase):
    def test_no_check_returns_usage_error(self) -> None:
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = W.main([])
        self.assertEqual(rc, 2)

    def test_check_and_dry_run_exclusive(self) -> None:
        buf = io.StringIO()
        with redirect_stderr(buf):
            rc = W.main(["--check", "--dry-run"])
        self.assertEqual(rc, 2)

    def test_unknown_flag_returns_usage_error(self) -> None:
        buf = io.StringIO()
        with redirect_stderr(buf):
            with self.assertRaises(SystemExit) as ctx:
                W.main(["--bogus-flag"])
        self.assertEqual(ctx.exception.code, 2)

    def test_unknown_host_returns_usage_error(self) -> None:
        buf = io.StringIO()
        with redirect_stderr(buf):
            rc = W.main(["--dry-run", "--host", "no-such-host"])
        self.assertEqual(rc, 2)


if __name__ == "__main__":
    unittest.main()
