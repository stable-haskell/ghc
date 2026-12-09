# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for Wave 1 ingest + Linux-9 dispatch (w258-14).

``scripts/run_flagship_tools_real.py`` wires automatic
``flagship-apps-status.json`` + FLAGSHIP-DASHBOARD ingest and Linux-9
dispatch: ``--ingest-into`` merges only ``BUILT``/``PREBUILT_VERIFIED``
records that name an exact real binary SHA-256, executed CLI probe
output, and a canonical ``compiler_variants.py`` variant key, refusing
any synthetic/mock pass fail-closed; ``--render-dashboard`` re-renders
the dashboard after ingest; ``--dispatch-linux-9`` stages the drivers
onto ``x86_64-linux-9`` via ``scripts/remote_ssh.sh``, runs
``--check --host x86_64-linux-9`` there, and fetches the receipt back.

Hermetic by design: every leg runs without a Nix store, without the
offline tarball dir, and without spawning compilers, ``nix``,
``remote_ssh``, or dashboard renders (child runs are stubbed).
Legs that need ``JAVA_HOME``/``javac``-gated toolchains declare the
gate explicitly and skip instead of nesting ``nix develop``.

``+`` legs verify provenance-checked ingest (exact SHA-256, CLI probe,
canonical variant, sibling preservation) and the dispatch record
shape. ``-`` legs verify fail-closed refusal (synthetic markers,
missing probe evidence, malformed hashes, unknown variants, non-store
compilers, drifted tool/schema/host, ingest writes nothing on
refusal). Regression legs pin the repaired gap (no hand-copied pass
without probe evidence reaches ``full_builds``) and the no-nested-nix
contract.
"""
from __future__ import annotations

import io
import json
import os
import shutil
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_tools_real as M  # noqa: E402

#: Fixed 64-hex fixture digests (shape-valid stand-ins for real store
#: SHA-256 values; the triad pins provenance *logic*, not live pins).
SHA_A = "a" * 64
SHA_B = "b" * 64
SHA_C = "c" * 64


def _live_toolchain_allowed() -> bool:
    """Gate for any leg that would need a live JVM/Nix toolchain.

    ``JAVA_HOME`` / ``shutil.which("javac")`` is consulted BEFORE any
    ``nix develop`` could run; inside an active Nix shell
    (``IN_NIX_SHELL``) live entry is refused outright so evaluations
    never nest. Every leg in this file is hermetic (children stubbed),
    so this gate only guards hypothetical live legs — and the module
    never invokes ``nix develop`` at all (see the scan test below).
    """
    if os.environ.get("IN_NIX_SHELL"):
        return False
    return (shutil.which("javac") is not None
            or bool(os.environ.get("JAVA_HOME")))


def _built_alex_rec(status: str = "BUILT") -> dict:
    return {
        "status": status,
        "compiler": {
            "path": "/nix/store/abc-ghc-9.14.1/bin/ghc",
            "version": "The Glorious Glasgow Haskell Compilation System, "
                       "version 9.14.1",
            "variant": "stock",
        },
        "build": {
            "command": ["/nix/store/abc-ghc-9.14.1/bin/ghc", "--make"],
            "exit_code": 0,
            "wall_seconds": 12.5,
            "timed_out": False,
        },
        "binary": {"sha256": SHA_A, "ephemeral_scratch": True},
        "tests": {
            "suite": "upstream-cabal-tests",
            "command": ["/nix/store/m-make/bin/make", "-C", "tests"],
            "exit_code": 0,
            "passed": 2,
            "failed": 0,
            "total": 2,
            "cases": [
                {"name": "t001.bin", "exit_code": 0, "timed_out": False,
                 "stdout_sha256": SHA_B, "stdout_bytes": 10,
                 "stderr_tail": ""},
                {"name": "t002.bin", "exit_code": 0, "timed_out": False,
                 "stdout_sha256": SHA_C, "stdout_bytes": 12,
                 "stderr_tail": ""},
            ],
        },
    }


def _prebuilt_shellcheck_rec() -> dict:
    return {
        "status": "PREBUILT_VERIFIED",
        "shared_binary": True,
        "functional": {
            "binary": "/nix/store/xyz-ShellCheck-0.11.0/bin/shellcheck",
            "binary_sha256": SHA_B,
            "version": "version: 0.11.0",
            "passed": 6,
            "failed": 0,
            "total": 6,
            "cases": [{"name": "clean.sh", "pass": True}],
        },
    }


def _built_hscolour_rec() -> dict:
    return {
        "status": "BUILT",
        "compiler": {
            "path": "/nix/store/abc-ghc-9.14.1/bin/ghc",
            "version": "The Glorious Glasgow Haskell Compilation System, "
                       "version 9.14.1",
            "variant": "stock",
        },
        "build": {
            "command": ["/nix/store/abc-ghc-9.14.1/bin/ghc", "--make"],
            "exit_code": 0,
            "wall_seconds": 3.0,
            "timed_out": False,
        },
        "binary": {"sha256": SHA_C, "ephemeral_scratch": True},
        "functional": {
            "binary_sha256": SHA_C,
            "version": "HsColour 1.25",
            "render_bytes": 480,
            "render_sha256": SHA_A,
        },
    }


def _receipt(tools: dict, host: str = "local") -> dict:
    return {
        "schema": M.SCHEMA,
        "tool": M.TOOL,
        "tool_version": M.TOOL_VERSION,
        "overall": "pass",
        "host": {"name": host, "platform": "darwin",
                 "machine": "arm64", "store_dir": "/nix/store"},
        "tools": tools,
    }


def _status_doc() -> dict:
    return {
        "apps": [{"name": "alex"}],
        "probes": [],
        "full_builds": {
            "alex": {
                "stock-stable-ghc": {
                    "app": "alex",
                    "variant": "stock-stable-ghc",
                    "status": "BUILT+TESTED",
                    "output_sha256": SHA_B,
                },
            },
        },
    }


class IngestBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        patchers = [
            mock.patch.object(M, "_store_hash", return_value="unknown"),
            mock.patch.object(M.shutil, "which", return_value=None),
        ]
        for p in patchers:
            p.start()
            self.addCleanup(p.stop)


class TestIngestPositive(IngestBase):
    def test_built_alex_ingests_with_exact_provenance(self) -> None:
        doc = _receipt({"alex": {
            "name": "alex", "package": "alex", "version": "3.5.4.0",
            "kind": "real-upstream-build",
            "source": {"status": "VERIFIED", "sha256": SHA_A},
            "variants": {"stock": _built_alex_rec()}}})
        entries, problems = M.build_ingest_entries(doc)
        self.assertEqual(problems, [])
        cand = entries["alex"]["stock"]
        self.assertEqual(cand["output_sha256"], SHA_A)
        self.assertEqual(cand["variant"], "stock")
        self.assertIn("stock", M.VARIANT_BY_KEY)
        self.assertIn("upstream-suite 2/2 exit 0", cand["cli_probe"])
        self.assertEqual(cand["status"], "BUILT+TESTED")
        self.assertEqual(cand["host"], "local")

    def test_prebuilt_shellcheck_and_hscolour_ingest(self) -> None:
        # Real shared-binary shape: the live ``functional`` check lives
        # at entry level while per-variant records are shelf refs
        # (``functional_ref``), exactly as ``collect_status`` writes.
        doc = _receipt({
            "ShellCheck": {
                "name": "ShellCheck", "kind": "prebuilt-store-binary",
                "functional": _prebuilt_shellcheck_rec()["functional"],
                "variants": {"stock": {
                    "status": "PREBUILT_VERIFIED",
                    "shared_binary": True,
                    "note": "Same nix-built 0.11.0 binary.",
                    "functional_ref": True}}},
            "hscolour": {
                "name": "hscolour", "kind": "real-upstream-build",
                "source": {"status": "VERIFIED", "sha256": SHA_C},
                "variants": {"stock": _built_hscolour_rec()}}})
        entries, problems = M.build_ingest_entries(doc)
        self.assertEqual(problems, [])
        self.assertEqual(entries["ShellCheck"]["stock"]["status"],
                         "PREBUILT_VERIFIED")
        self.assertEqual(entries["ShellCheck"]["stock"]["output_sha256"],
                         SHA_B)
        self.assertIn("corpus=6",
                      entries["ShellCheck"]["stock"]["cli_probe"])
        self.assertIn("HsColour",
                      entries["hscolour"]["stock"]["cli_probe"])

    def test_merge_preserves_siblings_and_probe_content(self) -> None:
        status_path = Path(self.tmp.name) / "status.json"
        status_path.write_text(json.dumps(_status_doc()), encoding="utf-8")
        doc = _receipt({"alex": {
            "name": "alex", "package": "alex", "version": "3.5.4.0",
            "kind": "real-upstream-build",
            "source": {"status": "VERIFIED", "sha256": SHA_A},
            "variants": {"stock": _built_alex_rec()}}})
        self.assertEqual(
            M.merge_tools_receipt_into_status(doc, status_path), [])
        merged = json.loads(status_path.read_text(encoding="utf-8"))
        self.assertEqual(
            merged["full_builds"]["alex"]["stock-stable-ghc"][
                "output_sha256"], SHA_B)
        self.assertEqual(
            merged["full_builds"]["alex"]["stock"]["output_sha256"], SHA_A)
        self.assertEqual(merged["apps"], [{"name": "alex"}])
        self.assertEqual(merged["tools_real_ingest"]["tool"], M.TOOL)
        self.assertEqual(merged["tools_real_ingest"]["apps"], ["alex"])

    def test_legacy_host_absent_receipt_ingests_when_pass(self) -> None:
        """Pre-``--host`` receipts (like the committed live receipt)
        ingest when ``overall == "pass"``; entries record ``host None``
        and never invent a host label."""
        doc = _receipt({"alex": {
            "name": "alex", "package": "alex", "version": "3.5.4.0",
            "kind": "real-upstream-build",
            "source": {"status": "VERIFIED", "sha256": SHA_A},
            "variants": {"stock": _built_alex_rec()}}})
        del doc["host"]
        entries, problems = M.build_ingest_entries(doc)
        self.assertEqual(problems, [])
        self.assertIsNone(entries["alex"]["stock"]["host"])

    def test_cli_ingest_only_mode_merges_existing_receipt(self) -> None:
        receipt_path = Path(self.tmp.name) / "receipt.json"
        status_path = Path(self.tmp.name) / "status.json"
        receipt_path.write_text(json.dumps(_receipt({"alex": {
            "name": "alex", "package": "alex", "version": "3.5.4.0",
            "kind": "real-upstream-build",
            "source": {"status": "VERIFIED", "sha256": SHA_A},
            "variants": {"stock": _built_alex_rec()}}})),
            encoding="utf-8")
        status_path.write_text(json.dumps(_status_doc()), encoding="utf-8")
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            rc = M.main(["--ingest-into", str(status_path),
                         "--receipt", str(receipt_path)])
        self.assertEqual(rc, 0)
        self.assertIn("ingested:", out.getvalue())


class TestIngestNegative(IngestBase):
    def _refused(self, tools: dict, host: str = "local") -> list[str]:
        entries, problems = M.build_ingest_entries(_receipt(tools, host))
        self.assertEqual(entries, {})
        self.assertNotEqual(problems, [])
        return problems

    def test_synthetic_marker_refused(self) -> None:
        rec = _built_alex_rec()
        rec["note"] = "mock binary for speed"
        problems = self._refused({"alex": {
            "name": "alex", "variants": {"stock": rec}}})
        self.assertIn("synthetic marker", problems[0])

    def test_missing_cli_probe_evidence_refused(self) -> None:
        rec = _built_alex_rec()
        rec["tests"] = {"passed": 0, "failed": 0, "total": 0, "cases": []}
        problems = self._refused({"alex": {
            "name": "alex", "variants": {"stock": rec}}})
        self.assertIn("no executed", problems[0])

    def test_malformed_binary_sha_refused(self) -> None:
        rec = _built_alex_rec()
        rec["binary"] = {"sha256": "not-a-hash"}
        problems = self._refused({"alex": {
            "name": "alex", "variants": {"stock": rec}}})
        self.assertTrue(any("SHA-256" in p for p in problems))

    def test_unknown_variant_key_refused(self) -> None:
        rec = _built_alex_rec()
        problems = self._refused({"alex": {
            "name": "alex", "variants": {"not-a-variant": rec}}})
        self.assertIn("unknown variant key", problems[0])

    def test_non_store_compiler_refused(self) -> None:
        rec = _built_alex_rec()
        rec["compiler"] = {"path": "/opt/homebrew/bin/ghc",
                           "version": "9.14.1"}
        problems = self._refused({"alex": {
            "name": "alex", "variants": {"stock": rec}}})
        self.assertIn("non-store", problems[0])

    def test_tool_schema_host_drift_refused(self) -> None:
        good = {"alex": {"name": "alex",
                         "variants": {"stock": _built_alex_rec()}}}
        entries, problems = M.build_ingest_entries(
            _receipt(good, host="mystery-host"))
        self.assertEqual(entries, {})
        self.assertTrue(any("unknown host" in p for p in problems))
        bad_tool = dict(_receipt(good))
        bad_tool["tool"] = "other-tool"
        self.assertNotEqual(M.build_ingest_entries(bad_tool)[1], [])
        bad_schema = dict(_receipt(good))
        bad_schema["schema"] = 999
        self.assertNotEqual(M.build_ingest_entries(bad_schema)[1], [])

    def test_host_absent_without_pass_refused(self) -> None:
        doc = _receipt({"alex": {"name": "alex",
                                 "variants": {"stock": _built_alex_rec()}}},
                       host="local")
        del doc["host"]
        doc["overall"] = "fail"
        entries, problems = M.build_ingest_entries(doc)
        self.assertEqual(entries, {})
        self.assertTrue(any("without" in p and "overall pass" in p
                            for p in problems))

    def test_refusal_writes_nothing(self) -> None:
        status_path = Path(self.tmp.name) / "status.json"
        before = json.dumps(_status_doc(), indent=2, sort_keys=True) + "\n"
        status_path.write_text(before, encoding="utf-8")
        rec = _built_alex_rec()
        rec["binary"] = {"sha256": "short"}
        doc = _receipt({"alex": {"name": "alex",
                                 "variants": {"stock": rec}}})
        self.assertNotEqual(
            M.merge_tools_receipt_into_status(doc, status_path), [])
        self.assertEqual(status_path.read_text(encoding="utf-8"), before)

    def test_render_dashboard_requires_ingest_into(self) -> None:
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            rc = M.main(["--check", "--render-dashboard"])
        self.assertEqual(rc, 2)


class TestIngestRegression(IngestBase):
    def test_pass_without_probe_evidence_never_reaches_full_builds(self) -> None:
        """Repaired gap: a ``BUILT``-looking record with no executed CLI
        evidence (no suite cases, no functional check) must not be
        hand-ingested into ``full_builds``."""
        status_path = Path(self.tmp.name) / "status.json"
        status_path.write_text(json.dumps(_status_doc()), encoding="utf-8")
        rec = {"status": "BUILT",
               "compiler": {"path": "/nix/store/abc-ghc-9.14.1/bin/ghc",
                            "version": "9.14.1", "variant": "stock"},
               "build": {"command": ["ghc", "--make"], "exit_code": 0},
               "binary": {"sha256": SHA_A},
               "note": "built successfully"}
        doc = _receipt({"alex": {"name": "alex",
                                 "variants": {"stock": rec}}})
        entries, problems = M.build_ingest_entries(doc)
        self.assertEqual(entries, {})
        self.assertNotEqual(problems, [])
        self.assertNotEqual(
            M.merge_tools_receipt_into_status(doc, status_path), [])

    def test_dispatch_record_names_linux9_and_wave1(self) -> None:
        calls: list[list[str]] = []

        def fake_run(argv: list[str], **kwargs: object) -> dict:
            calls.append([str(a) for a in argv])
            if str(argv[-1]).endswith(".json") and "--rsync" in [
                    str(a) for a in argv]:
                Path(str(argv[-1])).write_text(
                    json.dumps(_receipt({})), encoding="utf-8")
            if any("ls -d" in str(a) for a in argv):
                return {"command": [str(a) for a in argv], "exit_code": 0,
                        "stdout": "/nix/store/fake-python3-3.13/bin/python3\n",
                        "stderr": "", "wall_seconds": 0.1,
                        "timed_out": False}
            return {"command": [str(a) for a in argv], "exit_code": 0,
                    "stdout": "ok", "stderr": "",
                    "wall_seconds": 0.1, "timed_out": False}

        with mock.patch.object(M, "_run_child", side_effect=fake_run):
            record = M.dispatch_linux9(variant="wave1")
        self.assertEqual(record["problems"], [])
        self.assertIsNotNone(record["fetched_receipt"])
        remote = record["remote_command"]
        self.assertIn("x86_64-linux-9", " ".join(remote))
        self.assertIn("--host", remote)
        self.assertIn("wave1", remote)
        # The store interpreter is discovered live on the builder (never
        # a hardcoded hash, never ``nix develop``); the command must use
        # exactly the discovered path.
        self.assertIn(record["remote_python"], remote)
        self.assertFalse(any("nix develop" in c for c in remote))

    def test_dispatch_remote_failure_fails_closed(self) -> None:
        def fake_fail(argv: list[str], **kwargs: object) -> dict:
            flat = [str(a) for a in argv]
            if "mkdir" in flat or any("ls -d" in a for a in flat) or (
                    "--rsync" in flat and not str(
                        argv[-1]).endswith(".json")):
                stdout = ("/nix/store/fake-python3-3.13/bin/python3\n"
                          if any("ls -d" in a for a in flat) else "")
                return {"command": [], "exit_code": 0, "stdout": stdout,
                        "stderr": "", "wall_seconds": 0.1,
                        "timed_out": False}
            return {"command": [], "exit_code": 1, "stdout": "",
                    "stderr": "boom", "wall_seconds": 0.2,
                    "timed_out": False}

        with mock.patch.object(M, "_run_child", side_effect=fake_fail):
            record = M.dispatch_linux9(variant="wave1")
        self.assertIsNone(record["fetched_receipt"])
        self.assertNotEqual(record["problems"], [])

    def test_toolchain_gate_checked_before_nix_develop(self) -> None:
        """``JAVA_HOME`` / ``javac`` is consulted before any ``nix
        develop`` could run, and an active Nix shell refuses live entry
        so evaluations never nest."""
        with mock.patch.dict(os.environ, {"IN_NIX_SHELL": "impure"}):
            self.assertFalse(_live_toolchain_allowed())

    def test_no_nested_nix_develop_in_module(self) -> None:
        """The driver and its tests never nest ``nix develop``: inside an
        active Nix shell that would recurse, so the module must not
        contain the invocation at all (``nix-store -q`` probes only)."""
        text = (ROOT / "scripts" /
                "run_flagship_tools_real.py").read_text(encoding="utf-8")
        self.assertNotIn("nix develop", text)


if __name__ == "__main__":
    unittest.main()
