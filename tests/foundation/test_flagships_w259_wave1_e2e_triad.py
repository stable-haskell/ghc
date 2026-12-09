# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for Wave 1 e2e CLI probes (w259-11).

``scripts/run_flagship_tools_real.py --wave1-e2e`` runs each ``BUILT``
Wave 1 tool binary against a real input (``alex``: ``tests/*.x`` from
the upstream sdist generating ``.hs``; ``happy``: ``tests/*.y``
generating ``.hs``; ``hscolour``: ``.hs`` rendering ``.html``) and
records the exact SHA-256 of the input file, the generated output,
and the captured stdout (``wave1_e2e`` per variant, ingested into
``flagship-apps-status.json``). ``--linux9`` targets
``x86_64-linux-9``, ``--ghc`` + ``--target-variant`` pins one native
compiler, and ``--remote-workdir`` stages the Linux-9 leg (default
``/build/jvm-ghc-flagships``; the remote leg never runs ``muse``).

Hermetic by design: every leg runs without a Nix store, without the
offline tarball dir, and without spawning compilers, ``nix``,
``remote_ssh``, or dashboard renders (child runs are stubbed). Legs
that need ``JAVA_HOME``/``javac``-gated toolchains declare the gate
explicitly and skip instead of nesting ``nix develop``.

``+`` legs verify real generation with exact provenance, e2e-aware
ingest, Linux-9 dispatch shape, and the ``--ghc``/``--target-variant``
selection. ``-`` legs verify fail-closed refusal: tool failures,
mock/echo/placeholder outputs, non-store or ambiguous ``--ghc``,
JVM-only ``--ghc``, malformed e2e probes, and any remote ``muse``
invocation. Regression legs pin the e2e record schema, legacy
(no-e2e) receipt compatibility, the CLI round-trip, and the
no-nested-nix contract.
"""
from __future__ import annotations

import hashlib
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

#: Fixed 64-hex fixture digests (shape-valid stand-ins for real
#: SHA-256 values; the triad pins provenance *logic*, not live pins).
SHA_A = "a" * 64
SHA_B = "b" * 64
SHA_C = "c" * 64
SHA_D = "d" * 64


def _live_toolchain_allowed() -> bool:
    """Gate for any leg that would need a live JVM/Nix toolchain.

    ``JAVA_HOME`` / ``shutil.which("javac")`` is consulted BEFORE any
    ``nix develop`` could run; inside an active Nix shell
    (``IN_NIX_SHELL``) live entry is refused outright so evaluations
    never nest. Every leg in this file is hermetic (children stubbed),
    so this gate only guards hypothetical live legs — and the module
    never invokes ``nix develop`` at all (see the scan test).
    """
    if os.environ.get("IN_NIX_SHELL"):
        return False
    return (shutil.which("javac") is not None
            or bool(os.environ.get("JAVA_HOME")))


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _make_fake_run(output_text: str, *, exit_code: int = 0,
                   timed_out: bool = False,
                   write_output: bool = True):
    """Stub ``_run_child``: writes ``output_text`` to the ``-o`` target."""
    def fake_run(argv: list[str], **kwargs: object) -> dict:
        args = [str(a) for a in argv]
        if "-o" in args and write_output:
            out = Path(args[args.index("-o") + 1])
            out.write_text(output_text, encoding="utf-8")
        elif write_output:
            # Real hscolour requires the attached ``-o<path>`` form.
            attached = [a for a in args if a.startswith("-o") and len(a) > 2]
            if attached:
                Path(attached[0][2:]).write_text(output_text,
                                                 encoding="utf-8")
        return {"command": args, "exit_code": exit_code,
                "stdout": "generated ok\n", "stderr": "",
                "wall_seconds": 0.1, "timed_out": timed_out}
    return fake_run


def _e2e_files(tmp: str, tool: str) -> tuple[Path, Path, Path]:
    """Fake tool binary + real input file + work dir for one e2e run."""
    work = Path(tmp) / f"e2e-{tool}"
    work.mkdir(parents=True, exist_ok=True)
    binary = work / tool
    binary.write_bytes(b"fake-tool-binary")
    if tool == "alex":
        _, content = M._WAVE1_E2E_FALLBACK_ALEX
    elif tool == "happy":
        _, content = M._WAVE1_E2E_FALLBACK_HAPPY
    else:
        _, content = M._WAVE1_E2E_FALLBACK_HSCOLOUR
    suffix = {"alex": ".x", "happy": ".y",
              "hscolour": ".hs"}[tool]
    input_file = work / f"Input{suffix}"
    input_file.write_bytes(content)
    return binary, input_file, work / "out"


ALEX_PRODUCT = "-- Alex lexer generated\nalexScanTokens input\n"
HAPPY_PRODUCT = "-- Happy parser generated\nhappyParse tokens\n"
HSCOLOUR_PRODUCT = ('<html><body><span class="hs-keyword">module</span> '
                    'E2ESample hello</body></html>\n')


def _clean_e2e(tool: str = "alex") -> dict:
    """Clean (exit-0, well-formed) ``wave1_e2e`` fixture record."""
    return {
        "tool": tool,
        "binary": f"/nix/store/abc-{tool}/bin/{tool}",
        "binary_sha256": SHA_A,
        "input_file": "Tiny.x",
        "input_origin": "sdist-tests",
        "input_sha256": SHA_B,
        "input_bytes": 42,
        "command": [f"/nix/store/abc-{tool}/bin/{tool}",
                    "Tiny.x", "-o", "E2E_Tiny.hs"],
        "exit_code": 0,
        "timed_out": False,
        "wall_seconds": 0.2,
        "output_file": "E2E_Tiny.hs",
        "output_sha256": SHA_C,
        "output_bytes": 512,
        "stdout_sha256": SHA_D,
        "stdout_bytes": 13,
    }


def _built_alex_rec() -> dict:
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


def _receipt(tools: dict, host: str = "x86_64-linux-9") -> dict:
    return {
        "schema": M.SCHEMA,
        "tool": M.TOOL,
        "tool_version": M.TOOL_VERSION,
        "overall": "pass",
        "host": {"name": host, "platform": "linux",
                 "machine": "x86_64", "store_dir": "/nix/store"},
        "tools": tools,
    }


class E2EBase(unittest.TestCase):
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


class TestWave1E2EPositive(E2EBase):
    def test_alex_e2e_generates_hs_with_provenance(self) -> None:
        binary, input_file, work = _e2e_files(self.tmp.name, "alex")
        with mock.patch.object(M, "_run_child",
                               side_effect=_make_fake_run(ALEX_PRODUCT)):
            record, problems = M._run_wave1_e2e(
                tool="alex", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertEqual(problems, [])
        self.assertIsNotNone(record)
        assert record is not None
        self.assertEqual(record["input_sha256"],
                         _sha(input_file.read_bytes()))
        self.assertEqual(record["output_sha256"], _sha(
            ALEX_PRODUCT.encode("utf-8")))
        self.assertEqual(record["stdout_sha256"], _sha(b"generated ok\n"))
        self.assertEqual(record["exit_code"], 0)
        self.assertFalse(record["timed_out"])
        self.assertGreater(record["output_bytes"], 0)
        self.assertNotEqual(record["output_sha256"],
                            record["input_sha256"])
        self.assertIn("-o", record["command"])

    def test_happy_e2e_generates_hs_with_provenance(self) -> None:
        binary, input_file, work = _e2e_files(self.tmp.name, "happy")
        with mock.patch.object(M, "_run_child",
                               side_effect=_make_fake_run(HAPPY_PRODUCT)):
            record, problems = M._run_wave1_e2e(
                tool="happy", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertEqual(problems, [])
        self.assertIsNotNone(record)
        assert record is not None
        self.assertEqual(record["input_sha256"],
                         _sha(input_file.read_bytes()))
        self.assertEqual(record["output_sha256"], _sha(
            HAPPY_PRODUCT.encode("utf-8")))
        self.assertTrue(record["output_file"].endswith(".hs"))

    def test_hscolour_e2e_renders_html_with_provenance(self) -> None:
        binary, input_file, work = _e2e_files(self.tmp.name, "hscolour")
        with mock.patch.object(
                M, "_run_child",
                side_effect=_make_fake_run(HSCOLOUR_PRODUCT)):
            record, problems = M._run_wave1_e2e(
                tool="hscolour", binary=binary, input_file=input_file,
                origin="embedded-fallback", work=work, path="")
        self.assertEqual(problems, [])
        self.assertIsNotNone(record)
        assert record is not None
        self.assertTrue(record["output_file"].endswith(".html"))
        self.assertEqual(record["output_sha256"], _sha(
            HSCOLOUR_PRODUCT.encode("utf-8")))
        self.assertEqual(record["input_origin"], "embedded-fallback")

    def test_e2e_input_resolution_prefers_sdist_grammars(self) -> None:
        src = Path(self.tmp.name) / "src"
        (src / "tests").mkdir(parents=True)
        (src / "tests" / "zebra.x").write_text("x", encoding="utf-8")
        (src / "tests" / "apple.x").write_text("x", encoding="utf-8")
        (src / "Main.hs").write_text("module Main where\n",
                                     encoding="utf-8")
        self.assertEqual(M._wave1_e2e_input_name("alex", src), "apple.x")
        # Happy refusal grammars are never selected as e2e inputs.
        (src / "tests" / "error001.y").write_text("bogus",
                                                  encoding="utf-8")
        (src / "tests" / "AttrGrammar001.y").write_text("grammar",
                                                        encoding="utf-8")
        self.assertEqual(M._wave1_e2e_input_name("happy", src),
                         "AttrGrammar001.y")
        self.assertEqual(M._wave1_e2e_input_name("hscolour", src),
                         "Main.hs")
        empty = Path(self.tmp.name) / "empty"
        empty.mkdir()
        self.assertIsNone(M._wave1_e2e_input_name("alex", empty))
        path, origin = M._wave1_e2e_inputs(
            "alex", empty, Path(self.tmp.name) / "w")
        self.assertEqual(origin, "embedded-fallback")
        self.assertTrue(path.is_file())

    def test_ingest_candidate_carries_wave1_e2e_provenance(self) -> None:
        rec = _built_alex_rec()
        rec["wave1_e2e"] = _clean_e2e("alex")
        doc = _receipt({"alex": {
            "name": "alex", "package": "alex", "version": "3.5.4.0",
            "kind": "real-upstream-build",
            "source": {"status": "VERIFIED", "sha256": SHA_A},
            "variants": {"stock": rec}}})
        entries, problems = M.build_ingest_entries(doc)
        self.assertEqual(problems, [])
        cand = entries["alex"]["stock"]
        self.assertEqual(cand["wave1_e2e_input_sha256"], SHA_B)
        self.assertEqual(cand["wave1_e2e_output_sha256"], SHA_C)
        self.assertEqual(cand["wave1_e2e_stdout_sha256"], SHA_D)
        self.assertIn("wave1-e2e alex", cand["cli_probe"])
        self.assertEqual(cand["host"], "x86_64-linux-9")
        # A legacy record without e2e still ingests on suite evidence.
        legacy = _built_alex_rec()
        doc2 = _receipt({"alex": {
            "name": "alex", "package": "alex", "version": "3.5.4.0",
            "kind": "real-upstream-build",
            "source": {"status": "VERIFIED", "sha256": SHA_A},
            "variants": {"stock": legacy}}})
        entries2, problems2 = M.build_ingest_entries(doc2)
        self.assertEqual(problems2, [])
        self.assertNotIn("wave1_e2e_input_sha256",
                         entries2["alex"]["stock"])
        self.assertIn("upstream-suite 2/2 exit 0",
                      entries2["alex"]["stock"]["cli_probe"])

    def test_dispatch_defaults_to_flagship_workdir_and_arms_e2e(self) -> None:
        # Hermetic staging: the sparse checkout lacks nix/ pins, so
        # point the driver at a scratch pins file (children stubbed).
        pins = Path(self.tmp.name) / "hackage-tarballs.nix"
        pins.write_text("", encoding="utf-8")
        calls: list[list[str]] = []

        def fake_run(argv: list[str], **kwargs: object) -> dict:
            calls.append([str(a) for a in argv])
            if any("ls -d" in str(a) for a in argv):
                return {"command": [str(a) for a in argv], "exit_code": 0,
                        "stdout": "/nix/store/fake-python3-3.13/bin/python3\n",
                        "stderr": "", "wall_seconds": 0.1,
                        "timed_out": False}
            if "--rsync" in [str(a) for a in argv] and str(
                    argv[-1]).endswith(".json"):
                Path(str(argv[-1])).write_text(
                    json.dumps(_receipt({})), encoding="utf-8")
            return {"command": [str(a) for a in argv], "exit_code": 0,
                    "stdout": "ok", "stderr": "",
                    "wall_seconds": 0.1, "timed_out": False}

        with mock.patch.object(M, "_run_child", side_effect=fake_run), \
                mock.patch.object(M, "PINS_FILE", pins):
            record = M.dispatch_linux9(variant="wave1", wave1_e2e=True)
        self.assertEqual(record["problems"], [])
        self.assertEqual(record["stage_dir"], M.WAVE1_REMOTE_WORKDIR)
        self.assertEqual(record["stage_dir"], "/build/jvm-ghc-flagships")
        for staged in record["staged"]:
            self.assertTrue(staged.startswith("/build/jvm-ghc-flagships"))
        remote = record["remote_command"]
        self.assertIn("x86_64-linux-9", " ".join(remote))
        self.assertIn("--host", remote)
        self.assertIn("--wave1-e2e", remote)
        self.assertIn("wave1", remote)
        self.assertIn(record["remote_python"], remote)
        self.assertFalse(record["remote_runs_muse"])
        self.assertFalse(any("muse" in c for c in remote))
        self.assertFalse(any("nix develop" in c for c in remote))
        self.assertIsNotNone(record["fetched_receipt"])

    def test_target_variant_and_ghc_selection(self) -> None:
        self.assertEqual(
            M._parse_variant_selection(["wave1"]), M.WAVE1_VARIANTS)
        self.assertEqual(
            M._parse_variant_selection(
                ["stock", "ghc-ng-ncg", "temurin-jar"]),
            ("stock", "ghc-ng-ncg", "temurin-jar"))
        # --variant and --target-variant form a union.
        self.assertEqual(
            M._parse_variant_selection(["stock"] + ["temurin-jar"]),
            ("stock", "temurin-jar"))
        overrides = M._apply_ghc_override(
            ("stock",), "/nix/store/x-ghc-9.14.1/bin/ghc")
        self.assertEqual(
            overrides, {"stock": "/nix/store/x-ghc-9.14.1/bin/ghc"})

    def test_dry_run_plan_records_wave1_e2e(self) -> None:
        def fake_run(argv: list[str], **kwargs: object) -> dict:
            return {"command": [str(a) for a in argv], "exit_code": 0,
                    "stdout": "The Glorious Glasgow Haskell Compilation "
                              "System, version 9.14.1",
                    "stderr": "", "wall_seconds": 0.1,
                    "timed_out": False}

        with mock.patch.object(M, "_parse_pins", return_value={}), \
                mock.patch.object(M, "_run_child", side_effect=fake_run), \
                mock.patch.object(M, "_resolve_compiler",
                                   side_effect=SystemExit("no store")), \
                mock.patch.object(M, "_resolve_store_bin",
                                   return_value=None):
            plan, _problems = M.dry_run_status(
                tarball_dir=None, stock_ghc=None, oracle_ghc=None,
                host="local", selected=("stock",), wave1_e2e=True)
        self.assertTrue(plan["wave1_e2e"])
        self.assertEqual(plan["wave1_tools"], list(M.WAVE1_TOOLS))
        self.assertIn("e2e_inputs", plan)
        self.assertTrue(plan["host"]["can_execute_here"])


class TestWave1E2ENegative(E2EBase):
    def test_e2e_tool_failure_fails_closed(self) -> None:
        binary, input_file, work = _e2e_files(self.tmp.name, "alex")
        failing = _make_fake_run(ALEX_PRODUCT, exit_code=1)
        with mock.patch.object(M, "_run_child", side_effect=failing):
            record, problems = M._run_wave1_e2e(
                tool="alex", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertIsNone(record)
        self.assertNotEqual(problems, [])
        missing = _make_fake_run(ALEX_PRODUCT, write_output=False)
        with mock.patch.object(M, "_run_child", side_effect=missing):
            record, problems = M._run_wave1_e2e(
                tool="alex", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertIsNone(record)
        self.assertNotEqual(problems, [])
        empty = _make_fake_run("")
        with mock.patch.object(M, "_run_child", side_effect=empty):
            record, problems = M._run_wave1_e2e(
                tool="alex", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertIsNone(record)
        self.assertNotEqual(problems, [])
        timeout = _make_fake_run(ALEX_PRODUCT, timed_out=True)
        with mock.patch.object(M, "_run_child", side_effect=timeout):
            record, problems = M._run_wave1_e2e(
                tool="alex", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertIsNone(record)
        self.assertNotEqual(problems, [])

    def test_e2e_mock_echo_placeholder_outputs_refused(self) -> None:
        binary, input_file, work = _e2e_files(self.tmp.name, "alex")
        # A no-op mock that echoes the input back is refused.
        echo = _make_fake_run(input_file.read_text(encoding="utf-8"))
        with mock.patch.object(M, "_run_child", side_effect=echo):
            record, problems = M._run_wave1_e2e(
                tool="alex", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertIsNone(record)
        self.assertTrue(any("echo" in p for p in problems))
        # Placeholder text in the product is refused (INV-TEST-004/005).
        placeholder = _make_fake_run(
            "alex mock placeholder output\n")
        with mock.patch.object(M, "_run_child", side_effect=placeholder):
            record, problems = M._run_wave1_e2e(
                tool="alex", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertIsNone(record)
        self.assertTrue(any("placeholder" in p for p in problems))
        # Output without generated-lexer content is refused.
        wrong = _make_fake_run("fn main() {}\n")
        with mock.patch.object(M, "_run_child", side_effect=wrong):
            record, problems = M._run_wave1_e2e(
                tool="alex", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertIsNone(record)
        self.assertTrue(any("lexer" in p for p in problems))

    def test_non_store_or_ambiguous_ghc_refused(self) -> None:
        with self.assertRaises(SystemExit):
            M._apply_ghc_override(("stock",), "/opt/homebrew/bin/ghc")
        with self.assertRaises(SystemExit):
            M._resolve_compiler("stock", "/usr/local/bin/ghc")
        # Ambiguous: --ghc with two native variants is refused.
        with self.assertRaises(SystemExit):
            M._apply_ghc_override(
                ("stock", "ghc-ng-ncg"),
                "/nix/store/x-ghc-9.14.1/bin/ghc")
        # JVM-only: --ghc cannot target temurin-jar (stays blocked).
        with self.assertRaises(SystemExit):
            M._apply_ghc_override(
                ("temurin-jar",), "/nix/store/x-ghc-9.14.1/bin/ghc")

    def test_ingest_refuses_malformed_wave1_e2e(self) -> None:
        rec = _built_alex_rec()
        rec["wave1_e2e"] = dict(_clean_e2e("alex"), output_sha256="zz")
        doc = _receipt({"alex": {
            "name": "alex", "package": "alex", "version": "3.5.4.0",
            "kind": "real-upstream-build",
            "source": {"status": "VERIFIED", "sha256": SHA_A},
            "variants": {"stock": rec}}})
        entries, problems = M.build_ingest_entries(doc)
        self.assertEqual(entries, {})
        self.assertNotEqual(problems, [])
        rec2 = _built_alex_rec()
        rec2["wave1_e2e"] = "tampered"
        doc2 = _receipt({"alex": {
            "name": "alex", "package": "alex", "version": "3.5.4.0",
            "kind": "real-upstream-build",
            "source": {"status": "VERIFIED", "sha256": SHA_A},
            "variants": {"stock": rec2}}})
        entries2, problems2 = M.build_ingest_entries(doc2)
        self.assertEqual(entries2, {})
        self.assertNotEqual(problems2, [])
        # Refusal writes nothing into the live status document.
        status_path = Path(self.tmp.name) / "status.json"
        status_path.write_text(json.dumps({
            "apps": [], "probes": [], "full_builds": {}}),
            encoding="utf-8")
        self.assertNotEqual(
            M.merge_tools_receipt_into_status(doc, status_path), [])
        merged = json.loads(status_path.read_text(encoding="utf-8"))
        self.assertEqual(merged["full_builds"], {})

    def test_remote_leg_with_muse_in_path_refused(self) -> None:
        pins = Path(self.tmp.name) / "hackage-tarballs.nix"
        pins.write_text("", encoding="utf-8")

        def fake_run(argv: list[str], **kwargs: object) -> dict:
            if any("ls -d" in str(a) for a in argv):
                return {"command": [str(a) for a in argv], "exit_code": 0,
                        "stdout": "/nix/store/fake-python3-3.13/bin/python3\n",
                        "stderr": "", "wall_seconds": 0.1,
                        "timed_out": False}
            return {"command": [str(a) for a in argv], "exit_code": 0,
                    "stdout": "ok", "stderr": "",
                    "wall_seconds": 0.1, "timed_out": False}

        with mock.patch.object(M, "_run_child", side_effect=fake_run), \
                mock.patch.object(M, "PINS_FILE", pins):
            record = M.dispatch_linux9(
                variant="wave1", stage_dir="/tmp/muse-evil")
        self.assertTrue(record["remote_runs_muse"])
        self.assertIsNone(record["fetched_receipt"])
        self.assertNotEqual(record["problems"], [])


class TestStoreCcPositive(E2EBase):
    def test_store_cc_prefers_wrapper_and_leads_child_path(self) -> None:
        seen: list[tuple[str, str]] = []

        def fake_resolve(pattern: str, exe: str) -> object:
            seen.append((pattern, exe))
            if "gcc-wrapper" in pattern and exe == "cc":
                return Path("/nix/store/w-gcc-wrapper/bin/cc")
            return None

        with mock.patch.object(M, "_resolve_store_bin",
                               side_effect=fake_resolve):
            cc = M._resolve_store_cc()
        self.assertEqual(cc, Path("/nix/store/w-gcc-wrapper/bin/cc"))
        self.assertEqual(seen[0],
                         ("/nix/store/*-gcc-wrapper-*/bin", "cc"))
        path = M._tool_path({"cc": cc, "make": None, "diff": None,
                             "sed": None, "coreutils": None})
        first = path.split(":")[0]
        self.assertEqual(first, "/nix/store/w-gcc-wrapper/bin")
        self.assertEqual(M._missing_helpers(
            {"cc": cc, "make": Path("/x")}), [])


class TestStoreCcNegative(E2EBase):
    def test_missing_cc_fails_closed_with_named_problem(self) -> None:
        problems = M._missing_helpers(
            {"cc": None, "make": Path("/nix/store/m/bin/make")})
        self.assertEqual(len(problems), 1)
        self.assertIn("cc", problems[0])
        self.assertIn("helper tool missing", problems[0])
        with mock.patch.object(M, "_resolve_store_bin",
                               return_value=None):
            self.assertIsNone(M._resolve_store_cc())


class TestStoreCcRegression(E2EBase):
    def test_child_path_guarantees_store_cc_when_run_proceeds(self) -> None:
        """Repaired gap (Linux-9 live run): without a store ``cc`` dir
        on the child ``PATH``, GHC aborts with ``could not execute:
        `gcc'`` on hosts whose ambient ``PATH`` has no C compiler. A
        run proceeds only when ``cc`` resolved (no missing-helper
        problem) and that dir leads the child ``PATH``."""
        cc = Path("/nix/store/w-gcc-wrapper/bin/cc")
        self.assertEqual(
            M._missing_helpers({"cc": cc, "make": Path("/x")}), [])
        path = M._tool_path({"cc": cc, "make": Path("/x/make"),
                             "diff": None, "sed": None,
                             "coreutils": None})
        self.assertTrue(path.split(":")[0].endswith("/bin"))
        self.assertIn(str(cc.parent), path.split(":"))
        # And the refusal leg: nothing resolved means nothing proceeds.
        self.assertNotEqual(
            M._missing_helpers({"cc": None, "make": None}), [])


CC_PATH = "/nix/store/w-gcc-wrapper/bin:/usr/bin:/bin"


def _recipe_srcs(tmp: str) -> dict[str, Path]:
    """Minimal fake sdist layout the build recipes accept (children stubbed)."""
    work = Path(tmp) / "recipes"
    work.mkdir(parents=True)
    ghc = work / "ghc"
    ghc.write_bytes(b"fake-ghc")
    autogen = work / "autogen"
    autogen.mkdir(parents=True)
    alex_src = work / "asrc"
    (alex_src / "src").mkdir(parents=True)
    (alex_src / "src" / "Main.hs").write_text("module Main where\n",
                                              encoding="utf-8")
    happy_src = work / "hsrc"
    (happy_src / "app").mkdir(parents=True)
    (happy_src / "app" / "Main.lhs").write_text("module Main where\n",
                                                encoding="utf-8")
    happy_lib = work / "hlib"
    (happy_lib / "data").mkdir(parents=True)
    colour_src = work / "csrc"
    colour_src.mkdir(parents=True)
    (colour_src / "hscolour.cabal").write_text(
        "cabal-version: 2.4\nname: hscolour\nversion: 1.25\n"
        "executable hscolour\n  main-is: E2E.hs\n"
        "  default-language: Haskell2010\n",
        encoding="utf-8")
    (colour_src / "E2E.hs").write_text("module Main where\n",
                                       encoding="utf-8")
    return {"work": work, "ghc": ghc, "autogen": autogen,
            "alex_src": alex_src, "happy_src": happy_src,
            "happy_lib": happy_lib, "colour_src": colour_src}


class TestBuildPathForwardingPositive(E2EBase):
    def test_build_recipes_forward_store_path_to_compiler(self) -> None:
        """Every ``ghc --make`` recipe runs the compiler child with the
        store-helper ``PATH`` (leading with the store ``cc`` dir)."""
        srcs = _recipe_srcs(self.tmp.name)
        calls: list[tuple[list[str], dict]] = []

        def fake_run(argv: list[str], **kwargs: object) -> dict:
            args = [str(a) for a in argv]
            calls.append((args, dict(kwargs)))
            if args[-1] == "--print-libdir":
                return {"command": args, "exit_code": 0,
                        "stdout": "/tmp/fakelib\n", "stderr": "",
                        "wall_seconds": 0.1, "timed_out": False}
            return {"command": args, "exit_code": 0, "stdout": "ok\n",
                    "stderr": "", "wall_seconds": 0.1, "timed_out": False}

        out_bin = srcs["work"] / "tool"
        with mock.patch.object(M, "_run_child", side_effect=fake_run), \
                mock.patch.object(M, "_resolve_unlit",
                                   return_value=([], None)):
            M._build_alex(srcs["alex_src"], srcs["ghc"], out_bin,
                          srcs["autogen"], CC_PATH)
            M._build_happy(srcs["happy_src"], srcs["happy_lib"],
                           srcs["ghc"], out_bin, srcs["autogen"], CC_PATH)
            M._build_hscolour(srcs["colour_src"], srcs["ghc"], out_bin,
                              srcs["autogen"], CC_PATH)
        make_calls = [c for c in calls if "--make" in c[0]]
        self.assertEqual(len(make_calls), 3)
        for _args, kwargs in make_calls:
            env = kwargs.get("extra_env")
            self.assertIsInstance(env, dict)
            assert isinstance(env, dict)
            self.assertEqual(env.get("PATH"), CC_PATH)
            self.assertTrue(
                env["PATH"].split(":")[0].endswith("gcc-wrapper/bin"))


class TestBuildPathForwardingNegative(E2EBase):
    def test_cpp_stage_failure_surfaced_with_stderr_tail(self) -> None:
        """The pre-fix symptom (``could not execute: `gcc'``) is never
        silent: the record keeps exit 1 and the stderr tail."""
        srcs = _recipe_srcs(self.tmp.name)

        def fake_fail(argv: list[str], **kwargs: object) -> dict:
            args = [str(a) for a in argv]
            if args[-1] == "--print-libdir":
                return {"command": args, "exit_code": 0,
                        "stdout": "/tmp/fakelib\n", "stderr": "",
                        "wall_seconds": 0.1, "timed_out": False}
            return {"command": args, "exit_code": 1, "stdout": "",
                    "stderr": "ghc: Haskell C pre-processor: "
                              "could not execute: `gcc'",
                    "wall_seconds": 0.2, "timed_out": False}

        out_bin = srcs["work"] / "tool"
        with mock.patch.object(M, "_run_child", side_effect=fake_fail), \
                mock.patch.object(M, "_resolve_unlit",
                                   return_value=([], None)):
            rec = M._build_alex(srcs["alex_src"], srcs["ghc"], out_bin,
                                srcs["autogen"], CC_PATH)
        self.assertEqual(rec["exit_code"], 1)
        self.assertIn("could not execute", rec["stderr"])


class TestBuildPathForwardingRegression(E2EBase):
    def test_no_compiler_child_runs_on_ambient_path(self) -> None:
        """Repaired gap (Linux-9 live run): the recipes used to invoke
        ``ghc --make`` with the ambient environment, so the builder's
        ``PATH``-less shell aborted on CPP modules. Every compiler
        child must now carry the store ``PATH`` explicitly."""
        srcs = _recipe_srcs(self.tmp.name)
        seen: list[dict] = []

        def fake_run(argv: list[str], **kwargs: object) -> dict:
            args = [str(a) for a in argv]
            seen.append(dict(kwargs))
            if args[-1] == "--print-libdir":
                return {"command": args, "exit_code": 0,
                        "stdout": "/tmp/fakelib\n", "stderr": "",
                        "wall_seconds": 0.1, "timed_out": False}
            return {"command": args, "exit_code": 0, "stdout": "ok\n",
                    "stderr": "", "wall_seconds": 0.1, "timed_out": False}

        out_bin = srcs["work"] / "tool"
        with mock.patch.object(M, "_run_child", side_effect=fake_run), \
                mock.patch.object(M, "_resolve_unlit",
                                   return_value=([], None)):
            M._build_alex(srcs["alex_src"], srcs["ghc"], out_bin,
                          srcs["autogen"], CC_PATH)
            M._build_happy(srcs["happy_src"], srcs["happy_lib"],
                           srcs["ghc"], out_bin, srcs["autogen"], CC_PATH)
            M._build_hscolour(srcs["colour_src"], srcs["ghc"], out_bin,
                              srcs["autogen"], CC_PATH)
        # Three ``ghc --make`` children (the libdir probe is stubbed
        # out: it needs no tools, absolute ``ghc`` path). Every compiler
        # child carries the store PATH; none runs on ambient env.
        self.assertEqual(len(seen), 3)
        for kwargs in seen:
            env = kwargs.get("extra_env")
            self.assertIsNotNone(env)
            assert env is not None
            self.assertEqual(env.get("PATH"), CC_PATH)


#: Genuine Happy 2.1.7 codegen vocabulary (observed in live generated
#: output on ``x86_64-linux-9``): the broad ingest scan tripped on
#: these, so the product scan must let every one through.
HAPPY_VOCAB = (
    "happySimulateReduce r st sts =",
    "to implement this machinery we need to simulate",
    "K_ERROR_TOKEN(i) is just some dummy that should not be accessed",
    "(Implemented in `pop_items`.)",
)


class TestProductScanPositive(E2EBase):
    def test_genuine_happy_vocab_passes_product_scan(self) -> None:
        for snippet in HAPPY_VOCAB:
            with self.subTest(snippet=snippet[:30]):
                self.assertIsNone(
                    M._WAVE1_E2E_PRODUCT_RE.search(snippet))

    def test_genuine_output_passes_end_to_end(self) -> None:
        binary, input_file, work = _e2e_files(self.tmp.name, "happy")
        product = ("-- Happy parser generated\nhappyParse toks =\n"
                   + "\n".join(HAPPY_VOCAB) + "\n")
        with mock.patch.object(M, "_run_child",
                               side_effect=_make_fake_run(product)):
            record, problems = M._run_wave1_e2e(
                tool="happy", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertEqual(problems, [])
        self.assertIsNotNone(record)


class TestProductScanNegative(E2EBase):
    def test_placeholder_markers_still_refused(self) -> None:
        for text in ("mock output\n", "placeholder text\n",
                     "MOCKED LEXER\n", "synthetic grammar\n",
                     "prebaked parser\n", "fake tokens\n",
                     "hard-coded-output\n"):
            with self.subTest(text=text.strip()):
                self.assertIsNotNone(
                    M._WAVE1_E2E_PRODUCT_RE.search(text))


HSCOLOUR_CABAL = """\
Name: hscolour
Version: 1.25
Cabal-version: >=1.10

Executable HsColour
  Build-depends: base < 10, containers
  Default-Language: Haskell98
  Main-is: HsColour.hs
  Default-Extensions: CPP
  Ghc-Options: -O2
  Other-Extensions: Arrows
  cpp-options: -DMAJOR=1 -DMINOR=25
"""


class TestStanzaFlagsPositive(E2EBase):
    def _colour_src(self) -> Path:
        src = Path(self.tmp.name) / "csrc2"
        src.mkdir(parents=True)
        (src / "hscolour.cabal").write_text(HSCOLOUR_CABAL,
                                            encoding="utf-8")
        (src / "HsColour.hs").write_text("module Main where\n",
                                         encoding="utf-8")
        return src

    def test_hscolour_stanza_flags_parsed(self) -> None:
        src = self._colour_src()
        self.assertEqual(M._cabal_exe_info(src)[1], "HsColour.hs")
        ext, cpp = M._cabal_exe_extra_flags(src)
        self.assertEqual(ext, ["-XCPP"])
        self.assertEqual(cpp, ["-DMAJOR=1", "-DMINOR=25"])

    def test_build_argv_carries_stanza_flags(self) -> None:
        src = self._colour_src()
        calls: list[list[str]] = []

        def fake_run(argv: list[str], **kwargs: object) -> dict:
            calls.append([str(a) for a in argv])
            return {"command": [str(a) for a in argv], "exit_code": 0,
                    "stdout": "ok", "stderr": "",
                    "wall_seconds": 0.1, "timed_out": False}

        with mock.patch.object(M, "_run_child", side_effect=fake_run):
            rec = M._build_hscolour(
                src, Path("/nix/store/ghc"), Path(self.tmp.name) / "o",
                Path(self.tmp.name), CC_PATH)
        self.assertEqual(rec["exit_code"], 0)
        self.assertIn("-XCPP", calls[0])
        self.assertIn("-DMAJOR=1", calls[0])
        self.assertIn("-DMINOR=25", calls[0])
        self.assertEqual(rec["stanza_cpp_flags"],
                         ["-DMAJOR=1", "-DMINOR=25"])


class TestStanzaFlagsNegative(E2EBase):
    def test_other_extensions_and_ghc_options_ignored(self) -> None:
        src = Path(self.tmp.name) / "csrc3"
        src.mkdir(parents=True)
        (src / "hscolour.cabal").write_text(HSCOLOUR_CABAL,
                                            encoding="utf-8")
        ext, _cpp = M._cabal_exe_extra_flags(src)
        self.assertNotIn("-XArrows", ext)
        self.assertNotIn("-O2", ext)

    def test_missing_cabal_or_stanza_refused(self) -> None:
        empty = Path(self.tmp.name) / "empty2"
        empty.mkdir()
        with self.assertRaises(SystemExit):
            M._cabal_exe_extra_flags(empty)
        noexe = Path(self.tmp.name) / "noexe"
        noexe.mkdir()
        (noexe / "x.cabal").write_text("Name: x\nVersion: 0\n",
                                       encoding="utf-8")
        with self.assertRaises(SystemExit):
            M._cabal_exe_extra_flags(noexe)


class TestNoteWordingRegression(E2EBase):
    def test_failure_notes_never_trip_probe_kernel_guard(self) -> None:
        """The e2e failure note once read ``CLI probe failed`` and the
        receipt validator mistook the honest note for a forbidden
        probe-kernel record. Notes say ``check`` now."""
        text = (ROOT / "scripts" /
                "run_flagship_tools_real.py").read_text(encoding="utf-8")
        self.assertNotIn("CLI probe failed", text)
        tools: dict[str, dict] = {}
        for spec in M.TOOLS:
            tools[spec["name"]] = {
                "name": spec["name"], "version": spec["version"],
                "variants": {"stock": {
                    "status": "MISSING_OFFLINE_SOURCE",
                    "reason": "no source offline"}}}
        tools["happy"]["variants"]["stock"] = {
            "status": "BUILD_FAILED",
            "note": ("Real upstream happy built from sdist with "
                     "stock-stable-ghc compiler; upstream tests/Makefile "
                     "ran end to end. Wave 1 e2e CLI check failed "
                     "(fail closed).")}
        doc = {"schema": M.SCHEMA, "tool": M.TOOL,
               "variants": [{"key": "stock", "label": "s",
                             "description": "d"}],
               "tools": tools}
        problems = M.validate_receipt(doc)
        self.assertFalse(any("probe-kernel" in p for p in problems))
        self.assertTrue(any("BUILD_FAILED" in p for p in problems))


class TestWave1E2ERegression(E2EBase):
    def test_wave1_e2e_record_schema_stable(self) -> None:
        binary, input_file, work = _e2e_files(self.tmp.name, "happy")
        with mock.patch.object(M, "_run_child",
                               side_effect=_make_fake_run(HAPPY_PRODUCT)):
            record, problems = M._run_wave1_e2e(
                tool="happy", binary=binary, input_file=input_file,
                origin="sdist-tests", work=work, path="")
        self.assertEqual(problems, [])
        assert record is not None
        self.assertEqual(
            sorted(record),
            ["binary", "binary_sha256", "command", "exit_code",
             "input_bytes", "input_file", "input_origin", "input_sha256",
             "output_bytes", "output_file", "output_sha256",
             "stdout_bytes", "stdout_sha256", "timed_out", "tool",
             "wall_seconds"])

    def test_receipt_validation_covers_e2e_probe(self) -> None:
        good = {"wave1_e2e": _clean_e2e("alex")}
        self.assertEqual(M._validate_wave1_e2e(good), [])
        # Absence keeps legacy (no-e2e) receipts valid.
        self.assertEqual(M._validate_wave1_e2e({}), [])
        bad_sha = {"wave1_e2e": dict(_clean_e2e("alex"),
                                     stdout_sha256="nope")}
        self.assertNotEqual(M._validate_wave1_e2e(bad_sha), [])
        bad_exit = {"wave1_e2e": dict(_clean_e2e("alex"), exit_code=3)}
        self.assertNotEqual(M._validate_wave1_e2e(bad_exit), [])
        bad_empty = {"wave1_e2e": dict(_clean_e2e("alex"),
                                       output_bytes=0)}
        self.assertNotEqual(M._validate_wave1_e2e(bad_empty), [])

    def test_cli_flags_round_trip(self) -> None:
        def fake_run(argv: list[str], **kwargs: object) -> dict:
            return {"command": [str(a) for a in argv], "exit_code": 0,
                    "stdout": "The Glorious Glasgow Haskell Compilation "
                              "System, version 9.14.1",
                    "stderr": "", "wall_seconds": 0.1,
                    "timed_out": False}

        out, err = io.StringIO(), io.StringIO()
        with mock.patch.object(M, "_parse_pins", return_value={}), \
                mock.patch.object(M, "_run_child", side_effect=fake_run), \
                mock.patch.object(M, "_resolve_compiler",
                                   side_effect=SystemExit("no store")), \
                mock.patch.object(M, "_resolve_tarball_dir",
                                   return_value=None), \
                mock.patch.object(M, "_resolve_store_bin",
                                   return_value=None), \
                redirect_stdout(out), redirect_stderr(err):
            code = M.main([
                "--dry-run", "--wave1-e2e", "--linux9",
                "--target-variant", "stock",
                "--remote-workdir", "/build/jvm-ghc-flagships"])
        self.assertEqual(code, 0)
        plan = json.loads(out.getvalue())
        self.assertTrue(plan["wave1_e2e"])
        self.assertEqual(plan["selected_variants"], ["stock"])
        self.assertEqual(plan["host"]["name"], "x86_64-linux-9")
        # Conflicting --host and ambiguous --ghc fail closed (exit 2).
        with redirect_stderr(io.StringIO()):
            self.assertEqual(
                M.main(["--dry-run", "--linux9", "--host",
                        "x86_64-linux-9"]), 2)
        with redirect_stderr(io.StringIO()):
            self.assertEqual(
                M.main(["--dry-run", "--ghc",
                        "/nix/store/x-ghc/bin/ghc"]), 2)

    def test_wave1_matrix_constants_unchanged(self) -> None:
        self.assertEqual(
            M.WAVE1_VARIANTS,
            ("stock", "ghc-ng-ncg", "ghc-ng-llvm", "temurin-jar"))
        self.assertEqual(M.WAVE1_TOOLS, ("alex", "happy", "hscolour"))
        self.assertEqual(M.WAVE1_REMOTE_WORKDIR,
                         "/build/jvm-ghc-flagships")
        for key in M.WAVE1_VARIANTS:
            self.assertIn(key, M.VARIANT_BY_KEY)

    def test_toolchain_gate_checked_before_nix_develop(self) -> None:
        """``JAVA_HOME`` / ``javac`` is consulted before any ``nix
        develop`` could run, and an active Nix shell refuses live entry
        so evaluations never nest."""
        with mock.patch.dict(os.environ, {"IN_NIX_SHELL": "impure"}):
            self.assertFalse(_live_toolchain_allowed())

    def test_no_nested_nix_develop_or_remote_muse_in_module(self) -> None:
        """The driver never nests ``nix develop`` (inside an active Nix
        shell that would recurse; ``nix-store -q`` probes only), and no
        remote leg invokes ``muse`` (staging is rsync + the driver via
        a discovered store ``python3``)."""
        text = (ROOT / "scripts" /
                "run_flagship_tools_real.py").read_text(encoding="utf-8")
        self.assertNotIn("nix develop", text)
        self.assertNotIn("muse exec", text)


if __name__ == "__main__":
    unittest.main()
