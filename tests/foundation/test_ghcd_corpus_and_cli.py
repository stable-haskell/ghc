#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-GHCD-FUZZ-AND-UNIFIED-CLI: real-corpus GreenCst commutation fuzz plus unified ghcd CLI.

Builds ``native-hs/ghcd/`` with the pinned GHC 9.14 oracle into a temp
dir (removed afterwards) and runs the deterministic seeded corpus
commutation harness plus the single-binary ``ghcd`` entrypoint.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the harness walks ``frontend/src/`` in addition to
  ``native-hs/`` and ``benchmarks/suite/`` (the old source never
  collected ``frontend/src``), and one ``ghcd`` binary serves all three
  resident surfaces (the old tree had no unified entrypoint at all);
* positive (+): valid-corpus commutation over 50+ real modules with 0
  divergences and full 8-class coverage, deterministic reruns, and
  ``--version`` / ``--self-check`` / ``--lsp`` / ``--dap`` / ``--mcp``
  all answering end to end;
* negative (-): corrupt/truncated/out-of-range inputs fail closed with
  0 divergences, and unknown modes are refused fail-closed (nonzero
  exit, usage on stderr, no surface started).
"""

from __future__ import annotations

import glob
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
GOT_INFO = ROOT / "native-hs" / "got-info-table"
OUT = Path("/tmp/wo-lane5-ghcd")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

EDIT_CLASSES = (
    "replace",
    "delete",
    "insert",
    "single-char",
    "comment",
    "pragma",
    "unicode",
    "eof",
)

FIVE_MODES = ("--lsp", "--dap", "--mcp", "--version", "--self-check")

MCP_TOOLS = (
    "ghcd.speculate_patch",
    "ghcd.get_decl_slice",
    "ghcd.inspect_holes",
    "ghcd.fill_hole",
    "ghcd.audit_perf_facts",
    "ghcd.check_equiv",
)


def _find_ghc() -> str:
    cands = sorted(
        glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _build(ghc: str, main_src: Path, out_bin: Path, extra_inc: list[str]) -> None:
    cmd = (
        [ghc]
        + STRICT_FLAGS
        + ["--make"]
        + [f"-i{inc}" for inc in extra_inc]
        + ["-o", str(out_bin), str(main_src)]
    )
    proc = subprocess.run(
        cmd, cwd=ROOT, capture_output=True, text=True, timeout=600
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"build failed for {main_src.name}:\n{proc.stdout}\n{proc.stderr}"
        )


def _run(
    argv: list[str],
    proc_input: bytes | str | None = None,
    timeout: int = 600,
    cwd: Path | None = None,
) -> subprocess.CompletedProcess:
    if isinstance(proc_input, bytes):
        return subprocess.run(
            argv,
            input=proc_input,
            capture_output=True,
            cwd=cwd or ROOT,
            timeout=timeout,
        )
    return subprocess.run(
        argv,
        input=proc_input,
        capture_output=True,
        text=True,
        cwd=cwd or ROOT,
        timeout=timeout,
    )


def _parse_counts(stdout: str) -> dict[str, int]:
    counts: dict[str, int] = {}
    for line in stdout.splitlines():
        if line.startswith("corpus files found: "):
            counts["found"] = int(line.split(": ", 1)[1])
        elif line.startswith("files-checked: "):
            counts["checked"] = int(line.split(": ", 1)[1])
        elif line.startswith("edits-run: "):
            counts["edits"] = int(line.split(": ", 1)[1])
        elif line.startswith("corrupt-checks: "):
            counts["corrupt"] = int(line.split(": ", 1)[1])
        elif line.startswith("skips: "):
            counts["skips"] = int(line.split(": ", 1)[1])
        elif line.startswith("divergences: "):
            counts["divergences"] = int(line.split(": ", 1)[1])
        elif line.startswith("class-"):
            name, _, value = line.partition(": ")
            counts[name] = int(value)
    return counts


def _dap_frame(body: bytes) -> bytes:
    return b"Content-Length: " + str(len(body)).encode() + b"\r\n\r\n" + body


def _dap_bodies(raw: bytes) -> list[bytes]:
    bodies: list[bytes] = []
    for part in raw.split(b"Content-Length:")[1:]:
        _hdr, _, body = part.partition(b"\r\n\r\n")
        bodies.append(body)
    return bodies


class Lane5BuildMixin:
    ghc: str = ""
    corpus_bin: Path = OUT / "bin" / "GreenCstCorpusFuzzCheck"
    ghcd_bin: Path = OUT / "bin" / "ghcd"

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()  # type: ignore[attr-defined]
        shutil.rmtree(OUT, ignore_errors=True)
        BIN.mkdir(parents=True, exist_ok=True)
        _build(
            cls.ghc,  # type: ignore[arg-type]
            GHCD / "GreenCstCorpusFuzzCheck.hs",
            cls.corpus_bin,  # type: ignore[arg-type]
            [str(GHCD)],
        )
        _build(
            cls.ghc,  # type: ignore[arg-type]
            GHCD / "GhcdMain.hs",
            cls.ghcd_bin,  # type: ignore[arg-type]
            [str(GHCD), str(GOT_INFO)],
        )

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)


class CorpusPositiveTest(Lane5BuildMixin, unittest.TestCase):
    def test_harness_passes_with_zero_divergence(self) -> None:
        proc = _run([str(self.corpus_bin)], cwd=ROOT, timeout=600)
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("GreenCstCorpusFuzzCheck: PASS", proc.stdout)

    def test_corpus_covers_three_roots_with_50_plus_modules(self) -> None:
        proc = _run([str(self.corpus_bin)], cwd=ROOT, timeout=600)
        counts = _parse_counts(proc.stdout)
        for key in ("found", "checked", "edits", "corrupt", "divergences"):
            self.assertIn(key, counts, msg=f"missing {key} in:\n{proc.stdout}")
        self.assertGreaterEqual(counts["found"], 50)
        self.assertGreaterEqual(counts["checked"], 50)
        self.assertGreaterEqual(counts["edits"], 50)
        self.assertGreaterEqual(counts["corrupt"], 20)
        self.assertEqual(counts["divergences"], 0)

    def test_all_eight_edit_classes_covered(self) -> None:
        proc = _run([str(self.corpus_bin)], cwd=ROOT, timeout=600)
        counts = _parse_counts(proc.stdout)
        for cls in EDIT_CLASSES:
            self.assertGreaterEqual(
                counts.get(f"class-{cls}", 0), 1, msg=f"class {cls} uncovered"
            )

    def test_seeded_rerun_is_byte_identical(self) -> None:
        first = _run([str(self.corpus_bin)], cwd=ROOT, timeout=600)
        second = _run([str(self.corpus_bin)], cwd=ROOT, timeout=600)
        self.assertEqual(first.returncode, 0)
        self.assertEqual(second.returncode, 0)
        self.assertEqual(first.stdout, second.stdout)


class UnifiedCliPositiveTest(Lane5BuildMixin, unittest.TestCase):
    def test_version_reports_identity(self) -> None:
        proc = _run([str(self.ghcd_bin), "--version"], timeout=60)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        self.assertIn("ghcd 0.1.0.0", proc.stdout)

    def test_self_check_passes_all_legs(self) -> None:
        proc = _run([str(self.ghcd_bin), "--self-check"], timeout=120)
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("ghcd self-check: PASS", proc.stdout)
        for leg in (
            "green-cst-roundtrip",
            "lsp-initialize",
            "dap-codec",
            "dap-engine-threads",
            "mcp-codec",
            "mcp-store",
            "mcp-tools",
        ):
            self.assertIn(f"self-check {leg}: ok", proc.stdout)

    def test_lsp_initialize_answers_capabilities(self) -> None:
        probe = (
            '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}\n'
        )
        proc = _run([str(self.ghcd_bin), "--lsp"], proc_input=probe, timeout=60)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        self.assertIn('"capabilities"', proc.stdout)

    def test_dap_threads_answered_by_engine(self) -> None:
        payload = _dap_frame(
            b'{"seq":1,"type":"request","command":"threads"}'
        ) + _dap_frame(
            b'{"seq":2,"type":"request","command":"initialize","arguments":{}}'
        )
        proc = _run([str(self.ghcd_bin), "--dap"], proc_input=payload, timeout=60)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr.decode()[:500])
        bodies = _dap_bodies(proc.stdout)
        self.assertEqual(len(bodies), 2)
        self.assertIn(b'"threads"', bodies[0])
        self.assertIn(b'"capabilities"', bodies[1])

    def test_mcp_tools_list_and_status(self) -> None:
        probe = (
            '{"jsonrpc":"2.0","id":1,"method":"tools/list"}\n'
            '{"jsonrpc":"2.0","id":2,"method":"ghcd.status"}\n'
        )
        proc = _run([str(self.ghcd_bin), "--mcp"], proc_input=probe, timeout=60)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        for tool in MCP_TOOLS:
            self.assertIn(tool, proc.stdout)
        self.assertIn('"epoch":0', proc.stdout.replace(" ", ""))


class FailClosedNegativeTest(Lane5BuildMixin, unittest.TestCase):
    def test_unknown_mode_refused(self) -> None:
        proc = _run([str(self.ghcd_bin), "--frobnicate"], timeout=60)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("refusing", proc.stderr)
        self.assertIn("--lsp", proc.stderr)

    def test_bare_and_combined_modes_refused(self) -> None:
        for argv in ([], ["--lsp", "--dap"], ["--mcp", "extra"]):
            with self.subTest(argv=argv):
                proc = _run([str(self.ghcd_bin)] + argv, timeout=60)
                self.assertNotEqual(proc.returncode, 0, msg=f"{argv} accepted")
                self.assertIn("refusing", proc.stderr)

    def test_lsp_garbage_gets_error_and_survives(self) -> None:
        probe = (
            "this is not json\n"
            '{"jsonrpc":"2.0","id":9,"method":"initialize","params":{}}\n'
        )
        proc = _run([str(self.ghcd_bin), "--lsp"], proc_input=probe, timeout=60)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        lines = proc.stdout.splitlines()
        self.assertEqual(len(lines), 2)
        self.assertIn("-32700", lines[0])
        self.assertIn('"capabilities"', lines[1])

    def test_mcp_garbage_and_unknown_method_fail_closed(self) -> None:
        probe = (
            "garbage{{{\n"
            '{"jsonrpc":"2.0","id":7,"method":"ghcd.bogus"}\n'
            '{"jsonrpc":"2.0","id":8,"method":"tools/list"}\n'
        )
        proc = _run([str(self.ghcd_bin), "--mcp"], proc_input=probe, timeout=60)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        self.assertIn("-32700", proc.stdout)
        self.assertIn("-32601", proc.stdout)
        for tool in MCP_TOOLS:
            self.assertIn(tool, proc.stdout)

    def test_dap_garbage_frame_answered_without_crash(self) -> None:
        payload = _dap_frame(b"not json at all") + _dap_frame(
            b'{"seq":1,"type":"request","command":"threads"}'
        )
        proc = _run([str(self.ghcd_bin), "--dap"], proc_input=payload, timeout=60)
        self.assertEqual(proc.returncode, 0)
        bodies = _dap_bodies(proc.stdout)
        self.assertEqual(len(bodies), 2)
        self.assertIn(b"parse error", bodies[0])
        self.assertIn(b'"threads"', bodies[1])


class Lane5RegressionTest(unittest.TestCase):
    def test_harness_walks_frontend_src(self) -> None:
        text = (GHCD / "GreenCstCorpusFuzzCheck.hs").read_text(encoding="utf-8")
        self.assertIn('collectHs "frontend/src"', text)
        self.assertIn('collectHs "native-hs"', text)
        self.assertIn('collectHs "benchmarks/suite"', text)

    def test_unified_entrypoint_covers_five_modes(self) -> None:
        main_src = GHCD / "GhcdMain.hs"
        self.assertTrue(main_src.exists(), "no unified ghcd entrypoint")
        text = main_src.read_text(encoding="utf-8")
        for mode in FIVE_MODES:
            self.assertIn(f'"{mode}"', text, msg=f"mode {mode} missing")
        self.assertIn("refusing unknown mode", text)
        self.assertTrue(
            (GHCD / "ghcd.cabal").exists(), "no ghcd.cabal for unified binary"
        )

    def test_single_binary_serves_all_three_surfaces(self) -> None:
        text = (GHCD / "GhcdMain.hs").read_text(encoding="utf-8")
        self.assertIn("LspServer", text)
        self.assertIn("GhcdDapEngine", text)
        self.assertIn("GhcdMcpJson", text)
        self.assertIn("GhcdMcpEpoch", text)


if __name__ == "__main__":
    unittest.main()
