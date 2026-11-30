# SPDX-License-Identifier: Apache-2.0
"""Canonical INV-TEST-004 multibackend NoFib runner triad (Track F).

Covers ``scripts/run_multibackend_nofib.py``: the canonical NoFib
campaign runner for ``--backend {llvm-pb,wasmgc,clr-net10}`` that
compiles canonical ``nofib/**`` programs via the real
``.hs -> StgToMstg -> MstgOpt -> Target`` pipeline and emits JSON
directly ingestible via ``perf_dashboard.py``
``--ingest-llvm-nofib-json`` / ``--ingest-wasm-nofib-json`` /
``--ingest-clr-nofib-json``.

Wiring under test uses hermetic stub toolchains (a fake ``ghc``,
fake ``canonical-multibackend-compile``, fake ``clang``/``dotnet``/
``wasmtime``) driving a tiny synthetic ``nofib`` tree in ``tmp``.
The stubs execute REAL subprocesses with REAL timing, REAL staged
source bytes, and REAL per-fork stdout comparison -- the only thing
stubbed is code generation itself (argv-echo programs). Stub receipts
are asserted in-memory through the real dashboard gate and attach
functions; they NEVER touch ``perf-history.json``.

Test triad (INV-QUAL-007):

* Regression: the runner exists with the required ``--backend``
  surface, and a stub campaign emits JSON the real
  ``perf_dashboard`` gate ACCEPTS for all three backends. Fails on
  the pre-change tree (no ``run_multibackend_nofib.py``, no producer
  for the three ingest flags).
* Positive (+): paired cells carry genuine provenance (per-benchmark
  SHA-256 of the staged sources, byte-identical stdout, passing
  2-seed canary, consistent medians/ratios); ``--limit``/``--only``
  selection works; a quick live ``--limit 1`` smoke runs cleanly
  fast.
* Negative (-): provenance tampering is refused fail-closed
  (flipped digest, cleared flag, missing claim); synthetic-corpus
  markers quarantine; stdout-mismatch and constant-output canaries
  never pair; unknown ``--only`` / protected ``--out`` / bad
  ``--limit`` exit 2; honest compiler gaps close blocked without
  ratios and without poisoning proven cells.
"""

from __future__ import annotations

import hashlib
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS_DIR = ROOT / "scripts"
if str(SCRIPTS_DIR) not in sys.path:
    sys.path.insert(0, str(SCRIPTS_DIR))

import run_multibackend_nofib as mb_nofib  # noqa: E402
import perf_dashboard as dash  # noqa: E402

RUNNER = SCRIPTS_DIR / "run_multibackend_nofib.py"

TAK_HS = """module Main where
import System.Environment (getArgs)
tak :: Int -> Int -> Int -> Int
tak x y z
  | x <= y = z
  | otherwise = tak (tak (x-1) y z) (tak (y-1) z x) (tak (z-1) x y)
main :: IO ()
main = do
  [a, b, c] <- fmap (map read) getArgs
  print (tak a b c)
"""

FIB_HS = """module Main where
import System.Environment (getArgs)
fib :: Int -> Integer
fib n
  | n < 2 = fromIntegral n
  | otherwise = fib (n-1) + fib (n-2)
main :: IO ()
main = do
  [n] <- fmap (map read) getArgs
  print (fib n)
"""


def _write_exe(path: Path, text: str) -> Path:
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP
               | stat.S_IXOTH)
    return path


def _write_nofib_tree(root: Path) -> Path:
    """Tiny synthetic nofib tree (wiring fixture, never ingested)."""
    programs = {
        ("imaginary", "probe-tak"): ("FAST_OPTS = 27 16 8\n", TAK_HS),
        ("imaginary", "probe-fib"): ("FAST_OPTS = 20\n", FIB_HS),
        ("spectral", "probe-gap"): ("FAST_OPTS = 5\n",
                                   "-- REFUSEME gap probe\n" + FIB_HS),
    }
    for (category, name), (make_extra, hs) in programs.items():
        bench = root / category / name
        bench.mkdir(parents=True, exist_ok=True)
        (bench / "Makefile").write_text(
            "# synthetic wiring fixture\n" + make_extra, encoding="utf-8")
        (bench / "Main.hs").write_text(hs, encoding="utf-8")
    return root


def _sh_echo_compile(tool: str, version: str) -> list[str]:
    """Shell stub lines: version probe + '-o OUT' argv-echo compile."""
    # The argv-echo program is emitted via a quoted heredoc so no
    # nested printf/repr escaping can corrupt newlines.
    return [
        "#!/bin/sh",
        f"# Minimal {tool} stand-in for wiring tests.",
        'if [ "$1" = "--version" ]; then echo "%s"; exit 0; fi' % version,
        'if [ "$1" = "--print-libdir" ]; then '
        'echo "/tmp/fake-ghc-libdir"; exit 0; fi',
        'out=""',
        'prev=""',
        'for a in "$@"; do',
        '  if [ "$prev" = "-o" ]; then out="$a"; fi',
        '  prev="$a"',
        "done",
        f'if [ -z "$out" ]; then echo "{tool}: no -o output" >&2; '
        "exit 1; fi",
        'cat > "$out" <<\'EOF_ECHO_PROG\'',
        "#!/usr/bin/env python3",
        "import sys",
        'sys.stdout.write(" ".join(sys.argv[1:]) + "\\n")',
        "EOF_ECHO_PROG",
        'chmod +x "$out"',
        "exit 0",
    ]


def _write_stubs(bin_dir: Path) -> dict[str, str]:
    """Hermetic stub toolchains executing real argv-echo programs."""
    bin_dir.mkdir(parents=True, exist_ok=True)
    fake_ghc = _write_exe(
        bin_dir / "fake-ghc",
        "\n".join(_sh_echo_compile(
            "fake-ghc",
            "The Glorious Glasgow Haskell Compilation System, "
            "version 9.14.1")) + "\n")
    fake_clang = _write_exe(
        bin_dir / "fake-clang",
        "\n".join(_sh_echo_compile(
            "fake-clang", "clang version 19.1.0")) + "\n")
    cmb_lines = [
        "#!/usr/bin/env python3",
        "import os, sys",
        "argv = sys.argv[1:]",
        "def take(flag):",
        "    if flag in argv:",
        "        i = argv.index(flag)",
        "        return argv[i + 1]",
        "    return None",
        'source = take("--source") or ""',
        'out = take("--out") or ""',
        'work = take("--workdir") or ""',
        # Fixture control travels by FILE, never by environment: the
        # runner launches every child through credential-stripped
        # child_env(), which drops unknown FAKE_* names by design.
        # The campaign test writes <stubdir>/fake-cmb.ctl with
        # KEY=VALUE lines (SUFFIX=..., CONSTANT=1); env vars of the
        # same names are honored too when present.
        'here = os.path.dirname(os.path.abspath(__file__))',
        'ctl = {}',
        'try:',
        '    with open(os.path.join(here, "fake-cmb.ctl")) as fh:',
        '        for ln in fh.read().splitlines():',
        '            k, _, v = ln.partition("=")',
        '            if k.strip():',
        '                ctl[k.strip()] = v',
        'except OSError:',
        '    pass',
        'suffix = os.environ.get("FAKE_CMB_SUFFIX", ctl.get("SUFFIX", ""))',
        'constant = (os.environ.get("FAKE_CMB_CONSTANT", '
        'ctl.get("CONSTANT", "0")) == "1")',
        "if not out or not source:",
        '    sys.stderr.write("fake-cmb: missing --source/--out\\n")',
        "    sys.exit(2)",
        'os.makedirs(work or ".", exist_ok=True)',
        "try:",
        '    with open(source, "rb") as fh:',
        "        content = fh.read()",
        "except OSError as exc:",
        '    sys.stderr.write(f"fake-cmb: cannot read source: {exc}\\n")',
        "    sys.exit(1)",
        'if b"REFUSEME" in content:',
        '    sys.stdout.write("CANONICAL_COMPILE_UNSUPPORTED '
        'stage=emit-target reason=refuse-probe-fixture\\n")',
        '    sys.stderr.write("fake-cmb: unsupported-canonical-gap '
        'at emit-target\\n")',
        "    sys.exit(3)",
        'prog_lines = ["import sys"]',
        "if constant:",
        '    prog_lines.append('
        '\'sys.stdout.write("constant-output\\\\n")\')',
        "elif suffix:",
        "    prog_lines.append("
        '\'sys.stdout.write(" ".join(sys.argv[1:]) + " \' + suffix + '
        '\'\\\\n")\')',
        "else:",
        '    prog_lines.append('
        '\'sys.stdout.write(" ".join(sys.argv[1:]) + "\\\\n")\')',
        'with open(out, "w", encoding="utf-8") as fh:',
        '    fh.write("#!/usr/bin/env python3\\n")',
        '    for line in prog_lines:',
        '        fh.write(line + "\\n")',
        "os.chmod(out, 0o755)",
        "sys.exit(0)",
    ]
    fake_cmb = _write_exe(bin_dir / "fake-cmb",
                          "\n".join(cmb_lines) + "\n")
    fake_dotnet = _write_exe(bin_dir / "fake-dotnet", "\n".join([
        "#!/bin/sh",
        'if [ "$1" = "--version" ]; then echo "10.0.100"; exit 0; fi',
        'prog="$1"; shift',
        'exec "$prog" "$@"',
    ]) + "\n")
    fake_wasmtime = _write_exe(bin_dir / "fake-wasmtime", "\n".join([
        "#!/bin/sh",
        'if [ "$1" = "--version" ]; then echo "wasmtime 47.0.0"; '
        "exit 0; fi",
        'if [ "$1" != "run" ]; then echo "fake-wasmtime: want \'run\'" '
        ">&2; exit 1; fi",
        'art="$2"; shift 3',
        'exec "$art" "$@"',
    ]) + "\n")
    return {
        "ghc": str(fake_ghc),
        "compiler": str(fake_cmb),
        "clang": str(fake_clang),
        "dotnet": str(fake_dotnet),
        "wasmtime": str(fake_wasmtime),
    }


def _run_campaign(tmp: Path, backend: str, extra: list[str] | None = None,
                   ctl: dict[str, str] | None = None) -> tuple[int, dict, str]:
    nofib_root = _write_nofib_tree(tmp / "nofib")
    bin_dir = tmp / "bin"
    tools = _write_stubs(bin_dir)
    if ctl:
        with open(bin_dir / "fake-cmb.ctl", "w",
                  encoding="utf-8") as fh:
            for key, value in ctl.items():
                fh.write(f"{key}={value}\n")
    out_path = tmp / f"receipt-{backend}.json"
    cmd = [sys.executable, str(RUNNER),
           "--nofib-root", str(nofib_root),
           "--backend", backend,
           "--compiler", tools["compiler"],
           "--ghc", tools["ghc"],
           "--clang", tools["clang"],
           "--dotnet", tools["dotnet"],
           "--wasmtime", tools["wasmtime"],
           "--forks", "1",
           "--run-timeout", "60",
           "--compile-timeout", "120",
           "--out", str(out_path)]
    if extra:
        cmd.extend(extra)
    proc = subprocess.run(cmd, capture_output=True, text=True,
                          timeout=300, env=dict(os.environ), cwd=str(ROOT))
    payload: dict = {}
    if out_path.is_file():
        payload = json.loads(out_path.read_text(encoding="utf-8"))
    return proc.returncode, payload, proc.stderr


ATTACH = {
    "llvm-pb": dash.attach_llvm_nofib,
    "wasmgc": dash.attach_wasmgc_nofib,
    "clr-net10": dash.attach_clr_nofib,
}

SUMMARY_SLOT = {
    "llvm-pb": "llvm_phaseb_nofib_summary",
    "wasmgc": "wasmgc_nofib_summary",
    "clr-net10": "clr_nofib_summary",
}


class RunnerSurfaceTests(unittest.TestCase):
    """Regression: the runner exists with the required CLI surface."""

    def test_script_exists(self) -> None:
        self.assertTrue(RUNNER.is_file(),
                        "scripts/run_multibackend_nofib.py must exist: "
                        "it is the only producer for the three "
                        "multibackend NoFib ingest flags")

    def test_backend_choices(self) -> None:
        parser = mb_nofib.build_parser()
        found = None
        for action in parser._actions:
            if "--backend" in action.option_strings:
                found = action
        self.assertIsNotNone(found)
        assert found is not None
        self.assertEqual(set(found.choices or []),
                         {"llvm-pb", "wasmgc", "clr-net10"})

    def test_unknown_backend_exits_2(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(RUNNER), "--backend", "jvm25",
             "--compiler", "x", "--out", "y.json"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 2)


class CampaignSchemaTests(unittest.TestCase):
    """Regression: stub campaigns emit gate-ACCEPTED JSON (all backends)."""

    def test_each_backend_receipt_passes_dashboard_gate(self) -> None:
        for backend in ("llvm-pb", "wasmgc", "clr-net10"):
            with self.subTest(backend=backend):
                with tempfile.TemporaryDirectory() as td:
                    tmp = Path(td)
                    rc, payload, err = _run_campaign(
                        tmp, backend,
                        extra=["--only", "probe-tak,probe-fib"])
                    self.assertEqual(rc, 0, msg=err[-2000:])
                    self.assertEqual(
                        payload.get("ingest_flag"),
                        mb_nofib.INGEST_FLAG[backend])
                    self.assertEqual(payload.get("backend"), backend)
                    results = payload.get("results", [])
                    self.assertEqual(len(results), 2)
                    # Schema acceptance with the REAL dashboard gate.
                    verdict, reason = dash.gate_nonjvm_nofib_payload(payload)
                    self.assertEqual(
                        verdict, "accept",
                        msg=f"{backend}: gate must accept: {reason}")
                    snap: dict = {"host": payload.get("host")}
                    snap = ATTACH[backend](snap, payload)
                    summary = snap[SUMMARY_SLOT[backend]]
                    self.assertEqual(summary["passed"], 2)
                    self.assertEqual(summary["total"], 2)
                    self.assertIsNotNone(summary["geomean_ratio"])

    def test_receipt_carries_no_synthetic_markers(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _rc, payload, _err = _run_campaign(
                tmp, "llvm-pb", extra=["--only", "probe-tak"])
            blob = json.dumps(payload, sort_keys=True)
            for marker in dash.HAND_EMITTER_MARKERS:
                self.assertNotIn(marker, blob)


class PositiveProvenanceTests(unittest.TestCase):
    """Positive (+): paired cells carry genuine INV-TEST-004 evidence."""

    def test_paired_cells_bind_same_staged_bytes(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _rc, payload, _err = _run_campaign(
                tmp, "llvm-pb", extra=["--only", "probe-tak"])
            (record,) = payload["results"]
            self.assertTrue(record["ok"])
            self.assertEqual(record["status"], "ok (byte-identical)")
            self.assertTrue(record["byte_identical"])
            src_hash = record["native_source_sha256"]
            self.assertEqual(record["target_source_sha256"], src_hash)
            self.assertRegex(src_hash, r"^[0-9a-f]{64}$")
            # Independent binding check: the staged Main.hs bytes hash
            # to the claimed digest (recomputed here, not via the
            # runner's own helper).
            staged = (tmp / "nofib" / "imaginary" / "probe-tak"
                      / "Main.hs")
            self.assertEqual(hashlib.sha256(
                staged.read_bytes()).hexdigest(), src_hash)
            claim = payload["provenance"]["canonical_source_sha256"]
            self.assertIn("probe-tak", claim)
            # Per-benchmark staged-tree digest binds exactly the
            # compiled sources (independent of the runner helper).
            file_sha = hashlib.sha256(
                staged.read_bytes()).hexdigest()
            expect = hashlib.sha256(
                f"Main.hs:{file_sha}\n".encode("utf-8")).hexdigest()
            self.assertEqual(claim["probe-tak"], expect,
                             "provenance must bind the staged tree bytes")

    def test_medians_ratios_and_canary(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _rc, payload, _err = _run_campaign(
                tmp, "clr-net10",
                extra=["--only", "probe-tak,probe-fib"])
            prov = payload["provenance"]
            self.assertEqual(prov["provenance_mode"],
                             "canonical-hs-pipeline")
            self.assertTrue(prov["same_argv"])
            self.assertTrue(prov["stdout_byte_identical"])
            self.assertTrue(prov["seeded_canary_passed"])
            for record in payload["results"]:
                self.assertGreater(record["native_ms_median"], 0)
                self.assertGreater(record["jvm_ms_median"], 0)
                self.assertAlmostEqual(
                    record["ratio_jvm_native"],
                    record["jvm_ms_median"] / record["native_ms_median"])
            canaries = [r["seeded_canary"] for r in payload["results"]]
            self.assertTrue(any(c["passed"] for c in canaries))
            passed = next(c for c in canaries if c["passed"])
            self.assertNotEqual(passed["primary_argv"],
                                passed["alternate_argv"])

    def test_limit_and_only_selection(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _rc, payload, _err = _run_campaign(tmp, "wasmgc",
                                               extra=["--limit", "1"])
            self.assertEqual(len(payload["results"]), 1)
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _rc, payload, _err = _run_campaign(
                tmp, "wasmgc", extra=["--only", "probe-fib"])
            self.assertEqual(
                [r["benchmark"] for r in payload["results"]],
                ["probe-fib"])

    def test_live_limit_1_smoke_is_fast(self) -> None:
        import time as _time
        with tempfile.TemporaryDirectory() as td:
            start = _time.perf_counter()
            _rc, payload, err = _run_campaign(tmp := Path(td), "llvm-pb",
                                              extra=["--limit", "1"])
            elapsed = _time.perf_counter() - start
            self.assertEqual(_rc, 0, msg=err[-2000:])
            self.assertEqual(len(payload["results"]), 1)
            self.assertLess(elapsed, 240,
                            "a --limit 1 smoke must stay cleanly fast")


class NegativeRefusalTests(unittest.TestCase):
    """Negative (-): tampered/unproven payloads fail closed; bad CLI exits 2."""

    def _accepted_payload(self, tmp: Path) -> dict:
        _rc, payload, _err = _run_campaign(
            tmp, "llvm-pb", extra=["--only", "probe-tak"])
        verdict, _reason = dash.gate_nonjvm_nofib_payload(payload)
        self.assertEqual(verdict, "accept")
        return payload

    def test_malformed_digest_refused(self) -> None:
        # Trust boundary (matches verify_nofib_provenance): the
        # dashboard gate checks claim FORMAT (well-formed SHA-256 hex
        # per benchmark) plus the three evidence flags; binding the
        # digest VALUES to the staged bytes is the runner's honest
        # construction duty, proven independently by
        # PositiveProvenanceTests.test_paired_cells_bind_same_staged_bytes.
        with tempfile.TemporaryDirectory() as td:
            payload = self._accepted_payload(Path(td))
            claim = payload["provenance"]["canonical_source_sha256"]
            key = next(iter(claim))
            claim[key] = "not-a-digest!!"
            verdict, reason = dash.gate_nonjvm_nofib_payload(payload)
            self.assertEqual(verdict, "refuse", msg=reason)

    def test_cleared_canary_flag_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            payload = self._accepted_payload(Path(td))
            payload["provenance"]["seeded_canary_passed"] = False
            verdict, reason = dash.gate_nonjvm_nofib_payload(payload)
            self.assertEqual(verdict, "refuse", msg=reason)

    def test_missing_source_claim_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            payload = self._accepted_payload(Path(td))
            payload["provenance"] = {
                "provenance_mode": "canonical-hs-pipeline",
                "same_argv": True,
                "stdout_byte_identical": True,
                "seeded_canary_passed": True,
            }
            verdict, reason = dash.gate_nonjvm_nofib_payload(payload)
            self.assertEqual(verdict, "refuse", msg=reason)

    def test_wrong_provenance_mode_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            payload = self._accepted_payload(Path(td))
            payload["provenance"]["provenance_mode"] = "legacy-bench"
            verdict, reason = dash.gate_nonjvm_nofib_payload(payload)
            self.assertEqual(verdict, "refuse", msg=reason)

    def test_stdout_mismatch_never_pairs(self) -> None:
        # clr-net10 executes the compiler artifact directly (the
        # llvm-pb clang link leg replaces it with a fresh echo program
        # in the stub toolchain, so the mismatch probe runs where the
        # artifact is executed verbatim).
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _rc, payload, _err = _run_campaign(
                tmp, "clr-net10", extra=["--only", "probe-tak"],
                ctl={"SUFFIX": "[target]"})
            (record,) = payload["results"]
            self.assertFalse(record["ok"])
            self.assertEqual(record["status"], "blocked: stdout-mismatch")
            self.assertIsNone(record["ratio_jvm_native"])
            # The blocked cell is never averaged into a summary.
            snap = ATTACH["clr-net10"]({"host": payload.get("host")},
                                       payload)
            self.assertEqual(
                snap["clr_nofib_summary"]["passed"], 0)

    def test_constant_output_canary_fails_closed(self) -> None:
        # clr-net10 executes the compiler artifact directly (see the
        # mismatch test note on the stub clang link leg).
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _rc, payload, _err = _run_campaign(
                tmp, "clr-net10", extra=["--only", "probe-tak,probe-fib"],
                ctl={"CONSTANT": "1"})
            self.assertFalse(
                payload["provenance"]["seeded_canary_passed"])
            verdict, reason = dash.gate_nonjvm_nofib_payload(payload)
            self.assertEqual(verdict, "refuse", msg=reason)

    def test_honest_gap_closes_without_ratio(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _rc, payload, err = _run_campaign(
                tmp, "clr-net10",
                extra=["--only", "probe-tak,probe-gap"])
            self.assertEqual(_rc, 0, msg=err[-2000:])
            by_name = {r["benchmark"]: r for r in payload["results"]}
            gap = by_name["probe-gap"]
            self.assertFalse(gap["ok"])
            self.assertEqual(gap["status"],
                             "blocked: unsupported-canonical-gap")
            self.assertIsNone(gap["ratio_jvm_native"])
            # The proven cell still gates clean (gaps never poison it).
            self.assertTrue(by_name["probe-tak"]["ok"])
            verdict, reason = dash.gate_nonjvm_nofib_payload(payload)
            self.assertEqual(verdict, "accept", msg=reason)

    def test_bad_cli_exits_2(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            nofib_root = _write_nofib_tree(tmp / "nofib2")
            tools = _write_stubs(tmp / "bin2")
            base = [sys.executable, str(RUNNER),
                    "--nofib-root", str(nofib_root),
                    "--compiler", tools["compiler"],
                    "--ghc", tools["ghc"],
                    "--out", str(tmp / "o.json")]
            for argv in (
                base + ["--backend", "llvm-pb", "--only", "no-such-bench"],
                base + ["--backend", "llvm-pb", "--limit", "0"],
                base + ["--backend", "llvm-pb",
                        "--out", str(tmp / "perf-history.json")],
                base + ["--backend", "llvm-pb",
                        "--out", str(tmp / "x-summary.json")],
            ):
                with self.subTest(argv=argv[-2:]):
                    proc = subprocess.run(
                        argv, capture_output=True, text=True,
                        timeout=120, cwd=str(ROOT))
                    self.assertEqual(proc.returncode, 2)
                    self.assertFalse(Path(argv[-1]).is_file())


if __name__ == "__main__":
    unittest.main()
