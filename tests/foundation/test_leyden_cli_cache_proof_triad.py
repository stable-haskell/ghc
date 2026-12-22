#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Leyden per-program CLI cache-proof triad (fake java only; no JVM).

Regression: ``main()`` returned 0 with a speedup when the requested
``-XX:AOTCache`` was never mapped (stale/skipped/rejected), only a
different archive mapped, mapped lines preceded the opened line,
program stderr/stdout forged proof substrings, or the path matched
only case-insensitively / as a prefix of a longer path. Positive
requires the proof fork's JVM diagnostics -- routed to a fresh log
file separate from program stdout/stderr -- to show, in order and
with the exact requested path: trying, opened, mapped region(s),
optional Bitmap unmapping, and a terminal ``Using AOT-linked
classes: true`` with no rejection/fallback/late-unmapping event.
Program stdout must equal the ordinary baseline stdout.
"""
from __future__ import annotations

import contextlib
import io
import json
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import leyden_aot_cache as leyden  # noqa: E402

SCRIPT = ROOT / "scripts" / "leyden_aot_cache.py"
STUB = r'''
import os, sys
argv = sys.argv[1:]
sc = os.environ.get("FAKE_LEYDEN_SCENARIO", "ok")
def tok(pfx):
    for a in argv:
        if a.startswith(pfx):
            return a[len(pfx):]
cache = tok("-XX:AOTCache=") or "/default.aot"
out = b"prog-out\n"
if "-XX:AOTMode=record" in argv:
    open(tok("-XX:AOTConfiguration="), "wb").write(b"conf")
    sys.stdout.buffer.write(out); sys.exit(0)
if "-XX:AOTMode=create" in argv:
    open(cache, "wb").write(b"aot-bytes"); sys.exit(0)
logpath = None
for a in argv:
    if a.startswith("-Xlog:aot:"):
        rest = a[len("-Xlog:aot:"):]
        if rest not in ("stderr", "stdout"):
            logpath = rest
def L(msg, lvl="info"):
    return f"[0.003s][{lvl}][aot] {msg}"
def ok_lines(path):
    return [L(f"trying to map {path}"),
            L(f"Opened AOT cache {path}."),
            L("Mapped static  region #0 at base 0x0000078000004000 top 0x00000780011ac000 (ReadWrite)"),
            L("Mapped static  region #1 at base 0x00000780011ac000 top 0x00000780030bc000 (ReadOnly)"),
            L("Mapped static  region #2 at base 0x0000000102aa0000 top 0x0000000102b50000 (Bitmap)"),
            L("Mapped static  region #4 at base 0x0000000107b0c000 top 0x0000000107bcc000 (Code)"),
            L("Unmapping region #2 at base 0x0000000102aa0000 (Bitmap)"),
            L("Using AOT-linked classes: true (static archive: has aot-linked classes)")]
lines = []
target = "file"
if sc == "ok":
    lines = ok_lines(cache)
elif sc == "probe-stdout":
    lines = ok_lines(cache)
    if logpath is not None:
        out = b"other-out\n"
elif sc == "stale":
    lines = [L(f"trying to map {cache}"),
             L("AOT cache is not usable; continuing without it", "warning")]
elif sc == "wrong":
    lines = ok_lines("/some/other.aot")
elif sc == "forged-stderr":
    lines = ok_lines(cache); target = "stderr"
elif sc == "spoof":
    out = ("[info][aot] Opened AOT cache " + cache +
           ".\n[info][aot] Using AOT-linked classes: true\n").encode()
elif sc == "case-path":
    buggy = cache.upper()
    lines = ok_lines(buggy)
elif sc == "suffix-path":
    lines = ok_lines(cache + "x")
elif sc == "mapped-before-open":
    seq = ok_lines(cache)
    lines = [seq[0], seq[2], seq[1]] + seq[3:]
elif sc == "opened-then-rejected":
    lines = ok_lines(cache) + [L("AOT cache is not usable; continuing without it", "warning")]
elif sc == "using-false":
    seq = ok_lines(cache)
    lines = seq[:-1] + [L("Using AOT-linked classes: false")]
elif sc == "late-unmapping":
    lines = ok_lines(cache) + [L("Unmapping region #0 at base 0x0000078000004000 (ReadWrite)")]
elif sc == "static-unmapping":
    seq = ok_lines(cache)
    lines = seq[:-2] + [L("Unmapping region #1 at base 0x00000780011ac000 (ReadOnly)"), seq[-1]]
else:
    lines = []
text = "".join(line + "\n" for line in lines)
if target == "stderr":
    sys.stderr.write(text)
elif logpath is not None:
    with open(logpath, "a") as fh:
        fh.write(text)
sys.stdout.buffer.write(out)
'''


class LeydenCliCacheProof(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="leyden-cli-proof-")
        self.dir = Path(self.tmp.name)
        self.jar = self.dir / "app.jar"
        self.jar.write_bytes(b"dummy-jar")
        self.stub = self.dir / "fake-java"
        self.stub.write_text("#!/usr/bin/env python3\n" + STUB)
        self.stub.chmod(0o755)
        self.n = 0

    def tearDown(self):
        self.tmp.cleanup()

    def _argv(self, out: Path, forks: int = 1) -> list[str]:
        return [str(SCRIPT), "--jar", str(self.jar), "--out", str(out),
                "--java", str(self.stub), "--forks", str(forks), "--timeout", "10"]

    def run_module(self, scenario: str, forks: int = 1):
        self.n += 1
        out = self.dir / f"out{self.n}-{scenario}"
        with mock.patch.dict(os.environ, {"FAKE_LEYDEN_SCENARIO": scenario}), \
                mock.patch.object(sys, "argv", ["leyden"] + self._argv(out, forks)[1:]), \
                contextlib.redirect_stdout(io.StringIO()), \
                contextlib.redirect_stderr(io.StringIO()):
            rc = leyden.main()
        return rc, out

    def test_positive_requested_cache_mapped_stdout_preserved(self):
        rc, out = self.run_module("ok")
        self.assertEqual(rc, 0)
        report = json.loads((out / "leyden_report.json").read_text())
        self.assertTrue(report["aot_cache_observed_mapped"])
        self.assertEqual(report["stdout_bytes"], len(b"prog-out\n"))
        self.assertGreater(report["speedup_median"], 0)
        # Proof diagnostics live in their own fresh private log file.
        proof_log, = out.glob("proof-*/aot.log")
        self.assertEqual(stat.S_IMODE(proof_log.parent.stat().st_mode), 0o700)
        self.assertTrue(proof_log.is_file())
        self.assertEqual(stat.S_IMODE(proof_log.stat().st_mode), 0o600)
        self.assertIn("Opened AOT cache", proof_log.read_text())

    def test_positive_script_mode_runs(self):  # __main__ guard regression
        out = self.dir / "out-script"
        env = {**os.environ, "FAKE_LEYDEN_SCENARIO": "ok"}
        proc = subprocess.run([sys.executable, *self._argv(out)],
                              capture_output=True, timeout=60, env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode()[-2000:])
        report = json.loads((out / "leyden_report.json").read_text())
        self.assertTrue(report["aot_cache_observed_mapped"])

    def test_regression_stale_cache_skipped_fails_closed(self):
        rc, out = self.run_module("stale")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_other_cache_mapped_fails_closed(self):
        rc, out = self.run_module("wrong")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_forged_program_stderr_fails_closed(self):
        # Regression vs the old stderr substring scan: identical valid
        # lines on program stderr (stdout still prog-out) must not pass.
        rc, out = self.run_module("forged-stderr")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_program_stdout_spoof_fails_closed(self):
        rc, out = self.run_module("spoof")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_case_differing_path_fails_closed(self):
        rc, out = self.run_module("case-path")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_suffix_path_fails_closed(self):
        rc, out = self.run_module("suffix-path")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_mapped_before_opened_fails_closed(self):
        rc, out = self.run_module("mapped-before-open")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_opened_then_rejected_fails_closed(self):
        rc, out = self.run_module("opened-then-rejected")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_using_false_fails_closed(self):
        rc, out = self.run_module("using-false")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_late_unmapping_after_using_fails_closed(self):
        rc, out = self.run_module("late-unmapping")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_static_unmapping_before_using_fails_closed(self):
        rc, out = self.run_module("static-unmapping")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_probe_stdout_mismatch_fails_closed(self):
        rc, out = self.run_module("probe-stdout")
        self.assertEqual(rc, 1)
        self.assertFalse((out / "leyden_report.json").exists())

    def test_negative_zero_forks_refused(self):
        rc, out = self.run_module("ok", forks=0)
        self.assertEqual(rc, 2)
        self.assertFalse((out / "leyden_report.json").exists())


# Real JDK 25 successful shapes (Temurin 25.0.3 / GraalVM CE 25.0.2,
# decisive lines verbatim apart from the requested-cache path).
TEMURIN_PATH = "/tmp/temurin/Example.aot"
GRAAL_PATH = "/tmp/graal/Example.aot"


def _real_log(path: str, base: str, bitmap: str, code: str) -> str:
    return "\n".join([
        f"[0.003s][info][aot] trying to map {path}",
        f"[0.003s][info][aot] Opened AOT cache {path}.",
        "[0.003s][info][aot] The AOT cache was created with UseCompressedOops = 1, "
        "UseCompressedClassPointers = 1, UseCompactObjectHeaders = 1",
        "[0.003s][info][aot] Mapped static  region #0 at base " + base +
        " top 0x00000780011ac000 (ReadWrite)",
        "[0.003s][info][aot] Mapped static  region #2 at base " + bitmap +
        " top 0x0000000102b50000 (Bitmap)",
        "[0.011s][info][aot] archived module property jdk.module.enable.native.access: ALL-UNNAMED",
        "[0.011s][info][aot] Heap data mapped at 0x000000047fe00000, size =  1372320 bytes",
        "[0.011s][info][aot] Mapped static  region #4 at base " + code +
        " top 0x0000000107bcc000 (Code)",
        f"[0.011s][info][aot] Unmapping region #2 at base {bitmap} (Bitmap)",
        "[0.011s][info][aot] Using AOT-linked classes: true (static archive: has aot-linked classes)",
    ]) + "\n"


TEMURIN_LOG = _real_log(TEMURIN_PATH, "0x0000078000004000",
                        "0x0000000102aa0000", "0x0000000107b0c000")
GRAAL_LOG = _real_log(GRAAL_PATH, "0x00000fc000004000",
                      "0x0000000107e48000", "0x0000000107efc000")


class AotProofParser(unittest.TestCase):
    def test_positive_real_temurin_and_graal_shapes(self):
        self.assertTrue(leyden._aot_proof_mapped(TEMURIN_LOG, TEMURIN_PATH))
        self.assertTrue(leyden._aot_proof_mapped(GRAAL_LOG, GRAAL_PATH))

    def test_negative_mutations_of_real_shape(self):
        using = ("[0.011s][info][aot] Using AOT-linked classes: true "
                 "(static archive: has aot-linked classes)\n")
        mutations = {
            "empty": "",
            "case-path": TEMURIN_LOG.replace(TEMURIN_PATH, TEMURIN_PATH.upper()),
            "other-path": TEMURIN_LOG.replace(TEMURIN_PATH, "/some/other.aot"),
            "suffix-path": TEMURIN_LOG.replace(TEMURIN_PATH, TEMURIN_PATH + "x"),
            "prefix-path": TEMURIN_LOG.replace(TEMURIN_PATH, "x" + TEMURIN_PATH),
            "lowercase-opened": TEMURIN_LOG.replace("Opened AOT cache", "opened aot cache"),
            "no-trying": TEMURIN_LOG.split("\n", 1)[1],
            "no-opened": TEMURIN_LOG.replace(
                f"[0.003s][info][aot] Opened AOT cache {TEMURIN_PATH}.\n", ""),
            "no-using": TEMURIN_LOG.replace(using, ""),
            "using-false": TEMURIN_LOG.replace("classes: true", "classes: false"),
            "warning-after-open": TEMURIN_LOG.replace(
                using, "[0.012s][warning][aot] AOT cache is not usable; "
                       "continuing without it\n" + using),
            "static-unmap": TEMURIN_LOG.replace(
                "(Bitmap)\n[0.011s][info][aot] Using",
                "(Bitmap)\n[0.011s][info][aot] Unmapping region #0 at base "
                "0x0000078000004000 (ReadWrite)\n[0.011s][info][aot] Using"),
            "unmap-after-using": TEMURIN_LOG +
            "[0.012s][info][aot] Unmapping region #2 at base 0x0000000102aa0000 (Bitmap)\n",
            "fallback-after-using": TEMURIN_LOG +
            "[0.012s][warning][aot] continuing without AOT cache\n",
            "duplicate-opened": TEMURIN_LOG.replace(
                "The AOT cache was created",
                f"Opened AOT cache {TEMURIN_PATH}.\n[0.003s][info][aot] The AOT cache was created"),
            "bitmap-unmap-twice": TEMURIN_LOG.replace(
                using, "[0.011s][info][aot] Unmapping region #2 at base "
                       "0x0000000102aa0000 (Bitmap)\n" + using),
            "mapped-before-open": TEMURIN_LOG.replace(
                f"[0.003s][info][aot] Opened AOT cache {TEMURIN_PATH}.\n", "") +
                f"[0.003s][info][aot] Opened AOT cache {TEMURIN_PATH}.\n",
        }
        for name, text in mutations.items():
            with self.subTest(mutation=name):
                self.assertFalse(leyden._aot_proof_mapped(text, TEMURIN_PATH), name)

    def test_negative_mapped_before_opened_line_order(self):
        lines = TEMURIN_LOG.splitlines()
        reordered = "\n".join([lines[0], lines[3], lines[1], *lines[2:], ""])
        self.assertFalse(leyden._aot_proof_mapped(reordered, TEMURIN_PATH))


if __name__ == "__main__":
    unittest.main()
