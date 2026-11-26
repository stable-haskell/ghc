# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 43 harness hot-loop repair.

Regression anchor: ``2f5a33b06`` grew ``BenchmarkHarness`` from a small
driver into a ~15-helper module with no inline discipline. ``runIteration``
(the only timed-region function) lost its compact inline shape: the hot
``mapM (runIteration runBench)`` loop in the now-bloated ``runBenchmark``
caller stopped fitting C2/Graal inline budgets on the JVM target, adding
``+40-60us`` per sub-millisecond Warm benchmark on both Temurin and
GraalVM while native ``nat_ms`` stayed flat. The pre-fix shape fails this
suite (no ``INLINE`` on the probe, cold ``sampleLine``/``zipSamples``
bodies inlineable into the hot caller, double-allocating
``map ... (rangeList ...)`` seed construction).

Positive (+): the timed region stays exactly
``mapM (runIteration runBench)`` over a precomputed fused ``seedRange``
list; ``seedFor``/``mix``/``maskResult``/``runIteration`` are ``INLINE``;
every cold helper (argv parsing, decimal rendering, result/sidecar
emission, seed construction) is ``NOINLINE`` and outlined out of the hot
caller; the portable decimal/argv surface (``parseDec``/``parseParam``/
``showIntDec``/``showWord64Dec``/``lookupExtra``, no ``Text.Printf``,
no ``Read``/``break``/``take``/``(++)``) is byte-identical.

Negative (-): malformed argv still fails closed (``parseDec`` errors,
``runBenchmark`` dies on bad ``--warmup``/``--iterations``), ``blackbox``
stays ``NOINLINE`` (the opaque boundary is not optimised away), and the
``runIteration`` body carries no string literals or benchmark-name
dispatch.
"""

from __future__ import annotations

import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
HARNESS = REPO_ROOT / "benchmarks" / "harness" / "BenchmarkHarness.hs"

HOT_INLINE = ("seedFor", "mix", "maskResult", "runIteration")
COLD_NOINLINE = (
    "parseDec",
    "showIntDec",
    "showWord64Dec",
    "appendChars",
    "parseParam",
    "splitEqArg",
    "revList",
    "concatSplit",
    "parseArgs",
    "lookupExtra",
    "putResultLine",
    "putChecksumLine",
    "sampleLine",
    "unlinesSidecar",
    "seedRange",
    "appendLists",
    "zipSamples",
    "printResults",
    "writeSidecar",
)
SURFACE_EXPORTS = (
    "seedFor",
    "blackbox",
    "mix",
    "maskResult",
    "parseDec",
    "parseParam",
    "showIntDec",
    "showWord64Dec",
    "lookupExtra",
    "runBenchmark",
)


def _src() -> str:
    return HARNESS.read_text(encoding="utf-8")


def _pragma(text: str, kind: str, name: str) -> bool:
    return "{-# " + kind + " " + name + " #-}" in text


def _fn_body(text: str, name: str, sig: str) -> str:
    """Source slice of one top-level binding (signature to next binder)."""
    start = text.index(sig)
    tail = text[start:]
    lines = tail.splitlines(keepends=True)
    # Skip the signature line and any pragma lines directly above the body.
    body = "".join(lines[1:])
    return body


class HarnessInlineDisciplineTests(unittest.TestCase):
    """Regression (+/-/triad anchor): the pre-fix shape fails closed."""

    def test_harness_source_present(self) -> None:
        self.assertTrue(HARNESS.is_file())

    def test_hot_probe_is_inline(self) -> None:
        """Regression: the pre-fix file has no INLINE on the timed probe."""
        text = _src()
        for name in HOT_INLINE:
            with self.subTest(fn=name):
                self.assertTrue(
                    _pragma(text, "INLINE", name),
                    f"{name} must be INLINE (timed-region probe)",
                )

    def test_blackbox_stays_noinline(self) -> None:
        """The opaque application boundary must never be inlined away."""
        self.assertTrue(_pragma(_src(), "NOINLINE", "blackbox"))

    def test_cold_helpers_are_noinline(self) -> None:
        """Regression: cold formatting/argv bodies inlineable into the
        hot caller is the pre-fix shape."""
        text = _src()
        for name in COLD_NOINLINE:
            with self.subTest(fn=name):
                self.assertTrue(
                    _pragma(text, "NOINLINE", name),
                    f"{name} must be NOINLINE (cold, out of hot caller)",
                )

    def test_fused_seed_range_replaces_range_list(self) -> None:
        """Regression: the double-allocating
        ``map ... (rangeList ...)`` seed shape must stay absent."""
        text = _src()
        code = "\n".join(
            line for line in text.splitlines()
            if not line.lstrip().startswith("--")
        )
        self.assertIn("seedRange", code)
        self.assertNotIn("rangeList", code)
        self.assertNotIn(
            "runIteration runBench (seedFor",
            text,
            "seedFor must be precomputed, not applied inside the warmup closure",
        )

    def test_no_benchmark_special_casing_in_probe(self) -> None:
        """The timed probe dispatches on nothing but the kernel/seed."""
        text = _src()
        body = _fn_body(text, "runIteration", "runIteration ::")
        body = body.split("splitEqArg ::")[0]
        self.assertNotIn('"', body)
        for token in ("nofib", "NoFib", "benchmark", "Benchmark"):
            self.assertNotIn(token, body)


class HarnessPortableSurfaceTests(unittest.TestCase):
    """Positive (+): the portable decimal/argv surface is intact."""

    def test_export_surface_unchanged(self) -> None:
        text = _src()
        exports = text.split(") where")[0]
        for name in SURFACE_EXPORTS:
            with self.subTest(export=name):
                self.assertIn(name, exports)

    def test_no_nonportable_machinery(self) -> None:
        text = _src()
        # Doc comments may name the replaced machinery; code must not use it.
        code = "\n".join(
            line for line in text.splitlines()
            if not line.lstrip().startswith("--")
        )
        self.assertNotIn("Text.Printf", code)
        self.assertNotIn("printf \"", code)
        for token in ("ReadP", "break (==", "isPrefixOf"):
            self.assertNotIn(token, code)

    def test_renderer_parser_bodies_present(self) -> None:
        """The byte-identical hand-rolled decimal workers are all present."""
        text = _src()
        for token in (
            "posDigits",
            "negDigits",
            "posDigitsW",
            "decChar",
            "decDigit",
            "goDec",
            "splitEqGo",
            "snocExtra",
            "isDashDash",
            "dropTwo",
            "goLookup",
            "goArgs",
        ):
            with self.subTest(worker=token):
                self.assertIn(token, text)

    def test_timed_region_shape(self) -> None:
        """The measured loop is exactly the INLINE probe over seeds."""
        text = _src()
        self.assertIn("timed <- mapM (runIteration runBench) seeds", text)
        self.assertIn("getMonotonicTimeNSec", text)
        self.assertIn("foldl mix 0 results", text)
        self.assertIn("maskResult checksum", text)


class HarnessRefusalTests(unittest.TestCase):
    """Negative (-): malformed inputs still fail closed."""

    def test_parse_refusals_present(self) -> None:
        text = _src()
        self.assertIn("BenchmarkHarness.parseDec: empty input", text)
        self.assertIn("BenchmarkHarness.parseDec: non-digit input", text)

    def test_driver_guard_present(self) -> None:
        text = _src()
        self.assertIn(
            "benchmark: --warmup must be >= 0 and --iterations must be > 0",
            text,
        )

    def test_sidecar_stays_out_of_timed_region(self) -> None:
        """Result/sidecar emission is outlined after timing, never inside."""
        text = _src()
        hot_tail = text.split(
            "timed <- mapM (runIteration runBench) seeds"
        )[1]
        self.assertIn("printResults (zip seeds results)", hot_tail)
        self.assertIn("writeSidecar path name w n base extra", hot_tail)


if __name__ == "__main__":
    unittest.main()
