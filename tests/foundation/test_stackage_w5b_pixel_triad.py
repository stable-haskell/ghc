#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 5B live differential triad: regression + positive (+) + negative (-).

Exercises the Wave 5B pure/JSON/container/network closure probe from
``scripts/run_stackage_wave5_probe.py`` (``FIXTURE_WAVE5B``): the
text-shape UTF-8 codec, bytestring-shape strict vectors, aeson-shape
JSON AST/renderer, attoparsec-shape total parser, containers-shape
finite-map frequencies, binary-shape frame codec, scientific-shape
decimals, network-shape socket-address codec, http-types-shape
method/status/header shapes, and case-insensitive-shape folded text
tied into one diamond graph (``Utf8 <- Bytes <- {Json, Pack} <- Top``,
``Utf8 <- CI <- Http <- Top``, ``Map/Sci/Net <- Top``,
``Main -> Top``) — as ONE real
``ghc-jvm-frontend --jstg-out`` ``-c`` (``-no-link``) batch, linked
through the real ``UpstreamTestsuiteBatchDriver`` into a program JAR,
run under the real ``ghcjvm.rts.Main`` on Temurin 25, and compared
byte-for-byte against the pinned native oracle ``ghc`` run over the
seeded multi-input corpus (``INV-TEST-004``; seeds 7/42/2026)
(``INV-QUAL-001``/``INV-QUAL-002`` differential oracle):

- regression: re-running the frontend batch emits byte-identical
  ``.jstg.json`` documents (deterministic emission; stale docs never
  mask a failed rebuild), and the pixel rollup is deterministic;
- positive (+): every valid boundary module emits a parseable doc, the
  seeded corpus covers all three seeds, the JVM stdout is
  byte-identical to the native oracle stdout carrying every exact
  expected Wave 5B line, and the pixel rollup carries one accurate
  Wave/Tier/Status cell per package per target (30 cells);
- negative (-): a corrupt module and a two-module import cycle
  without ``.hs-boot`` are both refused fail-closed (nonzero exit,
  no usable document), and truncated frames / unclosed JSON /
  malformed decimals/addresses/methods surface as deterministic
  ``REFUSED`` markers (no crash, no hang, no silent acceptance).

Real tools only; a missing frontend, oracle, or JVM build root skips
the live legs (never fakes). The pixel-facet legs need no toolchain
and always run.
"""

from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_wave5_probe as probe


def _toolchain() -> tuple[Path | None, Path | None,
                          Path | None, str | None]:
    frontend = probe.live.resolve_frontend(None)
    ghc = probe.live.resolve_ghc(None)
    build_root = probe.live.resolve_build_root(None)
    java_bin = probe.live.resolve_java()
    return (frontend, ghc, build_root, java_bin)


FRONTEND, GHC, BUILD_ROOT, JAVA_BIN = _toolchain()
HAVE_TOOLS = (FRONTEND is not None and GHC is not None
              and BUILD_ROOT is not None and JAVA_BIN is not None)

EXPECTED_STEMS = sorted([
    "Main", "W5BBytes", "W5BCI", "W5BHttp", "W5BJson",
    "W5BMap", "W5BNet", "W5BPack", "W5BSci", "W5BTop",
    "W5BUtf8",
])


@unittest.skipUnless(
    HAVE_TOOLS, "needs ghc-jvm-frontend + oracle ghc + JVM build root")
class Wave5BLiveTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="stackage-wave5b-")
        # Resolve once: the probe resolves the workdir internally, and
        # emitted docs embed the source path spelling, so the second
        # batch must reuse the identical (resolved) spelling to be a
        # valid byte-identity check (macOS /tmp -> /private/tmp).
        cls.workdir = Path(cls._tmp.name).resolve()
        assert FRONTEND is not None and GHC is not None
        rec = probe.run_wave5b_probe(cls.workdir, FRONTEND, GHC)
        # Second frontend batch: byte-identity check input (regression).
        src = cls.workdir / "src"
        mods = sorted(src.glob("*.hs"))
        out2, obj2 = cls.workdir / "jstg2", cls.workdir / "obj2"
        rc2, _ = probe.live.compile_frontend_batch(FRONTEND, src, out2,
                                                   obj2, mods)
        cls.record: dict = rec
        cls.rc2 = rc2
        cls.out2 = out2

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _sha(self, path: Path) -> str:
        return hashlib.sha256(path.read_bytes()).hexdigest()

    # -- regression leg: deterministic re-emission -------------------------
    def test_regression_frontend_batch_is_deterministic(self) -> None:
        """Regression: two identical frontend batches agree byte-for-byte."""
        self.assertEqual(self.record["status"], "pass")
        self.assertEqual(self.record["frontend_rc"], 0)
        self.assertEqual(self.rc2, 0)
        first = self.workdir / "jstg"
        for doc in sorted(first.glob("*.jstg.json")):
            twin = self.out2 / doc.name
            self.assertTrue(twin.is_file(), f"missing re-emit {doc.name}")
            self.assertEqual(self._sha(doc), self._sha(twin),
                             f"nondeterministic doc {doc.name}")

    def test_regression_pixel_rollup_is_deterministic(self) -> None:
        """Regression: the pixel rollup is a pure function of status."""
        self.assertEqual(probe.wave5b_pixel_cells("pass"),
                         probe.wave5b_pixel_cells("pass"))
        self.assertEqual(probe.wave5b_pixel_cells("fail"),
                         probe.wave5b_pixel_cells("fail"))

    # -- positive (+) leg: valid boundary/corpus inputs --------------------
    def test_positive_closure_emits_all_modules(self) -> None:
        """Positive (+): all Wave 5B docs emitted; nothing missing."""
        self.assertEqual(self.record["frontend_missing"], [])
        self.assertEqual(sorted(self.record["frontend_emitted"]),
                         EXPECTED_STEMS)

    def test_positive_oracle_carries_every_seed_line(self) -> None:
        """Positive (+): native oracle output carries every exact line."""
        self.assertTrue(self.record["native_ok"],
                        self.record.get("native_detail"))
        self.assertTrue(self.record["byte_identical_expected"],
                        self.record.get("native_stdout"))
        self.assertEqual(sorted(self.record["seeds_covered"]),
                         ["2026", "42", "7"])
        for line in probe.EXPECTED_WAVE5B_LINES:
            self.assertIn(line, str(self.record.get("native_stdout")))

    def test_positive_jvm_byte_identical_to_native(self) -> None:
        """Positive (+): linked JVM run matches the native oracle bytes."""
        jvm = self.record["jvm"]
        self.assertTrue(jvm.get("ok"), jvm)
        self.assertEqual(jvm.get("link_status"), "ok", jvm)
        self.assertTrue(self.record["jvm_byte_identical_native"],
                        (self.record.get("native_stdout"),
                         jvm.get("jvm_stdout")))
        for line in probe.EXPECTED_WAVE5B_LINES:
            self.assertIn(line, str(jvm.get("jvm_stdout")))

    def test_positive_docs_are_wellformed_json(self) -> None:
        """Positive (+): every emitted doc parses as JSON."""
        for stem in self.record["frontend_emitted"]:
            doc = self.workdir / "jstg" / f"{stem}.jstg.json"
            json.loads(doc.read_text(encoding="utf-8"))

    def test_positive_pixel_cells_cover_packages_and_targets(self) -> None:
        """Positive (+): 30 cells, one per package per target + metadata."""
        cells = probe.wave5b_pixel_cells("pass")
        self.assertEqual(len(cells), 30)
        self.assertEqual(sorted({c["package"] for c in cells}),
                         sorted(probe.WAVE5B_PACKAGES))
        self.assertEqual(sorted({c["target"] for c in cells}),
                         sorted(probe.PIXEL_TARGETS))
        for cell in cells:
            self.assertEqual(cell["suite"], probe.WAVE5B_SUITE)
            self.assertEqual(cell["wave"], "5B")
            self.assertEqual(cell["tier"], "pure")
            self.assertEqual(cell["status"], "pass")
            self.assertNotIn(cell["verdict"], ("pending", "timeout"))

    # -- negative (-) leg: corrupt/cycle/truncation refused ----------------
    def test_negative_corrupt_module_refused(self) -> None:
        """Negative (-): corrupt source fails closed, no usable doc."""
        neg = self.record["negatives"]["corrupt"]
        self.assertTrue(neg["refused"], neg)
        self.assertNotEqual(neg["rc"], 0)

    def test_negative_import_cycle_refused(self) -> None:
        """Negative (-): import cycle fails closed, no usable docs."""
        neg = self.record["negatives"]["cycle"]
        self.assertTrue(neg["refused"], neg)
        self.assertNotEqual(neg["rc"], 0)

    def test_negative_truncation_markers_refused_fail_closed(self) -> None:
        """Negative (-): trunc/unclosed/badshape refuse deterministically."""
        markers = self.record["negative_markers"]
        self.assertTrue(markers["trunc_refused"], markers)
        self.assertTrue(markers["unclosed_refused"], markers)
        self.assertIn("trunc=REFUSED",
                      str(self.record.get("native_stdout")))
        self.assertIn("unclosed=REFUSED",
                      str(self.record.get("native_stdout")))
        self.assertIn("badshape=REFUSED",
                      str(self.record.get("native_stdout")))


class FixtureShape(unittest.TestCase):
    def test_eleven_module_diamond_graph(self) -> None:
        src = probe.fixture_wave5b_sources()
        self.assertEqual(
            set(src), {"W5BUtf8.hs", "W5BBytes.hs", "W5BJson.hs",
                       "W5BMap.hs", "W5BPack.hs", "W5BSci.hs",
                       "W5BNet.hs", "W5BCI.hs", "W5BHttp.hs",
                       "W5BTop.hs", "Main.hs"})
        # Diamond edges: Utf8 <- Bytes <- {Json, Pack} <- Top.
        self.assertIn("import W5BUtf8", src["W5BBytes.hs"])
        self.assertIn("import W5BBytes", src["W5BJson.hs"])
        self.assertIn("import W5BBytes", src["W5BPack.hs"])
        # Fold edges: Utf8 <- CI <- Http <- Top.
        self.assertIn("import W5BUtf8", src["W5BCI.hs"])
        self.assertIn("import W5BCI", src["W5BHttp.hs"])
        self.assertIn("import W5BHttp", src["W5BTop.hs"])
        # Standalone shape leaves: Sci/Net import base only.
        self.assertNotIn("import W5B", src["W5BSci.hs"])
        self.assertNotIn("import W5B", src["W5BNet.hs"])
        self.assertIn("import W5BJson", src["W5BTop.hs"])
        self.assertIn("import W5BPack", src["W5BTop.hs"])
        self.assertIn("import W5BMap", src["W5BTop.hs"])
        self.assertIn("import W5BSci", src["W5BTop.hs"])
        self.assertIn("import W5BNet", src["W5BTop.hs"])
        self.assertIn("import W5BCI", src["W5BTop.hs"])
        self.assertIn("import W5BUtf8", src["W5BTop.hs"])
        self.assertIn("import W5BTop", src["Main.hs"])

    def test_package_shapes_present(self) -> None:
        src = probe.fixture_wave5b_sources()
        self.assertIn("encodeUtf8", src["W5BUtf8.hs"])
        self.assertIn("decodeUtf8", src["W5BUtf8.hs"])
        self.assertIn("SBytes", src["W5BBytes.hs"])
        self.assertIn("fnvHex", src["W5BBytes.hs"])
        self.assertIn("JVal", src["W5BJson.hs"])
        self.assertIn("renderJson", src["W5BJson.hs"])
        self.assertIn("parseJson", src["W5BJson.hs"])
        self.assertIn("FreqMap", src["W5BMap.hs"])
        self.assertIn("topWord", src["W5BMap.hs"])
        self.assertIn("encodeFrame", src["W5BPack.hs"])
        self.assertIn("decodeFrames", src["W5BPack.hs"])
        self.assertIn("Sci", src["W5BSci.hs"])
        self.assertIn("parseSci", src["W5BSci.hs"])
        self.assertIn("renderSci", src["W5BSci.hs"])
        self.assertIn("IPv4", src["W5BNet.hs"])
        self.assertIn("parseSockAddr", src["W5BNet.hs"])
        self.assertIn("Method", src["W5BHttp.hs"])
        self.assertIn("lookupHeader", src["W5BHttp.hs"])
        self.assertIn("statusValid", src["W5BHttp.hs"])
        self.assertIn("foldCase", src["W5BCI.hs"])
        self.assertIn("ciEqual", src["W5BCI.hs"])
        self.assertIn("seedReport", src["W5BTop.hs"])
        # Base-only closure: no Hackage imports, no FFI.
        for name, text in src.items():
            self.assertNotIn("foreign import", text, name)
        joined = "\n".join(src.values())
        self.assertNotIn("Data.Text", joined)
        self.assertNotIn("Data.ByteString", joined)
        self.assertNotIn("Data.Aeson", joined)

    def test_expected_lines_cover_every_seed(self) -> None:
        self.assertEqual(len(probe.EXPECTED_WAVE5B_LINES), 3)
        for seed in probe.WAVE5B_SEEDS:
            self.assertTrue(
                any(f"w5b seed={seed}" in line
                    for line in probe.EXPECTED_WAVE5B_LINES),
                f"seed {seed} not covered")
        for line in probe.EXPECTED_WAVE5B_LINES:
            self.assertIn("sci-ok=", line)
            self.assertIn("net-ok=", line)
            self.assertIn("http-ok=", line)
            self.assertIn("ci-ok=", line)
            self.assertIn("trunc=REFUSED", line)
            self.assertIn("unclosed=REFUSED", line)
            self.assertIn("badshape=REFUSED", line)

    def test_validate_docs_marks_corrupt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            (d / "A.jstg.json").write_text('{"ok": true}',
                                           encoding="utf-8")
            (d / "B.jstg.json").write_text("{not json",
                                           encoding="utf-8")
            ok, bad = probe.live.validate_docs(d, ["A", "B", "Missing"])
            self.assertEqual(ok, ["A"])
            self.assertEqual(sorted(bad), ["B", "Missing"])


class PixelRollup(unittest.TestCase):
    def test_fail_and_skipped_taxonomy(self) -> None:
        failed = probe.wave5b_pixel_cells("fail")
        self.assertEqual(len(failed), 30)
        self.assertTrue(
            all(c["verdict"] == "fail-closed:wave5b-mismatch"
                for c in failed))
        skipped = probe.wave5b_pixel_cells("skipped")
        self.assertEqual(len(skipped), 30)
        self.assertTrue(
            all(c["verdict"] == "not-run:missing-toolchain"
                for c in skipped))

    def test_rollup_writes_json_and_markdown(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            record = {"status": "pass",
                      "native_stdout_sha256": "ab" * 32}
            paths = probe.write_wave5b_pixel_rollup(rep, record)
            payload = json.loads(
                Path(paths["pixel_json"]).read_text(encoding="utf-8"))
            self.assertEqual(payload["wave"], "5B")
            self.assertEqual(len(payload["cells"]), 30)
            self.assertEqual(payload["seeds"], ["7", "42", "2026"])
            md = Path(paths["markdown"]).read_text(encoding="utf-8")
            self.assertIn("Wave 5B", md)
            self.assertEqual(md.count("| pure |"), 30)

    def test_rollup_never_touches_committed_campaign(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            probe.write_wave5b_pixel_rollup(Path(tmp), {"status": "pass"})
            committed = (ROOT / "docs" / "reports"
                         / "pixel-matrix.json").read_text(encoding="utf-8")
            self.assertNotIn("wave5b-probe", committed)


if __name__ == "__main__":
    unittest.main()
