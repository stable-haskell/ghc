# SPDX-License-Identifier: Apache-2.0
"""Flagship-apps matrix tests: ``+`` / ``-`` / regression triad.

``+`` legs verify the live matrix: ``--check`` exits 0, all nine
apps are recorded with no failures, every oracle-compiled probe
(including the cabal stanza/solver kernel, the pandoc
CommonMark-to-HTML5 kernel, and the slice 3 ghcup download-plan,
simplex ratchet-state-machine, and cardano CBOR/ledger kernels)
passes byte-identical with SHA-256 source provenance, the Python
reference solver/renderer/planner/ratchet/ledger agrees
differentially, and every FFM trust pin verifies.

``-`` legs verify fail-closed behavior: corrupt FFM digests,
untrusted libraries, malformed digests, refused-profile linkage,
truncated/overlong frames, unsatisfiable/unknown-crate solver
inputs, caret upper-bound escapes, unescaped markup, malformed
versions/YAML, SHA conflicts, tampered payloads/frames, replayed/
gapped frames, non-canonical CBOR, double-spend and
conservation-violating ledger transitions, tampered or
missing probe source SHAs, mutated probe stdout, unknown apps, and
missing evidence are all refused deterministically.

Regression legs pin the CLI/schema contract (exit codes, document
keys, tool version, deterministic report bytes, pinned probe/app
identities and owners).
"""
from __future__ import annotations

import copy
import io
import json
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_apps_matrix as M


#: Module-level cache: one live matrix run per test-session process;
#: every leg works from a deepcopy so tests cannot pollute each other.
#: (``--check``/``--json``/default-print legs still run ``main`` live
#: to exercise the real CLI path.)
_DOC_CACHE: dict | None = None


def _fresh_status() -> dict:
    global _DOC_CACHE
    if _DOC_CACHE is None:
        doc, problems = M.collect_status()
        if problems:
            raise AssertionError(f"live matrix problems: {problems}")
        if M.validate_status(doc):
            raise AssertionError(
                f"live status invalid: {M.validate_status(doc)}")
        _DOC_CACHE = doc
    return copy.deepcopy(_DOC_CACHE)


class TestLiveMatrixPositive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.doc = _fresh_status()

    def test_check_exit_zero_and_writes_default_json(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "status.json"
            self.assertEqual(M.main(["--check", "--json", str(target)]), 0)
            doc = json.loads(target.read_text(encoding="utf-8"))
            self.assertEqual(M.validate_status(doc), [])

    def test_nine_apps_no_failures(self) -> None:
        names = [a["name"] for a in self.doc["apps"]]
        self.assertEqual(tuple(names), M.EXPECTED_APP_NAMES)
        self.assertEqual(self.doc["totals"]["apps_total"], 9)
        self.assertEqual(self.doc["totals"]["apps_failed"], 0)
        for app in self.doc["apps"]:
            self.assertIn(app["status"], ("probed-pass", "driver-evidence"))

    def test_live_probes_pass_byte_identical(self) -> None:
        self.assertEqual(self.doc["totals"]["probes_pass"], 10)
        self.assertEqual(self.doc["totals"]["probes_total"], 10)
        for rec in self.doc["probes"]:
            self.assertEqual(rec["verdict"], "pass", rec["probe"])
            self.assertEqual(rec["compile_rc"], 0, rec["probe"])
            self.assertEqual(rec["run_rc"], 0, rec["probe"])
            self.assertTrue(rec["stdout"], rec["probe"])

    def test_expected_probe_stdout_pinned(self) -> None:
        pinned = {pid: exp for pid, _o, _s, exp in M.PROBES}
        self.assertEqual(
            pinned["cabal-solver"],
            b"cabal-solver ok units=3 "
            b"plan=base-4.19.1.0,containers-0.6.5.1,text-2.0.2\n")
        self.assertEqual(
            pinned["pandoc-render"],
            b"pandoc-render ok blocks=4 htmlbytes=204\n")
        self.assertEqual(
            pinned["simplex-stm-queue"], b"stm-queue ok count=200 sum=20100\n")
        self.assertEqual(
            pinned["simplex-smp-frame"], b"smp-frame ok vectors=4 payload=287\n")
        self.assertEqual(
            pinned["cardano-cbor-frame"], b"cbor-frame ok vectors=5 payload=286\n")
        self.assertEqual(
            pinned["cardano-whnf"], b"whnf ok spine=50005000 caught=1\n")
        self.assertEqual(
            pinned["ghcup-plan"],
            b"ghcup-plan ok tools=3 "
            b"selected=ghc-9.14.1,cabal-install-3.17.0.0,hls-2.9.0.1 "
            b"shavectors=2 semver=5 yaml=4 refused=2\n")
        self.assertEqual(
            pinned["simplex-ratchet"],
            b"simplex-ratchet ok msgs=8 tag0=c86dffa87ffe40bb "
            b"tamper-refused=1 replay-refused=1\n")
        self.assertEqual(
            pinned["cardano-ledger"],
            b"cardano-ledger ok applied=1 utxos=1 lovelace=140 "
            b"cbor=9 refused=3\n")
        self.assertEqual(
            pinned["shellcheck-lint"].split(b"\n")[0],
            b"shellcheck-lint ok scripts=6 diagnostics=10 sc2086=2 "
            b"sc2006=1 sc2034=2 sc2164=1 syntax=4")
        self.assertEqual(len(json.loads(
            pinned["shellcheck-lint"].split(b"\n")[1].decode("utf-8"))), 10)

    def test_live_probe_apps_probed_pass_with_honest_blockers(self) -> None:
        by_name = {a["name"]: a for a in self.doc["apps"]}
        for name in ("cabal-install", "pandoc", "ghcup", "ShellCheck"):
            self.assertEqual(by_name[name]["kind"], "live-probe", name)
            self.assertEqual(by_name[name]["status"], "probed-pass", name)
            self.assertTrue(by_name[name]["blocker"], name)
        self.assertEqual(by_name["cabal-install"]["probes"], ["cabal-solver"])
        self.assertEqual(by_name["pandoc"]["probes"], ["pandoc-render"])
        self.assertEqual(by_name["ghcup"]["probes"], ["ghcup-plan"])
        self.assertEqual(by_name["ShellCheck"]["probes"], ["shellcheck-lint"])
        self.assertEqual(self.doc["totals"]["apps_probed_pass"], 6)
        self.assertEqual(self.doc["totals"]["apps_driver_evidence"], 3)

    def test_probe_source_provenance_pinned(self) -> None:
        live_sha = {pid: M.probe_source_sha(src)
                    for pid, _o, src, _e in M.PROBES}
        for rec in self.doc["probes"]:
            self.assertRegex(rec.get("source_sha256", ""),
                             r"^[0-9a-f]{64}$", rec["probe"])
            self.assertEqual(rec["source_sha256"],
                             live_sha[rec["probe"]], rec["probe"])

    def test_python_reference_differential_parity(self) -> None:
        plan = M.cabal_solve_plan()
        self.assertEqual(plan, [("base", "4.19.1.0"),
                               ("containers", "0.6.5.1"),
                               ("text", "2.0.2")])
        by_probe = {r["probe"]: r for r in self.doc["probes"]}
        rendered = ",".join(f"{p}-{v}" for p, v in plan)
        self.assertIn(rendered,
                      by_probe["cabal-solver"]["stdout"])
        html = M.pandoc_render_reference()
        self.assertEqual(html, M.PANDOC_EXPECTED_HTML)
        self.assertEqual(
            by_probe["pandoc-render"]["stdout"],
            f"pandoc-render ok blocks=4 htmlbytes={len(html)}\n")

    def test_ffm_pins_verify_both_owners(self) -> None:
        self.assertEqual(self.doc["totals"]["ffm_entries"], 10)
        by_owner = self.doc["ffm_boundary"]
        self.assertEqual(len(by_owner["simplex-chat"]), 5)
        self.assertEqual(len(by_owner["cardano-node"]), 5)
        for owner, rows in by_owner.items():
            for row in rows:
                self.assertIn(row["verdict"], M.ALLOWED_FFM_VERDICT,
                              f"{owner}/{row['library']}")
                self.assertRegex(row["sha_full"], r"^[0-9a-f]{64}$")

    def test_oracle_identity_recorded(self) -> None:
        self.assertTrue(self.doc["oracle"]["compiler"])
        self.assertIn("9.14", self.doc["oracle"]["version"])

    def test_frame_reference_roundtrip(self) -> None:
        for payload in (b"", b"hello", bytes(range(256))):
            self.assertEqual(M.smp_decode(M.smp_encode(payload)), payload)
        for tag, payload in ((0x40, b"vrf-proof"), (0x00, b""),
                             (0xFF, bytes(range(128)))):
            self.assertEqual(M.cbor_decode(M.cbor_encode(tag, payload)),
                             (tag, payload))


class TestMatrixNegative(unittest.TestCase):
    def test_corrupt_ffm_digest_refused(self) -> None:
        import eco_simplex_chat as SC

        bad = copy.deepcopy(SC.FFM_MANIFEST)
        for entry in bad:
            if entry["library"] == "crypton-c":
                entry["expected_sha256"] = "0" * 64
        refusals = SC.verify_ffm_hashes(bad, SC.trusted_pins())
        self.assertEqual(len(refusals), 1)
        self.assertIn("crypton-c", refusals[0])

    def test_untrusted_library_refused(self) -> None:
        import eco_cardano_node as CN

        extra = copy.deepcopy(CN.FFM_MANIFEST) + [{
            "library": "libfastbutevil",
            "used_by": ["cardano-crypto-class"],
            "channel": "system",
            "profile": "native-opt-in",
            "expected_sha256": "b" * 64,
            "note": "untrusted",
        }]
        refusals = CN.verify_ffm_hashes(extra, CN.trusted_pins())
        self.assertEqual(len(refusals), 1)
        self.assertIn("no trust pin", refusals[0])

    def test_malformed_digest_refused(self) -> None:
        import eco_simplex_chat as SC

        bad = copy.deepcopy(SC.FFM_MANIFEST)
        for entry in bad:
            if entry["library"] == "libsodium":
                entry["expected_sha256"] = "not-a-hash"
        refusals = SC.verify_ffm_hashes(bad, SC.trusted_pins())
        self.assertEqual(len(refusals), 1)
        self.assertIn("malformed", refusals[0])

    def test_refused_profile_linkage_refused(self) -> None:
        import eco_cardano_node as CN

        bad = copy.deepcopy(CN.FFM_MANIFEST)
        for entry in bad:
            if entry["library"] == "lmdb":
                entry["used_by"] = ["lmdb-simple"]
        refusals = CN.verify_ffm_hashes(bad, CN.trusted_pins())
        self.assertTrue(any("lmdb" in r for r in refusals))

    def test_truncated_smp_frame_refused(self) -> None:
        with self.assertRaises(M.FrameError) as ctx:
            M.smp_decode(b"\x00\x00")
        self.assertIn("truncated-header", str(ctx.exception))
        good = M.smp_encode(b"abc")
        with self.assertRaises(M.FrameError) as ctx2:
            M.smp_decode(good[:-1])
        self.assertIn("length-mismatch", str(ctx2.exception))

    def test_overlong_smp_frame_refused(self) -> None:
        with self.assertRaises(M.FrameError):
            M.smp_decode(M.smp_encode(b"abc") + b"trailing")

    def test_truncated_cbor_frame_refused(self) -> None:
        with self.assertRaises(M.FrameError) as ctx:
            M.cbor_decode(b"\x40\x00\x00")
        self.assertIn("truncated-header", str(ctx.exception))
        good = M.cbor_encode(0x40, b"payload")
        with self.assertRaises(M.FrameError):
            M.cbor_decode(good + b"overlong")

    def test_cbor_tag_out_of_range_refused(self) -> None:
        with self.assertRaises(M.FrameError):
            M.cbor_encode(256, b"x")
        with self.assertRaises(M.FrameError):
            M.cbor_encode(-1, b"x")

    def test_cabal_unsatisfiable_constraint_refused(self) -> None:
        with self.assertRaises(M.FrameError) as ctx:
            M.cabal_solve_plan(
                deps=[("base", ">=99 && <100")])
        self.assertIn("unsatisfiable", str(ctx.exception))

    def test_cabal_caret_upper_bound_refused(self) -> None:
        self.assertFalse(M.cabal_atom_satisfies("0.7", "^>=0.6.5.1"))
        self.assertTrue(M.cabal_atom_satisfies("0.6.5.1", "^>=0.6.5.1"))
        self.assertTrue(M.cabal_atom_satisfies("0.6.9", "^>=0.6.5.1"))
        plan = M.cabal_solve_plan()
        self.assertEqual(dict(plan)["containers"], "0.6.5.1")

    def test_cabal_unknown_package_refused(self) -> None:
        with self.assertRaises(M.FrameError) as ctx:
            M.cabal_solve_plan(deps=[("no-such-pkg", ">=1")])
        self.assertIn("unknown-package", str(ctx.exception))

    def test_pandoc_escape_neutralizes_markup(self) -> None:
        self.assertEqual(M.pandoc_escape_html("<b>&\"x\"</b>"),
                         "&lt;b&gt;&amp;&quot;x&quot;&lt;/b&gt;")
        self.assertNotIn("<script>",
                         M.pandoc_escape_html("<script>alert(1)</script>"))

    def test_tampered_source_sha_refused_by_validator(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        for rec in tampered["probes"]:
            if rec["probe"] == "cabal-solver":
                rec["source_sha256"] = "0" * 64
        problems = M.validate_status(tampered)
        self.assertTrue(any("source_sha256 mismatch" in p for p in problems),
                        f"unexpectedly clean: {problems}")

    def test_missing_source_sha_refused_by_validator(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        for rec in tampered["probes"]:
            if rec["probe"] == "pandoc-render":
                del rec["source_sha256"]
        problems = M.validate_status(tampered)
        self.assertTrue(any("bad source_sha256" in p for p in problems),
                        f"unexpectedly clean: {problems}")

    def test_mutated_stdout_rejected(self) -> None:
        self.assertFalse(M.compare_stdout(b"stm-queue ok count=200 sum=20100\n",
                                          b"stm-queue ok count=200 sum=20101\n"))
        self.assertFalse(M.compare_stdout(b"", b""))
        self.assertFalse(M.compare_stdout(b"whnf ok spine=50005000 caught=1\n",
                                          b""))

    def test_unknown_app_refused_by_validator(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        tampered["apps"] = tampered["apps"][:8]
        problems = M.validate_status(tampered)
        self.assertTrue(any("app names" in p for p in problems),
                        f"unexpectedly clean: {problems}")

    def test_missing_evidence_refused(self) -> None:
        app = {"name": "demo-app",
               "evidence": [["docs/reports/no-such-file.md", "pin"]]}
        self.assertTrue(any("missing evidence" in p
                            for p in M.check_evidence(app)))

    def test_bad_digest_row_refused_by_validator(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        tampered["ffm_boundary"]["simplex-chat"][0]["sha_full"] = "zzz"
        problems = M.validate_status(tampered)
        self.assertTrue(any("bad digest" in p for p in problems),
                        f"unexpectedly clean: {problems}")


class TestMatrixCliSchemaRegression(unittest.TestCase):
    def test_schema_keys(self) -> None:
        doc = _fresh_status()
        for key in ("schema", "tool", "tool_version", "compat", "oracle",
                    "apps", "probes", "ffm_boundary", "totals"):
            self.assertIn(key, doc)
        self.assertEqual(doc["schema"], 1)
        self.assertEqual(doc["tool"], "run_flagship_apps_matrix.py")
        self.assertEqual(doc["tool_version"], "1.3")
        for key in ("ghc_source", "ghc_source_profile", "jstg_abi",
                    "rts_abi", "jvm", "jvm_version", "machine",
                    "machine_model", "profiles"):
            self.assertTrue(doc["compat"][key], f"compat:{key}")

    def test_probe_and_app_identities_pinned(self) -> None:
        self.assertEqual(tuple(pid for pid, _o, _s, _e in M.PROBES),
                         M.EXPECTED_PROBE_IDS)
        self.assertEqual(M.EXPECTED_PROBE_IDS,
                         ("cabal-solver", "pandoc-render",
                          "simplex-stm-queue", "simplex-smp-frame",
                          "simplex-ratchet",
                          "cardano-cbor-frame", "cardano-whnf",
                          "cardano-ledger", "ghcup-plan", "shellcheck-lint"))
        self.assertEqual(tuple(a["name"] for a in M.APPS),
                         M.EXPECTED_APP_NAMES)

    def test_stale_tool_version_refused(self) -> None:
        doc = _fresh_status()
        tampered = copy.deepcopy(doc)
        tampered["tool_version"] = "1.1"
        problems = M.validate_status(tampered)
        self.assertTrue(any("tool_version" in p for p in problems),
                        f"unexpectedly clean: {problems}")

    def test_live_probe_owners_pinned(self) -> None:
        owners = {pid: owner for pid, owner, _s, _e in M.PROBES}
        self.assertEqual(owners["cabal-solver"], "cabal-install")
        self.assertEqual(owners["pandoc-render"], "pandoc")

    def test_report_deterministic(self) -> None:
        doc = _fresh_status()
        first = M.render_report(doc)
        second = M.render_report(_fresh_status())
        digest = M.status_digest(doc)
        self.assertIn(digest, first)
        self.assertRegex(digest, r"^[0-9a-f]{64}$")
        self.assertIn("Totals:", first)
        lines1 = [ln for ln in first.splitlines() if "digest" not in ln]
        lines2 = [ln for ln in second.splitlines() if "digest" not in ln]
        self.assertEqual(lines1, lines2)

    def test_stdout_json_report_files(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            json_path = str(Path(tmp) / "status.json")
            report_path = str(Path(tmp) / "REPORT.md")
            rc = M.main(["--check", "--json", json_path,
                         "--report", report_path])
            self.assertEqual(rc, 0)
            doc = json.loads(Path(json_path).read_text(encoding="utf-8"))
            self.assertEqual(doc["tool"], "run_flagship_apps_matrix.py")
            self.assertIn("Totals:", Path(report_path).read_text(
                encoding="utf-8"))

    def test_default_prints_report(self) -> None:
        buf = io.StringIO()
        with redirect_stdout(buf):
            self.assertEqual(M.main([]), 0)
        self.assertIn("FLAGSHIP-APPS-MATRIX", buf.getvalue())

    def test_json_without_check_is_usage_error(self) -> None:
        self.assertEqual(M.main(["--json", "/tmp/nope-flagship.json"]), 2)


if __name__ == "__main__":
    unittest.main()
