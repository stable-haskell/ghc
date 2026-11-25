# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Wave 41 A/B CompilerEpoch harness (PRD §8).

regression leg: historical ``opt-in`` entries (``iso-02b`` /
``iso-06-tmc`` / ``iso-07c``) with no recorded ``compiler_epoch`` surface
as ``stale-needs-reeval`` once their watched trigger epoch advances, and
the ``perf-history.json`` schema stays 100% backwards compatible
(``SCHEMA_VERSION == 1``, ``SCALE == "log10"``, pre-epoch entries load).

positive (+) leg: valid ``pending`` ``iso-w41-01..07`` registration
round-trips (general, boundary, and real-corpus shaped entries), a full
paired-``ABBA`` ``eval_history[]`` update lands with ``snapshots[]``
byte-identical, and ``--check-stale-ab`` reports a clean pass when the
recorded epochs match the current tree.

negative (-) leg: invalid verdicts, malformed ``compiler_epoch``
metadata, missing ``INV-TEST-004`` provenance in ``run_ab_reeval.py``,
mismatched per-cell source hashes, ``promote`` over crashed cells, and
any attempt to mutate ``snapshots[]`` all fail closed deterministically
(refusal with exit ``2``; the ledger is left untouched; corrupt or
adversarial inputs never misrender).
"""
from __future__ import annotations

import copy
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash
import run_ab_reeval as reeval

# Wave 41 toggles under test: single source of truth is
# scripts/run_ab_reeval.py (W41_TOGGLES / W41_NO_KILLSWITCH_REASON).
# These tests verify every toggle resolves to a gate actually implemented
# on master; docs/reports/flag-sprawl-registry.json is regenerated from
# the same live sources via scripts/audit_flag_sprawl.py --write, so the
# registry and this map must agree on all seven kill-switches.
def _w41_label(exp_id: str) -> str:
    return reeval.W41_TOGGLES[exp_id][0]


def _w41_sysprop(exp_id: str) -> str | None:
    prop = reeval.W41_TOGGLES[exp_id][1]
    if prop is None:
        return None
    assert prop.startswith("-D") and prop.endswith("=true"), prop
    return prop[2:-len("=true")]


def _w41_flag_text(exp_id: str) -> str:
    prop = reeval.W41_TOGGLES[exp_id][1]
    label = _w41_label(exp_id)
    if prop is None:
        return label
    return f"{prop} ({label})"


def _java_sources() -> list[Path]:
    """Non-test JVM sources: the ground truth for implemented gates."""
    roots = [ROOT / "jvm" / "compiler" / "src", ROOT / "jvm" / "rts" / "src"]
    out: list[Path] = []
    for root in roots:
        out.extend(
            p for p in root.rglob("*.java")
            if "/test/" not in p.as_posix()
        )
    assert out, "no JVM sources found under jvm/*/src"
    return out


def _property_reads() -> set[str]:
    """``ghcjvm.*`` keys wired to a live property read.

    A key counts only when its string literal sits on a line that also
    performs the read (``getProperty``/``getBoolean``) or declares the
    ``*_PROPERTY`` constant consumed by such a read — covering both
    direct reads (``Boolean.getBoolean("ghcjvm.lazySpillWindow")``) and
    constant-indirect reads (``System.getProperty(
    STINGY_SELECTOR_PEEK_PROPERTY, ...)``). Bare mentions in comments
    do not count.
    """
    reads: set[str] = set()
    for path in _java_sources():
        for line in path.read_text(encoding="utf-8").splitlines():
            if ("getProperty" not in line and "getBoolean" not in line
                    and "PROPERTY" not in line):
                continue
            start = 0
            while True:
                idx = line.find('"ghcjvm.', start)
                if idx == -1:
                    break
                end = line.find('"', idx + 1)
                if end == -1:
                    break
                reads.add(line[idx + 1:end])
                start = end + 1
    return reads

_HASHES = dash.canonical_source_hashes()
assert "collatz:default" in _HASHES, "suite manifest must pin collatz"
assert "fib:default" in _HASHES, "suite manifest must pin fib"
WARM_CELLS = ("collatz:default", "fib:default")


def _epoch(tag: str) -> dict[str, str]:
    """Fabricated CompilerEpoch with per-component ``tag`` digests."""
    return {
        component: f"{abs(hash((component, tag))) % 16**12:012x}"
        for component in dash.COMPILER_EPOCH_COMPONENTS
    }


def _minimal_snapshot() -> dict:
    return {
        "id": "s-epoch-fixture",
        "timestamp": "2026-11-25T00:00:00Z",
        "commit": "203c22355",
        "label": "epoch fixture",
        "suite_summary": {},
        "cells": {},
    }


def _history_file(tmp: Path, entries: list[dict]) -> Path:
    path = tmp / "perf-history.json"
    path.write_text(
        json.dumps(
            {
                "schema_version": 1,
                "scale": "log10",
                "snapshots": [_minimal_snapshot()],
                "ab_experiments": copy.deepcopy(entries),
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    # Fail-closed load: malformed entries must raise here, never ingest.
    dash.load_history(path)
    return path


def _warm_cell(benchmark: str, variant: str, runtime: str,
               ratio: float, blocks: int = 6) -> dict:
    native_ns = 1_000_000.0
    return {
        "benchmark": benchmark,
        "variant": variant,
        "mode": "warm-jit",
        "runtime": runtime,
        "blocks": blocks,
        "native_blocks": blocks,
        "jvm_blocks": blocks,
        "native_mean_ns": native_ns,
        "jvm_mean_ns": native_ns * ratio,
        "ratio": ratio,
        "classification": "paired",
    }


def _warm_payload(cells: list[dict], sha_map: dict[str, str]) -> dict:
    return {
        "cells": cells,
        "provenance": {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": dict(sha_map),
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        },
    }


def _nofib_record(name: str, ratio: float) -> dict:
    return {
        "benchmark": name,
        "status": "ok (byte-identical)",
        "ok": True,
        "ratio_jvm_native": ratio,
        "jvm_ms_median": 10.0 * ratio,
        "native_ms_median": 10.0,
    }


def _nofib_payload(records: list[dict], sha_map: dict[str, str]) -> dict:
    return {
        "results": records,
        "provenance": {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": dict(sha_map),
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        },
    }


def _write_json(tmp: Path, name: str, payload: dict) -> Path:
    target = tmp / name
    target.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return target


def _pending_w41_entry(exp_id: str, epoch: dict[str, str]) -> dict:
    return {
        "id": exp_id,
        "timestamp": "2026-11-25T00:00:00Z",
        "commit": "203c22355",
        "label": f"Wave 41 A/B {exp_id}",
        "verdict": "pending",
        "notes": "registered pending: awaiting first paired ABBA",
        "flag": _w41_flag_text(exp_id),
        "compiler_epoch": dict(epoch),
        "last_eval_commit": "203c22355",
        "staleness_state": "fresh",
        "reeval_triggers": ["codegen"],
        "suite_manifest_sha256": dash.canonical_manifest_hash(),
        "eval_history": [],
        "reconsider_when": f"Pending Wave 41 A/B {exp_id}.",
    }


def _legacy_opt_in_entry(exp_id: str, triggers: list[str]) -> dict:
    """Pre-epoch opt-in entry shaped like the historical ledger rows."""
    return {
        "id": exp_id,
        "timestamp": "2026-11-14T13:41:30Z",
        "commit": "5fa39064d",
        "label": f"historical {exp_id}",
        "verdict": "opt-in",
        "notes": "measured before CompilerEpoch tracking existed",
        "reconsider_when": "Reconsider after Wave 28-29 passes.",
        "reeval_triggers": list(triggers),
    }


class RegressionEpochTests(unittest.TestCase):
    """regression leg: historical staleness + schema backwards compatibility."""

    def test_historical_opt_in_entries_go_stale_when_trigger_advances(self) -> None:
        entries = [
            _legacy_opt_in_entry(
                "iso-02b-immediate-return-cont", ["jstg-opt", "codegen"]),
            _legacy_opt_in_entry(
                "iso-06-tmc", ["jstg-opt", "mstg-opt-general"]),
            _legacy_opt_in_entry(
                "iso-07c-generational-zgc",
                ["fusion-scalar-boxing-strip", "codegen"]),
        ]
        history = {"ab_experiments": entries}
        stale = dash.stale_ab_experiments(history, _epoch("wave40"))
        self.assertEqual(
            [item["id"] for item in stale],
            ["iso-02b-immediate-return-cont",
             "iso-06-tmc",
             "iso-07c-generational-zgc"],
        )
        for item in stale:
            self.assertEqual(item["staleness_state"], "stale-needs-reeval")
            self.assertEqual(item["verdict"], "opt-in")

    def test_schema_v1_stays_backwards_compatible(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = _history_file(
                Path(tmp),
                [_legacy_opt_in_entry("iso-02b-immediate-return-cont",
                                      ["codegen"])],
            )
            history = dash.load_history(path)
            self.assertEqual(history["schema_version"], 1)
            self.assertEqual(dash.SCHEMA_VERSION, 1)
            self.assertEqual(history["scale"], "log10")
            self.assertEqual(dash.SCALE, "log10")
            (entry,) = history["ab_experiments"]
            dash.validate_ab_epoch_metadata(entry)
            self.assertEqual(
                dash.ab_staleness_state(entry, _epoch("wave40")),
                "stale-needs-reeval",
            )

    def test_audit_a8_surfaces_stale_and_keeps_a7_intact(self) -> None:
        import audit_perf_dashboard as audit

        history = {
            "snapshots": [_minimal_snapshot()],
            "ab_experiments": [
                _legacy_opt_in_entry(
                    "iso-06-tmc", ["jstg-opt", "mstg-opt-general"]),
            ],
        }
        findings = audit.detect_stale_ab_experiments(history, _epoch("x"))
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["detector"], "A8")
        self.assertIn("iso-06-tmc", findings[0]["message"])
        self.assertIn("stale-needs-reeval", findings[0]["message"])
        # Detector A7 (INV-TEST-004 provenance) is intact and clean here.
        self.assertEqual(
            audit.detect_inv_test_004_provenance(history["snapshots"][0]),
            [],
        )
        # Pending entries are never stale: no measurement to expire.
        pending = _pending_w41_entry("iso-w41-01", _epoch("old"))
        self.assertEqual(
            audit.detect_stale_ab_experiments(
                {"ab_experiments": [pending]}, _epoch("new")), [])


def _reeval_fixture(
    tmp: Path, verdict: str = "pending", exp_id: str = "iso-w41-01",
) -> dict:
    """Temp history + paired ABBA campaign payloads with valid provenance."""
    if exp_id in reeval.W41_TOGGLES:
        entry = _pending_w41_entry(exp_id, _epoch("fixture"))
    else:
        entry = _legacy_opt_in_entry(exp_id, ["codegen"])
    entry["verdict"] = verdict
    history_path = _history_file(Path(tmp), [entry])
    sha_map = {cell: _HASHES[cell] for cell in WARM_CELLS}
    base_temurin = _write_json(
        Path(tmp), "base-temurin.json",
        _warm_payload(
            [_warm_cell("collatz", "default", "temurin", 12.0),
             _warm_cell("fib", "default", "temurin", 2.0)],
            sha_map,
        ),
    )
    exp_temurin = _write_json(
        Path(tmp), "exp-temurin.json",
        _warm_payload(
            [_warm_cell("collatz", "default", "temurin", 11.4),
             _warm_cell("fib", "default", "temurin", 2.0)],
            sha_map,
        ),
    )
    base_graal = _write_json(
        Path(tmp), "base-graal.json",
        _warm_payload(
            [_warm_cell("collatz", "default", "graalvm", 13.0),
             _warm_cell("fib", "default", "graalvm", 2.2)],
            sha_map,
        ),
    )
    exp_graal = _write_json(
        Path(tmp), "exp-graal.json",
        _warm_payload(
            [_warm_cell("collatz", "default", "graalvm", 12.5),
             _warm_cell("fib", "default", "graalvm", 2.2)],
            sha_map,
        ),
    )
    nofib_sha = {
        "boyer": "ab" * 32,
        "parser": "cd" * 32,
    }
    base_nofib = _write_json(
        Path(tmp), "base-nofib.json",
        _nofib_payload(
            [_nofib_record("boyer", 9.0), _nofib_record("parser", 8.0)],
            nofib_sha,
        ),
    )
    exp_nofib = _write_json(
        Path(tmp), "exp-nofib.json",
        _nofib_payload(
            [_nofib_record("boyer", 8.6), _nofib_record("parser", 8.0)],
            nofib_sha,
        ),
    )
    return {
        "history": history_path,
        "md": Path(tmp) / "dash.md",
        "html": Path(tmp) / "dash.html",
        "base_temurin": base_temurin,
        "exp_temurin": exp_temurin,
        "base_graal": base_graal,
        "exp_graal": exp_graal,
        "base_nofib": base_nofib,
        "exp_nofib": exp_nofib,
        "snapshots_before": json.loads(history_path.read_text(
            encoding="utf-8"))["snapshots"],
    }


def _reeval_args(
    fixture: dict, *extra: str, exp_id: str = "iso-w41-01",
) -> list[str]:
    return [
        "--history", str(fixture["history"]),
        "--md-out", str(fixture["md"]),
        "--html-out", str(fixture["html"]),
        "--reeval-ab", exp_id,
        "--verdict", "opt-in",
        "--eval-commit", "deadbee1",
        "--notes", "boundary re-evaluation at exactly 5 percent",
        "--base-temurin-warm", str(fixture["base_temurin"]),
        "--exp-temurin-warm", str(fixture["exp_temurin"]),
        "--base-graal-warm", str(fixture["base_graal"]),
        "--exp-graal-warm", str(fixture["exp_graal"]),
        "--base-temurin-nofib", str(fixture["base_nofib"]),
        "--exp-temurin-nofib", str(fixture["exp_nofib"]),
        *extra,
    ]


class PositiveRegistrationTests(unittest.TestCase):
    """positive (+) leg: valid registration, ABBA update, clean re-check."""

    def test_pending_w41_registration_round_trips(self) -> None:
        epoch = _epoch("registration")
        entries = [
            _pending_w41_entry(f"iso-w41-{i:02d}", epoch) for i in range(1, 8)
        ]
        with tempfile.TemporaryDirectory() as tmp:
            path = _history_file(Path(tmp), entries)
            history = dash.load_history(path)
            self.assertEqual(history["schema_version"], 1)
            by_id = {e["id"]: e for e in history["ab_experiments"]}
            self.assertEqual(len(by_id), 7)
            for i in range(1, 8):
                entry = by_id[f"iso-w41-{i:02d}"]
                self.assertEqual(entry["verdict"], "pending")
                dash.validate_ab_epoch_metadata(entry)
                self.assertEqual(
                    dash.ab_staleness_state(entry, epoch), "fresh")

    def test_check_stale_ab_clean_when_epochs_match(self) -> None:
        epoch = dash.compute_compiler_epoch()
        entries = [_pending_w41_entry("iso-w41-04", epoch)]
        with tempfile.TemporaryDirectory() as tmp:
            path = _history_file(Path(tmp), entries)
            self.assertEqual(
                dash.main(["--history", str(path), "--check-stale-ab"]), 0)
            self.assertEqual(reeval.main(["--history", str(path),
                                          "--list-stale"]), 0)
            self.assertEqual(
                dash.stale_ab_experiments(dash.load_history(path), epoch),
                [],
            )

    def test_abba_reeval_updates_history_not_snapshots(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            self.assertEqual(reeval.main(_reeval_args(fixture)), 0)
            history = dash.load_history(fixture["history"])
            # Longitudinal snapshots[] are byte-identical (M-07).
            self.assertEqual(
                history["snapshots"], fixture["snapshots_before"])
            (entry,) = [e for e in history["ab_experiments"]
                        if e["id"] == "iso-w41-01"]
            self.assertEqual(entry["verdict"], "opt-in")
            self.assertEqual(entry["last_eval_commit"], "deadbee1")
            self.assertEqual(entry["staleness_state"], "fresh")
            self.assertEqual(entry["compiler_epoch"],
                             dash.compute_compiler_epoch())
            self.assertEqual(
                entry["suite_manifest_sha256"],
                reeval.suite_manifest_rollup({
                    cell: _HASHES[cell] for cell in WARM_CELLS
                    } | {"boyer": "ab" * 32, "parser": "cd" * 32}),
            )
            # eval_history[] carries the migrated prior measurement plus the
            # fresh paired-ABBA evaluation (valid general + boundary corpus).
            self.assertEqual(len(entry["eval_history"]), 2)
            self.assertTrue(entry["eval_history"][0]["migrated_prior_measurement"])
            fresh = entry["eval_history"][1]
            self.assertEqual(fresh["verdict"], "opt-in")
            self.assertEqual(fresh["paired_cells"]["temurin_warm"], 2)
            self.assertEqual(fresh["paired_cells"]["graal_warm"], 2)
            self.assertEqual(entry["temurin_warm"]["paired"], 2)
            self.assertLess(entry["temurin_warm"]["pct_change"], 0)
            # Dashboards re-render with the new verdict badge.
            md = fixture["md"].read_text(encoding="utf-8")
            self.assertIn("iso-w41-01", md)
            self.assertIn("**OPT-IN**", md)
            html = fixture["html"].read_text(encoding="utf-8")
            self.assertIn("iso-w41-01", html)

    def test_dry_run_leaves_ledger_untouched(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            before = fixture["history"].read_bytes()
            self.assertEqual(
                reeval.main(_reeval_args(fixture, "--dry-run")), 0)
            self.assertEqual(fixture["history"].read_bytes(), before)
            self.assertFalse(fixture["md"].exists())
            self.assertFalse(fixture["html"].exists())

    def test_all_seven_wave41_toggles_recorded(self) -> None:
        # regression: the preflight found two wrong kill-switches
        # (hotCondyInfoCon0, boundedLazySpillWindow — neither ever read on
        # master) and four arms with no operable switch at all. All seven
        # wiring slices have since landed, so the exact operable map below
        # fails on any script that still records a None arm.
        self.assertEqual(
            reeval.W41_TOGGLES,
            {
                "iso-w41-01": ("-fstingy-selector-peek",
                               "-Dghcjvm.codegen.stingySelectorPeek=true"),
                "iso-w41-02": ("-funboxed-scalar-thunks",
                               "-Dghcjvm.codegen.unboxedPrimThunk=true"),
                "iso-w41-03": ("-fcondy-cross-module",
                               "-Dghcjvm.codegen.condyCrossModule=true"),
                "iso-w41-04": ("-flazy-spill-window",
                               "-Dghcjvm.lazySpillWindow=true"),
                "iso-w41-05": ("-fgrin-eval-devirt",
                               "-Dghcjvm.codegen.grinPointsToEvalDevirt=true"),
                "iso-w41-06": ("-fdemand-producer-clone",
                               "-Dghcjvm.codegen.demandProducerCloning=true"),
                "iso-w41-07": ("-foptimistic-eval-v2",
                               "-Dghcjvm.codegen.optimisticEvalV2=true"),
            },
        )

    def test_wired_sysprops_are_read_on_master(self) -> None:
        # positive (+): every treatment gate is literally read in
        # non-test JVM sources, so every B arm changes codegen/RTS.
        # No None arm may remain: all seven must be operable.
        reads = _property_reads()
        for i in range(1, 8):
            exp_id = f"iso-w41-{i:02d}"
            with self.subTest(exp_id=exp_id):
                prop = _w41_sysprop(exp_id)
                self.assertIsNotNone(
                    prop,
                    f"{exp_id} has no operable kill-switch on master",
                )
                assert prop is not None
                self.assertIn(
                    prop, reads,
                    f"{exp_id}: -D{prop} is never read on master; "
                    "the treatment arm would be baseline vs baseline",
                )

    def test_removed_phantom_sysprops_unread_on_master(self) -> None:
        # negative (-): the pre-preflight spellings are never *read* as
        # live gates on master. (They may still appear in comments, so
        # this asserts on getProperty/getBoolean reads, not raw
        # mentions.) The four newly wired gates
        # (unboxedPrimThunk/grinPointsToEvalDevirt/demandProducerCloning/
        # optimisticEvalV2) are live reads now and must NOT appear here.
        phantoms = (
            "ghcjvm.codegen.hotCondyInfoCon0",
            "ghcjvm.codegen.boundedLazySpillWindow",
        )
        reads = _property_reads()
        for phantom in phantoms:
            with self.subTest(prop=phantom):
                self.assertNotIn(phantom, reads)

    def test_no_nonoperable_arms_remain(self) -> None:
        # positive (+): every Wave 41 arm is operable on master, so no
        # entry may record a None kill-switch and the no-kill-switch
        # reason map must be empty. The fail-closed None path in
        # toggle_gate()/validate_flag_against_toggle() is still covered
        # by the bogus-flag refusal tests below.
        self.assertEqual(reeval.W41_NO_KILLSWITCH_REASON, {})
        self.assertEqual(
            {e for e in reeval.W41_TOGGLES
             if reeval.W41_TOGGLES[e][1] is None},
            set(),
        )
        for exp_id in sorted(reeval.W41_TOGGLES):
            with self.subTest(exp_id=exp_id):
                label, sysprop, reason = reeval.toggle_gate(exp_id)
                self.assertIsNotNone(sysprop)
                self.assertIsNone(reason)

    def test_stale_historical_entries_route_to_reeval(self) -> None:
        # positive (+): the three stale-needs-reeval entries use their
        # real ledger ids and re-evaluate end to end (general corpus).
        stale_ids = ("iso-02b-immediate-return-cont",
                     "iso-06-tmc", "iso-07c-generational-zgc")
        for exp_id in stale_ids:
            with self.subTest(exp_id=exp_id):
                with tempfile.TemporaryDirectory() as tmp:
                    fixture = _reeval_fixture(
                        Path(tmp), verdict="opt-in", exp_id=exp_id)
                    args = _reeval_args(fixture, exp_id=exp_id)
                    self.assertEqual(reeval.main(args), 0)
                    history = dash.load_history(fixture["history"])
                    (updated,) = [
                        e for e in history["ab_experiments"]
                        if e["id"] == exp_id
                    ]
                    self.assertEqual(updated["verdict"], "opt-in")
                    self.assertEqual(
                        updated["staleness_state"], "fresh")
                    self.assertIn("eval_history", updated)


class NegativeRefusalTests(unittest.TestCase):
    """negative (-) leg: corrupt/adversarial inputs fail closed, exit 2."""

    def test_invalid_verdict_refused(self) -> None:
        bad = _pending_w41_entry("iso-w41-01", _epoch("v"))
        bad["verdict"] = "maybe"
        with self.assertRaises(ValueError):
            dash.upsert_ab_experiment({"ab_experiments": []}, bad)
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "perf-history.json"
            path.write_text(
                json.dumps({
                    "schema_version": 1,
                    "scale": "log10",
                    "snapshots": [_minimal_snapshot()],
                    "ab_experiments": [bad],
                }),
                encoding="utf-8",
            )
            with self.assertRaises(ValueError):
                dash.load_history(path)

    def test_malformed_compiler_epoch_metadata_refused(self) -> None:
        base = _pending_w41_entry("iso-w41-02", _epoch("m"))
        malformed = [
            ("compiler_epoch", ["jstg-opt", "deadbeef"]),
            ("compiler_epoch", {"jstg-opt": "ZZZ-not-hex"}),
            ("compiler_epoch", {"jstg-opt": "short"}),
            ("staleness_state", "stale"),
            ("reeval_triggers", "codegen"),
            ("reeval_triggers", ["codegen", 42]),
            ("suite_manifest_sha256", "not-a-sha"),
            ("eval_history", [{"verdict": "maybe"}]),
            ("eval_history", ["not-an-object"]),
            ("flag", 42),
            ("last_eval_commit", 42),
        ]
        for key, value in malformed:
            with self.subTest(field=key, value=value):
                entry = dict(base)
                entry[key] = value
                with self.assertRaises(ValueError):
                    dash.upsert_ab_experiment({"ab_experiments": []}, entry)
                with self.assertRaises(ValueError):
                    dash.validate_ab_epoch_metadata(entry)

    def test_reeval_missing_provenance_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            stripped = json.loads(
                fixture["base_temurin"].read_text(encoding="utf-8"))
            stripped.pop("provenance", None)
            fixture["base_temurin"].write_text(
                json.dumps(stripped), encoding="utf-8")
            before = fixture["history"].read_bytes()
            self.assertEqual(reeval.main(_reeval_args(fixture)), 2)
            self.assertEqual(fixture["history"].read_bytes(), before)

    def test_reeval_mismatched_source_sha_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            tampered = json.loads(
                fixture["exp_temurin"].read_text(encoding="utf-8"))
            tampered["provenance"]["canonical_source_sha256"][
                "collatz:default"] = "00" * 32
            fixture["exp_temurin"].write_text(
                json.dumps(tampered), encoding="utf-8")
            before = fixture["history"].read_bytes()
            self.assertEqual(reeval.main(_reeval_args(fixture)), 2)
            self.assertEqual(fixture["history"].read_bytes(), before)

    def test_reeval_promote_with_crash_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            crashed = json.loads(
                fixture["exp_temurin"].read_text(encoding="utf-8"))
            for cell in crashed["cells"]:
                if (cell.get("benchmark"), cell.get("variant")) == (
                        "fib", "default"):
                    cell["classification"] = "blocked:adversarial-crash"
            fixture["exp_temurin"].write_text(
                json.dumps(crashed), encoding="utf-8")
            args = _reeval_args(fixture)
            args[args.index("--verdict") + 1] = "promote"
            before = fixture["history"].read_bytes()
            self.assertEqual(reeval.main(args), 2)
            self.assertEqual(fixture["history"].read_bytes(), before)

    def test_reeval_below_block_floor_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            thin = json.loads(
                fixture["base_graal"].read_text(encoding="utf-8"))
            for cell in thin["cells"]:
                cell["blocks"] = 2
                cell["native_blocks"] = 2
                cell["jvm_blocks"] = 2
            fixture["base_graal"].write_text(
                json.dumps(thin), encoding="utf-8")
            self.assertEqual(reeval.main(_reeval_args(fixture)), 2)

    def test_unknown_experiment_id_refused(self) -> None:
        # negative (-): an unregistered id exits 2 with the ledger
        # untouched (covers iso-w41-08+ typos and stale id variants
        # such as the bare "iso-02b" instead of the ledger's
        # "iso-02b-immediate-return-cont").
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            before = fixture["history"].read_bytes()
            for unknown in ("iso-w41-08", "iso-02b", "iso-99"):
                with self.subTest(unknown=unknown):
                    args = _reeval_args(fixture, "--dry-run",
                                        exp_id=unknown)
                    self.assertEqual(reeval.main(args), 2)
            self.assertEqual(fixture["history"].read_bytes(), before)

    def test_bogus_treatment_flag_refused(self) -> None:
        # negative (-): --flag claims that do not match the recorded
        # treatment gate exit 2 with the ledger untouched. The first
        # case is the exact pre-preflight bug (hotCondyInfoCon0 was
        # never read on master); the second claims a fabricated unknown
        # gate for a now-operable arm (wrong property for iso-w41-02).
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            before = fixture["history"].read_bytes()
            args = _reeval_args(
                fixture, "--dry-run", "--flag",
                "-Dghcjvm.codegen.hotCondyInfoCon0=true "
                "(-fcondy-cross-module)")
            self.assertEqual(reeval.main(args), 2)
            self.assertEqual(fixture["history"].read_bytes(), before)
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(
                Path(tmp), exp_id="iso-w41-02")
            before = fixture["history"].read_bytes()
            args = _reeval_args(
                fixture, "--dry-run",
                "--flag",
                "-Dghcjvm.codegen.hotCondyInfoCon0=true "
                "(-funboxed-scalar-thunks)", exp_id="iso-w41-02")
            self.assertEqual(reeval.main(args), 2)
            self.assertEqual(fixture["history"].read_bytes(), before)
        # Fabricated unknown gates are refused for every operable arm.
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(
                Path(tmp), exp_id="iso-w41-07")
            before = fixture["history"].read_bytes()
            args = _reeval_args(
                fixture, "--dry-run",
                "--flag",
                "-Dghcjvm.codegen.fabricatedGate=true "
                "(-foptimistic-eval-v2)", exp_id="iso-w41-07")
            self.assertEqual(reeval.main(args), 2)
            self.assertEqual(fixture["history"].read_bytes(), before)

    def test_recorded_treatment_flag_accepted(self) -> None:
        # positive (+): the recorded gate (plus the measurement-only
        # inner-timer marker) passes validation and dries clean.
        reeval.validate_flag_against_toggle(
            "iso-w41-02", "-Dghcjvm.codegen.unboxedPrimThunk=true "
            "(-funboxed-scalar-thunks)")
        reeval.validate_flag_against_toggle(
            "iso-w41-03", "-Dghcjvm.codegen.condyCrossModule=true "
            "(-fcondy-cross-module)")
        reeval.validate_flag_against_toggle(
            "iso-w41-04", "-Dghcjvm.lazySpillWindow=true "
            "-Dghcjvm.innerTimer=true (-flazy-spill-window)")
        reeval.validate_flag_against_toggle(
            "iso-w41-05", "-Dghcjvm.codegen.grinPointsToEvalDevirt=true "
            "(-fgrin-eval-devirt)")
        reeval.validate_flag_against_toggle(
            "iso-w41-06", "-Dghcjvm.codegen.demandProducerCloning=true "
            "(-fdemand-producer-clone)")
        reeval.validate_flag_against_toggle(
            "iso-w41-07", "-Dghcjvm.codegen.optimisticEvalV2=true "
            "(-foptimistic-eval-v2)")
        reeval.validate_flag_against_toggle("iso-06-tmc", "-Danything=true")
        # Historical non-Wave-41 entries carry their own flag text and
        # bypass the toggle map (no raise, no-op).
        self.assertIsNone(
            reeval.validate_flag_against_toggle("iso-w99-01", "-Dx=true"))
        with self.assertRaises(reeval.ReevalRefused):
            reeval.toggle_gate("iso-w99-01")

    def test_cross_leg_sha_disagreement_refused(self) -> None:
        # negative (-): Temurin and GraalVM legs claiming different
        # canonical sources for the same cell fail closed (cheating
        # config: the arms did not compile the same .hs).
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            graal = json.loads(
                fixture["exp_graal"].read_text(encoding="utf-8"))
            graal["provenance"]["canonical_source_sha256"][
                "collatz:default"] = "ee" * 32
            fixture["exp_graal"].write_text(
                json.dumps(graal), encoding="utf-8")
            before = fixture["history"].read_bytes()
            self.assertEqual(reeval.main(_reeval_args(fixture)), 2)
            self.assertEqual(fixture["history"].read_bytes(), before)

    def test_snapshot_mutation_guard_fires_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            fixture = _reeval_fixture(Path(tmp))
            history = dash.load_history(fixture["history"])
            fingerprint = reeval._snapshots_fingerprint(history)
            reeval.assert_no_snapshot_mutation(fingerprint, history)
            tampered = copy.deepcopy(history)
            tampered["snapshots"].append({
                "id": "evil-ab-snapshot",
                "timestamp": "2026-11-25T00:00:00Z",
                "commit": "deadbee1",
                "label": "adversarial longitudinal pollution",
                "suite_summary": {},
                "cells": {},
            })
            with self.assertRaises(reeval.ReevalRefused):
                reeval.assert_no_snapshot_mutation(fingerprint, tampered)

    def test_audit_a8_flags_malformed_epoch_metadata(self) -> None:
        import audit_perf_dashboard as audit

        bad = _pending_w41_entry("iso-w41-03", _epoch("bad"))
        bad["compiler_epoch"] = "jstg-opt=deadbeef"
        findings = audit.detect_stale_ab_experiments(
            {"ab_experiments": [bad]}, _epoch("x"))
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["detector"], "A8")
        self.assertIn("malformed", findings[0]["message"])
        # The hard load path refuses the same corrupt entry fail-closed.
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "perf-history.json"
            path.write_text(
                json.dumps({
                    "schema_version": 1,
                    "scale": "log10",
                    "snapshots": [_minimal_snapshot()],
                    "ab_experiments": [bad],
                }),
                encoding="utf-8",
            )
            with self.assertRaises(ValueError):
                dash.load_history(path)


if __name__ == "__main__":
    unittest.main()
