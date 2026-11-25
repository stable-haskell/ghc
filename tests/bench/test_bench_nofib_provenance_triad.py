# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for bench/NoFib canonical `.hs` provenance + canary.

regression leg: campaign payloads built with the new
``build_bench_provenance`` / ``build_nofib_provenance`` helpers (which
previously emitted no ``canonical-hs-pipeline`` claim at all, so
``run_ab_reeval`` refused every bench/NoFib JSON fail-closed -- the
repro of this work order's defect) now pass
``check_warm_provenance`` and ``check_nofib_provenance`` end-to-end
against real ``benchmarks/suite`` `.hs` files, while legacy
provenance-free payloads are still refused.

positive (+) leg: the 2-seed canary helpers return True for valid
general and boundary inputs (two distinct numeric argv producing
distinct outputs with ``jvm == native`` on both seeds), and
``canonical_source_sha256`` matches ``perf_dashboard`` exactly across
multi-variant cells (``tail-sum:int64``, ``higher-order-pap:fusion``)
and the real committed corpus.

negative (-) leg: the canary returns False (and ``run_ab_reeval``
refuses ingest) for corrupt/adversarial inputs -- a prebaked fake
binary with identical output on both seeds, ``jvm != native`` on
either seed, a single seed, failing runners, ``stdout_byte_identical``
False after a genuine oracle mismatch, a tampered `.hs` SHA-256, and
malformed claims -- all fail closed deterministically.
"""
from __future__ import annotations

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
import run_native_vs_jvm_bench as bench
import run_nofib as nofib


def _warm_cell(benchmark: str, variant: str, ratio: float,
               runtime: str = "temurin", blocks: int = 5) -> dict:
    return {
        "benchmark": benchmark, "variant": variant, "mode": "warm-jit",
        "runtime": runtime, "opt_level": "O1",
        "blocks": blocks, "native_blocks": blocks, "jvm_blocks": blocks,
        "native_mean_ns": 1.0e6, "jvm_mean_ns": 1.0e6 * ratio,
        "ratio": ratio, "classification": "regression",
    }


def _write_payload(tmp: Path, name: str, payload: dict) -> Path:
    target = tmp / name
    target.write_text(json.dumps(payload), encoding="utf-8")
    return target


def _map_runner(mapping: dict[tuple[str, ...], bytes | None]):
    def run(suffix: list[str]) -> bytes | None:
        return mapping.get(tuple(suffix))
    return run


class RegressionProvenanceTests(unittest.TestCase):
    """regression leg: helper-built claims now ingest; legacy refused."""

    def test_bench_helper_payload_passes_reeval_end_to_end(self) -> None:
        hashes = dash.canonical_source_hashes()
        specs = [
            {"id": "tail-sum", "variant": "int64"},
            {"id": "higher-order-pap", "variant": "fusion"},
        ]
        for spec in specs:
            key = f"{spec['id']}:{spec['variant']}"
            self.assertIn(key, hashes,
                          msg=f"real suite sources must resolve {key}")
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            base_cells = [_warm_cell("tail-sum", "int64", 1.5),
                          _warm_cell("higher-order-pap", "fusion", 0.8)]
            exp_cells = [_warm_cell("tail-sum", "int64", 1.2),
                         _warm_cell("higher-order-pap", "fusion", 0.9)]
            base_prov = bench.build_bench_provenance(
                specs, oracle_mismatches=0, canary_passed=True)
            exp_prov = bench.build_bench_provenance(
                specs, oracle_mismatches=0, canary_passed=True)
            base_path = _write_payload(
                tmp_path, "base.json",
                {"provenance": base_prov, "cells": base_cells})
            exp_path = _write_payload(
                tmp_path, "exp.json",
                {"provenance": exp_prov, "cells": exp_cells})
            claims = reeval.check_warm_provenance(
                base_path, exp_path, "temurin")
            self.assertEqual(claims, {
                "tail-sum:int64": hashes["tail-sum:int64"],
                "higher-order-pap:fusion":
                    hashes["higher-order-pap:fusion"],
            })
            # The exact repro of the defect: provenance-free payloads
            # (what the runners emitted before this slice) are refused.
            legacy_base = _write_payload(
                tmp_path, "legacy-base.json", {"cells": base_cells})
            legacy_exp = _write_payload(
                tmp_path, "legacy-exp.json", {"cells": exp_cells})
            with self.assertRaises(reeval.ReevalRefused):
                reeval.check_warm_provenance(
                    legacy_base, legacy_exp, "temurin")

    def test_nofib_helper_payload_passes_reeval_end_to_end(self) -> None:
        manifest = json.loads(
            (ROOT / "benchmarks" / "suite" / "manifest.json")
            .read_text(encoding="utf-8"))
        staged = []
        for family in manifest["families"][:2]:
            spec = json.loads(
                (ROOT / "benchmarks" / "suite" / family["path"]
                 / "bench.json").read_text(encoding="utf-8"))
            source = (ROOT / "benchmarks" / "suite" / family["path"]
                      / spec.get("source", "Main.hs"))
            staged.append(source.read_bytes())
        self.assertEqual(len(staged), 2)
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            work = tmp_path / "work"
            names = [("tak", "imaginary"), ("rfib", "spectral")]
            records = []
            for (name, category), content in zip(names, staged):
                stage = work / category / name / "stage"
                stage.mkdir(parents=True, exist_ok=True)
                (stage / "Main.hs").write_bytes(content)
                records.append({
                    "benchmark": name, "category": category,
                    "ok": True, "status": "ok (byte-identical)",
                    "byte_identical": True, "ratio_jvm_native": 1.5,
                })
            prov = nofib.build_nofib_provenance(
                records, work_root=work, canary_passed=True)
            ok, reason = dash.verify_nofib_provenance(prov)
            self.assertTrue(ok, msg=reason)
            by_name = {name: category for name, category in names}
            for name in by_name:
                stage = (work / by_name[name]
                         / name.replace("/", "_") / "stage")
                self.assertEqual(
                    prov["canonical_source_sha256"][name],
                    nofib.hash_nofib_staged_sources(stage),
                )
            exp_records = [dict(record, ratio_jvm_native=2.0)
                           for record in records]
            base_path = _write_payload(
                tmp_path, "base.json",
                {"provenance": prov, "results": records})
            exp_path = _write_payload(
                tmp_path, "exp.json",
                {"provenance": dict(prov), "results": exp_records})
            claims = reeval.check_nofib_provenance(base_path, exp_path)
            self.assertEqual(claims, prov["canonical_source_sha256"])
            legacy_base = _write_payload(
                tmp_path, "legacy-base.json", {"results": records})
            legacy_exp = _write_payload(
                tmp_path, "legacy-exp.json", {"results": exp_records})
            with self.assertRaises(reeval.ReevalRefused):
                reeval.check_nofib_provenance(legacy_base, legacy_exp)


class PositiveCanaryTests(unittest.TestCase):
    """positive (+) leg: genuine outputs pass; hashes match exactly."""

    def test_two_seed_canary_passes_on_genuine_outputs(self) -> None:
        # Valid general input: two distinct numeric argv with distinct,
        # agreeing outputs on both seeds (tak-style primary/alternate).
        seed_argvs = [["6", "4", "2"], ["6", "4", "3"]]
        native = {("6", "4", "2"): b"result 26\n",
                  ("6", "4", "3"): b"result 30\n"}
        target = dict(native)
        for module in (bench, nofib):
            with self.subTest(module=module.__name__):
                self.assertTrue(module.verify_two_seed_canary(
                    _map_runner(native), _map_runner(target), seed_argvs))
        # Boundary: single-element argv pairs (rfib-style).
        tiny_native = {("10",): b"55\n", ("11",): b"89\n"}
        self.assertTrue(nofib.verify_two_seed_canary(
            _map_runner(tiny_native), _map_runner(dict(tiny_native)),
            [["10"], ["11"]]))
        self.assertTrue(bench.verify_two_seed_canary(
            _map_runner({("--seed=1",): b"out seed=1\n",
                         ("--seed=2",): b"out seed=2\n"}),
            _map_runner({("--seed=1",): b"out seed=1\n",
                         ("--seed=2",): b"out seed=2\n"}),
            [["--seed=1"], ["--seed=2"]]))
        # Numeric alternate-arg derivation (tak / rfib boundary shapes):
        # the alternate seed decrements the last value so the canary
        # runs strictly cheaper than the primary seed (``2 -> 1``,
        # ``10 -> 9``); a trailing ``<= 1`` increments instead.
        self.assertEqual(nofib._canary_alternate_args(["6", "4", "2"]),
                         ["6", "4", "1"])
        self.assertEqual(nofib._canary_alternate_args(["10"]), ["9"])
        self.assertEqual(nofib._canary_alternate_args(["-3"]), ["-2"])

    def test_canonical_hashes_match_dashboard_across_variants(self) -> None:
        hashes = dash.canonical_source_hashes()
        self.assertIn("tail-sum:int64", hashes)
        self.assertIn("higher-order-pap:fusion", hashes)
        manifest = json.loads(
            (ROOT / "benchmarks" / "suite" / "manifest.json")
            .read_text(encoding="utf-8"))
        specs = [{"id": family["id"], "variant": variant}
                 for family in manifest["families"]
                 for variant in family.get("variants", ["default"])]
        prov = bench.build_bench_provenance(
            specs, oracle_mismatches=0, canary_passed=True)
        self.assertEqual(prov["provenance_mode"], "canonical-hs-pipeline")
        self.assertTrue(prov["same_argv"])
        self.assertTrue(prov["stdout_byte_identical"])
        self.assertTrue(prov["seeded_canary_passed"])
        # Every emitted cell hash is byte-identical to the dashboard's
        # real-corpus computation (100% match, no skew).
        for key, sha in prov["canonical_source_sha256"].items():
            self.assertEqual(sha, hashes[key], msg=key)
        # Multi-variant families resolve every variant to the committed
        # family source.
        for key in ("tail-sum:int64", "tail-sum:integer-tail",
                    "higher-order-pap:opaque-pap",
                    "higher-order-pap:fusion"):
            self.assertIn(key, prov["canonical_source_sha256"])
        self.assertEqual(
            prov["canonical_source_sha256"]["tail-sum:int64"],
            prov["canonical_source_sha256"]["tail-sum:integer-tail"])
        # Boundary: unresolvable families are skipped, never fabricated.
        bounded = bench.build_bench_provenance(
            specs + [{"id": "no-such-family", "variant": "default"}],
            oracle_mismatches=0, canary_passed=True)
        self.assertNotIn("no-such-family:default",
                         bounded["canonical_source_sha256"])
        # Boundary: zero selected cells can never claim byte-identity.
        empty = bench.build_bench_provenance(
            [], oracle_mismatches=0, canary_passed=True)
        self.assertFalse(empty["stdout_byte_identical"])


class NegativeRefusalTests(unittest.TestCase):
    """negative (-) leg: cheats and corrupt claims fail closed."""

    def test_two_seed_canary_refuses_cheats(self) -> None:
        seeds = [["6", "4", "2"], ["6", "4", "3"]]
        for module in (bench, nofib):
            with self.subTest(module=module.__name__):
                canary = module.verify_two_seed_canary
                # Prebaked fake binary: identical output on both seeds.
                constant = {tuple(seeds[0]): b"prebaked\n",
                            tuple(seeds[1]): b"prebaked\n"}
                self.assertFalse(canary(
                    _map_runner(constant), _map_runner(dict(constant)),
                    seeds))
                # jvm != native on the first seed.
                native = {tuple(seeds[0]): b"a\n", tuple(seeds[1]): b"b\n"}
                drift_first = {tuple(seeds[0]): b"CHEAT\n",
                               tuple(seeds[1]): b"b\n"}
                self.assertFalse(canary(
                    _map_runner(native), _map_runner(drift_first), seeds))
                # jvm != native on the second seed.
                drift_second = {tuple(seeds[0]): b"a\n",
                                tuple(seeds[1]): b"CHEAT\n"}
                self.assertFalse(canary(
                    _map_runner(native), _map_runner(drift_second), seeds))
                # A single seed can never prove seed-sensitivity.
                single = {tuple(seeds[0]): b"a\n"}
                self.assertFalse(canary(
                    _map_runner(single), _map_runner(dict(single)),
                    [seeds[0]]))
                # Duplicate argv is a single distinct input, not two.
                self.assertFalse(canary(
                    _map_runner(native), _map_runner(native),
                    [seeds[0], list(seeds[0])]))
                # Failing runners fail closed (raise / None / missing).
                def _boom(_suffix: list[str]) -> bytes | None:
                    raise RuntimeError("launch exploded")
                good = _map_runner(native)
                self.assertFalse(canary(_boom, good, seeds))
                self.assertFalse(canary(good, _boom, seeds))
                self.assertFalse(canary(
                    _map_runner({}), _map_runner({}), seeds))
        # Ineligible alternate argv shapes are refused deterministically.
        for bad in ([], ["--foo"], ["10", "fast"], ["1.5"], ["0x10"]):
            self.assertIsNone(nofib._canary_alternate_args(bad), msg=bad)

    def test_reeval_refuses_failed_bench_evidence(self) -> None:
        specs = [{"id": "tail-sum", "variant": "int64"}]
        cells = [_warm_cell("tail-sum", "int64", 1.5)]
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            # Genuine oracle mismatch: stdout is not byte-identical.
            mismatched = bench.build_bench_provenance(
                specs, oracle_mismatches=1, canary_passed=True)
            self.assertFalse(mismatched["stdout_byte_identical"])
            mismatch_base = _write_payload(
                tmp_path, "mismatch-base.json",
                {"provenance": mismatched, "cells": cells})
            mismatch_exp = _write_payload(
                tmp_path, "mismatch-exp.json",
                {"provenance": dict(mismatched), "cells": cells})
            with self.assertRaises(reeval.ReevalRefused):
                reeval.check_warm_provenance(
                    mismatch_base, mismatch_exp, "temurin")
            # Failed canary is refused even with clean oracles.
            no_canary = bench.build_bench_provenance(
                specs, oracle_mismatches=0, canary_passed=False)
            no_canary_base = _write_payload(
                tmp_path, "nocanary-base.json",
                {"provenance": no_canary, "cells": cells})
            no_canary_exp = _write_payload(
                tmp_path, "nocanary-exp.json",
                {"provenance": dict(no_canary), "cells": cells})
            with self.assertRaises(reeval.ReevalRefused):
                reeval.check_warm_provenance(
                    no_canary_base, no_canary_exp, "temurin")
            # Tampered `.hs` SHA-256 (flipped hex digit) mismatches the
            # committed sources and is refused.
            good = bench.build_bench_provenance(
                specs, oracle_mismatches=0, canary_passed=True)
            tampered = json.loads(json.dumps(good))
            real_sha = tampered["canonical_source_sha256"]["tail-sum:int64"]
            flip = "0" if real_sha[-1] != "0" else "1"
            tampered["canonical_source_sha256"]["tail-sum:int64"] = (
                real_sha[:-1] + flip)
            ok, reason = dash.verify_nonjvm_provenance(
                tampered, ["tail-sum:int64"])
            self.assertFalse(ok)
            self.assertIn("INV-TEST-004", reason)
            tamper_base = _write_payload(
                tmp_path, "tamper-base.json",
                {"provenance": tampered, "cells": cells})
            tamper_exp = _write_payload(
                tmp_path, "tamper-exp.json",
                {"provenance": json.loads(json.dumps(tampered)),
                 "cells": cells})
            with self.assertRaises(reeval.ReevalRefused):
                reeval.check_warm_provenance(
                    tamper_base, tamper_exp, "temurin")

    def test_tampered_hs_source_yields_mismatched_claim(self) -> None:
        # A modified `.hs` under an otherwise identical suite layout
        # produces a different claim hash, which verification against
        # the committed sources refuses (genuine tamper detection).
        real_spec = json.loads(
            (ROOT / "benchmarks" / "suite" / "tier1" / "tail-sum"
             / "bench.json").read_text(encoding="utf-8"))
        real_main = (ROOT / "benchmarks" / "suite" / "tier1" / "tail-sum"
                     / real_spec.get("source", "Main.hs")).read_bytes()
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            fam_dir = tmp_path / "tier1" / "tail-sum"
            fam_dir.mkdir(parents=True)
            (tmp_path / "manifest.json").write_text(
                json.dumps({"families": [
                    {"id": "tail-sum", "path": "tier1/tail-sum"}]}),
                encoding="utf-8")
            (fam_dir / "bench.json").write_text(
                json.dumps(real_spec), encoding="utf-8")
            (fam_dir / real_spec.get("source", "Main.hs")).write_bytes(
                real_main + b"\n-- tampered: extra definition\n")
            tampered = bench.build_bench_provenance(
                [{"id": "tail-sum", "variant": "int64"}],
                oracle_mismatches=0, canary_passed=True,
                suite_root=tmp_path,
                manifest_path=tmp_path / "manifest.json")
            claimed = tampered["canonical_source_sha256"]["tail-sum:int64"]
            self.assertNotEqual(
                claimed, dash.canonical_source_hashes()["tail-sum:int64"])
            ok, reason = dash.verify_nonjvm_provenance(
                tampered, ["tail-sum:int64"])
            self.assertFalse(ok, msg=reason)

    def test_reeval_refuses_failed_nofib_evidence(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            for arm, content in (("base", b"module Main where\nmain = print 1\n"),
                                 ("exp", b"module Main where\nmain = print 1\n")):
                stage = tmp_path / arm / "imaginary" / "tak" / "stage"
                stage.mkdir(parents=True, exist_ok=True)
                (stage / "Main.hs").write_bytes(content)
            ok_record = {
                "benchmark": "tak", "category": "imaginary",
                "ok": True, "status": "ok (byte-identical)",
                "byte_identical": True, "ratio_jvm_native": 1.5,
            }
            bad_record = {
                "benchmark": "tak", "category": "imaginary",
                "ok": False, "status": "blocked: stdout-mismatch",
                "byte_identical": False, "ratio_jvm_native": None,
                "blocker": "stdout-mismatch:jvm:fork=0",
            }
            # A stdout mismatch anywhere vetoes the campaign claim.
            prov = nofib.build_nofib_provenance(
                [ok_record, bad_record],
                work_root=tmp_path / "base", canary_passed=True)
            self.assertFalse(prov["stdout_byte_identical"])
            mismatch_base = _write_payload(
                tmp_path, "mismatch-base.json",
                {"provenance": prov, "results": [ok_record, bad_record]})
            mismatch_exp = _write_payload(
                tmp_path, "mismatch-exp.json",
                {"provenance": dict(prov), "results": [ok_record]})
            with self.assertRaises(reeval.ReevalRefused):
                reeval.check_nofib_provenance(mismatch_base, mismatch_exp)
            # Divergent staged sources between arms disagree and refuse.
            (tmp_path / "exp" / "imaginary" / "tak" / "stage"
             / "Main.hs").write_bytes(
                 b"module Main where\nmain = print 2\n")
            base_prov = nofib.build_nofib_provenance(
                [ok_record], work_root=tmp_path / "base",
                canary_passed=True)
            exp_prov = nofib.build_nofib_provenance(
                [ok_record], work_root=tmp_path / "exp",
                canary_passed=True)
            self.assertNotEqual(
                base_prov["canonical_source_sha256"],
                exp_prov["canonical_source_sha256"])
            drift_base = _write_payload(
                tmp_path, "drift-base.json",
                {"provenance": base_prov, "results": [ok_record]})
            drift_exp = _write_payload(
                tmp_path, "drift-exp.json",
                {"provenance": exp_prov, "results": [ok_record]})
            with self.assertRaises(reeval.ReevalRefused):
                reeval.check_nofib_provenance(drift_base, drift_exp)


class CanarySpeedArgsTriadTests(unittest.TestCase):
    """INV-QUAL-007 triad for the canary ``[*args, *prog_args]`` fix.

    Defect: the NoFib 2-seed canary passed ``prog_args`` (``PROG_ARGS``,
    ``[]`` for ``tak``/``bernouilli``/``rfib``) to
    ``_canary_alternate_args`` instead of the combined runtime CLI argv
    ``[*args, *prog_args]`` (``args`` from ``FAST_OPTS``/``NORM_OPTS``/
    ``SLOW_OPTS``), so ``_canary_alternate_args([])`` returned ``None``
    and real benchmark runs reported ``seeded_canary_passed: False``.
    The fix derives ``effective_cli_args = [*args, *prog_args]`` for
    both the alternate derivation and the seed launch (whose tail is
    exactly the seed argv -- never ``[*args, *seed_argv]``), and the
    alternate seed decrements the trailing value so it runs strictly
    cheaper than the primary seed.
    """

    def _wiring_source(self) -> str:
        return (ROOT / "scripts" / "run_nofib.py").read_text(
            encoding="utf-8")

    def test_regression_speed_args_form_the_canary_seed(self) -> None:
        # regression leg: the exact pre-fix failure shape. Upstream
        # ``imaginary/tak``-style records carry the numeric workload in
        # ``FAST_OPTS``/``NORM_OPTS`` (``args``) with ``PROG_ARGS`` empty.
        _mode, args = nofib.resolve_speed_args(
            {"fast_opts": ["18", "12", "6"]}, "fast")
        prog_args, _rts = nofib.split_rts_args([])
        self.assertEqual(args, ["18", "12", "6"])
        self.assertEqual(prog_args, [])
        # Old buggy call: ``prog_args`` alone -> ineligible (the defect:
        # eligible False, canary never attempted on real NoFib runs).
        self.assertIsNone(nofib._canary_alternate_args(prog_args))
        # Fixed call: the combined CLI vector is eligible and passes.
        effective_cli_args = [*args, *prog_args]
        alternate = nofib._canary_alternate_args(effective_cli_args)
        self.assertEqual(effective_cli_args, ["18", "12", "6"])
        self.assertEqual(alternate, ["18", "12", "5"])
        seen: list[list[str]] = []

        def _recording_runner(mapping: dict[tuple[str, ...], bytes]):
            def run(suffix: list[str]) -> bytes | None:
                seen.append(list(suffix))
                return mapping.get(tuple(suffix))
            return run

        primary_out = b"tak result 775\n"
        alternate_out = b"tak result 620\n"
        mapping = {tuple(effective_cli_args): primary_out,
                   tuple(alternate): alternate_out}
        self.assertTrue(nofib.verify_two_seed_canary(
            _recording_runner(mapping), _recording_runner(dict(mapping)),
            [effective_cli_args, alternate]))
        # Exact single tail argv: each launch saw exactly the seed argv
        # once -- no duplicated ``args`` prefix.
        self.assertEqual(seen, [effective_cli_args, alternate,
                                effective_cli_args, alternate])
        for tail in seen:
            self.assertNotEqual(tail, [*effective_cli_args,
                                      *effective_cli_args])
        # Wiring guard: the driver derives the combined vector and the
        # seed launch uses the seed argv verbatim.
        source = self._wiring_source()
        self.assertIn("effective_cli_args = [*args, *prog_args]", source)
        self.assertIn(
            "_canary_alternate_args(effective_cli_args)", source)
        self.assertIn("tail = list(suffix)", source)
        self.assertNotIn("_canary_alternate_args(prog_args)", source)
        self.assertNotIn("tail = [*args, *suffix]", source)

    def test_positive_combined_and_boundary_seeds_pass(self) -> None:
        # positive (+) leg: valid general inputs (``args`` and
        # ``prog_args`` both non-empty) and boundary shapes
        # (``values[-1] == 1`` increments, ``values[-1] > 1``
        # decrements) yield agreeing, seed-sensitive 2-seed canaries.
        cases = [
            # ``args`` + ``prog_args`` both non-empty.
            (["27", "16"], ["8"], ["27", "16", "7"]),
            # bernouilli-style single value decrements (cheaper seed).
            (["220"], [], ["219"]),
            # Trailing ``1`` increments (``0`` may be degenerate).
            (["5", "1"], [], ["5", "2"]),
        ]
        for args, prog_args, expected in cases:
            with self.subTest(args=args, prog_args=prog_args):
                effective = [*args, *prog_args]
                alternate = nofib._canary_alternate_args(effective)
                self.assertEqual(alternate, expected)
                primary_out = ("out %s\n" % " ".join(effective)).encode()
                alternate_out = ("out %s\n" % " ".join(
                    alternate)).encode()
                self.assertNotEqual(primary_out, alternate_out)
                mapping = {tuple(effective): primary_out,
                           tuple(alternate): alternate_out}
                self.assertTrue(nofib.verify_two_seed_canary(
                    _map_runner(mapping),
                    _map_runner(dict(mapping)),
                    [effective, alternate]))

    def test_negative_ineligible_shapes_fail_closed(self) -> None:
        # negative (-) leg: corrupt, missing, or meaningless seed inputs
        # fail closed (``seeded_canary_passed: False``) deterministically.
        # Empty ``args == []`` with empty ``prog_args == []``.
        self.assertIsNone(nofib._canary_alternate_args([]))
        self.assertIsNone(nofib._canary_alternate_args([*[], *[]]))
        # Non-numeric flags / filenames (``maillist``-style data paths).
        for bad in (["runtime_files/8000.1"], ["--foo"],
                    ["10", "fast"], ["1.5"], ["0x10"]):
            self.assertIsNone(nofib._canary_alternate_args(bad), msg=bad)
        # Constant-output fake binaries (prebaked stdout) fail closed
        # even on an otherwise eligible numeric seed pair.
        effective = ["18", "12", "6"]
        alternate = ["18", "12", "5"]
        self.assertIsNotNone(alternate)
        assert alternate is not None
        constant = {tuple(effective): b"prebaked\n",
                    tuple(alternate): b"prebaked\n"}
        self.assertFalse(nofib.verify_two_seed_canary(
            _map_runner(constant), _map_runner(dict(constant)),
            [effective, alternate]))
        # Stdin-driven benchmarks are never canary-eligible: the driver
        # gates the canary on ``staged_stdin is None`` (a benchmark that
        # reads its workload from stdin has no meaningful numeric argv
        # to perturb), so a staged-stdin record stays fail-closed.
        source = self._wiring_source()
        self.assertIn("staged_stdin is None", source)


if __name__ == "__main__":
    unittest.main()
