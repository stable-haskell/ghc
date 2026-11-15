# SPDX-License-Identifier: Apache-2.0
"""nofib harness tests: ``--warmup-forks`` and ``--speed norm`` (Wave 26B).

Covers the Wave 26B ``scripts/run_nofib.py`` additions without touching the
default path: parser defaults stay ``--warmup-forks 0`` / ``--speed fast``,
warmup launches run untimed on both sides before the timed forks and are
discarded (verdict pairs and medians still cover exactly ``--forks`` timed
forks per side), and ``--speed norm`` flows end to end into per-record and
campaign metadata plus the Markdown report header.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import run_nofib as nofib  # noqa: E402


class WarmupParserTests(unittest.TestCase):
    def test_defaults_keep_legacy_behavior(self) -> None:
        args = nofib.build_parser().parse_args([])
        self.assertEqual(args.warmup_forks, 0)
        self.assertEqual(args.speed, "fast")
        self.assertEqual(args.forks, 3)

    def test_accepts_warmup_forks_and_speed_norm(self) -> None:
        args = nofib.build_parser().parse_args(
            ["--warmup-forks", "1", "--speed", "norm"])
        self.assertEqual(args.warmup_forks, 1)
        self.assertEqual(args.speed, "norm")

    def test_negative_warmup_forks_rejected(self) -> None:
        self.assertEqual(nofib.main(["--warmup-forks", "-1"]), 2)

    def test_unknown_speed_rejected(self) -> None:
        with self.assertRaises(SystemExit):
            nofib.build_parser().parse_args(["--speed", "slow"])


class WarmupRunTests(unittest.TestCase):
    @staticmethod
    def _mini_bench(tmpdir: Path, norm_opts: list | None = None,
                    with_data: bool = False) -> nofib.NofibBenchmark:
        src = tmpdir / "src"
        src.mkdir(exist_ok=True)
        (src / "Main.hs").write_text(
            "module Main where\nmain = print 1\n", encoding="utf-8")
        if with_data:
            data = src / "runtime_files"
            data.mkdir(exist_ok=True)
            (data / "fast").write_text("Name1\n", encoding="utf-8")
        make = {"fast_opts": ["1"], "norm_opts": norm_opts,
                "slow_opts": None, "prog_args": [],
                "srcs": None, "excluded_srcs": [],
                "hc_opts": [], "stdin_file": None, "text": ""}
        return nofib.NofibBenchmark(
            category="imaginary", name="mini", directory=src, make=make)

    @staticmethod
    def _rec(body: bytes, status: int = 0) -> object:
        class FakeRec:
            pass
        rec = FakeRec()
        rec.status = status
        rec.ended = None
        rec.stdout = body
        rec.stderr = b""
        return rec

    def _run(self, tmpdir: Path, **kwargs) -> tuple:
        bench = self._mini_bench(
            tmpdir, norm_opts=kwargs.pop("norm_opts", None),
            with_data=kwargs.pop("with_data", False))

        def fake_native(ghc, plan, extra, hc_opts, out_bin, obj_dir,
                        timeout, **kwargs):
            out_bin.write_bytes(b"bin")
            return {"status": "ok"}

        def fake_jvm(driver, bench_id, plan, extra, build_dir, out_jar,
                     timeout, hc_opts=None, **kwargs):
            out_jar.write_bytes(b"jar")
            return {"status": "ok"}

        seen: list[dict] = []

        def fake_launch(*args, **kwargs):
            seen.append(dict(kwargs))
            return (self._rec(b"ok\n"), 10.0)

        params = {"speed": "fast", "forks": 2, "ghc": "ghc", "java": "java",
                  "jdk": None, "driver": mock.Mock(),
                  "work_root": tmpdir / "work", "home": tmpdir / "home",
                  "run_timeout": 30.0, "compile_timeout": 60.0}
        params.update(kwargs)
        with (
            mock.patch.object(nofib, "compile_native",
                              side_effect=fake_native),
            mock.patch.object(nofib, "compile_jvm",
                              side_effect=fake_jvm),
            mock.patch.object(nofib, "native_readable",
                              return_value=[]),
            mock.patch.object(nofib, "launch_program",
                              side_effect=fake_launch),
        ):
            record = nofib.run_benchmark(bench, **params)
        return record, seen

    def test_warmup_forks_launch_untimed_and_discarded(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record, seen = self._run(tmpdir, warmup_forks=2)
            # Two warmup launches per side plus two timed launches per
            # side: 8 launches total. No farm/stdin in this fixture, so
            # every launch runs in the sandbox work dir (run_cwd None).
            self.assertEqual(len(seen), 8)
            self.assertTrue(all(call["run_cwd"] is None for call in seen))
            self.assertEqual(record["warmup_forks"], 2)
            self.assertEqual(record["warmup_errors"], [])
            # Timed rows still cover exactly the --forks forks per side.
            self.assertEqual(
                [row["fork"] for row in record["native_runs"]], [0, 1])
            self.assertEqual(
                [row["fork"] for row in record["jvm_runs"]], [0, 1])
            self.assertTrue(record["ok"])
            self.assertEqual(record["native_ms_median"], 10.0)
            self.assertEqual(record["jvm_ms_median"], 10.0)

    def test_warmup_forks_seed_private_dirs(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record, seen = self._run(
                tmpdir, warmup_forks=1, with_data=True)
            # One warmup launch per side plus two timed launches per side:
            # 6 launches, each in its own seeded directory.
            self.assertEqual(len(seen), 6)
            self.assertEqual(
                [Path(c["run_cwd"]).name for c in seen],
                ["run-warmup-native-0", "run-warmup-jvm-0",
                 "run-native-0", "run-jvm-0",
                 "run-jvm-1", "run-native-1"])
            self.assertTrue(record["ok"])
            self.assertEqual(record["warmup_errors"], [])

    def test_default_warmup_zero_launches_only_timed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record, seen = self._run(tmpdir)
            self.assertEqual(len(seen), 4)
            self.assertEqual(record["warmup_forks"], 0)
            self.assertEqual(record["warmup_errors"], [])
            self.assertTrue(record["ok"])

    def test_warmup_error_never_fails_benchmark(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            bench = self._mini_bench(tmpdir)

            def fake_native(ghc, plan, extra, hc_opts, out_bin, obj_dir,
                            timeout, **kwargs):
                out_bin.write_bytes(b"bin")
                return {"status": "ok"}

            def fake_jvm(driver, bench_id, plan, extra, build_dir, out_jar,
                         timeout, hc_opts=None, **kwargs):
                out_jar.write_bytes(b"jar")
                return {"status": "ok"}

            calls: list[dict] = []

            def flaky_launch(*args, **kwargs):
                calls.append(dict(kwargs))
                if len(calls) <= 4:
                    # Both warmup forks fail on both sides.
                    raise RuntimeError("warmup boom")
                return (self._rec(b"ok\n"), 10.0)

            with (
                mock.patch.object(nofib, "compile_native",
                                  side_effect=fake_native),
                mock.patch.object(nofib, "compile_jvm",
                                  side_effect=fake_jvm),
                mock.patch.object(nofib, "native_readable",
                                  return_value=[]),
                mock.patch.object(nofib, "launch_program",
                                  side_effect=flaky_launch),
            ):
                record = nofib.run_benchmark(
                    bench, speed="fast", forks=2, warmup_forks=2, ghc="ghc",
                    java="java", jdk=None, driver=mock.Mock(),
                    work_root=tmpdir / "work", home=tmpdir / "home",
                    run_timeout=30.0, compile_timeout=60.0)
            self.assertTrue(record["ok"])
            self.assertEqual(len(record["warmup_errors"]), 4)
            self.assertEqual(
                [row["fork"] for row in record["native_runs"]], [0, 1])
            self.assertEqual(
                [row["fork"] for row in record["jvm_runs"]], [0, 1])

    def test_speed_norm_records_metadata(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record, _ = self._run(
                tmpdir, speed="norm", norm_opts=["7"])
            self.assertEqual(record["speed"], "norm")
            self.assertEqual(record["mode"], "norm_opts")
            self.assertEqual(record["args"], ["7"])
            self.assertTrue(record["ok"])

    def test_report_header_carries_speed_and_warmup(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record, _ = self._run(
                tmpdir, speed="norm", forks=2, warmup_forks=1,
                norm_opts=["7"])
            summary = nofib.summarize([record])
            campaign = {
                "started_utc": "2026-01-01T00:00:00Z",
                "speed": "norm",
                "forks": 2,
                "warmup_forks": 1,
                "run_timeout": 30.0,
                "compile_timeout": 60.0,
                "jvm_variant": "temurin",
                "jvm_extra_flags": [],
            }
            out = tmpdir / "report.md"
            nofib.write_report(out, {}, summary, [record], campaign)
            text = out.read_text(encoding="utf-8")
            self.assertIn("speed=norm, forks=2, warmup_forks=1", text)
            self.assertIn("--speed norm --forks 2 --warmup-forks 1", text)

    def test_report_header_default_omits_warmup_flag(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            record, _ = self._run(tmpdir, speed="fast", forks=2)
            summary = nofib.summarize([record])
            campaign = {
                "started_utc": "2026-01-01T00:00:00Z",
                "speed": "fast",
                "forks": 2,
                "warmup_forks": 0,
                "run_timeout": 30.0,
                "compile_timeout": 60.0,
                "jvm_variant": "temurin",
                "jvm_extra_flags": [],
            }
            out = tmpdir / "report.md"
            nofib.write_report(out, {}, summary, [record], campaign)
            text = out.read_text(encoding="utf-8")
            self.assertIn("speed=fast, forks=2, warmup_forks=0", text)
            self.assertNotIn("--warmup-forks", text)


if __name__ == "__main__":
    unittest.main()
