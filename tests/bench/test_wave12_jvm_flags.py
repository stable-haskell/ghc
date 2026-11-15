# SPDX-License-Identifier: Apache-2.0
"""Wave 12-1 JDK 25 JVM/GC/JIT + GraalVM 25 flag matrix regression tests.

Covers ``scripts/run_native_vs_jvm_bench.py`` and ``scripts/run_nofib.py``:
``--jvm-extra-flags`` parsing (repeatable/shlex/env fallback), fail-closed
validation, before-``-jar`` placement with explicit ``-Xmx`` /
``ActiveProcessorCount`` / ``UseCompactObjectHeaders`` /
``DontCompileHugeMethods`` overrides, and ``--jvm graal`` resolution.
"""
from __future__ import annotations

import os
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

import run_native_vs_jvm_bench as runner  # noqa: E402
import run_nofib as nofib  # noqa: E402


def _argv_before_jar(argv: list[str]) -> list[str]:
    return argv[: argv.index("-jar")]


class ParseExtraFlagsTests(unittest.TestCase):
    def test_defaults_to_empty(self) -> None:
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop(runner.JVM_EXTRA_FLAGS_ENV, None)
            self.assertEqual(runner.parse_jvm_extra_flags(None), [])
            self.assertEqual(nofib.parse_jvm_extra_flags(None), [])

    def test_repeatable_and_shlex_string(self) -> None:
        self.assertEqual(
            runner.parse_jvm_extra_flags(
                ["-XX:+UseParallelGC", "-XX:NewRatio=1 -XX:FreqInlineSize=600"]
            ),
            ["-XX:+UseParallelGC", "-XX:NewRatio=1", "-XX:FreqInlineSize=600"],
        )

    def test_env_fallback(self) -> None:
        env = {runner.JVM_EXTRA_FLAGS_ENV: "-XX:+UseZGC -Xmx2g"}
        with mock.patch.dict(os.environ, env, clear=False):
            self.assertEqual(
                runner.parse_jvm_extra_flags(None), ["-XX:+UseZGC", "-Xmx2g"]
            )
            self.assertEqual(
                nofib.parse_jvm_extra_flags(None), ["-XX:+UseZGC", "-Xmx2g"]
            )

    def test_cli_wins_over_env(self) -> None:
        env = {runner.JVM_EXTRA_FLAGS_ENV: "-XX:+UseZGC"}
        with mock.patch.dict(os.environ, env, clear=False):
            self.assertEqual(
                runner.parse_jvm_extra_flags(["-XX:+UseParallelGC"]),
                ["-XX:+UseParallelGC"],
            )

    def test_graal_flag_accepted(self) -> None:
        self.assertEqual(
            runner.parse_jvm_extra_flags(
                ["-Djdk.graal.PartialEscapeAnalysis=true"]
            ),
            ["-Djdk.graal.PartialEscapeAnalysis=true"],
        )

    def test_graal_prefix_shape_accepted_forwarding_decides(self) -> None:
        # The Python layer validates shape (-Djdk.graal.* prefix); the
        # exact forwarding set stays with Reexec.allowlistedResourceFlag,
        # which drops a non-boolean PEA value instead of forwarding it.
        self.assertEqual(
            runner.validate_jvm_extra_flags(
                ["-Djdk.graal.PartialEscapeAnalysis=maybe"]
            ),
            ["-Djdk.graal.PartialEscapeAnalysis=maybe"],
        )


    def test_ghcjvm_tuning_flags_accepted(self) -> None:
        flags = [
            "-Dghcjvm.codegen.tmc=true",
            "-Dghcjvm.rts.topCache=true",
            "-Dghcjvm.tracejit=true",
            "-Dghcjvm.loader.condySpecialize=false",
        ]
        self.assertEqual(runner.validate_jvm_extra_flags(flags), flags)
        self.assertEqual(nofib.validate_jvm_extra_flags(flags), flags)


class ValidateExtraFlagsTests(unittest.TestCase):
    def test_refusals(self) -> None:
        for bad in (
            "-jar", "-cp", "-classpath",
            "-jar:evil.jar", "-cp:evil", "-classpath:evil",
            "--enable-native-access=ALL-UNNAMED",
            "-javaagent:/tmp/agent.jar",
            "-Xbootclasspath/p:/tmp/evil.jar",
            "-Dfoo=bar",
            "-Dghcjvm.allowUserFfi=true",
            "-Dghcjvm.profile=native",
            "-Dghcjvm.app.jar=/tmp/evil.jar",
            "-XX:OnOutOfMemoryError=/bin/true",
            "-XX:+UseParallelGC -XX:+UseZGC",
            "-XX:NewRatio=1\0",
            "-XX:NewRatio=1\n",
            "",
        ):
            with self.assertRaises(ValueError, msg=bad):
                runner.validate_jvm_extra_flags([bad])
            with self.assertRaises(ValueError, msg=bad):
                nofib.validate_jvm_extra_flags([bad])


class BenchArgvTests(unittest.TestCase):
    def test_matrix_flags_before_jar(self) -> None:
        argv = runner.jvm_runtime_argv(
            "java", Path("program.jar"), "native",
            jvm_extra_flags=[
                "-XX:+UseParallelGC", "-XX:NewRatio=1",
                "-XX:FreqInlineSize=600",
            ],
        )
        prefix = _argv_before_jar(argv)
        for flag in (
            "-XX:+UseParallelGC", "-XX:NewRatio=1", "-XX:FreqInlineSize=600"
        ):
            self.assertIn(flag, prefix)
        self.assertEqual(argv[argv.index("-jar") + 1], "program.jar")

    def test_zgc_and_graal_passthrough(self) -> None:
        argv = runner.jvm_runtime_argv(
            "java", Path("program.jar"), "native",
            jvm_extra_flags=[
                "-XX:+UseZGC", "-Djdk.graal.PartialEscapeAnalysis=true"
            ],
        )
        prefix = _argv_before_jar(argv)
        self.assertIn("-XX:+UseZGC", prefix)
        self.assertIn("-Djdk.graal.PartialEscapeAnalysis=true", prefix)

    def test_xmx_override_suppresses_default(self) -> None:
        argv = runner.jvm_runtime_argv(
            "java", Path("program.jar"), "native",
            jvm_extra_flags=["-Xmx2g"],
        )
        prefix = _argv_before_jar(argv)
        self.assertIn("-Xmx2g", prefix)
        self.assertNotIn("-Xmx1g", prefix)

    def test_compact_polarity_override(self) -> None:
        argv = runner.jvm_runtime_argv(
            "java", Path("program.jar"), "native",
            jvm_extra_flags=["-XX:-UseCompactObjectHeaders"],
        )
        prefix = _argv_before_jar(argv)
        self.assertIn("-XX:-UseCompactObjectHeaders", prefix)
        self.assertNotIn("-XX:+UseCompactObjectHeaders", prefix)

    def test_cpu_and_huge_overrides(self) -> None:
        argv = runner.jvm_runtime_argv(
            "java", Path("program.jar"), "native",
            jvm_extra_flags=[
                "-XX:ActiveProcessorCount=8", "-XX:+DontCompileHugeMethods"
            ],
        )
        prefix = _argv_before_jar(argv)
        self.assertIn("-XX:ActiveProcessorCount=8", prefix)
        self.assertNotIn("-XX:ActiveProcessorCount=4", prefix)
        self.assertIn("-XX:+DontCompileHugeMethods", prefix)
        self.assertNotIn("-XX:-DontCompileHugeMethods", prefix)

    def test_defaults_unchanged_without_extras(self) -> None:
        argv = runner.jvm_runtime_argv("java", Path("program.jar"), "native")
        prefix = _argv_before_jar(argv)
        for flag in (
            "-Xmx1g", "-XX:ActiveProcessorCount=4",
            "-XX:+UseCompactObjectHeaders", "-XX:-DontCompileHugeMethods",
        ):
            self.assertIn(flag, prefix)

    def test_effective_flags_include_extras(self) -> None:
        flags = runner.effective_jvm_flags(
            "java", "native", jvm_extra_flags=["-XX:+UseZGC"]
        )
        self.assertIn("-XX:+UseZGC", flags)

    def test_parser_round_trip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            # Equals form: values start with -, which argparse cannot take
            # as a space-separated option value.
            args = runner.build_parser().parse_args(
                ["--out", tmp,
                 "--jvm-extra-flags=-XX:+UseZGC",
                 "--jvm-extra-flags=-Xmx2g -XX:FreqInlineSize=600"]
            )
        self.assertEqual(
            runner.parse_jvm_extra_flags(args.jvm_extra_flags),
            ["-XX:+UseZGC", "-Xmx2g", "-XX:FreqInlineSize=600"],
        )
        with tempfile.TemporaryDirectory() as tmp:
            defaults = runner.build_parser().parse_args(["--out", tmp])
        self.assertIsNone(defaults.jvm_extra_flags)


class NofibArgvTests(unittest.TestCase):
    def test_matrix_flags_before_jar(self) -> None:
        argv = nofib.jvm_argv(
            "java", Path("program.jar"),
            jvm_extra_flags=["-XX:+UseParallelGC", "-XX:FreqInlineSize=600"],
        )
        prefix = _argv_before_jar(argv)
        self.assertIn("-XX:+UseParallelGC", prefix)
        self.assertIn("-XX:FreqInlineSize=600", prefix)
        self.assertIn("-Xmx1g", prefix)
        self.assertEqual(argv[argv.index("-jar") + 1], "program.jar")

    def test_heap_override_singles_and_wins(self) -> None:
        argv = nofib.jvm_argv(
            "java", Path("program.jar"), "-Xmx4g",
            jvm_extra_flags=["-Xmx2g"],
        )
        prefix = _argv_before_jar(argv)
        self.assertEqual(prefix.count("-Xmx2g"), 1)
        self.assertNotIn("-Xmx4g", prefix)
        self.assertNotIn("-Xmx1g", prefix)

    def test_per_bench_heap_kept_by_default(self) -> None:
        argv = nofib.jvm_argv("java", Path("program.jar"), "-Xmx4g")
        self.assertIn("-Xmx4g", _argv_before_jar(argv))

    def test_compact_polarity_override(self) -> None:
        argv = nofib.jvm_argv(
            "java", Path("program.jar"),
            jvm_extra_flags=["-XX:-UseCompactObjectHeaders"],
        )
        prefix = _argv_before_jar(argv)
        self.assertIn("-XX:-UseCompactObjectHeaders", prefix)
        self.assertNotIn("-XX:+UseCompactObjectHeaders", prefix)

    def test_cpu_and_huge_overrides_are_independent(self) -> None:
        argv = nofib.jvm_argv(
            "java", Path("program.jar"), "-Xmx1g",
            jvm_extra_flags=["-XX:ActiveProcessorCount=8"],
        )
        prefix = _argv_before_jar(argv)
        self.assertIn("-XX:ActiveProcessorCount=8", prefix)
        self.assertNotIn("-XX:ActiveProcessorCount=4", prefix)
        # Untouched dimensions keep their defaults.
        self.assertIn("-XX:-DontCompileHugeMethods", prefix)
        self.assertIn("-XX:+UseCompactObjectHeaders", prefix)

    def test_parser_defaults_and_values(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            args = nofib.build_parser().parse_args(
                ["--out", str(Path(tmp) / "n.json")]
            )
        self.assertEqual(args.jvm, "temurin")
        self.assertIsNone(args.graal_home)
        self.assertIsNone(args.jvm_extra_flags)
        with tempfile.TemporaryDirectory() as tmp:
            args = nofib.build_parser().parse_args(
                ["--out", str(Path(tmp) / "n.json"),
                 "--jvm", "graal", "--graal-home", "/opt/graalvm",
                 "--jvm-extra-flags=-XX:+UseZGC"]
            )
        self.assertEqual(args.jvm, "graal")
        self.assertEqual(args.graal_home, Path("/opt/graalvm"))
        self.assertEqual(
            nofib.parse_jvm_extra_flags(args.jvm_extra_flags),
            ["-XX:+UseZGC"],
        )


class GraalResolutionTests(unittest.TestCase):
    def _fake_graal_home(self, parent: Path, banner: str = "OpenJDK Runtime Environment GraalVM CE 25.0.2") -> Path:
        home = parent / "graalvm-25"
        java = home / "bin" / "java"
        java.parent.mkdir(parents=True, exist_ok=True)
        java.write_text(
            f"#!/bin/sh\nif [ \"$1\" = \"-version\" ]; then echo \"{banner}\" >&2; exit 0; fi\nexec /usr/bin/true \"$@\"\n"
        )
        java.chmod(0o755)
        return home

    def test_graal_home_wins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            home = self._fake_graal_home(Path(tmp))
            exe, _ = nofib.resolve_graal_java(home)
            self.assertEqual(exe, str(home / "bin" / "java"))
            exe2, _ = nofib.resolve_java_for_variant(
                "graal", graal_home=home
            )
            self.assertEqual(exe2, str(home / "bin" / "java"))

    def test_graalvm_home_env(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            home = self._fake_graal_home(Path(tmp))
            with mock.patch.dict(
                os.environ, {"GRAALVM_HOME": str(home)}, clear=False
            ):
                exe, _ = nofib.resolve_graal_java(None)
            self.assertEqual(exe, str(home / "bin" / "java"))

    def test_explicit_java_wins_over_graal_when_verified(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            home = self._fake_graal_home(Path(tmp) / "a")
            explicit = self._fake_graal_home(Path(tmp) / "b") / "bin" / "java"
            exe, _ = nofib.resolve_java_for_variant(
                "graal", graal_home=home, explicit_java=str(explicit)
            )
            self.assertEqual(exe, str(explicit))
            with self.assertRaises(RuntimeError):
                nofib.resolve_java_for_variant(
                    "graal", graal_home=home, explicit_java="/usr/bin/true"
                )

    def test_fake_non_graal_home_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            zulu = self._fake_graal_home(
                Path(tmp), banner="OpenJDK Runtime Environment Zulu25.30"
            )
            with mock.patch.object(
                nofib,
                "_graal_java_candidates",
                return_value=[str(zulu / "bin" / "java")],
            ):
                with self.assertRaises(RuntimeError):
                    nofib.resolve_java_for_variant("graal", graal_home=zulu)

    def test_temurin_uses_resolve_java(self) -> None:
        exe, _ = nofib.resolve_java_for_variant("temurin")
        plain, _ = nofib.resolve_java(None)
        self.assertEqual(exe, plain)

    def test_unknown_variant_refused(self) -> None:
        with self.assertRaises(ValueError):
            nofib.resolve_java_for_variant("bogus")

    def test_graal_missing_raises(self) -> None:
        # No GraalVM anywhere: resolving the graal variant refuses loudly
        # instead of silently relabeling Temurin output as "graal".
        with mock.patch.object(
            nofib,
            "_graal_java_candidates",
            return_value=["/nonexistent-graal-xyz/bin/java"],
        ):
            with self.assertRaises(RuntimeError):
                nofib.resolve_java_for_variant("graal")

    def test_non_graal_jvm_entries_ignored(self) -> None:
        # macOS JVM entries without "graal" in the bundle name (e.g.
        # temurin-25.jdk) never become GraalVM candidates.
        with tempfile.TemporaryDirectory() as tmp:
            fake_root = Path(tmp) / "JavaVirtualMachines"
            (fake_root / "temurin-25.jdk" / "Contents" / "Home" / "bin").mkdir(
                parents=True
            )
            (fake_root / "graalvm-25.jdk" / "Contents" / "Home" / "bin").mkdir(
                parents=True
            )
            real_iterdir = Path.iterdir

            def fake_iterdir(self: Path):  # type: ignore[no-self-use]
                if self == Path("/Library/Java/JavaVirtualMachines"):
                    return iter(
                        [fake_root / "temurin-25.jdk", fake_root / "graalvm-25.jdk"]
                    )
                return real_iterdir(self)

            with (
                mock.patch.object(Path, "iterdir", fake_iterdir),
                mock.patch.dict(os.environ, {}, clear=False),
                mock.patch("glob.glob", return_value=[]),
            ):
                os.environ.pop("GRAALVM_HOME", None)
                candidates = nofib._graal_java_candidates(None)
        self.assertTrue(
            all("temurin" not in entry for entry in candidates), candidates
        )
        self.assertTrue(
            any("graalvm-25.jdk" in entry for entry in candidates), candidates
        )


class NofibMetadataTests(unittest.TestCase):
    def _campaign(self, **overrides: object) -> dict:
        base: dict = {
            "started_utc": "2026-01-01T00:00:00Z",
            "speed": "fast",
            "forks": 2,
            "run_timeout": 120.0,
            "compile_timeout": 600.0,
            "jvm_variant": "temurin",
            "jvm_extra_flags": [],
        }
        base.update(overrides)
        return base

    def test_matrix_header_rendered_when_non_default(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "NOFIB.md"
            nofib.write_report(
                path, {}, {},
                [], self._campaign(
                    jvm_variant="graal",
                    jvm_extra_flags=["-XX:+UseZGC"],
                ),
            )
            text = path.read_text(encoding="utf-8")
        self.assertIn("variant=graal", text)
        self.assertIn("-XX:+UseZGC", text)

    def test_matrix_header_hidden_by_default(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "NOFIB.md"
            nofib.write_report(path, {}, {}, [], self._campaign())
            text = path.read_text(encoding="utf-8")
        self.assertNotIn("JVM matrix", text)

    def test_extra_flags_alone_render_header(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "NOFIB.md"
            nofib.write_report(
                path, {}, {},
                [], self._campaign(jvm_extra_flags=["-Xmx2g"]),
            )
            text = path.read_text(encoding="utf-8")
        self.assertIn("JVM matrix", text)
        self.assertIn("-Xmx2g", text)


if __name__ == "__main__":
    unittest.main()
