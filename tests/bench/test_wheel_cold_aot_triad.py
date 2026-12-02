# SPDX-License-Identifier: Apache-2.0
"""Cold-e2e core-slim AOT + wheel-sieve1 cliff RCA (INV-QUAL-007 triad).

Lane perf-wheel-cold-rca (Neon 19:05 items 1 & 2):

* ``wheel-sieve1:default`` measured ``174.2s`` (``670.45x``) cold-e2e in
  job-0653 while warm-jit held ``1.37x``. The verified RCA (see the lane
  report) is single-shot cold execution of a high-allocation lazy
  workload: C2/OSR engages seconds into the run while the bulk executes
  in the interpreter/C1 with the full allocation rate, and the retained
  lazy filter pipeline pressures G1 under ``-Xmx1g``. That is genuine
  cold behavior, not a Slice I leaf-call defect, so this lane changes no
  lowering, no benchmark inputs, and no per-benchmark special-casing
  (INV-QUAL-006): cold-e2e keeps measuring fresh-process full-input
  runs, and the shared-cache switch below is identical for every cell.
* Cold-e2e campaigns trained the full boot-including shared AOT cache
  (``~24.9 MiB``, ``~5.1s`` train). The RTS-only core-slim cache
  (``~19.3 MiB``, ``~2.4s`` train) preserves cold-e2e semantics --
  program jars embed their own ``hs/*`` set and warm-jit already
  validates the RTS-only ``JarMain``/``Loader`` arrangement on every
  campaign -- and maps cleanly under HotSpot, so cold-e2e reuses the
  warm ``core-slim`` training profile. Warm-jit behavior is unchanged
  and phase-split keeps the full profile.

INV-QUAL-007 triad for the train-full-cache-by-default defect:
* regression (``RegressionLegTests``): the exact failing-first mapping
  (cold-e2e selected the ``cold``/``full`` recording before the fix),
  the fixed composition (cold-e2e -> ``warm`` profile -> ``core-slim``
  label), and the cliff-boundary pins (cold-e2e still runs
  fresh-process full-input full-iteration forks: no input shrinking,
  no benchmark-name special-casing in the selection path).
* positive (``PositiveLegTests``): warm mapping unchanged, phase-split
  unchanged, key-domain split intact (warm keys never alias cold keys),
  shared-jar contracts (full jar carries ``hs/*`` + boot digests, slim
  jar is RTS-only with no ``Main-Class``), and live legs -- both
  profiles train cleanly with markers, the slim cache is smaller and
  maps cleanly, and one Tier-1 program prints byte-identical stdout
  across ``full`` / ``core-slim`` / uncached tails.
* negative (``NegativeLegTests``): unknown/empty modes refuse, corrupt
  or foreign AOT paths refuse, explicit user ``-XX:AOT*`` flags and the
  ``GHC_JVM_NO_AOT`` opt-out fall back gracefully, and the slim
  training entrypoint fails closed without core boot classes.

Legs that train a real cache or fork a JVM need a JDK 25 with Leyden
plus the repository backend (``make rts-build-fast``) and SKIP LOUDLY
when absent (never acceptance).
"""
from __future__ import annotations

import inspect
import json
import os
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
E2E = ROOT / "tests" / "e2e"
for _entry in (str(SCRIPTS), str(HARNESS), str(E2E)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

from agent_env import sanitize_env  # noqa: E402

import leyden_aot_cache as leyden  # noqa: E402
import run_native_vs_jvm_bench as bench  # noqa: E402

QUICK_TIMEOUT = 120
TRAIN_TIMEOUT = 600
FORK_TIMEOUT = 900

#: Tier-1 probe cell for the live stdout-identity leg: small enough for
#: a unit test (sub-second forks) yet executed through the real
#: ``.hs -> StgToMstg -> MstgOpt -> Target`` pipeline with identical
#: CLI args and byte-identical stdout (INV-TEST-004).
PROBE_CELL_ID = "fib"
PROBE_CELL_VARIANT = "default"
PROBE_CELL_TIER = "1"

WHEEL_LIMIT = 50021
WHEEL_REPS = 200


def find_java25(test: unittest.TestCase) -> str:
    """A working JDK 25 ``java``, or a LOUD skip."""
    candidates: list[str] = []
    home = os.environ.get("JAVA_HOME")
    if home:
        candidates.append(str(Path(home) / "bin" / "java"))
    found = shutil.which("java")
    if found:
        candidates.append(found)
    tried: list[str] = []
    for java in candidates:
        tried.append(java)
        try:
            proc = subprocess.run(
                [java, "-version"], capture_output=True, timeout=QUICK_TIMEOUT
            )
        except OSError:
            continue
        if proc.returncode != 0:
            continue
        blob = ((proc.stderr or b"") + (proc.stdout or b"")).decode(
            "utf-8", "replace"
        )
        if '"25' not in blob and " 25" not in blob:
            continue
        return java
    test.skipTest(
        "SKIP (NOT ACCEPTANCE): no JDK 25 java "
        f"(tried {tried or ['<none found>']})"
    )
    raise AssertionError("unreachable")


def need_backend_inputs(test: unittest.TestCase) -> tuple[Path, Path, Path]:
    """(rts, boot_jar, bcprov_jar) triple, or a LOUD skip.

    The worktree ``.build`` wins when it holds all three inputs;
    otherwise the campaign backend root
    (:mod:`compile_adapters` ``BUILD_ROOT``, which already encodes the
    worktree-falls-back-to-main rule) supplies them. Mixing roots is
    refused: a split RTS/boot pair could mismatch versions.
    """
    import compile_adapters  # noqa: E402

    candidates = [
        (ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar",
         ROOT / ".build" / "jvm" / "rts"),
        (compile_adapters.BUILD_ROOT / "jvm" / "ghc-jvm-rts.jar",
         compile_adapters.BUILD_ROOT / "jvm" / "rts"),
    ]
    boots = [
        ROOT / ".build" / "boot-archive" / "boot-archive.jar",
        compile_adapters.BUILD_ROOT / "boot-archive" / "boot-archive.jar",
    ]
    deps = [
        ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar",
        compile_adapters.BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar",
    ]
    for (rts_jar, rts_dir), boot, bc in zip(candidates, boots, deps):
        rts: Path | None = None
        if rts_jar.is_file():
            rts = rts_jar
        elif rts_dir.is_dir() and any(rts_dir.rglob("*.class")):
            rts = rts_dir
        if rts is not None and boot.is_file() and bc.is_file():
            return rts, boot, bc
    test.skipTest(
        "SKIP (NOT ACCEPTANCE): backend inputs missing (need RTS + "
        "boot-archive.jar + bcprov jar under .build; run make "
        "rts-build-fast first)"
    )
    raise AssertionError("unreachable")


def clean_env() -> dict[str, str]:
    """Hermetic environment with every AOT knob unset."""
    env = sanitize_env()
    for key in (
        leyden.AOT_CACHE_ENV,
        leyden.AOT_SHARED_ENV,
        leyden.AOT_DISABLE_ENV,
        leyden.AOT_CACHE_DIR_ENV,
        "GHCJVM_NO_COMPACT_HEADERS",
        "XDG_CACHE_HOME",
        "JDK_JAVA_OPTIONS",
        "JAVA_TOOL_OPTIONS",
    ):
        env.pop(key, None)
    return env


class RegressionLegTests(unittest.TestCase):
    """The exact failing-first defect: cold trained the full cache."""

    def test_cold_e2e_selects_core_slim_profile(self) -> None:
        # Before the fix this selected "cold" (full boot-including
        # recording, ~24.9 MiB / ~5.1s train) for cold-e2e.
        self.assertEqual(
            bench.aot_training_profile_for_mode("cold-e2e"), "warm"
        )
        self.assertEqual(
            bench.aot_mode_label(object(), "warm"), "core-slim"
        )

    def test_cold_e2e_label_composition(self) -> None:
        profile = bench.aot_training_profile_for_mode("cold-e2e")
        self.assertEqual(bench.aot_mode_label(object(), profile), "core-slim")
        # A missing cache still reports disabled, never a phantom mode.
        self.assertEqual(bench.aot_mode_label(None, profile), "disabled")

    def test_cold_e2e_keeps_full_scale_inputs(self) -> None:
        # The wheel-sieve1 cliff (670.45x cold vs 1.37x warm) must not be
        # "fixed" by shrinking inputs: the manifest still carries the
        # full-scale parameters, and cold forks still run the default
        # full warmup/iteration schedule with no per-cell overrides.
        manifest = bench.load_manifest()
        cells = bench.select_cells(manifest, tier="2", only=["wheel-sieve1"])
        cell = next(
            c for c in cells if c["variant"] == "default"
        )
        self.assertEqual(cell["parameters"]["limit"], WHEEL_LIMIT)
        self.assertEqual(cell["parameters"]["reps"], WHEEL_REPS)
        args = bench.cell_param_args(cell)
        self.assertIn(f"--limit={WHEEL_LIMIT}", args)
        self.assertIn(f"--reps={WHEEL_REPS}", args)
        self.assertFalse(
            [a for a in args
             if a.startswith("--warmup=") or a.startswith("--iterations=")],
            msg="cold-e2e must not override the harness iteration schedule",
        )

    def test_no_benchmark_special_casing_in_selection(self) -> None:
        # INV-QUAL-006: the profile selection is general-purpose (every
        # cell shares it). No benchmark, family, or symbol name may leak
        # into the selection path.
        src = inspect.getsource(bench.aot_training_profile_for_mode)
        lowered = src.lower()
        manifest = bench.load_manifest()
        for family in manifest["families"]:
            self.assertNotIn(
                family["id"].lower(), lowered,
                msg=f"benchmark {family['id']} must not appear "
                "in AOT profile selection",
            )
        for token in ("wheel", "sieve", "bignum", "thunk"):
            self.assertNotIn(token, lowered)


class PositiveLegTests(unittest.TestCase):
    """Valid general inputs across the repaired cold-AOT path."""

    def test_warm_and_phase_mappings_unchanged(self) -> None:
        # "Without touching warm behavior": warm-jit keeps the RTS-only
        # warm profile (core-slim label). Phase-split conservatively
        # keeps the full boot-including profile (unchanged behavior).
        self.assertEqual(
            bench.aot_training_profile_for_mode("warm-jit"), "warm"
        )
        self.assertEqual(
            bench.aot_training_profile_for_mode("phase-split"), "cold"
        )
        self.assertEqual(
            bench.aot_mode_label(object(), "warm"), "core-slim"
        )
        self.assertEqual(bench.aot_mode_label(object(), "cold"), "full")
        self.assertEqual(bench.aot_mode_label(None, "cold"), "disabled")
        self.assertEqual(bench.aot_mode_label(None, "warm"), "disabled")

    def test_key_domain_split_cold_vs_warm(self) -> None:
        # The two profiles resolve to different cache keys for the same
        # jar (never aliased), the mapping is stable, and it stays
        # sensitive to headers and collector layout.
        java = find_java25(self)
        with tempfile.TemporaryDirectory(prefix="wheelcold-key-") as work:
            jar = Path(work) / "s.jar"
            jar.write_bytes(b"shared-bytes")
            cold = leyden.shared_cache_key(java, jar, compact=True)
            warm = leyden.shared_cache_key(
                java, jar, compact=True, training_profile="warm"
            )
            self.assertEqual(len(cold), 64)
            self.assertEqual(
                cold, leyden.shared_cache_key(java, jar, compact=True)
            )
            self.assertNotEqual(cold, warm)
            self.assertNotEqual(
                cold,
                leyden.shared_cache_key(java, jar, compact=False),
            )
            self.assertNotEqual(
                warm,
                leyden.shared_cache_key(
                    java, jar, compact=True,
                    extra_jvm_flags=["-XX:+UseZGC"],
                ),
            )

    def test_shared_jar_contracts(self) -> None:
        # Full (cold) shared jar: RTS + whole boot set + boot digests +
        # bcprov, no Main-Class (never executed via -jar). Slim (warm)
        # shared jar: RTS + bcprov only (programs carry their own hs/*).
        rts, boot, bc = need_backend_inputs(self)
        with tempfile.TemporaryDirectory(prefix="wheelcold-jar-") as work:
            full = leyden.assemble_shared_jar(
                rts, boot, bc, Path(work) / "full.jar"
            )
            slim = leyden.assemble_shared_jar(
                rts, boot, bc, Path(work) / "slim.jar", include_boot=False
            )
            with zipfile.ZipFile(full) as jar:
                full_names = set(jar.namelist())
            with zipfile.ZipFile(slim) as jar:
                slim_names = set(jar.namelist())
                try:
                    manifest = jar.read("META-INF/MANIFEST.MF").decode(
                        "ascii", "replace"
                    )
                except KeyError:
                    manifest = ""
            self.assertIn("ghcjvm/rts/JarMain.class", full_names)
            self.assertIn("ghcjvm/rts/AotWarmupMain.class", full_names)
            self.assertIn(
                "hs/ghc-internal/GHC/Internal/Base.class", full_names
            )
            self.assertIn(
                "META-INF/ghcjvm/boot-digests.bin", full_names
            )
            self.assertTrue(
                [n for n in full_names if n.startswith("org/bouncycastle/")]
            )
            self.assertIn("ghcjvm/rts/JarMain.class", slim_names)
            self.assertFalse(
                [n for n in slim_names if n.startswith("hs/")],
                msg="RTS-only slim jar must carry no hs/* boot classes",
            )
            self.assertNotIn(
                "META-INF/ghcjvm/boot-digests.bin", slim_names
            )
            self.assertNotIn("Main-Class", manifest)

    def _map_check_argv(
        self, java: str, shared: Path, cache: Path, main: str,
        args: list[str],
    ) -> list[str]:
        argv = [java, "-Xrs"]
        if os.environ.get("GHCJVM_NO_COMPACT_HEADERS", "").strip().lower() \
                not in ("1", "true", "yes"):
            argv.append("-XX:+UseCompactObjectHeaders")
        argv += [
            leyden.AOT_NATIVE_ACCESS,
            f"-XX:AOTCache={cache}",
            leyden.AOT_LOG_STDERR,
            "-Xlog:cds*=warning:stderr",
            "-Xlog:aot*=warning:stderr",
            "-cp", str(shared),
            main, *args,
        ]
        return argv

    def test_both_profiles_train_and_map_cleanly(self) -> None:
        # Live: each profile trains (record+create) with its marker, the
        # core-slim cache is smaller, and each training main maps its own
        # cache with no HotSpot fallback warning (the warning routing
        # above makes any graceful refusal LOUD on stderr).
        java = find_java25(self)
        rts, boot, bc = need_backend_inputs(self)
        with tempfile.TemporaryDirectory(prefix="wheelcold-aot-") as work:
            states: dict[str, dict] = {}
            for profile, main, args in (
                ("cold", "ghcjvm.rts.Main", ["--train-boot-core"]),
                ("warm", "ghcjvm.rts.AotWarmupMain", []),
            ):
                t0 = time.monotonic()
                if profile == "cold":
                    shared = leyden.assemble_shared_jar(
                        rts, boot, bc, Path(work) / "shared-cold.jar"
                    )
                else:
                    shared = leyden.assemble_shared_jar(
                        rts, boot, bc, Path(work) / "shared-warm.jar",
                        include_boot=False,
                    )
                cache = leyden.ensure_shared_cache(
                    java, shared, Path(work) / f"cache-{profile}",
                    timeout_s=TRAIN_TIMEOUT, training_profile=profile,
                )
                wall_ms = (time.monotonic() - t0) * 1000.0
                label = "full" if profile == "cold" else "core-slim"
                print(f"\n[wheelcold] train {label}: wall_ms={wall_ms:.0f} "
                      f"cache_bytes={cache.stat().st_size}")
                states[label] = {
                    "shared": shared, "cache": cache, "wall_ms": wall_ms,
                }
                proc = subprocess.run(
                    self._map_check_argv(
                        java, shared, cache, main, args),
                    stdin=subprocess.DEVNULL,
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    timeout=QUICK_TIMEOUT, env=clean_env(),
                )
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(
                    proc.returncode, 0,
                    msg=f"{label} map-check exit={proc.returncode}: "
                    + err[-1500:],
                )
                self.assertIn(
                    "aot-warmup-ok",
                    (proc.stdout or b"").decode("utf-8", "replace"),
                )
                # A graceless fallback would print here (warning routing
                # above); silence plus exit 0 plus the marker is the
                # clean-mapping proof.
                self.assertNotIn("Unable to use AOT", err)
                self.assertNotIn("AOTConfiguration", err)
            self.assertLess(
                states["core-slim"]["cache"].stat().st_size,
                states["full"]["cache"].stat().st_size,
                msg="core-slim .aot must stay smaller than the full cache",
            )

    def test_program_stdout_identical_across_tails(self) -> None:
        # Live end-to-end semantics: one real Tier-1 program prints
        # byte-identical stdout under full / core-slim / uncached tails
        # with identical CLI args (INV-TEST-004: same .hs sources).
        java = find_java25(self)
        need_backend_inputs(self)
        import compile_adapters  # noqa: E402

        frontend = (
            compile_adapters.BUILD_ROOT / "frontend" / "bin"
            / "ghc-jvm-frontend"
        )
        if not (frontend.is_file() and os.access(frontend, os.X_OK)):
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): frontend binary missing "
                f"({frontend})"
            )
        manifest = bench.load_manifest()
        cells = bench.select_cells(
            manifest, tier=PROBE_CELL_TIER, only=[PROBE_CELL_ID]
        )
        cell = next(
            c for c in cells if c["variant"] == PROBE_CELL_VARIANT
        )
        with tempfile.TemporaryDirectory(prefix="wheelcold-prog-") as work:
            out = Path(work) / "out"
            out.mkdir()
            program, builder, status, note = bench.ensure_runtime_program(
                cell, runtime="temurin", out_dir=out, repo_root=ROOT,
                native_ghc=None, stage1=None, stage2_jar=None, java=java,
                opt="O1", profile="native", prune="host-assisted",
                compile_timeout_s=TRAIN_TIMEOUT,
            )
            if program is None:
                self.skipTest(
                    "SKIP (NOT ACCEPTANCE): program build unavailable: "
                    f"{builder} {status} {note}"
                )
            scratch = Path(work) / "aot"
            full = bench.suite_aot_state(
                java=java, variant="temurin", cache_dir=scratch / "cold",
                extra_jvm_flags=[], disabled=False, training_profile="cold",
            )
            slim = bench.suite_aot_state(
                java=java, variant="temurin", cache_dir=scratch / "warm",
                extra_jvm_flags=[], disabled=False, training_profile="warm",
            )
            if full[2] is None or slim[2] is None:
                self.skipTest(
                    "SKIP (NOT ACCEPTANCE): shared AOT cache unavailable"
                )
            tails: dict[str, tuple | None] = {
                "full": full,
                "core-slim": slim,
                "uncached": None,
            }
            outputs: dict[str, bytes] = {}
            for label, aot in tails.items():
                tmpdir = out / f"jvm-tmp-{label}"
                tmpdir.mkdir(parents=True, exist_ok=True)
                argv = bench.jvm_runtime_argv(
                    java, Path(program), "native", tmpdir=tmpdir,
                    jvm_extra_flags=[], aot=aot,
                )
                argv += bench.cell_param_args(cell) + [
                    "--seed=1", f"--variant={PROBE_CELL_VARIANT}",
                ]
                proc = subprocess.run(
                    argv, stdin=subprocess.DEVNULL,
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    timeout=FORK_TIMEOUT, env=clean_env(),
                )
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(
                    proc.returncode, 0,
                    msg=f"{label} fork exit={proc.returncode}: "
                    + err[-1500:],
                )
                self.assertNotIn("Unable to use AOT", err)
                outputs[label] = proc.stdout or b""
            self.assertEqual(
                outputs["core-slim"], outputs["full"],
                msg="core-slim stdout must equal full-cache stdout",
            )
            self.assertEqual(
                outputs["uncached"], outputs["full"],
                msg="uncached stdout must equal cached stdout",
            )


class NegativeLegTests(unittest.TestCase):
    """Corrupt, forged, and out-of-contract inputs fail closed."""

    def test_unknown_and_empty_modes_refuse(self) -> None:
        for bad in ("colde2e", "WARM-JIT", "", "  ", "cold ", "full"):
            with self.assertRaises(ValueError, msg=f"mode={bad!r}"):
                bench.aot_training_profile_for_mode(bad)

    def test_aot_path_and_dimension_refusals(self) -> None:
        with self.assertRaises(ValueError):
            leyden.check_safe_path_token("../evil.aot", ".aot")
        with self.assertRaises(ValueError):
            leyden.check_safe_path_token("cache/app.aotconf", ".aot")
        with self.assertRaises(ValueError):
            leyden.check_safe_path_token("cache/app with space.aot", ".aot")
        with self.assertRaises(ValueError):
            leyden.shared_aot_path(Path("/tmp/nonexistent"), "zz" * 32)
        self.assertIsNone(
            leyden.resolve_shared_cache(
                "java", Path("/tmp/nonexistent/x.jar"),
                Path("/tmp/nonexistent"),
                extra_jvm_flags=["-XX:AOTCache=/tmp/x.aot"],
            )
        )

    def test_aot_opt_outs_fall_back_gracefully(self) -> None:
        java = find_java25(self)
        with tempfile.TemporaryDirectory(prefix="wheelcold-off-") as work:
            self.assertIsNone(
                leyden.resolve_shared_cache(
                    java, Path(work) / "s.jar", Path(work) / "cache",
                    extra_jvm_flags=["-Dghcjvm.aot=false"],
                )
            )
            env = dict(os.environ)
            try:
                os.environ[leyden.AOT_DISABLE_ENV] = "1"
                helper, shared, cache = bench.suite_aot_state(
                    java=java, variant="temurin",
                    cache_dir=Path(work) / "off",
                    extra_jvm_flags=[], disabled=False,
                    training_profile="cold",
                )
                self.assertIsNone(shared)
                self.assertIsNone(cache)
            finally:
                os.environ.clear()
                os.environ.update(env)

    def test_slim_training_fails_closed_without_core_classes(self) -> None:
        # The RTS-only slim jar honestly lacks the core boot classes, so
        # the full boot-core turn must refuse loudly (no marker) rather
        # than archive an empty boot set.
        java = find_java25(self)
        rts, boot, bc = need_backend_inputs(self)
        with tempfile.TemporaryDirectory(prefix="wheelcold-closed-") as work:
            slim = leyden.assemble_shared_jar(
                rts, boot, bc, Path(work) / "slim.jar", include_boot=False
            )
            proc = subprocess.run(
                [java, "-cp", str(slim),
                 "ghcjvm.rts.Main", "--train-boot-core"],
                stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                timeout=QUICK_TIMEOUT, env=clean_env(),
            )
            out = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertNotIn("aot-warmup-ok", out)
            self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
