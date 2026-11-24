# SPDX-License-Identifier: Apache-2.0
"""Default RTS + boot-archive Project Leyden -XX:AOTCache (Wave 19-5).

Acceptance for the TODO line 97 slice: a content-hashed JDK 25 Leyden
``-XX:AOTCache`` over RTS + ``boot-archive`` is built once
(``ghcjvm.rts.AotWarmupMain`` training entrypoint), then every downstream
compiled Haskell program maps it on the appended ``-cp`` prefix
(``-cp <shared>:<program> -Dghcjvm.app.jar=<program>
ghcjvm.rts.JarMain``) with byte-identical stdout/exit codes and measured
cold-start savings. Opt-outs (``GHC_JVM_NO_AOT=1``,
``-Dghcjvm.aot=false``), JDK fingerprint mismatches, and runtimes without
Leyden support (pre-25 GraalVM per the support probe) fall
back to plain ``-jar`` launches with zero warnings (``INV-COMP-003``);
GraalVM 25+ trains and maps the same shared cache.

Legs that only exercise the Python policy run anywhere. Legs that train
a real cache or run a compiled Haskell binary need a JDK 25 with Leyden
and the repository compile chain, and SKIP LOUDLY when absent (never
acceptance).
"""
from __future__ import annotations

import os
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "benchmarks" / "harness"))
sys.path.insert(0, str(ROOT / "tests" / "e2e"))
from agent_env import sanitize_env  # noqa: E402

import leyden_aot_cache as leyden  # noqa: E402

RTS_SRC = ROOT / "jvm" / "rts" / "src"
LAUNCHER_C = ROOT / "jvm" / "rts" / "native" / "ghcjvm_launcher.c"
BOOT_JAR = ROOT / ".build" / "boot-archive" / "boot-archive.jar"
BC_JAR = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
COMPILER_TEST_CLASSES = ROOT / ".build" / "jvm" / "compiler-test"

QUICK_TIMEOUT = 120
TRAIN_TIMEOUT = 900
RUN_TIMEOUT = 300

HELLO_SRC = (
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello Leyden!"\n'
)


def find_java(test: unittest.TestCase) -> str:
    """A working JDK 25 `java` with Leyden, or a LOUD skip (never acceptance)."""
    candidates: list[str] = []
    home = os.environ.get("JAVA_HOME")
    if home:
        candidates.append(str(Path(home) / "bin" / "java"))
    found = shutil.which("java")
    if found:
        candidates.append(found)
    for java in candidates:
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
        if "graal" in blob.lower():
            continue
        try:
            probe = subprocess.run(
                [java, "-XX:AOTMode=record"],
                capture_output=True, timeout=QUICK_TIMEOUT,
            )
        except OSError:
            continue
        # The refusal line lands on stdout or stderr depending on the
        # launcher shim; scan both.
        out = ((probe.stdout or b"") + (probe.stderr or b"")).decode(
            "utf-8", "replace")
        if "AOTCacheOutput" in out or "AOTConfiguration" in out:
            return java
    test.skipTest(
        "SKIP (NOT ACCEPTANCE): no JDK 25 java with Project Leyden "
        f"(tried {candidates or ['<none found>']})"
    )
    raise AssertionError("unreachable")


def find_javac(test: unittest.TestCase) -> str:
    found = shutil.which("javac")
    if found is not None:
        try:
            proc = subprocess.run(
                [found, "-version"], capture_output=True, timeout=QUICK_TIMEOUT
            )
        except OSError:
            proc = None
        if proc is not None and proc.returncode == 0:
            return found
    test.skipTest("SKIP (NOT ACCEPTANCE): no javac on PATH")
    raise AssertionError("unreachable")


def find_cc(test: unittest.TestCase) -> str:
    for name in ("cc", "clang", "gcc"):
        found = shutil.which(name)
        if found is not None:
            return found
    test.skipTest("SKIP (NOT ACCEPTANCE): no C compiler on PATH")
    raise AssertionError("unreachable")


def need_inputs(test: unittest.TestCase) -> Path:
    """Shared-JAR inputs (RTS + boot + bcprov), or a LOUD skip."""
    missing = []
    if RTS_JAR.is_file():
        rts: Path | None = RTS_JAR
    elif RTS_CLASSES.is_dir() and any(RTS_CLASSES.rglob("*.class")):
        rts = RTS_CLASSES
    else:
        rts = None
        missing.append(".build/jvm/ghc-jvm-rts.jar or .build/jvm/rts")
    for path, label in ((BOOT_JAR, ".build/boot-archive/boot-archive.jar"),
                        (BC_JAR, ".build/deps/bcprov-jdk18on-1.83.jar")):
        if not path.is_file():
            missing.append(label)
    if missing or rts is None:
        test.skipTest(
            "SKIP (NOT ACCEPTANCE): shared-JAR inputs missing: "
            + ", ".join(missing)
            + " (run make rts-build-fast first)"
        )
    assert rts is not None
    return rts


def clean_env() -> dict[str, str]:
    """Sanitized environment with every AOT knob unset (hermetic default)."""
    env = sanitize_env()
    for key in ("GHC_JVM_AOT_CACHE", "GHC_JVM_SHARED_JAR",
                "GHC_JVM_NO_AOT", "GHC_JVM_AOT_CACHE_DIR",
                "GHCJVM_NO_COMPACT_HEADERS", "XDG_CACHE_HOME"):
        env.pop(key, None)
    return env


class SharedCacheKeyTests(unittest.TestCase):
    """Content-hash key policy: pure Python, runs anywhere."""

    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="w19-key-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)
        self.env = clean_env()

    _fake_java_count = 0

    def _fake_java(self, version_line: str) -> str:
        SharedCacheKeyTests._fake_java_count += 1
        script = self.base / f"fake-java-{SharedCacheKeyTests._fake_java_count}"
        script.write_text(
            "#!/bin/sh\n"
            f"echo '{version_line}' >&2\n",
            encoding="utf-8",
        )
        script.chmod(0o755)
        return str(script)

    def test_key_stable_and_compact_sensitive(self) -> None:
        jar = self.base / "s.jar"
        jar.write_bytes(b"shared-bytes")
        java = self._fake_java('openjdk full version "25.0.3+9-LTS"')
        k1 = leyden.shared_cache_key(java, jar, compact=True)
        k2 = leyden.shared_cache_key(java, jar, compact=True)
        self.assertEqual(k1, k2)
        self.assertEqual(len(k1), 64)
        k3 = leyden.shared_cache_key(java, jar, compact=False)
        self.assertNotEqual(k1, k3)
        k_zgc = leyden.shared_cache_key(
            java, jar, compact=True, extra_jvm_flags=["-XX:+UseZGC"]
        )
        self.assertNotEqual(
            k1, k_zgc, "collector/oop-layout change (-XX:+UseZGC) must miss the G1 cache"
        )
        k_warm = leyden.shared_cache_key(
            java, jar, compact=True, training_profile="warm"
        )
        self.assertNotEqual(
            k1, k_warm, "warm RTS-only profile must miss the cold boot-preloaded cache"
        )
        with self.assertRaises(ValueError):
            leyden.shared_cache_key(java, jar, compact=True, training_profile="bogus")

    def test_key_follows_jdk_and_jar(self) -> None:
        jar = self.base / "s.jar"
        jar.write_bytes(b"shared-bytes")
        java1 = self._fake_java('openjdk full version "25.0.3+9-LTS"')
        java2 = self._fake_java('openjdk full version "25.0.4+9-LTS"')
        k1 = leyden.shared_cache_key(java1, jar, compact=True)
        k2 = leyden.shared_cache_key(java2, jar, compact=True)
        self.assertNotEqual(k1, k2, "JDK fingerprint mismatch must miss the cache")
        jar.write_bytes(b"shared-bytes-changed")
        k3 = leyden.shared_cache_key(java1, jar, compact=True)
        self.assertNotEqual(k1, k3, "shared-JAR change must miss the cache")

    def test_key_paths_rejected(self) -> None:
        with self.assertRaises(ValueError):
            leyden.shared_jar_path(self.base, "not-a-key")
        with self.assertRaises(ValueError):
            leyden.shared_aot_path(self.base, "zz" * 32)

    def test_dimension_disabled(self) -> None:
        self.assertFalse(leyden.aot_dimension_disabled([]))
        self.assertFalse(leyden.aot_dimension_disabled(None))
        os_env = dict(os.environ)
        try:
            os.environ["GHC_JVM_NO_AOT"] = "1"
            self.assertTrue(leyden.aot_dimension_disabled([]))
            os.environ["GHC_JVM_NO_AOT"] = "yes"
            self.assertTrue(leyden.aot_dimension_disabled([]))
            del os.environ["GHC_JVM_NO_AOT"]
            self.assertFalse(leyden.aot_dimension_disabled([]))
        finally:
            os.environ.clear()
            os.environ.update(os_env)
        self.assertTrue(
            leyden.aot_dimension_disabled(["-Dghcjvm.aot=false"]))
        self.assertFalse(
            leyden.aot_dimension_disabled(["-Dghcjvm.aot=true"]))

    def test_resolve_none_when_absent_or_disabled(self) -> None:
        jar = self.base / "s.jar"
        jar.write_bytes(b"x")
        java = self._fake_java('openjdk full version "25.0.3+9-LTS"')
        # No cache built yet: graceful None (fingerprint-miss shape).
        self.assertIsNone(
            leyden.resolve_shared_cache(java, jar, self.base / "cache"))
        os_env = dict(os.environ)
        try:
            os.environ["GHC_JVM_NO_AOT"] = "1"
            self.assertIsNone(
                leyden.resolve_shared_cache(java, jar, self.base / "cache"))
        finally:
            os.environ.clear()
            os.environ.update(os_env)

    def test_cached_argv_shape(self) -> None:
        argv = leyden.cached_program_argv(
            "java", Path("/c/shared.jar"), Path("/p/prog.jar"),
            Path("/c/x.aot"),
            jvm_flags=["-Xmx1g"], profile_flags=["-Dghcjvm.profile=native"],
            program_args=["hello"], tmpdir="{work}",
        )
        self.assertEqual(argv[0], "java")
        self.assertIn("-XX:AOTCache=/c/x.aot", argv)
        cp = argv[argv.index("-cp") + 1]
        self.assertTrue(cp.startswith("/c/shared.jar"),
                        f"recorded -cp prefix must come first: {cp}")
        self.assertIn("-Dghcjvm.app.jar=/p/prog.jar", argv)
        self.assertEqual(argv[-2:], ["ghcjvm.rts.JarMain", "hello"])

    def test_launcher_env(self) -> None:
        env = leyden.launcher_env_for_aot(Path("/c/x.aot"), Path("/c/s.jar"))
        self.assertEqual(env, {"GHC_JVM_AOT_CACHE": "/c/x.aot",
                               "GHC_JVM_SHARED_JAR": "/c/s.jar"})


class LeydenSupportProbeTests(unittest.TestCase):
    """Leyden CLI support probe: pure policy, runs anywhere (fake javas)."""

    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="w19-probe-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)

    _fake_count = 0

    def _fake_probe_java(self, version_blob: str, record_blob: str) -> str:
        LeydenSupportProbeTests._fake_count += 1
        script = self.base / f"fake-probe-{LeydenSupportProbeTests._fake_count}"
        script.write_text(
            "#!/bin/sh\n"
            'if [ "$1" = "-XX:AOTMode=record" ]; then\n'
            f"  echo '{record_blob}' >&2\n"
            "  exit 1\n"
            "fi\n"
            f"echo '{version_blob}' >&2\n"
            "exit 0\n",
            encoding="utf-8",
        )
        script.chmod(0o755)
        return str(script)

    def test_probe_accepts_graal_25(self) -> None:
        java = self._fake_probe_java(
            "openjdk version \"25.0.2\" 2026-01-20\n"
            "OpenJDK Runtime Environment GraalVM CE 25.0.2+10.1",
            "At least one of AOTCacheOutput and AOTConfiguration must be "
            "specified when using -XX:AOTMode=record",
        )
        self.assertTrue(leyden.is_graal_java(java))
        self.assertTrue(leyden.leyden_aot_supported(java))

    def test_probe_rejects_graal_without_leyden(self) -> None:
        java = self._fake_probe_java(
            "openjdk version \"21.0.2\" 2024-01-16\n"
            "OpenJDK Runtime Environment GraalVM CE 21.0.2+13.1",
            "Unrecognized VM option 'AOTMode=record'",
        )
        self.assertTrue(leyden.is_graal_java(java))
        self.assertFalse(leyden.leyden_aot_supported(java))

    def test_probe_keeps_non_graal_capable(self) -> None:
        java = self._fake_probe_java(
            'openjdk full version "25.0.3+9-LTS"',
            "Unrecognized VM option 'AOTMode=record'",
        )
        self.assertFalse(leyden.is_graal_java(java))
        # Historical behavior: non-Graal runtimes are assumed capable
        # (training still fails closed on a genuinely incapable JDK).
        self.assertTrue(leyden.leyden_aot_supported(java))

    def test_probe_keeps_missing_java_historical(self) -> None:
        # An unresolvable binary is not provably Graal, so the probe keeps
        # the historical non-Graal answer (fail-closed happens later: the
        # fingerprint cannot resolve and training refuses to run).
        missing = str(self.base / "no-such-java")
        self.assertFalse(leyden.is_graal_java(missing))
        self.assertTrue(leyden.leyden_aot_supported(missing))


class LeydenCliPrefixTests(unittest.TestCase):
    """Per-program CLI in-process prefix: pure policy, runs anywhere."""

    def test_prefix_pins_in_process_compact_shape(self) -> None:
        prefix = leyden.leyden_cli_prefix([])
        self.assertEqual(
            prefix,
            ["-Xrs", "-Dghcjvm.reexec.xrs=true",
             "--enable-native-access=ALL-UNNAMED",
             "-XX:+UseCompactObjectHeaders"],
        )

    def test_prefix_honors_explicit_polarity(self) -> None:
        # An explicit user polarity is honored, never duplicated: it rides
        # in run_jvm's jvm_flags, not in the prefix.
        minus = leyden.leyden_cli_prefix(["-XX:-UseCompactObjectHeaders"])
        self.assertNotIn("-XX:+UseCompactObjectHeaders", minus)
        self.assertNotIn("-XX:-UseCompactObjectHeaders", minus)
        plus = leyden.leyden_cli_prefix(
            ["-Xmx1g", "-XX:+UseCompactObjectHeaders"])
        self.assertNotIn("-XX:+UseCompactObjectHeaders", plus)
        self.assertNotIn("-XX:-UseCompactObjectHeaders", plus)

    def test_prefix_honors_compact_opt_out_env(self) -> None:
        os_env = dict(os.environ)
        try:
            os.environ["GHCJVM_NO_COMPACT_HEADERS"] = "1"
            prefix = leyden.leyden_cli_prefix([])
            self.assertIn("-XX:-UseCompactObjectHeaders", prefix)
            self.assertNotIn("-XX:+UseCompactObjectHeaders", prefix)
        finally:
            os.environ.clear()
            os.environ.update(os_env)


class SharedJarAssemblyTests(unittest.TestCase):
    """Deterministic shared-JAR assembly (needs the .build inputs)."""

    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="w19-shared-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)

    def test_assemble_deterministic(self) -> None:
        rts = need_inputs(self)
        out1 = self.base / "a.jar"
        out2 = self.base / "b.jar"
        leyden.assemble_shared_jar(rts, BOOT_JAR, BC_JAR, out1)
        leyden.assemble_shared_jar(rts, BOOT_JAR, BC_JAR, out2)
        self.assertEqual(leyden.sha256_file(out1), leyden.sha256_file(out2))

    def test_assemble_contents(self) -> None:
        rts = need_inputs(self)
        out = self.base / "shared.jar"
        leyden.assemble_shared_jar(rts, BOOT_JAR, BC_JAR, out)
        with zipfile.ZipFile(out) as jar:
            names = set(jar.namelist())
        self.assertIn("ghcjvm/rts/JarMain.class", names)
        self.assertIn("ghcjvm/rts/AotWarmupMain.class", names)
        self.assertIn("hs/ghc-internal/GHC/Internal/Base.class", names)
        bcprov = [n for n in names if n.startswith("org/bouncycastle/")]
        self.assertTrue(bcprov, "bcprov classes must be merged")
        self.assertNotIn("module-info.class", names)
        with zipfile.ZipFile(out) as jar:
            manifest = jar.read("META-INF/MANIFEST.MF").decode("ascii")
        self.assertIn("Manifest-Version: 1.0", manifest)
        self.assertNotIn("Main-Class", manifest)


class SharedCacheTrainingTests(unittest.TestCase):
    """Record/create the shared cache on Temurin 25 (needs JDK + inputs)."""

    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="w19-train-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)
        self.env = clean_env()

    def test_ensure_builds_and_reuses(self) -> None:
        java = find_java(self)
        rts = need_inputs(self)
        cache_dir = self.base / "cache"
        shared = leyden.assemble_shared_jar(
            rts, BOOT_JAR, BC_JAR, cache_dir / "inputs.jar")
        before = time.perf_counter()
        aot = leyden.ensure_shared_cache(
            java, shared, cache_dir,
            extra_jvm_flags=["-Xmx1g", "-XX:ActiveProcessorCount=4",
                             "-XX:-DontCompileHugeMethods"],
            timeout_s=TRAIN_TIMEOUT,
        )
        elapsed = time.perf_counter() - before
        print(f"\nshared cache built in {elapsed:.1f}s: {aot} "
              f"({aot.stat().st_size}B)")
        self.assertTrue(aot.is_file() and aot.stat().st_size > 0)
        key = leyden.shared_cache_key(java, shared, compact=True)
        self.assertEqual(aot, leyden.shared_aot_path(cache_dir, key))
        mtime = aot.stat().st_mtime_ns
        again = leyden.ensure_shared_cache(
            java, shared, cache_dir,
            extra_jvm_flags=["-Xmx1g", "-XX:ActiveProcessorCount=4",
                             "-XX:-DontCompileHugeMethods"],
            timeout_s=TRAIN_TIMEOUT,
        )
        self.assertEqual(again, aot)
        self.assertEqual(again.stat().st_mtime_ns, mtime)


class DownstreamParityAndSpeedupTests(unittest.TestCase):
    """Downstream Haskell binary: parity, mapping proof, measured speedup."""

    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="w19-down-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)
        self.env = clean_env()

    def _build_hello(self, java: str) -> Path:
        from compile_adapters import (
            FULL_BACKEND_FRONTEND,
            FullBackendDriver,
            package_self_contained_jar,
        )
        if not FULL_BACKEND_FRONTEND.is_file():
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): frontend binary missing "
                f"({FULL_BACKEND_FRONTEND})"
            )
        if not COMPILER_TEST_CLASSES.is_dir():
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): compiler-test classes missing "
                f"({COMPILER_TEST_CLASSES}); run make compiler-test-build-fast"
            )
        src = self.base / "src"
        src.mkdir()
        (src / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        jstg = self.base / "jstg"
        ghc_obj = self.base / "ghc-obj"
        frontend = subprocess.run(
            [str(FULL_BACKEND_FRONTEND), "--jstg-out", str(jstg),
             "-no-link", "-outputdir", str(ghc_obj),
             "-O1", str(src / "Main.hs")],
            cwd=str(src), env=self.env,
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(frontend.returncode, 0, frontend.stderr[-2000:])
        emitted = sorted(jstg.glob("*.jstg.json"))
        self.assertTrue(emitted, "frontend produced no JSTG")
        drv = FullBackendDriver(java=java)
        try:
            drv.start(timeout=RUN_TIMEOUT)
            resp = drv.compile("hello", emitted, self.base / "raw.jar")
        finally:
            drv.stop()
        self.assertEqual(resp.get("status"), "ok",
                         str(resp.get("message"))[:2000])
        out = self.base / "hello.jar"
        package_self_contained_jar(self.base / "raw.jar", out)
        return out

    def _run(self, argv: list[str], env_extra: dict[str, str] | None = None,
             timeout: float = RUN_TIMEOUT) -> subprocess.CompletedProcess[str]:
        env = dict(self.env)
        if env_extra:
            env.update(env_extra)
        return subprocess.run(
            argv, cwd=self.base, env=env,
            capture_output=True, text=True, timeout=timeout,
        )

    def _ergonomics(self) -> list[str]:
        return ["-Xmx1g", "-XX:ActiveProcessorCount=4",
                "-XX:-DontCompileHugeMethods",
                "-XX:+UseCompactObjectHeaders"]

    def test_parity_mapping_and_speedup(self) -> None:
        java = find_java(self)
        rts = need_inputs(self)
        hello = self._build_hello(java)
        cache_dir = self.base / "cache"
        shared = leyden.assemble_shared_jar(
            rts, BOOT_JAR, BC_JAR, cache_dir / "inputs.jar")
        aot = leyden.ensure_shared_cache(
            java, shared, cache_dir,
            extra_jvm_flags=["-Xmx1g", "-XX:ActiveProcessorCount=4",
                             "-XX:-DontCompileHugeMethods"],
            timeout_s=TRAIN_TIMEOUT,
        )
        flags = [*self._ergonomics()]
        plain = [java, "-Xrs", "-Dghcjvm.reexec.xrs=true",
                 "-Djava.io.tmpdir=" + str(self.base / "tmp-plain"),
                 "-Dghcjvm.profile=native", "-Dghcjvm.allowUserFfi=true",
                 "--enable-native-access=ALL-UNNAMED",
                 *flags, "-jar", str(hello)]
        cached = leyden.cached_program_argv(
            java, shared, hello, aot, jvm_flags=flags,
            profile_flags=["-Dghcjvm.profile=native",
                           "-Dghcjvm.allowUserFfi=true"],
            tmpdir=str(self.base / "tmp-cached"),
        )
        (self.base / "tmp-plain").mkdir(exist_ok=True)
        (self.base / "tmp-cached").mkdir(exist_ok=True)
        # Warm the page cache once per route from the same state.
        warm_plain = self._run(plain)
        warm_cached = self._run(cached)
        self.assertEqual(warm_plain.returncode, 0, warm_plain.stderr[-2000:])
        self.assertEqual(warm_cached.returncode, 0, warm_cached.stderr[-2000:])
        self.assertEqual(warm_cached.stdout, warm_plain.stdout,
                         "cached stdout must equal plain stdout")
        # Mapping proof: HotSpot must report the archive as used, with no
        # classpath/header refusal (the whole point of the exercise).
        probe = self._run([*cached[:1], "-Xlog:aot,cds", *cached[1:]])
        self.assertEqual(probe.returncode, 0, probe.stderr[-2000:])
        log = (probe.stdout + probe.stderr).lower()
        mapped = ("using aot-linked classes: true" in log
                  or "opened aot cache" in log
                  or "mapped static" in log
                  or "using aot" in log)
        refused = ("unable to map shared spaces" in log
                   or "classpath" in log and "mismatch" in log)
        self.assertTrue(mapped,
                        f"HotSpot must map the shared AOT cache; log tail="
                        f"{(probe.stdout + probe.stderr)[-2000:]}")
        self.assertFalse(refused, "AOT cache must not report a mismatch")
        # Parity + measured speedup over 10 ABBA-paired cold forks.
        plains: list[float] = []
        cacheds: list[float] = []
        for pair in range(10):
            order = (0, 1) if pair % 2 == 0 else (1, 0)
            samples: dict[int, float] = {}
            for side in order:
                start = time.perf_counter()
                proc = self._run(plain if side == 0 else cached)
                samples[side] = time.perf_counter() - start
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout, warm_plain.stdout)
            plains.append(samples[0])
            cacheds.append(samples[1])
        plain_ms = statistics.median(plains) * 1000.0
        cached_ms = statistics.median(cacheds) * 1000.0
        print(f"\ncold-start median over 10 paired forks: "
              f"plain_ms={plain_ms:.1f} cached_ms={cached_ms:.1f} "
              f"speedup={plain_ms / cached_ms:.2f}x")

    def test_fallbacks(self) -> None:
        java = find_java(self)
        rts = need_inputs(self)
        cache_dir = self.base / "cache"
        shared = leyden.assemble_shared_jar(
            rts, BOOT_JAR, BC_JAR, cache_dir / "inputs.jar")
        aot = leyden.ensure_shared_cache(
            java, shared, cache_dir,
            extra_jvm_flags=["-Xmx1g", "-XX:ActiveProcessorCount=4",
                             "-XX:-DontCompileHugeMethods"],
            timeout_s=TRAIN_TIMEOUT,
        )
        # GHC_JVM_NO_AOT=1: resolve to None (zero-warning fallback).
        env = dict(os.environ)
        try:
            os.environ["GHC_JVM_NO_AOT"] = "1"
            self.assertIsNone(leyden.resolve_shared_cache(java, shared, cache_dir))
            from compile_adapters import suite_aot_state
            _, no_shared, no_aot = suite_aot_state(
                java=java, variant="temurin", disabled=True)
            self.assertIsNone(no_shared)
            self.assertIsNone(no_aot)
        finally:
            os.environ.clear()
            os.environ.update(env)
        # JDK fingerprint mismatch: a different java resolves a different,
        # absent key.
        other = self.base / "other-java"
        other.write_text("#!/bin/sh\necho 'openjdk full version \"99.0.0-fake\"' >&2\n",
                         encoding="utf-8")
        other.chmod(0o755)
        self.assertIsNone(
            leyden.resolve_shared_cache(str(other), shared, cache_dir))
        # GraalVM guard: Temurin is not Graal, and the graal variant never
        # resolves a cache (INV-COMP-003).
        self.assertFalse(leyden.is_graal_java(java))
        from compile_adapters import suite_aot_state as suite_state
        _, graal_shared, graal_aot = suite_state(java=java, variant="graal")
        self.assertIsNone(graal_shared)
        self.assertIsNone(graal_aot)
        graal_home = os.environ.get("GRAALVM_HOME")
        if graal_home and Path(graal_home, "bin", "java").is_file():
            self.assertTrue(
                leyden.is_graal_java(str(Path(graal_home, "bin", "java"))))
        # Disabled runs stay byte-identical: plain -jar works regardless.
        hello = self._build_hello(java)
        proc = self._run([java, "-jar", str(hello)])
        self.assertEqual(proc.returncode, 0)
        self.assertIn("Hello Leyden!", proc.stdout)


PROBE_JAVA = """\
package ghcjvm.rts;
public final class AotProbe {
  private AotProbe() {}
  public static void main(String[] argv) {
    System.out.println("aotDisabled=" + Reexec.aotDisabled());
    String path = Reexec.resolveAotCachePath();
    System.out.println("aotCache=" + (path == null ? "null" : path));
  }
}
"""


class LauncherAndReexecAotTests(unittest.TestCase):
    """Thin launcher + Reexec AOT shapes (C compiler + javac only)."""

    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="w19-launch-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)
        self.env = clean_env()

    def _compile_launcher(self) -> Path:
        cc = find_cc(self)
        find_javac(self)
        exe = self.base / "probe"
        proc = subprocess.run(
            [cc, str(LAUNCHER_C), "-O2", "-std=c11", "-Wall", "-Wextra",
             "-Werror", '-DGHCJVM_JAR_REL_NAME="probe.jar"',
             "-o", str(exe)],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return exe

    def _probe_jar(self) -> tuple[Path, str]:
        javac = find_javac(self)
        java = find_java(self)
        srcdir = self.base / "psrc"
        classes = self.base / "pclasses"
        (srcdir / "ghcjvm" / "rts").mkdir(parents=True)
        (srcdir / "ghcjvm" / "rts" / "AotProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        for name in ("Reexec.java", "StartupTimings.java"):
            shutil.copy(RTS_SRC / "ghcjvm" / "rts" / name,
                        srcdir / "ghcjvm" / "rts" / name)
        classes.mkdir()
        proc = subprocess.run(
            [javac, "-d", str(classes),
             str(srcdir / "ghcjvm" / "rts" / "AotProbe.java"),
             str(srcdir / "ghcjvm" / "rts" / "Reexec.java"),
             str(srcdir / "ghcjvm" / "rts" / "StartupTimings.java")],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        jar = self.base / "probe.jar"
        manifest = ("Manifest-Version: 1.0\nMain-Class: ghcjvm.rts.AotProbe\n"
                    "Enable-Native-Access: ALL-UNNAMED\n\n")
        with zipfile.ZipFile(jar, "w", zipfile.ZIP_DEFLATED) as zf:
            zf.writestr("META-INF/MANIFEST.MF", manifest)
            for path in sorted(classes.rglob("*.class")):
                zf.write(path, path.relative_to(classes).as_posix())
        return jar, java

    def test_reexec_helpers(self) -> None:
        _jar, java = self._probe_jar()
        env = dict(self.env)
        proc = subprocess.run(
            [java, "-cp", str(self.base / "pclasses"), "ghcjvm.rts.AotProbe"],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("aotDisabled=false", proc.stdout)
        self.assertIn("aotCache=null", proc.stdout)
        env["GHC_JVM_NO_AOT"] = "1"
        proc = subprocess.run(
            [java, "-cp", str(self.base / "pclasses"), "ghcjvm.rts.AotProbe"],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertIn("aotDisabled=true", proc.stdout)
        del env["GHC_JVM_NO_AOT"]
        dummy = self.base / "x.aot"
        dummy.write_bytes(b"not-a-real-cache")
        env["GHC_JVM_AOT_CACHE"] = str(dummy)
        proc = subprocess.run(
            [java, "-cp", str(self.base / "pclasses"), "ghcjvm.rts.AotProbe"],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertIn(f"aotCache={dummy}", proc.stdout)
        env["GHC_JVM_AOT_CACHE"] = str(self.base / "missing.aot")
        proc = subprocess.run(
            [java, "-cp", str(self.base / "pclasses"), "ghcjvm.rts.AotProbe"],
            capture_output=True, text=True, timeout=QUICK_TIMEOUT, env=env,
        )
        self.assertIn("aotCache=null", proc.stdout)

    def test_launcher_forwards_cache_and_shared(self) -> None:
        exe = self._compile_launcher()
        jar, java = self._probe_jar()
        fakes = self.base / "fakebin"
        fakes.mkdir()
        for var in ("GHC_JVM_AOT_CACHE", "GHC_JVM_SHARED_JAR"):
            self.assertNotIn(var, self.env)
        # Inspect the exact exec argv via a fake java that echoes it.
        fake = fakes / "java"
        fake.write_text(
            "#!/bin/sh\n"
            'i=0; for a in "$@"; do echo "farg$i=$a"; i=$((i+1)); done\n',
            encoding="utf-8",
        )
        fake.chmod(0o755)
        run_env = dict(self.env)
        run_env["PATH"] = str(fakes) + os.pathsep + run_env.get("PATH", "")
        run_env.pop("JAVA_HOME", None)
        run_env.pop("GHC_JVM_JAVA", None)

        def echoed(extra: dict[str, str]) -> str:
            full = dict(run_env)
            full.update(extra)
            proc = subprocess.run(
                [str(exe), "hello"], cwd=self.base, env=full,
                capture_output=True, text=True, timeout=RUN_TIMEOUT,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            return proc.stdout

        out = echoed({})
        self.assertNotIn("AOTCache", out)
        self.assertIn("-jar", out)
        # Env cache: forwarded once before -jar.
        dummy = self.base / "x.aot"
        dummy.write_bytes(b"not-a-real-cache")
        out = echoed({"GHC_JVM_AOT_CACHE": str(dummy)})
        self.assertIn(f"-XX:AOTCache={dummy}", out)
        self.assertIn("-jar", out)
        self.assertNotIn("ghcjvm.rts.JarMain", out)
        # Disabled: suppressed with zero warnings.
        out = echoed({"GHC_JVM_AOT_CACHE": str(dummy),
                      "GHC_JVM_NO_AOT": "1"})
        self.assertNotIn("AOTCache", out)
        # Shared mode: -cp <shared>:<jar> + app.jar + JarMain.
        shared = self.base / "shared.jar"
        shared.write_bytes(b"fake-shared")
        out = echoed({"GHC_JVM_AOT_CACHE": str(dummy),
                      "GHC_JVM_SHARED_JAR": str(shared)})
        self.assertIn(f"-XX:AOTCache={dummy}", out)
        self.assertIn("-cp", out)
        self.assertIn(f"{shared}:{self.base / 'probe.jar'}", out)
        self.assertIn(f"-Dghcjvm.app.jar={self.base / 'probe.jar'}", out)
        self.assertIn("ghcjvm.rts.JarMain", out)
        values = [line.split("=", 1)[1] for line in out.splitlines()
                  if line.startswith("farg")]
        self.assertNotIn("-jar", values)
        # Malformed cache path: silent fallback to -jar.
        out = echoed({"GHC_JVM_AOT_CACHE": str(self.base / "x.jar")})
        self.assertNotIn("AOTCache", out)
        # Real JVM proof: the env cache forwards into the launch while the
        # probe still exits 0 (HotSpot logs the unusable dummy cache but
        # runs the program; the child observes the env pointer verbatim).
        probe_env = dict(self.env)
        probe_env["GHC_JVM_AOT_CACHE"] = str(dummy)
        probe_env["GHC_JVM_JAVA"] = java
        proc = subprocess.run(
            [str(exe)], cwd=self.base, env=probe_env,
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn("aotDisabled=false", proc.stdout)
        self.assertIn(f"aotCache={dummy}", proc.stdout)


if __name__ == "__main__":
    unittest.main()
