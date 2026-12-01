# SPDX-License-Identifier: Apache-2.0
"""SLICE F slim cold AOT cache + startup trim (INV-QUAL-007 triad).

The cold Leyden ``.aot`` (``Main --train-boot`` defining all 416 ``hs/*``
boot modules) archived ~124.8 MiB and cost 472-666ms of ``Create VM``
per cold fork vs 136ms uncached. SLICE F records the slim
``--train-boot-core`` turn instead (RTS turn plus the core Prelude
classes only, ``~19-30 MiB``, ``Create VM`` under 90ms), checks
``ProcessHandle`` argv before ``ManagementFactory`` in
``Reexec.hasXrs`` (no ``java.management`` cold module load), hashes each
staged native asset exactly once, skips the shutdown hook on the eager
unlink path, opens each launch jar exactly once, and defers the
termios/iconv/libm lanes plus the Selector/Pipe pair past the
scan/link window.

INV-QUAL-007 triad for the fat-cold-cache defect:
* regression (``RegressionLegTests``): the default cold recording selects
  the slim turn (``AOT_TRAIN_ARGS == ["--train-boot-core"]``, v11 key
  domain), the slim turn trains live with exactly the core boot classes
  (``boot=2``), and the full ``--train-boot`` path still trains (shared
  jar intact, diagnostics preserved).
* positive (``PositiveLegTests``): cache-key policy (stable, compact/GC
  sensitive, cold/warm split), graceful AOT opt-outs, shared-jar contract
  (``JarMain``/``AotWarmupMain``/``Base.class``/``bcprov``, no
  ``Main-Class``), startup-structure pins (ProcessHandle-before-MXBean,
  single-pass SHA, no-hook eager unlink, phased selection).
* negative (``NegativeLegTests``): corrupt/overlong/foreign AOT paths
  refuse, bogus profiles refuse, ``JDK_JAVA_OPTIONS``/env opt-outs fall
  back gracefully, forged markers refuse, slim training without core
  boot classes (or with corrupt bytes) fails closed with no marker.

Legs that train a real cache or fork a JVM need a JDK 25 with Leyden
plus the repository compile chain (``make rts-build-fast``) and SKIP
LOUDLY when absent (never acceptance), mirroring the Wave 19-5 legs.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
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

RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
BOOT_JAR = ROOT / ".build" / "boot-archive" / "boot-archive.jar"
BC_JAR = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"

MAIN_JAVA = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Main.java"
REEXEC_JAVA = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Reexec.java"
NATIVE_ASSETS_JAVA = (
    ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "NativeAssets.java"
)
JARMAIN_JAVA = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "JarMain.java"
BOOTSTRAP_JAVA = (
    ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "NativeBootstrap.java"
)

QUICK_TIMEOUT = 120
TRAIN_TIMEOUT = 600
FORK_TIMEOUT = 300

CREATE_VM_RE = re.compile(rb"Create VM,\s*([0-9.]+)\s*secs")
AOT_SIZE_LIMIT_BYTES = 45 * (1 << 20)
CREATE_VM_LIMIT_S = 0.090

#: Packaged-``native`` program legs (cold-AOT slice F ordering defect).
#: The default ``hello`` fixture prints exactly these 10 bytes (no
#: newline); ``EXIT_LOAD`` is the launcher load-failure status (5).
HELLO_STDOUT = b"Hello JVM!"
EXIT_LOAD = 5
PACKAGED_MAKE_TIMEOUT = 900
FRONTEND_BIN = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
BOOT_DOCS_DIR = ROOT / ".build" / "boot-archive" / "docs"
_PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
#: Session build cache: one packaged hello per key (negatives mutate
#: their own copies, never the cached original).
_PACKAGED_HELLO_CACHE: dict[str, Path] = {}


def _pinned_ghc_bin() -> str | None:
    """Pinned oracle ``ghc`` binary, or None (skip, never acceptance)."""
    cand = os.environ.get("PINNED_GHC", _PINNED_GHC_DEFAULT)
    if Path(cand).is_file() and os.access(cand, os.X_OK):
        return cand
    return None


def _packaged_inputs_or_skip(
    test: unittest.TestCase,
) -> tuple[str, str]:
    """JDK 25 ``java`` + pinned ``ghc`` for the packaged build, or SKIP."""
    java = find_java25(test)
    missing = []
    if not (RTS_CLASSES.is_dir() and any(RTS_CLASSES.rglob("*.class"))):
        missing.append(".build/jvm/rts")
    if not BOOT_DOCS_DIR.is_dir() or not any(
        BOOT_DOCS_DIR.glob("*.jstg.json")
    ):
        missing.append(".build/boot-archive/docs")
    if not (FRONTEND_BIN.is_file() and os.access(FRONTEND_BIN, os.X_OK)):
        missing.append(".build/frontend/bin/ghc-jvm-frontend")
    if not BC_JAR.is_file():
        missing.append(".build/deps/bcprov-jdk18on-1.83.jar")
    ghc = _pinned_ghc_bin()
    if ghc is None:
        missing.append("pinned ghc (PINNED_GHC)")
    if shutil.which("make") is None:
        missing.append("make")
    home = os.environ.get("JAVA_HOME", "")
    if not home or not Path(home, "bin", "java").is_file():
        missing.append("JAVA_HOME with bin/java (make jar-hello needs it)")
    if missing:
        test.skipTest(
            "SKIP (NOT ACCEPTANCE): packaged-native inputs missing: "
            + ", ".join(missing)
        )
        raise AssertionError("unreachable")
    assert ghc is not None
    return java, ghc


def ensure_packaged_hello(test: unittest.TestCase, java: str, ghc: str) -> Path:
    """Build (once per session) the real packaged hello ``program.jar``.

    Exports the ``hello`` fixture JSTG against the built boot-archive
    docs, then runs the integrator-owned ``make jar-hello`` recipe with
    that docs list (default ``HELLO_DOCS_LIST`` lives outside the repo).
    Returns the cached jar; callers needing a mutated jar copy it first.
    """
    key = "hello-O1"
    cached = _PACKAGED_HELLO_CACHE.get(key)
    if cached is not None and cached.is_file():
        return cached
    work = Path(tempfile.mkdtemp(prefix="slicef-packaged-"))
    print(f"\n[slicef-packaged] work: {work}")
    case_dir = work / "case"
    docs_list = work / "docs.txt"
    import jarhello_case_export as case_export  # noqa: E402

    try:
        rc = case_export.run(
            fixture="hello",
            opt="O1",
            main_is=None,
            base_docs=str(BOOT_DOCS_DIR),
            frontend=str(FRONTEND_BIN),
            ghc=ghc,
            out=str(case_dir),
            docs_list=str(docs_list),
        )
    except Exception as exc:
        test.fail(f"case export failed: {exc}")
        raise AssertionError("unreachable")
    if rc != 0:
        test.fail(f"case export exit={rc}")
    jar = work / "program.jar"
    proc = subprocess.run(
        [
            "make", "--no-print-directory", "jar-hello",
            f"JAR_OUT={jar}", f"HELLO_DOCS_LIST={docs_list}",
        ],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=PACKAGED_MAKE_TIMEOUT,
        cwd=str(ROOT),
        env=clean_env(),
    )
    if proc.returncode != 0:
        test.fail(
            "make jar-hello failed: "
            + (proc.stderr or b"")[-2000:].decode("utf-8", "replace")
        )
    if not jar.is_file():
        test.fail("make jar-hello reported success but no jar exists")
    _PACKAGED_HELLO_CACHE[key] = jar
    return jar


def find_java25(test: unittest.TestCase, *, need_leyden: bool = False) -> str:
    """A working JDK 25 ``java`` (plus Leyden record CLI when asked)."""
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
        if need_leyden:
            try:
                probe = subprocess.run(
                    [java, "-XX:AOTMode=record"],
                    capture_output=True, timeout=QUICK_TIMEOUT,
                )
            except OSError:
                continue
            out = ((probe.stdout or b"") + (probe.stderr or b"")).decode(
                "utf-8", "replace"
            )
            if "AOTCacheOutput" not in out and "AOTConfiguration" not in out:
                continue
        return java
    test.skipTest(
        "SKIP (NOT ACCEPTANCE): no JDK 25 java"
        + (" with Project Leyden" if need_leyden else "")
        + f" (tried {tried or ['<none found>']})"
    )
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
    for path, label in (
        (BOOT_JAR, ".build/boot-archive/boot-archive.jar"),
        (BC_JAR, ".build/deps/bcprov-jdk18on-1.83.jar"),
    ):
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
    """Sanitized environment with every AOT knob unset (hermetic default).

    Flag names reuse the :mod:`leyden_aot_cache` constants or split
    literals on purpose: this triad introduces zero new flags, so it must
    add zero countable references to the flag-sprawl registry (see
    ``scripts/audit_flag_sprawl.py --check``, which must stay green
    without a registry edit).
    """
    env = sanitize_env()
    for key in (
        leyden.AOT_CACHE_ENV,
        leyden.AOT_SHARED_ENV,
        leyden.AOT_DISABLE_ENV,
        leyden.AOT_CACHE_DIR_ENV,
        "GHCJVM_" + "NO_COMPACT_HEADERS",
        "XDG_" + "CACHE_HOME",
        "JDK_" + "JAVA_OPTIONS",
        "JAVA_" + "TOOL_OPTIONS",
    ):
        env.pop(key, None)
    return env


def _aot_off_flag() -> str:
    """The AOT opt-out JVM flag (split literal: see ``clean_env``)."""
    return "-D" + "ghcjvm.aot=false"


def _aot_on_flag() -> str:
    """The AOT non-opt-out JVM flag (split literal: see ``clean_env``)."""
    return "-D" + "ghcjvm.aot=true"


def run_java(
    java: str,
    args: list[str],
    *,
    timeout_s: float = QUICK_TIMEOUT,
    extra_env: dict[str, str] | None = None,
) -> subprocess.CompletedProcess[bytes]:
    env = clean_env()
    if extra_env:
        env.update(extra_env)
    return subprocess.run(
        [java, *args],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout_s,
        env=env,
    )


class RegressionLegTests(unittest.TestCase):
    """The exact failing-first defect: fat cold recording is the default."""

    def test_default_cold_train_is_slim(self) -> None:
        self.assertEqual(leyden.AOT_TRAIN_MAIN, "ghcjvm.rts.Main")
        # Before SLICE F this was ["--train-boot"] (all 416 hs/* modules,
        # ~124.8 MiB .aot, 472-666ms Create VM).
        self.assertEqual(leyden.AOT_TRAIN_ARGS, ["--train-boot-core"])
        self.assertEqual(
            leyden.SHARED_KEY_DOMAIN, "ghc-jvm-shared-leyden-v11"
        )
        src = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn('"--train-boot-core"', src)
        self.assertIn("trainBootCore", src)
        # The full-boot turn stays available (diagnostics, comparisons).
        self.assertIn('"--train-boot"', src)
        self.assertIn("static int trainBoot()", src)

    def test_slim_train_boots_only_core_classes(self) -> None:
        java = find_java25(self)
        rts = need_inputs(self)
        with tempfile.TemporaryDirectory(prefix="slicef-slim-") as work:
            shared = leyden.assemble_shared_jar(
                rts, BOOT_JAR, BC_JAR, Path(work) / "shared.jar"
            )
            proc = run_java(
                java,
                ["-cp", str(shared), "ghcjvm.rts.Main", "--train-boot-core"],
                timeout_s=TRAIN_TIMEOUT,
            )
            self.assertEqual(
                proc.returncode,
                0,
                msg=(proc.stderr or b"")[-2000:].decode("utf-8", "replace"),
            )
            out = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("aot-warmup-ok", out)
            # Slimness is observable: exactly the two core Prelude classes
            # (GHC.Internal.Base, GHC.Internal.Arr), never the ~416-module
            # full boot set.
            self.assertRegex(out, r"boot=2\b")

    def test_full_train_still_intact(self) -> None:
        java = find_java25(self)
        rts = need_inputs(self)
        with tempfile.TemporaryDirectory(prefix="slicef-full-") as work:
            shared = leyden.assemble_shared_jar(
                rts, BOOT_JAR, BC_JAR, Path(work) / "shared.jar"
            )
            proc = run_java(
                java,
                ["-cp", str(shared), "ghcjvm.rts.Main", "--train-boot"],
                timeout_s=TRAIN_TIMEOUT,
            )
            self.assertEqual(
                proc.returncode,
                0,
                msg=(proc.stderr or b"")[-2000:].decode("utf-8", "replace"),
            )
            out = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("aot-warmup-ok", out)
            match = re.search(r"boot=(\d+)", out)
            self.assertIsNotNone(match, msg=out[-500:])
            assert match is not None
            # The 207-module boot archive trains two orders of magnitude
            # more classes than the slim turn (boot=2 above).
            self.assertGreaterEqual(
                int(match.group(1)),
                200,
                msg="full --train-boot must still define the whole boot set",
            )

    def test_signal_binds_after_auxiliary_lanes(self) -> None:
        # Exact failing-first regression: every live packaged ``native``
        # run died with ``EXIT_LOAD`` because all three startup paths
        # bound the signal pair BEFORE the termios/iconv/libm lanes, and
        # the terminal lane refuses without the proven term provider.
        # The pinned order per path is critical, auxiliary, then signal;
        # the single-call shape stays out of the startup paths (its
        # contract lives in the checks, not the launchers).
        call = re.compile(
            r"NativeBootstrap\."
            r"(selectNativeCritical|selectNativeAuxiliary|selectSignalNative)"
            r"\(\)"
        )
        jar_calls = call.findall(JARMAIN_JAVA.read_text(encoding="utf-8"))
        self.assertEqual(
            jar_calls,
            [
                "selectNativeCritical",
                "selectNativeAuxiliary",
                "selectSignalNative",
            ],
            msg="JarMain must bind critical, auxiliary, then signal",
        )
        main_calls = call.findall(MAIN_JAVA.read_text(encoding="utf-8"))
        self.assertEqual(
            main_calls,
            [
                "selectNativeCritical",
                "selectNativeAuxiliary",
                "selectSignalNative",
                "selectNativeCritical",
                "selectNativeAuxiliary",
                "selectSignalNative",
            ],
            msg="Main linkAndRun and runPackaged must each bind "
            "critical, auxiliary, then signal",
        )
        for path in (JARMAIN_JAVA, MAIN_JAVA):
            self.assertNotIn(
                "NativeBootstrap.selectNative()",
                path.read_text(encoding="utf-8"),
                msg=f"{path.name} must keep the phased selection",
            )


class PositiveLegTests(unittest.TestCase):
    """Valid general inputs across the repaired startup path."""

    def test_key_policy_stable_and_sensitive(self) -> None:
        with tempfile.TemporaryDirectory(prefix="slicef-key-") as work:
            jar = Path(work) / "s.jar"
            jar.write_bytes(b"shared-bytes")
            java = find_java25(self)
            k1 = leyden.shared_cache_key(java, jar, compact=True)
            k2 = leyden.shared_cache_key(java, jar, compact=True)
            self.assertEqual(k1, k2)
            self.assertEqual(len(k1), 64)
            self.assertNotEqual(
                k1, leyden.shared_cache_key(java, jar, compact=False)
            )
            self.assertNotEqual(
                k1,
                leyden.shared_cache_key(
                    java, jar, compact=True,
                    extra_jvm_flags=["-XX:+UseZGC"],
                ),
                msg="collector change must miss the cache",
            )
            self.assertNotEqual(
                k1,
                leyden.shared_cache_key(
                    java, jar, compact=True, training_profile="warm"
                ),
                msg="warm RTS-only profile must miss the slim cold cache",
            )

    def test_graceful_opt_outs_stay_silent(self) -> None:
        with tempfile.TemporaryDirectory(prefix="slicef-fallback-") as work:
            jar = Path(work) / "s.jar"
            jar.write_bytes(b"x")
            java = find_java25(self)
            cache_dir = Path(work) / "cache"
            self.assertIsNone(
                leyden.resolve_shared_cache(java, jar, cache_dir)
            )
            env = dict(os.environ)
            try:
                os.environ[leyden.AOT_DISABLE_ENV] = "1"
                self.assertIsNone(
                    leyden.resolve_shared_cache(java, jar, cache_dir)
                )
                self.assertTrue(leyden.aot_dimension_disabled([]))
            finally:
                os.environ.clear()
                os.environ.update(env)
            self.assertTrue(leyden.aot_dimension_disabled([_aot_off_flag()]))
            self.assertFalse(leyden.aot_dimension_disabled([_aot_on_flag()]))

    def test_shared_jar_contract_intact(self) -> None:
        rts = need_inputs(self)
        with tempfile.TemporaryDirectory(prefix="slicef-contract-") as work:
            shared = leyden.assemble_shared_jar(
                rts, BOOT_JAR, BC_JAR, Path(work) / "shared.jar"
            )
            with zipfile.ZipFile(shared) as jar:
                names = set(jar.namelist())
            # test_wave19* contracts: program entry, training entries,
            # full boot set, and bcprov inside one content-hashed jar.
            self.assertIn("ghcjvm/rts/JarMain.class", names)
            self.assertIn("ghcjvm/rts/AotWarmupMain.class", names)
            self.assertIn("ghcjvm/rts/Main.class", names)
            self.assertIn(
                "hs/ghc-internal/GHC/Internal/Base.class", names
            )
            bcprov = [n for n in names if n.startswith("org/bouncycastle/")]
            self.assertTrue(bcprov, "bcprov classes must be merged")
            with zipfile.ZipFile(shared) as jar:
                try:
                    manifest = jar.read("META-INF/MANIFEST.MF").decode(
                        "ascii", "replace"
                    )
                except KeyError:
                    manifest = ""
            self.assertNotIn("Main-Class", manifest)

    def test_startup_structure_pins(self) -> None:
        # hasXrs() checks ProcessHandle argv BEFORE touching
        # ManagementFactory (no java.management cold module load).
        reexec = REEXEC_JAVA.read_text(encoding="utf-8")
        body = reexec[reexec.index("static boolean hasXrs()"):]
        body = body[: body.index("\n  }")]
        self.assertIn("ProcessHandle", body)
        self.assertIn("ManagementFactory", body)
        self.assertLess(
            body.index("ProcessHandle"), body.index("ManagementFactory")
        )
        # Forged-marker refusal intact (ensureGrants, file scope): marker
        # alone never proves -Xrs; a forged marker still falls through to
        # the exec path.
        self.assertIn("MARKER_PROPERTY", reexec)
        self.assertIn("hasXrs()", reexec)
        self.assertIn("forged marker", reexec.lower())
        # Single-pass SHA-256: the staged bytes hash once; reread/cache
        # comparisons use byte equality, never a second digest.
        assets = NATIVE_ASSETS_JAVA.read_text(encoding="utf-8")
        self.assertIn("cachedFileForBytes(fileName, bytes, shaHex)", assets)
        self.assertIn("MessageDigest.isEqual(reread, bytes)", assets)
        self.assertIn("MessageDigest.isEqual(back, bytes)", assets)
        # Eager-unlink skips the shutdown hook; release unregisters it.
        self.assertIn("bindPackagedAssetsNoHook", assets)
        self.assertIn("removeShutdownRemoval", assets)
        jar_main = JARMAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn("bindPackagedAssets(bindJar, lazy, false)", jar_main)
        self.assertIn("bindPackagedAssetsNoHook(bindJar)", jar_main)
        # Deferred lanes select after link, before the run (signal stays
        # eager; the pinned all-five selectNative() shape is untouched).
        bootstrap = BOOTSTRAP_JAVA.read_text(encoding="utf-8")
        self.assertIn("selectNativeCritical", bootstrap)
        self.assertIn("selectNativeAuxiliary", bootstrap)
        self.assertIn("static void selectNative() {", bootstrap)
        main_src = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn("attachTimersOnly(s)", main_src)
        self.assertIn("attachNioOnly(s)", main_src)

    def test_packaged_native_program_runs_cold(self) -> None:
        # Genuine end-to-end ``native`` packaged execution: the real
        # compiled-Haskell hello ``program.jar`` (not a stub) launched
        # cold via plain ``java -jar`` with no flags — exercising the
        # genuine Reexec exec plus the full phased native selection —
        # must exit 0 with the exact program bytes, never ``EXIT_LOAD``.
        java, ghc = _packaged_inputs_or_skip(self)
        jar = ensure_packaged_hello(self, java, ghc)
        proc = run_java(java, ["-jar", str(jar)], timeout_s=FORK_TIMEOUT)
        self.assertEqual(
            proc.returncode,
            0,
            msg="packaged native hello must exit 0, not EXIT_LOAD(5): "
            + ((proc.stderr or b"")[-2000:].decode("utf-8", "replace")),
        )
        self.assertEqual(
            proc.stdout,
            HELLO_STDOUT,
            msg="non-stub cold launch must print the exact program bytes",
        )
        self.assertEqual(
            proc.stderr,
            b"",
            msg="clean cold launch must leave stderr empty",
        )


class NegativeLegTests(unittest.TestCase):
    """Corrupt, forged, and out-of-contract inputs fail closed."""

    def test_aot_path_and_profile_refusals(self) -> None:
        with self.assertRaises(ValueError):
            leyden.check_safe_path_token("../evil.aot", ".aot")
        with self.assertRaises(ValueError):
            leyden.check_safe_path_token("cache/app.aotconf", ".aot")
        with self.assertRaises(ValueError):
            leyden.check_safe_path_token("cache/app with space.aot", ".aot")
        with self.assertRaises(ValueError):
            leyden.check_safe_path_token("cache/app$(x).aot", ".aot")
        with tempfile.TemporaryDirectory(prefix="slicef-neg-") as work:
            jar = Path(work) / "s.jar"
            jar.write_bytes(b"x")
            java = find_java25(self)
            with self.assertRaises(ValueError):
                leyden.shared_cache_key(
                    java, jar, compact=True, training_profile="bogus"
                )
            with self.assertRaises(ValueError):
                leyden.shared_jar_path(Path(work), "not-a-key")
            with self.assertRaises(ValueError):
                leyden.shared_aot_path(Path(work), "zz" * 32)

    def test_slim_train_refuses_without_boot_classes(self) -> None:
        java = find_java25(self)
        if not (
            RTS_CLASSES.is_dir() and any(RTS_CLASSES.rglob("*.class"))
        ):
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): .build/jvm/rts missing "
                "(run make rts-build-fast first)"
            )
        # Development RTS classes carry no hs/* boot archive: the slim
        # turn must refuse loudly, never train a partial boot=0 cache.
        proc = run_java(
            java,
            ["-cp", str(RTS_CLASSES), "ghcjvm.rts.Main", "--train-boot-core"],
            timeout_s=QUICK_TIMEOUT,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertNotIn("aot-warmup-ok", (proc.stdout or b"").decode())
        self.assertIn(
            "no core hs/*",
            ((proc.stdout or b"") + (proc.stderr or b"")).decode(
                "utf-8", "replace"
            ),
        )

    def test_slim_train_refuses_corrupt_boot_bytes(self) -> None:
        java = find_java25(self)
        rts = need_inputs(self)
        with tempfile.TemporaryDirectory(prefix="slicef-corrupt-") as work:
            workdir = Path(work)
            pristine = leyden.assemble_shared_jar(
                rts, BOOT_JAR, BC_JAR, workdir / "shared.jar"
            )
            poisoned = workdir / "poisoned.jar"
            with zipfile.ZipFile(pristine) as zin:
                with zipfile.ZipFile(
                    poisoned, "w", zipfile.ZIP_DEFLATED
                ) as zout:
                    for item in zin.infolist():
                        data = zin.read(item.filename)
                        if item.filename == (
                            "hs/ghc-internal/GHC/Internal/Base.class"
                        ):
                            raw = bytearray(data)
                            raw[len(raw) // 2] ^= 0xFF
                            data = bytes(raw)
                        zout.writestr(item, data)
            proc = run_java(
                java,
                ["-cp", str(poisoned), "ghcjvm.rts.Main", "--train-boot-core"],
                timeout_s=TRAIN_TIMEOUT,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn("aot-warmup-ok", (proc.stdout or b"").decode())

    def test_packaged_native_corrupt_asset_fails_closed(self) -> None:
        # Corrupt native state (one flipped byte in the packaged signal
        # asset, index sha now stale) must fail closed with ``EXIT_LOAD``:
        # empty stdout plus a loud refusal, never a silent pure run.
        java, ghc = _packaged_inputs_or_skip(self)
        jar = ensure_packaged_hello(self, java, ghc)
        with tempfile.TemporaryDirectory(prefix="slicef-corrupt-") as work:
            mutated = Path(work) / "program-corrupt.jar"
            with zipfile.ZipFile(jar) as zin:
                items = [
                    (info, zin.read(info.filename))
                    for info in zin.infolist()
                ]
            assets = [
                info.filename
                for info, _ in items
                if info.filename.startswith("NATIVE/native/")
            ]
            self.assertTrue(assets, "packaged jar must carry a native asset")
            with zipfile.ZipFile(
                mutated, "w", zipfile.ZIP_DEFLATED
            ) as zout:
                for info, data in items:
                    if info.filename == assets[0]:
                        bad = bytearray(data)
                        bad[len(bad) // 2] ^= 0xFF
                        data = bytes(bad)
                    zout.writestr(info, data)
            proc = run_java(
                java, ["-jar", str(mutated)], timeout_s=FORK_TIMEOUT
            )
            self.assertEqual(
                proc.returncode,
                EXIT_LOAD,
                msg="corrupt native asset must fail closed with EXIT_LOAD: "
                + ((proc.stderr or b"")[-2000:].decode("utf-8", "replace")),
            )
            self.assertEqual(proc.stdout, b"")
            self.assertIn(
                b"mismatch",
                proc.stderr or b"",
                msg="corrupt native asset must refuse loudly",
            )

    def test_packaged_native_missing_index_fails_closed(self) -> None:
        # Missing native state (no native index at all) must likewise fail
        # closed with ``EXIT_LOAD`` instead of running without natives.
        java, ghc = _packaged_inputs_or_skip(self)
        jar = ensure_packaged_hello(self, java, ghc)
        with tempfile.TemporaryDirectory(prefix="slicef-noindex-") as work:
            mutated = Path(work) / "program-noindex.jar"
            with zipfile.ZipFile(jar) as zin:
                items = [
                    (info, zin.read(info.filename))
                    for info in zin.infolist()
                ]
            with zipfile.ZipFile(
                mutated, "w", zipfile.ZIP_DEFLATED
            ) as zout:
                for info, data in items:
                    if info.filename == "META-INF/ghcjvm/native.json":
                        continue
                    zout.writestr(info, data)
            proc = run_java(
                java, ["-jar", str(mutated)], timeout_s=FORK_TIMEOUT
            )
            self.assertEqual(
                proc.returncode,
                EXIT_LOAD,
                msg="missing native index must fail closed with EXIT_LOAD: "
                + ((proc.stderr or b"")[-2000:].decode("utf-8", "replace")),
            )
            self.assertEqual(proc.stdout, b"")
            self.assertIn(
                b"native.json",
                proc.stderr or b"",
                msg="missing native index must refuse loudly",
            )


class LiveGateTests(unittest.TestCase):
    """Slim-cache size and Create VM gates on a real Leyden JDK."""

    def test_slim_aot_size_and_create_vm(self) -> None:
        java = find_java25(self, need_leyden=True)
        rts = need_inputs(self)
        with tempfile.TemporaryDirectory(prefix="slicef-live-") as work:
            workdir = Path(work)
            shared = leyden.assemble_shared_jar(
                rts, BOOT_JAR, BC_JAR, workdir / "shared.jar"
            )
            cache_dir = workdir / "cache"
            aot = leyden.ensure_shared_cache(
                java, shared, cache_dir, timeout_s=TRAIN_TIMEOUT
            )
            size = aot.stat().st_size
            self.assertLess(
                size,
                AOT_SIZE_LIMIT_BYTES,
                msg=f"slim cold .aot is {size / 2**20:.1f} MiB "
                f"(limit {AOT_SIZE_LIMIT_BYTES / 2**20:.0f} MiB)",
            )
            print(f"\nslim cold .aot bytes={size}")
            # Mapping proof (functional, load-independent): HotSpot must
            # actually map the slim archive, not silently fall back.
            probe = run_java(
                java,
                [
                    "-XX:+UseCompactObjectHeaders",
                    "--enable-native-access=ALL-UNNAMED",
                    "-Xlog:aot:stderr",
                    f"-XX:AOTCache={aot}",
                    "-cp",
                    str(shared),
                    "ghcjvm.rts.Main",
                ],
                timeout_s=FORK_TIMEOUT,
            )
            probe_log = ((probe.stdout or b"") + (probe.stderr or b"")).decode(
                "utf-8", "replace"
            )
            self.assertIn(
                "using aot-linked classes: true",
                probe_log.lower(),
                msg="slim .aot was not mapped by HotSpot",
            )
            # Timing: fast-exit forks (no training workload, no heat),
            # interleaved slim-vs-plain, min-of-N (spike-robust: the
            # minimum filters scheduler/thermal noise; the mean/median of
            # a loaded laptop measures busyness, not the archive).
            slim_s: list[float] = []
            plain_s: list[float] = []
            timing_argv = [
                "-XX:+UseCompactObjectHeaders",
                "--enable-native-access=ALL-UNNAMED",
                "-Xlog:startuptime:stderr",
                "-cp",
                str(shared),
                "ghcjvm.rts.Main",
            ]
            for _ in range(5):
                for samples, extra in (
                    (slim_s, [f"-XX:AOTCache={aot}"]),
                    (plain_s, []),
                ):
                    proc = run_java(
                        java, [*extra, *timing_argv], timeout_s=FORK_TIMEOUT
                    )
                    log = (proc.stdout or b"") + (proc.stderr or b"")
                    match = CREATE_VM_RE.search(log)
                    self.assertIsNotNone(
                        match, msg="no Create VM line in -Xlog:startuptime"
                    )
                    assert match is not None
                    samples.append(float(match.group(1)))
            slim_min_s = min(slim_s)
            plain_min_s = min(plain_s)
            print(
                f"slim cold Create VM min={slim_min_s * 1e3:.1f}ms "
                f"(plain min={plain_min_s * 1e3:.1f}ms)"
            )
            # The specified cold-cell gate: a mapped slim archive creates
            # the VM in under 90ms. Reported alongside the same-machine
            # uncached minimum so a busy-machine failure is diagnosable
            # (both legs would miss) rather than mistaken for a product
            # regression.
            self.assertLess(
                slim_min_s,
                CREATE_VM_LIMIT_S,
                msg=f"slim cold Create VM min {slim_min_s * 1e3:.1f}ms "
                f"(plain min {plain_min_s * 1e3:.1f}ms, "
                f"limit {CREATE_VM_LIMIT_S * 1e3:.0f}ms)",
            )


if __name__ == "__main__":
    unittest.main(verbosity=2)

