# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified:unified-haskell-jvm-backend Phase B1+B2.

Goal 0037 Phase B1+B2 wires the five ``GHC.Driver.Backend`` legs cleanly
to the in-process ``InTreeMstgPipeline`` multi-module compilation and the
``JvmBootArchiveLower`` ``.jar`` verification (``-Xverify:all`` /
``Loader.check``). The binding lives in
``native-hs/mstg/UnifiedBackendPipeline.hs``: one typed, total,
fail-closed home for the per-leg canonical ``--target`` spelling, the
per-leg emission artifact, and the HotSpot strict-verification gate,
consumed by ``JvmBootVerifyCheck.verifyBootJar`` instead of a string
literal.

Regression: before this slice no typed backend-to-target binding
existed. Ad-hoc call sites could resolve the native leg to ``jvm25`` /
``jar`` and launch ``java`` with no explicit verifier flag (relying on
the JVM default). Now the native leg maps to the ``ncg`` spelling but
owns no in-tree MSTG artifact (``backendEmitArtifact BackendNCG`` is
``Left``), and any ``java`` argv without ``-Xverify:all`` -- or with
``-Xverify:none`` anywhere on it -- fails ``checkVerifyArgv`` closed.

Positive (+): every canonical backend name maps to its exact in-tree
target spelling; every spelling resolves back to its leg
(round-trip); the four managed legs route to ``jar`` / ``dll`` /
``wasm`` / ``bc``; the strict flags pin to ``-Xverify:all``; an argv
carrying it (plus extras) passes; a stub ``java`` printing
``ok=3``/``fail=0`` verifies ``OK 3 0`` with ``-Xverify:all`` (and no
``-Xverify:none``) on its argv; real Temurin 25 honors
``-Xverify:all``; and the Phase B2 ``UnifiedHadrianBackendCheck`` gate
stays 16/16 green with its golden rendering.

Negative (-): unknown, empty, uppercased, and suffixed backend names
fail closed; unknown target spellings fail closed; the native leg
owns no artifact; an argv without ``-Xverify:all`` or with
``-Xverify:none`` (even alongside ``-Xverify:all``) is refused;
nonzero ``fail=`` counts and nonzero ``java`` exits refuse loudly;
and the verifier source carries no ``-Xverify:none`` literal and no
hardcoded ``"-Xverify:all"`` argv literal (it consumes the shared
constant).

Environment: ``PINNED_GHC`` names the pinned GHC 9.14 (as in the root
``Makefile``); ``JAVA_HOME`` names Temurin 25. The gate builds with
bare ``ghc --make`` plus the full strict flag set on ``PATH`` (no
``nix develop``); object files stay in a temporary directory so the
repository tree keeps zero build artefacts.
"""

from __future__ import annotations

import hashlib
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
BRIDGE = MSTG / "UnifiedBackendPipeline.hs"
VERIFY = MSTG / "JvmBootVerifyCheck.hs"
BACKEND_CHECK = MSTG / "UnifiedHadrianBackendCheck.hs"
CABAL = MSTG / "ghc-jvm-umbrella.cabal"

REQUIRED_GHC_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

TARGET_SPELLINGS = {
    "clr": "clr10",
    "jvm": "jvm25",
    "llvm": "llvm-phaseB",
    "ncg": "ncg",
    "wasmgc": "wasmgc",
}

ARTIFACTS = {
    "clr": "dll",
    "jvm": "jar",
    "llvm": "bc",
    "wasmgc": "wasm",
}

HARNESS_MAIN = r"""
module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import GHC.Driver.Backend (backendName, parseBackend)
import JvmBootVerifyCheck (VerifyReport (..), verifyBootJar)
import UnifiedBackendPipeline
  ( backendEmitArtifact
  , backendTargetSpelling
  , checkVerifyArgv
  , strictVerifyFlags
  , targetSpellingBackend
  )

failWith :: String -> IO a
failWith msg = do
  hPutStrLn stderr ("ERR " ++ msg)
  exitWith (ExitFailure 1)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["target", name] -> case parseBackend name of
      Left err -> failWith err
      Right backend -> putStrLn (backendTargetSpelling backend)
    ["backend", spelling] -> case targetSpellingBackend spelling of
      Left err -> failWith err
      Right backend -> putStrLn (backendName backend)
    ["artifact", name] -> case parseBackend name of
      Left err -> failWith err
      Right backend -> case backendEmitArtifact backend of
        Left err -> failWith err
        Right ext -> putStrLn ext
    ["verify-flags"] -> putStrLn (unwords strictVerifyFlags)
    ("check-argv" : flags) -> case checkVerifyArgv flags of
      Left err -> failWith err
      Right () -> putStrLn "OK"
    ["verify", java, jar] -> do
      res <- verifyBootJar java jar
      case res of
        Left err -> failWith (take 500 err)
        Right rep -> putStrLn ("OK " ++ show (vrLoaded rep) ++ " " ++ show (vrFailed rep))
    _ -> failWith "usage: harness target|backend|artifact|verify-flags|check-argv|verify"
"""


def _ghc() -> str | None:
    """Resolve pinned GHC 9.14: ``PINNED_GHC``, ``PATH``, known store."""
    env = os.environ.get("PINNED_GHC")
    if env and Path(env).is_file():
        return env
    found = shutil.which("ghc")
    if found:
        return found
    known = Path(
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc")
    if known.is_file():
        return str(known)
    return None


def _java() -> Path | None:
    """Resolve Temurin 25 ``java`` via ``JAVA_HOME`` or ``PATH``."""
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        java = Path(java_home) / "bin" / "java"
        if java.is_file():
            return java
    found = shutil.which("java")
    if found:
        return Path(found)
    return None


def _run(argv, cwd, timeout=120, env=None):
    return subprocess.run(
        argv, cwd=str(cwd), capture_output=True, text=True,
        timeout=timeout, env=env)


def _fingerprint() -> str:
    """Source hash keying the cached harness binary to its inputs."""
    probe = hashlib.sha256()
    for path in (BRIDGE, VERIFY,
                 MSTG / "GHC" / "Driver" / "Backend.hs"):
        probe.update(path.read_bytes())
    probe.update(HARNESS_MAIN.encode("utf-8"))
    return probe.hexdigest()[:16]


class _BinaryCache:
    """Build the bridge harness once per source fingerprint."""

    harness = None
    build_stderr = ""

    @classmethod
    def ensure(cls):
        if cls.harness is not None:
            return True
        ghc = _ghc()
        if ghc is None:
            return False
        cache = (Path(tempfile.gettempdir()) / "w148-b1-b2-triad"
                 / _fingerprint())
        harness_bin = cache / "bin" / "backend-pipeline-harness"
        if not harness_bin.is_file():
            shutil.rmtree(cache, ignore_errors=True)
            (cache / "obj").mkdir(parents=True)
            (cache / "bin").mkdir(parents=True)
            (cache / "src").mkdir(parents=True)
            (cache / "src" / "Main.hs").write_text(
                HARNESS_MAIN, encoding="utf-8")
            proc = _run(
                [ghc, "--make", "-O1", *REQUIRED_GHC_FLAGS,
                 "-hide-all-packages",
                 "-package", "base", "-package", "process",
                 "-i" + str(MSTG),
                 str(cache / "src" / "Main.hs"),
                 "-outputdir", str(cache / "obj"),
                 "-o", str(harness_bin)],
                cwd=ROOT, timeout=600)
            cls.build_stderr = proc.stderr[-3000:]
            assert proc.returncode == 0, (
                "harness build failed:\n" + cls.build_stderr)
        cls.harness = harness_bin
        return True


def _harness(*args: str, cwd):
    """Run the harness; return the completed process."""
    assert _BinaryCache.harness is not None
    return _run([str(_BinaryCache.harness), *args], cwd=cwd)


STUB_SCRIPT = """#!/bin/sh
# Stub java: log argv, then play a canned BootVerifier transcript.
# STUB_MODE selects ok | fail | nonzero. STUB_LOG receives one argv
# word per line.
printf '%s\\n' "$@" >> "$STUB_LOG"
mode="${STUB_MODE:-ok}"
if [ "$mode" = "nonzero" ]; then
  echo "stub exploded" >&2
  exit 1
fi
if [ "$mode" = "fail" ]; then
  printf 'BOOT-VERIFY ok=3\\nBOOT-VERIFY fail=2\\n'
else
  printf 'BOOT-VERIFY ok=3\\nBOOT-VERIFY fail=0\\n'
fi
exit 0
"""


def _stub_java(work: Path, mode: str) -> tuple[Path, Path]:
    """Install an executable stub ``java``; return (stub, argv-log)."""
    stub = work / "java"
    stub.write_text(STUB_SCRIPT, encoding="utf-8")
    stub.chmod(stub.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    log = work / "argv.log"
    log.write_text("", encoding="utf-8")
    return stub, log


def _stub_env(work: Path, log: Path, mode: str) -> dict:
    env = dict(os.environ)
    env["STUB_LOG"] = str(log)
    env["STUB_MODE"] = mode
    return env


def _run_verify_stub(stub: Path, jar: str, work: Path, env: dict):
    return subprocess.run(
        [str(_BinaryCache.harness), "verify", str(stub), jar],
        cwd=str(work), capture_output=True, text=True, timeout=120,
        env=env)


class BridgeFilesPresent(unittest.TestCase):
    """Deliverable presence, explicit exports, Note discipline, wiring."""

    def test_deliverables_exist(self) -> None:
        self.assertTrue(BRIDGE.is_file(), "missing bridge: " + str(BRIDGE))
        self.assertTrue(VERIFY.is_file(), "missing verifier: " + str(VERIFY))
        self.assertTrue(BACKEND_CHECK.is_file())

    def test_module_headers_and_export_lists(self) -> None:
        text = BRIDGE.read_text(encoding="utf-8")
        self.assertIn("module UnifiedBackendPipeline", text)
        head, _, _ = text.partition(" where")
        self.assertIn("(", head, "explicit export list required")
        for name in ("backendTargetSpelling", "targetSpellingBackend",
                     "backendEmitArtifact", "strictVerifyFlags",
                     "forbiddenVerifyFlags", "checkVerifyArgv"):
            self.assertIn(name, head, "export list must carry: " + name)
        chk = VERIFY.read_text(encoding="utf-8")
        self.assertIn("module JvmBootVerifyCheck", chk)

    def test_note_defined_once_and_referenced(self) -> None:
        text = BRIDGE.read_text(encoding="utf-8")
        self.assertIn("Note [Unified Backend Pipeline Binding]", text)
        self.assertEqual(
            len(re.findall(r"-- Note \[", text)), 1,
            "bridge must define the Note exactly once")
        self.assertGreaterEqual(
            text.count("See Note [Unified Backend Pipeline Binding]"), 5)
        chk = VERIFY.read_text(encoding="utf-8")
        self.assertIn(
            "See Note [Unified Backend Pipeline Binding]", chk)

    def test_verifier_consumes_shared_constant(self) -> None:
        chk = VERIFY.read_text(encoding="utf-8")
        self.assertIn("strictVerifyFlags", chk)
        self.assertIn(
            "import UnifiedBackendPipeline (strictVerifyFlags)", chk)
        self.assertNotIn(
            '"-Xverify:all"', chk,
            "verifier must not hardcode the argv literal")
        self.assertNotIn(
            '"-Xverify:none"', chk,
            "verifier must not hardcode the forbidden literal")

    def test_bridge_stays_pure(self) -> None:
        text = BRIDGE.read_text(encoding="utf-8")
        for token in ("System.Process", "System.IO", "readProcess",
                      "createProcess", "getArgs", "getEnv"):
            self.assertNotIn(token, text, "bridge must stay pure: " + token)

    def test_cabal_wiring(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("UnifiedBackendPipeline", cabal)

    def test_lint_clean(self) -> None:
        sys.path.insert(0, str(ROOT / "scripts"))
        try:
            import lint_ghc_quality as lint
        finally:
            sys.path.remove(str(ROOT / "scripts"))
        findings, _ = lint.lint_roots([BRIDGE, VERIFY])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))


class BridgeRegression(unittest.TestCase):
    """Regression: the exact pre-slice gaps now fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _BinaryCache.ensure():
            raise unittest.SkipTest("no GHC: bridge run deferred")

    def test_ncg_has_no_in_tree_artifact(self) -> None:
        """Regression: the native leg must not silently map to jar."""
        with tempfile.TemporaryDirectory(prefix="w148-reg-") as tmp:
            proc = _harness("artifact", "ncg", cwd=Path(tmp))
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn("jar", proc.stdout)

    def test_ncg_never_routes_to_jvm25(self) -> None:
        """Regression: NCG keeps its own spelling, never ``jvm25``."""
        with tempfile.TemporaryDirectory(prefix="w148-reg-") as tmp:
            proc = _harness("target", "ncg", cwd=Path(tmp))
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout.strip(), "ncg")

    def test_argv_without_strict_flag_refused(self) -> None:
        """Regression: the old default-verifier argv now fails closed."""
        with tempfile.TemporaryDirectory(prefix="w148-reg-") as tmp:
            proc = _harness("check-argv", cwd=Path(tmp))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("-Xverify:all", proc.stderr)

    def test_xverify_none_refused(self) -> None:
        """Regression: ``-Xverify:none`` disables verification; refused."""
        with tempfile.TemporaryDirectory(prefix="w148-reg-") as tmp:
            proc = _harness(
                "check-argv", "-Xverify:all", "-Xverify:none",
                cwd=Path(tmp))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("-Xverify:none", proc.stderr)

    def test_stub_argv_pins_xverify_all(self) -> None:
        """Regression: ``verifyBootJar`` passes no implicit default."""
        with tempfile.TemporaryDirectory(prefix="w148-reg-") as tmp:
            work = Path(tmp)
            stub, log = _stub_java(work, "ok")
            proc = _run_verify_stub(
                stub, "Boot.jar", work, _stub_env(work, log, "ok"))
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            words = log.read_text(encoding="utf-8").splitlines()
            self.assertIn("-Xverify:all", words)
            self.assertNotIn("-Xverify:none", words)


class BridgePositive(unittest.TestCase):
    """Positive (+): exact mappings, round-trips, and live gates."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _BinaryCache.ensure():
            raise unittest.SkipTest("no GHC: bridge run deferred")

    def test_each_backend_maps_to_exact_spelling(self) -> None:
        """Positive (+): the canonical per-leg ``--target`` spelling."""
        with tempfile.TemporaryDirectory(prefix="w148-pos-") as tmp:
            work = Path(tmp)
            for backend, spelling in TARGET_SPELLINGS.items():
                proc = _harness("target", backend, cwd=work)
                self.assertEqual(
                    proc.returncode, 0, backend + ": " + proc.stderr[-500:])
                self.assertEqual(proc.stdout.strip(), spelling)

    def test_spellings_round_trip(self) -> None:
        """Positive (+): spelling -> leg -> spelling is the identity."""
        with tempfile.TemporaryDirectory(prefix="w148-pos-") as tmp:
            work = Path(tmp)
            for backend, spelling in TARGET_SPELLINGS.items():
                proc = _harness("backend", spelling, cwd=work)
                self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
                self.assertEqual(proc.stdout.strip(), backend)
                there = _harness("target", proc.stdout.strip(), cwd=work)
                self.assertEqual(there.stdout.strip(), spelling)

    def test_managed_legs_route_to_exact_artifacts(self) -> None:
        """Positive (+): jar / dll / wasm / bc routing is exact."""
        with tempfile.TemporaryDirectory(prefix="w148-pos-") as tmp:
            work = Path(tmp)
            for backend, ext in ARTIFACTS.items():
                proc = _harness("artifact", backend, cwd=work)
                self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
                self.assertEqual(proc.stdout.strip(), ext)

    def test_strict_flags_pinned(self) -> None:
        """Positive (+): the gate pins exactly ``-Xverify:all``."""
        with tempfile.TemporaryDirectory(prefix="w148-pos-") as tmp:
            proc = _harness("verify-flags", cwd=Path(tmp))
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            self.assertEqual(proc.stdout.strip(), "-Xverify:all")

    def test_check_argv_accepts_strict_plus_extras(self) -> None:
        """Positive (+): extras ride along; the gate still passes."""
        with tempfile.TemporaryDirectory(prefix="w148-pos-") as tmp:
            proc = _harness(
                "check-argv", "-Xverify:all", "-cp", "Boot.jar",
                cwd=Path(tmp))
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            self.assertEqual(proc.stdout.strip(), "OK")

    def test_verify_ok_through_stub(self) -> None:
        """Positive (+): ``fail=0`` through ``verifyBootJar`` is ``OK``."""
        with tempfile.TemporaryDirectory(prefix="w148-pos-") as tmp:
            work = Path(tmp)
            stub, log = _stub_java(work, "ok")
            proc = _run_verify_stub(
                stub, "Boot.jar", work, _stub_env(work, log, "ok"))
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout.strip(), "OK 3 0")

    def test_hotspot_accepts_xverify_all(self) -> None:
        """Positive (+): Temurin 25 honors the pinned ``-Xverify:all``."""
        java = _java()
        if java is None:
            self.skipTest("no java: HotSpot probe deferred")
        proc = _run([str(java), "-Xverify:all", "-version"], cwd=ROOT)
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])

    def test_hadrian_backend_gate_stays_green(self) -> None:
        """Positive (+): the Phase B2 registry gate is still 16/16."""
        ghc = _ghc()
        self.assertIsNotNone(ghc)
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w148-b2-") as tmp:
            work = Path(tmp)
            obj = work / "obj"
            exe = work / "gate"
            obj.mkdir()
            build = _run(
                [ghc, "--make", "-O1", *REQUIRED_GHC_FLAGS,
                 "-inative-hs/mstg", str(BACKEND_CHECK),
                 "-odir", str(obj), "-hidir", str(obj),
                 "-o", str(exe)],
                cwd=ROOT, timeout=600)
            self.assertEqual(
                build.returncode, 0,
                "B2 gate build failed:\n" + build.stderr[-2000:])
            first = _run([str(exe)], cwd=ROOT, timeout=300)
            self.assertEqual(
                first.returncode, 0,
                "B2 gate failed:\n" + first.stdout + first.stderr[-1000:])
            self.assertIn("key registry-render clr,jvm,llvm,ncg,wasmgc",
                           first.stdout)
            match = re.search(
                r"unified-hadrian-backend: (\d+)/(\d+) legs green",
                first.stdout)
            self.assertIsNotNone(match, "missing final tally")
            assert match is not None
            self.assertEqual(match.group(1), match.group(2))
            self.assertEqual(int(match.group(1)), 16)
            second = _run([str(exe)], cwd=ROOT, timeout=300)
            self.assertEqual(first.stdout, second.stdout)


class BridgeNegative(unittest.TestCase):
    """Negative (-): corrupt names, spellings, and argv fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _BinaryCache.ensure():
            raise unittest.SkipTest("no GHC: bridge run deferred")

    def _refused(self, *args: str) -> None:
        with tempfile.TemporaryDirectory(prefix="w148-neg-") as tmp:
            proc = _harness(*args, cwd=Path(tmp))
            self.assertNotEqual(proc.returncode, 0, repr(args))
            self.assertEqual(proc.stdout.strip(), "")

    def test_unknown_backends_refused(self) -> None:
        """Negative (-): unknown, empty, cased, suffixed names refuse."""
        for bad in ("", "cuda", "JVM", "jvm25 ", "ncg\n"):
            self._refused("target", bad)
            self._refused("artifact", bad)

    def test_unknown_spellings_refused(self) -> None:
        """Negative (-): unknown target spellings fail closed."""
        for bad in ("", "cuda", "JVM", "jvm25 ", "aarch64-linux"):
            self._refused("backend", bad)

    def test_bare_verify_argv_refused(self) -> None:
        """Negative (-): ``-cp`` alone without the strict flag refuses."""
        self._refused("check-argv", "-cp", "Boot.jar")

    def test_verify_none_alone_refused(self) -> None:
        """Negative (-): ``-Xverify:none`` alone refuses."""
        self._refused("check-argv", "-Xverify:none")

    def test_failed_classes_refused(self) -> None:
        """Negative (-): nonzero ``fail=`` exits nonzero via the stub."""
        with tempfile.TemporaryDirectory(prefix="w148-neg-") as tmp:
            work = Path(tmp)
            stub, log = _stub_java(work, "fail")
            proc = _run_verify_stub(
                stub, "Boot.jar", work, _stub_env(work, log, "fail"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("class failures", proc.stderr)

    def test_nonzero_java_exit_refused(self) -> None:
        """Negative (-): a nonzero ``java`` exit exits nonzero."""
        with tempfile.TemporaryDirectory(prefix="w148-neg-") as tmp:
            work = Path(tmp)
            stub, log = _stub_java(work, "nonzero")
            proc = _run_verify_stub(
                stub, "Boot.jar", work, _stub_env(work, log, "nonzero"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("java exit", proc.stderr)


if __name__ == "__main__":
    unittest.main()
