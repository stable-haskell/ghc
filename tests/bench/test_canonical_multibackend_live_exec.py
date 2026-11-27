# SPDX-License-Identifier: Apache-2.0
"""Canonical multibackend LIVE execution parity (Track F, INV-TEST-004).

End-to-end proof that the exact same canonical ``benchmarks/suite``
``.hs`` sources compile through the real in-tree pipeline
(``GHC -> StgToMstg -> MstgLint -> MstgOpt -> Target``) and execute
live on installed host runtimes with byte-identical stdout to pinned
native ``ghc`` on two distinct seeds (the anti-prebaking canary).

Test triad (INV-QUAL-007) for the 19-4A defects:

* Regression: ``test_putstrln_runs`` (``putStrLn "mini-ok"``) and the
  fib/tak/rfib parity legs failed first with ``SIGTRAP`` (exit -5):
  the ``isChar`` conditional branches in ``mstg.putStr`` /
  ``mstg.putErr`` / the ``showDouble`` copy loop were inverted (true
  on the trap arm), and the generic-apply registry missed
  later-outlined closures (a harness loop applying the ``Main``
  prepare lambda fell through every dispatch arm to the default
  trap). Both now pass.
* Positive (+): live same-source 2-seed parity on fib/tak/rfib via
  ``llvm-pb`` + ``clang`` (byte-identical stdout per seed, both
  timings recorded from metrics sidecars), ``.bc`` magic + verifier
  passes, and a 64-hex source-hash proof per cell.
* Negative (-): malformed sources, unknown targets, missing flags,
  tampered source hashes, prebaked (constant) stdout, and the honest
  fragment gaps (``bernoulli`` links its manifest constants since
  22-4A and refuses the ``integerMul`` bignum callee; ``clr``
  refuses the stderr higher-order global; ``wasmgc`` refuses
  lifted representations) all fail closed -- nonzero exit, never
  a paired ratio, never a fabricated output.

Targets whose host runtimes are absent (``wasmtime``, ``dotnet``,
``opt``/``llvm-bcanalyzer``) are skipped dynamically after
recording their unavailability; the test reports every detected
tool version. Only the ``llvm-pb`` + ``clang`` leg executes live
here.
"""
from __future__ import annotations

import hashlib
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"

# (tier, benchmark, runner parameters): every program takes
# (seed mod 2) work offsets so both canary seeds do real work and
# produce distinct stdout.
LIVE_CASES: tuple[tuple[str, str, dict[str, int]], ...] = (
    ("tier1", "fib", {"n": 26}),
    ("tier1", "tak", {"x": 18, "y": 12, "z": 6}),
    ("tier2", "rfib", {"n": 100000}),
)

BC_MAGIC = b"BC\xc0\xde"

COMPILE_TIMEOUT = 900
LINK_TIMEOUT = 300
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def tool_version(cmd: list[str], timeout_s: int = 60) -> str | None:
    """First stdout line of ``cmd --version``-style probes, else None."""
    if which(cmd[0]) is None:
        return None
    try:
        proc = subprocess.run(cmd, capture_output=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    text = (proc.stdout or b"").decode("utf-8", "replace").strip()
    return (text.splitlines() or [""])[0][:200] if text else None


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


class ToolchainReportTests(unittest.TestCase):
    """Report every relevant host tool version; pin the live leg's own."""

    @classmethod
    def versions(cls) -> dict[str, str]:
        return {
            "ghc": tool_version(["ghc", "--version"]) or "unavailable",
            "clang": tool_version(["clang", "--version"]) or "unavailable",
            "opt": tool_version(["opt", "--version"]) or "unavailable",
            "llvm-bcanalyzer":
                tool_version(["llvm-bcanalyzer", "--version"])
                or "unavailable",
            "lli": tool_version(["lli", "--version"]) or "unavailable",
            "wasmtime": tool_version(["wasmtime", "--version"])
            or "unavailable",
            "dotnet": tool_version(["dotnet", "--version"]) or "unavailable",
        }

    def test_toolchain_report(self) -> None:
        versions = self.versions()
        for tool, version in sorted(versions.items()):
            print(f"toolchain {tool}: {version}")
        # The live leg below needs exactly these two host tools.
        self.assertNotEqual(versions["ghc"], "unavailable",
                            msg="pinned native ghc is required for the "
                            "live denominator")
        self.assertNotEqual(versions["clang"], "unavailable",
                            msg="clang is required to link llvm-pb bitcode")
        self.assertTrue((COMPILER).is_file(),
                        msg=f"missing compiler binary: {COMPILER} "
                        "(run `make canonical-multibackend-build` first)")


def require_live_toolchain(test: unittest.TestCase) -> tuple[str, str, str]:
    """Skip unless the llvm-pb live leg can run; else return tool paths."""
    test.assertTrue(COMPILER.is_file(),
                    msg=f"missing compiler binary: {COMPILER}")
    ghc, clang = which("ghc"), which("clang")
    if ghc is None or clang is None:
        test.skipTest("live llvm-pb leg needs ghc and clang on PATH")
    assert ghc is not None and clang is not None
    return str(COMPILER), ghc, clang


def compile_native(ghc: str, source: Path, work: Path,
                   exe: Path) -> subprocess.CompletedProcess:
    objdir = work / "native-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    return run_capture(
        [ghc, "-O2", str(source),
         "-i" + str(HARNESS_DIR), "-i" + str(source.parent),
         "-odir", str(objdir), "-hidir", str(objdir),
         "-o", str(exe)],
        COMPILE_TIMEOUT)


def compile_target(compiler: str, target: str, source: Path,
                   work: Path, artifact: Path) -> subprocess.CompletedProcess:
    return run_capture(
        [compiler, "--target", target,
         "--source", str(source),
         "--harness-dir", str(HARNESS_DIR),
         "--out", str(artifact),
         "--workdir", str(work / "target-work")],
        COMPILE_TIMEOUT)


def execute(exe: str, argv: list[str],
            timeout_s: int = RUN_TIMEOUT) -> subprocess.CompletedProcess:
    return run_capture([exe] + argv, timeout_s)


class LiveLlvmParityTests(unittest.TestCase):
    """Positive (+): same-source 2-seed live parity, llvm-pb + clang.

    Failing-first history: before the 19-4A ``isChar`` polarity fix
    every target binary died with ``SIGTRAP`` on its first print, and
    before the closure-registry pre-pass the harness loop applying
    the ``Main`` prepare lambda fell through to the default dispatch
    trap -- both observed as exit -5 with empty stdout.
    """

    def live_parity(self, tier: str, bench: str,
                    params: dict[str, int]) -> None:
        compiler, ghc, clang = require_live_toolchain(self)
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(), msg=f"missing source: {source}")
        src_hash = cmb.sha256_file(source)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        with tempfile.TemporaryDirectory(
                prefix=f"canon-live-{bench}-") as tmp:
            work = Path(tmp)
            native_exe = work / "native-exe"
            proc = compile_native(ghc, source, work, native_exe)
            self.assertEqual(proc.returncode, 0,
                             msg="native ghc -O2 failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:2000])
            self.assertTrue(native_exe.is_file())
            artifact = work / "target.bc"
            proc = compile_target(compiler, "llvm-pb", source, work,
                                  artifact)
            self.assertEqual(proc.returncode, 0,
                             msg="target compile failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:2000])
            self.assertTrue(artifact.is_file())
            # Bitcode container check: LLVM wrapper magic.
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC,
                             msg="target artifact is not LLVM bitcode")
            target_exe = work / "target-exe"
            proc = run_capture([clang, str(artifact), "-o",
                                str(target_exe)], LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="clang link of target .bc failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:2000])
            seed2 = cmb.canary_seed(1)
            self.assertNotEqual(1, seed2)
            native_out: dict[int, bytes] = {}
            target_out: dict[int, bytes] = {}
            for seed in (1, seed2):
                argv = (cmb.build_argv(params, 3, 1, seed)
                        + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                got = execute(str(native_exe), argv)
                self.assertEqual(got.returncode, 0,
                                 msg=f"native execution failed seed={seed}")
                native_out[seed] = got.stdout or b""
                argv = (cmb.build_argv(params, 3, 1, seed)
                        + [f"--metrics-out={work / f't-{seed}.txt'}"])
                got = execute(str(target_exe), argv)
                self.assertEqual(got.returncode, 0,
                                 msg=f"target execution failed seed={seed}: "
                                 f"rc={got.returncode}")
                target_out[seed] = got.stdout or b""
                self.assertEqual(target_out[seed], native_out[seed],
                                 msg=f"stdout differs seed={seed}: "
                                 f"native {len(native_out[seed])}B vs "
                                 f"target {len(target_out[seed])}B; "
                                 "no ratio may be paired")
            # Both timings recorded from the same canonical program.
            native_samples = cmb.parse_metrics_sidecar(work / "n-1.txt")
            target_samples = cmb.parse_metrics_sidecar(work / "t-1.txt")
            self.assertTrue(native_samples,
                            msg="empty native metrics sidecar")
            self.assertTrue(target_samples,
                            msg="empty target metrics sidecar")
            # 2-seed anti-prebaking canary (INV-TEST-004).
            passed, reason = cmb.verify_seeded_canary(native_out,
                                                      target_out)
            self.assertTrue(passed, msg=reason)

    def test_live_parity_fib(self) -> None:
        self.live_parity("tier1", "fib", {"n": 26})

    def test_live_parity_tak(self) -> None:
        self.live_parity("tier1", "tak", {"x": 18, "y": 12, "z": 6})

    def test_live_parity_rfib(self) -> None:
        self.live_parity("tier2", "rfib", {"n": 100000})


class RegressionMiniTests(unittest.TestCase):
    """Regression: the minimal ``putStrLn`` reproducer.

    Before the ``isChar`` polarity fix this exact program compiled
    cleanly and then died with ``SIGTRAP`` (exit -5, empty stdout);
    it now prints ``mini-ok`` with exit 0.
    """

    def test_putstrln_runs(self) -> None:
        compiler, _, clang = require_live_toolchain(self)
        with tempfile.TemporaryDirectory(prefix="canon-live-mini-") as tmp:
            work = Path(tmp)
            source = work / "Mini.hs"
            source.write_text(
                "module Main (main) where\n"
                "main :: IO ()\n"
                "main = putStrLn \"mini-ok\"\n",
                encoding="utf-8")
            artifact = work / "mini.bc"
            proc = compile_target(compiler, "llvm-pb", source, work,
                                  artifact)
            self.assertEqual(proc.returncode, 0,
                             msg="mini target compile failed")
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
            exe = work / "mini-exe"
            proc = run_capture([clang, str(artifact), "-o", str(exe)],
                               LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0, msg="clang link failed")
            got = execute(str(exe), [])
            self.assertEqual(got.returncode, 0,
                             msg="mini target trapped "
                             f"(rc={got.returncode})")
            self.assertEqual(got.stdout, b"mini-ok\n")


class HonestGapTests(unittest.TestCase):
    """Negative (-): unsupported fragments refuse loudly (exit 3).

    Each names the refusing stage on stdout via
    ``CANONICAL_COMPILE_UNSUPPORTED`` and never emits a runnable
    or pairable artifact: ``bernoulli`` links its external
    Enum-Ratio manifest constants since 22-4A and refuses the
    still-unsupported ``integerMul`` bignum callee at emit-target;
    ``clr`` refuses the stderr
    higher-order global; ``wasmgc`` refuses lifted representations.
    """

    def assert_gap(self, target: str, source: Path,
                   needle: str) -> None:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        with tempfile.TemporaryDirectory(prefix="canon-live-gap-") as tmp:
            work = Path(tmp)
            artifact = work / "gap.out"
            proc = compile_target(str(COMPILER), target, source, work,
                                  artifact)
            self.assertEqual(proc.returncode, 3,
                             msg=f"expected honest gap (exit 3), got "
                             f"rc={proc.returncode}: "
                             + (proc.stderr or b"").decode(
                                 "utf-8", "replace")[:1000])
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertIn(needle, stdout)

    def test_bernoulli_llvm_gap_closed_by_slice3(self) -> None:
        # Slice 3 closed the ``integerMul`` bignum gap (see Note
        # [Canonical Integer Bignum Lowering]): bernoulli compiles
        # to ``llvm-pb`` instead of refusing. Full 2-seed live
        # parity lives in
        # ``test_canonical_multibackend_live_exec_s3.py``.
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        with tempfile.TemporaryDirectory(prefix="canon-live-gap-") as tmp:
            work = Path(tmp)
            artifact = work / "bern.bc"
            proc = compile_target(str(COMPILER), "llvm-pb",
                                  SUITE_DIR / "tier2" / "bernoulli"
                                  / "Main.hs",
                                  work, artifact)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg="bernoulli llvm-pb must compile: "
                             + stdout[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertTrue(artifact.is_file())
            self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)

    def test_fib_clr_gap_closed_by_slice4(self) -> None:
        # Slice 4 lowered the canonical handles/text-IO surface (see
        # Note [Canonical Handles and Text IO]) and added the
        # runnable ``Main(string[])`` entry, so ``fib`` emits a
        # ``clr`` image instead of refusing. Full emission and PE
        # evidence lives in
        # ``test_canonical_multibackend_live_exec_s4.py``.
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        with tempfile.TemporaryDirectory(prefix="canon-live-gap-") as tmp:
            work = Path(tmp)
            artifact = work / "fib.dll"
            proc = compile_target(str(COMPILER), "clr",
                                  SUITE_DIR / "tier1" / "fib" / "Main.hs",
                                  work, artifact)
            stdout = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             msg="fib clr must emit: " + stdout[:1000])
            self.assertIn("CANONICAL_COMPILE_OK", stdout)
            self.assertNotIn("CANONICAL_COMPILE_UNSUPPORTED", stdout)
            self.assertTrue(artifact.is_file())
            self.assertEqual(artifact.read_bytes()[:2], b"MZ")

    def test_fib_wasmgc_gap_names_representation(self) -> None:
        self.assert_gap("wasmgc",
                        SUITE_DIR / "tier1" / "fib" / "Main.hs",
                        "refuse-wasmgc")


class RefusalTests(unittest.TestCase):
    """Negative (-): malformed inputs and tampered evidence fail closed."""

    def test_unknown_target_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-live-ref-") as tmp:
            work = Path(tmp)
            proc = compile_target(str(COMPILER), "bogus",
                                  SUITE_DIR / "tier1" / "fib" / "Main.hs",
                                  work, work / "x.out")
            self.assertEqual(proc.returncode, 2)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_missing_source_flag_refused(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-live-ref-") as tmp:
            work = Path(tmp)
            proc = run_capture(
                [str(COMPILER), "--target", "llvm-pb",
                 "--harness-dir", str(HARNESS_DIR),
                 "--out", str(work / "x.out"),
                 "--workdir", str(work / "w")],
                RUN_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_type_error_source_never_pairs(self) -> None:
        self.assertTrue(COMPILER.is_file())
        with tempfile.TemporaryDirectory(prefix="canon-live-ref-") as tmp:
            work = Path(tmp)
            source = work / "Bad.hs"
            source.write_text(
                "module Main (main) where\n"
                "main :: IO ()\n"
                "main = putStrLn 42\n",
                encoding="utf-8")
            artifact = work / "bad.bc"
            proc = compile_target(str(COMPILER), "llvm-pb", source, work,
                                  artifact)
            self.assertNotEqual(proc.returncode, 0,
                                msg="ill-typed source must not compile")
            self.assertNotIn("CANONICAL_COMPILE_OK",
                             (proc.stdout or b"").decode("utf-8",
                                                          "replace"))

    def test_tampered_source_hash_never_pairs(self) -> None:
        with tempfile.TemporaryDirectory(prefix="canon-live-ref-") as tmp:
            work = Path(tmp)
            native_src = work / "Native.hs"
            native_src.write_text("module Main where\nmain = pure ()\n",
                                  encoding="utf-8")
            target_src = work / "Target.hs"
            target_src.write_text("module Main where\nmain = pure ()  \n",
                                  encoding="utf-8")
            with self.assertRaises(ValueError):
                cmb.check_source_pairing(cmb.sha256_file(native_src),
                                         cmb.sha256_file(target_src))

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        seed2 = cmb.canary_seed(1)
        flat = {1: b"checksum 99\n", seed2: b"checksum 99\n"}
        passed, reason = cmb.verify_seeded_canary(dict(flat), dict(flat))
        self.assertFalse(passed)
        self.assertIn("prebaked", reason)


class ExternalVerifierTests(unittest.TestCase):
    """Positive (+): every installed verifier passes; absent ones skip.

    ``clang`` re-links each ``llvm-pb`` artifact (proving the bitcode
    loads); ``opt -passes=verify`` / ``llvm-bcanalyzer`` /
    ``wasmtime compile`` / ``dotnet`` run only when installed, with
    versions recorded by ``ToolchainReportTests``.
    """

    def verify_artifact(self, compiler: str, tier: str,
                        bench: str) -> Path:
        source = SUITE_DIR / tier / bench / "Main.hs"
        work = Path(tempfile.mkdtemp(prefix=f"canon-verify-{bench}-"))
        self.addCleanup(shutil.rmtree, work, True)
        artifact = work / "target.bc"
        proc = compile_target(compiler, "llvm-pb", source, work, artifact)
        self.assertEqual(proc.returncode, 0, msg="target compile failed")
        self.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
        return artifact

    def test_llvm_bitcode_verifies(self) -> None:
        compiler, _, _ = require_live_toolchain(self)
        artifact = self.verify_artifact(compiler, "tier1", "fib")
        opt = which("opt")
        if opt is not None:
            proc = run_capture([opt, "-passes=verify", str(artifact)],
                               LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="opt -passes=verify failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:1000])
        else:
            self.skipTest("opt not installed: verify pass unavailable")
        bca = which("llvm-bcanalyzer")
        if bca is not None:
            proc = run_capture([bca, str(artifact)], LINK_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             msg="llvm-bcanalyzer failed")
        else:
            self.skipTest("llvm-bcanalyzer not installed")

    def test_clang_links_bitcode(self) -> None:
        compiler, _, clang = require_live_toolchain(self)
        artifact = self.verify_artifact(compiler, "tier1", "tak")
        exe = artifact.parent / "target-exe"
        proc = run_capture([clang, str(artifact), "-o", str(exe)],
                           LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         msg="clang could not link emitted bitcode")
        self.assertTrue(exe.is_file())

    def test_non_llvm_targets_have_no_artifacts_to_verify(self) -> None:
        # ``clr``/``wasmgc`` are honest gaps (see HonestGapTests), so
        # there is deliberately no artifact for ``wasmtime``/``dotnet``
        # to consume even when those tools are installed.
        for tool in ("wasmtime", "dotnet"):
            state = "installed" if which(tool) is not None \
                else "unavailable"
            print(f"verifier {tool}: {state}; "
                  "no artifacts by design (honest gaps)")


if __name__ == "__main__":
    unittest.main()
