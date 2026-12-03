#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-nofib-b1 triad (INV-QUAL-007): WASI string-flag validation.

Defect (live runtime gap, not a compile gap): the WASI paired-CLI
driver analysis accepted harness string parameters (the
identity-readback ``maybe def id (lookup key pExtra)`` shape, e.g.
tail-sum's ``variant`` selector) and emitted a runnable ``.wasm``,
but the synthesized ``_start`` argv walk registered only integer
parameters. Any ``--variant=<string>`` argv -- exactly what the
Suite35 runner passes for every variant cell -- fell into the
``unknownArm`` and exited 1 (``mkParseDec`` refuses non-decimal
input), so compiled programs failed on valid harness argv. Suite35
baseline: both ``tail-sum`` cells compiled but ``wasmtime`` exited 1
(``target-execute-failed``).

The fix records each analyzed string parameter's ``(key, default)``
choice in the spec (``psStrParams``) and teaches the walk a
``strParamsArm``: a known ``--key value`` flag continues only when
the value byte-equals the static default the kernel was specialized
to; any other choice exits 1 with no stdout (fail closed: native
runs the named variant, which the default-specialized kernel does
not implement). Unknown extras keep the old discipline (decimal
ignored, anything else exits 1). No benchmark, workload, or kernel
constant is matched anywhere (INV-QUAL-006).

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``strParamsArm``, resolved dynamically via
  ``git log --reverse --format=%P -S strParamsArm``; ``HEAD`` while
  uncommitted) has no ``strParamsArm``/``psStrParams`` and its walk
  falls every string flag into ``unknownArm``; the fixed tree
  validates known string flags and keeps the unknown-extra
  discipline.
* positive (+): the real pipeline
  (``canonical-multibackend-compile --target wasmgc`` on the exact
  canonical ``benchmarks/suite/tier1/tail-sum/Main.hs``) emits a
  module that ``wasmtime compile`` accepts (INV-QUAL-002) and that
  pairs live against a real native ``ghc`` binary on shared argv
  (default variant explicit, default variant omitted, and a second
  seed), with byte-identical stdout; the touched module typechecks
  ``-Wall -Werror`` clean; the ``Note [WASI paired-CLI entry
  shapes]`` cross-reference still resolves; the fix names no
  benchmark kernel (INV-QUAL-006).
* negative (-): a non-default ``--variant`` choice, an unknown
  non-decimal extra, and the pre-change refusal vocabulary all fail
  closed; a decimal unknown extra stays accepted-and-ignored.

INV-TEST-004: every leg compiles the exact same canonical ``.hs``
bytes (SHA-256 paired); no benchmark kernel is hand-emitted.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER_SRC = ROOT / "native-hs" / "wasmgc" / "WasmGcWasiDriver.hs"
COMPILER = ROOT / "native-cli" / "bin" / "canonical-multibackend-compile"
ALT_COMPILER = (
    ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
)
HARNESS_DIR = ROOT / "benchmarks" / "harness"
TAILSUM = ROOT / "benchmarks" / "suite" / "tier1" / "tail-sum" / "Main.hs"

MARKER = "strParamsArm"
PSFIELD = "psStrParams"
OLD_WALK_LINE = "paramsArm (psParams s) (unknownArm)"
NOTE_TITLE = "WASI paired-CLI entry shapes"

PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process", "array", "time",
]

# Benchmark/workload spellings that must never appear in the new
# driver code (INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_NAMES = (
    "fib", "tak", "collatz", "nqueens", "queens", "sieve", "bernoulli",
    "primes", "digits", "integrate", "rbTree", "thunkSieve", "wheeldiff",
)

SMALL_ARGV = ["--warmup=0", "--iterations=1", "--seed=1", "--n=1000"]
VARIANT_DEFAULT = "--variant=int64"
VARIANT_OTHER = "--variant=integer-tail"


def _ghc() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def _wasmtime() -> str | None:
    return shutil.which("wasmtime")


def _compiler() -> Path | None:
    if COMPILER.is_file():
        return COMPILER
    if ALT_COMPILER.is_file():
        return ALT_COMPILER
    return None


def _sdk_env() -> dict:
    env = dict(os.environ)
    for cand in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(cand).exists():
            env["LIBRARY_PATH"] = f"{cand}/usr/lib"
            break
    return env


def _git(args: list[str]) -> subprocess.CompletedProcess[str] | None:
    try:
        proc = subprocess.run(
            ["git"] + args, capture_output=True, text=True, timeout=120,
            cwd=str(ROOT),
        )
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc


def _pre_change_source(rel: str, marker: str) -> str:
    """Pre-change bytes of a tracked file.

    Resolves the parent of the oldest commit that changed the count
    of MARKER under REL (the fix commit that introduced the marker),
    so the comparison never pins bare ``HEAD`` once committed. Falls
    back to ``HEAD`` while the fix is still uncommitted. Skips when
    git metadata is unavailable (e.g. no ``.git``).
    """
    log = _git(["log", "--reverse", "--format=%P",
                "-S", marker, "--", rel])
    if log is None:
        raise unittest.SkipTest("git metadata unavailable; skipping .git check")
    parents = (log.stdout or "").strip().split()
    rev = parents[0] if parents else "HEAD"
    show = _git(["show", f"{rev}:{rel}"])
    if show is None:
        raise unittest.SkipTest(f"cannot materialize {rev}:{rel}")
    return show.stdout


def _fix_parent_and_rev() -> tuple[str | None, str]:
    """(parent, rev) of the oldest commit changing the MARKER count.

    Returns (None, "HEAD") while the fix is still uncommitted,
    mirroring _pre_change_source.
    """
    log = _git(["log", "--reverse", "--format=%H %P",
                "-S", MARKER, "--",
                str(DRIVER_SRC.relative_to(ROOT))])
    if log is None:
        raise unittest.SkipTest("git metadata unavailable; skipping .git check")
    words = (log.stdout or "").strip().split()
    if len(words) >= 2:
        return words[1], words[0]
    return None, "HEAD"


def _new_code_chunk() -> str:
    """Added lines of the fix diff only, never the whole file."""
    parent, rev = _fix_parent_and_rev()
    rel = str(DRIVER_SRC.relative_to(ROOT))
    if parent is None:
        diff = _git(["diff", "HEAD", "--", rel])
    else:
        diff = _git(["diff", parent, rev, "--", rel])
    if diff is None:
        raise unittest.SkipTest("git metadata unavailable; skipping .git check")
    added = [
        line[1:] for line in (diff.stdout or "").splitlines()
        if line.startswith("+") and not line.startswith("+++")
    ]
    if not added:
        raise unittest.SkipTest("cannot materialize the new-driver diff")
    return "\n".join(added)


def _typecheck(ghc: str, targets: list[Path], objdir: Path) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", "-j2", "-fno-code", "-Wall", "-Werror"]
    for pkg in PACKAGES:
        cmd += ["-hide-all-packages", "-package", pkg] \
            if pkg == PACKAGES[0] else ["-package", pkg]
    for inc in (ROOT / "native-hs" / "wasmgc",
                ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"):
        cmd.append(f"-i{inc}")
    cmd += [str(t) for t in targets] + ["-outputdir", str(objdir)]
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT),
        env=_sdk_env(),
    )


def _compile_target(compiler: Path, work: Path) -> tuple[Path, str]:
    """Compile tail-sum to WASI CLI; return (wasm, stdout)."""
    work.mkdir(parents=True, exist_ok=True)
    artifact = work / "tailsum.wasm"
    proc = subprocess.run(
        [str(compiler), "--target", "wasmgc",
         "--source", str(TAILSUM),
         "--harness-dir", str(HARNESS_DIR),
         "--out", str(artifact),
         "--workdir", str(work / "target-work")],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return artifact, (proc.stdout or "") + (proc.stderr or "")


def _compile_native(ghc: str, work: Path) -> Path:
    """Compile tail-sum natively; return the binary path."""
    work.mkdir(parents=True, exist_ok=True)
    binary = work / "tailsum-native"
    objdir = work / "native-obj"
    objdir.mkdir(exist_ok=True)
    proc = subprocess.run(
        [ghc, "--make", "-O2", f"-i{HARNESS_DIR}",
         str(TAILSUM), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
        env=_sdk_env(),
    )
    if proc.returncode != 0 or not binary.is_file():
        raise AssertionError(
            "native tail-sum build failed:\n" + proc.stdout + proc.stderr)
    return binary


def _run(cmd: list[str], timeout: int = 120) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=timeout,
        cwd=str(ROOT),
    )


class RegressionDefectsTest(unittest.TestCase):
    """Exact pre/post characterization of the string-flag defect."""

    def test_string_flags_unvalidated_before_fix(self) -> None:
        rel = str(DRIVER_SRC.relative_to(ROOT))
        old = _pre_change_source(rel, MARKER)
        self.assertNotIn(MARKER, old)
        self.assertNotIn(PSFIELD, old)
        # Every string flag fell into the unknown-extra arm.
        self.assertIn(OLD_WALK_LINE, old)

    def test_string_flags_validated_after_fix(self) -> None:
        now = DRIVER_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER, now)
        self.assertIn(PSFIELD, now)
        self.assertNotIn(OLD_WALK_LINE, now)
        self.assertIn("Note [%s]" % NOTE_TITLE, now)
        # The unknown-extra discipline survives for genuinely
        # unknown flags (cross-lane pin honored).
        self.assertIn("decimal values are ignored", now)


class PositiveBehaviorTest(unittest.TestCase):
    """Live pairing of the default string-flag choice."""

    def test_default_variant_pairs_live(self) -> None:
        ghc = _ghc()
        wasmtime = _wasmtime()
        compiler = _compiler()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        if wasmtime is None:
            raise unittest.SkipTest("no wasmtime on PATH")
        if compiler is None:
            self.fail("missing compiler binary: build canonical-multibackend-build first")
        self.assertTrue(TAILSUM.is_file(), msg="missing canonical tail-sum source")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            artifact, log = _compile_target(compiler, work / "target")
            self.assertTrue(
                artifact.is_file(),
                msg="tail-sum WASI emission failed:\n" + log)
            self.assertIn("CANONICAL_COMPILE_OK", log)
            native = _compile_native(ghc, work / "native")
            argv = list(SMALL_ARGV) + [VARIANT_DEFAULT]
            # External verifier on the exact linked bytes (INV-QUAL-002).
            vc = _run([wasmtime, "compile", str(artifact),
                       "-o", str(work / "tailsum.cwasm")])
            self.assertEqual(vc.returncode, 0, vc.stderr)
            wasm = _run([wasmtime, "run", str(artifact), "--"] + argv)
            self.assertEqual(wasm.returncode, 0, wasm.stderr)
            nat = _run([str(native)] + argv)
            self.assertEqual(nat.returncode, 0, nat.stderr)
            self.assertEqual(wasm.stdout, nat.stdout)
            self.assertTrue(wasm.stdout, msg="empty paired stdout")
            # Second seed: outputs agree and differ across seeds
            # (INV-TEST-004 anti-prebaking rule).
            argv2 = [a if not a.startswith("--seed=")
                     else "--seed=2" for a in argv]
            wasm2 = _run([wasmtime, "run", str(artifact), "--"] + argv2)
            nat2 = _run([str(native)] + argv2)
            self.assertEqual(wasm2.returncode, 0, wasm2.stderr)
            self.assertEqual(nat2.returncode, 0, nat2.stderr)
            self.assertEqual(wasm2.stdout, nat2.stdout)
            self.assertNotEqual(wasm.stdout, wasm2.stdout)

    def test_omitted_string_flag_takes_default(self) -> None:
        ghc = _ghc()
        wasmtime = _wasmtime()
        compiler = _compiler()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        if wasmtime is None:
            raise unittest.SkipTest("no wasmtime on PATH")
        if compiler is None:
            self.fail("missing compiler binary: build canonical-multibackend-build first")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            artifact, log = _compile_target(compiler, work / "target")
            self.assertTrue(
                artifact.is_file(),
                msg="tail-sum WASI emission failed:\n" + log)
            native = _compile_native(ghc, work / "native")
            wasm = _run([wasmtime, "run", str(artifact), "--"] + SMALL_ARGV)
            nat = _run([str(native)] + SMALL_ARGV)
            self.assertEqual(wasm.returncode, 0, wasm.stderr)
            self.assertEqual(nat.returncode, 0, nat.stderr)
            self.assertEqual(wasm.stdout, nat.stdout)

    def test_touched_module_wall_werror_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            proc = _typecheck(ghc, [DRIVER_SRC], objdir)
            self.assertEqual(
                proc.returncode, 0,
                "touched module not -Wall -Werror clean:\n"
                + proc.stdout + proc.stderr,
            )

    def test_note_cross_reference_resolves(self) -> None:
        text = DRIVER_SRC.read_text(encoding="utf-8")
        defs = re.findall(r"-- Note \[([^\]\n]+)\]", text)
        self.assertEqual(
            defs.count(NOTE_TITLE), 1,
            msg="Note [%s] must be defined exactly once" % NOTE_TITLE)
        self.assertGreater(
            len(re.findall(
                r"See Note \[%s\]" % re.escape(NOTE_TITLE), text)),
            0,
            msg="driver must reference the Note")

    def test_no_benchmark_special_casing(self) -> None:
        chunk = _new_code_chunk()
        for name in FORBIDDEN_NAMES:
            self.assertIsNone(
                re.search(r"(?<![\w$-])" + re.escape(name)
                          + r"(?![\w$-])", chunk),
                msg="new driver code mentions benchmark %r" % name)


class NegativeRefusalTest(unittest.TestCase):
    """Non-default and unknown string flags fail closed."""

    def test_nondefault_variant_fails_closed(self) -> None:
        wasmtime = _wasmtime()
        compiler = _compiler()
        if wasmtime is None:
            raise unittest.SkipTest("no wasmtime on PATH")
        if compiler is None:
            self.fail("missing compiler binary: build canonical-multibackend-build first")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            artifact, log = _compile_target(compiler, work)
            self.assertTrue(
                artifact.is_file(),
                msg="tail-sum WASI emission failed:\n" + log)
            argv = list(SMALL_ARGV) + [VARIANT_OTHER]
            proc = _run([wasmtime, "run", str(artifact), "--"] + argv)
            self.assertNotEqual(proc.returncode, 0)
            self.assertEqual(proc.stdout, "")

    def test_unknown_string_extra_fails_closed(self) -> None:
        wasmtime = _wasmtime()
        compiler = _compiler()
        if wasmtime is None:
            raise unittest.SkipTest("no wasmtime on PATH")
        if compiler is None:
            self.fail("missing compiler binary: build canonical-multibackend-build first")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            artifact, log = _compile_target(compiler, work)
            self.assertTrue(
                artifact.is_file(),
                msg="tail-sum WASI emission failed:\n" + log)
            argv = list(SMALL_ARGV) + [VARIANT_DEFAULT,
                                        "--bogus-str=xyz"]
            proc = _run([wasmtime, "run", str(artifact), "--"] + argv)
            self.assertNotEqual(proc.returncode, 0)
            self.assertEqual(proc.stdout, "")

    def test_unknown_decimal_extra_ignored(self) -> None:
        wasmtime = _wasmtime()
        compiler = _compiler()
        if wasmtime is None:
            raise unittest.SkipTest("no wasmtime on PATH")
        if compiler is None:
            self.fail("missing compiler binary: build canonical-multibackend-build first")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            artifact, log = _compile_target(compiler, work)
            self.assertTrue(
                artifact.is_file(),
                msg="tail-sum WASI emission failed:\n" + log)
            base = list(SMALL_ARGV) + [VARIANT_DEFAULT]
            plain = _run([wasmtime, "run", str(artifact), "--"] + base)
            extra = _run([wasmtime, "run", str(artifact), "--"] + base
                         + ["--bogus-num=123"])
            self.assertEqual(plain.returncode, 0, plain.stderr)
            self.assertEqual(extra.returncode, 0, extra.stderr)
            self.assertEqual(extra.stdout, plain.stdout)


if __name__ == "__main__":
    unittest.main()
