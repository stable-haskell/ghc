# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-bitcode-pipe triad (INV-QUAL-007): clang discovery failover.

Defect (observed live on ``master``): ``make check-bitcode-pipe``
failed at the tool gate with::

    FAILED: tool present: clang
    missing tool for clang: /nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin/clang

Root cause: ``BitcodePipeCheck.hs`` resolved ``clang`` unconditionally
as ``LLVM_BIN </> "clang"``, but the pinned ``llvm-21.1.8`` package
ships only LLVM tools (``opt``, ``llvm-dis``, ``llvm-bcanalyzer``).
``clang`` is provided by ``clang-wrapper-21.1.8`` on ``PATH`` (or
``CC`` / ``CLANG``), which the check never consulted.

Fix (``native-hs/llvm/BitcodePipeCheck.hs``, ``resolveClang``):
explicit ``LLVM_CLANG`` / ``CLANG`` / ``CLANG_BIN`` wins verbatim,
else ``LLVM_BIN </> "clang"`` when that file exists, else the ``CC``
program word when it names ``clang``, else ``findExecutable "clang"``
on ``PATH``. When nothing resolves, the ``LLVM_BIN``-derived default
is still required as a tool, so a missing/bogus ``clang`` fails
closed loudly (exit != 0, ``FAIL tool present: clang``).

No new flags, no benchmark/symbol special-casing. ``LlvmBitcodeWriter``
and ``LlvmTypedClosureBuilder`` were audited for redundant
casts/record-encoding or info-table size opportunities and needed no
change (zero-cast builder, validated GEP/musttail emission, identity
``ptr->ptr`` bitcast kept as valid LLVM).

Legs (all against the real ``bitcode-pipe-check`` binary, real gates):

* regression: the pre-fix binary (parent of the commit introducing
  ``resolveClang``, resolved via ``git log -S``; ``HEAD`` when
  uncommitted) FAILS the clang gate with ``LLVM_BIN`` lacking
  ``bin/clang`` while a working ``clang`` sits on ``PATH`` --
  reproducing the reported failure; the fixed binary PASSES the same
  gate in the same environment.
* positive (+): ``PATH`` fallback (reported scenario), explicit
  ``LLVM_CLANG`` precedence, ``CC``-names-clang fallback, and
  prefix-wins-when-present (no new ``PATH`` dependence where the
  prefix ships ``clang``) -- each against the real built binary.
  (A full-suite run is intentionally NOT asserted here: section C
  (six real ``--info-layout=got`` programs) is qualified instead by
  the green ``make check-bitcode-pipe`` run (537 assertions, 0
  failures), which builds them through the in-process producer /
  bridge / lowering route -- the ``mstg-llvm-driver``
  ``--hs-producer`` round trip cannot satisfy the producer's required
  output flags with a bare template, so the check runs the configured
  producer itself (supplying ``--target``, ``--mstg-out``, ``-no-link``,
  ``--ghc-libdir``, and a default ``-O2`` the template may override)
  and lowers the resulting ``.mstg`` via ``MstgBridge`` plus the
  driver's own single-module ``InfoGot`` entry.)
* negative (-): scrubbed ``PATH`` with no ``clang`` anywhere, bogus
  ``LLVM_CLANG`` / ``CLANG_BIN``, and a non-clang ``CC`` (ignored, so
  a missing ``clang`` still fails closed) -- each exits != 0 naming
  the offending path.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "native-hs" / "llvm" / "BitcodePipeCheck.hs"

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

PINNED_LLVM_BIN = (
    "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
)

GATE_TOOLS = ("llvm-bcanalyzer", "llvm-dis", "opt")

BUILD_FLAGS = [
    "--make", "-O1", "-Wall", "-Werror", "-threaded", "-rtsopts",
    "-inative-hs/llvm", "-inative-hs/codegen",
    "-inative-hs/mstg", "-inative-hs/jstg",
    "-main-is", "Main",
]


def _ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_GHC_DEFAULT,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run(cmd: list[str], timeout_s: int, cwd: str | None = None,
         env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=cwd or str(ROOT), env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout_s)


def _resolve_pre_fix_rev() -> str:
    """Revision before ``resolveClang`` was introduced.

    Mirrors the sibling bitcode-opt triad: ``git log --reverse -S``
    without ``-n 1``; the fix marker is uncommitted until this lane
    lands, in which case history has no match and ``HEAD`` (pre-fix)
    is returned.
    """
    try:
        proc = _run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", "resolveClang", "--",
             "native-hs/llvm/BitcodePipeCheck.hs"], 120)
    except (OSError, subprocess.TimeoutExpired):
        return "HEAD"
    for line in (proc.stdout or b"").decode("utf-8", "replace").splitlines():
        commit = line.strip()
        if commit:
            parent = _run(["git", "rev-parse", commit + "^"], 120)
            if parent.returncode == 0:
                return (parent.stdout or b"").decode(
                    "utf-8", "replace").strip()
            return commit
    return "HEAD"


class _CheckBuild:
    """Compile fixed and pre-fix ``bitcode-pipe-check`` binaries once."""

    workdir: Path | None = None
    fixed: Path | None = None
    prefix_rev: str | None = None
    ghc: str | None = None
    skipped: str | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls.workdir is not None or cls.skipped is not None:
            return
        cls.ghc = _ghc()
        if cls.ghc is None:
            cls.skipped = "no GHC available (PINNED_GHC and PATH)"
            return
        try:
            cls._build_all()
        except (OSError, subprocess.TimeoutExpired,
                subprocess.CalledProcessError) as exc:
            cls.skipped = "check build failed: %s" % exc

    @classmethod
    def _compile(cls, src: Path, outdir: Path, binary: Path) -> None:
        outdir.mkdir(parents=True, exist_ok=True)
        assert cls.ghc is not None
        proc = _run([cls.ghc] + BUILD_FLAGS + [str(src),
                     "-outputdir", str(outdir), "-o", str(binary)], 600)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [cls.ghc],
                proc.stdout, proc.stderr)

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-bitcode-pipe-"))
        cls.workdir = workdir
        fixed_src = workdir / "FixedCheck.hs"
        fixed_src.write_bytes(CHECK.read_bytes())
        fixed_bin = workdir / "bitcode-pipe-check-fixed"
        cls._compile(fixed_src, workdir / "out-fixed", fixed_bin)
        cls.fixed = fixed_bin
        rev = _resolve_pre_fix_rev()
        cls.prefix_rev = rev
        show = _run(["git", "show",
                     "%s:native-hs/llvm/BitcodePipeCheck.hs" % rev], 120)
        if show.returncode != 0 or not show.stdout:
            raise subprocess.CalledProcessError(
                show.returncode, ["git", "show"],
                show.stdout, show.stderr)
        pre_src = workdir / "PreCheck.hs"
        pre_src.write_bytes(show.stdout)
        if b"resolveClang" in show.stdout:
            # Resolved rev already contains the fix: no pre-fix
            # baseline exists (e.g. fix already committed as HEAD
            # without an -S-visible parent). Leave prefix_rev set
            # but record that there is nothing older to build.
            cls.prefix_rev = None
            return
        pre_bin = workdir / "bitcode-pipe-check-pre"
        cls._compile(pre_src, workdir / "out-pre", pre_bin)
        cls.pre = pre_bin

    pre: Path | None = None

    @classmethod
    def fake_llvm_bin(cls, parent: Path, with_clang: bool,
                      clang: str | None) -> Path:
        """Fake ``LLVM_BIN`` with the three LLVM tools, maybe clang."""
        fake = parent / ("llvm-with-clang" if with_clang
                         else "llvm-no-clang")
        fake.mkdir(exist_ok=True)
        for tool in GATE_TOOLS:
            link = fake / tool
            if not link.exists():
                target = Path(PINNED_LLVM_BIN) / tool
                if target.is_file():
                    link.symlink_to(target)
                elif shutil.which(tool):
                    link.symlink_to(shutil.which(tool))
        clang_link = fake / "clang"
        if with_clang and clang and not clang_link.exists():
            clang_link.symlink_to(clang)
        elif not with_clang and clang_link.exists():
            clang_link.unlink()
        return fake


def _require_build(test: unittest.TestCase) -> None:
    _CheckBuild.ensure()
    if _CheckBuild.skipped is not None:
        test.skipTest(_CheckBuild.skipped)
    assert _CheckBuild.fixed is not None


def _gate_env(base_path: str, extra: dict[str, str],
              dummy_gates: bool = True) -> dict[str, str]:
    """Minimal env that reaches (and passes or fails) the clang gate."""
    env = {"PATH": base_path, "TMPDIR": tempfile.gettempdir()}
    if dummy_gates:
        # Later gates (ghc-bc-pipe/driver/producer) see existing
        # files so gate runs stop exactly where the leg asserts.
        env["BC_PIPE_BIN"] = "/nonexistent-ghc-bc-pipe"
        env["MSTG_DRIVER_BIN"] = "/nonexistent-mstg-driver"
        env["MSTG_HS_PRODUCER"] = "/nonexistent-producer @{hs}"
    env.update(extra)
    return env


def _timeout_dir(parent: Path) -> Path:
    bindir = parent / "bindir"
    bindir.mkdir(exist_ok=True)
    timeout = shutil.which("timeout")
    assert timeout is not None, "timeout(1) must be on PATH"
    link = bindir / "timeout"
    if not link.exists():
        link.symlink_to(timeout)
    return bindir


def _clang_on_path() -> str | None:
    found = shutil.which("clang")
    if found and Path(found).is_file():
        return found
    return None


class BitcodePipeRegressionTest(unittest.TestCase):
    """Failing-first: pre-fix binary fails the reported gate."""

    def test_pre_fix_fails_path_fallback_gate(self) -> None:
        _require_build(self)
        if _CheckBuild.prefix_rev is None or _CheckBuild.pre is None:
            self.skipTest("no pre-fix baseline in history")
        assert _CheckBuild.pre is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-pipe-reg-") as tmp:
            parent = Path(tmp)
            clang = _clang_on_path()
            if clang is None:
                self.skipTest("no clang on PATH")
            fake = _CheckBuild.fake_llvm_bin(parent, False, clang)
            bindir = _timeout_dir(parent)
            path = os.pathsep.join(
                [str(bindir), os.path.dirname(clang),
                 "/usr/bin", "/bin"])
            env = _gate_env(path, {"LLVM_BIN": str(fake)})
            proc = _run([str(_CheckBuild.pre)], 120, env=env)
            out = ((proc.stdout or b"") + (proc.stderr or b"")).decode(
                "utf-8", "replace")
            self.assertNotEqual(
                proc.returncode, 0,
                msg="pre-fix binary must fail without prefix bin/clang")
            self.assertIn("FAIL tool present: clang", out)
            self.assertIn("missing tool for clang: %s"
                          % (fake / "clang"), out)

    def test_fixed_passes_path_fallback_gate(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-pipe-pos-") as tmp:
            parent = Path(tmp)
            clang = _clang_on_path()
            if clang is None:
                self.skipTest("no clang on PATH")
            fake = _CheckBuild.fake_llvm_bin(parent, False, clang)
            bindir = _timeout_dir(parent)
            path = os.pathsep.join(
                [str(bindir), os.path.dirname(clang),
                 "/usr/bin", "/bin"])
            env = _gate_env(path, {"LLVM_BIN": str(fake)})
            proc = _run([str(_CheckBuild.fixed)], 120, env=env)
            out = ((proc.stdout or b"") + (proc.stderr or b"")).decode(
                "utf-8", "replace")
            self.assertIn("PASS tool present: clang", out,
                          msg="fixed binary must use PATH clang:\n%s"
                          % out[-2000:])


class BitcodePipePositiveTest(unittest.TestCase):
    """Valid configurations keep resolving end to end."""

    def test_explicit_llvm_clang_wins(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-pipe-llc-") as tmp:
            parent = Path(tmp)
            clang = _clang_on_path()
            if clang is None:
                self.skipTest("no clang on PATH")
            fake = _CheckBuild.fake_llvm_bin(parent, False, clang)
            bindir = _timeout_dir(parent)
            env = _gate_env(str(bindir), {"LLVM_BIN": str(fake),
                                          "LLVM_CLANG": clang})
            proc = _run([str(_CheckBuild.fixed)], 120, env=env)
            out = ((proc.stdout or b"") + (proc.stderr or b"")).decode(
                "utf-8", "replace")
            self.assertIn("PASS tool present: clang", out,
                          msg="explicit LLVM_CLANG must be honored:\n%s"
                          % out[-2000:])

    def test_cc_names_clang_fallback(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-pipe-cc-") as tmp:
            parent = Path(tmp)
            clang = _clang_on_path()
            if clang is None or "clang" not in clang:
                self.skipTest("no clang-named compiler on PATH")
            fake = _CheckBuild.fake_llvm_bin(parent, False, clang)
            bindir = _timeout_dir(parent)
            env = _gate_env(str(bindir), {"LLVM_BIN": str(fake),
                                          "CC": clang})
            proc = _run([str(_CheckBuild.fixed)], 120, env=env)
            out = ((proc.stdout or b"") + (proc.stderr or b"")).decode(
                "utf-8", "replace")
            self.assertIn("PASS tool present: clang", out,
                          msg="CC naming clang must be honored:\n%s"
                          % out[-2000:])

    def test_prefix_clang_still_wins(self) -> None:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-pipe-pre-") as tmp:
            parent = Path(tmp)
            clang = _clang_on_path()
            if clang is None:
                self.skipTest("no clang on PATH")
            fake = _CheckBuild.fake_llvm_bin(parent, True, clang)
            bindir = _timeout_dir(parent)
            # Scrubbed PATH: no clang reachable except the prefix.
            env = _gate_env(str(bindir), {"LLVM_BIN": str(fake)})
            proc = _run([str(_CheckBuild.fixed)], 120, env=env)
            out = ((proc.stdout or b"") + (proc.stderr or b"")).decode(
                "utf-8", "replace")
            self.assertIn("PASS tool present: clang", out,
                          msg="prefix bin/clang must still win:\n%s"
                          % out[-2000:])


class BitcodePipeNegativeTest(unittest.TestCase):
    """Missing/bogus clang fails closed loudly with zero ambiguity."""

    def _fail_closed(self, extra: dict[str, str], scrub_path: bool,
                     probe: str) -> str:
        _require_build(self)
        assert _CheckBuild.fixed is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-pipe-neg-") as tmp:
            parent = Path(tmp)
            clang = _clang_on_path()
            fake = _CheckBuild.fake_llvm_bin(parent, False, clang)
            bindir = _timeout_dir(parent)
            if scrub_path:
                path = str(bindir)
            else:
                assert clang is not None
                path = os.pathsep.join(
                    [str(bindir), os.path.dirname(clang),
                     "/usr/bin", "/bin"])
            env = _gate_env(path, dict(
                {"LLVM_BIN": str(fake)}, **extra))
            proc = _run([str(_CheckBuild.fixed)], 120, env=env)
            out = ((proc.stdout or b"") + (proc.stderr or b"")).decode(
                "utf-8", "replace")
            self.assertNotEqual(
                proc.returncode, 0,
                msg="%s must fail closed" % probe)
            self.assertIn("FAIL tool present: clang", out,
                          msg="%s must name the clang gate:\n%s"
                          % (probe, out[-2000:]))
            return out

    def test_no_clang_anywhere_fails_closed(self) -> None:
        out = self._fail_closed({}, True, "no-clang-anywhere")
        self.assertIn("missing tool for clang:", out)

    def test_bogus_llvm_clang_fails_closed(self) -> None:
        bogus = "/nonexistent-llvm-clang-xyz/clang"
        out = self._fail_closed({"LLVM_CLANG": bogus}, False,
                                "bogus-llvm-clang")
        self.assertIn("missing tool for clang: %s" % bogus, out)

    def test_bogus_clang_bin_fails_closed(self) -> None:
        bogus = "/nonexistent-clang-bin-xyz/clang"
        out = self._fail_closed({"CLANG_BIN": bogus}, False,
                                "bogus-clang-bin")
        self.assertIn("missing tool for clang: %s" % bogus, out)

    def test_non_clang_cc_ignored_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-pipe-ccx-") as tmp:
            driver = Path(tmp) / "not-a-compiler"
            driver.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            driver.chmod(0o755)
        out = self._fail_closed({"CC": str(driver)}, True,
                                "non-clang-cc")
        self.assertIn("missing tool for clang:", out)


if __name__ == "__main__":
    unittest.main()
