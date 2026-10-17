# SPDX-License-Identifier: Apache-2.0
"""Upstream GHC testsuite execution route (source-only until leased runs).

Route seam (binding): each selected case compiles its FRESH ``.hs`` through
the INSTALLED target-prefixed compiler (``bin/jvm-unknown-java25-ghc`` under
the env-selected ``GHC_JVM_EXEC_INSTALL_HOME``, never a dev-tree binary);
then ONLY the jar is copied elsewhere and run as plain copied ``java -jar``
under the maintained deny-default sandbox profile.

This module is REAL execution plumbing, not a boolean/text-screen claim:
:func:`run_selected` compiles, copies, runs, and compares bytes. It reuses
the maintained pins/sandbox/resource utilities read-only (``jvm_sandbox``,
``procgroup``, ``agent_env``) and never shells out through a string.

Status: RED-UNVERIFIED. Leased native+JVM execution stays integrator-owned;
until the leased window runs, every leg reports ``red-unverified`` and no
acceptance is claimed. No official whole-testsuite invocation claim and no
Goal 17 claim are made here.

Upstream source (read-only, never copied): the pinned testsuite store at
``TESTSUITE_STORE`` (rev ``TESTSUITE_REV``). Upstream license:
BSD-3-Clause-style GHC license, ``LICENSE:1-12`` under that store; these 4
cases are not GPL exceptions. License text is NOT copied into this file.

Case selection: primops/should_run T6026 + T21624, codeGen/should_run
cgrun003 + cgrun007. Every declaration is exactly
``test(NAME,normal,compile_and_run,[''])``; only unchanged ``.hs``/``.stdout``
are used (no companions/stdin/runargs/stderr; exit 0, empty stderr).

Ways: native legs carry NO per-test/threaded/optimization flags. The common
driver flags the helper itself uses are recorded in ``NATIVE_COMMON_FLAGS``.
The pre-existing ``run_conformance.native_capture`` ``-threaded`` default is
preserved as the explicitly recorded ``native-threaded`` WAY variant, never
silently treated as original-test qualification. Installed CLI legs pass
``-O0`` explicitly (the route's normal default, not the driver's own O1
default).

Inventory: comments-aware parse of both ``all.T`` files counts 53 primops +
174 codeGen = 227 live declarations with no duplicate names. The naive
``test\\(`` regex wrongly admits the COMMENTED duplicate T7319 at codeGen
``all.T:123``; the parser below strips comments first and asserts the
exclusion. Selected 4/227; the other 223 are reported not-run, never
skipped-silently. Unsupported dynamic ``all.T`` setup/features
(``setTestOpts``, non-canonical declarations) stay explicit in the report;
no regex admits new cases.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import sys
import tempfile
from dataclasses import dataclass, field
from pathlib import Path

HERE = Path(__file__).resolve()
SCRIPTS = HERE.parent

# Pinned upstream testsuite store (read-only root).
TESTSUITE_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
TESTSUITE_STORE = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
PRIMOPS_ALL_T = TESTSUITE_STORE / "testsuite/tests/primops/should_run/all.T"
CODEGEN_ALL_T = TESTSUITE_STORE / "testsuite/tests/codeGen/should_run/all.T"
# Upstream license reference (path+line; text never copied here).
UPSTREAM_LICENSE = TESTSUITE_STORE / "LICENSE"
UPSTREAM_LICENSE_LINES = (1, 12)

# Env selectors. Missing selectors SKIP loudly (never acceptance).
EXEC_INSTALL_HOME_ENV = "GHC_JVM_EXEC_INSTALL_HOME"
NATIVE_GHC_ENV = "GHC_JVM_EXEC_NATIVE_GHC"
DEMO_PROG = "jvm-unknown-java25-ghc"

# Bounded execution (borrowed magnitudes from the maintained utilities).
COMPILE_TIMEOUT = 1800.0
RUN_TIMEOUT = 120.0
CPU_FACTOR = 4

# Installed CLI legs pass -O0 explicitly (route normal default).
INSTALLED_OPT = "-O0"
# Native legs: no per-test/threaded/optimization flags. These common driver
# flags are the only ones the helper itself adds (mode + output layout; no
# lint/package/diagnostic extras).
NATIVE_COMMON_FLAGS: tuple[str, ...] = ("--make",)
NATIVE_WAY_BASE = "native"
# Explicitly recorded WAY variant mirroring run_conformance.native_capture's
# -threaded default (+ -rtsopts is added only when runtime_flags exist, which
# the selected cases never declare). Never original-test qualification.
NATIVE_WAY_THREADED = "native-threaded"
NATIVE_WAYS = (NATIVE_WAY_BASE, NATIVE_WAY_THREADED)


@dataclass(frozen=True)
class Case:
    """One selected upstream case (filenames only; bytes stay upstream)."""

    name: str
    subdir: str  # "primops/should_run" | "codeGen/should_run"
    hs_sha256: str
    stdout_sha256: str
    expected: bytes


CASES: tuple[Case, ...] = (
    Case("T6026", "primops/should_run",
         "d5751e50c78c2f919bea22eb04bcf5bbca98cb408a324ea7ae0fa9e0274a34b2",
         "25d4f2a86deb5e2574bb3210b67bb24fcc4afb19f93a7b65a057daa874a9d18e",
         b"11\n"),
    Case("T21624", "primops/should_run",
         "393108bac3dd843d85f481885c5a73da183e41cfc68976eabb394972fbc84a7e",
         "a9ac0c3ac83c40e1b4c3416066d63d324ee9f8c144641dfeed72d140b6557245",
         b"True\n"),
    Case("cgrun003", "codeGen/should_run",
         "834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e",
         "084c799cd551dd1d8d5c5f9a5d593b2e931f5e36122ee5c793c1d08a19839cc0",
         b"42\n"),
    Case("cgrun007", "codeGen/should_run",
         "99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6",
         "f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06",
         b"5\n"),
)

EXPECTED_INVENTORY = {"primops": 53, "codeGen": 174, "total": 227}


def case_dir(case: Case) -> Path:
    return TESTSUITE_STORE / "testsuite/tests" / case.subdir


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def verify_case_hashes(cases: tuple[Case, ...] = CASES) -> None:
    """Fail closed: every recorded hash must match before anything is written."""
    for case in cases:
        d = case_dir(case)
        hs = d / f"{case.name}.hs"
        out = d / f"{case.name}.stdout"
        if _sha256(hs) != case.hs_sha256:
            raise ValueError(f"{case.name}.hs hash mismatch; refusing")
        if _sha256(out) != case.stdout_sha256:
            raise ValueError(f"{case.name}.stdout hash mismatch; refusing")
        if out.read_bytes() != case.expected:
            raise ValueError(f"{case.name}.stdout bytes differ from recorded expected")


# ------------------------------------------------ inventory (pure file reads)

_DECL = re.compile(
    r"test\('([^']+)'\s*,(.*?)(multi_compile_and_run|compile_and_run)\s*,\s*\[(.*?)\]\)",
    re.DOTALL,
)


def _strip_comments(text: str) -> str:
    """Cut ``#`` comments; a ``#`` inside quotes is not a comment."""
    out: list[str] = []
    sq = dq = esc = skipping = False
    for ch in text:
        if skipping:
            if ch == "\n":
                skipping = False
                out.append(ch)
            continue
        if esc:
            out.append(ch)
            esc = False
        elif ch == "\\" and (sq or dq):
            out.append(ch)
            esc = True
        elif ch == "'" and not dq:
            sq = not sq
            out.append(ch)
        elif ch == '"' and not sq:
            dq = not dq
            out.append(ch)
        elif ch == "#" and not sq and not dq:
            skipping = True
        else:
            out.append(ch)
    return "".join(out)


@dataclass
class Inventory:
    primops_names: list[str] = field(default_factory=list)
    codegen_names: list[str] = field(default_factory=list)
    noncanonical: list[str] = field(default_factory=list)
    setup_features: list[str] = field(default_factory=list)

    @property
    def total(self) -> int:
        return len(self.primops_names) + len(self.codegen_names)


def _parse_all_t(path: Path) -> tuple[list[str], list[str], list[str]]:
    """Return (live names, non-canonical names, setup features) for one all.T."""
    raw = path.read_text(encoding="utf-8")
    stripped = _strip_comments(raw)
    names: list[str] = []
    noncanonical: list[str] = []
    for m in _DECL.finditer(stripped):
        name, middle, kind, args = m.group(1), m.group(2), m.group(3), m.group(4)
        names.append(name)
        # `middle` carries the declaration's own trailing comma
        # (test('NAME', normal, compile_and_run, [''])).
        if not (kind == "compile_and_run" and middle.strip().rstrip(",").strip() == "normal"
                and args.strip() == "''"):
            noncanonical.append(name)
    setup = [ln.strip() for ln in stripped.splitlines()
             if ln.strip().startswith("setTestOpts")]
    return names, noncanonical, setup


def inventory() -> Inventory:
    inv = Inventory()
    inv.primops_names, nc1, s1 = _parse_all_t(PRIMOPS_ALL_T)
    inv.codegen_names, nc2, s2 = _parse_all_t(CODEGEN_ALL_T)
    inv.noncanonical = nc1 + nc2
    inv.setup_features = s1 + s2
    if len(inv.primops_names) != EXPECTED_INVENTORY["primops"]:
        raise ValueError(f"primops live={len(inv.primops_names)} != 53")
    if len(inv.codegen_names) != EXPECTED_INVENTORY["codeGen"]:
        raise ValueError(f"codeGen live={len(inv.codegen_names)} != 174")
    if inv.total != EXPECTED_INVENTORY["total"]:
        raise ValueError(f"total live={inv.total} != 227")
    seen: set[str] = set()
    dupes: set[str] = set()
    for n in inv.primops_names + inv.codegen_names:
        if n in seen:
            dupes.add(n)
        seen.add(n)
    if dupes:
        raise ValueError(f"duplicate live names: {sorted(dupes)}")
    if inv.codegen_names.count("T7319") != 1:
        raise ValueError("commented duplicate T7319 not excluded exactly-once")
    return inv


def selected_declarations_exact(inv: Inventory) -> None:
    """Every selected declaration is exactly test(NAME,normal,compile_and_run,[''])."""
    live = set(inv.primops_names) | set(inv.codegen_names)
    for case in CASES:
        if case.name not in live:
            raise ValueError(f"{case.name}: not a live declaration")
    for path in (PRIMOPS_ALL_T, CODEGEN_ALL_T):
        for line in path.read_text(encoding="utf-8").splitlines():
            for case in CASES:
                if line.startswith(f"test('{case.name}'"):
                    want = f"test('{case.name}', normal, compile_and_run, [''])"
                    if line != want:
                        raise ValueError(f"{case.name}: declaration not exact: {line!r}")


# ------------------------------------------------ selectors (missing => SKIP)

def resolve_demo_cmd(explicit_home: str | None = None) -> Path | None:
    home = explicit_home or os.environ.get(EXEC_INSTALL_HOME_ENV)
    if not home:
        return None
    cmd = Path(home) / "bin" / DEMO_PROG
    return cmd if cmd.is_file() else None


def resolve_native_ghc(explicit: str | None = None) -> Path | None:
    raw = explicit or os.environ.get(NATIVE_GHC_ENV)
    if not raw:
        return None
    ghc = Path(raw)
    return ghc if ghc.is_file() else None


# ------------------------------------------------ execution plumbing (leased)

@dataclass
class StageEvidence:
    argv: list[str] = field(default_factory=list)
    returncode: int | None = None
    stdout_bytes: int = 0
    stderr_bytes: int = 0
    artifact_sha256: str | None = None


@dataclass
class CaseReport:
    name: str
    leg: str
    status: str  # pass | compile-fail | runtime-diff-fail | unsupported | red-unverified
    native_bytes: int = 0
    jar_sha256: str | None = None
    copied_run_bytes: int = 0
    stages: dict[str, StageEvidence] = field(default_factory=dict)
    cleanup_owned: bool = False
    note: str = ""


def _scripts_on_path() -> None:
    if str(SCRIPTS) not in sys.path:
        sys.path.insert(0, str(SCRIPTS))


def compile_native(case: Case, hs: Path, work: Path, ghc: Path,
                   way: str = NATIVE_WAY_BASE) -> tuple[Path, StageEvidence]:
    """Build the oracle binary. No per-test flags; way selects -threaded variant."""
    _scripts_on_path()
    import procgroup  # noqa: E402
    from agent_env import sanitize_env  # noqa: E402
    if way not in NATIVE_WAYS:
        raise ValueError(f"unknown native way: {way}")
    out = work / "native-out"
    out.mkdir(parents=True, exist_ok=True)
    binary = work / "prog"
    argv = [str(ghc), *NATIVE_COMMON_FLAGS, "-outputdir", "out", "-o", str(binary)]
    if way == NATIVE_WAY_THREADED:
        argv.append("-threaded")  # recorded variant of run_conformance's default
    argv.append(hs.name)
    env = sanitize_env()
    env["TMPDIR"] = str(work)
    r = procgroup.run(argv, cwd=work, timeout=COMPILE_TIMEOUT, env=env)
    ev = StageEvidence(argv=argv, returncode=r.returncode,
                       stdout_bytes=len(r.stdout or ""),
                       stderr_bytes=len(r.stderr or ""))
    if r.returncode != 0:
        raise RuntimeError(f"{case.name} {way}: native build rc={r.returncode}")
    return binary, ev


def compile_installed(case: Case, hs: Path, work: Path, demo_cmd: Path) -> tuple[Path, StageEvidence]:
    """Compile FRESH .hs via the INSTALLED compiler with -O0 explicit."""
    _scripts_on_path()
    import procgroup  # noqa: E402
    from agent_env import sanitize_env  # noqa: E402
    jar = work / f"{case.name}.jar"
    argv = [str(demo_cmd), INSTALLED_OPT, "-o", str(jar), hs.name]
    env = sanitize_env()
    env["TMPDIR"] = str(work)
    env["HOME"] = str(work)
    r = procgroup.run(argv, cwd=work, timeout=COMPILE_TIMEOUT, env=env)
    ev = StageEvidence(argv=argv, returncode=r.returncode,
                       stdout_bytes=len(r.stdout or ""),
                       stderr_bytes=len(r.stderr or ""),
                       artifact_sha256=_sha256(jar) if jar.is_file() else None)
    if r.returncode != 0 or not jar.is_file():
        raise RuntimeError(f"{case.name} installed: build rc={r.returncode}")
    return jar, ev


def run_copied_jar(case: Case, jar: Path, run_dir: Path) -> tuple[bytes, bytes, StageEvidence]:
    """Copy ONLY the jar elsewhere; run plain copied `java -jar` sandboxed."""
    _scripts_on_path()
    import shutil as _shutil
    import jvm_sandbox  # noqa: E402
    copied = run_dir / f"{case.name}-copy.jar"
    _shutil.copyfile(jar, copied)
    java_home = os.environ.get("JAVA_HOME")
    java = str(Path(java_home) / "bin/java") if java_home else (
        shutil.which("java") or "java")
    argv = [java, "-jar", str(copied)]
    jdk = Path(java).resolve().parent.parent if java != "java" else None
    rec = jvm_sandbox.launch(argv, readable=[copied], timeout=RUN_TIMEOUT,
                             cpu_seconds=CPU_FACTOR * int(RUN_TIMEOUT),
                             jdk=jdk if (jdk and jdk.is_dir()) else None)
    out = rec.stdout if isinstance(rec.stdout, bytes) else rec.stdout.encode()
    err = rec.stderr if isinstance(rec.stderr, bytes) else rec.stderr.encode()
    ev = StageEvidence(argv=argv, returncode=rec.status,
                       stdout_bytes=len(out), stderr_bytes=len(err),
                       artifact_sha256=_sha256(copied))
    return out, err, ev


def run_native_binary(case: Case, binary: Path) -> tuple[bytes, bytes, StageEvidence]:
    """Run the oracle binary under the sandbox (mirrors run_conformance)."""
    _scripts_on_path()
    import jvm_sandbox  # noqa: E402
    rec = jvm_sandbox.launch([str(binary)],
                             readable=jvm_sandbox.native_inputs(binary),
                             timeout=RUN_TIMEOUT,
                             cpu_seconds=CPU_FACTOR * int(RUN_TIMEOUT),
                             jdk=None)
    out = rec.stdout if isinstance(rec.stdout, bytes) else rec.stdout.encode()
    err = rec.stderr if isinstance(rec.stderr, bytes) else rec.stderr.encode()
    ev = StageEvidence(argv=[str(binary)], returncode=rec.status,
                       stdout_bytes=len(out), stderr_bytes=len(err))
    return out, err, ev


def _fresh_hs(case: Case, work: Path) -> Path:
    """Stage a FRESH copy of the case source (hash-verified, never edited)."""
    verify_case_hashes((case,))
    src = case_dir(case) / f"{case.name}.hs"
    dst = work / f"{case.name}.hs"
    shutil.copyfile(src, dst)
    return dst


def run_case(case: Case, *, demo_cmd: Path | None, native_ghc: Path | None,
             legs: tuple[str, ...] = ("native", "installed")) -> list[CaseReport]:
    """Run one case across legs. Owned scratch only; owned cleanup always."""
    reports: list[CaseReport] = []
    if "native" in legs:
        if native_ghc is None:
            reports.append(CaseReport(case.name, NATIVE_WAY_BASE, "red-unverified",
                                      note="native GHC selector absent; leased run owed"))
        else:
            for way in NATIVE_WAYS:
                work = Path(tempfile.mkdtemp(prefix=f"exec-{case.name}-{way}-"))
                try:
                    hs = _fresh_hs(case, work)
                    binary, cev = compile_native(case, hs, work, native_ghc, way)
                    out, err, rev = run_native_binary(case, binary)
                    stages = {"compile": cev, "run": rev}
                    if rev.returncode != 0 or err != b"" or out != case.expected:
                        status = "runtime-diff-fail"
                    else:
                        status = "pass"
                    reports.append(CaseReport(case.name, way, status,
                                              native_bytes=len(out), stages=stages,
                                              note="native oracle leg"))
                except RuntimeError as e:
                    reports.append(CaseReport(case.name, way, "compile-fail", note=str(e)))
                finally:
                    shutil.rmtree(work, ignore_errors=True)
                    for r in reports:
                        if r.name == case.name and r.leg == way:
                            r.cleanup_owned = True
    if "installed" in legs:
        leg = "installed-jvm-O0"
        if demo_cmd is None:
            reports.append(CaseReport(case.name, leg, "red-unverified",
                                      note=f"{EXEC_INSTALL_HOME_ENV} absent; leased run owed"))
        else:
            work = Path(tempfile.mkdtemp(prefix=f"exec-{case.name}-jvm-"))
            try:
                hs = _fresh_hs(case, work)
                jar, cev = compile_installed(case, hs, work, demo_cmd)
                jar_sha = cev.artifact_sha256
                run_dir = Path(tempfile.mkdtemp(prefix=f"exec-{case.name}-rundir-"))
                try:
                    out, err, rev = run_copied_jar(case, jar, run_dir)
                finally:
                    shutil.rmtree(run_dir, ignore_errors=True)
                stages = {"compile": cev, "copied-run": rev}
                if rev.returncode != 0 or err != b"" or out != case.expected:
                    status = "runtime-diff-fail"
                else:
                    status = "pass"
                reports.append(CaseReport(case.name, leg, status,
                                          jar_sha256=jar_sha,
                                          copied_run_bytes=len(out),
                                          stages=stages,
                                          note="executable-JAR acceptance path"))
            except RuntimeError as e:
                reports.append(CaseReport(case.name, leg, "compile-fail", note=str(e)))
            finally:
                shutil.rmtree(work, ignore_errors=True)
                for r in reports:
                    if r.name == case.name and r.leg == leg:
                        r.cleanup_owned = True
    return reports


def summarize(inv: Inventory, reports: list[CaseReport]) -> dict[str, int | str]:
    """First-class denominators and counts."""
    counts: dict[str, int | str] = {
        "scanned-all.T": inv.total,
        "selected-bounded": len(CASES),
        "attempted": 0,
        "pass": 0,
        "compile-fail": 0,
        "runtime-diff-fail": 0,
        "unsupported": len(inv.noncanonical),
        "not-run": inv.total - len(CASES),
        "execution": "RED-UNVERIFIED (leased native+JVM runs integrator-owned)",
    }
    for r in reports:
        if r.status in ("pass", "compile-fail", "runtime-diff-fail"):
            counts["attempted"] = int(counts["attempted"]) + 1
            counts[r.status] = int(counts[r.status]) + 1
    return counts
