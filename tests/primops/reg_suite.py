#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0024 persistent regression suite: thin discovery/runner over existing drivers.

Discovers case manifests in ``tests/primops/reg_cases/*.json`` and runs them
strictly sequentially, one case at a time, through the EXISTING drivers only:

* focused Java checks (``WordArithmeticCheck`` etc.) via ``scripts/jvm_sandbox.py``
  (network-off sandbox, 512m heap, ``-Xverify:all``, wall/CPU/output caps);
* pinned-frontend compiled-Haskell execution via ``scripts/ghc_jvm.py build``;
* independent pinned-native-oracle differential (native GHC 9.14 bound in
  ``artifacts/native-ghc/manifest.json``);
* heavy compile steps supervised by ``scripts/agent_supervisor.py``;
* JVM modules built on demand by ``scripts/jvm_module_build_fast.py`` (narrow).

Usage:
  reg_suite.py --list
  reg_suite.py [--family word|int|sized|float|double|app|md5|startup]...
               [--case ID]... [--outroot DIR] [--permit-heavy]

UNDEF policy: rows a check reports as UNDEF are recorded under the leg's
``undef`` key with their native/jvm values and an informational agree flag.
They are NEVER relabeled to pass: undeclared observed UNDEF fails the leg,
and declared-but-unobserved UNDEF fails the leg (stale declaration).

ORACLE-DEFECT policy (FPEXACT-001): rows where the LANGUAGE defines the
result but the pinned native oracle violates it are reported as DEFECT
under the leg's ``oracle_defect`` key (indices + language constraint +
target-decision pointer), with retained native/jvm bytes. They are NEVER
labeled UNDEF (the language is defined there) and NEVER count as native
qualification: defined lines must match byte-exactly, exactly the declared
indices must appear as DEFECT rows (either direction of mismatch fails),
and a DEFECT row whose native side satisfies the constraint fails the leg
(stale defect: repin and remove the declaration). The JVM side of a DEFECT
row is asserted by the check against the recorded target decision.

Exit status: 0 when no leg fails (passes and skips); 1 on any failure;
2 on usage or manifest errors. Heavy legs (native capture, FE build) and
their dependent differentials SKIP without --permit-heavy; a case with skips
and no failures reports ``partial``.

Sandbox: every JVM/native execution goes through ``jvm_sandbox.launch`` with
the network-off profile. ``--no-sandbox`` exists ONLY for environments where
``sandbox-exec`` itself is unavailable (nested CI sandboxes deny it); it
keeps the same API, caps, capture files and cleanup, but each leg record is
marked ``sandbox: false`` and the summary carries ``sandbox_disabled: true``.
Acceptance runs keep the sandbox on.
"""
from __future__ import annotations

import argparse
import datetime
import hashlib
import importlib.util
import json
import os
import shutil
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
FIXTURES = ROOT / "tests" / "primops" / "fixtures"
CASES_DIR = ROOT / "tests" / "primops" / "reg_cases"
FAILCLOSED = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler" / "fixtures" / "failclosed"

FAMILIES = ("word", "int", "sized", "float", "double", "app", "md5", "startup",
            "mutvar", "offaddr", "prefetch", "raise", "wordarithmetic", "ccs", "array", "bulk",
            "delay", "bytearrayatomic", "stableptr", "offaddr64", "offaddr32byte",
            "offaddr16", "concurrency", "offaddratomic",
            "addrcopy", "bytearrayaddrcopy", "etctrace", "nativemath", "minmax",
            "vecbytearray", "wait",
            "wherefrom", "unpackclosure", "compactregion", "compactblock",
            "heapaddr", "apstackval", "allocationcounter", "bco",
            # Pre-existing reg_cases tags (other lanes' pending manifests).
            "addrpointeratomic", "annotatestack", "narrowbacas",
            "subwordaddrcas", "threadobserve", "vecfmaminmax")

# Pinned native-link directory for oracle GHC harnesses (task brief; literal,
# never a store search). Verified to exist before any native leg runs.
LIBICONV_LIBDIR = "/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib"

# Narrow-Java caps. Heap is 512m per the suite contract (acceptance allows <=1g).
JAVA_HEAP_MB = 512
JAVA_VERIFY_OPTS = ("-Xverify:all", "-XX:-UsePerfData", "-XX:ErrorFile={work}/hs_err_pid%p.log")
JAVA_TIMEOUT = 120.0
JAVA_CPU_SECONDS = 240
# Heavy capture caps (acceptance: native+FE captures <=180s each).
HEAVY_TIMEOUT = 180
NATIVE_RUN_TIMEOUT = 60.0
NATIVE_RUN_CPU = 120
SUPERVISED_PROCS = 32
SUPERVISED_LOG_BYTES = 16 * 1024 * 1024

# JVM module -> marker class proving a fast build is in place.
MODULE_MARKERS = {
    "rts": "ghcjvm/rts/Main.class",
    "compiler": "ghcjvm/compiler/Main.class",
    "compiler-test": "ghcjvm/compiler/CompilerAbiCheck.class",
    "rts-test": "ghcjvm/rts/FingerprintMd5Check.class",
}
MODULE_ORDER = ("rts", "compiler", "compiler-test", "rts-test")
BCPROV_JAR_NAME = "bcprov-jdk18on-1.83.jar"


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def utcnow() -> str:
    return datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds")


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def build_root() -> Path:
    guard = load_module("reg_build_root_guard", SCRIPTS / "build_root_guard.py")
    return guard.resolve_build_root(ROOT)


def java_exe() -> Path:
    home = os.environ.get("JAVA_HOME")
    # Mirror ghc_jvm.java(): JAVA_HOME/bin/java, else PATH java.
    raw = str(Path(home) / "bin" / "java") if home else "java"
    return Path(shutil.which(raw) or raw).resolve()


def oracle_ghc() -> tuple[Path, dict]:
    manifest = json.loads((ROOT / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))
    binary = Path(str(manifest.get("binary_path") or ""))
    if not binary.is_absolute():
        raise ManifestError("native-ghc manifest binary_path is not absolute")
    if not binary.is_file():
        raise ManifestError(f"native-ghc oracle binary missing: {binary}")
    want = str(manifest.get("binary_sha256") or "")
    got = sha256_bytes(binary.read_bytes())
    if not want or got != want:
        raise ManifestError(f"native-ghc oracle digest mismatch: want {want} got {got}")
    return binary, manifest


class ManifestError(ValueError):
    """A case manifest violates the strict schema; fail closed."""


def strict(obj: dict, keys: set[str], where: str) -> None:
    unknown = set(obj) - keys
    if unknown:
        raise ManifestError(f"{where}: unknown keys {sorted(unknown)}")


CASE_KEYS = {"schema_version", "id", "families", "title", "status", "evidence", "modules", "legs"}
LEG_COMMON = {"name", "kind", "heavy", "timeout", "cpu_seconds"}
LEG_KEYS = {
    "java": LEG_COMMON | {"class", "args", "inputs", "modules", "heap_mb", "expect_stdout_has", "native_access"},
    "native": LEG_COMMON | {"sources", "main", "ghc_opt", "ghc_extra"},
    "febuild": LEG_COMMON | {"sources", "entry", "opt", "io"},

    "haskell-diff": LEG_COMMON | {"class", "program", "native", "undef", "oracle_defect", "modules", "heap_mb", "native_access"},
    "program-diff": LEG_COMMON | {"class", "program", "modules", "heap_mb", "native_access"},
    "pending": {"name", "kind", "reason"},
}


def load_case(path: Path) -> dict:
    try:
        case = json.loads(path.read_text(encoding="utf-8"))
    except json.JSONDecodeError as e:
        raise ManifestError(f"{path.name}: invalid JSON: {e}") from None
    if not isinstance(case, dict):
        raise ManifestError(f"{path.name}: top level must be an object")
    strict(case, CASE_KEYS, path.name)
    if case.get("schema_version") != 1:
        raise ManifestError(f"{path.name}: schema_version must be 1")
    if case.get("id") != path.stem:
        raise ManifestError(f"{path.name}: id {case.get('id')!r} must match filename")
    fams = case.get("families")
    if not isinstance(fams, list) or not fams or any(f not in FAMILIES for f in fams):
        raise ManifestError(f"{path.name}: families must be a non-empty list of {FAMILIES}")
    if case.get("status") not in ("accepted", "wired-unproven"):
        raise ManifestError(f"{path.name}: status must be accepted|wired-unproven")
    mods = case.get("modules", [])
    if any(m not in (*MODULE_ORDER, "bcprov") for m in mods):
        raise ManifestError(f"{path.name}: unknown module in {mods}")
    legs = case.get("legs")
    if not isinstance(legs, list) or not legs:
        raise ManifestError(f"{path.name}: legs must be a non-empty list")
    names: set[str] = set()
    for leg in legs:
        if not isinstance(leg, dict):
            raise ManifestError(f"{path.name}: leg must be an object")
        kind = leg.get("kind")
        if kind not in LEG_KEYS:
            raise ManifestError(f"{path.name}: unknown leg kind {kind!r}")
        strict(leg, LEG_KEYS[kind], f"{path.name}:{leg.get('name')}")
        name = leg.get("name")
        if not name or name in names:
            raise ManifestError(f"{path.name}: duplicate or empty leg name {name!r}")
        names.add(name)
        if kind == "pending" and not leg.get("reason"):
            raise ManifestError(f"{path.name}:{name}: pending needs a reason")
        if kind == "native":
            bases = {Path(s).name for s in leg.get("sources", [])}
            if leg.get("main") not in bases:
                raise ManifestError(f"{path.name}:{name}: main must be a basename of sources")
        if kind in ("native", "febuild") and not leg.get("heavy"):
            raise ManifestError(f"{path.name}:{name}: native/febuild legs must declare heavy=true")
        if "native_access" in leg and type(leg["native_access"]) is not bool:
            raise ManifestError(f"{path.name}:{name}: native_access must be exactly true|false "
                                f"(got {leg['native_access']!r}); absent|false denies")
        if kind in ("native", "febuild") and int(leg.get("timeout", HEAVY_TIMEOUT)) > HEAVY_TIMEOUT:
            raise ManifestError(f"{path.name}:{name}: heavy timeout exceeds {HEAVY_TIMEOUT}s cap")
        if kind == "haskell-diff":
            undef = leg.get("undef")
            if undef is not None:
                if not isinstance(undef, dict) or set(undef) != {"style", "indices"}:
                    raise ManifestError(f"{path.name}:{name}: undef must be {{style, indices}}")
                if undef["style"] != "index-lines" or not all(isinstance(i, int) for i in undef["indices"]):
                    raise ManifestError(f"{path.name}:{name}: undef wants index-lines + int indices")
            defect = leg.get("oracle_defect")
            if defect is not None:
                if undef is not None:
                    raise ManifestError(f"{path.name}:{name}: undef + oracle_defect are mutually exclusive")
                if not isinstance(defect, dict) or set(defect) != {"style", "indices", "language", "decision"}:
                    raise ManifestError(f"{path.name}:{name}: oracle_defect must be {{style, indices, language, decision}}")
                if defect["style"] != "index-lines" or not all(isinstance(i, int) for i in defect["indices"]):
                    raise ManifestError(f"{path.name}:{name}: oracle_defect wants index-lines + int indices")
                if not defect["language"] or not defect["decision"]:
                    raise ManifestError(f"{path.name}:{name}: oracle_defect needs language + decision pointers")
    diffs = [l for l in legs if l["kind"] in ("haskell-diff", "program-diff")]
    for leg in diffs:
        for ref in (leg.get("program"), leg.get("native")) if leg["kind"] == "haskell-diff" else (leg.get("program"),):
            if ref is not None and ref not in names:
                raise ManifestError(f"{path.name}:{leg['name']}: unknown artifact leg {ref!r}")
    return case


def discover() -> list[dict]:
    if not CASES_DIR.is_dir():
        raise ManifestError(f"case directory missing: {CASES_DIR}")
    return [load_case(p) for p in sorted(CASES_DIR.glob("*.json"))]


def expand(text: str, ctx: dict[str, str]) -> str:
    for key, val in ctx.items():
        text = text.replace("{" + key + "}", val)
    return text


class Runner:
    """Sequential case runner. One case at a time; no threads, no pools."""

    def __init__(self, outroot: Path, permit_heavy: bool, sandbox: bool = True) -> None:
        self.outroot = outroot
        self.permit_heavy = permit_heavy
        self.use_sandbox = sandbox
        self.run_id = f"{os.getpid()}-{datetime.datetime.now(datetime.timezone.utc):%Y%m%dT%H%M%SZ}"
        self.broot = build_root()
        self.sandbox = load_module("reg_jvm_sandbox", SCRIPTS / "jvm_sandbox.py")
        self.supervisor = load_module("reg_supervisor", SCRIPTS / "agent_supervisor.py")
        self.agent_env = load_module("reg_agent_env", SCRIPTS / "agent_env.py")
        self.java = java_exe()
        self.builds: list[dict] = []
        self.built: set[str] = set()

    # -- classpath ------------------------------------------------------
    def bcprov(self) -> Path:
        return self.broot / "deps" / BCPROV_JAR_NAME

    def classpath(self, modules: list[str]) -> list[Path]:
        cp = []
        for mod in modules:
            if mod == "bcprov":
                cp.append(self.bcprov())
            else:
                cp.append(self.broot / "jvm" / mod)
        return cp

    def ensure_modules(self, modules: list[str]) -> None:
        """Build missing fast modules in dependency order (narrow host javac)."""
        for mod in MODULE_ORDER:
            if mod not in modules or mod in self.built:
                continue
            marker = self.broot / "jvm" / mod / MODULE_MARKERS[mod]
            if marker.is_file():
                self.built.add(mod)
                continue
            started = utcnow()
            out = self.outroot / "builds" / mod
            out.mkdir(parents=True, exist_ok=True)
            argv = [sys.executable, str(SCRIPTS / "jvm_module_build_fast.py"), mod]
            result = self.supervisor.run_supervised(
                argv, cwd=ROOT, env=self.agent_env.sanitize_env(),
                stdout_path=out / "stdout.txt", stderr_path=out / "stderr.txt",
                wall_seconds=600, no_output_seconds=300,
                max_processes=SUPERVISED_PROCS, max_log_bytes=SUPERVISED_LOG_BYTES)
            ok = result.exit_code == 0 and marker.is_file()
            self.builds.append({"module": mod, "started_utc": started, "ended_utc": utcnow(),
                                "exit": result.exit_code, "stop": result.stop_reason,
                                "group_cleanup_proven": result.group_cleanup_proven,
                                "ok": ok, "log_dir": str(out)})
            if not ok:
                raise ManifestError(f"module build failed: {mod} (see {out})")
            self.built.add(mod)
        if "bcprov" in modules and not self.bcprov().is_file():
            raise ManifestError(f"bcprov jar missing: {self.bcprov()} (rts build materializes it)")

    # -- java legs ------------------------------------------------------
    def run_java(self, cp: list[Path], cls: str, args: list[str], inputs: list[Path],
                 heap_mb: int, timeout: float, cpu_seconds: int, native_access: bool = False):
        # java.io.tmpdir must point at the owned sandbox work dir: TMPDIR={work}
        # alone does not move it (macOS JVM defaults outside the sandbox).
        # native_access grants FFM native access to THIS leg only; default deny
        # preserves pure/denied qualification meaning everywhere else.
        jvm_opts = [f"-Xmx{heap_mb}m", "-Djava.io.tmpdir={work}", *JAVA_VERIFY_OPTS]
        if native_access:
            jvm_opts.append("--enable-native-access=ALL-UNNAMED")
        argv = [str(self.java), *jvm_opts, "-cp", os.pathsep.join(map(str, cp)), cls, *args]
        return self.sandbox.launch(argv, readable=[*cp, *inputs], timeout=timeout,
                                   cpu_seconds=cpu_seconds, jdk=self.java.parent.parent,
                                   sandbox=self.use_sandbox)

    # -- supervised compiles --------------------------------------------
    def run_supervised(self, argv: list[str], cwd: Path, stdout_path: Path, stderr_path: Path,
                       wall: int) -> tuple[int | None, str | None, bool | None]:
        result = self.supervisor.run_supervised(
            argv, cwd=cwd, env=self.agent_env.sanitize_env(),
            stdout_path=stdout_path, stderr_path=stderr_path,
            wall_seconds=wall, no_output_seconds=wall,
            max_processes=SUPERVISED_PROCS, max_log_bytes=SUPERVISED_LOG_BYTES)
        return result.exit_code, result.stop_reason, result.group_cleanup_proven

    # -- legs -----------------------------------------------------------
    def leg_java(self, case: dict, leg: dict, casedir: Path, ctx: dict[str, str]) -> dict:
        if leg.get("heavy") and not self.permit_heavy:
            return self.skip(leg, "heavy leg; rerun with --permit-heavy under a slot grant")
        mods = leg.get("modules", case.get("modules", []))
        self.ensure_modules(mods)
        cp = self.classpath(mods)
        args = [expand(a, ctx) for a in leg.get("args", [])]
        inputs = [Path(expand(a, ctx)).resolve() for a in leg.get("inputs", [])]
        started = utcnow()
        for p in inputs:
            if not p.exists():
                return self.fail(leg, started, f"input missing: {p}", casedir)
        heap = int(leg.get("heap_mb", JAVA_HEAP_MB))
        timeout = float(leg.get("timeout", JAVA_TIMEOUT))
        cpu = int(leg.get("cpu_seconds", JAVA_CPU_SECONDS))
        t0 = datetime.datetime.now(datetime.timezone.utc)
        try:
            record = self.run_java(cp, leg["class"], args, inputs, heap, timeout, cpu,
                                    native_access=bool(leg.get("native_access", False)))
        except self.sandbox.UnsafePath as e:
            return self.fail(leg, started, f"unsafe sandbox path: {e}", casedir)
        wall = (datetime.datetime.now(datetime.timezone.utc) - t0).total_seconds()
        out_p, err_p = casedir / f"{leg['name']}.stdout", casedir / f"{leg['name']}.stderr"
        out_p.write_bytes(record.stdout)
        err_p.write_bytes(record.stderr)
        rec = self.base(leg, started, wall, out_p, err_p, record.stdout, record.stderr)
        rec["verify"] = "-Xverify:all"
        rec["ended"] = record.ended
        rec["exit"] = record.status
        if record.ended is not None:
            rec["status"], rec["note"] = "fail", f"run ended by {record.ended}"
        elif record.status != 0:
            rec["status"], rec["note"] = "fail", f"exit {record.status}"
        else:
            want = leg.get("expect_stdout_has")
            if want and want not in record.stdout.decode("utf-8", "replace"):
                rec["status"], rec["note"] = "fail", f"stdout lacks {want!r}"
            else:
                rec["status"] = "pass"
        if record.fatal_error_report is not None:
            (casedir / f"{leg['name']}.hs_err.log").write_text(record.fatal_error_report, encoding="utf-8")
            rec["status"], rec["note"] = "fail", "JVM fatal error report written"
        return rec

    def leg_native(self, case: dict, leg: dict, casedir: Path, ctx: dict[str, str]) -> dict:
        if not self.permit_heavy:
            return self.skip(leg, "heavy leg; rerun with --permit-heavy under a slot grant")
        ghc, _ = oracle_ghc()
        libdir = Path(LIBICONV_LIBDIR)
        if not libdir.is_dir():
            return self.fail(leg, utcnow(), f"pinned libiconv dir missing: {libdir}", casedir)
        timeout = int(leg.get("timeout", HEAVY_TIMEOUT))
        if timeout > HEAVY_TIMEOUT:
            return self.fail(leg, utcnow(), f"timeout {timeout} exceeds {HEAVY_TIMEOUT}s cap", casedir)
        tmp = Path(tempfile.mkdtemp(prefix=f"regsuite-{self.run_id}-native-"))
        started = utcnow()
        print(f"SLOT {case['id']}/{leg['name']} start {started} (native capture, wall {timeout}s)", flush=True)
        t0 = datetime.datetime.now(datetime.timezone.utc)
        try:
            for src in leg["sources"]:
                shutil.copy(expand(src, ctx), tmp / Path(src).name)
            main = leg["main"]
            argv = [str(ghc), "--make", leg.get("ghc_opt", "-O1"),
                   *(leg.get("ghc_extra", [])), "-outputdir", "out", "-o", "prog", main,
                   f"-L{LIBICONV_LIBDIR}"]
            out_p, err_p = casedir / f"{leg['name']}.stdout", casedir / f"{leg['name']}.stderr"
            rc, stop, cleaned = self.run_supervised(argv, tmp, out_p, err_p, timeout)
            if rc != 0:
                rec = self.fail(leg, started, f"oracle build rc={rc} stop={stop}", casedir,
                                stdout_file=out_p, stderr_file=err_p)
                rec["group_cleanup_proven"] = cleaned
                return rec
            prog = tmp / "prog"
            record = self.sandbox.launch([str(prog)], readable=self.sandbox.native_inputs(prog),
                                         timeout=NATIVE_RUN_TIMEOUT, cpu_seconds=NATIVE_RUN_CPU, jdk=None,
                                         sandbox=self.use_sandbox)
            native_err = casedir / f"{leg['name']}.native.err"
            native_err.write_bytes(record.stderr)
            if record.ended is not None or record.status != 0:
                rec = self.fail(leg, started,
                                f"native run status={record.status} ended={record.ended}", casedir,
                                stdout_file=out_p, stderr_file=err_p)
                rec["native_stderr_file"] = native_err.name
                rec["native_stderr_sha256"] = sha256_bytes(record.stderr)
                return rec
            (casedir / f"{leg['name']}.native.out").write_bytes(record.stdout)
            rec = self.base(leg, started,
                            (datetime.datetime.now(datetime.timezone.utc) - t0).total_seconds(),
                            out_p, err_p, out_p.read_bytes(), err_p.read_bytes())
            rec["status"] = "pass"
            rec["artifact"] = f"{leg['name']}.native.out"
            rec["artifact_sha256"] = sha256_bytes(record.stdout)
            rec["native_stderr_file"] = native_err.name
            rec["native_stderr_sha256"] = sha256_bytes(record.stderr)
            rec["native_binary_sha256"] = sha256_bytes(prog.read_bytes())
            rec["group_cleanup_proven"] = cleaned
            return rec
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def leg_febuild(self, case: dict, leg: dict, casedir: Path, ctx: dict[str, str]) -> dict:
        if not self.permit_heavy:
            return self.skip(leg, "heavy leg; rerun with --permit-heavy under a slot grant")
        timeout = int(leg.get("timeout", HEAVY_TIMEOUT))
        if timeout > HEAVY_TIMEOUT:
            return self.fail(leg, utcnow(), f"timeout {timeout} exceeds {HEAVY_TIMEOUT}s cap", casedir)
        for tool in (self.broot / "frontend" / "bin" / "ghc-jvm-frontend",
                     self.broot / "jvm" / "ghc-jvm-compiler.jar",
                     self.broot / "jvm" / "ghc-jvm-rts.jar"):
            if not tool.exists():
                return self.fail(leg, utcnow(), f"packaged tool missing: {tool} (run make frontend jvm)",
                                 casedir)
        tmp = Path(tempfile.mkdtemp(prefix=f"regsuite-{self.run_id}-febuild-"))
        started = utcnow()
        print(f"SLOT {case['id']}/{leg['name']} start {started} (FE build, wall {timeout}s)", flush=True)
        t0 = datetime.datetime.now(datetime.timezone.utc)
        try:
            outdir = tmp / "out"
            argv = [sys.executable, str(SCRIPTS / "ghc_jvm.py"), "build", "--out", str(outdir),
                   "--entry", leg["entry"], leg.get("opt", "-O1")]
            if leg.get("io"):
                argv.append("--io")
            argv += [expand(s, ctx) for s in leg["sources"]]
            out_p, err_p = casedir / f"{leg['name']}.stdout", casedir / f"{leg['name']}.stderr"
            rc, stop, cleaned = self.run_supervised(argv, ROOT, out_p, err_p, timeout)
            jar = outdir / "program.jar"
            if rc != 0 or not jar.is_file():
                rec = self.fail(leg, started, f"FE build rc={rc} stop={stop}", casedir,
                                stdout_file=out_p, stderr_file=err_p)
                rec["group_cleanup_proven"] = cleaned
                return rec
            blob = jar.read_bytes()
            (casedir / f"{leg['name']}.program.jar").write_bytes(blob)
            rec = self.base(leg, started,
                            (datetime.datetime.now(datetime.timezone.utc) - t0).total_seconds(),
                            out_p, err_p, out_p.read_bytes(), err_p.read_bytes())
            rec["status"] = "pass"
            rec["group_cleanup_proven"] = cleaned
            rec["verify"] = "ghc_jvm link-only (JVM verifies loaded classes)"
            rec["artifact"] = f"{leg['name']}.program.jar"
            rec["artifact_sha256"] = sha256_bytes(blob)
            return rec
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def leg_haskell_diff(self, case: dict, leg: dict, casedir: Path, ctx: dict[str, str]) -> dict:
        prog = casedir / f"{leg['program']}.program.jar"
        nat = casedir / f"{leg['native']}.native.out"
        if not prog.is_file() or not nat.is_file():
            return self.skip(leg, "heavy artifacts absent (needs --permit-heavy producers)")
        mods = leg.get("modules", case.get("modules", []))
        self.ensure_modules(mods)
        cp = self.classpath(mods)
        heap = int(leg.get("heap_mb", JAVA_HEAP_MB))
        timeout = float(leg.get("timeout", JAVA_TIMEOUT))
        cpu = int(leg.get("cpu_seconds", JAVA_CPU_SECONDS))
        started = utcnow()
        t0 = datetime.datetime.now(datetime.timezone.utc)
        record = self.run_java(cp, leg["class"], ["--haskell", str(prog), str(nat)], [prog, nat],
                               heap, timeout, cpu,
                               native_access=bool(leg.get("native_access", False)))
        wall = (datetime.datetime.now(datetime.timezone.utc) - t0).total_seconds()
        out_p, err_p = casedir / f"{leg['name']}.stdout", casedir / f"{leg['name']}.stderr"
        out_p.write_bytes(record.stdout)
        err_p.write_bytes(record.stderr)
        rec = self.base(leg, started, wall, out_p, err_p, record.stdout, record.stderr)
        rec["verify"] = "-Xverify:all"
        if record.ended is not None or record.status != 0:
            rec["status"] = "fail"
            rec["note"] = f"check status={record.status} ended={record.ended}"
            return rec
        if leg.get("oracle_defect") is not None:
            return self.compare_defect(leg, rec, nat.read_bytes(), record.stdout)
        return self.compare_undef(leg, rec, nat.read_bytes(), record.stdout)

    def compare_undef(self, leg: dict, rec: dict, native: bytes, got: bytes) -> dict:
        """Exact defined-line agreement; UNDEF rows recorded, never passed."""
        undef = leg.get("undef")
        native_lines = native.decode("utf-8", "replace").splitlines()
        got_lines = got.decode("utf-8", "replace").splitlines()
        if undef is None:
            if got == native:
                rec["status"] = "pass"
                rec["defined_lines"] = len(native_lines)
            else:
                rec["status"] = "fail"
                rec["note"] = "JVM output differs from native oracle output"
            return rec
        declared = set(undef["indices"])

        def idx(line: str) -> int | None:
            head = line.split(" ", 1)[0]
            return int(head) if head.isdigit() else None

        expect_defined = [l for l in native_lines if idx(l) not in declared]
        observed: list[dict] = []
        defined: list[str] = []
        for line in got_lines:
            if line.startswith("UNDEF "):
                parts = line.split(" ")
                try:
                    i = int(parts[1])
                except (IndexError, ValueError):
                    rec["status"] = "fail"
                    rec["note"] = f"malformed UNDEF row: {line!r}"
                    return rec
                nv = " native=".join(line.split(" native=", 1)[1:]) if " native=" in line else ""
                jv = ""
                if " jvm=" in line:
                    jv = line.split(" jvm=", 1)[1]
                    nv = nv.split(" jvm=", 1)[0] if " jvm=" in nv else nv
                observed.append({"index": i, "native": nv, "jvm": jv, "agree": nv == jv})
            else:
                defined.append(line)
        rec["undef"] = observed
        rec["undef_agree"] = sum(1 for r in observed if r["agree"])
        rec["undef_total"] = len(observed)
        seen = {r["index"] for r in observed}
        if seen - declared:
            rec["status"] = "fail"
            rec["note"] = f"undeclared UNDEF rows observed: {sorted(seen - declared)} (never auto-passed)"
        elif declared - seen:
            rec["status"] = "fail"
            rec["note"] = f"declared UNDEF rows unobserved (stale): {sorted(declared - seen)}"
        elif defined != expect_defined:
            rec["status"] = "fail"
            rec["note"] = "defined JVM lines differ from native oracle lines"
        else:
            rec["status"] = "pass"
            rec["defined_lines"] = len(expect_defined)
        return rec

    def compare_defect(self, leg: dict, rec: dict, native: bytes, got: bytes) -> dict:
        """Exact defined-line agreement; ORACLE-DEFECT rows recorded, never UNDEF.

        The language defines these rows; the pinned native oracle violates the
        constraint. Native bytes are retained as the violation evidence; the
        JVM side was already asserted by the check against the recorded target
        decision (a JVM contract result, never a native conformance claim).
        """
        defect = leg.get("oracle_defect") or {}
        native_lines = native.decode("utf-8", "replace").splitlines()
        got_lines = got.decode("utf-8", "replace").splitlines()
        declared = set(defect.get("indices", []))

        def idx(line: str) -> int | None:
            head = line.split(" ", 1)[0]
            return int(head) if head.isdigit() else None

        expect_defined = [l for l in native_lines if idx(l) not in declared]
        observed: list[dict] = []
        defined: list[str] = []
        for line in got_lines:
            if line.startswith("DEFECT "):
                parts = line.split(" ")
                try:
                    i = int(parts[1])
                except (IndexError, ValueError):
                    rec["status"] = "fail"
                    rec["note"] = f"malformed DEFECT row: {line!r}"
                    return rec
                nv = " native=".join(line.split(" native=", 1)[1:]) if " native=" in line else ""
                jv = ""
                if " jvm=" in line:
                    jv = line.split(" jvm=", 1)[1]
                    nv = nv.split(" jvm=", 1)[0] if " jvm=" in nv else nv
                observed.append({"index": i, "native": nv, "jvm": jv, "agree": nv == jv})
            else:
                defined.append(line)
        rec["defect"] = observed
        rec["defect_total"] = len(observed)
        rec["defect_language"] = defect.get("language", "")
        rec["defect_decision"] = defect.get("decision", "")
        seen = {r["index"] for r in observed}
        stale = sorted(r["index"] for r in observed if r["agree"])
        if seen - declared:
            rec["status"] = "fail"
            rec["note"] = f"undeclared DEFECT rows observed: {sorted(seen - declared)} (never auto-passed)"
        elif declared - seen:
            rec["status"] = "fail"
            rec["note"] = f"declared DEFECT rows unobserved (stale): {sorted(declared - seen)}"
        elif stale:
            rec["status"] = "fail"
            rec["note"] = (f"defect premise stale at {stale}: native now satisfies the language "
                           f"constraint; repin and remove oracle_defect")
        elif defined != expect_defined:
            rec["status"] = "fail"
            rec["note"] = "defined JVM lines differ from native oracle lines"
        else:
            rec["status"] = "pass"
            rec["defined_lines"] = len(expect_defined)
        return rec

    def leg_program_diff(self, case: dict, leg: dict, casedir: Path, ctx: dict[str, str]) -> dict:
        """Retained-corpus pattern: --native-corpus reference vs --program artifact."""
        prog = casedir / f"{leg['program']}.program.jar"
        if not prog.is_file():
            return self.skip(leg, "heavy artifact absent (needs --permit-heavy producer)")
        mods = leg.get("modules", case.get("modules", []))
        self.ensure_modules(mods)
        cp = self.classpath(mods)
        heap = int(leg.get("heap_mb", JAVA_HEAP_MB))
        timeout = float(leg.get("timeout", JAVA_TIMEOUT))
        cpu = int(leg.get("cpu_seconds", JAVA_CPU_SECONDS))
        started = utcnow()
        t0 = datetime.datetime.now(datetime.timezone.utc)
        grant = bool(leg.get("native_access", False))
        ref = self.run_java(cp, leg["class"], ["--native-corpus"], [], heap, timeout, cpu,
                            native_access=grant)
        got = self.run_java(cp, leg["class"], ["--program", str(prog)], [prog], heap, timeout, cpu,
                            native_access=grant)
        wall = (datetime.datetime.now(datetime.timezone.utc) - t0).total_seconds()
        ref_p = casedir / f"{leg['name']}.ref.stdout"
        got_p = casedir / f"{leg['name']}.got.stdout"
        ref_e = casedir / f"{leg['name']}.ref.stderr"
        got_e = casedir / f"{leg['name']}.got.stderr"
        ref_p.write_bytes(ref.stdout)
        got_p.write_bytes(got.stdout)
        ref_e.write_bytes(ref.stderr)
        got_e.write_bytes(got.stderr)
        rec = self.base(leg, started, wall, got_p, got_e, got.stdout, got.stderr)
        rec["verify"] = "-Xverify:all"
        rec["ref_stdout"] = ref_p.name
        rec["ref_sha256"] = sha256_bytes(ref.stdout)
        if ref.ended is not None or ref.status != 0:
            rec["status"], rec["note"] = "fail", f"reference run status={ref.status} ended={ref.ended}"
        elif got.ended is not None or got.status != 0:
            rec["status"], rec["note"] = "fail", f"program run status={got.status} ended={got.ended}"
        elif got.stdout != ref.stdout:
            rec["status"], rec["note"] = "fail", "program corpus differs from retained reference"
        else:
            rec["status"] = "pass"
            rec["corpus_lines"] = len(ref.stdout.decode("utf-8", "replace").splitlines())
        return rec

    # -- records --------------------------------------------------------
    def base(self, leg: dict, started: str, wall: float, out_p: Path, err_p: Path,
             out_b: bytes, err_b: bytes) -> dict:
        return {"name": leg["name"], "kind": leg["kind"], "status": "fail", "heavy": bool(leg.get("heavy")),
                "started_utc": started, "ended_utc": utcnow(), "wall_s": round(wall, 3),
                "sandbox": self.use_sandbox,
                "stdout_file": out_p.name, "stderr_file": err_p.name,
                "stdout_sha256": sha256_bytes(out_b), "stderr_sha256": sha256_bytes(err_b),
                "cleanup_ok": True}

    def skip(self, leg: dict, reason: str) -> dict:
        now = utcnow()
        return {"name": leg.get("name"), "kind": leg.get("kind"), "status": "skip",
                "heavy": bool(leg.get("heavy")), "started_utc": now, "ended_utc": now,
                "wall_s": 0.0, "sandbox": None, "note": reason, "cleanup_ok": True}

    def fail(self, leg: dict, started: str, note: str, casedir: Path,
             stdout_file: Path | None = None, stderr_file: Path | None = None) -> dict:
        rec = {"name": leg.get("name"), "kind": leg.get("kind"), "status": "fail",
               "heavy": bool(leg.get("heavy")), "started_utc": started, "ended_utc": utcnow(),
               "wall_s": 0.0, "sandbox": self.use_sandbox, "note": note, "cleanup_ok": True}
        if stdout_file is not None:
            rec["stdout_file"] = stdout_file.name
            rec["stdout_sha256"] = sha256_bytes(stdout_file.read_bytes())
        if stderr_file is not None:
            rec["stderr_file"] = stderr_file.name
            rec["stderr_sha256"] = sha256_bytes(stderr_file.read_bytes())
        return rec

    # -- cases ----------------------------------------------------------
    def run_case(self, case: dict) -> dict:
        casedir = self.outroot / case["id"]
        if casedir.exists():
            shutil.rmtree(casedir)
        casedir.mkdir(parents=True)
        ctx = {"repo": str(ROOT), "case_dir": str(casedir), "fixtures": str(FIXTURES),
               "failclosed": str(FAILCLOSED)}
        started = utcnow()
        print(f"CASE {case['id']} [{','.join(case['families'])}] start {started}", flush=True)
        legs = []
        for leg in case["legs"]:
            kind = leg["kind"]
            if kind == "java":
                rec = self.leg_java(case, leg, casedir, ctx)
            elif kind == "native":
                rec = self.leg_native(case, leg, casedir, ctx)
            elif kind == "febuild":
                rec = self.leg_febuild(case, leg, casedir, ctx)
            elif kind == "haskell-diff":
                rec = self.leg_haskell_diff(case, leg, casedir, ctx)
            elif kind == "program-diff":
                rec = self.leg_program_diff(case, leg, casedir, ctx)
            elif kind == "pending":
                rec = self.skip(leg, leg["reason"])
            else:  # unreachable: loader rejects unknown kinds
                rec = self.fail(leg, utcnow(), f"unknown kind {kind}", casedir)
            legs.append(rec)
            print(f"  {rec['status'].upper():5} {case['id']}/{leg['name']}", flush=True)
        statuses = {r["status"] for r in legs}
        status = "fail" if "fail" in statuses else ("partial" if "skip" in statuses else "pass")
        record = {"id": case["id"], "families": case["families"], "status": status,
                  "case_status": case["status"], "started_utc": started, "ended_utc": utcnow(),
                  "legs": legs}
        (casedir / "case.json").write_text(json.dumps(record, indent=1, sort_keys=True) + "\n",
                                           encoding="utf-8")
        return record

    def leaked_tmps(self) -> list[str]:
        tmp = Path(tempfile.gettempdir())
        return sorted(p.name for p in tmp.glob(f"regsuite-{self.run_id}-*"))


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="reg_suite.py", description="Goal 0024 regression suite runner")
    parser.add_argument("--family", action="append", default=[], choices=FAMILIES)
    parser.add_argument("--case", action="append", default=[], dest="cases")
    parser.add_argument("--outroot", default="/tmp/regsuite-own")
    parser.add_argument("--permit-heavy", action="store_true")
    parser.add_argument("--no-sandbox", action="store_true",
                        help="ONLY where sandbox-exec is unavailable; marks every leg record")
    parser.add_argument("--list", action="store_true")
    args = parser.parse_args(argv)
    try:
        cases = discover()
    except ManifestError as e:
        print(f"reg_suite: {e}", file=sys.stderr)
        return 2
    if args.list:
        for c in cases:
            print(f"{c['id']:16} [{','.join(c['families']):12}] {c['status']:14} {c['title']}")
        return 0
    selected = [c for c in cases
                if (not args.family or set(c["families"]) & set(args.family))
                and (not args.cases or c["id"] in args.cases)]
    if args.cases:
        unknown = set(args.cases) - {c["id"] for c in cases}
        if unknown:
            print(f"reg_suite: unknown case(s): {sorted(unknown)}", file=sys.stderr)
            return 2
    if not selected:
        print("reg_suite: selector matches no cases", file=sys.stderr)
        return 2
    outroot = Path(args.outroot)
    outroot.mkdir(parents=True, exist_ok=True)
    (outroot / "builds").mkdir(exist_ok=True)
    runner = Runner(outroot, args.permit_heavy, sandbox=not args.no_sandbox)
    started = utcnow()
    print(f"RUN {runner.run_id} start {started} outroot={outroot} heavy={'yes' if args.permit_heavy else 'no'}"
          f" sandbox={'no (--no-sandbox: NOT acceptance-grade)' if args.no_sandbox else 'yes'}",
          flush=True)
    records = [runner.run_case(c) for c in selected]
    counts = {"pass": 0, "partial": 0, "fail": 0}
    for r in records:
        counts[r["status"]] += 1
    leaks = runner.leaked_tmps()
    summary = {"run_id": runner.run_id, "started_utc": started, "ended_utc": utcnow(),
               "outroot": str(outroot), "permit_heavy": args.permit_heavy,
               "sandbox_disabled": args.no_sandbox,
               "selector": {"family": args.family, "case": args.cases},
               "java": str(runner.java), "build_root": str(runner.broot),
               "builds": runner.builds, "temp_leaks": leaks, "temp_clean": not leaks,
               "counts": counts,
               "cases": [{"id": r["id"], "status": r["status"],
                          "legs": {l["name"]: l["status"] for l in r["legs"]}} for r in records]}
    (outroot / "summary.json").write_text(json.dumps(summary, indent=1, sort_keys=True) + "\n",
                                          encoding="utf-8")
    lines = [f"run {runner.run_id} counts pass={counts['pass']} partial={counts['partial']} fail={counts['fail']}"
             + (" sandbox=DISABLED (not acceptance-grade)" if args.no_sandbox else " sandbox=on")]
    for r in records:
        legs = " ".join(f"{l['name']}={l['status']}" for l in r["legs"])
        lines.append(f"{r['status']:7} {r['id']:16} {legs}")
    lines.append(f"temp {'clean' if not leaks else 'LEAKED ' + ','.join(leaks)}")
    (outroot / "summary.txt").write_text("\n".join(lines) + "\n", encoding="utf-8")
    print("\n".join(lines), flush=True)
    return 1 if counts["fail"] else 0


if __name__ == "__main__":
    sys.exit(main())
