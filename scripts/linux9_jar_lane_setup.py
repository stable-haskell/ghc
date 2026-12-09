#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Build/verify the JVM JAR compiler lane for Linux-9 perf (w263-09).

The stratified perf runner
(``scripts/run_linux9_stratified_perf.py --variants
temurin-jar,graal-jar``) can only pair the ``temurin-jar`` /
``graal-jar`` variants live when three things are present on
``x86_64-linux-9``:

1. the JVM jars ``.build/jvm/ghc-jvm-{rts,validator,compiler}.jar``
   (``make jvm``),
2. an executable ghc-style ``jvm-unknown-java25-ghc`` driver --
   installed (``.build/install/bin``) or a native-cli build
   (``.build/native-cli/bin``) or PATH -- never the canonical
   multibackend compiler, which supports only clr|wasmgc|llvm-pb
   and rejects ``--target jvm``, and
3. a JDK 25 runtime (Temurin or GraalVM), resolved via
   ``--java`` > ``JAVA_HOME`` > PATH.

This script verifies exactly that lane (presence + SHA-256 of the
jars, executable driver, JDK 25), fingerprints it with an
INV-COMP-008 epoch over the jar digests, and emits the exact
``--jar-compiler`` + ``PATH`` recommendations for the runner. Any
missing piece fails closed (exit 2) with ``MISSING_JAR_LANE``
diagnostics naming the artifact and its build fix, instead of
surfacing downstream as missing-jar or ``--target jvm`` errors.

Modes: ``--check`` (default) verifies only; ``--dry-run`` prints
the build plan and current status without building anything
(exit 0 for the plan itself; combine with ``--check`` to gate on
lane completeness); ``--build`` runs ``make jvm`` then verifies.
``--repo-root`` selects the checkout (default: this script's
repo), ``--json-out`` writes the JSON report (also on failure,
for coordinator harvesting). Protected outputs
(``perf-history.json``, ``*-summary.json``) are refused.

INV-TEST-004: verification only -- this script never compiles a
benchmark, never runs a synthetic cell (``synthetic_runs`` is
always 0), and never writes perf history.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shlex
import shutil
import subprocess
import sys
from pathlib import Path

SCHEMA = "ghcjvm-linux9-jar-lane-v1"
HOST_LABEL = "x86_64-linux-9"
PLATFORM = "x86_64-linux"
REQUIRED_JAVA_MAJOR = 25

JAR_DIR = Path(".build") / "jvm"
JAR_NAMES = ("ghc-jvm-rts.jar", "ghc-jvm-validator.jar",
             "ghc-jvm-compiler.jar")

JAR_COMPILER_BINARY = "jvm-unknown-java25-ghc"
JAR_COMPILER_ENV = "LINUX9_JAR_COMPILER"
# Mirrors run_linux9_stratified_perf.JAR_COMPILER_CANDIDATES exactly.
JAR_COMPILER_CANDIDATES = (
    Path(".build") / "install" / "bin" / JAR_COMPILER_BINARY,
    Path(".build") / "native-cli" / "bin" / JAR_COMPILER_BINARY,
    Path(".build") / "native-cli" / "bin" / (JAR_COMPILER_BINARY
                                             + "-native"),
)
# Never a jar compiler: supports clr|wasmgc|llvm-pb only (job-1710).
FORBIDDEN_JAR_COMPILER = "canonical-multibackend-compile"

_FORBIDDEN_JSON_OUT = ("perf-history.json",)


def sha256_file(path: Path) -> str:
    """SHA-256 hex digest of *path*'s bytes (chunked read)."""
    hasher = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            hasher.update(chunk)
    return hasher.hexdigest()


_VERSION_RE = re.compile(r'version\s+"([^"]+)"')
_BARE_RE = re.compile(r"\b(?:openjdk|java)\s+version\s+\"?(\d+)")


def parse_java_major(version_text: str) -> int | None:
    """Major version from ``java -version`` text, or ``None``.

    Handles modern (``openjdk version "25.0.3"``), bare-EA
    (``"25"``) and legacy ``1.8`` spellings.
    """
    match = _VERSION_RE.search(version_text) or _BARE_RE.search(
        version_text)
    if not match:
        return None
    parts = match.group(1).split(".")
    try:
        major = int(parts[0])
    except ValueError:
        return None
    if major == 1 and len(parts) > 1:  # legacy 1.8 == Java 8
        try:
            return int(parts[1])
        except ValueError:
            return None
    return major


def _vendor_hint(version_text: str) -> str:
    lowered = version_text.lower()
    if "temurin" in lowered:
        return "temurin"
    if "graal" in lowered:
        return "graalvm"
    if "openjdk" in lowered:
        return "openjdk"
    return "unknown"


def _resolve_java(explicit: str | None,
                  env: dict[str, str]) -> str | None:
    """--java > $JAVA_HOME/bin/java > PATH (within *env*)."""
    path_env = env.get("PATH")
    if explicit:
        return shutil.which(explicit, path=path_env) or (
            explicit if Path(explicit).is_file() else None)
    java_home = (env.get("JAVA_HOME") or "").strip()
    if java_home:
        candidate = Path(java_home) / "bin" / "java"
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return str(candidate)
        return None  # JAVA_HOME set-but-bogus: fail closed below
    return shutil.which("java", path=path_env)


def detect_jdk(explicit: str | None = None,
               env: dict[str, str] | None = None) -> dict:
    """JDK record: resolved java, raw version, major, vendor."""
    env = os.environ if env is None else env
    java = _resolve_java(explicit, env)
    record: dict = {"java": java, "version_raw": None, "major": None,
                    "vendor": "unknown",
                    "is_jdk25": False}
    if java is None:
        return record
    try:
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=30)
    except (OSError, subprocess.TimeoutExpired):
        return record
    text = "\n".join(part for part in
                     ((proc.stdout or ""), (proc.stderr or "")) if part)
    record["version_raw"] = text.strip().splitlines()[0] \
        if text.strip() else None
    record["major"] = parse_java_major(text)
    record["vendor"] = _vendor_hint(text)
    record["is_jdk25"] = record["major"] == REQUIRED_JAVA_MAJOR
    return record


def _is_executable(path: Path) -> bool:
    return path.is_file() and os.access(path, os.X_OK)


def resolve_jar_compiler(
        repo_root: Path, explicit: str | None = None,
        env: dict[str, str] | None = None) -> dict:
    """Resolve the ghc-style jar compiler exactly like the runner.

    Precedence: ``--jar-compiler`` > ``LINUX9_JAR_COMPILER`` env >
    in-tree candidates (install, native-cli, native-cli ``-native``)
    > PATH. A set explicit/env value that does not resolve (or
    names the forbidden canonical multibackend compiler) fails
    closed with a diagnostic instead of falling through.
    """
    env = os.environ if env is None else env
    checked: list[str] = []
    result: dict = {"resolved": None, "source": None,
                    "checked": checked, "diagnostic": None}

    def refuse(code: str, candidate: str, detail: str) -> dict:
        result["diagnostic"] = {"code": code, "path": candidate,
                                "detail": detail}
        result["checked"].append(candidate)
        return result

    for candidate, source, code in (
            (explicit, "explicit", "UNRESOLVABLE_JAR_COMPILER"),
            (env.get(JAR_COMPILER_ENV), "env",
             "UNRESOLVABLE_JAR_COMPILER_ENV")):
        if not candidate:
            continue
        if Path(candidate).name == FORBIDDEN_JAR_COMPILER:
            return refuse(
                "FORBIDDEN_JAR_COMPILER", candidate,
                "canonical multibackend compiler supports "
                "clr|wasmgc|llvm-pb only, never jvm; name a "
                f"ghc-style {JAR_COMPILER_BINARY} driver instead")
        resolved = shutil.which(candidate, path=env.get("PATH")) or (
            candidate if _is_executable(Path(candidate)) else None)
        checked.append(candidate)
        if resolved is None:
            return refuse(code, candidate,
                          "set-but-unresolvable jar compiler "
                          f"(want an executable {JAR_COMPILER_BINARY})")
        result.update(resolved=resolved, source=source)
        return result

    for rel in JAR_COMPILER_CANDIDATES:
        in_tree = repo_root / rel
        checked.append(str(in_tree))
        if _is_executable(in_tree):
            result.update(resolved=str(in_tree), source=str(rel))
            return result
    on_path = shutil.which(JAR_COMPILER_BINARY, path=env.get("PATH"))
    if on_path:
        checked.append(on_path)
        result.update(resolved=on_path, source="PATH")
    return result


def build_plan(repo_root: Path) -> list[list[str]]:
    """Exact build commands for the lane (dry-run / --build)."""
    return [
        ["make", "-C", str(repo_root), "jvm"],
        ["make", "-C", str(repo_root), "install-native-cli",
         f"PREFIX={repo_root / '.build' / 'install'}",
         f"NATIVE_CMD_NAME={JAR_COMPILER_BINARY}"],
    ]


def _epoch(jar_records: list[dict], compiler: str | None,
           jdk_major: int | None) -> str | None:
    """INV-COMP-008 epoch over jar digests; None if lane incomplete."""
    if not all(record["present"] and record["sha256"]
               for record in jar_records):
        return None
    hasher = hashlib.sha256()
    for record in jar_records:  # JAR_NAMES order, deterministic
        hasher.update(
            f"{record['name']}:{record['sha256']}\n".encode("utf-8"))
    hasher.update(f"jar-compiler:{compiler or ''}\n".encode("utf-8"))
    hasher.update(f"java-major:{jdk_major}\n".encode("utf-8"))
    return hasher.hexdigest()


def verify_lane(repo_root: Path, *, jar_compiler: str | None = None,
                java: str | None = None,
                env: dict[str, str] | None = None) -> dict:
    """Verify jars + jar compiler + JDK 25 under *repo_root*."""
    env = os.environ if env is None else env
    diagnostics: list[dict] = []

    jar_records: list[dict] = []
    for name in JAR_NAMES:
        path = repo_root / JAR_DIR / name
        record: dict = {
            "name": name,
            "relpath": str(JAR_DIR / name),
            "path": str(path),
            "present": False,
            "sha256": None,
            "size_bytes": None,
        }
        if path.is_file():
            record["size_bytes"] = path.stat().st_size
            if record["size_bytes"] == 0:
                diagnostics.append({
                    "code": "EMPTY_JAR", "path": str(path),
                    "detail": "jar present but zero bytes",
                    "remediation": f"rebuild: make -C {repo_root} jvm"})
            else:
                record["present"] = True
                record["sha256"] = sha256_file(path)
        else:
            diagnostics.append({
                "code": "MISSING_JAR", "path": str(path),
                "detail": "required jar artifact missing",
                "remediation": f"rebuild: make -C {repo_root} jvm "
                               "(or run this script with --build)"})
        jar_records.append(record)

    compiler_record = resolve_jar_compiler(
        repo_root, explicit=jar_compiler, env=env)
    if compiler_record["diagnostic"] is not None:
        diag = dict(compiler_record["diagnostic"])
        diag.setdefault("remediation",
                        f"name an executable {JAR_COMPILER_BINARY} "
                        "via --jar-compiler / " + JAR_COMPILER_ENV)
        diagnostics.append(diag)
    elif compiler_record["resolved"] is None:
        diagnostics.append({
            "code": "MISSING_JAR_COMPILER",
            "path": JAR_COMPILER_BINARY,
            "detail": "no executable ghc-style jar compiler in "
                      ".build/install/bin, .build/native-cli/bin "
                      "(incl. -native), or PATH",
            "remediation": "build/install the native CLI "
                           f"({JAR_COMPILER_BINARY}) or set "
                           f"--jar-compiler / {JAR_COMPILER_ENV}"})

    jdk = detect_jdk(java, env)
    if not jdk["is_jdk25"]:
        if jdk["java"] is None:
            detail = ("no java runtime resolvable via --java, "
                      "JAVA_HOME, or PATH")
        else:
            detail = (f"java major {jdk['major']} != "
                      f"{REQUIRED_JAVA_MAJOR} ({jdk['java']})")
        diagnostics.append({
            "code": "MISSING_JDK25", "path": jdk["java"] or "java",
            "detail": detail,
            "remediation": "provide a JDK 25 Temurin/GraalVM "
                           "runtime via --java or JAVA_HOME"})

    resolved = compiler_record["resolved"]
    ok = not diagnostics
    recommendations: dict = {
        "jar_compiler_arg": None, "path_export": None,
        "stratified_perf_argv": None,
        "variants": "temurin-jar,graal-jar",
    }
    if ok and resolved:
        parent = str(Path(resolved).parent)
        recommendations.update({
            "jar_compiler_arg": f"--jar-compiler {resolved}",
            "path_export": f'export PATH="{parent}:$PATH"',
            "stratified_perf_argv": [
                "python3", "scripts/run_linux9_stratified_perf.py",
                "--variants", "temurin-jar,graal-jar",
                "--jar-compiler", resolved],
        })

    return {
        "schema": SCHEMA,
        "ok": ok,
        "status": "ok" if ok else "MISSING_JAR_LANE",
        "host_label": HOST_LABEL,
        "platform": PLATFORM,
        "repo_root": str(repo_root),
        "jars": jar_records,
        "jar_compiler": {
            "resolved": resolved,
            "source": compiler_record["source"],
            "checked": compiler_record["checked"],
            "binary": JAR_COMPILER_BINARY,
        },
        "jdk": jdk,
        "epoch_sha256": _epoch(jar_records, resolved, jdk["major"]),
        "diagnostics": diagnostics,
        "recommendations": recommendations,
        "build_plan": [shlex.join(cmd) for cmd in build_plan(repo_root)],
        # INV-TEST-004: this script verifies/builds the lane only;
        # it never executes a benchmark cell.
        "synthetic_runs": 0,
    }


def _minimal_report(repo_root: Path, diagnostics: list[dict]) -> dict:
    return {
        "schema": SCHEMA, "ok": False, "status": "MISSING_JAR_LANE",
        "host_label": HOST_LABEL, "platform": PLATFORM,
        "repo_root": str(repo_root), "jars": [],
        "jar_compiler": {"resolved": None, "source": None,
                         "checked": [], "binary": JAR_COMPILER_BINARY},
        "jdk": {"java": None, "version_raw": None, "major": None,
                "vendor": "unknown", "is_jdk25": False},
        "epoch_sha256": None, "diagnostics": diagnostics,
        "recommendations": {"jar_compiler_arg": None,
                            "path_export": None,
                            "stratified_perf_argv": None,
                            "variants": "temurin-jar,graal-jar"},
        "build_plan": [shlex.join(cmd)
                       for cmd in build_plan(repo_root)],
        "synthetic_runs": 0,
    }


def _write_json_out(report: dict, json_out: str) -> None:
    path = Path(json_out)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n",
                    encoding="utf-8")


def _print_report(report: dict, *, show_plan: bool) -> None:
    if show_plan:
        for line in report["build_plan"]:
            print(f"plan: {line}")
    print(f"linux9-jar-lane: status={report['status']} "
          f"host={report['host_label']} platform={report['platform']}")
    for jar in report["jars"]:
        state = (f"sha256={jar['sha256']} bytes={jar['size_bytes']}"
                 if jar["present"] else "missing")
        print(f"jar {jar['relpath']} {state}")
    jdk = report["jdk"]
    if jdk["java"] is not None or jdk["major"] is not None:
        print(f"jdk java={jdk['java']} major={jdk['major']} "
              f"vendor={jdk['vendor']}")
    if report["ok"]:
        rec = report["recommendations"]
        print(f"jar-compiler={report['jar_compiler']['resolved']}")
        print(f"epoch_sha256={report['epoch_sha256']}")
        print(rec["jar_compiler_arg"])
        print(rec["path_export"])
        print("stratified: "
              + shlex.join(report["recommendations"]
                           ["stratified_perf_argv"]))
        print("synthetic_runs=0")
    else:
        for diag in report["diagnostics"]:
            print(f"MISSING_JAR_LANE: {diag['code']} {diag['path']}: "
                  f"{diag['detail']}", file=sys.stderr)
            if diag.get("remediation"):
                print(f"  fix: {diag['remediation']}", file=sys.stderr)
        print(f"synthetic_runs=0")


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(
        description="Build/verify the Linux-9 JVM JAR lane "
                    "(jvm-unknown-java25-ghc) for the stratified "
                    "perf runner.")
    ap.add_argument("--check", action="store_true",
                    help="verify the lane only (default mode)")
    ap.add_argument("--dry-run", action="store_true",
                    help="print the build plan + status, build "
                         "nothing (gate with --check for exit code)")
    ap.add_argument("--build", action="store_true",
                    help="run `make jvm` in the repo root, then verify")
    ap.add_argument("--repo-root", default=None,
                    help="checkout root (default: this script's repo)")
    ap.add_argument("--json-out", default=None,
                    help="write the JSON lane report here "
                         "(also written on failure)")
    ap.add_argument("--jar-compiler", default=None,
                    help=f"explicit {JAR_COMPILER_BINARY} path "
                         f"(default: {JAR_COMPILER_ENV} env, in-tree "
                         "candidates, then PATH)")
    ap.add_argument("--java", default=None,
                    help="explicit java binary (default: JAVA_HOME, "
                         "then PATH)")
    return ap


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)

    if args.json_out:
        name = Path(args.json_out).name
        if name in _FORBIDDEN_JSON_OUT or name.endswith("-summary.json"):
            print(f"refusing protected --json-out: {args.json_out}",
                  file=sys.stderr)
            return 2

    if args.repo_root:
        repo_root = Path(args.repo_root)
        if not repo_root.is_absolute():
            repo_root = (Path.cwd() / repo_root).resolve()
    else:
        repo_root = Path(__file__).resolve().parent.parent

    def finish(report: dict, code: int) -> int:
        _print_report(report, show_plan=bool(args.dry_run))
        if args.json_out:
            _write_json_out(report, args.json_out)
        return code

    if not repo_root.is_dir():
        report = _minimal_report(repo_root, [{
            "code": "MISSING_REPO_ROOT", "path": str(repo_root),
            "detail": "--repo-root does not name a directory",
            "remediation": "pass --repo-root <checkout>"}])
        return finish(report, 2)

    if args.build:
        make = shutil.which("make")
        if make is None:
            report = _minimal_report(repo_root, [{
                "code": "BUILD_FAILED", "path": "make",
                "detail": "make not found on PATH; cannot build jars",
                "remediation": "run inside nix develop"}])
            return finish(report, 2)
        proc = subprocess.run(
            [make, "-C", str(repo_root), "jvm"],
            capture_output=True, text=True, timeout=3600)
        if proc.stdout:
            print(proc.stdout, end="")
        if proc.returncode != 0:
            if proc.stderr:
                print(proc.stderr, end="", file=sys.stderr)
            report = _minimal_report(repo_root, [{
                "code": "BUILD_FAILED", "path": str(repo_root),
                "detail": f"make jvm exited {proc.returncode}",
                "remediation": "fix the jvm build, then re-run "
                               "--check"}])
            return finish(report, 2)

    report = verify_lane(repo_root, jar_compiler=args.jar_compiler,
                         java=args.java)
    if args.dry_run and not (args.check or args.build):
        return finish(report, 0)
    return finish(report, 0 if report["ok"] else 2)


if __name__ == "__main__":
    raise SystemExit(main())
