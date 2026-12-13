#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Conformance runner: validate, census, capture, native-oracle and JVM check.

Usage (inside ``nix develop``)::

    python3 scripts/run_conformance.py --list
    python3 scripts/run_conformance.py --features strict,laziness --census
    python3 scripts/run_conformance.py --validate --features harness
    python3 scripts/run_conformance.py --check-native --features strict --shard 1/4 --jobs 2
    python3 scripts/run_conformance.py --check-jvm --features exception --jobs 1
    python3 scripts/run_conformance.py --capture --features harness

``--check-native`` rebuilds with the pinned native GHC oracle and compares
stdout/status to frozen expected files. It does **not** run the JVM target.

``--check-jvm`` compiles each case's real ``jvm_hs_sources`` through the
unified production ``exe:ghc`` (``--target=jvm --rts-abi=production
--boot-archive`` library door, Goal 0037; never the retired Java compiler)
and runs the declared ``jvm_entry`` through the sandboxed
``ghcjvm.rts.Main`` launcher, comparing to the same expected files. Cases
without ``jvm_entry`` are refused (not silently skipped).

``--check`` remains as a deprecated alias for ``--check-native``.

Native-GHC capture writes ``expected/`` (or adapter expected roots only when
explicitly allowed — adapter roots are protected and refuse writes) plus a
transcript beside the case. Expected oracle trees under ``oracle/*/expected``
are never overwritten. Capture runs the same admission as ``--validate``
before any write (C6-1). Transcripts record the **real** build argv and run
exit code (C6D-2). Every oracle binary is linked with ``-threaded``; the
transcript records ``rts`` (must be ``threaded``) and any declared
``runtime_flags`` (OPERATOR-DECISION-RTS-FLAVOUR-2026-09-23).
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import conformance_lib as lib  # noqa: E402
import ghc_jvm  # noqa: E402
import jvm_sandbox  # noqa: E402
import procgroup  # noqa: E402
from agent_env import sanitize_env  # noqa: E402

ROOT = lib.ROOT


def _is_under(path: Path, root: Path) -> bool:
    try:
        path.resolve().relative_to(root.resolve())
        return True
    except ValueError:
        return False


@dataclass(frozen=True)
class NativeCapture:
    """Provenance for one native build+run (C6D-2)."""

    build_argv: list[str]
    build_rc: int
    run_argv: list[str]
    run_rc: int
    stdout: bytes
    stderr: bytes


def native_capture(case: lib.Case, level: str) -> NativeCapture:
    """Compile with the pinned oracle GHC and run the binary under the sandbox."""
    lib.check_timeout_bound(case)
    if case.rts not in lib.RTS_ALLOWED:
        raise lib.ConformanceError(
            f"{case.case_id}: rts={case.rts!r} refused at capture; only "
            f"{sorted(lib.RTS_ALLOWED)} admitted "
            f"(OPERATOR-DECISION-RTS-FLAVOUR-2026-09-23)"
        )
    work = lib.outside_tempdir(prefix="conf-run-")
    try:
        for src in case.hs_sources():
            shutil.copy(src, work / src.name)
        ghc = lib.oracle_ghc(ROOT)
        # Threaded RTS only: every oracle binary is linked with -threaded.
        # -rtsopts so a declared +RTS -K… is not rejected as disabled.
        build_argv = [
            str(ghc),
            "--make",
            level,
            "-threaded",
            *(["-rtsopts"] if case.runtime_flags else []),
            "-outputdir",
            "out",
            "-o",
            "prog",
            "Main.hs",
        ]
        build = procgroup.run(
            build_argv,
            cwd=work,
            timeout=case.timeout_s,
            env=sanitize_env(),
        )
        if build.returncode != 0:
            raise lib.ConformanceError(
                f"{case.case_id} {level}: oracle build failed (rc={build.returncode}):\n{build.stderr}"
            )
        prog = work / "prog"
        run_argv = [str(prog)]
        if case.args != "":
            run_argv.append(case.args)
        if case.runtime_flags:
            run_argv.extend(case.runtime_flags)
        record = jvm_sandbox.launch(
            run_argv,
            readable=jvm_sandbox.native_inputs(prog),
            timeout=case.timeout_s,
            cpu_seconds=4 * case.timeout_s,
            jdk=None,
        )
        if record.ended is not None:
            raise lib.ConformanceError(
                f"{case.case_id} {level}: native run ended by the {record.ended}"
            )
        return NativeCapture(
            build_argv=list(build_argv),
            build_rc=build.returncode,
            run_argv=list(run_argv),
            run_rc=record.status,
            stdout=record.stdout if isinstance(record.stdout, bytes) else record.stdout.encode(),
            stderr=record.stderr if isinstance(record.stderr, bytes) else record.stderr.encode(),
        )
    finally:
        shutil.rmtree(work, ignore_errors=True)


def native_run(case: lib.Case, level: str) -> subprocess.CompletedProcess:
    """Back-compat wrapper: CompletedProcess of the **run** only."""
    cap = native_capture(case, level)
    return subprocess.CompletedProcess(cap.run_argv, cap.run_rc, cap.stdout, cap.stderr)


def capture_bytes(case: lib.Case, level: str) -> bytes:
    cap = native_capture(case, level)
    if case.oracle_mode == "status":
        return f"{cap.run_rc}\n".encode()
    if cap.run_rc != 0:
        raise lib.ConformanceError(
            f"{case.case_id} {level}: native run exited {cap.run_rc}"
        )
    return cap.stdout


def capture_with_provenance(case: lib.Case, level: str) -> tuple[bytes, NativeCapture]:
    """Like capture_bytes, but keeps the real argv / exit for the transcript."""
    cap = native_capture(case, level)
    if case.oracle_mode == "status":
        return f"{cap.run_rc}\n".encode(), cap
    if cap.run_rc != 0:
        raise lib.ConformanceError(
            f"{case.case_id} {level}: native run exited {cap.run_rc}"
        )
    return cap.stdout, cap


# Note [B3 memoized manifest digest]: ``write_transcript`` re-read and
# re-hashed the oracle manifest for every (case, level) capture. The
# manifest is a build artifact, immutable within a run, so it is hashed
# once per root; transcripts carry byte-identical digests.
_ORACLE_MANIFEST_DIGEST_CACHE: dict[str, str] = {}


def _oracle_manifest_digest(root: Path = ROOT) -> str:
    key = str(root)
    if key not in _ORACLE_MANIFEST_DIGEST_CACHE:
        manifest = root / "artifacts" / "native-ghc" / "manifest.json"
        if not manifest.is_file():
            _ORACLE_MANIFEST_DIGEST_CACHE[key] = ""
        else:
            _ORACLE_MANIFEST_DIGEST_CACHE[key] = hashlib.sha256(
                manifest.read_bytes()).hexdigest()
    return _ORACLE_MANIFEST_DIGEST_CACHE[key]


def write_transcript(
    case: lib.Case,
    level: str,
    target: Path,
    payload: bytes,
    mode: str,
    *,
    command: list[str] | None = None,
    exit_code: int | None = None,
) -> Path:
    """Record capture provenance next to expected output (never under oracle/).

    Writes atomically via temp+rename. Returns the transcript path.
    ``command`` and ``exit_code`` must be the real build argv and run status
    from ``native_capture`` (C6D-2); fabricated literals are refused.
    """
    if case.adapter is not None:
        raise lib.ConformanceError(f"{case.case_id}: adapter cases have no transcript dir")
    assert case.case_dir is not None
    if command is None or exit_code is None:
        raise lib.ConformanceError(
            f"{case.case_id} {level}: transcript requires real command and exit_code (C6D-2)"
        )
    if command == ["native-ghc", "--make", level, "Main.hs"]:
        raise lib.ConformanceError(
            f"{case.case_id} {level}: refusing fabricated transcript command (C6D-2)"
        )
    transcript_dir = case.case_dir / "transcripts"
    transcript_dir.mkdir(parents=True, exist_ok=True)
    ghc = lib.oracle_ghc(ROOT)
    version = subprocess.run(
        [str(ghc), "--numeric-version"],
        capture_output=True,
        text=True,
        timeout=60,
        env=sanitize_env(),
    )
    if version.returncode != 0:
        raise lib.ConformanceError(
            f"{case.case_id}: ghc --numeric-version failed rc={version.returncode}"
        )
    record = {
        "case": case.case_id,
        "level": level,
        "mode": mode,
        "oracle_mode": case.oracle_mode,
        "rts": case.rts,
        "runtime_flags": list(case.runtime_flags),
        "args": case.args,
        "command": list(command),
        "exit_code": int(exit_code),
        "ghc": str(ghc),
        "ghc_numeric_version": version.stdout.strip(),
        "oracle_manifest_sha256": _oracle_manifest_digest(ROOT),
        "target": str(target.relative_to(ROOT)) if _is_under(target, ROOT) else str(target),
        "sha256": hashlib.sha256(payload).hexdigest(),
        "captured_at": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "observes": list(case.observes),
        "owner_goal": case.owner_goal,
    }
    path = transcript_dir / f"{case.name}{level}.json"
    fd, tmp_name = tempfile.mkstemp(prefix=path.name + ".", dir=str(transcript_dir))
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            fh.write(json.dumps(record, indent=2, sort_keys=True) + "\n")
        os.replace(tmp_name, path)
    except Exception:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise
    return path


def _atomic_write_bytes(path: Path, payload: bytes) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_name = tempfile.mkstemp(prefix=path.name + ".", dir=str(path.parent))
    try:
        with os.fdopen(fd, "wb") as fh:
            fh.write(payload)
        os.replace(tmp_name, path)
    except Exception:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def protected_expected(case: lib.Case) -> bool:
    """Adapter-backed cases point at oracle expected trees (INV-TEST-001)."""
    try:
        expected = case.expected_root.resolve()
        oracle = (ROOT / "oracle").resolve()
        return oracle in expected.parents or expected == oracle
    except OSError:
        return True


def cmd_list(cases: list[lib.Case]) -> int:
    for case in cases:
        origin = f"adapter:{case.adapter}" if case.adapter else "native"
        flags = ",".join(case.runtime_flags) if case.runtime_flags else "-"
        print(
            f"{case.case_id}\t{origin}\tobserves={','.join(case.observes)}\t"
            f"mode={case.oracle_mode}\trts={case.rts}\truntime_flags={flags}"
        )
    print(f"# {len(cases)} cases", file=sys.stderr)
    return 0


def cmd_validate(cases: list[lib.Case]) -> int:
    if not cases:
        print("REFUSED: no cases discovered (need at least one)", file=sys.stderr)
        return 1
    errors = lib.validate_cases(cases)
    for err in errors:
        print(err, file=sys.stderr)
    if errors:
        print(f"REFUSED: {len(errors)} case(s)", file=sys.stderr)
        return 1
    print(f"validated {len(cases)} cases")
    return 0


def cmd_census(cases: list[lib.Case]) -> int:
    summary = lib.census(cases)
    # Human-readable summary; full hashes available via --census-json.
    print(f"total_cases={summary['total_cases']} total_shapes={summary['total_shapes']}")
    for feature, info in summary["features"].items():
        print(f"{feature}: cases={info['cases']} shapes={info['shapes']}")
    return 0


def cmd_census_json(cases: list[lib.Case]) -> int:
    json.dump(lib.census(cases), sys.stdout, indent=2, sort_keys=True)
    sys.stdout.write("\n")
    return 0


def cmd_capture(cases: list[lib.Case], jobs: int) -> int:
    # C6-1: full validation (observes + ARGS/OPTIONS) before any write.
    errors = lib.validate_cases(cases)
    if errors:
        for err in errors:
            print(err, file=sys.stderr)
        print(f"REFUSED: {len(errors)} case(s) failed validation before capture", file=sys.stderr)
        return 1
    if not cases:
        print("REFUSED: no cases to capture", file=sys.stderr)
        return 1

    targets: list[tuple[lib.Case, str, Path]] = []
    for case in cases:
        if protected_expected(case):
            try:
                shown = case.expected_root.relative_to(ROOT)
            except ValueError:
                shown = case.expected_root
            print(
                f"REFUSED: {case.case_id} expected root is protected ({shown})",
                file=sys.stderr,
            )
            return 1
        for level in case.opt_levels:
            targets.append((case, level, case.expected_path(level)))
    frozen = [t for _, _, t in targets if t.exists()]
    for t in frozen:
        try:
            shown = t.relative_to(ROOT)
        except ValueError:
            shown = t
        print(f"refusing to replace {shown}", file=sys.stderr)
    if frozen:
        return 1

    def one(case: lib.Case) -> list[tuple[str, Path, bytes, NativeCapture]]:
        # Note [B3 hoisted source blob]: ``lib.source_blob`` re-reads
        # every Haskell source per (level, observes-kind) pair. Sources
        # are fixed per case, so one read serves the whole capture.
        out: list[tuple[str, Path, bytes, NativeCapture]] = []
        blob = lib.source_blob(case)
        for level in case.opt_levels:
            payload, cap = capture_with_provenance(case, level)
            # Re-check observes against the bytes about to be frozen.
            text = payload.decode("utf-8", "replace")
            for kind in case.observes:
                if not lib.observation_can_appear(
                    kind,
                    blob,
                    text,
                    case.oracle_mode,
                    case.expected_exit,
                    expect_present=True,
                ):
                    raise lib.ConformanceError(
                        f"{case.case_id} {level}: captured output cannot evidence observes {[kind]}"
                    )
            out.append((level, case.expected_path(level), payload, cap))
        return out

    failed = 0
    for case, result, exc in lib.map_jobs(cases, one, jobs=jobs):
        if exc is not None:
            print(f"{case.case_id}: {exc}", file=sys.stderr)
            failed += 1
            continue
        assert result is not None
        for level, target, payload, cap in result:
            # Transcript first, then expected, both atomic (temp+rename).
            write_transcript(
                case,
                level,
                target,
                payload,
                mode="capture",
                command=cap.build_argv,
                exit_code=cap.run_rc,
            )
            _atomic_write_bytes(target, payload)
            preview = payload.decode("utf-8", "replace").strip()
            try:
                shown = target.relative_to(ROOT)
            except ValueError:
                shown = target
            print(f"{shown}: {preview}")
    return 1 if failed else 0


def _require_cases(cases: list[lib.Case], mode: str) -> int | None:
    """C6D-1 / C6-5: every check mode refuses an empty selection."""
    if not cases:
        print(f"REFUSED: no cases to {mode} (need at least one)", file=sys.stderr)
        return 1
    return None


def cmd_check_native(cases: list[lib.Case], jobs: int) -> int:
    """Compare native-GHC oracle output to frozen expected files (no JVM)."""
    empty = _require_cases(cases, "check-native")
    if empty is not None:
        return empty

    def one(case: lib.Case) -> list[tuple[str, bool, str]]:
        rows: list[tuple[str, bool, str]] = []
        for level in case.opt_levels:
            target = case.expected_path(level)
            got = capture_bytes(case, level)
            recorded = target.read_bytes() if target.exists() else None
            ok = recorded == got
            preview = got.decode("utf-8", "replace").strip()
            rows.append((level, ok, preview))
        return rows

    failed = 0
    for case, result, exc in lib.map_jobs(cases, one, jobs=jobs):
        if exc is not None:
            print(f"{case.case_id}: {exc}", file=sys.stderr)
            failed += 1
            continue
        assert result is not None
        for level, ok, preview in result:
            print(f"{case.case_id} {level}: {'same' if ok else 'DIFFERENT'} ({preview})")
            failed += not ok
    return 1 if failed else 0


def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT", "")
    path = Path(raw) if raw else ROOT / ".build"
    return path if path.is_absolute() else ROOT / path


def _production_ghc(case_id: str) -> Path:
    """Unified ``exe:ghc``: EXE_GHC, then GHC_JVM_EXE_GHC, then stage1/stage2.

    Mirrors ``scripts/install_unified.sh`` / Makefile ``DEMO_COMPILER_EXE``;
    the stage2 fallback only fires when no env binding and no stage1 exe
    exist. Fail-closed: never fall back to the retired Java compiler.
    """
    chosen = os.environ.get("EXE_GHC", "") or os.environ.get("GHC_JVM_EXE_GHC", "")
    candidates = [Path(chosen)] if chosen else [
        _build_root() / "goal0037" / "stage1" / "ghc",
        _build_root() / "goal0037" / "stage2" / "ghc",
    ]
    for cand in candidates:
        path = cand if cand.is_absolute() else ROOT / cand
        if path.is_file() and os.access(path, os.X_OK) and path.stat().st_size > 0:
            return path
    raise lib.ConformanceError(
        f"{case_id}: production exe:ghc not found (tried {candidates}); "
        "build stage1 first (make -f mk/goal0037-stage12.mk stage1) or set "
        "EXE_GHC/GHC_JVM_EXE_GHC to the unified exe:ghc; refusing"
    )


def _production_libdir(case_id: str, exe: Path) -> Path:
    """Pinned GHC libdir: GHC_LIBDIR/GHC_JVM_GHC_LIBDIR must agree if both set."""
    plain = os.environ.get("GHC_LIBDIR", "")
    jvm = os.environ.get("GHC_JVM_GHC_LIBDIR", "")
    if plain and jvm and (ROOT / plain).resolve() != (ROOT / jvm).resolve():
        raise lib.ConformanceError(
            f"{case_id}: GHC_LIBDIR={plain!r} and GHC_JVM_GHC_LIBDIR={jvm!r} "
            "disagree; refusing mismatched pinned libdir"
        )
    bound = plain or jvm
    if not bound:
        try:
            result = procgroup.run([str(exe), "--print-libdir"], cwd=ROOT,
                                   env=sanitize_env(), timeout=30)
            supplied = result.stdout.removesuffix("\n")
        except (subprocess.TimeoutExpired, UnicodeError, OSError) as exc:
            raise lib.ConformanceError(f"{case_id}: cannot query {exe} libdir: {exc}") from None
        if result.returncode or not Path(supplied).is_absolute() or any(
                ch in supplied for ch in "\r\n\x00"):
            raise lib.ConformanceError(f"{case_id}: {exe} did not report a valid absolute libdir")
        bound = supplied
    chosen = Path(bound)
    path = chosen if chosen.is_absolute() else ROOT / chosen
    if not path.is_dir():
        raise lib.ConformanceError(
            f"{case_id}: pinned GHC libdir {path} is not a directory; "
            "set GHC_LIBDIR/GHC_JVM_GHC_LIBDIR to the pinned libdir; refusing"
        )
    return path


def _production_build_env(libdir: Path) -> dict[str, str]:
    env = sanitize_env()
    env["BUILD_ROOT"] = str(_build_root())
    env["GHC_LIBDIR"] = str(libdir)
    env["GHC_JVM_GHC_LIBDIR"] = str(libdir)
    return env


_ADMITTED_OPT_LEVELS = ("-O", "-O0", "-O1", "-O2")


def jvm_run_record(case: lib.Case, level: str) -> jvm_sandbox.Record:
    """Compile via unified production ``exe:ghc``; run ``jvm_entry``; full record.

    Goal 0037 ``--boot-archive`` door (GhcdMain ``targetCompileMain``):
    ``--target=jvm --rts-abi=production --boot-archive`` is the library
    form -- no ``--entry``/``-main-is`` -- producing a library jar whose
    ``Module.entry`` the sandboxed ``ghcjvm.rts.Main`` launcher then runs
    with the case's ``args``. Unlike ``jvm_capture_bytes`` this keeps the
    exit status and both streams, so gates comparing stderr (RX-3) or
    non-zero exits can use it. The retired Java compiler is never used.
    """
    lib.check_timeout_bound(case)
    if not case.jvm_entry:
        raise lib.ConformanceError(f"{case.case_id}: no jvm_entry in TEST.toml")
    if level not in _ADMITTED_OPT_LEVELS:
        raise lib.ConformanceError(
            f"{case.case_id} {level}: opt level refused (want one of "
            f"{list(_ADMITTED_OPT_LEVELS)} per GhcdMain optFlagLevel)"
        )
    modules = case.jvm_hs_sources()
    if not modules:
        raise lib.ConformanceError(f"{case.case_id}: no JVM Haskell sources (need non-Main.hs)")
    exe = _production_ghc(case.case_id)
    libdir = _production_libdir(case.case_id, exe)
    work = lib.outside_tempdir(prefix="conf-jvm-")
    try:
        out = work / "out"
        out.mkdir()
        for src in modules:
            shutil.copy(src, work / src.name)
        jar = out / "program.jar"
        build_argv = [
            str(exe),
            "--target=jvm",
            "--rts-abi=production",
            "--boot-archive",
            level,
            "-o",
            str(jar),
            *[src.name for src in modules],
        ]
        try:
            build = procgroup.run(
                build_argv,
                cwd=work,
                timeout=case.timeout_s,
                env=_production_build_env(libdir),
            )
        except subprocess.TimeoutExpired:
            raise lib.ConformanceError(
                f"{case.case_id} {level}: production exe:ghc build timed out "
                f"after {case.timeout_s}s; no jar launched"
            ) from None
        except OSError as exc:
            raise lib.ConformanceError(
                f"{case.case_id} {level}: production exe:ghc cannot start: {exc}"
            ) from None
        if build.returncode != 0:
            jar.unlink(missing_ok=True)
            err = build.stderr.decode("utf-8", "replace") if isinstance(
                build.stderr, (bytes, bytearray)) else (build.stderr or "")
            raise lib.ConformanceError(
                f"{case.case_id} {level}: exe:ghc --boot-archive build failed "
                f"(rc={build.returncode}):\n{err}"
            )
        if not jar.is_file() or jar.stat().st_size == 0:
            raise lib.ConformanceError(
                f"{case.case_id} {level}: exe:ghc exited 0 but wrote no "
                "program.jar; refusing to launch"
            )
        n = case.args if case.args != "" else "0"
        slots = lib.stack_slots_from_runtime_flags(case.runtime_flags)
        limit = ["--stack-limit", str(slots)] if slots is not None else []
        launcher = [*limit, str(jar), case.jvm_entry, n]
        record = ghc_jvm.launch(
            [ghc_jvm.RTS_JAR],
            "ghcjvm.rts.Main",
            [],
            launcher,
            [jar],
            timeout=case.timeout_s,
            cpu_seconds=4 * case.timeout_s,
        )
        if record.ended is not None:
            raise lib.ConformanceError(
                f"{case.case_id} {level}: JVM run ended by the {record.ended}"
            )
        return record
    finally:
        shutil.rmtree(work, ignore_errors=True)


def jvm_capture_bytes(case: lib.Case, level: str) -> bytes:
    """Compile via production exe:ghc; run ``jvm_entry`` under the sandbox."""
    record = jvm_run_record(case, level)
    if case.oracle_mode == "status":
        return f"{record.status}\n".encode()
    if record.status != 0:
        err = record.stderr.decode("utf-8", "replace") if record.stderr else ""
        raise lib.ConformanceError(
            f"{case.case_id} {level}: JVM run exited {record.status}\n{err}"
        )
    out_b = record.stdout if isinstance(record.stdout, bytes) else record.stdout.encode()
    return out_b


def cmd_check_jvm(cases: list[lib.Case], jobs: int) -> int:
    """Compile through production exe:ghc; compare stdout to frozen expected."""
    empty = _require_cases(cases, "check-jvm")
    if empty is not None:
        return empty
    missing = [c.case_id for c in cases if not c.jvm_entry]
    if missing:
        for mid in missing:
            print(f"REFUSED: {mid}: TEST.toml lacks jvm_entry (required for --check-jvm)", file=sys.stderr)
        return 1
    # RT-3: -N still has no JVM semantics. -K maps to --stack-limit (slots).
    flagged = [c.case_id for c in cases if lib.jvm_unsupported_runtime_flags(c.runtime_flags)]
    if flagged:
        for mid in flagged:
            print(
                f"REFUSED: {mid}: runtime_flags not supported under --check-jvm",
                file=sys.stderr,
            )
        return 1

    def one(case: lib.Case) -> list[tuple[str, bool, str]]:
        rows: list[tuple[str, bool, str]] = []
        for level in case.opt_levels:
            target = case.expected_path(level)
            got = jvm_capture_bytes(case, level)
            recorded = target.read_bytes() if target.exists() else None
            ok = recorded == got
            preview = got.decode("utf-8", "replace").strip()
            rows.append((level, ok, preview))
        return rows

    failed = 0
    for case, result, exc in lib.map_jobs(cases, one, jobs=jobs):
        if exc is not None:
            print(f"{case.case_id}: {exc}", file=sys.stderr)
            failed += 1
            continue
        assert result is not None
        for level, ok, preview in result:
            print(f"{case.case_id} {level}: {'same' if ok else 'DIFFERENT'} ({preview})")
            failed += not ok
    return 1 if failed else 0


def parse_features(raw: str | None) -> list[str] | None:
    if raw is None:
        return None
    return [p.strip() for p in raw.split(",") if p.strip()]


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--list", action="store_true", help="list discovered cases")
    mode.add_argument("--validate", action="store_true", help="refuse unobservable observes / bad TEST.toml")
    mode.add_argument("--census", action="store_true", help="print structural shape counts per feature")
    mode.add_argument("--census-json", action="store_true", help="JSON census including shape hashes")
    mode.add_argument("--capture", action="store_true", help="native-GHC capture with transcripts")
    mode.add_argument(
        "--check-native",
        action="store_true",
        help="rebuild with native GHC oracle and compare expected (does not run JVM)",
    )
    mode.add_argument(
        "--check-jvm",
        action="store_true",
        help="compile via unified exe:ghc (Goal 0037) and compare expected (requires jvm_entry)",
    )
    mode.add_argument(
        "--check",
        action="store_true",
        help="deprecated alias for --check-native (native oracle only; no JVM)",
    )
    parser.add_argument("--features", help="comma-separated feature filter")
    parser.add_argument("--shard", help="k/n over the sorted case list")
    parser.add_argument("--jobs", type=int, default=1, help="parallel case workers")
    parser.add_argument(
        "--no-adapters",
        action="store_true",
        help="skip Goal 0005..0007 adapter discovery",
    )
    parser.add_argument(
        "--root",
        type=Path,
        default=ROOT,
        help=argparse.SUPPRESS,
    )
    args = parser.parse_args(argv)

    root = args.root.resolve()
    # Allow tests to point ROOT-relative discovery at a temp tree via --root.
    lib_root = root
    cases = lib.discover_all_cases(
        root=lib_root,
        conformance_root=lib_root / "conformance",
        adapters_path=lib_root / "conformance" / "adapters.toml",
        include_adapters=not args.no_adapters,
    )
    cases = lib.filter_features(cases, parse_features(args.features))
    cases = lib.shard_cases(cases, args.shard)

    if args.list:
        return cmd_list(cases)
    if args.validate:
        return cmd_validate(cases)
    if args.census:
        return cmd_census(cases)
    if args.census_json:
        return cmd_census_json(cases)
    if args.capture:
        return cmd_capture(cases, jobs=args.jobs)
    if args.check_jvm:
        return cmd_check_jvm(cases, jobs=args.jobs)
    if args.check_native or args.check:
        return cmd_check_native(cases, jobs=args.jobs)
    return 2


# Back-compat for unit tests and callers that still name cmd_check.
cmd_check = cmd_check_native


if __name__ == "__main__":
    sys.exit(main())
