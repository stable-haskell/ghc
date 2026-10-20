# SPDX-License-Identifier: Apache-2.0
"""Bounded real-ValidatorCli read-only boundary check (UNRUN until admitted).

Run only inside the existing leased controller, after its owner supplies the
absolute pinned Java executable and the ordered R5 compiler/RTS/validator JAR
bindings with SHA-256 values (`GHC_JVM_BOOT_VALIDATOR_CLASSPATH_JSON` is an
array of `{role,path,sha256}` objects in that exact role order). The lease
environment marker is a prerequisite, not admission evidence. Every Java
process is launched directly under the fixed macOS deny-network/deny-all-
writes policy. No classpath, schema, or expected result is built or fetched
by this test.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_boot_validator_java",
    ROOT / "tests/e2e/test_source_to_jar_demo.py",
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)
POLICY_SOURCE = ROOT / "native-hs/boot-validator-sandbox/BootValidatorSandbox.hs"
POLICY = (
    b"(version 1)\n"
    b"(allow default)\n"
    b"(deny network*)\n"
    b"(deny file-write*)\n"
)
SANDBOX_EXEC = Path("/usr/bin/sandbox-exec")
LEASE_VAR = "GHC_JVM_NATIVE_PLAN_LEASED"
JAVA_VAR = "GHC_JVM_BOOT_VALIDATOR_JAVA"
JAVA_SHA_VAR = "GHC_JVM_BOOT_VALIDATOR_JAVA_SHA256"
CP_VAR = "GHC_JVM_BOOT_VALIDATOR_CLASSPATH_JSON"
VERSION_LINE = (
    "ghcjvm-validator-cli 1.0.0 contract "
    "schema=jstg-v2.schema.json@"
    "28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11 "
    "engine=ghcjvm.validator/1.0.0"
)
MAIN_CLASS = "ghcjvm.compiler.driver.ValidatorCli"
VALID_SOURCE = ROOT / "jstg2/fixtures/pos.C1Prim-O1.json"
VALID_SHA256 = "786b0d672221b41a1da90fea9ca07d9dbaa8e1a1b532bf0cd453803c5cf29cce"
INPUT_CAP = 1 << 30
DOC_CAP = 1 << 20
CPU_SECONDS = 20
CHILD_TIMEOUT = 20
CLI_DEADLINE_MS = 5000


def _sha256(path: Path, cap: int = INPUT_CAP) -> str:
    if path.is_symlink() or not path.is_file():
        raise ValueError(f"bound input must be a regular non-symlink file: {path}")
    if path.stat().st_size > cap:
        raise ValueError(f"bound input exceeds {cap} bytes: {path}")
    digest = hashlib.sha256()
    size = 0
    with path.open("rb") as stream:
        while True:
            block = stream.read(min(64 * 1024, cap - size + 1))
            if not block:
                break
            size += len(block)
            if size > cap:
                raise ValueError(f"bound input grew beyond {cap} bytes: {path}")
            digest.update(block)
    return digest.hexdigest()


def _unique_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f"duplicate JSON key: {key}")
        result[key] = value
    return result


def _bindings(environ: dict[str, str]):
    java_raw = environ.get(JAVA_VAR, "")
    java_sha = environ.get(JAVA_SHA_VAR, "")
    if (not java_raw or len(java_raw) > 4096 or not Path(java_raw).is_absolute()
            or any(char in java_raw for char in "\0\r\n")):
        raise ValueError(f"{JAVA_VAR} must be an absolute path")
    java = Path(java_raw)
    if java.resolve(strict=True) != java or not os.access(java, os.X_OK):
        raise ValueError("pinned Java must be resolved and executable")
    if re.fullmatch(r"[0-9a-f]{64}", java_sha) is None or _sha256(java) != java_sha:
        raise ValueError("pinned Java SHA-256 mismatch")

    cp_text = environ.get(CP_VAR, "")
    if len(cp_text) > 32 * 1024:
        raise ValueError(f"{CP_VAR} exceeds the bounded JSON input size")
    try:
        rows = json.loads(cp_text, object_pairs_hook=_unique_object)
    except (ValueError, TypeError) as exc:
        raise ValueError(f"{CP_VAR} must be a JSON array of pinned JAR bindings") from exc
    roles = ("compiler", "rts", "validator")
    if not isinstance(rows, list) or len(rows) != len(roles):
        raise ValueError("classpath must bind exactly compiler, rts, validator JARs")
    jars = []
    for role, row in zip(roles, rows):
        if not isinstance(row, dict) or set(row) != {"role", "path", "sha256"}:
            raise ValueError("each classpath binding needs exactly role, path, sha256")
        raw, digest = row["path"], row["sha256"]
        if (row["role"] != role or not isinstance(raw, str)
                or not raw or len(raw) > 4096 or not Path(raw).is_absolute()
                or any(char in raw for char in "\0\r\n")
                or os.pathsep in raw):
            raise ValueError("classpath roles/order and absolute paths are fixed")
        path = Path(raw)
        if path.resolve(strict=True) != path:
            raise ValueError(f"classpath path must be resolved: {path}")
        if (not isinstance(digest, str) or re.fullmatch(r"[0-9a-f]{64}", digest) is None
                or _sha256(path) != digest):
            raise ValueError(f"classpath SHA-256 mismatch: {path}")
        jars.append((role, path, digest))
    if len({path for _, path, _ in jars}) != len(jars):
        raise ValueError("classpath JAR paths must be unique")
    return java, java_sha, tuple(jars)


def _cpu_limited(argv: list[str]) -> list[str]:
    return ["/bin/sh", "-c", 'ulimit -t "$1" || exit 125; shift; exec "$@"',
            "boot-validator-java-cpu-limit", str(CPU_SECONDS), *argv]


def _java_argv(java: Path, classpath: tuple[tuple[str, Path, str], ...],
               profile: Path, run_root: Path, args: list[str]) -> list[str]:
    cp = os.pathsep.join(str(path) for _, path, _ in classpath)
    return [str(SANDBOX_EXEC), "-f", str(profile), str(java),
            "-Xmx2g", "-XX:ActiveProcessorCount=4", "-XX:-UsePerfData",
            f"-Duser.home={run_root / 'home'}",
            f"-Djava.io.tmpdir={run_root / 'tmp'}", "-cp", cp, MAIN_CLASS, *args]


def _run_java(test: unittest.TestCase, logdir: Path, label: str, java: Path,
              classpath: tuple[tuple[str, Path, str], ...], profile: Path,
              run_root: Path, args: list[str]):
    argv = _java_argv(java, classpath, profile, run_root, args)
    env = {
        "PATH": "/usr/bin:/bin",
        "HOME": str(run_root / "home"),
        "TMPDIR": str(run_root / "tmp"),
        "LANG": "C",
        "LC_ALL": "C",
    }
    # The existing source-to-JAR driver records the actual argv, exit status,
    # and raw streams under its caller-owned case log and uses procgroup's
    # bounded capture plus process-group timeout cleanup.
    return demo.run_child(test, logdir, label, _cpu_limited(argv), run_root,
                          CHILD_TIMEOUT, env)


def _one_line(data: bytes) -> bytes:
    if not data.endswith(b"\n") or data.count(b"\n") != 1 or b"\r" in data:
        raise AssertionError(f"expected exactly one LF-terminated CLI row: {data!r}")
    row = data[:-1]
    if not row:
        raise AssertionError("CLI output row must be nonempty")
    return row


def _policy_source_matches() -> bool:
    source = POLICY_SOURCE.read_text(encoding="utf-8")
    declaration = (
        'validatorReadOnlyPolicy = unlines\n'
        '  [ "(version 1)"\n'
        '  , "(allow default)"\n'
        '  , "(deny network*)"\n'
        '  , "(deny file-write*)"\n'
        '  ]'
    )
    return declaration in source and POLICY.endswith(b"(deny file-write*)\n")


class BootValidatorJavaReadOnlyPipeline(unittest.TestCase):
    def test_actual_validator_cli_readonly(self) -> None:
        if sys.platform != "darwin" or not SANDBOX_EXEC.is_file():
            self.skipTest("the fixed sandbox-exec profile requires macOS")
        if os.environ.get(LEASE_VAR) != "1":
            self.skipTest(
                f"NOT ACCEPTANCE: existing admitted controller required "
                f"({LEASE_VAR}=1 unset); marker alone is not proof"
            )
        try:
            java, java_sha, classpath = _bindings(os.environ)
        except (OSError, ValueError) as exc:
            self.fail(f"leased run has incomplete or invalid pinned Java inputs: {exc}")

        self.assertTrue(_policy_source_matches(), "test policy diverged from BootValidatorSandbox")
        self.assertTrue(VALID_SOURCE.is_file(), f"missing pinned JSTG fixture: {VALID_SOURCE}")
        source_sha = _sha256(VALID_SOURCE, DOC_CAP)
        self.assertEqual(source_sha, VALID_SHA256, "the pinned valid JSTG fixture changed")
        source_before = (source_sha, VALID_SOURCE.stat().st_mode & 0o777)
        logdir = demo.case_log(self)

        with tempfile.TemporaryDirectory(prefix="boot-validator-java-readonly-") as name:
            run_root = Path(name).resolve()
            home, tmp, stage = (run_root / "home", run_root / "tmp", run_root / "stage")
            for directory in (home, tmp, stage):
                directory.mkdir(mode=0o700)
            policy = logdir / "read-only.sb"
            policy.write_bytes(POLICY)
            policy.chmod(0o400)
            valid = stage / "valid.json"
            malformed = stage / "malformed.json"
            valid.write_bytes(VALID_SOURCE.read_bytes())
            malformed.write_bytes(b"not-json\n")
            valid.chmod(0o400)
            malformed.chmod(0o400)
            try:
                stage.chmod(0o500)
                before = {
                    path: (path.read_bytes(), path.stat().st_mode & 0o777)
                    for path in (valid, malformed, policy)
                }
                jar_hashes = tuple((path, _sha256(path)) for _, path, _ in classpath)
                snapshot_bindings = [
                    {"path": str(path), "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
                     "mode": oct(path.stat().st_mode & 0o777)}
                    for path in (valid, malformed, policy)
                ]
                (logdir / "inputs.json").write_text(json.dumps({
                    "java": {"path": str(java), "sha256": java_sha},
                    "classpath": [{"role": role, "path": str(path), "sha256": digest}
                                  for role, path, digest in classpath],
                    "valid_source": {"path": str(VALID_SOURCE), "sha256": source_sha},
                    "snapshots": snapshot_bindings,
                    "version_contract": VERSION_LINE,
                    "java_argv": [
                        _java_argv(java, classpath, policy, run_root, ["--version"]),
                        _java_argv(java, classpath, policy, run_root,
                                   ["--deadline-ms", str(CLI_DEADLINE_MS), str(valid)]),
                        _java_argv(java, classpath, policy, run_root,
                                   ["--deadline-ms", str(CLI_DEADLINE_MS), str(malformed)]),
                    ],
                    "runner_argv_is_logged_by": "test_source_to_jar_demo.demo.run_child",
                    "cpu_seconds": CPU_SECONDS,
                    "wall_seconds_per_child": CHILD_TIMEOUT,
                    "clean_env_keys": ["HOME", "LANG", "LC_ALL", "PATH", "TMPDIR"],
                    "controller_marker": LEASE_VAR,
                    "acceptance": "actual Java invocation UNRUN until admitted",
                }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

                version = _run_java(self, logdir, "validator-version", java,
                                    classpath, policy, run_root, ["--version"])
                self.assertEqual(version.returncode, 0, version.stderr[-2000:])
                self.assertEqual(version.stderr, b"", "version probe wrote diagnostics")
                self.assertEqual(version.stdout, (VERSION_LINE + "\n").encode("ascii"))

                valid_result = _run_java(
                    self, logdir, "validator-valid", java, classpath, policy, run_root,
                    ["--deadline-ms", str(CLI_DEADLINE_MS), str(valid)],
                )
                self.assertEqual(valid_result.returncode, 0, valid_result.stderr[-2000:])
                self.assertEqual(valid_result.stderr, b"", "valid document wrote diagnostics")
                self.assertEqual(valid_result.stdout, f"VALID\t{valid}\n".encode("ascii"))

                refused = _run_java(
                    self, logdir, "validator-malformed", java, classpath,
                    policy, run_root,
                    ["--deadline-ms", str(CLI_DEADLINE_MS), str(malformed)],
                )
                self.assertEqual(refused.returncode, 1, refused.stderr[-2000:])
                self.assertEqual(refused.stderr, b"", "ordinary refusal wrote diagnostics")
                fields = _one_line(refused.stdout).split(b"\t")
                self.assertEqual(len(fields), 5, fields)
                self.assertEqual(fields[:4], [b"REFUSED", str(malformed).encode("ascii"), b"V1.3", b"#"])
                self.assertTrue(fields[4], "malformed-input refusal has no explanation")

                self.assertEqual(
                    {path: (path.read_bytes(), path.stat().st_mode & 0o777) for path in before},
                    before,
                    "sandboxed validator changed an input or its mode",
                )
                self.assertEqual(tuple((path, _sha256(path)) for path, _ in jar_hashes), jar_hashes)
                self.assertEqual(_sha256(java), java_sha, "pinned Java changed during the run")
                self.assertEqual(_sha256(VALID_SOURCE, DOC_CAP), source_before[0])
                self.assertEqual(VALID_SOURCE.stat().st_mode & 0o777, source_before[1])
            finally:
                stage.chmod(0o700)
                valid.chmod(0o600)
                malformed.chmod(0o600)


if __name__ == "__main__":
    unittest.main()
