# SPDX-License-Identifier: Apache-2.0
# Copyright (c) Moritz Angermann, zw3rk pte. ltd.
"""Practical (not proof) evidence helpers for "no Python" install checks.

Scope: practical, not proof. PATH shims trap bare interpreter names only
and cannot intercept absolute interpreter paths. Absolute-path coverage
comes from bound executable/dependency records plus inspection of observed
owned-child commands. Independent Python test oracles, setup scripts, and
test harnesses are never production dependencies. Nothing here states a
global deny policy or a universality claim.

Pure stdlib + unittest only: no GHC/javac/java/sandbox-exec, no
``basics``/demo imports, no network.
"""

from __future__ import annotations

import json
import os
import re
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

SHIM_NAMES = (
    "python",
    "python2",
    "python2.7",
    "python3",
    "python3.8",
    "python3.9",
    "python3.10",
    "python3.11",
    "python3.12",
    "python3.13",
    "python3.14",
    "python3.15",
)
_SHIM_NAME_SET = frozenset(SHIM_NAMES)

SHIM_EXIT_CODE = 127
SHIM_LOG_ENV = "PRACTICAL_NO_PYTHON_SHIM_LOG"

_LIMITS = {
    "universal_interception": False,
    "note": (
        "PATH shims trap bare names only; absolute interpreters covered "
        "by bound-record + observed-command inspection, not by interception"
    ),
}

_MAX_SHEBANG_SCAN_ENTRIES = 200


def install_recording_shims(shim_dir: Path) -> Path:
    """Create one recording POSIX sh shim per name in SHIM_NAMES."""
    shim_dir = Path(shim_dir)
    shim_dir.mkdir(parents=True, exist_ok=True)
    for name in SHIM_NAMES:
        script = shim_dir / name
        script.write_text(
            "#!/bin/sh\n"
            'printf \'%s %s\\n\' "$0" "$*"'
            f' >> "${SHIM_LOG_ENV}"\n'
            f'echo "practical-no-python: python is unavailable: {name}" >&2\n'
            f"exit {SHIM_EXIT_CODE}\n",
            encoding="utf-8",
        )
        script.chmod(0o755)
    log_path = shim_dir / "invocations.log"
    log_path.write_text("", encoding="utf-8")
    return log_path


def shim_env(base_env, shim_dir: Path, log_path: Path) -> dict:
    """Copy base_env and prepend the shim dir to PATH with the log wired in."""
    path = base_env.get("PATH", "")
    if not path:
        raise AssertionError("shim_env requires a non-empty PATH in base_env")
    env = dict(base_env)
    env[SHIM_LOG_ENV] = str(log_path)
    env["PATH"] = str(shim_dir) + os.pathsep + path
    return env


def clear_shim_log(log_path: Path) -> None:
    """Truncate the shim invocation log to empty, creating parents as needed."""
    log_path = Path(log_path)
    if log_path.parent != Path("") and str(log_path.parent) not in (".", ""):
        log_path.parent.mkdir(parents=True, exist_ok=True)
    log_path.write_text("", encoding="utf-8")


def read_shim_invocations(log_path: Path) -> list[str]:
    """Return the non-empty stripped lines of the shim invocation log."""
    try:
        text = Path(log_path).read_text(encoding="utf-8", errors="replace")
    except FileNotFoundError:
        return []
    except OSError:
        return []
    return [line.strip() for line in text.splitlines() if line.strip()]


def assert_no_shim_hits(test: unittest.TestCase, log_path: Path, label: str) -> None:
    """Assert the shim log recorded zero invocations."""
    hits = read_shim_invocations(log_path)
    test.assertEqual(hits, [], f"{label}: expected no python shim hits, got {hits!r}")


def probe_shim_records_and_fails(
    shim_dir: Path, log_path: Path, env: dict
) -> subprocess.CompletedProcess:
    """Run the python3 shim; expect exit 127 and exactly one new log line."""
    before = read_shim_invocations(log_path)
    result = subprocess.run(
        [str(Path(shim_dir) / "python3"), "--version"],
        env=env,
        timeout=30,
        capture_output=True,
        text=True,
    )
    if result.returncode != SHIM_EXIT_CODE:
        raise AssertionError(
            f"probe shim exited {result.returncode}, expected {SHIM_EXIT_CODE}"
        )
    after = read_shim_invocations(log_path)
    if len(after) != len(before) + 1:
        raise AssertionError(
            f"probe shim logged {len(after) - len(before)} new lines, expected 1"
        )
    if "python3" not in after[-1]:
        raise AssertionError(f"probe shim log line missing 'python3': {after[-1]!r}")
    return result


def is_python_interpreter_basename(name: str) -> bool:
    """True only for exact (case-sensitive) SHIM_NAMES basename matches."""
    base = name.split("/")[-1].rstrip()
    return base in _SHIM_NAME_SET


def iter_python_command_hits(
    commands: dict[str, list[str]],
) -> list[tuple[str, list[str]]]:
    """Return (label, argv) pairs whose argv[0] basename is python-like."""
    hits: list[tuple[str, list[str]]] = []
    for label, argv in commands.items():
        if not argv:
            continue
        if is_python_interpreter_basename(argv[0].split("/")[-1]):
            hits.append((label, argv))
    return hits


def assert_no_absolute_python_in_commands(
    test: unittest.TestCase, commands: dict[str, list[str]], label: str
) -> None:
    """Fail if any argv[0] is an absolute path with a python-like basename."""
    checked = [argv[0] for argv in commands.values() if argv]
    bad = [
        argv[0]
        for argv in commands.values()
        if argv
        and argv[0].startswith("/")
        and is_python_interpreter_basename(argv[0].split("/")[-1])
    ]
    test.assertEqual(
        bad,
        [],
        f"{label}: absolute python interpreter in commands {bad!r} "
        f"(checked argv[0] values: {checked!r})",
    )


def absolute_python_paths_in_text(text: str) -> list[str]:
    """Absolute-path tokens in free text whose basename is python-like.

    Tokenizes on whitespace and common argv separators; matches only
    tokens starting with ``/`` whose basename is a basename-exact
    SHIM_NAMES hit. Bare names, ``*.py`` sources, ``*-config`` tools,
    and ``libpython*`` libraries never match: their basenames are not
    in SHIM_NAMES, so source filenames are never read as interpreters.
    """
    hits: list[str] = []
    for raw in re.split(r"[\s\"'`,;]+", text):
        token = raw.strip().strip("()[]{}<>")
        if not token.startswith("/") or token in hits:
            continue
        if is_python_interpreter_basename(token.split("/")[-1]):
            hits.append(token)
    return hits


def assert_no_absolute_python_in_texts(
    test: unittest.TestCase,
    texts: list[tuple[str, str]],
    label: str,
) -> None:
    """Fail if any observed record text names an absolute python executable."""
    bad = [
        (name, hit)
        for name, text in texts
        for hit in absolute_python_paths_in_text(text)
    ]
    test.assertEqual(
        bad,
        [],
        f"{label}: absolute python interpreter in observed records {bad!r}",
    )


def shebang_points_to_python(path: Path) -> bool:
    """True only if the file's #! interpreter token basename is python-like."""
    try:
        with open(path, "rb") as handle:
            first = handle.readline()
    except OSError:
        return False
    if not first.startswith(b"#!"):
        return False
    rest = first[2:].strip()
    if not rest:
        return False
    token = rest.split()[0].decode("utf-8", errors="replace")
    return is_python_interpreter_basename(token.split("/")[-1])


def scan_install_for_python_assets(prefix: Path) -> dict:
    """Report python assets under prefix without ever raising on absence."""
    prefix = Path(prefix)
    report = {
        "prefix": str(prefix),
        "py_files": [],
        "validator_pythonpath_exists": False,
        "jstg2_exists": False,
        "shebang_python_hits": [],
    }
    try:
        guest = prefix / "libexec" / "ghc-jvm"
        if guest.is_dir():
            report["py_files"] = sorted(
                str(p.relative_to(prefix)) for p in guest.rglob("*.py") if p.is_file()
            )
        report["validator_pythonpath_exists"] = (
            guest / "validator-pythonpath.txt"
        ).exists()
        report["jstg2_exists"] = (guest / "jstg2").is_dir()
        candidates: list[Path] = []
        bin_dir = prefix / "bin"
        if bin_dir.is_dir():
            candidates.extend(sorted(p for p in bin_dir.iterdir() if p.is_file()))
        for rel in ("supervisor", "module-envelope", "metadata-planner"):
            sub = guest / rel
            if sub.is_dir():
                candidates.extend(
                    sorted(p for p in sub.rglob("*") if p.is_file())
                )
        frontend_bin = guest / "frontend" / "bin"
        if frontend_bin.is_dir():
            candidates.extend(
                sorted(p for p in frontend_bin.rglob("*") if p.is_file())
            )
        hits: list[str] = []
        for candidate in candidates[:_MAX_SHEBANG_SCAN_ENTRIES]:
            try:
                if not os.access(candidate, os.X_OK):
                    continue
            except OSError:
                continue
            if shebang_points_to_python(candidate):
                hits.append(str(candidate.relative_to(prefix)))
        report["shebang_python_hits"] = sorted(hits)
    except OSError:
        pass
    return report


def write_compact_report(
    logdir: Path,
    *,
    scope,
    bindings_ref,
    commands,
    shim_log,
    asset_report,
    carried: dict,
    results: dict,
) -> Path:
    """Write logdir/practical-no-python-report.json and return its path."""
    logdir = Path(logdir)
    logdir.mkdir(parents=True, exist_ok=True)
    out = logdir / "practical-no-python-report.json"
    payload = {
        "scope": scope,
        "bindings_ref": bindings_ref,
        "commands": commands,
        "shim_invocations": list(shim_log),
        "asset_report": asset_report,
        "carried": dict(carried),
        "results": dict(results),
        "limits": dict(_LIMITS),
    }
    out.write_text(json.dumps(payload, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return out


class PracticalShimControls(unittest.TestCase):
    def test_shim_scripts_record_exit_and_message(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            shim_dir = Path(tmp) / "shims"
            log_path = install_recording_shims(shim_dir)
            for name in SHIM_NAMES:
                script = shim_dir / name
                self.assertTrue(script.is_file())
                mode = stat.S_IMODE(script.stat().st_mode)
                self.assertEqual(mode, 0o755)
                content = script.read_text(encoding="utf-8")
                self.assertIn(SHIM_LOG_ENV, content)
                self.assertIn(f"practical-no-python: python is unavailable: {name}", content)
                self.assertIn(f"exit {SHIM_EXIT_CODE}", content)
            self.assertEqual(read_shim_invocations(log_path), [])

            env = shim_env(dict(os.environ), shim_dir, log_path)
            self.assertEqual(env[SHIM_LOG_ENV], str(log_path))
            self.assertTrue(env["PATH"].startswith(str(shim_dir) + os.pathsep))

            result = probe_shim_records_and_fails(shim_dir, log_path, env)
            self.assertEqual(result.returncode, SHIM_EXIT_CODE)
            self.assertIn("practical-no-python: python is unavailable", result.stderr)
            hits = read_shim_invocations(log_path)
            self.assertEqual(len(hits), 1)
            self.assertIn("python3", hits[0])

            clear_shim_log(log_path)
            assert_no_shim_hits(self, log_path, "after-clear")
            with self.assertRaises(AssertionError):
                shim_env({}, shim_dir, log_path)

    def test_missing_log_reads_empty(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(read_shim_invocations(Path(tmp) / "absent.log"), [])


class InterpreterNameControls(unittest.TestCase):
    def test_exact_match_table(self) -> None:
        cases = [
            ("python", True),
            ("python2", True),
            ("python2.7", True),
            ("python3", True),
            ("python3.8", True),
            ("python3.9", True),
            ("python3.10", True),
            ("python3.11", True),
            ("python3.12", True),
            ("python3.13", True),
            ("python3.14", True),
            ("python3.15", True),
            ("/usr/bin/python3", True),
            ("python3   ", True),
            ("my-python-tool", False),
            ("python3-config", False),
            ("python3.16", False),
            ("python4", False),
            ("libpython3.so", False),
            ("JSTG.py", False),
            ("test_python_assets.py", False),
            ("script.py", False),
            ("Python3", False),
            ("PYTHON", False),
            ("", False),
            ("pypy3", False),
            ("python3.10-config", False),
        ]
        for name, expected in cases:
            with self.subTest(name=name):
                self.assertEqual(is_python_interpreter_basename(name), expected)


class CommandScanControls(unittest.TestCase):
    def test_hits_only_on_argv0_basename(self) -> None:
        commands = {
            "bare": ["python3", "run.py"],
            "absolute": ["/usr/bin/python3", "--version"],
            "not-python": ["java", "-jar", "app.jar"],
            "filename-arg": ["sh", "setup_python_env.sh"],
            "source-arg": ["cat", "JSTG.py"],
            "empty": [],
            "tool-with-python-suffix": ["my-python-tool", "--help"],
        }
        hits = iter_python_command_hits(commands)
        self.assertEqual(sorted(label for label, _ in hits), ["absolute", "bare"])

    def test_absolute_python_rejected_path_shim_names_allowed(self) -> None:
        assert_no_absolute_python_in_commands(
            self, {"ok": ["python3", "--version"]}, "path-shim-names"
        )
        with self.assertRaises(AssertionError):
            assert_no_absolute_python_in_commands(
                self, {"bad": ["/usr/local/bin/python3", "x.py"]}, "absolute"
            )

    def test_observed_text_scan_finds_absolute_only(self) -> None:
        receipt = (
            "/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14"
            "/bin/python3.12"
        )
        positive = (
            "argv: /owned/copy/bin/jvm-unknown-java25-ghc --prune Main.hs\n"
            f"wrapper: /bin/sh -c 'exec {receipt} validate'\n"
            "returncode: 0\n"
        )
        self.assertEqual(absolute_python_paths_in_text(positive), [receipt])
        with self.assertRaises(AssertionError):
            assert_no_absolute_python_in_texts(
                self, [("compile.command.txt", positive)], "observed"
            )
        negative = (
            "argv: /owned/java/bin/java -jar Main.jar\n"
            "sources: Greeting.py JSTG.py setup_python_env.sh\n"
            "lib: libpython3.so tool: my-python-tool bare: python3\n"
            "config: /usr/bin/python3-config\n"
        )
        self.assertEqual(absolute_python_paths_in_text(negative), [])
        assert_no_absolute_python_in_texts(
            self, [("run.command.txt", negative)], "observed")


class ShebangControls(unittest.TestCase):
    def _write(self, directory: Path, name: str, data: bytes) -> Path:
        target = directory / name
        target.write_bytes(data)
        return target

    def test_shebang_shapes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            directory = Path(tmp)
            py = self._write(directory, "a", b"#!/usr/bin/python3\nprint(1)\n")
            py_env = self._write(directory, "b", b"#!/bin/sh\ntrue\n")
            none = self._write(directory, "c", b"print(1)\n")
            self.assertTrue(shebang_points_to_python(py))
            self.assertFalse(shebang_points_to_python(py_env))
            self.assertFalse(shebang_points_to_python(none))
            self.assertFalse(shebang_points_to_python(directory / "missing"))


class ReportShapeControls(unittest.TestCase):
    def test_report_keys_and_limits(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            logdir = Path(tmp) / "logs"
            prefix = Path(tmp) / "prefix"
            (prefix / "bin").mkdir(parents=True)
            asset_report = scan_install_for_python_assets(prefix)
            self.assertEqual(asset_report["py_files"], [])
            self.assertFalse(asset_report["validator_pythonpath_exists"])
            self.assertFalse(asset_report["jstg2_exists"])
            self.assertEqual(asset_report["shebang_python_hits"], [])
            out = write_compact_report(
                logdir,
                scope="practical",
                bindings_ref="none",
                commands={"setup": ["sh", "setup.sh"]},
                shim_log=[],
                asset_report=asset_report,
                carried={"a": 1},
                results={"ok": True},
            )
            self.assertEqual(out, logdir / "practical-no-python-report.json")
            payload = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(
                sorted(payload.keys()),
                [
                    "asset_report",
                    "bindings_ref",
                    "carried",
                    "commands",
                    "limits",
                    "results",
                    "scope",
                    "shim_invocations",
                ],
            )
            self.assertEqual(
                payload["limits"],
                {
                    "universal_interception": False,
                    "note": (
                        "PATH shims trap bare names only; absolute interpreters "
                        "covered by bound-record + observed-command inspection, "
                        "not by interception"
                    ),
                },
            )


if __name__ == "__main__":
    unittest.main()
