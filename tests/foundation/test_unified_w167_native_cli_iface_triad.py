# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B5 (unified:w167-native-cli-iface).

Phase B4++ left ``native-hs/native-cli/JarMain.hs`` with four gaps:
interface files had no in-process probe (``--show-iface`` died in the
compiler parser as an unknown flag), the interface ABI had no pinned
identity line (``--abi-hash`` likewise died at parse time), and the GHC
library/frontend spellings ``-B<dir>`` and ``--frontend NAME`` had no
admitted shape -- every ``-B...`` word and every ``--frontend`` pair
refused as unknown flags before reaching the shared fold.

Phase B5 closes all four without touching ``native-hs/driver/``,
``native-hs/ghcd/``, ``native-hs/codegen/``, or ``Makefile``:

* probe precedence extends the B4++ tail by exact-token membership
  (``--help``, ``--version``, ``--numeric-version``, ``--info``,
  ``--supported-extensions``, ``--supported-languages``,
  ``--print-libdir``, then ``--show-iface``, then ``--abi-hash``,
  then the daemon gate, then the compile path). ``--FLAG=`` shapes
  are not probes and refuse at parse time with exit 2.
* ``--show-iface FILE`` reads the file fully in-process (a single
  ``getFileSize`` metadata read -- no spawn, no install discovery, no
  compilation) and prints the prototype two-line summary (``iface:
  FILE``, ``size: N bytes``) with exit 0. A missing, flag-shaped,
  blank, or NUL/newline-smuggled value refuses with the value
  diagnostic beside the CLI usage (exit 2); a well-shaped but
  unreadable file refuses with the read diagnostic and no usage
  (exit 2), exactly like the install-undiscoverable refusal. The
  summary is a prototype shape pinned by ``--abi-hash`` -- NOT GHC
  ``--show-iface`` bytes.
* ``--abi-hash`` prints the pinned ``nativeAbiHash`` identity line
  (``iface-abi: jvm-unknown-java25-0.1.0-v1``) with exit 0 and wins
  over conflicts, capability violations, missing sources, and daemon
  tokens without install discovery.
* ``-B<dir>`` (joined spelling only) and ``--frontend NAME`` (one
  dotted module-name word) ride verbatim into ``coGhcArgs`` and plan
  through the shared ``planUnifiedDriver`` fold like every other
  forwarded compiler flag, so backend conflicts and capability
  violations still refuse before any install discovery. Bare ``-B``,
  the split ``-B <dir>`` form, flag-led ``-B`` payloads, and
  missing/flag-shaped/invalid ``--frontend`` values refuse at parse
  time with exit 2, so no daemon token can smuggle into the forwarded
  words. Documented by the new ``Note [Unified native-CLI iface]``
  (see ``See Note [Unified native-CLI iface]`` in ``JarMain.hs``).

Regression: the exact B4/B4+/B4++ contracts keep holding. ``--help``,
``--version``, ``--numeric-version``, ``--info``,
``--supported-extensions``, ``--supported-languages``, and
``--print-libdir`` keep their bytes, precedence, and exit codes;
backend conflicts, ``-fno-code``-with-explicit-leg violations,
unknown flags, missing sources, and a lone ``-fno-code`` behave
byte-identically (lone ``-fno-code`` still reaches install discovery);
the strict warning family stays clean.

Positive (+): the new surfaces behave deterministically end to end
through the built binary. Probes print their pinned bytes, win over
conflicts/capability violations/missing sources/daemon tokens, and
stay byte-identical across repeats; ``-B<dir>`` and ``--frontend``
spellings parse and plan through to install discovery (hermetic env:
``install undiscoverable``, exit 2 -- never a parse refusal); the
``--show-iface`` empty-file boundary prints ``size: 0 bytes``.

Negative (-): malformed shapes refuse fail-closed and
deterministically. Every ``--FLAG=`` probe spelling refuses as an
unknown flag; missing/flag-shaped ``--show-iface`` values refuse with
usage; unreadable ``--show-iface`` files refuse without usage; bare,
split, flag-led, and smuggled ``-B`` shapes refuse; missing,
flag-shaped, invalid, and ``=``-joined ``--frontend`` shapes refuse;
every refusal exits exactly 2; pure probes emit no usage text and
(except ``--show-iface``/``--print-libdir``, whose file/discovery IS
the probe) never touch the filesystem or install discovery. The entry
adds no process delegation and no Python interpreter dependency.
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
NATIVE_CLI = ROOT / "native-hs" / "native-cli"
JAR_MAIN = NATIVE_CLI / "JarMain.hs"
DRIVER = ROOT / "native-hs" / "driver"
UNIFIED_BACKEND = DRIVER / "UnifiedBackend.hs"
UNIFIED_CLI = DRIVER / "UnifiedCli.hs"
CLICOMPLETIONS = DRIVER / "CliHelpAndCompletions.hs"

PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

BINARY_REL = Path(".build") / "native-cli" / "bin" / "jvm-unknown-java25-ghc-native"

# The exact warning family the slice must compile clean under.
STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

LEG_FLAGS = ["-fjvm", "-fllvm", "-fasm", "-fclr", "-fwasmgc"]

ABI_HASH_LINE = "iface-abi: jvm-unknown-java25-0.1.0-v1"

IFACE_PAYLOAD = b"fake-hi-bytes-0123456789-w167"


def _find_ghc() -> str:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_DEFAULT, "ghc"):
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    if override:
        candidate = Path(override)
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return candidate
        raise AssertionError(
            f"NATIVE_JAR_BIN={override!r} is not an executable file; "
            "run `make native-jar-build` first"
        )
    candidate = ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(
        f"built native CLI missing at {candidate}; "
        "run `make native-jar-build` first"
    )


def _child_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    """Hermetic child env: drop any ambient install override so the
    undiscoverable lanes deterministically stop at install discovery."""
    env = dict(os.environ)
    env.pop("GHC_JVM_HOME", None)
    if extra:
        env.update(extra)
    return env


def _run_cli(binary: Path, args: list[str], cwd: Path,
             env: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(binary), *args],
        capture_output=True, text=True, timeout=120,
        cwd=str(cwd), env=env if env is not None else _child_env(),
    )


def _code_lines(path: Path) -> list[str]:
    """Lines that are not full-line ``--`` comments (doc prose may name
    the consumed APIs without depending on them ad hoc)."""
    out = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("--"):
            continue
        out.append(line)
    return out


def _capability_first(mode: str) -> str:
    return (f"source-to-jar refuses daemon mode {mode} "
            "(no serve lane in this CLI)")


class UnifiedW167NativeCliIfaceTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w167-native-cli-"))
        cls.env = _child_env()
        cls.iface = cls.tmp / "Sample.hi"
        cls.iface.write_bytes(IFACE_PAYLOAD)
        cls.empty_iface = cls.tmp / "Empty.hi"
        cls.empty_iface.write_bytes(b"")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _expected_iface(self, path: Path) -> str:
        return f"iface: {path}\nsize: {len(IFACE_PAYLOAD)} bytes\n"

    # -- regression leg -------------------------------------------------
    def test_regression_help_names_iface_surface(self) -> None:
        """``--help`` keeps its bytes and additionally synopsizes the
        Phase-B5 surface (``--show-iface``, ``--abi-hash``,
        ``-B<dir>``, ``--frontend``, and the new Note pointer)."""
        proc = _run_cli(self.binary, ["--help"], self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("usage:", proc.stdout)
        self.assertIn("Backend selection (unified single binary):", proc.stdout)
        for flag in LEG_FLAGS:
            self.assertIn(flag, proc.stdout)
        for token in ("[--show-iface FILE]", "[--abi-hash]",
                      "--show-iface FILE prints the prototype",
                      "--abi-hash prints the pinned",
                      "-B<dir> (joined only)",
                      "--frontend NAME (dotted module name)",
                      "Note [Unified native-CLI iface]"):
            self.assertIn(token, proc.stdout)

    def test_regression_old_probes_win_over_iface(self) -> None:
        """Every older probe keeps its precedence over the Phase-B5
        probes and daemon tokens."""
        iface = str(self.iface)
        for probe in (["--help", "--show-iface", iface],
                      ["--version", "--abi-hash"],
                      ["--numeric-version", "--abi-hash"],
                      ["--info", "--show-iface", iface],
                      ["--supported-extensions", "--abi-hash"],
                      ["--supported-languages", "--show-iface", iface],
                      ["--print-libdir", "--help"],
                      ["--version", "--show-iface", iface]):
            with self.subTest(probe=probe):
                proc = _run_cli(self.binary, probe, self.tmp, self.env)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(proc.stderr, "")

    def test_regression_show_iface_loses_to_older_probes(self) -> None:
        """``--show-iface``/``--abi-hash`` lose to every older probe
        but still win over the compile path: with an unreadable file
        beside an older probe, the older probe's bytes answer and no
        ``--show-iface`` diagnostic fires."""
        cases = [
            (["--help", "--show-iface", "/nonexistent-w167/x.hi"],
             "usage:"),
            (["--version", "--abi-hash"], "0.1.0-prototype"),
            (["--info", "--abi-hash"], "default plan: compile"),
            (["--numeric-version", "--show-iface",
              "/nonexistent-w167/x.hi"], "0.1.0\n"),
        ]
        for probe, marker in cases:
            with self.subTest(probe=probe):
                proc = _run_cli(self.binary, probe, self.tmp, self.env)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(proc.stderr, "")
                self.assertIn(marker, proc.stdout)
                self.assertNotIn("--show-iface refused",
                                 proc.stderr + proc.stdout)

    def test_regression_conflict_bytes_preserved(self) -> None:
        proc = _run_cli(self.binary, ["-fjvm", "-fllvm", "T1.hs"],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        first = proc.stderr.splitlines()[0]
        self.assertEqual(first, "conflicting backends: -fjvm and -fllvm")
        self.assertIn("usage:", proc.stderr)

    def test_regression_unknown_flag_still_parse_time(self) -> None:
        proc = _run_cli(self.binary, ["-O3", "T1.hs"], self.tmp, self.env)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("unknown or incomplete flag: -O3", proc.stderr)

    def test_regression_missing_source(self) -> None:
        proc = _run_cli(self.binary, [], self.tmp, self.env)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("missing source file", proc.stderr)

    def test_regression_fno_code_alone_stays_ordinary(self) -> None:
        proc = _run_cli(self.binary, ["-c", "-fno-code", "T1.hs"],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("install undiscoverable", proc.stderr)
        self.assertNotIn("conflicting", proc.stderr)

    def test_regression_notes_defined_once(self) -> None:
        """The plan, info, opts, and iface Notes are each defined once
        (``JarMain.hs``) and every reference resolves; driver-owned
        files define none of them."""
        jar_src = JAR_MAIN.read_text(encoding="utf-8")
        for title in ("Unified native-CLI plan", "Unified native-CLI info",
                      "Unified native-CLI opts", "Unified native-CLI iface"):
            with self.subTest(title=title):
                self.assertEqual(
                    len(re.findall(rf"^-- Note \[{re.escape(title)}\]",
                                   jar_src, re.M)), 1)
                self.assertGreaterEqual(
                    len(re.findall(rf"See Note \[{re.escape(title)}\]",
                                   jar_src)), 1)
        self.assertIn("See Note [Unified driver end-to-end]", jar_src)
        self.assertIn("See Note [Unified backend handoff]", jar_src)
        self.assertNotRegex(
            jar_src, r"^-- Note \[Unified driver end-to-end\]",
            "JarMain.hs must not redefine the driver-owned Note")
        self.assertNotRegex(
            jar_src, r"^-- Note \[Unified backend handoff\]",
            "JarMain.hs must not redefine the driver-owned Note")
        for path in (UNIFIED_BACKEND, UNIFIED_CLI, CLICOMPLETIONS):
            src = path.read_text(encoding="utf-8")
            for title in ("Unified native-CLI plan", "Unified native-CLI info",
                          "Unified native-CLI opts", "Unified native-CLI iface"):
                self.assertNotRegex(
                    src, rf"^-- Note \[{re.escape(title)}\]",
                    f"{path.name} must not define this slice's Note")

    def test_regression_no_adhoc_backend_parsing_or_spawn(self) -> None:
        """The entry consumes the shared fold and the shared extension
        table instead of re-matching spellings: ``planUnifiedDriver``,
        ``hasDaemonToken``, and ``knownExtensionNames`` are imported
        and applied in code, the new helpers are wired, the old
        ``selectBackend`` call site is gone, no ``--backend`` literal
        is matched, and the dispatch path contains no process
        delegation or Python interpreter dependency (comments
        excluded)."""
        code = "\n".join(_code_lines(JAR_MAIN))
        for token in ("planUnifiedDriver", "renderDriverPlan",
                      "renderServeMode", "hasDaemonToken",
                      "knownExtensionNames", "explicitHomeOf",
                      "printLibdirOf", "nativeNumericVersion",
                      "supportedLanguages", "runPrintLibdir",
                      "nativeInfo", "import UnifiedCli",
                      "import CliHelpAndCompletions", "cjArgv",
                      "nativeAbiHash", "showIfaceFileOf", "runShowIface",
                      "bindLibDir", '"--show-iface"', '"--abi-hash"',
                      '"--frontend"', '"-B"'):
            self.assertIn(token, code)
        self.assertNotIn("selectBackend", code)
        self.assertNotIn('"--backend', code)
        self.assertNotRegex(code, r"(?m)^import System\.Process")
        for token in ("createProcess", "readProcess", "callProcess",
                      "spawnProcess", "readCreateProcess", "callCommand",
                      "spawnCommand", "subprocess", "System.Process"):
            self.assertNotIn(token.lower(), code.lower(),
                             f"JarMain.hs references {token}")
        self.assertNotIn("python", code.lower(),
                         "JarMain.hs references a Python interpreter")

    def test_regression_strict_lane_gate_compiles(self) -> None:
        """The touched entry typechecks under the mandated strict
        warning family (``-fno-code``: no code emitted)."""
        ghc = self.ghc
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            probe = subprocess.run(
                [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                 "-hide-all-packages",
                 "-package", "base", "-package", "containers",
                 "-package", "directory", "-package", "filepath",
                 "-package", "unix", "-package", "bytestring",
                 "-package", "text",
                 "-inative-hs/native-cli", "-inative-hs/driver",
                 "-inative-hs/frontend-tools", "-inative-hs/jstg",
                 "-inative-hs/plan", "-inative-hs/ghcd",
                 "-outputdir", str(objdir),
                 str(JAR_MAIN)],
                capture_output=True, text=True, timeout=590,
                cwd=str(ROOT),
            )
            self.assertEqual(probe.returncode, 0,
                             "strict lane gate failed:\n"
                             + probe.stderr[-4000:])

    # -- positive (+) leg ------------------------------------------------
    def test_positive_abi_hash(self) -> None:
        """``--abi-hash`` prints the pinned identity line on stdout,
        exits 0 with empty stderr, and wins over conflicts,
        capability violations, missing sources, and daemon tokens."""
        proc = _run_cli(self.binary, ["--abi-hash"], self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, ABI_HASH_LINE + "\n")
        self.assertEqual(proc.stderr, "")
        for args in (["--abi-hash", "-fjvm", "-fllvm", "T1.hs"],
                     ["--abi-hash", "-fno-code", "-fwasmgc", "T1.hs"],
                     ["-fjvm", "--abi-hash", "T1.hs"],
                     ["--abi-hash", "--lsp", "T1.hs"],
                     ["--abi-hash"]):
            with self.subTest(args=args):
                probe = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(probe.returncode, 0, probe.stderr)
                self.assertEqual(probe.stdout, ABI_HASH_LINE + "\n")
                self.assertNotIn("install undiscoverable", probe.stderr)

    def test_positive_show_iface(self) -> None:
        """``--show-iface FILE`` prints the prototype two-line summary
        (the given path plus its byte size), exits 0 with empty
        stderr, and wins over conflicts, capability violations,
        missing sources, and daemon tokens without install
        discovery."""
        proc = _run_cli(self.binary, ["--show-iface", str(self.iface)],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, self._expected_iface(self.iface))
        self.assertEqual(proc.stderr, "")
        for args in (["--show-iface", str(self.iface),
                      "-fjvm", "-fllvm", "T1.hs"],
                     ["--show-iface", str(self.iface),
                      "-fno-code", "-fwasmgc", "T1.hs"],
                     ["-fjvm", "--show-iface", str(self.iface)],
                     ["--show-iface", str(self.iface), "--lsp"],
                     ["--show-iface", str(self.iface)]):
            with self.subTest(args=args):
                probe = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(probe.returncode, 0, probe.stderr)
                self.assertEqual(probe.stdout,
                                 self._expected_iface(self.iface))
                self.assertNotIn("install undiscoverable", probe.stderr)

    def test_positive_show_iface_empty_file_boundary(self) -> None:
        """The empty-file boundary prints ``size: 0 bytes`` and exits
        0: the summary reports the true byte size, never a refusal."""
        proc = _run_cli(self.binary, ["--show-iface", str(self.empty_iface)],
                        self.tmp, self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout,
                         f"iface: {self.empty_iface}\nsize: 0 bytes\n")
        self.assertEqual(proc.stderr, "")

    def test_positive_libdir_flag_rides_to_discovery(self) -> None:
        """Admitted ``-B<dir>`` spellings parse and plan through to
        install discovery (hermetic env: ``install undiscoverable``,
        exit 2 -- never a parse refusal), and conflict/capability
        refusals still fire first through the shared fold."""
        for args in (["-Brel/dir", "T1.hs"],
                     ["-B/abs/dir", "T1.hs"],
                     ["-Brel/dir", "-Bother/dir", "T1.hs"],
                     ["-c", "-Brel/dir", "T1.hs"],
                     ["-Brel/dir", "--frontend", "My.Plugin", "T1.hs"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("install undiscoverable", proc.stderr)
        conflict = _run_cli(self.binary,
                            ["-Brel/dir", "-fjvm", "-fllvm", "T1.hs"],
                            self.tmp, self.env)
        self.assertEqual(conflict.returncode, 2, conflict.stderr)
        self.assertEqual(conflict.stderr.splitlines()[0],
                         "conflicting backends: -fjvm and -fllvm")
        capability = _run_cli(
            self.binary,
            ["-Brel/dir", "-fno-code", "-fwasmgc", "T1.hs"],
            self.tmp, self.env)
        self.assertEqual(capability.returncode, 2, capability.stderr)
        self.assertIn("-fno-code", capability.stderr.splitlines()[0])

    def test_positive_frontend_rides_to_discovery(self) -> None:
        """Admitted ``--frontend NAME`` pairs parse and plan through to
        install discovery (hermetic env: ``install undiscoverable``,
        exit 2 -- never a parse refusal), and conflict refusals still
        fire first through the shared fold."""
        for args in (["--frontend", "My.Plugin", "T1.hs"],
                     ["--frontend", "MyFrontend", "T1.hs"],
                     ["-Brel/dir", "--frontend", "GHC.My.Plugin", "T1.hs"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("install undiscoverable", proc.stderr)
        conflict = _run_cli(
            self.binary,
            ["--frontend", "My.Plugin", "-fjvm", "-fllvm", "T1.hs"],
            self.tmp, self.env)
        self.assertEqual(conflict.returncode, 2, conflict.stderr)
        self.assertEqual(conflict.stderr.splitlines()[0],
                         "conflicting backends: -fjvm and -fllvm")

    def test_positive_probes_deterministic(self) -> None:
        """Repeated and reordered probe invocations print
        byte-identical bytes."""
        for probe in (["--abi-hash"], ["--info"]):
            with self.subTest(probe=probe):
                first = _run_cli(self.binary, probe, self.tmp, self.env)
                second = _run_cli(self.binary, ["-fjvm", *probe],
                                  self.tmp, self.env)
                self.assertEqual(first.returncode, 0, first.stderr)
                self.assertEqual(first.stdout, second.stdout)
        first = _run_cli(self.binary, ["--show-iface", str(self.iface)],
                         self.tmp, self.env)
        second = _run_cli(self.binary, ["-fjvm", "--show-iface",
                                         str(self.iface)],
                          self.tmp, self.env)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(first.stdout, second.stdout)

    # -- negative (-) leg -------------------------------------------------
    def test_negative_probe_equals_shapes_refused(self) -> None:
        """No ``--FLAG=`` spelling is a probe: single and mixed shapes
        refuse at parse time with exit 2 and the unknown-flag
        diagnostic."""
        cases = [
            (["--abi-hash=x"],
             "unknown or incomplete flag: --abi-hash=x"),
            (["--show-iface=x.hi", "T1.hs"],
             "unknown or incomplete flag: --show-iface=x.hi"),
            (["--abi-hash=x", "T1.hs"],
             "unknown or incomplete flag: --abi-hash=x"),
            (["--frontend=My.Plugin", "T1.hs"],
             "unknown or incomplete flag: --frontend=My.Plugin"),
        ]
        for args, hint in cases:
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(hint, proc.stderr)
                self.assertIn("usage:", proc.stderr)

    def test_negative_show_iface_value_refused(self) -> None:
        """A missing, flag-shaped, or blank ``--show-iface`` value
        refuses with the value diagnostic beside the CLI usage, exit
        2 -- the malformed word never reaches the filesystem."""
        for args in (["--show-iface"],
                     ["--show-iface", "--lsp"],
                     ["--show-iface", "-fjvm"],
                     ["--show-iface", ""]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("--show-iface needs one interface file value",
                              proc.stderr)
                self.assertIn("usage:", proc.stderr)
                self.assertEqual(proc.stdout, "")

    def test_negative_show_iface_unreadable_refused(self) -> None:
        """A well-shaped but unreadable ``--show-iface`` file refuses
        with the read diagnostic and no usage text, exit 2 -- exactly
        like the install-undiscoverable refusal."""
        for args in (["--show-iface", "/nonexistent-w167/x.hi"],
                     ["--show-iface", "/nonexistent-w167/x.hi",
                      "-fjvm", "-fllvm", "T1.hs"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("--show-iface refused: cannot read interface file",
                              proc.stderr)
                self.assertNotIn("usage:", proc.stderr)
                self.assertNotIn("usage:", proc.stdout)
                self.assertEqual(proc.stdout, "")

    def test_negative_libdir_shapes_refused(self) -> None:
        """Bare ``-B``, the split ``-B <dir>`` form, flag-led
        payloads, and daemon-token payloads refuse at parse time with
        exit 2 -- never reaching install discovery."""
        cases = [
            (["-B", "T1.hs"],
             "missing value for -B"),
            (["-B", "reldir", "T1.hs"],
             "missing value for -B"),
            (["-B--lsp", "T1.hs"],
             "-B<dir> needs a directory, not a flag"),
            (["-B-fjvm", "T1.hs"],
             "-B<dir> needs a directory, not a flag"),
        ]
        for args, hint in cases:
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(hint, proc.stderr)
                self.assertIn("usage:", proc.stderr)
                self.assertNotIn("install undiscoverable", proc.stderr)

    def test_negative_frontend_shapes_refused(self) -> None:
        """Missing, flag-shaped, invalid, and ``=``-joined
        ``--frontend`` shapes refuse with exit 2 -- never reaching
        install discovery, so no daemon token smuggles into the
        forwarded words in value position. A non-daemon flag in value
        position refuses at parse time with the value diagnostic; a
        daemon token in value position trips the daemon gate first
        (shared daemon usage), which likewise refuses before any
        compilation."""
        cases = [
            (["--frontend"],
             "missing value for --frontend"),
            (["--frontend", "T1.hs"],
             "unsupported --frontend value"),
            (["--frontend", "-fjvm", "T1.hs"],
             "--frontend needs one nonempty module name"),
            (["--frontend", "not-a-module!", "T1.hs"],
             "unsupported --frontend value"),
            (["--frontend=My.Plugin", "T1.hs"],
             "unknown or incomplete flag: --frontend=My.Plugin"),
        ]
        for args, hint in cases:
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(hint, proc.stderr)
                self.assertIn("usage:", proc.stderr)
                self.assertNotIn("install undiscoverable", proc.stderr)
        for args in (["--frontend", "--lsp", "T1.hs"],
                     ["--frontend", "My.Plugin", "--daemon", "T1.hs"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("usage: ghcd", proc.stderr)
                self.assertIn("usage:", proc.stderr)
                self.assertNotIn("install undiscoverable", proc.stderr)

    def test_negative_probes_side_effect_free(self) -> None:
        """Pure probes emit no usage text and never touch install
        discovery (``--show-iface``/``--print-libdir`` file/discovery
        IS the probe, so they are excluded here)."""
        for args in (["--abi-hash"], ["--numeric-version"],
                     ["--supported-extensions"],
                     ["--supported-languages"], ["--info"]):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertNotIn("usage:", proc.stdout)
                self.assertNotIn("usage:", proc.stderr)
                self.assertNotIn("install undiscoverable", proc.stderr)
                self.assertNotIn("install undiscoverable", proc.stdout)
                self.assertEqual(proc.stderr, "")

    def test_negative_every_refusal_exits_two(self) -> None:
        """Every refusal exits exactly 2 (never 0, 1, or a crash):
        value, read, ``--FLAG=``, libdir, frontend, conflict,
        capability, unknown-flag, missing-source, and
        libdir-without-install refusals."""
        for args in (["--show-iface"],
                     ["--show-iface", "--lsp"],
                     ["--show-iface", "/nonexistent-w167/x.hi"],
                     ["--show-iface=x.hi", "T1.hs"],
                     ["--abi-hash=x", "T1.hs"],
                     ["-B", "T1.hs"],
                     ["-B", "reldir", "T1.hs"],
                     ["-B--lsp", "T1.hs"],
                     ["--frontend"],
                     ["--frontend", "T1.hs"],
                     ["--frontend", "--lsp", "T1.hs"],
                     ["--frontend", "not-a-module!", "T1.hs"],
                     ["--frontend=My.Plugin", "T1.hs"],
                     ["--lsp"],
                     ["--daemon"],
                     ["--lsp", "T1.hs"],
                     ["-fno-code", "-fwasmgc", "T1.hs"],
                     ["-fasm", "-fclr", "T1.hs"],
                     ["-Brel/dir", "-fjvm", "-fllvm", "T1.hs"],
                     ["--backend=clr", "T1.hs"],
                     ["-O3", "T1.hs"],
                     ["--numeric-version=x", "T1.hs"],
                     ["--print-libdir"],
                     []):
            with self.subTest(args=args):
                proc = _run_cli(self.binary, args, self.tmp, self.env)
                self.assertEqual(proc.returncode, 2,
                                 f"{args}: stdout={proc.stdout!r} "
                                 f"stderr={proc.stderr[-500:]!r}")


if __name__ == "__main__":
    unittest.main()
