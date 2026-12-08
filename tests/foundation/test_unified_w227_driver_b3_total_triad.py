#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 227 task triad: strict totality + GHC 9.8.4/9.14 compilation audit.

``INV-QUAL-007`` ``+`` / ``-`` / regression triad for
``w227-02-unified-driver-b3-part1`` (unified-ghc-single-binary, Goal 0037,
``INV-QUAL-004``) covering exactly these owned paths::

    native-hs/driver/PerfNativeCliDriverB3Check.hs
    native-hs/driver/PerfNativeDriverBootB3Check.hs
    native-hs/driver/PerfNativeDriverPlanB3Check.hs
    native-hs/driver/PerfNativeDriverPruneB3Check.hs
    native-hs/driver/PerfNativeDriverRemainingB3Check.hs
    native-hs/driver/PerfNativeDriverSubB3Check.hs
    native-hs/driver/PerfNativePruneDiagB3Check.hs
    native-hs/driver/PerfNativeStackageDriverB3Check.hs
    tests/foundation/test_unified_w227_driver_b3_total_triad.py (this file)

* regression: the exact failing-first defects found by this audit --
  (1) real partial ``Prelude`` calls: ``(!!)`` hex-table/corpus indexing
  in ``Cli`` (2 sites), ``Prune`` (2 sites) and ``Remaining`` (2 sites),
  ``last``/``init`` record/suffix probes in ``Cli`` (2 sites) and ``Sub``
  (1 site), and ``last`` receipt-shape probe in ``Boot`` (1 site);
  (2) lazy ``foldl`` accumulators in ``Plan``, ``Remaining`` and ``Sub``,
  now strict qualified ``Data.List.foldl'``. Total replacements:
  ``hexNibble``/``corpusByte`` drop-based indexed helpers,
  ``hasTrailingNewline``/``endsNewline`` and ``unsnoc`` splits.
  A static oracle scan proves it is not vacuous: run over the pinned
  pre-fix oracle bytes (``ORACLE_REV``) it reports exactly the expected
  hit set per file, while the fixed tree is fully clean.
* positive (+): every owned file compiles cleanly under
  ``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``
  on GHC 9.14 and GHC 9.8.4 (``-outputdir``/``-hidir``/``-odir``/``-o``
  all inside ``tempfile.TemporaryDirectory()``); the seven green check
  suites exit 0 with no ``FAIL`` line; the strict helpers are pinned
  present per file.
* negative (-): every exercised refusal shape still fails closed --
  the ``negative-*`` legs pass in all seven green suites; the ``Plan``
  suite output is byte-identical to the pre-fix (``ORACLE_REV``) oracle
  binary, pinning the one pre-existing out-of-scope production stop
  (``gate reuse accepts`` in ``BootNativeGate.checkBootReuse``, which
  this slice may not touch) as unchanged rather than weakened; and no
  build artifacts (``.hi``/``.o``/executables) leak under
  ``native-hs/``.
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
DRIVER = ROOT / "native-hs" / "driver"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

PKGS = [
    "base", "containers", "bytestring", "text",
    "directory", "filepath", "process", "unix", "time",
]

IDIRS = [
    DRIVER,
    DRIVER / "toolchain",
    ROOT / "native-hs" / "jstg",
    ROOT / "native-hs" / "native-cli",
]

OWNED = [
    "PerfNativeCliDriverB3Check.hs",
    "PerfNativeDriverBootB3Check.hs",
    "PerfNativeDriverPlanB3Check.hs",
    "PerfNativeDriverPruneB3Check.hs",
    "PerfNativeDriverRemainingB3Check.hs",
    "PerfNativeDriverSubB3Check.hs",
    "PerfNativePruneDiagB3Check.hs",
    "PerfNativeStackageDriverB3Check.hs",
]

# The seven suites that exit 0 end to end. PlanB3Check stops at a
# pre-existing out-of-scope production leg and is pinned
# differentially against its pinned pre-fix oracle instead.
GREEN = [name for name in OWNED if name != "PerfNativeDriverPlanB3Check.hs"]

#: The w227-02 strict-totality fix commit. The failing-first oracle below
#: scans the bytes at its parent, the last pre-fix revision of every owned
#: file. Pinned by full SHA (task-87240 RCA): reading ``HEAD`` went stale
#: the moment the fix committed, since ``HEAD`` then carried the repaired
#: (clean) bytes and the oracle leg compared the fix against itself.
FIX_REV = "eac3ab683212b1f00429d59af8b59aa3358f1297"
ORACLE_REV = "4e1545207144a64e71efa8709078817627a16d03"

# Per-file pins for the total replacements introduced by this audit.
HELPER_PINS = {
    "PerfNativeCliDriverB3Check.hs": ["hexNibble", "corpusByte",
                                      "hasTrailingNewline", "unsnoc"],
    "PerfNativeDriverBootB3Check.hs": ["endsNewline", "uncons"],
    "PerfNativeDriverPlanB3Check.hs": ["Data.List.foldl'"],
    "PerfNativeDriverPruneB3Check.hs": ["hexNibble"],
    "PerfNativeDriverRemainingB3Check.hs": ["hexNibble", "Data.List.foldl'"],
    "PerfNativeDriverSubB3Check.hs": ["unsnoc", "Data.List.foldl'"],
    "PerfNativePruneDiagB3Check.hs": [],
    "PerfNativeStackageDriverB3Check.hs": [],
}


def _ghcup_ghc(version: str) -> str | None:
    """Locate ``ghc-<version>`` under ``~/.ghcup/bin`` (OSError-guarded)."""
    cand = Path.home() / ".ghcup" / "bin" / f"ghc-{version}"
    try:
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    except OSError:
        return None
    return None


def _store_ghcs(prefix: str) -> list[str]:
    """Locate every ``ghc-<prefix>`` binary under ``/nix/store``."""
    out: list[str] = []
    store = Path("/nix/store")
    try:
        entries = sorted(store.iterdir())
    except OSError:
        return out
    for entry in entries:
        if f"ghc-{prefix}" not in entry.name:
            continue
        cand = entry / "bin" / "ghc"
        try:
            if cand.is_file() and os.access(cand, os.X_OK):
                out.append(str(cand))
        except OSError:
            continue
    return out


def _path_ghc(prefix: str) -> str | None:
    """Locate a ``ghc`` on ``PATH`` whose version starts with ``prefix``."""
    found = shutil.which("ghc")
    if found is None:
        return None
    try:
        proc = subprocess.run(
            [found, "--numeric-version"],
            capture_output=True, text=True, timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.stdout.strip().startswith(prefix):
        return found
    return None


def _candidate_ghcs(prefix: str, exact: str) -> list[str]:
    """Candidate GHC binaries: /nix/store first, then ghcup, then PATH."""
    cands = _store_ghcs(prefix)
    for probe in (_ghcup_ghc(exact), _ghcup_ghc(prefix), _path_ghc(prefix)):
        if probe is not None and probe not in cands:
            cands.append(probe)
    return cands


PROBE_SRC = 'module Main (main) where\nmain :: IO ()\nmain = putStrLn "probe-ok"\n'


def _probe_ok(ghc: str, work: Path) -> bool:
    """Compile, link and run a trivial probe: exercises the full
    driver/assembler/linker path (a ghcup GHC inside ``nix develop``
    fails here because the Xcode ``gcc`` shim cannot run)."""
    src = work / "Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    obj = work / "probe-obj"
    obj.mkdir(parents=True, exist_ok=True)
    out = work / "probe"
    cmd = [ghc, "--make", "-hide-all-packages", "-package", "base",
           str(src), "-outputdir", str(obj),
           "-hidir", str(obj), "-odir", str(obj), "-o", str(out)]
    try:
        proc = subprocess.run(cmd, cwd=ROOT, capture_output=True,
                              text=True, timeout=300)
        if proc.returncode != 0:
            return False
        run = subprocess.run([str(out)], capture_output=True,
                             text=True, timeout=120)
    except (OSError, subprocess.SubprocessError):
        return False
    return run.returncode == 0 and run.stdout.strip() == "probe-ok"


def find_working_ghc(prefix: str, exact: str, work: Path) -> str | None:
    """First candidate GHC that compiles, links and runs the probe."""
    for idx, cand in enumerate(_candidate_ghcs(prefix, exact)):
        probe_dir = work / f"probe-{prefix.replace('.', '')}-{idx}"
        probe_dir.mkdir(parents=True, exist_ok=True)
        if _probe_ok(cand, probe_dir):
            return cand
    return None


def strip_src(src: str) -> str:
    """Remove string literals first, then ``--`` line comments.

    String-first ordering matters: corpus lines such as
    ``"--help"`` contain ``--`` inside quotes, and comment-first
    stripping would unbalance the quotes and corrupt the scan.
    """
    no_strings = re.sub(r'"(?:\\.|[^"\\])*"', '""', src)
    return "\n".join(line.split("--", 1)[0] for line in no_strings.splitlines())


PARTIAL_PATTERNS = [
    (r"\bfromJust\b", "fromJust"),
    (r"!!", "!!"),
    (r"\bhead\b", "head"),
    (r"\btail\b", "tail"),
    (r"\binit\b", "init"),
    (r"\blast\b", "last"),
    (r"\bread\s*::", "read ::"),
    (r"=\s*read\b", "read"),
    (r"\(\s*read\s*\)", "(read)"),
    (r"\bfoldl\b(?!')", "bare foldl"),
    (r"import\s+Data\.List\s*\([^)]*\bfoldl'\b", "bare foldl' import"),
]


def partial_hits(path: Path) -> list[str]:
    code = strip_src(path.read_text(encoding="utf-8"))
    return [name for pat, name in PARTIAL_PATTERNS if re.search(pat, code)]


def oracle_text(name: str) -> str | None:
    """Return the pinned pre-fix (``ORACLE_REV``) bytes of an owned file,
    if readable."""
    try:
        proc = subprocess.run(
            ["git", "-C", str(ROOT), "show",
             f"{ORACLE_REV}:native-hs/driver/{name}"],
            capture_output=True, timeout=120,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.decode("utf-8", "replace")


def oracle_hits(name: str) -> list[str] | None:
    src = oracle_text(name)
    if src is None:
        return None
    code = strip_src(src)
    return [name_ for pat, name_ in PARTIAL_PATTERNS if re.search(pat, code)]


# Exact pre-fix hit sets the oracle must reproduce (proves the scan is
# not vacuous: these are the defects this audit repaired).
EXPECTED_PREFIX_HITS = {
    "PerfNativeCliDriverB3Check.hs": {"!!", "init", "last"},
    "PerfNativeDriverBootB3Check.hs": {"last"},
    "PerfNativeDriverPlanB3Check.hs": {"bare foldl"},
    "PerfNativeDriverPruneB3Check.hs": {"!!"},
    "PerfNativeDriverRemainingB3Check.hs": {"!!", "bare foldl"},
    "PerfNativeDriverSubB3Check.hs": {"init", "last", "bare foldl"},
    "PerfNativePruneDiagB3Check.hs": set(),
    "PerfNativeStackageDriverB3Check.hs": set(),
}


def snapshot_native() -> set[str]:
    return {
        str(p.relative_to(ROOT))
        for p in (ROOT / "native-hs").rglob("*")
        if p.is_file()
    }


class DriverB3TotalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.before = snapshot_native()
        cls._tmp = tempfile.TemporaryDirectory(prefix="w227-driver-b3-triad-")
        cls.tmp = Path(cls._tmp.name)
        probe_work = cls.tmp / "compiler-probes"
        probe_work.mkdir(parents=True, exist_ok=True)
        cls.ghc914 = find_working_ghc("9.14", "9.14.1", probe_work)
        if cls.ghc914 is None:
            raise unittest.SkipTest("no working GHC 9.14 available")
        cls.ghc98 = find_working_ghc("9.8.4", "9.8.4", probe_work)
        cls.compilers = [("9.14", cls.ghc914)]
        if cls.ghc98 is not None:
            cls.compilers.append(("9.8.4", cls.ghc98))
        cls.objdirs: dict[str, Path] = {}
        cls.binaries: dict[tuple[str, str], Path] = {}
        cls.outputs: dict[tuple[str, str], subprocess.CompletedProcess[str]] = {}
        cls.build_errors: list[str] = []
        for label, ghc in cls.compilers:
            obj = cls.tmp / f"obj-{label.replace('.', '')}"
            obj.mkdir(parents=True, exist_ok=True)
            cls.objdirs[label] = obj
            for name in OWNED:
                out = cls.tmp / f"{Path(name).stem}-{label.replace('.', '')}"
                if cls._build(ghc, DRIVER / name, obj, out):
                    cls.binaries[(label, name)] = out
                else:
                    cls.build_errors.append(f"{label}:{name}")
        # Run every 9.14 suite binary once; 9.8.4 gets a Boot smoke run.
        for name in OWNED:
            binary = cls.binaries.get(("9.14", name))
            if binary is not None:
                cls.outputs[("9.14", name)] = cls._run(binary)
        boot98 = cls.binaries.get(("9.8.4", "PerfNativeDriverBootB3Check.hs"))
        cls.boot98_out = cls._run(boot98) if boot98 is not None else None
        # Pinned pre-fix oracle for the Plan suite differential leg.
        cls.plan_oracle = cls._build_plan_oracle()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    @staticmethod
    def _build(ghc: str, src: Path, obj: Path, out: Path) -> bool:
        cmd = [ghc, "--make", *STRICT_FLAGS]
        cmd += ["-threaded", "-rtsopts"]
        cmd += ["-hide-all-packages"]
        for pkg in PKGS:
            cmd += ["-package", pkg]
        for inc in IDIRS:
            cmd += ["-i" + str(inc)]
        cmd += ["-main-is", "Main"]
        cmd += [str(src), "-outputdir", str(obj),
                "-hidir", str(obj), "-odir", str(obj),
                "-o", str(out)]
        try:
            proc = subprocess.run(cmd, cwd=ROOT, capture_output=True,
                                  text=True, timeout=900)
        except (OSError, subprocess.SubprocessError):
            return False
        return proc.returncode == 0

    @staticmethod
    def _run(binary: Path | None):
        if binary is None or not binary.exists():
            return None
        try:
            return subprocess.run([str(binary)], capture_output=True,
                                  text=True, timeout=900)
        except (OSError, subprocess.SubprocessError):
            return None

    @classmethod
    def _build_plan_oracle(cls):
        src = oracle_text("PerfNativeDriverPlanB3Check.hs")
        if src is None:
            return None
        oracle_src = cls.tmp / "PlanHeadOracle.hs"
        oracle_src.write_text(src, encoding="utf-8")
        obj = cls.tmp / "obj-plan-head"
        obj.mkdir(parents=True, exist_ok=True)
        out = cls.tmp / "plan-head-oracle"
        if not cls._build(cls.ghc914, oracle_src, obj, out):
            return None
        return cls._run(out)

    def out(self, name: str):
        proc = self.outputs.get(("9.14", name))
        self.assertIsNotNone(proc, f"9.14 binary missing output: {name}")
        assert proc is not None
        return proc

    # -- regression: exact failing-first defects ---------------------------

    def test_regression_strict_builds_pass(self) -> None:
        self.assertEqual([], self.build_errors)

    def test_regression_no_partials_in_owned_files(self) -> None:
        bad = {n: partial_hits(DRIVER / n) for n in OWNED}
        bad = {n: hits for n, hits in bad.items() if hits}
        self.assertEqual({}, bad)

    def test_regression_oracle_catches_prefix_defects(self) -> None:
        # Failing-first proof: the same scan over the pinned pre-fix
        # oracle bytes reports exactly the repaired defect set per file.
        # The anchor pins ORACLE_REV to the fix commit's parent, so a
        # mistyped SHA fails here instead of scanning the wrong bytes.
        anchor = subprocess.run(
            ["git", "-C", str(ROOT), "rev-parse", f"{FIX_REV}^"],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(anchor.returncode, 0,
                         "fix-commit anchor unresolvable for oracle leg")
        self.assertEqual(anchor.stdout.strip(), ORACLE_REV,
                         "ORACLE_REV is not the fix commit's parent")
        missing = False
        for name, want in EXPECTED_PREFIX_HITS.items():
            got = oracle_hits(name)
            if got is None:
                missing = True
                continue
            self.assertEqual(set(got), want, f"oracle drift: {name}")
        if missing:
            self.skipTest("oracle bytes unavailable for oracle leg")

    def test_regression_plan_output_matches_prefix_oracle(self) -> None:
        # No behavior delta from the totality repair: post-fix output
        # is byte-identical to the pre-fix oracle binary, including
        # the pre-existing out-of-scope production stop.
        self.assertIsNotNone(self.plan_oracle, "oracle binary failed")
        assert self.plan_oracle is not None
        proc = self.out("PerfNativeDriverPlanB3Check.hs")
        self.assertEqual(self.plan_oracle.returncode, proc.returncode)
        self.assertEqual(self.plan_oracle.stdout, proc.stdout)
        self.assertIn("gate reuse accepts", proc.stdout + proc.stderr)

    # -- positive (+): strict builds, suites, helper pins -------------------

    def test_positive_every_owned_file_builds(self) -> None:
        for label, _ in self.compilers:
            for name in OWNED:
                self.assertIn((label, name), self.binaries,
                              f"{label}:{name} did not build")

    def test_positive_ghc98_leg_runs_when_present(self) -> None:
        if self.ghc98 is None:
            self.skipTest("GHC 9.8.4 absent (ghcup/nix/PATH)")
        for name in OWNED:
            self.assertIn(("9.8.4", name), self.binaries,
                          f"9.8.4:{name} did not build")
        self.assertIsNotNone(self.boot98_out)
        assert self.boot98_out is not None
        self.assertEqual(0, self.boot98_out.returncode)
        self.assertIn("PASS negative-empty-renders", self.boot98_out.stdout)

    def test_positive_green_suites_pass(self) -> None:
        for name in GREEN:
            proc = self.out(name)
            self.assertEqual(0, proc.returncode, f"{name}: {proc.stderr[-2000:]}")
            combined = proc.stdout + proc.stderr
            self.assertNotIn("FAIL ", combined, name)
            self.assertNotIn("FAILED", combined, name)

    def test_positive_suite_markers(self) -> None:
        self.assertIn("PASS positive-visits-reduced",
                      self.out("PerfNativeCliDriverB3Check.hs").stdout)
        self.assertIn("PASS positive-byte-identical-render",
                      self.out("PerfNativeDriverBootB3Check.hs").stdout)
        self.assertIn("PASS positive-visits-reduced",
                      self.out("PerfNativeDriverPruneB3Check.hs").stdout)
        self.assertIn("PASS positive-visits-reduced",
                      self.out("PerfNativeDriverRemainingB3Check.hs").stdout)
        self.assertIn("18 checks passed",
                      self.out("PerfNativeDriverSubB3Check.hs").stdout)
        self.assertIn("PASS positive-live-pins",
                      self.out("PerfNativePruneDiagB3Check.hs").stdout)
        self.assertIn("all legs passed",
                      self.out("PerfNativeStackageDriverB3Check.hs").stdout)

    def test_positive_total_helpers_pinned(self) -> None:
        for name, pins in HELPER_PINS.items():
            src = (DRIVER / name).read_text(encoding="utf-8")
            for pin in pins:
                self.assertIn(pin, strip_src(src), f"{name}: {pin}")

    # -- negative (-): refusal shapes still fail closed ---------------------

    def test_negative_cli_refusals(self) -> None:
        stdout = self.out("PerfNativeCliDriverB3Check.hs").stdout
        for leg in ("negative-tsv-refusals", "negative-utf8-refusals",
                    "negative-exit-refusals", "negative-record-refusals"):
            self.assertIn("PASS " + leg, stdout)

    def test_negative_boot_refusals(self) -> None:
        stdout = self.out("PerfNativeDriverBootB3Check.hs").stdout
        for leg in ("negative-dup-refusals", "negative-sha-refusals",
                    "negative-row-refusals", "negative-empty-renders"):
            self.assertIn("PASS " + leg, stdout)

    def test_negative_prune_refusals(self) -> None:
        stdout = self.out("PerfNativeDriverPruneB3Check.hs").stdout
        for leg in ("negative-prunecore-refusals",
                    "negative-transport-refusals"):
            self.assertIn("PASS " + leg, stdout)

    def test_negative_remaining_refusals(self) -> None:
        stdout = self.out("PerfNativeDriverRemainingB3Check.hs").stdout
        for leg in ("negative-admit-unknown", "negative-census-refusals",
                    "negative-cli-refusals"):
            self.assertIn("PASS " + leg, stdout)

    def test_negative_prunediag_refusals(self) -> None:
        stdout = self.out("PerfNativePruneDiagB3Check.hs").stdout
        for leg in ("negative-envelope-refusals", "negative-pin-missing",
                    "negative-argv-refusals", "negative-cap-refusals"):
            self.assertIn("PASS " + leg, stdout)

    def test_zz_no_leaked_artifacts_under_native_hs(self) -> None:
        after = snapshot_native()
        leaked = sorted(set(after) - set(self.before))
        self.assertEqual([], leaked)


if __name__ == "__main__":
    unittest.main()
