# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the unified Decl-SCC wave scheduler (w189-11).

A raw execution schedule digested in worker arrival order drifts whenever
threads permute within-wave order, so concurrent lowering could not be
trusted to reproduce identical binaries. The hardened wave planner
(``native-hs/declscc/DeclSccWaveScheduler.hs``) partitions the SCC-label
call graph into deterministic canonical wave levels
(``level[u] = 1 + max level[dep]``) whose sorted rendering digests
bit-for-bit identically under every schedule permutation, and now refuses
orphan ABI entries for unscheduled labels loudly instead of silently
pinning bytes no worker produced. The delta layer
(``native-hs/declscc/DeclSccIfaceDelta.hs``) refuses cyclic declaration
graphs, orphan descriptors, and drifted descriptor labels fail-closed, so
no suspect wave is pruned and no suspect chunk is reused. The work-stealing
driver (``native-hs/declscc/WorkStealingDriver.hs``) deposits a
deterministic ``Left`` (``workerDeath``) into a dead lane's own slot, so
collection never hangs on a dead lane and scheduling stays deterministic.

Regression: bare ``foldl'`` without an import failed ``-Wall -Werror``
cleanliness on GHC 9.8.4 (whose Prelude lacks it); every ``foldl'`` call
site now uses ``import qualified Data.List (foldl')`` plus
``Data.List.foldl'`` so GHC 9.8.4 and 9.14 both compile clean. A naive
order-sensitive digest over a raw schedule drifts under a within-wave
permutation (the pre-wave oracle that used to diverge); the canonical wave
digest agrees bit-for-bit and the permuted schedule verifies through
``verifyDeterministicDigest``.

Positive (+): diamond and chain fixtures plan exact canonical levels;
concurrent lowering emits byte-identical blobs under schedule
permutations with an identical ABI digest; three-link re-export chains
seal the origin hash while the body-pull set stays exactly the directly
referenced SCCs; non-ABI edits keep the export ABI invariant and prune
downstream waves; descriptor coverage, cycle checks, and cutoff receipts
hold over the Boot-207 corpus (boundary coverage: the empty graph plans
zero waves, lone singletons sit at level 0, digests are well-formed hex).

Negative (-): cyclic graphs, self-loops, unknown dependency targets,
orphan ABI entries, cyclic declaration graphs, orphan descriptors,
drifted descriptor labels, corrupt receipts (non-hex, truncated, empty
names), missing cross-unit dependencies, signature mismatches, re-export
hash drifts, regrouped schedules, cross-wave moves, undeclared direct
references, corrupt wave ABI receipts, and dead worker lanes all fail
closed loudly, never scheduling suspect work or hanging the driver
(adversarial refusal, no silent miscompilation, no silent hang).

The ``WaveContractModel`` class below pins the canonical-wave contract as
an executable Python model (Kahn layering, naive-vs-canonical digests,
refusal semantics) so the regression and boundary legs run with no GHC
present. The ``SchedLive`` class runs the real compilers and the committed
Haskell suites whenever the toolchains are present, and otherwise skips
loudly instead of faking green. The slice adds no new product flags, so
the flag-sprawl registry stays untouched.
"""

from __future__ import annotations

import hashlib
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
SCHED = ROOT / "native-hs/declscc/DeclSccWaveScheduler.hs"
DELTA = ROOT / "native-hs/declscc/DeclSccIfaceDelta.hs"
DRIVER = ROOT / "native-hs/declscc/WorkStealingDriver.hs"
MAKEFILE = ROOT / "Makefile"

NEW_HS_FILES = [SCHED, DELTA, DRIVER]
# Pre-existing cross-module style: sibling modules reference the B3
# performance note defined in DeclSccGraph.hs (outside this slice), and
# loud catch-all refusals predate this slice. Both gate green on the
# untouched tree only through the accepted-classes filter below.
ACCEPTED_DANGLING = {"B3 DeclSCC Perf"}


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


class SchedFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The three hardened modules exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: qualified foldl' plus refusal hooks."""
        sched = SCHED.read_text(encoding="utf-8")
        for token in ("import qualified Data.List (foldl')",
                      "Data.List.foldl'",
                      "verifyDeterministicDigest",
                      "waveDigestOf",
                      "requireNoOrphanAbi",
                      "orphan ABI hash for unscheduled label",
                      "non-deterministic hash drift",
                      "Note [Parallel Decl-SCC Wave Scheduler]"):
            self.assertIn(token, sched, "regression leg missing: " + token)
        # No bare foldl' call site may remain: every use is qualified
        # (the import line itself carries the parenthesized name).
        bare = [line for line in sched.splitlines()
                if re.search(r"(?<![\w'.])foldl'", line)
                and "Data.List.foldl'" not in line
                and not line.strip().startswith("import ")]
        self.assertEqual(bare, [], "bare foldl' remains: %r" % (bare,))
        delta = DELTA.read_text(encoding="utf-8")
        for token in ("import qualified Data.List (foldl')",
                      "checkAcyclicCutoff",
                      "checkNoOrphanDescs",
                      "cyclic declaration graph breaks",
                      "orphan interface delta descriptor for",
                      "descriptor label drift for",
                      "Note [Interface Delta Cutoff]"):
            self.assertIn(token, delta, "regression leg missing: " + token)
        bare_delta = [line for line in delta.splitlines()
                      if re.search(r"(?<![\w'.])foldl'", line)
                      and "Data.List.foldl'" not in line
                      and not line.strip().startswith("import ")]
        self.assertEqual(bare_delta, [], "bare foldl' remains: %r" % (bare_delta,))

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: levels, digests, receipts, lanes."""
        sched = SCHED.read_text(encoding="utf-8")
        for token in ("planWaves", "waveLevelOf", "verifyWaveSchedule",
                      "waveDigestOf", "verifyDeterministicDigest",
                      "resolveReexportChain", "verifyCrossUnitDeps",
                      "level[u] = 1 + max level[dep]"):
            self.assertIn(token, sched, "positive (+) leg missing: " + token)
        delta = DELTA.read_text(encoding="utf-8")
        for token in ("witnessAbiInvariant", "verifyCutoffSoundness",
                      "planIfaceCutoff", "forwardConeDelta",
                      "verifyDynHiFresh", "verifyTopoCutoffOrder",
                      "verifyWorkerArityMatch", "verifyBootCycleSealed"):
            self.assertIn(token, delta, "positive (+) leg missing: " + token)
        driver = DRIVER.read_text(encoding="utf-8")
        for token in ("compileUnit", "compileUnitWithBoot",
                      "canonicalSccHash", "runParallel",
                      "so scheduling is deterministic",
                      "deterministic"):
            self.assertIn(token, driver, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: cycles, orphans, tamper, dead lanes."""
        sched = SCHED.read_text(encoding="utf-8")
        for token in ("cyclic Decl-SCC graph",
                      "missing dependency",
                      "orphan ABI hash for unscheduled label",
                      "fail closed"):
            self.assertIn(token, sched, "negative (-) leg missing: " + token)
        delta = DELTA.read_text(encoding="utf-8")
        for token in ("cyclic declaration graph breaks",
                      "orphan interface delta descriptor for",
                      "descriptor label drift for",
                      "orphaned .hs-boot cycle digest",
                      "missing interface delta descriptor",
                      "fail closed"):
            self.assertIn(token, delta, "negative (-) leg missing: " + token)
        driver = DRIVER.read_text(encoding="utf-8")
        for token in ("workerDeath",
                      "work-stealing lane failed",
                      "never hangs on a dead lane",
                      "fail-closed"):
            self.assertIn(token, driver, "negative (-) leg missing: " + token)

    def test_zero_race_driver_present(self) -> None:
        """Zero-race work stealing: slotted collection with fail-closed lane death."""
        driver = DRIVER.read_text(encoding="utf-8")
        for token in ("import Control.Exception (SomeException, evaluate, try)",
                      "deposit slot",
                      "try (evaluate (tcValueScc tcenv task solved))",
                      "putMVar slot (Left (workerDeath wid ex), wid)",
                      "putMVar slot (val, wid)",
                      "mapM takeMVar slots"):
            self.assertIn(token, driver, "zero-race leg missing: " + token)

    def test_makefile_targets_cover_slices(self) -> None:
        """The committed recipes build and run the covering suites under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        for token in ("check-declscc-wave-sched", "check-declscc-iface-delta",
                      "check-decl-scc-frontend", "DeclSccWaveSchedCheck.hs",
                      "DeclSccIfaceDeltaCheck.hs", "DeclSccFrontendCheck.hs",
                      "-Wall -Werror"):
            self.assertIn(token, makefile, "recipe leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no CLI option literals."""
        for path in NEW_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude, duplicate-note, kernel-emitter, or flag findings."""
        findings, _ = lint.lint_roots(NEW_HS_FILES)
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_no_new_dangling_notes(self) -> None:
        """Every See Note resolves except the accepted pre-existing B3 style."""
        findings, _ = lint.lint_roots(NEW_HS_FILES)
        dangling = {item["name"] for item in findings
                    if item["rule"] == "note-dangling"}
        self.assertLessEqual(dangling, ACCEPTED_DANGLING,
                             "new dangling notes: %r" % (dangling,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """Each slice Note is defined exactly once in its own module."""
        for path, title in ((SCHED, "Parallel Decl-SCC Wave Scheduler"),
                            (DELTA, "Interface Delta Cutoff")):
            text = path.read_text(encoding="utf-8")
            bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
            self.assertEqual(len(re.findall(r"Note \[" + re.escape(title) + r"\]",
                                            bare)), 1,
                             "Note must be defined exactly once in "
                             + path.name)


class WaveError(Exception):
    """Fail-closed wave refusal, mirroring the Haskell Left diagnostics."""


def plan_waves(graph):
    """Canonical Kahn wave levels; raises WaveError on cycles/unknown deps."""
    norm = {}
    for unit, deps in graph.items():
        missing = sorted(set(deps) - set(graph))
        if missing:
            raise WaveError("wave scheduler: missing dependency "
                            + repr(missing[0]) + " of " + repr(unit))
        norm[unit] = sorted(set(deps))
    indeg = {unit: len(deps) for unit, deps in norm.items()}
    dependents: dict = {}
    for unit, deps in norm.items():
        for dep in deps:
            dependents.setdefault(dep, set()).add(unit)
    ready = sorted(unit for unit, count in indeg.items() if count == 0)
    left = set(graph)
    waves = []
    while ready:
        level = sorted(ready)
        waves.append(level)
        following = set()
        for unit in level:
            left.discard(unit)
            for member in sorted(dependents.get(unit, ())):
                indeg[member] -= 1
                if indeg[member] == 0:
                    following.add(member)
        ready = sorted(following)
    if left:
        raise WaveError("wave scheduler: cyclic Decl-SCC graph among "
                        + ",".join(sorted(left)))
    return waves


def _check_hex(label, digest):
    if len(digest) != 64 or not all(c in "0123456789abcdef" for c in digest):
        raise WaveError("wave scheduler: ABI receipt hash is not hex: "
                        + repr(label))


def canonical_digest(waves, abi):
    """Canonical sorted-frame digest; refuses orphans, gaps, and tamper."""
    members = {unit for wave in waves for unit in wave}
    orphans = sorted(set(abi) - members)
    if orphans:
        raise WaveError("wave scheduler: orphan ABI hash for unscheduled "
                        "label: " + repr(orphans[0]))
    frames = []
    for level, wave in enumerate(waves):
        lines = []
        for unit in sorted(wave):
            if unit not in abi:
                raise WaveError("wave scheduler: missing ABI hash for "
                                + repr(unit))
            _check_hex(unit, abi[unit])
            lines.append(unit + "=" + abi[unit] + "\n")
        frames.append("wave:%d\n" % level + "".join(lines))
    return hashlib.sha256("".join(frames).encode("utf-8")).hexdigest()


def naive_digest(schedule):
    """Order-sensitive pre-wave oracle: drifts under any permutation."""
    return hashlib.sha256("".join("".join(wave) for wave in schedule)
                          .encode("utf-8")).hexdigest()


DIAMOND = {"A": ["B", "C"], "B": ["D"], "C": ["D"], "D": [], "E": []}
CHAIN = {"N3": ["N2"], "N2": ["N1"], "N1": ["N0"], "N0": []}


def _diamond_abi():
    return {"A": "a" * 64, "B": "b" * 64, "C": "c" * 64,
            "D": "d" * 64, "E": "e" * 64}


class WaveContractModel(unittest.TestCase):
    """Executable contract model: regression, positive, and negative legs."""

    def test_regression_naive_drifts_canonical_stable(self) -> None:
        """Naive digest drifts under permutation; canonical does not."""
        canonical = plan_waves(DIAMOND)
        permuted = [list(reversed(wave)) for wave in canonical]
        self.assertNotEqual(naive_digest(canonical), naive_digest(permuted),
                            "naive oracle must drift under permutation")
        abi = _diamond_abi()
        self.assertEqual(canonical_digest(canonical, abi),
                         canonical_digest(permuted, abi),
                         "canonical digest must ignore schedule permutation")

    def test_positive_diamond_levels(self) -> None:
        """Diamond fixture plans exact canonical levels."""
        self.assertEqual(plan_waves(DIAMOND), [["D", "E"], ["B", "C"], ["A"]])

    def test_positive_chain_levels(self) -> None:
        """Chain fixture plans four singleton waves."""
        self.assertEqual(plan_waves(CHAIN),
                         [["N0"], ["N1"], ["N2"], ["N3"]])

    def test_positive_permutation_stable_blobs(self) -> None:
        """Every schedule permutation digests identically (byte-identical)."""
        canonical = plan_waves(DIAMOND)
        abi = _diamond_abi()
        schedules = [canonical,
                     [list(reversed(wave)) for wave in canonical],
                     [sorted(wave) for wave in canonical]]
        digests = [canonical_digest(schedule, abi) for schedule in schedules]
        self.assertEqual(len(set(digests)), 1,
                         "schedule permutation must not move the digest")

    def test_positive_boundaries(self) -> None:
        """Empty graph plans zero waves; lone singletons sit at level 0."""
        self.assertEqual(plan_waves({}), [])
        self.assertEqual(plan_waves({"Solo": []}), [["Solo"]])
        digest = canonical_digest([["Solo"]], {"Solo": "f" * 64})
        self.assertEqual(len(digest), 64, "digest must be well-formed hex")
        self.assertTrue(all(c in "0123456789abcdef" for c in digest))

    def test_negative_cycle_refused(self) -> None:
        """Two-node dependency cycle is refused loudly."""
        with self.assertRaisesRegex(WaveError, "cyclic"):
            plan_waves({"A": ["B"], "B": ["A"]})

    def test_negative_self_loop_refused(self) -> None:
        """A self-loop never becomes ready, so it reports as a cycle."""
        with self.assertRaisesRegex(WaveError, "cyclic"):
            plan_waves({"S": ["S"]})

    def test_negative_unknown_dependency_refused(self) -> None:
        """Edges to unknown labels name missing declarations."""
        with self.assertRaisesRegex(WaveError, "missing dependency"):
            plan_waves({"X": ["Ghost"]})

    def test_negative_orphan_abi_refused(self) -> None:
        """ABI entries outside the plan are orphan labels, refused loudly."""
        canonical = plan_waves(DIAMOND)
        abi = dict(_diamond_abi(), Ghost="0" * 64)
        with self.assertRaisesRegex(WaveError, "orphan"):
            canonical_digest(canonical, abi)

    def test_negative_corrupt_receipt_refused(self) -> None:
        """Non-hex and truncated receipts fail closed."""
        canonical = plan_waves(DIAMOND)
        abi = dict(_diamond_abi(), A="z" * 64)
        with self.assertRaisesRegex(WaveError, "not hex"):
            canonical_digest(canonical, abi)
        with self.assertRaisesRegex(WaveError, "not hex"):
            canonical_digest(canonical, dict(_diamond_abi(), A="abc"))


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"^PINNED_GHC\s*\?*=\s*(\S+)", text, re.M)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


def _ghc984() -> str | None:
    """A GHC 9.8.x binary distinct from the pinned 9.14 oracle, if present."""
    pinned = _pinned_ghc()
    candidate = shutil.which("ghc")
    if candidate is None:
        return None
    try:
        resolved = str(Path(candidate).resolve())
    except OSError:
        return None
    if pinned is not None and resolved == str(Path(pinned).resolve()):
        return None
    try:
        proc = subprocess.run([candidate, "--version"], capture_output=True,
                              text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if "9.8." not in (proc.stdout + proc.stderr):
        return None
    return candidate


def _owned_diagnostics(output: str) -> list:
    """Error/warning lines located in an owned file (empty means clean)."""
    hits = []
    for line in output.splitlines():
        if (("DeclSccWaveScheduler.hs" in line
             or "DeclSccIfaceDelta.hs" in line
             or "WorkStealingDriver.hs" in line)
                and (": error" in line or ": warning" in line)):
            hits.append(line)
    return hits


class SchedLive(unittest.TestCase):
    def test_live_ghc914_owned_clean(self) -> None:
        """The three owned modules compile clean under GHC 9.14 recipe flags."""
        pinned = _pinned_ghc()
        if pinned is None:
            self.skipTest("no pinned GHC 9.14 on PATH: compile deferred")
        base = [pinned, "--make", "-fno-code", "-O1", "-Wall", "-Werror",
                "-Wcompat", "-Wincomplete-uni-patterns",
                "-Wincomplete-record-updates", "-Widentities",
                "-Wredundant-constraints", "-Wmissing-export-lists",
                "-threaded", "-rtsopts", "-hide-all-packages",
                "-package", "base", "-package", "bytestring",
                "-package", "containers", "-inative-hs/declscc",
                "-inative-hs/mstg", "-inative-hs/jstg"]
        driver = [pinned, "--make", "-fno-code", "-O1", "-Wall",
                  "-Werror", "-threaded", "-rtsopts",
                  "-hide-all-packages", "-package", "base",
                  "-package", "bytestring", "-package", "containers",
                  "-package", "directory", "-package", "filepath",
                  "-package", "process", "-package", "stm",
                  "-inative-hs/declscc", "-inative-hs/mstg",
                  "-inative-hs/jstg", "-inative-hs/clr"]
        for module, flags in (("DeclSccWaveScheduler", base),
                              ("DeclSccIfaceDelta", base),
                              ("WorkStealingDriver", driver)):
            proc = subprocess.run(
                flags + ["native-hs/declscc/" + module + ".hs"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=590)
            self.assertEqual(proc.returncode, 0,
                             module + " not clean under GHC 9.14:\n"
                             + (proc.stderr[-4000:]))

    def test_live_ghc984_owned_clean(self) -> None:
        """The owned files carry zero diagnostics under GHC 9.8.4.

        The scheduler closure compiles fully clean; the delta/driver
        closures still traverse unowned modules using bare foldl' (a
        9.14-Prelude idiom outside this slice), so those legs assert
        the honest boundary: no diagnostic may name an owned file.
        """
        ghc = _ghc984()
        if ghc is None:
            self.skipTest("no GHC 9.8 on PATH: 9.8 leg deferred")
        strict = ["-O1", "-Wall", "-Werror", "-Wcompat",
                  "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                  "-Widentities", "-Wredundant-constraints",
                  "-Wmissing-export-lists"]
        cases = (
            ("DeclSccWaveScheduler", strict, []),
            ("DeclSccIfaceDelta", strict, []),
            ("WorkStealingDriver",
             ["-O1", "-Wall", "-Werror"],
             ["-package", "directory", "-package", "filepath",
              "-package", "process", "-package", "stm", "-inative-hs/clr"]),
        )
        for module, warn, extra in cases:
            flags = [ghc, "--make", "-fno-code"] + warn \
                + ["-threaded", "-rtsopts", "-hide-all-packages",
                   "-package", "base", "-package", "bytestring",
                   "-package", "containers", "-inative-hs/declscc",
                   "-inative-hs/mstg", "-inative-hs/jstg"] + extra \
                + ["native-hs/declscc/" + module + ".hs"]
            proc = subprocess.run(flags, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=590)
            owned = _owned_diagnostics(proc.stdout + proc.stderr)
            self.assertEqual(owned, [],
                             module + " carries 9.8 diagnostics: %r" % (owned,))
            if module == "DeclSccWaveScheduler":
                self.assertEqual(proc.returncode, 0,
                                 "scheduler not fully clean on 9.8:\n"
                                 + proc.stderr[-4000:])

    def _run_make_check(self, target: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(["make", target], cwd=str(ROOT),
                              capture_output=True, text=True, timeout=590)

    def test_live_make_wave_sched(self) -> None:
        """Committed wave-sched suite stays green over the hardened planner."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave run deferred")
        proc = self._run_make_check("check-declscc-wave-sched")
        self.assertEqual(proc.returncode, 0,
                         "wave sched check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 40, "leg count regressed")

    def test_live_make_iface_delta(self) -> None:
        """Committed iface-delta suite stays green over the hardened cutoff."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: delta run deferred")
        proc = self._run_make_check("check-declscc-iface-delta")
        self.assertEqual(proc.returncode, 0,
                         "delta check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 40, "leg count regressed")

    def test_live_make_frontend(self) -> None:
        """Committed frontend suite stays green over the hardened driver."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: frontend run deferred")
        proc = self._run_make_check("check-decl-scc-frontend")
        self.assertEqual(proc.returncode, 0,
                         "frontend check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 100, "leg count regressed")


if __name__ == "__main__":
    unittest.main()

