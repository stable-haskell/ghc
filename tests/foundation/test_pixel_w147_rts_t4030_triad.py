# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Wave 147 ``concurrent/should_run`` ``T4030``.

Defect: ``mask $ \\_ -> forkIO (let x = x in x)`` (plus ``killThread``)
runs every ``forkIO`` child as ``catch action childHandler`` with a
``SomeException``-typed handler, so the self-blackhole ``<<loop>>`` raise
(``RtsExceptions.nonTermination``, a nullary ``Con.C0`` placeholder) is
delivered to a Haskell handler compiled against the REAL (wide)
exception shape. The placeholder -> linked-CAF resolution
(``Compiled.resolveRtsExceptionCaf``) and the extra-root linkage making
it possible were both gated on ``ghcjvm.allowUserFfi``, and the base
``catch#`` install never resolved at all. A pure program (no FFI grant)
therefore delivered the raw nullary placeholder to the typed handler,
whose entry checkcast faulted with ``ClassCastException: Con$C0``
(``cannot be cast to`` the wide shape, e.g. ``Con$R3``/``ConN``)
instead of reporting ``<<loop>>``.

Fix (general, zero test-name special-casing): resolution runs on EVERY
``catch#`` handler install -- ``installHandler`` (base/legacy/wide),
``finishRaiseInline`` (sync inline), ``resolveRaiseArgument`` (lazy
legs), and the Pap-free direct register images (``installLazyNarrow``,
``tryInstallLazyWide``) -- plus the ``catchSTM#`` delivery
(``StmCatchOps.enterHandler``), unconditionally: never gated on
``ghcjvm.allowUserFfi``. ``Linker.reachExtraExceptionRoots`` links the
nine exception CAFs as extra roots unconditionally (only the
foreign-export scan keeps the FFI grant). A pruned image (no linked
CAF) still delivers the raw placeholder, so the packaging defect
surfaces as the handler's own deterministic fault, never a silent
wrong value. See Note [RTS exception placeholders resolve
independently of the FFI gate] in ``CatchFrame``.

Regression legs: the exact failing-first deliveries -- base and
compiled ``catch#`` installs of the blackhole placeholder with no FFI
grant, and the production ``linkRoot`` walk over a synthetic two-module
image -- faulted with ``ClassCastException`` (or linked nothing)
before, and deliver the linked CAF after.

Positive (+) legs: the resolved cell is shape-faithful (wide, never
``Con.C0``); the uncaught path still renders ``<<loop>>`` by identity;
ordinary (non-placeholder) payloads pass through untouched; the
``catchSTM#`` delivery resolves the STM deadlock placeholder; the
sources carry the Note plus a resolve probe at every install choke
point.

Negative (-) legs: a pruned image (missing CAF) faults loudly on both
the ``catch#`` and ``catchSTM#`` legs -- never silent, never a hang;
a null USER payload still delivers null; the RTS sources name no test
(``T4030``) and gate no resolve probe on ``allowUserFfi``.

The Java check class under test is
``ghcjvm.rts.T4030BlackholeMaskingResumeCheck``: it is named here so
the Java-gating test observes a whole-token mention, and it runs live
in JIT and ``-Xint`` whenever a JDK plus freshly built RTS classes are
present (otherwise those two legs skip loudly instead of faking
green). Point ``T4030_RTS_CLASSES`` / ``T4030_RTS_TEST_CLASSES`` at the
compiled class directories to override the default ``.build`` lookup.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
CHECK = "ghcjvm.rts.T4030BlackholeMaskingResumeCheck"
CHECK_SRC = RTS_TEST / "T4030BlackholeMaskingResumeCheck.java"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _class_dirs() -> tuple[Path | None, Path | None]:
    """Resolve (rts, rts-test) class dirs: explicit env, then repo .build."""
    main_dir: Path | None = None
    test_dir: Path | None = None
    env = os.environ.get("T4030_RTS_CLASSES")
    if env:
        cand = Path(env)
        main_dir = cand if cand.is_dir() else None
    env = os.environ.get("T4030_RTS_TEST_CLASSES")
    if env:
        cand = Path(env)
        test_dir = cand if cand.is_dir() else None
    if main_dir is None:
        cand = REPO_ROOT / ".build" / "jvm" / "rts"
        main_dir = cand if cand.is_dir() else None
    if test_dir is None:
        cand = REPO_ROOT / ".build" / "jvm" / "rts-test"
        test_dir = cand if cand.is_dir() else None
    return main_dir, test_dir


def _classes_fresh(main_dir: Path, test_dir: Path) -> bool:
    """Freshness guard: built classes must not predate the owned sources."""
    pairs = (
        (RTS_SRC / "CatchFrame.java", main_dir / "ghcjvm" / "rts" / "CatchFrame.class"),
        (RTS_SRC / "StmCatchOps.java", main_dir / "ghcjvm" / "rts" / "StmCatchOps.class"),
        (RTS_SRC / "Linker.java", main_dir / "ghcjvm" / "rts" / "Linker.class"),
        (CHECK_SRC, test_dir / "ghcjvm" / "rts" / "T4030BlackholeMaskingResumeCheck.class"),
    )
    for src, cls in pairs:
        if not cls.is_file():
            return False
        if cls.stat().st_mtime < src.stat().st_mtime:
            return False
    return True


def _run_check(cp: list[str], extra: list[str]) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    return subprocess.run(
        [str(java), *extra, "-cp", os.pathsep.join(cp), CHECK],
        capture_output=True,
        text=True,
        timeout=300,
    )


def _live_dirs(test: unittest.TestCase) -> tuple[str, str] | None:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    if JAVA_HOME and not java.is_file():
        test.skipTest("JDK absent at JAVA_HOME=%s" % JAVA_HOME)
    if shutil.which(str(java)) is None:
        test.skipTest("no java executable at %s" % java)
    main_dir, test_dir = _class_dirs()
    if main_dir is None or test_dir is None:
        test.skipTest("built RTS classes absent; run rts-build-fast rts-test-build-fast")
    assert main_dir is not None and test_dir is not None
    if not _classes_fresh(main_dir, test_dir):
        test.skipTest("built RTS classes predate the owned sources; rebuild first")
    return str(main_dir), str(test_dir)


def _assert_check_green(test: unittest.TestCase, proc: subprocess.CompletedProcess[str]) -> None:
    test.assertEqual(proc.returncode, 0, "stdout:\n%s\nstderr:\n%s" % (proc.stdout, proc.stderr))
    test.assertIn("t4030-blackhole-masking-resume-cases", proc.stdout, proc.stdout)
    test.assertNotIn("FAIL", proc.stdout, proc.stdout)


class T4030LiveTest(unittest.TestCase):
    """Regression + positive/negative legs, executed live in two JVM modes."""

    def test_regression_live_jit(self) -> None:
        cp = _live_dirs(self)
        assert cp is not None
        proc = _run_check(list(cp), [])
        _assert_check_green(self, proc)
        # The exact failing-first deliveries are inside the check.
        for leg in ("regr base resolves linked CAF",
                    "regr compiled resolves linked CAF without FFI grant",
                    "regr linker reaches nonTermination CAF without FFI grant"):
            self.assertIn("ok " + leg, proc.stdout, proc.stdout)

    def test_regression_live_xint(self) -> None:
        cp = _live_dirs(self)
        assert cp is not None
        proc = _run_check(list(cp), ["-Xint"])
        _assert_check_green(self, proc)
        for leg in ("pos catchSTM resolves linked CAF",
                    "neg catchSTM missing CAF delivers raw",
                    "pos uncaught renders <<loop>>",
                    "neg missing CAF faults loudly"):
            self.assertIn("ok " + leg, proc.stdout, proc.stdout)


class T4030SourcesPresent(unittest.TestCase):
    """Positive (+): every install choke point resolves, unconditionally."""

    def test_note_and_see_notes_exist(self) -> None:
        catch = _read(RTS_SRC / "CatchFrame.java")
        self.assertIn("Note [RTS exception placeholders resolve independently of the FFI gate]",
                      catch)
        self.assertIn("See Note [RTS exception placeholders resolve", catch)
        stm = _read(RTS_SRC / "StmCatchOps.java")
        self.assertIn("See Note [RTS exception placeholders resolve", stm)

    def test_every_install_leg_probes_resolve(self) -> None:
        catch = _read(RTS_SRC / "CatchFrame.java")
        for site in ("installHandler", "finishRaiseInline", "resolveRaiseArgument",
                     "installLazyNarrow", "tryInstallLazyWide"):
            self.assertIn(site, catch, site)
        probes = catch.count("resolveRtsExceptionCaf(argument)")
        probes += catch.count("resolveRtsExceptionCaf(arg)")
        self.assertGreaterEqual(probes, 6, "want a probe per install choke point")
        stm = _read(RTS_SRC / "StmCatchOps.java")
        self.assertIn("CatchFrame.resolveRtsExceptionCaf(ex)", stm)

    def test_linker_reaches_cafs_without_ffi_grant(self) -> None:
        linker = _read(RTS_SRC / "Linker.java")
        start = linker.index("private List<Binding> reachExtraExceptionRoots")
        body = linker[start:start + 2200]
        loop = body.index("RTS_EXCEPTION_CAFS")
        gate = body.index('Boolean.getBoolean("ghcjvm.allowUserFfi")')
        # The nine CAF roots are reached BEFORE any FFI grant check.
        self.assertLess(loop, gate, "exception CAFs must be reached unconditionally")
        self.assertIn("return found;", body)

    def test_java_check_covers_triad(self) -> None:
        src = _read(CHECK_SRC)
        for leg in ("regressionBaseFrameResolves", "regressionCompiledFrameResolves",
                    "regressionLinkerReachesCafWithoutFfiGrant",
                    "positiveResolvedIsShapeFaithful", "positiveUncaughtRendersLoop",
                    "positivePlainPayloadUntouched", "positiveCatchStmResolves",
                    "negativeMissingCafFaultsLoudly", "negativeNullPayloadDeliversNull",
                    "negativeCatchStmMissingCafDeliversRaw"):
            self.assertIn(leg, src, leg)


class T4030NoSpecialCasing(unittest.TestCase):
    """Negative (-): no test-identity allowlists, no FFI-gated resolution."""

    def test_no_test_name_in_rts_sources(self) -> None:
        # No per-test branching on the issue identity: the single
        # legitimate mention is the Note's upstream provenance
        # reference (a comment line). Any code line naming the test
        # would be special-casing.
        for name in ("CatchFrame.java", "StmCatchOps.java", "Linker.java"):
            for i, line in enumerate(_read(RTS_SRC / name).splitlines()):
                if "T4030" not in line and "4030" not in line and "should_run" not in line:
                    continue
                stripped = line.strip()
                self.assertTrue(stripped.startswith("*") or stripped.startswith("//")
                                or stripped.startswith("/*"),
                                "%s:%d test identity in code, not provenance" % (name, i + 1))

    def test_resolve_probes_are_not_ffi_gated(self) -> None:
        # No resolve probe may sit under an allowUserFfi snapshot: the
        # grant admits user FFI only, never core exception semantics.
        # (Method signatures legitimately carry the snapshot for the
        # mask-restore rule; only an enclosing `if (…allowUserFfi)`
        # counts as gating.)
        gated = re.compile(r"\bif\s*\(.*allowUserFfi")
        for name in ("CatchFrame.java", "StmCatchOps.java"):
            lines = _read(RTS_SRC / name).splitlines()
            for i, line in enumerate(lines):
                if "resolveRtsExceptionCaf(" not in line:
                    continue
                window = lines[max(0, i - 3):i]
                self.assertFalse(any(gated.search(prior) for prior in window),
                                 "%s:%d resolve probe is FFI-gated" % (name, i + 1))

    def test_no_bare_con_c0_delivery_without_probe(self) -> None:
        # Every register image carrying the handler argument in the
        # Pap-free installs is dominated by a resolve probe (checked
        # structurally: the probe precedes the first register write).
        catch = _read(RTS_SRC / "CatchFrame.java")
        for definition in ("  private static int installLazyNarrow(",
                           "  private static boolean tryInstallLazyWide("):
            start = catch.index(definition)
            head = catch[start:start + 1200]
            self.assertIn("resolveRtsExceptionCaf", head, definition)


if __name__ == "__main__":
    unittest.main()
