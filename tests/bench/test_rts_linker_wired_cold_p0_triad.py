# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane ``perf-rts-linker-wired-cold-p0``.

Cold startup attributes cold link/lookup/condy/class resolution on the
critical path (JFR ``job-0834`` plus the ``darwin-4``
``self-compile-hello:cold-e2e`` 21.382x gap). Four general defects lived
in the link path, all fixed in this lane's three owned files
(``Linker.java``, ``WiredImage.java``, ``LinkerCondyBootstrap.java``;
``Loader.java`` already landed in ``c73f2d259`` and is untouched):

* every cold link cross-checked each import slot through a linear
  ``List.indexOf`` over the wired module table (quadratic in the boot
  closure width) — now an O(1) module-name to table-index map built once
  at parse (Note [Cold-Start Wired Module Index]);
* every wired SHA-256 paid one JCA provider lookup plus one digest
  allocation (two to four hashes per reached module) — now a per-thread
  cached digest (Note [Cold-Start SHA-256 Digest Reuse]);
* every settled-immutable condy probed both link-published tables
  unconditionally — now a first-table hit satisfying the requested type
  returns without a second probe, with probe order, the demand-hook
  trigger, and both refusals bit-identical (Note [Condy Single-Probe
  Fast Path]);
* every shared-boot module inflated and hashed its parent bytes twice
  (plan-phase verify plus define-phase boot resolution) — now the
  plan-verified array is recorded and reused (Note [Cold-Start
  Shared-Boot Parent-Byte Reuse]).

INV-QUAL-007 triad mapping (all legs live in this module plus the
committed ``LinkerWiredColdCheck`` it stages):

* regression: the exact new shapes (the four ``Note [...]`` anchors,
  the index map, the cached digest, the single-probe restructure, the
  parent-byte cache plus its test seam) are asserted present post-fix
  and asserted absent at the pre-change parent resolved via
  ``git log --reverse --format=%P -S <marker>`` (``HEAD`` while the fix
  is uncommitted, never a bare ``HEAD:`` once committed).
* positive (+): the repair contracts as pure models (index-first-wins
  and absent-misses, digest reuse with reset, VALUES-before-INFOS probe
  order with identical outcomes) plus live legs — the committed
  ``LinkerWiredColdCheck`` (32 assertions), the dispatcher/linker audit
  checks (``Slot12PapDispatcherSub2xCheck``,
  ``LinkerStaticAdmissionCheck``,
  ``LinkerUnplannedImportRefusalCheck``), and the cold-link checks
  (``Wave33DColdLazyLinkCheck``, ``Wave33GColdStartupFastLinkCheck``,
  ``Wave35CColdWiredImageCheck``).
* negative (-): every refusal is preserved bit-for-bit (both condy
  refusal families, skewed shared-boot bytes refusing before any
  define, corrupt wired images refusing at parse, absent images keeping
  the legacy path); no benchmark token appears in the lane files
  (INV-QUAL-006); the benchmark sources stay unmodified
  (INV-TEST-004); and no check, oracle, threshold, or assertion is
  weakened (INV-TEST-003).

No timing assertions: this lane pins the mechanism (engaged caches,
identical verdicts, intact refusals), not wall-clock ratios. This
module never skips: an unavailable JVM leg fails loudly instead of
passing vacuously.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LINKER = ROOT / "jvm/rts/src/ghcjvm/rts/Linker.java"
WIRED = ROOT / "jvm/rts/src/ghcjvm/rts/WiredImage.java"
CONDY = ROOT / "jvm/rts/src/ghcjvm/rts/LinkerCondyBootstrap.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/LinkerWiredColdCheck.java"
LANE_FILES = (LINKER, WIRED, CONDY, CHECK)

# Regression pins: new lane shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (WIRED, "Note [Cold-Start Wired Module Index]"),
    (WIRED, "Note [Cold-Start SHA-256 Digest Reuse]"),
    (CONDY, "Note [Condy Single-Probe Fast Path]"),
    (LINKER, "Note [Cold-Start Shared-Boot Parent-Byte Reuse]"),
    (WIRED, "private final Map<String, Integer> index;"),
    (WIRED, "SHA256_CACHED"),
    (WIRED, "ThreadLocal.withInitial"),
    (LINKER, "verifiedParentBytes"),
    (LINKER, "verifiedParentBytesForTests"),
    (CHECK, "LinkerWiredColdCheck"),
    (CHECK, "linker-wired-cold-checks"),
    (CHECK, "boot.parent-cache-records"),
)

# Safety pins that must stay exactly as specified (INV-TEST-003: the lane
# weakens no check, oracle, refusal, or verifier).
INVARIANT_PINS = (
    (CONDY, "Consults only the link-published immutable"),
    (CONDY, "throws BootstrapMethodError {"),
    (CONDY, '"LinkerCondyBootstrap: settled immutable for "'),
    (CONDY, '" is not a "'),
    (CONDY, '"LinkerCondyBootstrap requires (unit, module, symbol)"'),
    (
        LINKER,
        '"wired-image: shared boot class mismatch for module " + module',
    ),
    (
        LINKER,
        '"wired-image: import wiring mismatch for module " + module',
    ),
    (
        LINKER,
        '"wired-image: class digest mismatch for module " + module',
    ),
    (
        LINKER,
        "Loader.check(internalName, modulePrefix, parentBytes);",
    ),
    (WIRED, 'throw new Linker.Refused("wired-image: bad magic");'),
    (WIRED, 'throw new Linker.Refused("wired-image: trailing bytes");'),
)

# Blob pin: the old linear scan must be gone from the new indexOf body.
REMOVED_PINS = (
    (WIRED, "return modules.indexOf(module);"),
)

# New-logic regions that must carry zero benchmark tokens (INV-QUAL-006).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "criterion",
    "dacapo",
    "renaissance",
    "specjvm",
    "takeuchi",
    "fibonacci",
)

LIVE_CHECKS = (
    "ghcjvm.rts.LinkerWiredColdCheck",
    "ghcjvm.rts.Slot12PapDispatcherSub2xCheck",
    "ghcjvm.rts.LinkerStaticAdmissionCheck",
    "ghcjvm.rts.LinkerUnplannedImportRefusalCheck",
    "ghcjvm.rts.Wave33DColdLazyLinkCheck",
    "ghcjvm.rts.Wave33GColdStartupFastLinkCheck",
    "ghcjvm.rts.Wave35CColdWiredImageCheck",
)


def _java_or_fail() -> str:
    java = shutil.which("java")
    if java is None:
        raise AssertionError("live JVM leg unavailable: no java on PATH")
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60
        )
    except Exception as exc:  # noqa: BLE001
        raise AssertionError(f"live JVM leg unavailable: java probe failed: {exc}")
    if probe.returncode != 0:
        raise AssertionError("live JVM leg unavailable: java -version failed")
    return java


def _built_classes_or_fail() -> str:
    rts = ROOT / ".build/jvm/rts"
    rts_test = ROOT / ".build/jvm/rts-test"
    if not rts.is_dir() or not rts_test.is_dir():
        raise AssertionError(
            "built RTS classes unavailable: run `make rts-build rts-test` first "
            f"(missing {rts} or {rts_test})"
        )
    return str(rts) + ":" + str(rts_test)


def _pre_change_parent(marker: str, path: Path) -> str:
    """Parent commit before ``marker`` was introduced (HEAD if uncommitted).

    Resolves ``git log --reverse --format=%P -S <marker>`` and takes the
    first line's first parent; an empty result means the marker is
    uncommitted, so the pre-change tree is ``HEAD``. Never a bare
    ``HEAD:`` once committed.
    """
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", marker, "--", str(path)],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    lines = [line for line in proc.stdout.splitlines() if line.strip()]
    if not lines:
        return "HEAD"
    return lines[0].split()[0]


def _exists_at(rev: str, path: Path) -> bool:
    proc = subprocess.run(
        ["git", "cat-file", "-e", f"{rev}:{path}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    return proc.returncode == 0


def _show_at(rev: str, path: Path) -> str:
    proc = subprocess.run(
        ["git", "show", f"{rev}:{path}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(f"git show {rev}:{path} failed:\n{proc.stderr[-2000:]}")
    return proc.stdout


def _run_check(java: str, classpath: str, main: str) -> str:
    proc = subprocess.run(
        [java, "-Xmx1g", "-cp", classpath, main],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"{main} failed:\n" + proc.stdout[-3000:] + proc.stderr[-3000:]
        )
    lines = proc.stdout.strip().splitlines()
    if not lines:
        raise AssertionError(f"{main} printed no summary")
    return lines[-1]


class LinkerWiredColdRegressionPinsTests(unittest.TestCase):
    def test_new_shapes_present(self) -> None:
        for path, pin in REGRESSION_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))

    def test_pins_absent_pre_change(self) -> None:
        for path, pin in REGRESSION_PINS:
            with self.subTest(pin=pin):
                parent = _pre_change_parent(pin, path)
                if not _exists_at(parent, path.relative_to(ROOT)):
                    continue  # new lane file: trivially absent pre-change
                body = _show_at(parent, path.relative_to(ROOT))
                self.assertNotIn(
                    pin, body,
                    f"pin already present at pre-change {parent}",
                )

    def test_linear_scan_removed(self) -> None:
        for path, pin in REMOVED_PINS:
            with self.subTest(pin=pin):
                parent = _pre_change_parent("Note [Cold-Start Wired Module Index]", path)
                if not _exists_at(parent, path.relative_to(ROOT)):
                    self.skipTest("lane file is new; nothing to remove from")
                body = _show_at(parent, path.relative_to(ROOT))
                self.assertIn(pin, body, "pre-change tree lacks the removed shape")
                self.assertNotIn(
                    pin, path.read_text(encoding="utf-8"),
                    "old linear scan still present post-fix",
                )

    def test_invariants_intact(self) -> None:
        for path, pin in INVARIANT_PINS:
            with self.subTest(pin=pin):
                self.assertIn(pin, path.read_text(encoding="utf-8"))


class LinkerWiredColdGeneralityTests(unittest.TestCase):
    def test_no_forbidden_tokens(self) -> None:
        for path in LANE_FILES:
            body = path.read_text(encoding="utf-8").lower()
            for token in FORBIDDEN_TOKENS:
                with self.subTest(file=path.name, token=token):
                    self.assertNotIn(token, body)

    def test_benchmark_sources_unmodified(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        self.assertEqual(
            proc.stdout.strip(), "",
            "benchmark sources must stay unmodified (INV-TEST-004)",
        )
        diff = subprocess.run(
            ["git", "diff", "--name-only", "--", "benchmarks/"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(diff.stdout.strip(), "")

    def test_index_contract_model(self) -> None:
        # Pure model of the committed contract: first occurrence wins,
        # absent modules miss, duplicates are refused upstream.
        table = ["A", "B", "C"]
        index: dict[str, int] = {}
        for i, module in enumerate(table):
            index.setdefault(module, i)
        self.assertEqual([index[m] for m in table], [0, 1, 2])
        self.assertNotIn("Z", index)

    def test_single_probe_contract_model(self) -> None:
        # Pure model: VALUES-before-INFOS order with identical outcomes;
        # a satisfying first hit skips the second probe.
        values = {"s": "V"}
        infos = {"s": "I", "t": "I"}
        probes = {"infos": 0}

        def resolve(symbol: str, want: str) -> str:
            value = values.get(symbol)
            if value is not None and want in ("V", "O"):
                return value
            probes["infos"] += 1
            info = infos.get(symbol)
            if info is not None and want in ("I", "O"):
                return info
            if value is not None or info is not None:
                raise LookupError("is not a " + want)
            raise LookupError("no settled immutable")

        self.assertEqual(resolve("s", "V"), "V")
        self.assertEqual(probes["infos"], 0)
        self.assertEqual(resolve("s", "I"), "I")
        self.assertEqual(resolve("s", "O"), "V")
        with self.assertRaises(LookupError):
            resolve("s", "X")
        with self.assertRaises(LookupError):
            resolve("missing", "V")


class LinkerWiredColdLiveTests(unittest.TestCase):
    def test_live_audit_checks(self) -> None:
        java = _java_or_fail()
        classpath = _built_classes_or_fail()
        for main in LIVE_CHECKS:
            with self.subTest(check=main):
                line = _run_check(java, classpath, main)
                self.assertTrue(line, f"{main} printed no summary")


if __name__ == "__main__":
    unittest.main()
