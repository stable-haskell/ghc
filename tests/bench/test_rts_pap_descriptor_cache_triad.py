# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for rem-p2-perf-sub2x (general RTS optimization).

Per-FUNCTION cached flat-PAP descriptors: ``Pap.derivedInfo`` pins the
canonical ``name + "/pap"`` descriptor on ``Info.cachedPapDescriptor`` at
first derivation, so every later flat-PAP ``info()`` call and every
undersaturated ``Apply`` step pays one volatile read instead of a string
concatenation plus a descriptor-cache lookup. Zero benchmark-specific
special-casing (no workload, symbol, or constant checks); ``BigNatOps``
is untouched.

+ / - / regression:
  * regression: the cache field/consult exist (source tokens), the new
    PapDescriptorCacheCheck runs green in both modes, and the warmed
    derivation loop allocates ~0 bytes/op on ThreadMXBean (the pre-fix
    path allocates a concatenation String plus backing array per call).
    Fails before the fix (field/consult/mapping absent; budget exceeded).
  * positive (+): every flat shape shares the canonical descriptor,
    undersaturated Apply chains agree lane-for-lane with factory PAPs,
    N-shapes keep stored descriptors, copies carry the cache, and the
    retained Pap apply/metadata checks stay green.
  * negative (-): distinct names never share, null names keep legacy
    "null/pap" behavior, concurrent derivations converge, PAP-kind
    descriptors stay unpolluted.
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
INFO = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Info.java"
PAP = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Pap.java"
BIGNAT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "BigNatOps.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PapDescriptorCacheCheck.java"

CHECK_CLS = "ghcjvm.rts.PapDescriptorCacheCheck"
RETAINED = (
    "ghcjvm.rts.Wave10PapApplyCheck",
    "ghcjvm.rts.Wave10PapMetadataCheck",
    "ghcjvm.rts.Wave11FlatPapCheck",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


# Built once per test-process run: the sources under test do not change
# mid-run, and a lone full-module rebuild costs ~12 min wall under
# shared-host contention (other lanes' javac starves CPU), so per-test
# rebuilds cannot fit a 600 s timeout. Timeout 1800 s per module.
_BUILT = False


def _ensure_built() -> None:
    global _BUILT
    if _BUILT:
        return
    build = REPO / "scripts" / "jvm_module_build_fast.py"
    for module in ("rts", "rts-test"):
        subprocess.run(
            [sys.executable, str(build), module],
            cwd=str(REPO),
            check=True,
            capture_output=True,
            text=True,
            timeout=1800,
        )
    _BUILT = True


def _java_run(check: str, extra_flags: list[str]) -> subprocess.CompletedProcess[str]:
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "rts-test")
    )
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all", *extra_flags,
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


class DescriptorCacheRegression(unittest.TestCase):
    """The cache exists and the warmed derivation loop allocates ~0 bytes/op."""

    def test_cache_field_and_consult_exist(self):
        self.assertIn("volatile Info cachedPapDescriptor;", _read(INFO),
                      "missing cache field on Info")
        self.assertIn("fun.cachedPapDescriptor", _read(PAP),
                      "derivedInfo does not consult the cache")
        self.assertIn("copy.cachedPapDescriptor = this.cachedPapDescriptor;", _read(INFO),
                      "descriptor copies do not carry the cache")

    def test_bignatops_untouched(self):
        # INV-QUAL-006: no benchmark-specific special-casing may leak into
        # BigNatOps; this slice must not touch it at all.
        self.assertNotIn("cachedPapDescriptor", _read(BIGNAT))

    def test_descriptor_cache_check_runs_green(self):
        _ensure_built()
        for flags in ([], ["-Dghcjvm.fastRuntime=true"]):
            with self.subTest(flags=flags):
                proc = _java_run(CHECK_CLS, flags)
                self.assertEqual(proc.returncode, 0,
                                 f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
                self.assertIn("pap-desc-cache-cases ok", proc.stdout)
                self.assertIn("failures=0", proc.stdout)

    def test_allocation_leg_is_near_zero(self):
        _ensure_built()
        proc = _java_run(CHECK_CLS, ["-Dghcjvm.fastRuntime=true"])
        self.assertEqual(proc.returncode, 0)
        self.assertIn("ok desc-cache-alloc-bytes", proc.stdout,
                      f"stdout={proc.stdout[-2000:]}")


class DescriptorCachePositive(unittest.TestCase):
    """Valid inputs keep working: identity, parity, retained checks."""

    def test_flat_and_parity_legs(self):
        _ensure_built()
        proc = _java_run(CHECK_CLS, ["-Dghcjvm.fastRuntime=true"])
        self.assertEqual(proc.returncode, 0)
        for leg in ("desc-cache-identity", "desc-cache-flat-info-identity",
                    "desc-cache-apply-parity", "desc-cache-n-stable",
                    "desc-cache-copy-carries"):
            self.assertIn("ok " + leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_pap_checks_stay_green(self):
        _ensure_built()
        for check in RETAINED:
            for flags in ([], ["-Dghcjvm.fastRuntime=true"]):
                with self.subTest(check=check, flags=flags):
                    proc = _java_run(check, flags)
                    self.assertEqual(proc.returncode, 0,
                                     f"{check} stdout={proc.stdout[-1500:]}"
                                     f"stderr={proc.stderr[-1500:]}")


class DescriptorCacheNegative(unittest.TestCase):
    """Adversarial inputs fail closed: isolation, legacy nulls, races."""

    def test_refusal_legs(self):
        _ensure_built()
        for flags in ([], ["-Dghcjvm.fastRuntime=true"]):
            with self.subTest(flags=flags):
                proc = _java_run(CHECK_CLS, flags)
                self.assertEqual(proc.returncode, 0)
                for leg in ("desc-cache-distinct-names", "desc-cache-null-name",
                            "desc-cache-races-converge", "desc-cache-pap-unpolluted"):
                    self.assertIn("ok " + leg, proc.stdout, f"missing - leg {leg}")

    def test_no_cross_name_sharing_in_source(self):
        # The cache is strictly per-Info (no global name->descriptor memo
        # beside the pre-existing intern table), so a poisoned name cannot
        # leak across function descriptors.
        src = _read(PAP)
        self.assertIn("fun.cachedPapDescriptor", src)
        self.assertNotIn("static Info cachedPapDescriptor", src)
        self.assertNotIn("static java.util.Map", src)


if __name__ == "__main__":
    unittest.main()
