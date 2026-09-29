# SPDX-License-Identifier: Apache-2.0
"""CAF-XMOD: a CAF used from another module resolves to the owner's cell.

Bug: a cross-module CAF reference linked, then faulted `ENTER of
non-closure: null` at -O0 and -O1. The importer's manifest carries a
`{"kind": "caf"}` static the linker left null, the generated `<init>` fills
only its own CAFs, and the owner is never planned (`"imports": []`).

Failing-first reproducers (preserved operator probes; bodies byte-identical,
see fixtures/caf-xmod/README.md): p1 (PA owns `table`, PB.entry uses it) and
p5 (D owns `k`, E.entry uses it). Both fault on the base commit at both
levels; p5control (single-module D2) runs on base too and stays green.

Adjacent cases: chain (CAF two modules away, import edge mixed with the CAF
edge), shared (owner uses the CAF locally and remotely; both slots must alias
the one registry cell), unreached (negative: a CAF no reachable binding uses
must stay unresolved -- no registry cell -- while the program links and runs).

CX-2 share probe (from the CAF-XMOD review): O owns a NOINLINE CAF cell
holding a fresh MutVar, never referenced by O; A.bumpA and B.bumpB each add n
to it. X.entry imports A then B and computes a*1000+b; Y.entry imports B
then A (manifest order too) and computes b*1000+a. Both print 7014 on a
shared cell and would print 7007 on two cells, so the value observes
at-most-once evaluation across importers in both link orders.

Native differential: every case runs `Main.hs` (oracle-only) under the pinned
oracle GHC 9.14 at -O0 and -O1; EXPECTED-*.out files hold the captured bytes
(p1 `12`, p5 `58`, p5control `58`, chain `1024`, shared `34`, unreached `42`).

Registry aliasing is observed with the test-only probe
`ghcjvm.rts.CafProbe` (jvm/rts/test): it links without running any block and
reports the registry cell plus whether every linked slot naming the CAF holds
that same object. No production class carries a test hook for this.

Builds are cached per case and level in one temporary directory for the run.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_root_guard  # noqa: E402
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
FIX = ROOT / "tests" / "e2e" / "fixtures" / "caf-xmod"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600
PROBE_TIMEOUT = 300
# Case -> (entry, JVM modules, (CAF owner module, CAF name)).
CASES = {
    "p1": ("PB.entry", ["PA.hs", "PB.hs"], ("PA", "table")),
    "p5": ("E.entry", ["D.hs", "E.hs"], ("D", "k")),
    "p5control": ("D2.entry", ["D2.hs"], ("D2", "k")),
    "chain": ("E2.entry", ["M0.hs", "M1.hs", "E2.hs"], ("M0", "k")),
    "shared": ("R.entry", ["L.hs", "R.hs"], ("L", "k")),
    "unreached": ("V.entry", ["U.hs", "V.hs"], ("U", "big")),
    "shareX": ("X.entry", ["O.hs", "A.hs", "B.hs", "X.hs"], ("O", "cell")),
    "shareY": ("Y.entry", ["O.hs", "A.hs", "B.hs", "Y.hs"], ("O", "cell")),
}
# Cases sharing one fixture directory (both import orders of the share probe).
FIXDIR = {"shareX": "share", "shareY": "share"}
SHARE_CASES = ("shareX", "shareY")
_WORK = tempfile.TemporaryDirectory()
_BUILDS: dict[tuple[str, str], tuple[subprocess.CompletedProcess, Path]] = {}


def fixdir(case: str) -> Path:
    return FIX / FIXDIR.get(case, case)


def build(case: str, level: str) -> tuple[subprocess.CompletedProcess, Path]:
    key = (case, level)
    if key not in _BUILDS:
        entry, modules, _ = CASES[case]
        out = Path(_WORK.name) / f"{case}{level}"
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", entry,
                            level, *[str(fixdir(case) / m) for m in modules]],
                           capture_output=True, text=True, timeout=TIMEOUT)
        _BUILDS[key] = (r, out)
    return _BUILDS[key]


def jar_of(case: str, level: str, test: unittest.TestCase) -> Path:
    r, out = build(case, level)
    test.assertEqual(r.returncode, 0, f"{case} {level} build failed:\n{r.stderr}")
    return out / "program.jar"


def run(jar: Path, case: str) -> subprocess.CompletedProcess:
    """Launch a fixture with the goal's resource budget: -Xmx1g and a timeout."""
    entry = CASES[case][0]
    args = (fixdir(case) / "ARGS").read_text(encoding="utf-8").strip()
    return procgroup.run([sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", str(jar), entry, args],
                          capture_output=True, text=True, timeout=TIMEOUT)


def expected(case: str, level: str) -> bytes:
    return (fixdir(case) / f"EXPECTED{level}.out").read_bytes()


def manifest_of(jar: Path, module: str) -> dict:
    with zipfile.ZipFile(jar) as z:
        for name in z.namelist():
            if name.endswith(".link.json"):
                import json

                m = json.loads(z.read(name))
                if m["module"] == module:
                    return m
    raise AssertionError(f"no manifest for {module} in {jar}")


def probe(jar: Path, case: str) -> subprocess.CompletedProcess:
    """Link the program without running it; report the case CAF's cell."""
    root = build_root_guard.resolve_build_root(ROOT)
    rts, rts_test = root / "jvm" / "rts", root / "jvm" / "rts-test"
    if not rts.is_dir() or not rts_test.is_dir():
        raise AssertionError(f"missing JVM classes under {root}/jvm; run make jvm first")
    home = os.environ.get("JAVA_HOME")
    java = str(Path(home) / "bin" / "java") if home else "java"
    entry, _, (caf_module, caf_name) = CASES[case]
    return procgroup.run([java, "-cp", f"{rts}{os.pathsep}{rts_test}", "ghcjvm.rts.CafProbe",
                           str(jar), entry, caf_module, caf_name],
                          capture_output=True, text=True, timeout=PROBE_TIMEOUT)


def probe_field(output: str, field: str) -> str:
    for line in output.splitlines():
        if line.startswith(field + " "):
            return line[len(field) + 1:]
    raise AssertionError(f"probe printed no {field!r} line:\n{output}")


class Reproducers(unittest.TestCase):
    def test_cross_module_caf_matches_native_output(self) -> None:
        for case in ("p1", "p5"):
            for level in LEVELS:
                with self.subTest(case=case, level=level):
                    jar = jar_of(case, level, self)
                    r = run(jar, case)
                    self.assertEqual(r.returncode, 0, r.stderr)
                    self.assertEqual(r.stdout.encode(), expected(case, level))

    def test_single_module_control_matches_native_output(self) -> None:
        """Control: D2 is p5 in one module; it runs on the base commit too."""
        for level in LEVELS:
            with self.subTest(level=level):
                jar = jar_of("p5control", level, self)
                r = run(jar, "p5control")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout.encode(), expected("p5control", level))

    def test_adjacent_positive_cases_match_native_output(self) -> None:
        for case in ("chain", "shared"):
            for level in LEVELS:
                with self.subTest(case=case, level=level):
                    jar = jar_of(case, level, self)
                    r = run(jar, case)
                    self.assertEqual(r.returncode, 0, r.stderr)
                    self.assertEqual(r.stdout.encode(), expected(case, level))


class UnreachedNegative(unittest.TestCase):
    def test_unreached_caf_links_and_runs(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                jar = jar_of("unreached", level, self)
                r = run(jar, "unreached")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(r.stdout.encode(), expected("unreached", level))

    def test_unreached_caf_stays_unresolved(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                jar = jar_of("unreached", level, self)
                # Premise: the negative is non-vacuous only if the manifest
                # carries the CAF static while the reachable set excludes it.
                statics = manifest_of(jar, "V")["statics"]
                self.assertTrue(any(s["kind"] == "caf" and s["id"]["module"] == "U"
                                    and s["id"]["name"] == "big" for s in statics),
                                f"V manifest carries no U.big caf static:\n{statics}")
                entry_refs = next(b["refs"] for b in manifest_of(jar, "V")["bindings"]
                                  if b["id"].get("name") == "entry")
                self.assertFalse(any(r.get("name") == "big" for r in entry_refs),
                                 f"entry unexpectedly reaches big:\n{entry_refs}")
                r = probe(jar, "unreached")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(probe_field(r.stdout, "cell"), "null")
                self.assertEqual(probe_field(r.stdout, "alias"), "n/a")


class RegistryAliasing(unittest.TestCase):
    def test_linked_slots_alias_the_registry_cell(self) -> None:
        for case in ("p1", "p5", "p5control", "chain", "shared"):
            for level in LEVELS:
                with self.subTest(case=case, level=level):
                    jar = jar_of(case, level, self)
                    r = probe(jar, case)
                    self.assertEqual(r.returncode, 0, r.stderr)
                    self.assertEqual(probe_field(r.stdout, "cell"), "ghcjvm.rts.Thunk")
                    self.assertEqual(probe_field(r.stdout, "alias"), "true")

    def test_owner_and_importer_slots_share_one_cell(self) -> None:
        """shared is the two-slot case: L registers locally, R fills remotely."""
        jar = jar_of("shared", "-O1", self)
        r = probe(jar, "shared")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(probe_field(r.stdout, "slots"), "2 aliased 2 nulled 0")

    def test_the_probe_distinguishes_resolved_from_unresolved(self) -> None:
        """Control: the same probe reports a cell for p5 and none for unreached."""
        p5 = probe(jar_of("p5", "-O1", self), "p5")
        unr = probe(jar_of("unreached", "-O1", self), "unreached")
        self.assertEqual((p5.returncode, unr.returncode), (0, 0))
        self.assertNotEqual(probe_field(p5.stdout, "cell"), probe_field(unr.stdout, "cell"))


class Share(unittest.TestCase):
    """CX-2: two importers share one mutable-counter CAF (review probe).

    A shared cell prints 7014; if the CAF evaluated twice (one cell per
    importer) the run would print 7007. The value itself observes
    at-most-once evaluation across importers in both import orders.
    """

    def test_shared_counter_matches_native_in_both_import_orders(self) -> None:
        for case in SHARE_CASES:
            for level in LEVELS:
                with self.subTest(case=case, level=level):
                    jar = jar_of(case, level, self)
                    r = run(jar, case)
                    self.assertEqual(r.returncode, 0, r.stderr)
                    self.assertEqual(r.stdout.encode(), expected(case, level))
                    self.assertEqual(r.stdout, "7014\n")

    def test_shared_counter_aliases_one_cell(self) -> None:
        for case in SHARE_CASES:
            for level in LEVELS:
                with self.subTest(case=case, level=level):
                    r = probe(jar_of(case, level, self), case)
                    self.assertEqual(r.returncode, 0, r.stderr)
                    self.assertEqual(probe_field(r.stdout, "cell"), "ghcjvm.rts.Thunk")
                    self.assertEqual(probe_field(r.stdout, "alias"), "true")

    def test_share_premises_owner_never_references_the_caf(self) -> None:
        """Non-vacuity: O carries no cell static; A and B each carry one."""
        for case in SHARE_CASES:
            for level in LEVELS:
                with self.subTest(case=case, level=level):
                    jar = jar_of(case, level, self)
                    entry_mod = CASES[case][0].split(".")[0]
                    imports = [(i["id"].get("module"), i["id"].get("name"))
                               for i in manifest_of(jar, entry_mod)["imports"]]
                    want = [("A", "bumpA"), ("B", "bumpB")] if case == "shareX" else [
                        ("B", "bumpB"), ("A", "bumpA")]
                    self.assertEqual(imports, want,
                                     f"{entry_mod} manifest import order is not the {case} order")
                    o_statics = manifest_of(jar, "O")["statics"]
                    self.assertFalse(any(s["kind"] == "caf" and s["id"].get("name") == "cell"
                                         for s in o_statics),
                                     f"O unexpectedly carries a cell static:\n{o_statics}")
                    for importer in ("A", "B"):
                        i_statics = manifest_of(jar, importer)["statics"]
                        self.assertTrue(any(s["kind"] == "caf" and s["id"].get("module") == "O"
                                            and s["id"].get("name") == "cell" for s in i_statics),
                                        f"{importer} manifest carries no O.cell caf static:\n{i_statics}")


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
