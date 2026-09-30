# SPDX-License-Identifier: Apache-2.0
"""CX-3: link-refusal negatives for the CAF-XMOD mechanism (adjacent file).

Outside the frozen corpus (DATATAG precedent): the cyc probe shape (a
module import cycle closed through a CAF) is the X-cycle positive -- it
links and runs `13` at both levels -- and tampered defining bindings
refuse at link with the recorded reasons: a CAF static bound as a
function, a refused binding, and a missing identity.

The tamper tests rewrite one link manifest inside a copy of the built p5 jar
(canonical spaceless JSON, the only form the manifest reader accepts) and
link it with `Main --link-only` without running any block. Each asserts the
exact refusal plus a control: the untampered jar links (rc 0), so the tamper
flips the outcome (direct red/green). The `refused` and `missing identity`
arms in `cafFill` are shadowed by `reach()`, which throws first with the
identical message; removing either arm changes nothing observable (verified
by survival runs, see the CX-123 record), so those two are documented rather
than mutant-killed. The cycle and binds-it-as arms are mutant-killed (see
the CX-123 record).
"""
from __future__ import annotations

import json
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
LINK_TIMEOUT = 120
_WORK = tempfile.TemporaryDirectory()
_BUILDS: dict[tuple[str, str], tuple[subprocess.CompletedProcess, Path]] = {}


def build(case: str, entry: str, modules: list[str], level: str) -> tuple[subprocess.CompletedProcess, Path]:
    key = (case, level)
    if key not in _BUILDS:
        out = Path(_WORK.name) / f"{case}{level}"
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", entry,
                            level, *[str(FIX / case / m) for m in modules]],
                           capture_output=True, text=True, timeout=TIMEOUT)
        _BUILDS[key] = (r, out)
    return _BUILDS[key]


def jar_of(case: str, entry: str, modules: list[str], level: str, test: unittest.TestCase) -> Path:
    r, out = build(case, entry, modules, level)
    test.assertEqual(r.returncode, 0, f"{case} {level} build failed:\n{r.stderr}")
    return out / "program.jar"


def run(jar: Path, case: str, entry: str) -> subprocess.CompletedProcess:
    """Launch a fixture with the goal's resource budget: -Xmx1g and a timeout."""
    args = (FIX / case / "ARGS").read_text(encoding="utf-8").strip()
    return procgroup.run([sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", str(jar), entry, args],
                         capture_output=True, text=True, timeout=TIMEOUT)


def manifest_of(jar: Path, module: str) -> dict:
    with zipfile.ZipFile(jar) as z:
        for name in z.namelist():
            if name.endswith(".link.json"):
                m = json.loads(z.read(name))
                if m["module"] == module:
                    return m
    raise AssertionError(f"no manifest for {module} in {jar}")


def link_only(jar: Path, entry: str) -> subprocess.CompletedProcess:
    """Link the program without running it; exit 3 on link refusal."""
    root = build_root_guard.resolve_build_root(ROOT)
    rts = root / "jvm" / "rts"
    if not rts.is_dir():
        raise AssertionError(f"missing JVM classes under {root}/jvm; run make jvm first")
    home = os.environ.get("JAVA_HOME")
    java = str(Path(home) / "bin" / "java") if home else "java"
    return procgroup.run([java, "-cp", str(rts), "ghcjvm.rts.Main", "--link-only",
                           str(jar), entry, "0"],
                          capture_output=True, text=True, timeout=LINK_TIMEOUT)


def tampered(jar: Path, name: str, module: str, edit) -> Path:
    """Copy `jar`, applying `edit` to `module`'s link manifest. Canonical
    spaceless JSON: the manifest reader refuses any other form."""
    dst = Path(_WORK.name) / f"{name}.jar"
    with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(dst, "w", zipfile.ZIP_DEFLATED) as zout:
        for entry in zin.namelist():
            data = zin.read(entry)
            if entry.endswith(".link.json"):
                m = json.loads(data)
                if m["module"] == module:
                    edit(m)
                    data = json.dumps(m, separators=(",", ":")).encode()
            zout.writestr(entry, data)
    return dst


def binding(manifest: dict, name: str) -> dict:
    for b in manifest["bindings"]:
        if b["id"].get("name") == name:
            return b
    raise AssertionError(f"no binding {name} in manifest for {manifest['module']}")


class CycleClosedThroughCaf(unittest.TestCase):
    def test_import_cycle_closed_through_caf_links_and_runs(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                r, out = build("cyc", "A.entry", ["A.hs-boot", "A.hs", "B.hs"], level)
                self.assertEqual(r.returncode, 0, f"cyc {level} build failed:\n{r.stderr}")
                jar = out / "program.jar"
                self.assertTrue(jar.exists(), "linked build left no program.jar")
                r = run(jar, "cyc", "A.entry")
                self.assertEqual(r.returncode, 0, r.stderr)
                # Native prints 13 (committed cyc fixture note); the run
                # proves the intra-SCC import and CAF slots resolved.
                self.assertEqual(r.stdout, "13\n")


class TamperedCafBinding(unittest.TestCase):
    P5 = ("p5", "E.entry", ["D.hs", "E.hs"])

    def test_caf_static_bound_as_function_refuses(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                jar = jar_of(*self.P5, level, self)
                self.assertEqual(binding(manifest_of(jar, "D"), "k")["kind"], "caf")
                bad = tampered(jar, f"kind{level}", "D",
                               lambda m: binding(m, "k").__setitem__("kind", "function"))
                r = link_only(bad, "E.entry")
                self.assertEqual(r.returncode, 3, r.stderr)
                self.assertIn("ghc-jvm: link refused: "
                              "static D.k is declared a CAF but D binds it as function", r.stderr)
                self.assertEqual(link_only(jar, "E.entry").returncode, 0)

    def test_refused_caf_binding_refuses(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                jar = jar_of(*self.P5, level, self)
                self.assertEqual(binding(manifest_of(jar, "D"), "k")["kind"], "caf")

                def refuse(m: dict) -> None:
                    binding(m, "k")["kind"] = "refused"
                    binding(m, "k")["refusal"] = "tampered for CX-3"

                bad = tampered(jar, f"refused{level}", "D", refuse)
                r = link_only(bad, "E.entry")
                self.assertEqual(r.returncode, 3, r.stderr)
                self.assertIn("ghc-jvm: link refused: "
                              "reachable binding D.k is refused: tampered for CX-3", r.stderr)
                self.assertEqual(link_only(jar, "E.entry").returncode, 0)

    def test_missing_caf_binding_refuses(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                jar = jar_of(*self.P5, level, self)
                # Premise: E.entry reaches D.k, so deleting the binding must refuse.
                entry_refs = binding(manifest_of(jar, "E"), "entry")["refs"]
                self.assertTrue(any(r.get("module") == "D" and r.get("name") == "k"
                                    for r in entry_refs),
                                f"E.entry does not reach D.k:\n{entry_refs}")
                before = len(manifest_of(jar, "D")["bindings"])

                def drop(m: dict) -> None:
                    m["bindings"] = [b for b in m["bindings"] if b["id"].get("name") != "k"]

                bad = tampered(jar, f"missing{level}", "D", drop)
                self.assertEqual(len(manifest_of(bad, "D")["bindings"]), before - 1)
                r = link_only(bad, "E.entry")
                self.assertEqual(r.returncode, 3, r.stderr)
                self.assertIn("ghc-jvm: link refused: missing identity D.k", r.stderr)
                self.assertEqual(link_only(jar, "E.entry").returncode, 0)


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
