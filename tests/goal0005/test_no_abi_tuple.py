# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 acceptance criterion 4, freeze §7.2 P11: flattened unboxed tuple and
sum results are consumed without allocating a composite tuple for the ABI.

Every program whose primary category is P11 builds no boxed data in its source,
so any allocation in its generated code would exist only to carry results. At
-O0 and -O1, every method of every generated class except a constructor holds
no `new`, `newarray`, `anewarray` or `multianewarray`, and at least one block
method is scanned.

Control: P05MultiField builds a three-field constructor in a block; the scan
reports its `new ghcjvm/rts/Con$ConN` and its field arrays at both levels.

Not covered, as freeze §2 requires stating: the scan reads the generated
classes, not the runtime. The launcher, `Fiber` and the dispatcher are not
scanned, and no allocation is measured while a program runs. Programs of other
categories that return multiple values are not scanned, because they also build
constructors and the scan does not attribute an allocation to a source site.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import os
import re
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
LEVELS = ("-O0", "-O1")
TIMEOUT = 900
_WORK = tempfile.TemporaryDirectory()
ALLOCATION = re.compile(r"^\d+:\s+(new|newarray|anewarray|multianewarray)\b")


def primary(program: Path) -> str:
    return (program / "CATEGORY").read_text(encoding="utf-8").split()[0]


def jar_of(program: str, level: str) -> Path:
    out = Path(_WORK.name) / f"{program}{level}"
    if not (out / "program.jar").exists():
        mods = sorted(str(p) for p in (CORPUS / program).glob("*.hs") if p.name != "Main.hs")
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{program}.entry",
                           level, *mods], capture_output=True, text=True, timeout=TIMEOUT)
        if r.returncode != 0:
            raise AssertionError(f"{program} {level} build:\n{r.stderr[-3000:]}")
    return out / "program.jar"


def javap_all(jar: Path) -> str:
    """One `javap -c -p` listing of every class in the JAR."""
    with zipfile.ZipFile(jar) as z:
        classes = sorted(n[:-len(".class")].replace("/", ".") for n in z.namelist() if n.endswith(".class"))
    home = os.environ.get("JAVA_HOME")
    tool = str(Path(home) / "bin" / "javap") if home else "javap"
    r = procgroup.run([tool, "-c", "-p", "-classpath", str(jar), *classes], capture_output=True, text=True, timeout=600)
    if r.returncode != 0:
        raise AssertionError(r.stderr)
    return r.stdout


def methods(listing: str) -> list[tuple[str, list[str]]]:
    """(method, instruction lines) from `javap -c -p`; a constructor is `<init>`."""
    out: list[tuple[str, list[str]]] = []
    for line in listing.splitlines():
        m = re.match(r"^  (?:[\w<>\[\]$.]+ )*([\w<>$.]+)\(.*\);$", line)
        if m:
            out.append(("<init>" if "." in m.group(1) else m.group(1), []))
        elif out and re.match(r"^\s+\d+: ", line):
            out[-1][1].append(line.strip())
    return out


def allocations(listing: str) -> list[str]:
    return [f"{name}: {ins}" for name, body in methods(listing) if name != "<init>" for ins in body if ALLOCATION.match(ins)]


class NoAbiTuple(unittest.TestCase):
    def test_flattened_results_allocate_nothing(self) -> None:
        programs = sorted(p.name for p in CORPUS.iterdir() if p.is_dir() and primary(p) == "P11")
        self.assertGreaterEqual(len(programs), 5)
        for program in programs:
            for level in LEVELS:
                with self.subTest(program=program, level=level):
                    listing = javap_all(jar_of(program, level))
                    self.assertTrue(any(re.fullmatch(r"b\d+", name) for name, _ in methods(listing)), "no block method")
                    self.assertEqual(allocations(listing), [])

    def test_the_scan_sees_constructor_allocation(self) -> None:
        """Control."""
        for level in LEVELS:
            with self.subTest(level=level):
                found = allocations(javap_all(jar_of("P05MultiField", level)))
                self.assertTrue(any(re.search(r"new\s+#\d+\s+// class ghcjvm/rts/Con\$ConN$", a) for a in found), found)
                self.assertTrue(any(re.search(r"newarray\s+long$", a) for a in found), found)


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
