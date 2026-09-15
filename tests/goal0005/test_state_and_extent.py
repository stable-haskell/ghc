# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 finding F7, Goal 0005 freeze §11: the live-extent check over every
positive program, and a state scan that also sees array stores.

* Every positive program runs at -O0 and -O1 with `--check-live-extent`, exits
  0 and prints its oracle output.
* No generated class holds mutable state. Outside a constructor there is no
  `putstatic`, no `putfield` to a field outside `ghcjvm/rts/`, no call of
  `System.arraycopy` or `java.util.Arrays`, and no array store except two
  shapes. A register write is `getfield ghcjvm/rts/Fiber.w` or `Fiber.r`, then
  an index, then one value, then the store. A fill writes a constructor's field
  array as it is created: `newarray` or `anewarray` (or the previous fill),
  `dup`, an index, one value, the store. A constructor may fill its class's own
  tables.

Control: a planted listing with a static write, a field write outside a
constructor, a store into the class's own `statics` array (directly and after a
`dup`) and an `arraycopy` is reported entry by entry; a register write, a
two-element fill of a fresh array, and field and array writes inside the
constructor are not.

Not covered, as freeze §2 requires stating: the scan reads `javap` text, not a
data flow. An array kept in a local variable and stored into later is reported
as an unrecognized store, erring towards a report; a store through reflection
or through a runtime helper other than `System.arraycopy` and
`java.util.Arrays` is not seen.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import os
import re
import subprocess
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
EXPECTED = ROOT / "oracle" / "0005" / "expected"
LEVELS = ("-O0", "-O1")
TIMEOUT = 900
_WORK = tempfile.TemporaryDirectory()
_JARS: dict = {}

INSTRUCTION = re.compile(r"^(\d+):\s+(\w+)\s*(.*)$")
ARRAY_STORE = {"aastore", "bastore", "castore", "dastore", "fastore", "iastore", "lastore", "sastore"}
REGISTER = re.compile(r"// Field ghcjvm/rts/Fiber\.[wr]:")
RUNTIME_FIELD = re.compile(r"// Field ghcjvm/rts/")
ARRAY_HELPER = re.compile(r"// Method (java/lang/System\.arraycopy|java/util/Arrays\.)")


def positives() -> list[Path]:
    return sorted(p for p in CORPUS.iterdir() if p.is_dir() and (p / "CATEGORY").read_text().strip().startswith("P"))


def jar_of(program: Path, level: str) -> Path:
    key = (program.name, level)
    if key not in _JARS:
        out = Path(_WORK.name) / f"{program.name}{level}"
        mods = sorted(str(p) for p in program.glob("*.hs") if p.name != "Main.hs")
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{program.name}.entry",
                           level, *mods], timeout=TIMEOUT)
        if r.returncode != 0:
            raise AssertionError(f"{program.name} {level} build:\n{r.stderr[-3000:]}")
        _JARS[key] = out / "program.jar"
    return _JARS[key]


def javap_all(jar: Path) -> str:
    """One `javap -c -p` listing of every class in the JAR."""
    with zipfile.ZipFile(jar) as z:
        classes = sorted(n[:-len(".class")].replace("/", ".") for n in z.namelist() if n.endswith(".class"))
    home = os.environ.get("JAVA_HOME")
    tool = str(Path(home) / "bin" / "javap") if home else "javap"
    r = subprocess.run([tool, "-c", "-p", "-classpath", str(jar), *classes], capture_output=True, text=True, timeout=600)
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


def state_findings(listing: str) -> list[str]:
    bad = []
    for name, body in methods(listing):
        if name == "<init>":
            continue
        parsed = [INSTRUCTION.match(ins) for ins in body]
        ops = [m.group(2) if m else "" for m in parsed]
        fills: set[int] = set()  # stores into an array created in this method
        for i, (ins, m) in enumerate(zip(body, parsed)):
            if not m:
                continue
            op, rest = m.group(2), m.group(3)
            if op == "putstatic":
                bad.append(f"{name}: {ins}")
            elif op == "putfield" and not RUNTIME_FIELD.search(rest):
                bad.append(f"{name}: {ins}")
            elif op.startswith("invoke") and ARRAY_HELPER.search(rest):
                bad.append(f"{name}: {ins}")
            elif op in ARRAY_STORE:
                if i >= 3 and ops[i - 3] == "getfield" and REGISTER.search(parsed[i - 3].group(3)):
                    continue
                if i >= 4 and ops[i - 3] == "dup" and (ops[i - 4] in ("newarray", "anewarray") or i - 4 in fills):
                    fills.add(i)
                    continue
                bad.append(f"{name}: {ins}")
    return bad


class LiveExtent(unittest.TestCase):
    def test_every_positive_program_keeps_live_extent_at_every_safe_point(self) -> None:
        for program in positives():
            args = (program / "ARGS").read_text().strip()
            for level in LEVELS:
                with self.subTest(program=program.name, level=level):
                    r = procgroup.run([sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", "--check-live-extent",
                                       str(jar_of(program, level)), f"{program.name}.entry", args], timeout=TIMEOUT)
                    self.assertEqual(r.returncode, 0, r.stderr[-2000:])
                    self.assertEqual(r.stdout.encode(), (EXPECTED / f"{program.name}{level}.out").read_bytes())


class NoHiddenState(unittest.TestCase):
    def test_generated_classes_hold_no_mutable_state(self) -> None:
        for program in positives():
            for level in LEVELS:
                with self.subTest(program=program.name, level=level):
                    self.assertEqual(state_findings(javap_all(jar_of(program, level))), [])

    def test_the_scan_sees_planted_writes(self) -> None:
        """Control."""
        planted = (
            "  public hs.main.X(ghcjvm.rts.Info[], java.lang.Object[], ghcjvm.rts.Info[]);\n    Code:\n"
            "       0: aload_0\n"
            "       1: getfield      #3                  // Field hs/main/X.infos:[Lghcjvm/rts/Info;\n"
            "       4: ldc           #5                  // int 0\n"
            "       6: aload_1\n"
            "       7: aastore\n"
            "       8: putfield      #9                  // Field hs/main/X.cache:Ljava/lang/Object;\n"
            "  public int b3(ghcjvm.rts.Fiber);\n    Code:\n"
            "       0: aload_1\n"
            "       1: getfield      #11                 // Field ghcjvm/rts/Fiber.r:[Ljava/lang/Object;\n"
            "       4: ldc           #5                  // int 0\n"
            "       6: aload_2\n"
            "       7: aastore\n"
            "       8: aload_0\n"
            "       9: getfield      #13                 // Field hs/main/X.statics:[Ljava/lang/Object;\n"
            "      12: ldc           #5                  // int 0\n"
            "      14: aload_2\n"
            "      15: aastore\n"
            "      16: putstatic     #7                  // Field hs/main/X.count:I\n"
            "      19: putfield      #9                  // Field hs/main/X.cache:Ljava/lang/Object;\n"
            "      22: putfield      #15                 // Field ghcjvm/rts/Fiber.next:Lghcjvm/rts/Info;\n"
            "      25: invokestatic  #17                 // Method java/lang/System.arraycopy:(Ljava/lang/Object;ILjava/lang/Object;II)V\n"
            "      28: ldc           #19                 // int 2\n"
            "      30: newarray       long\n"
            "      32: dup\n"
            "      33: ldc           #5                  // int 0\n"
            "      35: lload_2\n"
            "      36: lastore\n"
            "      37: dup\n"
            "      38: ldc           #21                 // int 1\n"
            "      40: lload         4\n"
            "      42: lastore\n"
            "      43: aload_0\n"
            "      44: getfield      #13                 // Field hs/main/X.statics:[Ljava/lang/Object;\n"
            "      47: dup\n"
            "      48: ldc           #5                  // int 0\n"
            "      50: aload_2\n"
            "      51: aastore\n")
        self.assertEqual(state_findings(planted), [
            "b3: 15: aastore",
            "b3: 16: putstatic     #7                  // Field hs/main/X.count:I",
            "b3: 19: putfield      #9                  // Field hs/main/X.cache:Ljava/lang/Object;",
            "b3: 25: invokestatic  #17                 // Method java/lang/System.arraycopy:(Ljava/lang/Object;ILjava/lang/Object;II)V",
            "b3: 51: aastore",
        ])


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
