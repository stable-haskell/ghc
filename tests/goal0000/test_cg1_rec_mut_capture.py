# SPDX-License-Identifier: Apache-2.0
"""CG-1: recursive escaping local function values must verify and run.

Fixture lives under the periodic-review evidence tree (not frozen oracle/0006).
Expected outputs were re-captured with the pinned native oracle GHC so the
printed value cannot equal ARGS by inspection (I2-5). Includes the original
self-recursive reproducer R3RecFun (I2-6) beside the mutual-recursion case.
"""
from __future__ import annotations

import os
import re
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

EVIDENCE = (
    ROOT
    / "oracle"
    / "0000"
    / "evidence"
    / "2026-09-21-review-1334-infra2-cg1"
)
EXPECTED = EVIDENCE / "expected"
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
TIMEOUT = 600

FIXTURES = (
    ("RecMutCapture", EVIDENCE / "corpus" / "RecMutCapture"),
    ("R3RecFun", EVIDENCE / "corpus" / "R3RecFun"),
)


_METHOD_HEADER = re.compile(r"^  [A-Za-z].*\(")
_INSN = re.compile(r"^\s+(\d+):\s+(\S+)")
_STORES = frozenset({"aastore", "lastore", "bastore"})


def seal_order_error(disasm: str) -> str | None:
    """None when the sharing method's only Pap.seal follows its last env store.

    ``str.find`` plus ``min`` is unsound (I3-4): a fence between the word-lane
    and ref-lane stores still sits after the first store of the class. Env
    stores are ``lastore`` / ``aastore`` / ``bastore`` in the window of a
    ``getfield`` of ``Pap.words``, ``Pap.refs``, or ``Pap.argReps``. Other
    array stores later in the same method are not the group initialisation.
    """
    methods: list[list[str]] = []
    cur: list[str] = []
    for line in disasm.splitlines():
        if _METHOD_HEADER.match(line) and cur:
            methods.append(cur)
            cur = [line]
        else:
            cur.append(line)
    if cur:
        methods.append(cur)
    owners = [m for m in methods if any("Pap.unsafeSharingEnv" in ln for ln in m)]
    if len(owners) != 1:
        return f"expected one method calling Pap.unsafeSharingEnv, found {len(owners)}"
    seals: list[int] = []
    stores: list[int] = []
    window: list[str] = []
    for ln in owners[0]:
        window.append(ln)
        window = window[-6:]
        m = _INSN.match(ln)
        if not m:
            continue
        off = int(m.group(1))
        op = m.group(2)
        if "Pap.seal" in ln:
            seals.append(off)
        if op in _STORES and any(
            "getfield" in prev and "Field ghcjvm/rts/Pap." in prev for prev in window
        ):
            stores.append(off)
    if len(seals) != 1:
        return f"expected exactly one Pap.seal in the sharing method, found {len(seals)}"
    if not stores:
        return "expected env element stores in the sharing method"
    last = max(stores)
    if seals[0] <= last:
        return f"Pap.seal at {seals[0]} does not follow the last store at {last}"
    return None


def javap_jar(jar: Path) -> str:
    """One ``javap -c -p`` listing of every class in the JAR (I2-2)."""
    with zipfile.ZipFile(jar) as z:
        classes = sorted(
            n[: -len(".class")].replace("/", ".")
            for n in z.namelist()
            if n.endswith(".class")
        )
    home = os.environ.get("JAVA_HOME")
    tool = str(Path(home) / "bin" / "javap") if home else "javap"
    r = subprocess.run(
        [tool, "-c", "-p", "-classpath", str(jar), *classes],
        capture_output=True,
        text=True,
        check=False,
    )
    assert r.returncode == 0, r.stderr
    return r.stdout


class RecursiveEscapingFun(unittest.TestCase):
    def test_builds_verifies_matches_native_and_emits_seal(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            t0 = time.perf_counter()
            for name, fixture in FIXTURES:
                hs = fixture / f"{name}.hs"
                args = (fixture / "ARGS").read_text(encoding="utf-8").strip()
                self.assertTrue(hs.is_file(), hs)
                for level in ("-O0", "-O1"):
                    exp = (EXPECTED / f"{name}{level}.out").read_text(encoding="utf-8")
                    self.assertNotEqual(
                        exp.strip(),
                        args,
                        f"{name}{level}.out must not equal ARGS (I2-5)",
                    )
                for level in ("-O0", "-O1"):
                    with self.subTest(name=name, level=level):
                        out = work / f"{name}{level}"
                        build = procgroup.run(
                            [
                                sys.executable,
                                str(DRIVER),
                                "build",
                                "--out",
                                str(out),
                                "--entry",
                                f"{name}.entry",
                                level,
                                str(hs),
                            ],
                            timeout=TIMEOUT,
                            capture_output=True,
                            text=True,
                        )
                        self.assertEqual(
                            build.returncode,
                            0,
                            f"{name} {level} build failed:\n{build.stderr[-3000:]}\n{build.stdout[-1000:]}",
                        )
                        jar = out / "program.jar"
                        self.assertTrue(jar.is_file())
                        disasm = javap_jar(jar)
                        self.assertIn(
                            "Method ghcjvm/rts/Pap.unsafeSharingEnv",
                            disasm,
                        )
                        self.assertIn(
                            "Method ghcjvm/rts/Pap.seal",
                            disasm,
                        )
                        err = seal_order_error(disasm)
                        self.assertIsNone(err, err)
                        jstg = out / "jstg"
                        produced = list(jstg.glob("*.jstg.json"))
                        self.assertTrue(
                            produced,
                            "frontend wrote no JSTG into this build directory; "
                            "a cached jar would be a silent green",
                        )
                        run = procgroup.run(
                            [
                                sys.executable,
                                str(DRIVER),
                                "run",
                                str(jar),
                                f"{name}.entry",
                                args,
                                "--jvm",
                                "-Xverify:all",
                            ],
                            timeout=TIMEOUT,
                            capture_output=True,
                            text=True,
                        )
                        self.assertEqual(run.returncode, 0, run.stderr[-3000:])
                        expected = (EXPECTED / f"{name}{level}.out").read_text(
                            encoding="utf-8"
                        )
                        self.assertEqual(run.stdout, expected)
            print(
                f"goal0000-seal-wall-s={time.perf_counter() - t0:.3f}",
                file=sys.stderr,
                flush=True,
            )


class SealOrder(unittest.TestCase):
    """I3-4: a fence between the two store loops must fail. No JVM required."""

    def test_seal_between_store_lanes_is_rejected(self) -> None:
        # Measured shape: lastore, then a misplaced seal, then aastore.
        disasm = "\n".join(
            [
                "public class hs.main.R3RecFun {",
                "  public static int b1(ghcjvm.rts.Fiber);",
                "    Code:",
                "      2200: aload_0",
                "      2204: getfield      #4                  // Field ghcjvm/rts/Pap.words:[J",
                "      2214: lastore",
                "      2300: invokestatic  #9                  // Method ghcjvm/rts/Pap.seal:()V",
                "      2400: aload_0",
                "      2404: getfield      #5                  // Field ghcjvm/rts/Pap.refs:[Ljava/lang/Object;",
                "      2440: aastore",
                "      2500: invokestatic  #7                  // Method ghcjvm/rts/Pap.unsafeSharingEnv:(Ljava/lang/String;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;",
                "}",
            ]
        )
        err = seal_order_error(disasm)
        self.assertIsNotNone(err)
        self.assertIn("2300", err)
        self.assertIn("2440", err)

    def test_seal_after_the_last_store_is_accepted(self) -> None:
        disasm = "\n".join(
            [
                "  public static int b1(ghcjvm.rts.Fiber);",
                "    Code:",
                "      2200: aload_0",
                "      2204: getfield      #4                  // Field ghcjvm/rts/Pap.words:[J",
                "      2214: lastore",
                "      2430: aload_0",
                "      2434: getfield      #5                  // Field ghcjvm/rts/Pap.refs:[Ljava/lang/Object;",
                "      2440: aastore",
                "      2670: aload_0",
                "      2672: getfield      #6                  // Field ghcjvm/rts/Pap.argReps:[B",
                "      2679: bastore",
                "      2800: invokestatic  #7                  // Method ghcjvm/rts/Pap.unsafeSharingEnv:(Ljava/lang/String;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;",
                "      2993: invokestatic  #9                  // Method ghcjvm/rts/Pap.seal:()V",
                "      3000: nop",
                "      3001: nop",
                "      3002: nop",
                "      3003: nop",
                "      3004: nop",
                "      3005: nop",
                "      3100: lastore",
            ]
        )
        self.assertIsNone(seal_order_error(disasm))


class Goal0000GateWiring(unittest.TestCase):
    """I2-1: make check / check-report must discover tests/goal0000."""

    def test_makefile_discovers_goal0000(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("goal0000-tests:", text)
        self.assertRegex(text, r"CHECKS :=[\s\S]*goal0000-tests")
        self.assertRegex(text, r"(?m)^check:.*goal0000-tests")


if __name__ == "__main__":
    unittest.main()
