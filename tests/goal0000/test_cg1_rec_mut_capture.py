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

# Measured on the pinned compiler, one let-group each. Both fixtures store
# four Pap env elements before the single seal (word, ref, two argReps at
# offsets 48/58/68/78, seal at 79). Later Fiber stores in the same method
# are not part of the count. A match set that shrinks below four fails.
KNOWN_ENV_STORES = {
    "R3RecFun": (4,),
    "RecMutCapture": (4,),
}

FIXTURES = (
    ("RecMutCapture", EVIDENCE / "corpus" / "RecMutCapture"),
    ("R3RecFun", EVIDENCE / "corpus" / "R3RecFun"),
)


_METHOD_HEADER = re.compile(r"^  [A-Za-z].*\(")
_INSN = re.compile(r"^\s+(\d+):\s+(\S+)")
_STORES = frozenset({"aastore", "lastore", "bastore"})


def seal_order_error(disasm: str, expected_stores: tuple[int, ...]) -> str | None:
    """None when every sharing group seals after its known env-store count.

    A group runs up to one ``Pap.seal``. One method may contain several
    let-groups, so several seals, and several methods may each contain one
    (I4-3). ``expected_stores`` is the env-store count of each group in
    order. Every count is positive: a window that matches nothing, or only
    one store of a four-store group, cannot pass. Env stores are
    ``lastore`` / ``aastore`` / ``bastore`` in the window of a ``getfield``
    of ``Pap.words``, ``Pap.refs``, or ``Pap.argReps``.
    """
    if not expected_stores or any(n <= 0 for n in expected_stores):
        return "expected_stores must name a positive count for every group"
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
    groups: list[tuple[list[int], int, bool]] = []
    for method in methods:
        if not any(
            "Pap.unsafeSharingEnv" in ln or "Pap.seal" in ln for ln in method
        ):
            continue
        stores: list[int] = []
        window: list[str] = []
        saw_unsafe = False
        for ln in method:
            window.append(ln)
            window = window[-6:]
            if "Pap.unsafeSharingEnv" in ln:
                saw_unsafe = True
            m = _INSN.match(ln)
            if not m:
                continue
            off = int(m.group(1))
            op = m.group(2)
            if op in _STORES and any(
                "getfield" in prev and "Field ghcjvm/rts/Pap." in prev
                for prev in window
            ):
                stores.append(off)
            if "Pap.seal" in ln:
                groups.append((stores, off, saw_unsafe))
                stores = []
                saw_unsafe = False
                window = []
        if stores:
            prev = groups[-1][1] if groups else None
            last = max(stores)
            if prev is not None and prev <= last:
                return (
                    f"Pap.seal at {prev} does not follow the last store at {last}"
                )
            return (
                f"sharing group has no Pap.seal "
                f"(leftover stores={stores})"
            )
        if saw_unsafe:
            return "sharing group calls Pap.unsafeSharingEnv and has no Pap.seal"
    if len(groups) != len(expected_stores):
        return (
            f"expected {len(expected_stores)} sharing group(s), found {len(groups)}"
        )
    for i, ((stores, seal, saw_unsafe), n) in enumerate(
        zip(groups, expected_stores)
    ):
        if not saw_unsafe:
            return f"group {i} seals without Pap.unsafeSharingEnv"
        if len(stores) != n:
            return f"group {i} has {len(stores)} env stores, expected {n}"
        last = max(stores)
        if seal <= last:
            return f"Pap.seal at {seal} does not follow the last store at {last}"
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
                        err = seal_order_error(disasm, KNOWN_ENV_STORES[name])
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
        err = seal_order_error(disasm, (4,))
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
        self.assertIsNone(seal_order_error(disasm, (3,)))

    def test_one_matched_store_does_not_meet_the_known_count(self) -> None:
        """I4-3: a shrinking match set must not pass."""
        disasm = "\n".join(
            [
                "  public static int b1(ghcjvm.rts.Fiber);",
                "    Code:",
                "      10: aload_0",
                "      14: getfield      #4                  // Field ghcjvm/rts/Pap.words:[J",
                "      20: lastore",
                "      30: invokestatic  #7                  // Method ghcjvm/rts/Pap.unsafeSharingEnv:(Ljava/lang/String;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;",
                "      40: invokestatic  #9                  // Method ghcjvm/rts/Pap.seal:()V",
            ]
        )
        err = seal_order_error(disasm, (4,))
        self.assertIsNotNone(err)
        self.assertIn("expected 4", err)

    def test_two_let_groups_in_one_method_are_accepted(self) -> None:
        """I4-3: two seals in one method are two groups, not a false red."""
        disasm = "\n".join(
            [
                "  public static int entry(ghcjvm.rts.Fiber);",
                "    Code:",
                "      10: getfield      #4                  // Field ghcjvm/rts/Pap.words:[J",
                "      14: lastore",
                "      20: invokestatic  #7                  // Method ghcjvm/rts/Pap.unsafeSharingEnv:(Ljava/lang/String;)Lghcjvm/rts/Pap;",
                "      30: invokestatic  #9                  // Method ghcjvm/rts/Pap.seal:()V",
                "      40: getfield      #5                  // Field ghcjvm/rts/Pap.refs:[Ljava/lang/Object;",
                "      44: aastore",
                "      50: invokestatic  #7                  // Method ghcjvm/rts/Pap.unsafeSharingEnv:(Ljava/lang/String;)Lghcjvm/rts/Pap;",
                "      60: invokestatic  #9                  // Method ghcjvm/rts/Pap.seal:()V",
            ]
        )
        self.assertIsNone(seal_order_error(disasm, (1, 1)))


class Goal0000GateWiring(unittest.TestCase):
    """I2-1: make check / check-report must discover tests/goal0000."""

    def test_makefile_discovers_goal0000(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("goal0000-tests:", text)
        self.assertRegex(text, r"CHECKS :=[\s\S]*goal0000-tests")
        self.assertRegex(text, r"(?m)^check:.*goal0000-tests")


if __name__ == "__main__":
    unittest.main()
