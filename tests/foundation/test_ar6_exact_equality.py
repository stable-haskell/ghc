#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AR-6 equality is behavioural. Five source weakenings must fail the probe.

The comparison is ``Ar6Gate.failures``. This compiles that class and a probe
that feeds it a matching inventory, a name missing on either side, a missing
specs row, and a count mismatch. The same probe is run against five mutated
copies of ``Ar6Gate`` (debt removal, debt allowlist, skipped missing-spec row,
count ``<=``, and a ``spark#`` filter). Each mutant must fail.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GATE = ROOT / "jvm/compiler/src/ghcjvm/compiler/Ar6Gate.java"
ABI = ROOT / "jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java"

PROBE = r"""
import ghcjvm.compiler.Ar6Gate;
import java.util.List;
import java.util.Map;

public class Ar6Probe {
  public static void main(String[] args) {
    int bad = 0;
    var both = List.of("spark#", "delay#");
    var prim = List.of("spark#", "delay#", "__test_x");
    var specs = Map.of(
        "spark#", new int[] {1, 1},
        "delay#", new int[] {2, 1});
    var arity = Map.of(
        "spark#", new int[] {1, 1},
        "delay#", new int[] {2, 1});
    if (!Ar6Gate.failures(both, prim, specs, arity).isEmpty()) {
      bad++;
    }
    var fileOnlyDelay = List.of("delay#");
    var primExtra = List.of("spark#", "delay#");
    var delaySpecs = Map.of("delay#", new int[] {2, 1});
    var delayArity = Map.of("delay#", new int[] {2, 1});
    if (Ar6Gate.failures(fileOnlyDelay, primExtra, delaySpecs, delayArity).stream()
        .noneMatch(s -> s.startsWith("names"))) {
      bad++;
    }
    if (Ar6Gate.failures(fileOnlyDelay, primExtra, delaySpecs, delayArity).stream()
        .noneMatch(s -> s.startsWith("count"))) {
      bad++;
    }
    var fileExtra = List.of("delay#", "extra#");
    var extraSpecs = Map.of(
        "delay#", new int[] {2, 1},
        "extra#", new int[] {1, 1});
    if (Ar6Gate.failures(fileExtra, fileOnlyDelay, extraSpecs, delayArity).stream()
        .noneMatch(s -> s.startsWith("names"))) {
      bad++;
    }
    var missing = Ar6Gate.failures(both, prim, delaySpecs, arity);
    if (missing.stream().noneMatch(s -> s.contains("missing from implemented-specs.tsv"))) {
      bad++;
    }
    if (bad != 0) {
      System.exit(bad);
    }
  }
}
"""


def javac() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / "javac")
    return "javac"


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / "java")
    return "java"


def run_probe(source: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="ar6-probe-") as td:
        root = Path(td)
        dest = root / "ghcjvm" / "compiler"
        dest.mkdir(parents=True)
        (dest / "Ar6Gate.java").write_text(source, encoding="utf-8")
        (root / "Ar6Probe.java").write_text(PROBE, encoding="utf-8")
        out = root / "out"
        out.mkdir()
        compiled = subprocess.run(
            [
                javac(),
                "--release",
                "25",
                "-d",
                str(out),
                str(dest / "Ar6Gate.java"),
                str(root / "Ar6Probe.java"),
            ],
            capture_output=True,
            text=True,
        )
        if compiled.returncode != 0:
            return compiled
        return subprocess.run(
            [java(), "-cp", str(out), "Ar6Probe"],
            capture_output=True,
            text=True,
        )


class Ar6ExactEqualityTests(unittest.TestCase):
    def test_compiler_abi_check_delegates_to_ar6_gate(self) -> None:
        method = ABI.read_text(encoding="utf-8")
        start = method.find("void implementedNamesMatchPrimops()")
        self.assertGreater(start, 0)
        nxt = method.find("\n  private static void ", start + 1)
        body = method[start:nxt]
        self.assertIn("Ar6Gate.failures(fromFile, Primops.names(), fromSpecs, arity)", body)
        self.assertNotIn("Set.of", body)
        self.assertNotIn("containsAll", body)
        self.assertNotIn("removeAll", body)

    def test_matching_inventory_passes(self) -> None:
        result = run_probe(GATE.read_text(encoding="utf-8"))
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_five_weakenings_fail(self) -> None:
        src = GATE.read_text(encoding="utf-8")
        mutants = {
            "debt-removeAll": src.replace(
                "import java.util.TreeSet;\n",
                "import java.util.Set;\nimport java.util.TreeSet;\n",
                1,
            ).replace(
                "    if (!onlyFile.isEmpty() || !onlyPrimops.isEmpty()) {",
                "    onlyPrimops.removeAll(Set.of(\"spark#\"));\n"
                "    if (!onlyFile.isEmpty() || !onlyPrimops.isEmpty()) {",
                1,
            ),
            "debt-containsAll": src.replace(
                "import java.util.TreeSet;\n",
                "import java.util.Set;\nimport java.util.TreeSet;\n",
                1,
            ).replace(
                "    if (!onlyFile.isEmpty() || !onlyPrimops.isEmpty()) {",
                "    if (!(onlyFile.isEmpty() && (onlyPrimops.isEmpty() "
                "|| Set.of(\"spark#\").containsAll(onlyPrimops)))) {",
                1,
            ),
            "skip-missing-spec": src.replace(
                "        failures.add(n + \": missing from implemented-specs.tsv\");\n"
                "        continue;",
                "        continue;",
                1,
            ),
            "count-le": src.replace(
                "fromFile.size() != fromPrimops.size() || specs.size() != fromFile.size()",
                "fromFile.size() > fromPrimops.size() || specs.size() > fromFile.size()",
                1,
            ),
            "filter-spark": src.replace(
                '!n.startsWith("__test_")',
                '!n.startsWith("__test_") && !n.equals("spark#")',
                1,
            ),
        }
        for name, mutated in mutants.items():
            self.assertNotEqual(mutated, src, name)
            result = run_probe(mutated)
            self.assertNotEqual(result.returncode, 0, name + "\n" + result.stdout + result.stderr)


if __name__ == "__main__":
    unittest.main()
