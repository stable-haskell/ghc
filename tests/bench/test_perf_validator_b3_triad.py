# SPDX-License-Identifier: Apache-2.0
"""Validator B3 single-pass/allocation triad (`perf/validator-b3`).

Locks the B3 rewrite of `jvm/validator/src/ghcjvm/validator/` (in-place
rule-key parse, decorate-sort-undecorate `Finding.sorted`, `concat`-only hot
paths with outlined `cold*` refusal builders, pre-sized collections,
single-pass O(N) index builders) against behavior drift while smoking
throughput and the C2 inline-budget shape.

Regression: the committed Java check
(`jvm/validator/test/ghcjvm/validator/PerfValidatorB3Check.java`) re-runs
green under `-Xverify:all` with the exact recorded verdicts, alongside the
two neighboring validator checks; the uncommitted change set stays within
the owned files plus the check and this triad.

Positive (+): minimal documents and module-name variants validate clean
with acceptance evidence; every real-corpus document keeps its exact
pre-change verdict (all valid, evidence present) when the corpus is
present.

Negative (-): empty, non-object, missing-key, non-canonical, truncated,
byte-flipped, and over-deep (past the 100000 depth limit) inputs refuse
deterministically with the recorded rules.

Perf: a full-corpus sweep reports MiB/s against a generous floor, and a
`javap` audit proves zero `invokedynamic` string-concat remains in hot
validator methods (concat sites live only in `cold*` refusal builders and
the refusal-only `Schema.validateBody`/`describe` pair).
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILD_DIR = ROOT / ".build" / "jvm" / "validator"
JAVA_CHECK = (
    ROOT / "jvm" / "validator" / "test" / "ghcjvm" / "validator"
    / "PerfValidatorB3Check.java"
)
NEIGHBOR_CHECKS = [
    ROOT / "jvm" / "validator" / "test" / "ghcjvm" / "validator"
    / "ValidatorCompileSpeedCheck.java",
    ROOT / "jvm" / "validator" / "test" / "ghcjvm" / "validator"
    / "RuleOrderCheck.java",
]
# Owned B3 sources: the whole validator package is owned by this slice.
OWNED = {f"jvm/validator/src/ghcjvm/validator/{n}.java" for n in (
    "Canonical", "Depth", "Evidence", "Finding", "Header", "JstgSchema",
    "Lenient", "Schema", "Semantics", "Structure", "Validation",
    "Validator", "Value")}
ALLOWED_CHANGED = OWNED | {
    "jvm/validator/test/ghcjvm/validator/PerfValidatorB3Check.java",
    "tests/bench/test_perf_validator_b3_triad.py",
}
# Real compiled module outputs (built by scripts/build_testsuite_closure.py
# in the main checkout); read-only here, skipped when absent.
CORPUS = Path(
    "/Users/angerman/Projects/zw3rk/jvm-ghc/.build/testsuite-closure"
)
TEMURIN = Path(
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
)
# Generous smoke floor on inside-JVM validation time (ELAPSED_MS, JVM boot
# excluded). Guards gross collapse, not the release-to-release delta.
FLOOR_MIB_PER_S = 0.25
# Hot methods must carry no string-concat bytecode. Concat sites are allowed
# only in refusal-only code: cold* builders (called solely on the refusal
# branch) plus Schema.validateBody (reachable only from errors(), after the
# message-free isValid probe passes) and Schema.describe (refusal
# diagnostics via coldSchemaError, plus self-recursion).
ALLOW_CONCAT_METHODS = {"validateBody", "describe"}

MINIMAL_TEMPLATE = (
    b'{"bindings":BINDINGS,"constructors":[],"externals":[],'
    b'"format":"jstg",'
    b'"interface":{"hash":"0123456789abcdef0123456789abcdef","imports":[]},'
    b'"module":{"name":"MODULENAME","unit":"u"},"opt":"","opt_flags":[],'
    b'"producer":{"frontend":"f","ghc":"g"},'
    b'"profile":{"jstg_abi":"jstg-2.2-draft","machine_model":"jvm64",'
    b'"profile_id":"p","source_profile":"s","word_bits":64},'
    b'"requires":[],"tycons":[],"version":"2.2-draft"}'
)


def minimal_doc(module: str) -> bytes:
    """A minimal valid document for the named home module."""
    return MINIMAL_TEMPLATE.replace(b"BINDINGS", b"[]").replace(
        b"MODULENAME", module.encode("utf-8"))


def deep_tick_doc(levels: int) -> bytes:
    """A document nesting `levels` tick exprs around one app (over-deep)."""
    ident = (
        b'{"entity":"binding","module":"M3deep","name":"f",'
        b'"ns":"v","unit":"u"}'
    )
    inner = b'{"args":[],"e":"app","fun":' + ident + b'}'
    parts = [b'{"body":'] * levels + [inner]
    parts += [b',"e":"tick","tick":"prof"}'] * levels
    body = b"".join(parts)
    closure = (
        b'{"args":[],"body":' + body + b',"ccs":"current","free":[],'
        b'"kind":"closure","update":"single-entry"}'
    )
    bind = (
        b'{"binder":{"exported":true,"id":' + ident + b',"reps":[]},'
        b'"rhs":' + closure + b'}'
    )
    item = b'{"binds":[' + bind + b'],"kind":"bind","rec":false}'
    return MINIMAL_TEMPLATE.replace(b"BINDINGS", b"[" + item + b"]").replace(
        b"MODULENAME", b"M3deep")


DRIVER = r"""
package sweep;
import ghcjvm.validator.*;
import java.nio.file.*;
import java.util.*;
public final class Sweep {
  public static void main(String[] args) throws Exception {
    long t0 = System.nanoTime();
    for (String a : args) {
      Path p = Path.of(a);
      byte[] data = Files.readAllBytes(p);
      Validation v = Validator.validate(data);
      if (v.isValid()) {
        System.out.println("VALID\t" + p + "\tevidence=" + v.evidence().isPresent());
      } else {
        List<String> rules = new ArrayList<>();
        for (Finding f : v.findings()) rules.add(f.rule());
        System.out.println("REFUSED\t" + p + "\t" + String.join(",", rules));
      }
    }
    long ms = (System.nanoTime() - t0) / 1_000_000;
    System.out.println("ELAPSED_MS\t" + ms);
  }
}
"""


def java_env() -> dict[str, str]:
    env = dict(os.environ)
    java_home = os.environ.get("JAVA_HOME", str(TEMURIN))
    env["JAVA_HOME"] = java_home
    env["PATH"] = str(Path(java_home) / "bin") + os.pathsep + env.get("PATH", "")
    if "SDKROOT" not in env:
        try:
            out = subprocess.run(
                ["xcrun", "--show-sdk-path"], capture_output=True, text=True,
                timeout=60,
            )
            if out.returncode == 0 and out.stdout.strip():
                env["SDKROOT"] = out.stdout.strip()
        except (OSError, subprocess.SubprocessError):
            pass
    return env


def run(*argv: str, timeout: int, cwd: Path | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(a) for a in argv], capture_output=True, text=True,
        timeout=timeout, cwd=str(cwd) if cwd is not None else None,
        env=java_env(),
    )


class PerfValidatorB3TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (BUILD_DIR / "ghcjvm" / "validator" / "Validator.class").is_file():
            proc = run("make", "validator-build-fast", timeout=600, cwd=ROOT)
            if proc.returncode != 0:
                raise unittest.SkipTest(
                    "validator build unavailable:\n" + proc.stderr[-2000:]
                )
        cls.tmp = tempfile.TemporaryDirectory(prefix="validator-b3-triad-")
        cls.work = Path(cls.tmp.name)
        src = cls.work / "sweep" / "Sweep.java"
        src.parent.mkdir(parents=True)
        src.write_text(DRIVER, encoding="utf-8")
        javac = shutil.which("javac", path=java_env()["PATH"])
        if javac is None:
            raise unittest.SkipTest("javac unavailable")
        proc = run(
            javac, "-cp", str(BUILD_DIR), "-d", str(cls.work),
            str(src), timeout=180,
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("driver compile failed:\n" + proc.stderr[-2000:])
        cls.cp = str(BUILD_DIR) + os.pathsep + str(cls.work)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def sweep(self, files: list[Path], timeout: int = 600) -> str:
        proc = run(
            "java", "-Xmx2g", "-cp", self.cp, "sweep.Sweep",
            *[str(f) for f in files], timeout=timeout,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        return proc.stdout

    def verdicts(self, text: str) -> list[str]:
        return sorted(
            ln for ln in text.splitlines()
            if ln.startswith(("VALID", "REFUSED"))
        )

    # ---- Change-scope gate: only owned/check/triad files may differ ----
    def test_scope_owned_files_only(self) -> None:
        proc = run(
            "git", "status", "--porcelain", "--untracked-files=no",
            "--", "jvm", "native-hs", "scripts", "tests",
            timeout=120, cwd=ROOT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        changed = set()
        for line in proc.stdout.splitlines():
            path = line[3:].strip().split(" -> ")[-1].strip('"')
            changed.add(path)
        extra = changed - ALLOWED_CHANGED
        self.assertEqual(extra, set(), f"changes outside B3 scope: {sorted(extra)}")

    # ---- Regression: the committed Java triad re-runs green ----
    def test_regression_java_check_green(self) -> None:
        javac = shutil.which("javac", path=java_env()["PATH"])
        self.assertIsNotNone(javac)
        out = self.work / "check-classes"
        out.mkdir(exist_ok=True)
        for src in [JAVA_CHECK, *NEIGHBOR_CHECKS]:
            self.assertTrue(src.is_file(), f"missing check source: {src}")
            proc = run(
                javac, "-cp", str(BUILD_DIR), "-d", str(out), str(src),
                timeout=180,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for main in (
            "ghcjvm.validator.PerfValidatorB3Check",
            "ghcjvm.validator.ValidatorCompileSpeedCheck",
            "ghcjvm.validator.RuleOrderCheck",
        ):
            proc = run(
                "java", "-Xverify:all", "-Xmx2g", "-cp",
                str(BUILD_DIR) + os.pathsep + str(out), main, timeout=600,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertIn("checks passed", proc.stdout)

    # ---- Positive: valid documents stay valid with evidence ----
    def test_positive_minimal_variants_valid(self) -> None:
        files = []
        for module in ("MainB3t", "M3t", "Mod0"):
            p = self.work / f"{module}.jstg.json"
            p.write_bytes(minimal_doc(module))
            files.append(p)
        stdout = self.sweep(files)
        lines = {ln.split("\t")[1]: ln for ln in self.verdicts(stdout)}
        self.assertEqual(len(lines), len(files))
        for path, line in lines.items():
            self.assertTrue(line.startswith("VALID"), path)
            self.assertIn("evidence=true", line)

    def test_positive_real_corpus_all_valid(self) -> None:
        if not CORPUS.is_dir():
            self.skipTest(f"real corpus absent: {CORPUS}")
        docs = sorted(CORPUS.glob("*.jstg.json"))
        if not docs:
            self.skipTest(f"no .jstg.json under {CORPUS}")
        stdout = self.sweep(docs)
        refused = [ln for ln in stdout.splitlines() if ln.startswith("REFUSED")]
        self.assertEqual(refused, [])
        valid = [ln for ln in stdout.splitlines() if ln.startswith("VALID")]
        self.assertEqual(len(valid), len(docs))
        for ln in valid:
            self.assertIn("evidence=true", ln)

    # ---- Negative: corrupt inputs refuse deterministically ----
    def corrupt_files(self) -> list[Path]:
        d = self.work / "corrupt"
        d.mkdir(exist_ok=True)
        minimal = minimal_doc("MainB3t")
        cases = {
            "empty.jstg.json": b"",
            "array.jstg.json": b"[1,2]",
            "braces.jstg.json": b"{}",
            "space.jstg.json": b" " + minimal,
            "truncated.jstg.json": minimal[: len(minimal) // 2],
            "byteflip.jstg.json": minimal[:10] + b"X" + minimal[11:],
        }
        for name, data in cases.items():
            (d / name).write_bytes(data)
        return [d / name for name in cases]

    def test_negative_corrupt_refusals(self) -> None:
        files = self.corrupt_files()
        stdout = self.sweep(files, timeout=300)
        lines = {ln.split("\t")[1]: ln for ln in stdout.splitlines()
                 if ln.startswith(("VALID", "REFUSED"))}
        self.assertEqual(len(lines), len(files))
        for path, line in lines.items():
            self.assertTrue(line.startswith("REFUSED"), path)
        rules = {Path(p).name: ln.split("\t")[2] for p, ln in lines.items()}
        self.assertEqual(rules["empty.jstg.json"], "V1.3")
        self.assertEqual(rules["array.jstg.json"], "V1.3")
        self.assertTrue(rules["braces.jstg.json"].startswith("V1.2"))
        self.assertEqual(rules["space.jstg.json"], "V1.1")
        self.assertEqual(rules["truncated.jstg.json"], "V1.3")
        self.assertEqual(rules["byteflip.jstg.json"], "V1.3")
        # Determinism: a second sweep reports identical verdicts
        # (ELAPSED_MS timing lines excluded — wall time is not a verdict).
        self.assertEqual(
            self.verdicts(self.sweep(files, timeout=300)), self.verdicts(stdout)
        )

    def test_negative_overdeep_refusal(self) -> None:
        deep = self.work / "deep.jstg.json"
        deep.write_bytes(deep_tick_doc(110001))
        stdout = self.sweep([deep], timeout=600)
        lines = [ln for ln in stdout.splitlines() if ln.startswith("REFUSED")]
        self.assertEqual(len(lines), 1)
        self.assertTrue(lines[0].endswith("\tV1.1"), lines[0])
        self.assertEqual(
            self.verdicts(self.sweep([deep], timeout=600)), self.verdicts(stdout)
        )

    # ---- Perf: throughput floor + zero hot string-concat ----
    def test_perf_throughput_floor(self) -> None:
        if not CORPUS.is_dir():
            self.skipTest(f"real corpus absent: {CORPUS}")
        docs = sorted(CORPUS.glob("*.jstg.json"))
        if not docs:
            self.skipTest(f"no .jstg.json under {CORPUS}")
        t0 = time.monotonic()
        stdout = self.sweep(docs)
        wall = time.monotonic() - t0
        elapsed_ms = int(
            [ln for ln in stdout.splitlines()
             if ln.startswith("ELAPSED_MS")][0].split()[1]
        )
        total_bytes = sum(f.stat().st_size for f in docs)
        mib_per_s = (total_bytes / 1048576) / (elapsed_ms / 1000)
        print(
            f"\nvalidator-b3 sweep: {len(docs)} docs, "
            f"{total_bytes / 1048576:.1f} MiB, "
            f"elapsed {elapsed_ms / 1000:.1f}s in-JVM "
            f"(wall {wall:.1f}s) = {mib_per_s:.2f} MiB/s"
        )
        self.assertGreaterEqual(mib_per_s, FLOOR_MIB_PER_S)

    def test_perf_no_hot_string_concat(self) -> None:
        javap = shutil.which("javap", path=java_env()["PATH"])
        self.assertIsNotNone(javap)
        method_re = re.compile(
            r"^  (?:[A-Za-z_$][\w.$]*\s+)*([A-Za-z_$][\w$]*|<init>|<clinit>)\(.*\)\s*;?\s*$"
        )
        offenders: list[str] = []
        class_files = sorted(BUILD_DIR.glob("ghcjvm/validator/*.class"))
        self.assertTrue(class_files, f"no validator classes under {BUILD_DIR}")
        for class_file in class_files:
            dotted = "ghcjvm.validator." + class_file.stem
            proc = run(javap, "-c", "-p", "-cp", str(BUILD_DIR), dotted, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            method = "<top>"
            for line in proc.stdout.splitlines():
                match = method_re.match(line)
                if match and "://" not in line and not line.strip()[:1].isdigit():
                    method = match.group(1)
                if "makeConcat" in line:
                    if method.startswith("cold") or method in ALLOW_CONCAT_METHODS:
                        continue
                    offenders.append(f"{dotted}::{method}")
        self.assertEqual(offenders, [], f"hot string-concat sites: {offenders}")


if __name__ == "__main__":
    unittest.main()
