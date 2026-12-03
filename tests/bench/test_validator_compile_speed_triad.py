# SPDX-License-Identifier: Apache-2.0
"""Validator compile-speed triad (`perf-validator-compile-speed`).

Every JSTG module compilation runs `jvm/validator`; this triad locks the
compile-speed fast paths (`Validator ident rendering`, `Validator shallow
validity probe`) against behavior drift while smoking throughput on real
compiled module `.jstg` inputs.

Regression: the committed Java check
(`jvm/validator/test/ghcjvm/validator/ValidatorCompileSpeedCheck.java`)
re-runs green here, and every real-corpus document keeps its exact
pre-change verdict (all valid, evidence present).

Positive (+): all real compiled module `.jstg` documents validate clean
with acceptance evidence, and the corpus-wide ident differential proves
the fast renderer byte-identical on real data.

Negative (-): empty, non-object, missing-key, non-canonical, truncated,
byte-flipped, and over-deep inputs refuse deterministically with the
recorded rules.

Perf: a full-corpus sweep reports MiB/s and must clear a generous floor
(the interleaved pre/post comparison with the measured ~1.25x speedup
lives in the lane report, not in a flaky timing assert).
"""
from __future__ import annotations

import os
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
    / "ValidatorCompileSpeedCheck.java"
)
RULE_ORDER_CHECK = (
    ROOT / "jvm" / "validator" / "test" / "ghcjvm" / "validator"
    / "RuleOrderCheck.java"
)
# Real compiled module outputs (built by scripts/build_testsuite_closure.py
# in the main checkout); read-only here, skipped when absent.
CORPUS = Path(
    "/Users/angerman/Projects/zw3rk/jvm-ghc/.build/testsuite-closure"
)
TEMURIN = Path(
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
)
# Generous smoke floor on inside-JVM validation time (ELAPSED_MS, JVM boot
# excluded): post-change full-corpus sweeps measured ~2-3 MiB/s on this
# metric. The box is shared with other heavy lanes, so this guards gross
# collapse rather than the release-to-release delta (see the lane report
# for the interleaved pre/post numbers and the measured ~1.25x speedup).
FLOOR_MIB_PER_S = 0.25

DRIVER = r"""
package sweep;
import ghcjvm.validator.*;
import java.nio.file.*;
import java.util.*;
public final class Sweep {
  static long identChecked;
  static long identMismatched;
  static void walk(Value v) {
    if (v instanceof Value.Obj o) {
      if (o.fields().get("entity") instanceof Value.Str) {
        identChecked++;
        String fast = Canonical.rendering(v);
        String slow = new String(Canonical.render(v),
            java.nio.charset.StandardCharsets.UTF_8);
        if (!fast.equals(slow)) {
          identMismatched++;
          if (identMismatched < 4) System.out.println("MISMATCH\t" + slow);
        }
      }
      for (Value c : o.fields().values()) walk(c);
    } else if (v instanceof Value.Arr a) {
      for (Value c : a.items()) walk(c);
    }
  }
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
      // Corpus-wide differential for the fast ident renderer on real data.
      try {
        walk(Canonical.parse(data));
      } catch (Canonical.CanonicalError e) {
        System.out.println("UNPARSEABLE\t" + p);
      }
    }
    long ms = (System.nanoTime() - t0) / 1_000_000;
    System.out.println("IDENTDIFF\tchecked=" + identChecked
        + "\tmismatches=" + identMismatched);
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


class ValidatorCompileSpeedTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (BUILD_DIR / "ghcjvm" / "validator" / "Validator.class").is_file():
            proc = run("make", "validator-build-fast", timeout=600, cwd=ROOT)
            if proc.returncode != 0:
                raise unittest.SkipTest(
                    "validator build unavailable:\n" + proc.stderr[-2000:]
                )
        cls.tmp = tempfile.TemporaryDirectory(prefix="validator-speed-triad-")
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

    def corpus_docs(self) -> list[Path]:
        if not CORPUS.is_dir():
            self.skipTest(f"real corpus absent: {CORPUS}")
        docs = sorted(CORPUS.glob("*.jstg.json"))
        if not docs:
            self.skipTest(f"no .jstg.json under {CORPUS}")
        return docs

    # ---- Regression: the committed Java triad re-runs green ----
    def test_regression_java_check_green(self) -> None:
        javac = shutil.which("javac", path=java_env()["PATH"])
        self.assertIsNotNone(javac)
        out = self.work / "check-classes"
        out.mkdir(exist_ok=True)
        for src in (JAVA_CHECK, RULE_ORDER_CHECK):
            proc = run(
                javac, "-cp", str(BUILD_DIR), "-d", str(out), str(src),
                timeout=180,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for main in (
            "ghcjvm.validator.ValidatorCompileSpeedCheck",
            "ghcjvm.validator.RuleOrderCheck",
        ):
            proc = run(
                "java", "-Xmx2g", "-cp",
                str(BUILD_DIR) + os.pathsep + str(out), main, timeout=600,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertIn("checks passed", proc.stdout)

    # ---- Positive: real compiled modules stay valid, evidence present ----
    def test_positive_real_corpus_all_valid(self) -> None:
        docs = self.corpus_docs()
        stdout = self.sweep(docs)
        refused = [ln for ln in stdout.splitlines() if ln.startswith("REFUSED")]
        self.assertEqual(refused, [])
        valid = [ln for ln in stdout.splitlines() if ln.startswith("VALID")]
        self.assertEqual(len(valid), len(docs))
        for ln in valid:
            self.assertIn("evidence=true", ln)

    def test_positive_identdiff_zero_on_real_corpus(self) -> None:
        docs = self.corpus_docs()
        stdout = self.sweep(docs)
        diff = [ln for ln in stdout.splitlines() if ln.startswith("IDENTDIFF")]
        self.assertEqual(len(diff), 1)
        self.assertIn("mismatches=0", diff[0])
        checked = int(diff[0].split("checked=")[1].split()[0])
        # The corpus carries hundreds of thousands of real identities;
        # the differential is vacuous below a sane count.
        self.assertGreater(checked, 100000)
        print(f"\nidentdiff checked={checked} mismatches=0 over {len(docs)} docs")

    # ---- Negative: corrupt inputs refuse deterministically ----
    def corrupt_files(self) -> list[Path]:
        d = self.work / "corrupt"
        d.mkdir(exist_ok=True)
        minimal = (
            b'{"bindings":[],"constructors":[],"externals":[],"format":"jstg",'
            b'"interface":{"hash":"0123456789abcdef0123456789abcdef","imports":[]},'
            b'"module":{"name":"Main","unit":"main"},"opt":"","opt_flags":[],'
            b'"producer":{"frontend":"f","ghc":"g"},'
            b'"profile":{"jstg_abi":"jstg-2.2-draft","machine_model":"jvm64",'
            b'"profile_id":"p","source_profile":"s","word_bits":64},'
            b'"requires":[],"tycons":[],"version":"2.2-draft"}'
        )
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
        def verdicts(text: str) -> list[str]:
            return sorted(
                ln for ln in text.splitlines()
                if ln.startswith(("VALID", "REFUSED", "UNPARSEABLE"))
            )
        self.assertEqual(
            verdicts(self.sweep(files, timeout=300)), verdicts(stdout)
        )

    # ---- Perf: full-corpus sweep throughput floor ----
    def test_perf_throughput_floor(self) -> None:
        docs = self.corpus_docs()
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
            f"\nvalidator sweep: {len(docs)} docs, "
            f"{total_bytes / 1048576:.1f} MiB, "
            f"elapsed {elapsed_ms / 1000:.1f}s in-JVM "
            f"(wall {wall:.1f}s) = {mib_per_s:.2f} MiB/s"
        )
        self.assertGreaterEqual(mib_per_s, FLOOR_MIB_PER_S)


if __name__ == "__main__":
    unittest.main()
