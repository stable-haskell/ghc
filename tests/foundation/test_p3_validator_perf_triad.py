# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Slot 3 P1/P3 validator[full] cold-link fix.

Remediates the ``validator[full]`` structural cold-link bottleneck (Slot 10
measured ``122.7s`` cold receipt-less on real testsuite programs: hundreds of
``FAIL:COMPILE_TIMEOUT`` rows): every program re-parsed and re-validated the
same unchanged boot/app closure documents from scratch, and every identity
node paid five full schema validations (one per identity kind).

Repair (general, two principles, both inside ``jvm/validator``):

* ``Validator`` memoizes whole-document outcomes by the SHA-256 of the
  snapshotted input bytes (bounded LRU, findings plus evidence only, never
  document trees). Validation is a pure function of the input bytes, so a
  repeat returns the identical ``Validation`` object: every semantic and
  malformed-input refusal is preserved bit-for-bit while a full closure
  revalidation collapses to one hash plus a lookup per document.
* ``Structure.identity`` probes the discriminated kind (``closestIdentity``)
  first and returns early only when it validates and is allowed; anything
  else runs the exact legacy five-kind scan. The probe is pure, so the
  fall-through verdicts are unchanged while the common valid case drops
  from five schema checks to one.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the failing-first pins are the source shapes themselves.
  The memo (``MEMO``/``memoGet``/``memoPut`` plus ``Note [Validator content
  memo]``) and the discriminated fast path (``allowed.contains(guess)``)
  are absent pre-fix, so these legs fail on the pre-fix tree and pass
  after. The repeat-timing leg also fails pre-fix (repeats cost ~10x the
  cold run) and passes after (repeats collapse to hashing).
* positive (+): valid behaviour. A Java probe validates every valid
  ``jstg2`` fixture twice: verdicts, findings, and evidence are identical
  across passes, and one evidence string binds the exact document SHA-256.
  A repeat-timing leg bounds memoized repeats against the cold run.
* negative (-): fail-closed behaviour. Malformed inputs (empty, non-JSON,
  non-object JSON, v1-bundle magic, non-canonical bytes, truncation, and a
  duplicated top binder) refuse with findings and no evidence, identically
  across three repeats each: the memo never mints, weakens, or relabels a
  refusal.
"""

from __future__ import annotations

import hashlib
import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

VALIDATOR_JAVA = ROOT / "jvm/validator/src/ghcjvm/validator/Validator.java"
STRUCTURE_JAVA = ROOT / "jvm/validator/src/ghcjvm/validator/Structure.java"
FIXTURES = ROOT / "jstg2/fixtures"

# Regression pins: memo + fast-path shapes, absent on the pre-fix tree.
REGRESSION_MEMO_FIELDS = ("MEMO_CAPACITY", "memoGet", "memoPut")
REGRESSION_MEMO_NOTE = "Note [Validator content memo]"
REGRESSION_FAST_PATH = "allowed.contains(guess)"

# Lane/cluster tokens that must never appear in the repaired production
# files (INV-TEST-004 generality: the fix keys on content bytes and schema
# discriminators only). The triad module itself names them; the production
# diff must not.
FORBIDDEN_PRODUCTION_TOKENS = (
    "testsuite-pixel",
    "codeGen",
    "typecheck",
    "COMPILE_TIMEOUT",
    "T25198",
    "rts/T25198",
    "link-lane",
    "nofib",
)

PROBE_JAVA = """\
import ghcjvm.validator.Finding;
import ghcjvm.validator.Validation;
import ghcjvm.validator.Validator;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;

public final class P3ValidatorPerfProbe {
  static String sha(byte[] data) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(data));
  }

  static String fhash(Validation v) throws Exception {
    StringBuilder sb = new StringBuilder();
    for (Finding f : v.findings()) {
      sb.append(f.rule()).append('\\0').append(f.path()).append('\\0').append(f.message()).append('\\n');
    }
    return sha(sb.toString().getBytes(java.nio.charset.StandardCharsets.UTF_8));
  }

  static String ev(Validation v) {
    return v.evidence().orElse("NONE");
  }

  public static void main(String[] a) throws Exception {
    switch (a[0]) {
      case "sweep" -> sweep(Path.of(a[1]));
      case "repeat" -> repeat(Path.of(a[1]), Integer.parseInt(a[2]));
      case "neg" -> neg(Path.of(a[1]), Path.of(a[2]));
      default -> throw new IllegalArgumentException("mode");
    }
  }

  static void sweep(Path dir) throws Exception {
    List<Path> files = new ArrayList<>();
    try (var s = Files.list(dir)) {
      s.filter(p -> p.toString().endsWith(".json")).sorted().forEach(files::add);
    }
    List<String> first = new ArrayList<>();
    long t0 = System.nanoTime();
    for (Path p : files) {
      byte[] data = Files.readAllBytes(p);
      Validation v = Validator.validate(data);
      first.add(p.getFileName() + " valid=" + v.isValid() + " findings=" + v.findings().size()
          + " fhash=" + fhash(v) + " ev=" + ev(v));
    }
    long sweep1 = System.nanoTime() - t0;
    t0 = System.nanoTime();
    for (int i = 0; i < files.size(); i++) {
      Path p = files.get(i);
      byte[] data = Files.readAllBytes(p);
      Validation v = Validator.validate(data);
      String row = p.getFileName() + " valid=" + v.isValid() + " findings=" + v.findings().size()
          + " fhash=" + fhash(v) + " ev=" + ev(v);
      if (!row.equals(first.get(i))) {
        throw new AssertionError("memo changed verdict for " + p.getFileName());
      }
    }
    long sweep2 = System.nanoTime() - t0;
    for (String row : first) {
      System.out.println("ROW " + row);
    }
    System.out.println("SWEEP files=" + files.size()
        + " sweep1ms=" + sweep1 / 1_000_000.0 + " sweep2ms=" + sweep2 / 1_000_000.0);
    System.out.println("PROBE PASS");
  }

  static void repeat(Path file, int n) throws Exception {
    byte[] data = Files.readAllBytes(file);
    long t0 = System.nanoTime();
    Validation first = Validator.validate(data);
    long cold = System.nanoTime() - t0;
    String fh = fhash(first);
    String e = ev(first);
    t0 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      Validation v = Validator.validate(data);
      if (v.findings().size() != first.findings().size() || !fhash(v).equals(fh) || !ev(v).equals(e)) {
        throw new AssertionError("memo changed verdict on repeat " + i);
      }
    }
    long total = System.nanoTime() - t0;
    System.out.println("REPEAT file=" + file.getFileName() + " n=" + n
        + " valid=" + first.isValid() + " findings=" + first.findings().size()
        + " coldms=" + cold / 1_000_000.0 + " repeatms=" + total / 1_000_000.0);
    System.out.println("PROBE PASS");
  }

  static void neg(Path validFile, Path tamperedFile) throws Exception {
    byte[] valid = Files.readAllBytes(validFile);
    byte[] spaced = new byte[valid.length + 1];
    System.arraycopy(valid, 0, spaced, 0, valid.length);
    spaced[valid.length] = ' ';
    byte[][] cases = {
        new byte[0],
        "not json".getBytes(java.nio.charset.StandardCharsets.UTF_8),
        "[1,2]".getBytes(java.nio.charset.StandardCharsets.UTF_8),
        "GHC-JVM-ADAPTER-BUNDLE-v0\\n{}".getBytes(java.nio.charset.StandardCharsets.UTF_8),
        spaced,
        java.util.Arrays.copyOf(valid, valid.length / 2),
        Files.readAllBytes(tamperedFile),
    };
    String[] names = {"empty", "non-json", "non-object", "v1-bundle", "non-canonical", "truncated", "dup-binder"};
    for (int c = 0; c < cases.length; c++) {
      Validation first = Validator.validate(cases[c]);
      if (first.isValid() || !first.evidence().isEmpty()) {
        throw new AssertionError(names[c] + " was not refused");
      }
      String fh = fhash(first);
      for (int i = 0; i < 3; i++) {
        Validation v = Validator.validate(cases[c]);
        if (v.isValid() || !v.evidence().isEmpty() || !fhash(v).equals(fh)
            || v.findings().size() != first.findings().size()) {
          throw new AssertionError(names[c] + " refusal not identical on repeat " + i);
        }
      }
      System.out.println("NEG case=" + names[c] + " findings=" + first.findings().size()
          + " rule0=" + first.findings().get(0).rule() + " identical=true");
    }
    System.out.println("PROBE PASS");
  }
}
"""


def _java_runs() -> tuple[bool, str]:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False, "no java/javac on PATH"
    if not (ROOT / ".build/jvm/validator").is_dir():
        return False, "missing build classes: .build/jvm/validator"
    if not FIXTURES.is_dir():
        return False, "missing fixtures: jstg2/fixtures"
    return True, java


def _run_probe(*args: str) -> subprocess.CompletedProcess[str]:
    tmp = Path(tempfile.mkdtemp(prefix="p3-validator-perf-"))
    src = tmp / "P3ValidatorPerfProbe.java"
    src.write_text(PROBE_JAVA, encoding="utf-8")
    cp = str(ROOT / ".build/jvm/validator")
    compile_proc = subprocess.run(
        ["javac", "-cp", cp, "-d", str(tmp), str(src)],
        capture_output=True, text=True, timeout=180, cwd=str(ROOT))
    assert compile_proc.returncode == 0, "probe javac failed:\n" + compile_proc.stderr[-2000:]
    return subprocess.run(
        ["java", "-Xmx2g", "-cp", cp + ":" + str(tmp), "P3ValidatorPerfProbe", *args],
        capture_output=True, text=True, timeout=300, cwd=str(ROOT))


def _largest_valid_fixture() -> Path:
    best: Path | None = None
    for cand in sorted(FIXTURES.glob("pos.*.json")):
        if best is None or cand.stat().st_size > best.stat().st_size:
            best = cand
    assert best is not None, "no pos fixtures"
    return best


def _dup_binder_doc() -> Path:
    """A valid fixture with one top-level binding duplicated (V3.2 refusal).

    Re-emitted with sorted keys and compact separators; whatever rule fires
    (V3.2 on canonical bytes, V1.1 otherwise), the refusal must be
    deterministic and repeat-identical.
    """
    src = _largest_valid_fixture()
    doc = json.loads(src.read_text(encoding="utf-8"))
    assert isinstance(doc.get("bindings"), list) and doc["bindings"], "fixture has no bindings"
    doc["bindings"] = [doc["bindings"][0], doc["bindings"][0]]
    text = json.dumps(doc, sort_keys=True, separators=(",", ":"), ensure_ascii=False)
    tmp = Path(tempfile.mkdtemp(prefix="p3-validator-dup-")) / "dup-binder.json"
    tmp.write_bytes(text.encode("utf-8"))
    return tmp


class RegressionSourceShape(unittest.TestCase):
    """Regression pins: the memo + fast-path shapes fail on the pre-fix tree."""

    def test_validator_memo_present(self) -> None:
        text = VALIDATOR_JAVA.read_text(encoding="utf-8")
        for pin in REGRESSION_MEMO_FIELDS:
            self.assertIn(pin, text, "regression: memo shape missing (pre-fix tree): " + pin)
        self.assertIn(REGRESSION_MEMO_NOTE, text, "regression: memo Note missing")

    def test_validator_memo_wired(self) -> None:
        text = VALIDATOR_JAVA.read_text(encoding="utf-8")
        self.assertIn("memoGet(key)", text, "regression: memo lookup missing")
        self.assertIn("memoPut(key", text, "regression: memo store missing")

    def test_identity_fast_path_present(self) -> None:
        text = STRUCTURE_JAVA.read_text(encoding="utf-8")
        self.assertIn("closestIdentity(node)", text, "regression: discriminated probe missing")
        self.assertIn(REGRESSION_FAST_PATH, text, "regression: fast-path guard missing")

    def test_no_lane_special_casing(self) -> None:
        """Generality (INV-TEST-004): no lane/cluster tokens in production."""
        for path in (VALIDATOR_JAVA, STRUCTURE_JAVA):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_PRODUCTION_TOKENS:
                self.assertNotIn(token, text,
                                 "adversarial: lane token in " + path.name + ": " + token)


class PositiveMemoizedValidation(unittest.TestCase):
    """Positive (+) legs: identical verdicts/evidence across memoized passes."""

    def test_sweep_verdicts_identical(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("positive leg unavailable: " + java_or_reason)
        proc = _run_probe("sweep", str(FIXTURES))
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stdout[-3000:] + proc.stderr[-2000:])
        self.assertIn("PROBE PASS", proc.stdout)
        rows = [ln for ln in proc.stdout.splitlines() if ln.startswith("ROW ")]
        self.assertGreater(len(rows), 200, "sweep covered too few fixtures")
        valid_rows = [ln for ln in rows if " valid=true" in ln]
        self.assertGreater(len(valid_rows), 20, "sweep accepted too few fixtures")

    def test_evidence_binds_document_sha(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("positive leg unavailable: " + java_or_reason)
        target = _largest_valid_fixture()
        digest = hashlib.sha256(target.read_bytes()).hexdigest()
        proc = _run_probe("sweep", str(FIXTURES))
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stdout[-3000:] + proc.stderr[-2000:])
        wanted = "ROW %s valid=true findings=0" % target.name
        hits = [ln for ln in proc.stdout.splitlines() if wanted in ln]
        self.assertEqual(len(hits), 1, "expected one sweep row for " + target.name)
        self.assertIn("doc=sha256:" + digest, hits[0],
                      "evidence does not bind the document bytes")

    def test_repeat_timing_collapses(self) -> None:
        """Timing benchmark: 10 memoized repeats cost at most one cold run.

        Pre-fix the repeats cost ~10x the cold validation (fail); post-fix
        they collapse to hashing plus a lookup (pass with wide margin).
        """
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("timing leg unavailable: " + java_or_reason)
        target = _largest_valid_fixture()
        proc = _run_probe("repeat", str(target), "10")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stdout[-3000:] + proc.stderr[-2000:])
        self.assertIn("PROBE PASS", proc.stdout)
        line = next(ln for ln in proc.stdout.splitlines() if ln.startswith("REPEAT "))
        parts = dict(kv.split("=", 1) for kv in line.split()[1:])
        cold, repeat = float(parts["coldms"]), float(parts["repeatms"])
        self.assertGreater(cold, 0.0, "cold run measured nothing")
        self.assertLessEqual(
            repeat, cold,
            "timing: 10 memoized repeats (%.3fms) exceed one cold run (%.3fms)"
            % (repeat, cold))


class FailClosedIdenticalRefusals(unittest.TestCase):
    """Negative (-) legs: malformed inputs refuse identically, never mint."""

    def test_malformed_refusals_identical(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("negative leg unavailable: " + java_or_reason)
        tampered = _dup_binder_doc()
        proc = _run_probe("neg", str(_largest_valid_fixture()), str(tampered))
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stdout[-3000:] + proc.stderr[-2000:])
        self.assertIn("PROBE PASS", proc.stdout)
        for case in ("empty", "non-json", "non-object", "v1-bundle",
                     "non-canonical", "truncated", "dup-binder"):
            self.assertIn("NEG case=" + case, proc.stdout, "negative leg missing: " + case)
            self.assertIn("identical=true",
                          next(ln for ln in proc.stdout.splitlines()
                               if "NEG case=" + case in ln))


if __name__ == "__main__":
    unittest.main()
