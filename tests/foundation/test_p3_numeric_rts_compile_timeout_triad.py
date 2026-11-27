# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 numeric/rts/concurent COMPILE_TIMEOUT link-lane validation bottleneck.

``scripts/profile_pixel_timeouts.py`` on the ``numeric`` / ``concurrent`` /
``rts`` facets (numeric=66, concurrent=55) shows single-module
frontend+lowering at ~1.9s wall against the 30s per-test deadline, so the
remaining link-lane cost sits in stages the profiler never times. Every
``should_run`` link test pays ``Validation.validateAll`` over the full
~207-document immutable boot snapshot: each document spawned a 256MB-stack
validator thread and re-ran the whole schema pass, ~10.3ms per document
against ~0.39ms for a content hash -- roughly 2.1s of redundant
re-validation per link build inside the 30s budget (measured on real
frontend exports in a warm JVM: 106-118ms cold-memo vs 16-27ms warm-memo
over 5 boot + 1 fresh documents).

The fix memoizes accepted boot-document schema verdicts per process by
content SHA-256 (``BOOT_MEMO`` in
``jvm/compiler/src/ghcjvm/compiler/driver/Validation.java``). The memo is
sound because ``Validator.validate`` is a pure function of the input bytes
(deterministic parse, rules, and evidence minted from the document hash
alone). Fresh documents always run the full validator, refusals throw and
are never memoized, the before/after snapshot fingerprint drift check is
unchanged, and a cold JVM starts with an empty memo -- so both lanes
observe identical verdicts with zero timeout relaxation.

Regression leg: the boot loop consults the content-hash memo and replays
acceptances, the fresh loop still validates unconditionally, only valid
verdicts are memoized, and the per-document deadline plus both snapshot
fingerprints stay in place.

Positive (+) legs: repeated in-process ``validateAll`` calls over one
snapshot all succeed with identical admission, later calls replay the memo
with wide timing margin, swapped-but-valid boot bytes stay accepted
(content-keyed, never path-keyed), and boundary shapes (empty fresh list,
duplicated boot entry) validate.

Negative (-) legs: corrupt boot bytes refuse even with a warm memo, the
same corrupt bytes refuse deterministically on every call (refusals are
never memoized), a restored snapshot is accepted again (no stale verdict),
and an unreadable fresh document refuses closed.
"""

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
VALIDATION = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
              / "driver" / "Validation.java")
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
VALIDATOR_CLASSES = REPO / ".build" / "jvm" / "validator"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

FIXTURES = [
    "frontend/test/scope/ControlSameBA.hs",
    "frontend/test/scope/ReproAlias.hs",
    "conformance/stable/StableEval/StabEval.hs",
    "conformance/stable/StableCycle/D.hs",
    "conformance/stable/StableSelf/StableSelf.hs",
    "frontend/src/GhcJvm/Frontend/Json.hs",
]

PROBE_JAVA = r"""
import ghcjvm.compiler.driver.Diagnostics;
import ghcjvm.compiler.driver.Resources;
import ghcjvm.compiler.driver.Validation;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

public final class Probe {
  public static void main(String[] args) throws Exception {
    Path bootDir = Path.of(args[0]);
    Path freshDir = Path.of(args[1]);
    Map<String, byte[]> snapshot = new HashMap<>();
    for (String op : List.of(args).subList(2, args.length)) {
      String[] parts = op.split(":", 2);
      switch (parts[0]) {
        case "validate" -> {
          List<Path> boot = sortedDocs(bootDir);
          List<Path> fresh = sortedDocs(freshDir);
          Path dummy = bootDir.toAbsolutePath();
          List<Resources.BootDoc> rows = List.of(new Resources.BootDoc(
              boot.isEmpty() ? dummy : boot.get(0).toAbsolutePath(),
              "0000000000000000000000000000000000000000000000000000000000000000"));
          Resources res = new Resources(dummy, dummy, dummy, dummy, dummy,
              dummy, dummy, dummy, dummy, dummy, List.of(), dummy, rows,
              Map.of());
          long start = System.nanoTime();
          try {
            List<Path> all = Validation.validateAll(res, boot, fresh,
                new Diagnostics(), Duration.ofSeconds(120));
            double ms = (System.nanoTime() - start) / 1e6;
            System.out.println("CALL ok ms=" + ms + " returned=" + all.size());
          } catch (Validation.RefusedException e) {
            System.out.println("CALL REFUSED " + firstLine(e.getMessage()));
          }
        }
        case "corrupt-boot" -> {
          Path target = bootDir.resolve(parts[1]);
          snapshot.putIfAbsent(target.toString(), Files.readAllBytes(target));
          byte[] broken = Files.readAllBytes(target);
          broken[0] = (byte) 'X';
          Files.write(target, broken);
          System.out.println("STEP corrupted " + parts[1]);
        }
        case "restore-boot" -> {
          Path target = bootDir.resolve(parts[1]);
          byte[] original = snapshot.get(target.toString());
          if (original == null) {
            throw new IllegalStateException("nothing to restore: " + parts[1]);
          }
          Files.write(target, original);
          System.out.println("STEP restored " + parts[1]);
        }
        case "delete-fresh" -> {
          Files.deleteIfExists(freshDir.resolve(parts[1]));
          System.out.println("STEP deleted " + parts[1]);
        }
        case "dir-fresh" -> {
          // A directory wearing a document name: discovery still lists
          // it, but the validator read fails closed.
          Path target = freshDir.resolve(parts[1]);
          Files.deleteIfExists(target);
          Files.createDirectory(target);
          System.out.println("STEP dirred " + parts[1]);
        }
        default -> throw new IllegalArgumentException("unknown op: " + op);
      }
    }
  }

  private static List<Path> sortedDocs(Path dir) throws Exception {
    List<Path> docs = new ArrayList<>();
    if (Files.isDirectory(dir)) {
      try (var stream = Files.list(dir)) {
        for (Path entry : stream.sorted().toList()) {
          if (entry.getFileName().toString().endsWith(".jstg.json")) {
            docs.add(entry);
          }
        }
      }
    }
    return docs;
  }

  private static String firstLine(String text) {
    int newline = text.indexOf('\n');
    return newline < 0 ? text : text.substring(0, newline);
  }
}
"""


def _have_toolchain():
    return (shutil.which("java") is not None
            and shutil.which("javac") is not None
            and FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)
            and COMPILER_CLASSES.is_dir() and VALIDATOR_CLASSES.is_dir())


def _run(argv, cwd, timeout_s):
    return subprocess.run(
        [str(a) for a in argv], cwd=str(cwd),
        capture_output=True, text=True, timeout=timeout_s)


class BootMemoSourceTest(unittest.TestCase):
    """Regression + negative legs that need only the sources."""

    def test_regression_boot_loop_consults_content_memo(self):
        # Regression: the link-lane boot loop replays accepted schema
        # verdicts by content hash instead of re-running the full
        # ~10ms-per-document validator pass on every build.
        text = VALIDATION.read_text(encoding="utf-8")
        self.assertIn("BOOT_MEMO", text)
        self.assertIn("BOOT_MEMO.get(contentHash)", text)
        self.assertIn("BOOT_MEMO.put(contentHash, result)", text)

    def test_regression_fresh_docs_always_fully_validated(self):
        # Regression: the memo never covers fresh documents -- the
        # untrusted export always runs the full schema validator.
        # Scoped to validateFresh (the compile-only lane): its whole
        # body must validate unconditionally with no memo consult.
        text = VALIDATION.read_text(encoding="utf-8")
        body = text[text.index("public static List<Path> validateFresh("):
                    text.index("public static List<Path> validateAll(")]
        self.assertIn("Validator.validate(bytes)", body)
        self.assertNotIn("BOOT_MEMO", body)

    def test_regression_only_valid_verdicts_memoized(self):
        # Regression: a refusal throws before the memo store, so a
        # corrupt snapshot can never be replayed as accepted later.
        text = VALIDATION.read_text(encoding="utf-8")
        self.assertLess(
            text.index("if (!result.isValid())"),
            text.index("BOOT_MEMO.put(contentHash, result)"))

    def test_regression_deadline_and_drift_pins_intact(self):
        # Regression: the fix keeps every fail-closed bound -- the
        # per-document validator budget on all three loops (fresh lane
        # plus both link-lane loops) and the before/after snapshot
        # fingerprint drift check on both lanes.
        text = VALIDATION.read_text(encoding="utf-8")
        self.assertEqual(text.count("validator-timeout"), 3)
        self.assertEqual(
            len(re.findall(r"fingerprint\(bootDocs\)", text)), 4)
        self.assertIn("library-changed", text)

    def test_negative_memo_is_bounded_lru(self):
        # Negative (-): the per-process memo cannot grow without bound
        # across unrelated builds; eviction only costs re-validation.
        text = VALIDATION.read_text(encoding="utf-8")
        self.assertIn("BOOT_MEMO_CAP", text)
        self.assertIn("removeEldestEntry", text)


@unittest.skipUnless(_have_toolchain(),
                     "boot-memo live legs need java/javac, the built "
                     "frontend+jvm classes")
class BootMemoLiveTest(unittest.TestCase):
    """Live legs: real JSTG snapshot through the fixed validateAll path."""

    def _export(self, root):
        boot = root / "boot"
        fresh = root / "fresh"
        boot.mkdir()
        fresh.mkdir()
        jstg = root / "jstg"
        jstg.mkdir()
        sources = [REPO / f for f in FIXTURES]
        proc = _run([FRONTEND, "--jstg-out", jstg, *sources], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        docs = sorted(jstg.glob("*.jstg.json"))
        self.assertGreaterEqual(len(docs), 6, "frontend produced no corpus")
        for doc in docs[:5]:
            shutil.copy(doc, boot / doc.name)
        shutil.copy(docs[5], fresh / docs[5].name)
        return boot, fresh

    def _probe_classpath(self, root):
        probe = root / "Probe.java"
        probe.write_text(PROBE_JAVA, encoding="utf-8")
        classes = root / "classes"
        classes.mkdir()
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(VALIDATOR_CLASSES)])
        proc = _run(["javac", "-cp", cp, "-d", classes, probe], root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return classes

    def _validate_ops(self, root, boot, fresh, *ops):
        classes = self._probe_classpath(root)
        cp = os.pathsep.join(
            [str(classes), str(COMPILER_CLASSES), str(VALIDATOR_CLASSES)])
        proc = _run(["java", "-Xmx1g", "-cp", cp, "Probe", boot, fresh, *ops],
                    root, 300)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = []
        for line in proc.stdout.splitlines():
            if line.startswith("CALL ok"):
                fields = dict(
                    part.split("=", 1) for part in line.split()[2:])
                calls.append((float(fields["ms"]), int(fields["returned"])))
            elif line.startswith("CALL REFUSED"):
                calls.append(line)
        return calls

    def test_positive_repeated_validation_replays_memo(self):
        # Positive (+): three consecutive link-lane validations over one
        # snapshot all admit the same documents; the warm calls replay
        # the boot memo instead of re-running the schema pass.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot, fresh = self._export(root)
            calls = self._validate_ops(
                root, boot, fresh, "validate", "validate", "validate")
            self.assertEqual(len(calls), 3)
            for call in calls:
                self.assertIsInstance(call, tuple)
            self.assertEqual({call[1] for call in calls}, {6})
            cold = calls[0][0]
            warm = sorted(call[0] for call in calls[1:])
            self.assertLess(
                warm[-1], cold / 2.0,
                "warm validateAll %.1fms not under half of cold %.1fms"
                % (warm[-1], cold))

    def test_positive_swapped_valid_bytes_stay_accepted(self):
        # Positive (+): the memo is keyed on content, never on path -- a
        # boot entry overwritten with different but valid bytes is
        # still accepted (revalidated under its new hash).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot, fresh = self._export(root)
            names = sorted(p.name for p in boot.glob("*.jstg.json"))
            victim = boot / names[0]
            donor = boot / names[1]
            victim.write_bytes(donor.read_bytes())
            calls = self._validate_ops(root, boot, fresh, "validate")
            self.assertEqual(len(calls), 1)
            self.assertIsInstance(calls[0], tuple)
            self.assertEqual(calls[0][1], 6)

    def test_positive_boundary_shapes_validate(self):
        # Positive (+) boundary: an empty fresh list (pure snapshot
        # validation) and a duplicated boot entry (intra-run replay)
        # both validate instead of tripping the memo machinery.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot, fresh = self._export(root)
            for extra in fresh.glob("*.jstg.json"):
                extra.unlink()
            names = sorted(p.name for p in boot.glob("*.jstg.json"))
            shutil.copy(boot / names[0], boot / ("dup-" + names[0]))
            calls = self._validate_ops(root, boot, fresh, "validate")
            self.assertEqual(len(calls), 1)
            self.assertIsInstance(calls[0], tuple)
            self.assertEqual(calls[0][1], 6)

    def test_negative_corrupt_boot_refuses_with_warm_memo(self):
        # Negative (-): corrupt boot bytes refuse even though the memo
        # already holds an acceptance for the previous bytes -- the
        # lookup key is the current content hash, so changed bytes
        # always run the full validator.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot, fresh = self._export(root)
            name = sorted(p.name for p in boot.glob("*.jstg.json"))[0]
            calls = self._validate_ops(
                root, boot, fresh, "validate", "corrupt-boot:" + name,
                "validate")
            self.assertEqual(len(calls), 2)
            self.assertIsInstance(calls[0], tuple)
            self.assertIsInstance(calls[1], str)
            self.assertIn("validator-refused", calls[1])

    def test_negative_refusal_never_memoized(self):
        # Negative (-): the same corrupt bytes refuse deterministically
        # on every call -- a refusal is never stored, so the verdict
        # can never flip to accepted while the bytes stay corrupt.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot, fresh = self._export(root)
            name = sorted(p.name for p in boot.glob("*.jstg.json"))[0]
            calls = self._validate_ops(
                root, boot, fresh, "corrupt-boot:" + name,
                "validate", "validate")
            self.assertEqual(len(calls), 2)
            for call in calls:
                self.assertIsInstance(call, str)
                self.assertIn("validator-refused", call)

    def test_negative_restore_after_refusal_accepted(self):
        # Negative (-) content-key proof: restoring the valid bytes
        # after a refusal is accepted again -- no stale refusal sticks
        # to the path, and no stale acceptance skips the corrupt bytes.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot, fresh = self._export(root)
            name = sorted(p.name for p in boot.glob("*.jstg.json"))[0]
            calls = self._validate_ops(
                root, boot, fresh, "validate", "corrupt-boot:" + name,
                "validate", "restore-boot:" + name, "validate")
            self.assertEqual(len(calls), 3)
            self.assertIsInstance(calls[0], tuple)
            self.assertIsInstance(calls[1], str)
            self.assertIn("validator-refused", calls[1])
            self.assertIsInstance(calls[2], tuple)
            self.assertEqual(calls[2][1], 6)

    def test_negative_unreadable_fresh_refuses_closed(self):
        # Negative (-): a fresh entry that cannot be read as a document
        # (a directory wearing a document name) refuses closed instead
        # of compiling past it.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            boot, fresh = self._export(root)
            name = next(iter(p.name for p in fresh.glob("*.jstg.json")))
            calls = self._validate_ops(
                root, boot, fresh, "dir-fresh:" + name, "validate")
            self.assertEqual(len(calls), 1)
            self.assertIsInstance(calls[0], str)
            self.assertIn("library-unreadable", calls[0])


if __name__ == "__main__":
    unittest.main()
