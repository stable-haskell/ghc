# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for lane ``perf-bytecode-emit-b3``.

Owns ``jvm/compiler/src/ghcjvm/compiler/JarAsm.java`` (B3 slice),
``jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java`` (B3 slice),
``jvm/compiler/src/ghcjvm/compiler/Writer.java`` (rep-name slice),
``jvm/compiler/test/ghcjvm/compiler/PerfBytecodeEmitB3Check.java`` and this
file. ``EmitterSupport.java`` was audited in this pass and needed no change:
every shared descriptor is already a static final, every refusal is already
outlined cold, and no per-emit UTF-8, descriptor, or constant allocation
remains on its paths (pinned by the descriptor-identity and refusal legs in
the Java check).

Compile-time packaging slice (INV-QUAL-006: zero benchmark, symbol, or
constant special-casing — every lane is keyed only on entry shape and rep
kind, every refusal keeps its historical diagnostic):

* ``JarAsm.java``: the fixed manifest bytes are UTF-8-encoded once per JVM
  lifetime (see Note [B3 Hoisted Manifest Bytes]); the hex codec is one
  shared instance; dependency-jar entries are read into exactly-sized
  buffers from the central-directory size (see Note [B3 Presized Dep
  Reads]); the verify listing is presized; the class-presence scans are
  plain loops.
* ``AssembleExecutable.java``: link identity gates scan segments in place
  instead of compiling a regex per call (see Note [B3 Allocation-Free
  Identity Checks]); staged class bytes are read into exactly-sized
  buffers (see Note [B3 Sized Class Reads]).
* ``Writer.java``: lowercase rep spellings are derived once per
  ``Rep.Kind`` and shared (see Note [B3 Hoisted Rep Names]).

Emission is byte-identical: fixed ``ENTRY_TIME`` (2000-01-01T00:00, pinned
by ``JarAsmCheck``) on every entry, the frozen manifest first, sorted
entries, and unchanged refusals throughout.

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* Regression: the pre-change sources lack all four ``Note`` anchors while
  the tree carries them; the Java check pins the hoisted mechanisms
  (manifest exact and stable across calls, defensive copy, shared
  descriptor shapes, per-kind rep spellings) and fails closed on the
  out-of-contract divisor/width lanes.
* Positive (``+``): the committed Java check passes under
  ``-Xverify:all``; two real assemblies of a staged program plus a
  dependency jar are byte-identical (determinism parity, manifest first,
  sorted entries, every timestamp pinned); the digest lane matches an
  independent SHA-256; sized reads round-trip empty, small, and 1 MiB
  payloads; the 200 KiB dep entry merges byte-exactly; the retained
  ``JarAsmCheck`` contract suite still passes.
* Negative (``-``): duplicate, absolute-path, dot-dot, backslash, and
  misplaced-class inputs refuse fail-closed with the historical
  diagnostics; empty inputs, null entries, unreadable and corrupt dep
  jars refuse; a missing staged file refuses as ``IOException``; the
  divisor/width/predicate contracts refuse with pinned reasons.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

JAR_ASM = ROOT / "jvm/compiler/src/ghcjvm/compiler/JarAsm.java"
ASSEMBLE = ROOT / "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java"
WRITER = ROOT / "jvm/compiler/src/ghcjvm/compiler/Writer.java"
EMITTER = ROOT / "jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfBytecodeEmitB3Check.java"

# Positive (+) legs asserted live by the Java check.
POSITIVE_MARKERS = (
    "ok b3emit-positive-determinism-parity",
    "ok b3emit-positive-manifest-first",
    "ok b3emit-positive-manifest-bytes",
    "ok b3emit-positive-entries-sorted",
    "ok b3emit-positive-stamps-pinned",
    "ok b3emit-positive-digest-matches",
    "ok b3emit-positive-dep-big-exact",
    "ok b3emit-positive-dep-manifest-replaced",
    "ok b3emit-positive-dep-signing-stripped",
    "ok b3emit-positive-dep-module-info-stripped",
    "ok b3emit-positive-sized-large",
    "PerfBytecodeEmitB3Check ok",
)

# Negative (-) legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "ok b3emit-negative-duplicate-entry",
    "ok b3emit-negative-dotdot-dep",
    "ok b3emit-negative-backslash-dep",
    "ok b3emit-negative-native-class",
    "ok b3emit-negative-metainf-class",
    "ok b3emit-negative-corrupt-dep",
    "ok b3emit-negative-missing-dep",
    "ok b3emit-negative-quot-zero",
    "ok b3emit-negative-assemble-missing-classes",
)

# Forbidden surface: the slice must not touch the codegen core, the
# optimizer, the driver lanes, or the per-family emitters.
FORBIDDEN_TOUCH = (
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/",
    "jvm/compiler/src/ghcjvm/compiler/driver/",
)

# Benchmark/workload literals that must never appear in the repaired
# compiler path (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "primes", "rfib", "bignum", "nofib",
    "315653", "104729", "1442695040888963407", "6364136223846795005",
)


def _java() -> str | None:
    import os as _os

    home = _os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _build_roots() -> tuple[Path, Path, Path] | None:
    rts = ROOT / ".build/jvm/rts"
    comp = ROOT / ".build/jvm/compiler"
    compt = ROOT / ".build/jvm/compiler-test"
    if rts.is_dir() and comp.is_dir() and compt.is_dir():
        return rts, comp, compt
    return None


def _run_java(main: str, *args: str) -> str:
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild first"
    rts, comp, compt = roots
    java = _java()
    assert java is not None, "no JDK available"
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx1g", "-XX:ActiveProcessorCount=4",
         "-cp", str(rts) + ":" + str(comp) + ":" + str(compt), main, *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the hoisted mechanisms are present (fail pre-fix)."""

    def test_notes_and_hoists_present(self) -> None:
        per_file = (
            (JAR_ASM, ("Note [B3 Hoisted Manifest Bytes]",
                       "Note [B3 Presized Dep Reads]",
                       "MANIFEST_BYTES", "hasClassEntry")),
            (ASSEMBLE, ("Note [B3 Allocation-Free Identity Checks]",
                        "Note [B3 Sized Class Reads]",
                        "readSizedBytes", "everySegmentValid")),
            (WRITER, ("Note [B3 Hoisted Rep Names]", "KIND_LOWER")),
        )
        for path, tokens in per_file:
            text = path.read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, f"{path.name} lacks {token}")

    def test_note_anchors_bidirectional(self) -> None:
        for note, src in (
            ("Note [B3 Hoisted Manifest Bytes]", JAR_ASM),
            ("Note [B3 Presized Dep Reads]", JAR_ASM),
            ("Note [B3 Allocation-Free Identity Checks]", ASSEMBLE),
            ("Note [B3 Sized Class Reads]", ASSEMBLE),
            ("Note [B3 Hoisted Rep Names]", WRITER),
        ):
            text = src.read_text(encoding="utf-8")
            self.assertGreaterEqual(text.count(note), 2, f"{note} anchor")
        check_text = CHECK.read_text(encoding="utf-8")
        for see in (
            "See Note [B3 Hoisted Manifest Bytes]",
            "See Note [B3 Presized Dep Reads]",
            "See Note [B3 Allocation-Free Identity Checks]",
            "See Note [B3 Sized Class Reads]",
            "See Note [B3 Hoisted Rep Names]",
        ):
            self.assertIn(see, check_text, see)

    def test_forbidden_files_untouched(self) -> None:
        run = subprocess.run(
            ["git", "status", "--porcelain"], cwd=str(ROOT),
            capture_output=True, text=True, timeout=60)
        self.assertEqual(run.returncode, 0, run.stderr[-1000:])
        touched = []
        for line in run.stdout.splitlines():
            path = line[3:] if len(line) > 3 else ""
            if " -> " in path:
                path = path.split(" -> ", 1)[1]
            path = path.strip('"')
            if path:
                touched.append(path)
        self.assertTrue(touched, "expected working-tree changes for this slice")
        for forbidden in FORBIDDEN_TOUCH:
            for name in touched:
                self.assertFalse(name == forbidden or name.startswith(forbidden),
                                 f"forbidden file touched: {name}")
        for name in touched:
            self.assertFalse(name.endswith("Family.java"),
                             f"family emitter touched: {name}")
            self.assertNotEqual(name,
                                "jvm/compiler/src/ghcjvm/compiler/Codegen.java")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (JAR_ASM, ASSEMBLE, WRITER, EMITTER, CHECK):
            text = path.read_text(encoding="utf-8")
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, text, f"{path.name} mentions {lit}")

    def test_no_new_product_flags(self) -> None:
        for path in (JAR_ASM, ASSEMBLE, WRITER, CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("System.getenv", text, path.name)
            self.assertNotIn('Boolean.getBoolean("ghcjvm', text, path.name)


class PositiveDeterminismLaws(unittest.TestCase):
    """Positive (+): determinism and manifest laws, independent of timing."""

    def test_manifest_is_frozen_and_first(self) -> None:
        text = JAR_ASM.read_text(encoding="utf-8")
        self.assertIn('LocalDateTime.of(2000, 1, 1, 0, 0)', text)
        self.assertIn('writeEntry(zip, MANIFEST_PATH, manifestBytes())', text)

    def test_deterministic_zip_law(self) -> None:
        # Sorting plus fixed timestamps is what makes rebuilds
        # byte-identical; the live parity leg runs in the Java check.
        text = JAR_ASM.read_text(encoding="utf-8")
        self.assertIn("new TreeMap<>()", text)
        self.assertIn("ENTRY_TIME", text)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal contracts stay fail-closed by construction."""

    def test_no_silent_shadowing_by_construction(self) -> None:
        text = JAR_ASM.read_text(encoding="utf-8")
        self.assertIn("duplicate zip entry", text)
        self.assertIn("escapes the jar root", text)
        self.assertIn("outside the rooted class tree", text)

    def test_no_trust_in_foreign_metadata(self) -> None:
        text = JAR_ASM.read_text(encoding="utf-8")
        self.assertIn("isStaleSignature", text)
        self.assertIn("isModuleInfo", text)

    def test_java_check_names_every_negative_leg(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        for marker in NEGATIVE_MARKERS:
            leg = marker[len("ok b3emit-negative-"):]
            self.assertIn('"' + leg + '"', text, leg)


class JavaTriadChecks(unittest.TestCase):
    """Live legs: the new check plus the retained JarAsm contract suite."""

    def test_perf_bytecode_emit_b3_live(self) -> None:
        if _java() is None or _build_roots() is None:
            self.skipTest("no JDK build available")
        out = _run_java("ghcjvm.compiler.PerfBytecodeEmitB3Check")
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out)
        self.assertNotIn("FAIL", out)

    def test_retained_jarasm_contracts_live(self) -> None:
        # The pre-existing JarAsm/EntryRecord contract suite still passes
        # against the B3 emission path (manifest, timestamps, refusals,
        # rebuild identity, opaque passthrough).
        if _java() is None or _build_roots() is None:
            self.skipTest("no JDK build available")
        fixtures = ROOT / "jvm/compiler/test/ghcjvm/compiler/fixtures/jarasm"
        out = _run_java("ghcjvm.compiler.JarAsmCheck", str(fixtures))
        self.assertIn("JarAsmCheck PASS", out)
        self.assertNotIn("FAILURES", out)


if __name__ == "__main__":
    unittest.main()
