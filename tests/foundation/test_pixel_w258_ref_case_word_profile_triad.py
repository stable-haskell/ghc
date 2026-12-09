# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w258 REF-case
word-profile gate (``T12433`` unlock).

Defect: live ``pixel`` jobs ``1692``/``1693``/``1694`` refused valid
programs such as ``T12433`` at finished-module verification with
``finished-method refused: REF case mixes a word-frame profile at
collection REF case ...``. ``T12433`` cases on a boxed ``Int`` with
literal ``Int#`` arms::

    f p = case p of
      0 -> return (); ...; _ -> print p

The case resume unboxes the scrutinee (``checkcast Con$W1`` +
``getfield w0`` + ``lstore``, admitted per method by
``checkW1ReadWindows``) and dispatches on the unboxed long (``lload``
+ compare), with unboxed arm arithmetic in long locals. The
``checkRefCaseGroup`` gate in ``ModuleCodeWriter`` banned every
``lload``/``lstore`` in the group, so the valid boxed-REF +
unboxed-arm shape refused at the group gate even though every
per-method gate admits it.

Fix (general, zero new flags): the group gate now bans only genuine
word-frame consumers -- ``Fiber.popW`` and ``Fiber.w`` bank traffic --
in the zero-word REF profile (``incomingW == 0`` and ``savedW == 0``
on every group info), while admitting method-private long locals.
See ``Note [REF case word-frame boundary]`` in ``ModuleCodeWriter``.
Structural REF-vs-WORD checks (entry geometry, resume geometry,
label order, frame edges, foreign owners) and the
``FinishedRefused`` diagnostic are unchanged; a ``popW`` or bank
access that consumes undeclared word-frame state still refuses.

Scope (``INV-TEST-001..004``): this triad pins the verifier slice --
the real ``buildCollection`` gate driven on a T12433-shape method
group, the narrowed source gate, and the neighbouring finished
suites. Full ``T12433`` end-to-end JAR acceptance stays with the
pixel campaign.
"""

from __future__ import annotations

import glob
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

WRITER = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "finished" / "ModuleCodeWriter.java"

BUILD_JVM = ROOT / ".build" / "jvm"
RTS_CLASSES = BUILD_JVM / "rts"
COMPILER_CLASSES = BUILD_JVM / "compiler"
COMPILER_TEST_CLASSES = BUILD_JVM / "compiler-test"

REFUSAL = "REF case mixes a word-frame profile"
NOTE_TITLE = "REF case word-frame boundary"

PROBE_TIMEOUT_S = 120
SUITE_TIMEOUT_S = 600

DRIVER_SOURCE = """\
package ghcjvm.compiler.finished;

import java.lang.classfile.ClassFile;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

public final class W258Probe {
  public static void main(String[] args) throws Exception {
    if (args.length == 0 || args.length % 2 != 0) {
      System.out.println("W258Probe needs method-file pairs");
      System.exit(2);
    }
    for (int g = 0; g < args.length; g += 2) {
      var m0 = FinishedModuleReplay.decode(Files.readString(Path.of(args[g])));
      var m1 = FinishedModuleReplay.decode(Files.readString(Path.of(args[g + 1])));
      var b = m0.binding();
      var spec = new ModuleCodeWriter.ModuleSpec("hs.main.Main",
          List.of(m0, m1), List.of(b, b),
          List.of(), List.of(), List.of(), 0, "Main", List.of());
      try {
        byte[] bytes = ModuleCodeWriter.buildCollection(spec);
        var names = new ArrayList<String>();
        for (var m : ClassFile.of().parse(bytes).methods()) {
          names.add(m.methodName().stringValue());
        }
        Collections.sort(names);
        System.out.println("VERDICT pair" + (g / 2) + ": ADMIT bytes="
            + bytes.length + " methods=" + names);
      } catch (FinishedModuleReplay.FinishedRefused e) {
        System.out.println(
            "VERDICT pair" + (g / 2) + ": REFUSE: " + e.getMessage());
      }
    }
  }
}
"""


def _runs_ok(argv: list[str]) -> bool:
    """True when the binary runs ``-version`` cleanly (offline-safe)."""
    try:
        proc = subprocess.run(
            argv, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=30, text=True)
    except (OSError, subprocess.SubprocessError):
        return False
    return proc.returncode == 0


def resolve_toolchain() -> tuple[str, str] | str:
    """Resolve (java, javac) or return a skip reason.

    Order matters: ``JAVA_HOME`` / ``PATH`` first so runs inside an
    active Nix shell never spawn nested ``nix`` evaluations; the Nix
    store lookup and ``nix develop --offline`` are fallbacks only.
    """
    in_nix = bool(os.environ.get("IN_NIX_SHELL"))
    cands: list[str] = []
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cands.append(str(Path(java_home) / "bin" / "java"))
    which_java = shutil.which("java")
    if which_java and which_java not in cands:
        cands.append(which_java)
    cands.extend(sorted(glob.glob("/nix/store/*temurin*/bin/java")))
    for java in cands:
        javac = str(Path(java).parent / "javac")
        if (Path(java).is_file() and Path(javac).is_file()
                and _runs_ok([java, "-version"])):
            return java, javac
    if not in_nix and shutil.which("nix") is not None:
        prefix = ["nix", "develop", "--offline", "--command"]
        if _runs_ok(prefix + ["java", "-version"]):
            return " ".join(prefix + ["java"]), " ".join(prefix + ["javac"])
    return ("no working java/javac: set JAVA_HOME, provide a PATH java, "
            "or make the pinned Temurin store path / nix available")


def have_built(extra: list[Path]) -> str | None:
    """None when the built classes the legs need exist, else a reason."""
    need = [RTS_CLASSES, COMPILER_CLASSES]
    need.extend(extra)
    missing = [str(p) for p in need if not p.is_dir()]
    if missing:
        return "built classes missing (run rts/compiler(-test)-build-fast): " + ", ".join(missing)
    probe = COMPILER_CLASSES / "ghcjvm" / "compiler" / "finished" / "ModuleCodeWriter.class"
    if not probe.is_file():
        return "ModuleCodeWriter not built here"
    return None


BINDING = {"entity": "binding", "unit": "main", "module": "Main",
           "name": "f", "ns": "v"}


def _op(kind: str, **kw) -> dict:
    d = {"op": kind}
    d.update(kw)
    return d


ENTRY_CODE = [
    _op("label", name="e"),
    _op("aload", slot=1),
    _op("ldc_int", value=0),
    _op("ldc_int", value=1),
    _op("invokevirtual", owner="ghcjvm.rts.Fiber", name="reserve",
         descriptor="(II)Z"),
    _op("ifne", target="ok"),
    _op("aload", slot=1),
    _op("invokevirtual", owner="ghcjvm.rts.Fiber", name="reserveFailed",
         descriptor="()I"),
    _op("ireturn"),
    _op("label", name="ok"),
    _op("aload", slot=1),
    _op("aload", slot=0),
    _op("getfield", owner="hs/main/Main", name="infos",
         descriptor="[Lghcjvm/rts/Info;"),
    _op("ldc_int", value=1),
    _op("aaload"),
    _op("invokevirtual", owner="ghcjvm.rts.Fiber", name="pushInfo",
         descriptor="(Lghcjvm/rts/Info;)V"),
    _op("ldc_int", value=0),
    _op("ireturn"),
]


def _resume_code(extra_tail: list[dict] | None = None) -> list[dict]:
    """T12433 shape: bind the boxed scrutinee, W1-unbox window, then
    lload literal dispatch with an unboxed-arithmetic arm."""
    code = [
        _op("label", name="r"),
        _op("aload", slot=1),
        _op("invokevirtual", owner="ghcjvm.rts.Fiber", name="popR",
             descriptor="()Ljava/lang/Object;"),
        _op("pop"),
        _op("aload", slot=1),
        _op("getfield", owner="ghcjvm.rts.Fiber", name="r",
             descriptor="[Ljava/lang/Object;"),
        _op("ldc_int", value=0),
        _op("aaload"),
        _op("astore", slot=2),
        # Exact W1 unbox window (checkW1ReadWindows): bank-fed
        # checkcast Con$W1, getfield w0, bounded lstore.
        _op("aload", slot=1),
        _op("getfield", owner="ghcjvm.rts.Fiber", name="r",
             descriptor="[Ljava/lang/Object;"),
        _op("ldc_int", value=0),
        _op("aaload"),
        _op("checkcast", **{"class": "ghcjvm.rts.Con$W1"}),
        _op("getfield", owner="ghcjvm.rts.Con$W1", name="w0",
             descriptor="J"),
        _op("lstore", slot=3),
        # Literal dispatch on the unboxed long (T12433 arms).
        _op("lload", slot=3),
        _op("ldc_long", value=0),
        _op("lcmp"),
        _op("ifeq", target="isZero"),
        _op("lload", slot=3),
        _op("ldc_long", value=1),
        _op("lcmp"),
        _op("ifeq", target="isOne"),
        _op("ldc_int", value=2),
        _op("ireturn"),
        _op("label", name="isZero"),
        _op("ldc_int", value=0),
        _op("ireturn"),
        _op("label", name="isOne"),
        # Unboxed arm arithmetic: x + 10.
        _op("lload", slot=3),
        _op("ldc_long", value=10),
        _op("ladd"),
        _op("lstore", slot=3),
        _op("ldc_int", value=1),
        _op("ireturn"),
    ]
    if extra_tail:
        code[-1:-1] = extra_tail
    return code


def _method(name: str, index: int, kind: str, formal: int,
            in_w: int, in_r: int, max_locals: int,
            code: list[dict]) -> dict:
    return {
        "binding": dict(BINDING),
        "code": code,
        "descriptor": "(Lghcjvm/rts/Fiber;)I",
        "doc_sha256": "aa" * 32,
        "infos": [{
            "capture_words_full_width": False,
            "formal_arity": formal,
            "incoming_r": in_r,
            "incoming_w": in_w,
            "index": index,
            "kind": kind,
            "name": name,
            "saved_r": 0,
            "saved_w": 0,
        }],
        "max_locals": max_locals,
        "method_schema": 1,
        "name": name,
        "owner": "hs/main/Main",
        "profile": "mplan-method-v1",
        "source_sha256": "bb" * 32,
    }


def method_groups() -> tuple[tuple[dict, dict], tuple[dict, dict], tuple[dict, dict]]:
    """(positive, negative-popW, negative-bank) T12433-shape groups.

    The positive group is the exact T12433 shape: a boxed-REF case
    whose resume unboxes and dispatches with long locals. The
    negatives inject genuine word-frame consumers -- a ``popW`` that
    pops a word the zero-word profile never stages, and ``Fiber.w``
    bank traffic -- into the same resume.
    """
    entry = _method("b0", 0, "function", 1, 0, 1, 2, ENTRY_CODE)
    positive = (entry, _method("b1", 1, "return-point", 1, 0, 1, 5,
                               _resume_code()))
    popw = _method("b1", 1, "return-point", 1, 0, 1, 5, _resume_code([
        _op("aload", slot=1),
        _op("invokevirtual", owner="ghcjvm.rts.Fiber", name="popW",
             descriptor="()J"),
        _op("pop2"),
    ]))
    bank = _method("b1", 1, "return-point", 1, 0, 1, 5, _resume_code([
        _op("aload", slot=1),
        _op("getfield", owner="ghcjvm.rts.Fiber", name="w",
             descriptor="[J"),
        _op("ldc_int", value=0),
        _op("laload"),
        _op("pop2"),
    ]))
    return (positive,
            (dict(entry), popw),
            (dict(entry), bank))


def run_probe(java: str, javac: str, groups) -> list[str]:
    """Compile the temp driver and drive the real gate; one VERDICT
    line per group, in order."""
    cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
    with tempfile.TemporaryDirectory(prefix="w258-triad-") as tmp:
        src = Path(tmp) / "W258Probe.java"
        src.write_text(DRIVER_SOURCE, encoding="utf-8")
        out = Path(tmp) / "classes"
        out.mkdir()
        argv = javac.split() + ["-cp", cp, "-d", str(out), str(src)]
        proc = subprocess.run(
            argv, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=PROBE_TIMEOUT_S, cwd=str(ROOT), text=True)
        if proc.returncode != 0:
            raise AssertionError(
                f"w258 probe driver failed to compile:\n{proc.stdout}")
        files: list[str] = []
        for entry, resume in groups:
            for m in (entry, resume):
                p = Path(tmp) / f"m{len(files)}.json"
                p.write_text(json.dumps(m, sort_keys=True), encoding="utf-8")
                files.append(str(p))
        proc = subprocess.run(
            java.split() + ["-cp", os.pathsep.join([str(out), cp]),
                            "ghcjvm.compiler.finished.W258Probe"] + files,
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=PROBE_TIMEOUT_S, cwd=str(ROOT), text=True)
        if proc.returncode != 0:
            raise AssertionError(
                f"w258 probe driver failed to run:\n{proc.stdout}")
        verdicts = [ln for ln in proc.stdout.splitlines()
                    if ln.startswith("VERDICT pair")]
        if len(verdicts) != len(groups):
            raise AssertionError(
                f"w258 probe lost verdicts:\n{proc.stdout}")
        return verdicts


def run_suite(java: str, main: str) -> tuple[int, str]:
    """Run a neighbouring finished-suite main under -Xverify:all."""
    cp = os.pathsep.join(
        [str(COMPILER_CLASSES), str(COMPILER_TEST_CLASSES), str(RTS_CLASSES)])
    proc = subprocess.run(
        java.split() + ["-Xmx1g", "-Xverify:all", "-cp", cp, main],
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
        timeout=SUITE_TIMEOUT_S, cwd=str(ROOT), text=True)
    return proc.returncode, proc.stdout


class RefCaseWordProfileRegressionTests(unittest.TestCase):
    """Regression leg: the exact T12433 refusal is gone."""

    def test_t12433_shape_group_admits(self) -> None:
        toolchain = resolve_toolchain()
        if isinstance(toolchain, str):
            self.skipTest(toolchain)
        reason = have_built([])
        if reason is not None:
            self.skipTest(reason)
        java, javac = toolchain
        positive, _, _ = method_groups()
        (verdict,) = run_probe(java, javac, [positive])
        self.assertIn("ADMIT", verdict,
                      f"regression: T12433-shape group still refused:\n{verdict}")
        self.assertIn("b0", verdict)
        self.assertIn("b1", verdict)

    def test_emitted_collection_parses(self) -> None:
        toolchain = resolve_toolchain()
        if isinstance(toolchain, str):
            self.skipTest(toolchain)
        reason = have_built([])
        if reason is not None:
            self.skipTest(reason)
        java, javac = toolchain
        positive, _, _ = method_groups()
        (verdict,) = run_probe(java, javac, [positive])
        self.assertRegex(verdict, r"ADMIT bytes=\d+ methods=\[",
                         f"regression: admitted group did not emit:\n{verdict}")


class RefCaseWordProfilePositiveTests(unittest.TestCase):
    """Positive (+) leg: the narrowed gate admits long-local arms."""

    def test_note_pins_boundary(self) -> None:
        text = WRITER.read_text(encoding="utf-8")
        self.assertIn(f"Note [{NOTE_TITLE}]", text,
                      "positive: the lane Note is missing")
        self.assertIn(f"See Note [{NOTE_TITLE}]", text,
                      "positive: the gate lost its See Note cross-reference")

    def test_long_locals_leave_the_gate(self) -> None:
        text = WRITER.read_text(encoding="utf-8")
        gate = text[text.index(REFUSAL) - 700:text.index(REFUSAL)]
        self.assertNotIn('"lload"', gate,
                         "positive: lload still trips the REF group gate")
        self.assertNotIn('"lstore"', gate,
                         "positive: lstore still trips the REF group gate")

    def test_word_frame_consumers_stay_in_the_gate(self) -> None:
        text = WRITER.read_text(encoding="utf-8")
        gate = text[text.index(REFUSAL) - 700:text.index(REFUSAL)]
        self.assertIn('"popW"', gate,
                      "positive: popW left the REF group gate")
        self.assertIn('"w"', gate,
                      "positive: Fiber.w left the REF group gate")

    def test_neighbouring_suites_stay_green(self) -> None:
        toolchain = resolve_toolchain()
        if isinstance(toolchain, str):
            self.skipTest(toolchain)
        reason = have_built([COMPILER_TEST_CLASSES])
        if reason is not None:
            self.skipTest(reason)
        java, _ = toolchain
        code, out = run_suite(java, "ghcjvm.compiler.finished.ModuleCodeWriterCheck")
        self.assertEqual(code, 0, f"positive: writer suite failed:\n{out}")
        self.assertIn("373 checks passed", out)
        code, out = run_suite(
            java, "ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(code, 0, f"positive: replay suite failed:\n{out}")
        self.assertIn("failures=0", out)


class RefCaseWordProfileNegativeTests(unittest.TestCase):
    """Negative (-) leg: genuine mixed-profile corruption fails closed."""

    def test_refusal_diagnostic_is_unchanged(self) -> None:
        text = WRITER.read_text(encoding="utf-8")
        self.assertIn(REFUSAL, text,
                      "negative: the mixed-profile refusal diagnostic is gone")
        self.assertIn(f"{REFUSAL} at ", text,
                      "negative: the refusal lost its collection context")

    def test_structural_geometry_gates_are_intact(self) -> None:
        text = WRITER.read_text(encoding="utf-8")
        for marker in ("REF case entry geometry disagrees",
                       "REF case resume geometry disagrees",
                       "REF case labels are not one ordered group",
                       "REF case resume has a foreign frame owner",
                       "REF case resume frame edges are not the complete owned label set"):
            self.assertIn(marker, text,
                          f"negative: structural REF guard lost: {marker}")

    def test_popw_and_bank_traffic_refuse_at_runtime(self) -> None:
        toolchain = resolve_toolchain()
        if isinstance(toolchain, str):
            self.skipTest(toolchain)
        reason = have_built([])
        if reason is not None:
            self.skipTest(reason)
        java, javac = toolchain
        _, neg_popw, neg_bank = method_groups()
        verdicts = run_probe(java, javac, [neg_popw, neg_bank])
        for verdict, what in zip(verdicts, ("popW", "Fiber.w bank")):
            with self.subTest(mixed_profile=what):
                self.assertIn("REFUSE", verdict,
                              f"negative: corrupt {what} admitted:\n{verdict}")
                self.assertIn(REFUSAL, verdict,
                              f"negative: corrupt {what} refused elsewhere:\n{verdict}")


if __name__ == "__main__":
    unittest.main()
