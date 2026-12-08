# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for ``w182-02``.

``Admission.java`` implements Note [Pure constructor knots] (``pureKnot``
at the recursive-``let`` gate) and ``DEBUG_BELCH_LABEL = "debugBelch2"``
(``ErrorBelchOps.debugBelch2``), closing backlog item
``w182-02-reccon-debugbelch``, but no dedicated pixel triad pinned these
contracts end-to-end. This file is that pin.

Audit outcome (no ``Admission.java`` change): the gates are correct.
``pureConKnot`` admits exactly the all-``ConRhs`` recursive groups whose
members are each vetted member-by-member below (``arg`` still rejects
unbound locals, unknown program bindings, and non-scheduler static
labels), and mixed constructor/closure groups keep the legacy
``recursive let-bound constructors`` refusal without ``allowUserFfi``.
``debugBelch`` admits exactly the observed
``ccall unsafe static debugBelch2(ADDR, ADDR, VOID) -> []`` shape, matching
``Codegen.emitDebugBelch`` and the ``ErrorBelchOps.debugBelch2`` runtime
leg. No valid pure ``ConRhs`` knot (self-cycle ``repeat``, mutual knots)
or valid ``debugBelch2`` call shape was found refused, so the source stays
read-only and this triad pins the contracts instead.

Layout (``INV-TEST-001..004``):

* regression: the Note, the ``DEBUG_BELCH_LABEL`` contract, and the
  byte/semantic pins over ``Admission`` / ``Codegen`` / ``ErrorBelchOps``
  sources plus the staged ``DebugBelchOk`` fixture.
* positive (``+``): pure recursive ``ConRhs`` knots admit, lower, and
  execute on HotSpot with no user-FFI flag (``repeat``-style cycle and a
  mutual knot, via ``Wave8ContinuationCheck``), and the exact
  ``debugBelch2`` shape admits, lowers to ``ErrorBelchOps.debugBelch2``,
  links, and emits its stderr trace line (via a temporary same-package
  probe over the real ``Main.compile`` + ``Linker`` pipeline).
* negative (``-``): mixed/non-``ConRhs`` recursive groups still refuse
  without ``allowUserFfi`` (fail-closed, never a CCE), and every mutated
  ``debugBelch2`` shape (conv, safety, target, function flag, bogus or
  non-trace label, result rep, argument rep, arity) refuses at admission
  and at link per ``INV-FFI-001..003``.
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
FIXTURE = (
    ROOT
    / "jvm"
    / "compiler"
    / "test"
    / "ghcjvm"
    / "compiler"
    / "fixtures"
    / "overflow"
    / "DebugBelchOk.jstg.json"
)
WAVE8_SRC = (
    ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "Wave8ContinuationCheck.java"
)

BUILD_JVM = ROOT / ".build" / "jvm"

NOTE_TITLE = "Pure constructor knots"
KNOT_REFUSAL = "recursive let-bound constructors"
BELCH_LABEL = "debugBelch2"
BELCH_DESCRIPTOR = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"
BELCH_RUNTIME = "ghcjvm.rts.ErrorBelchOps"
TRACE_LINE = "w182-pixel-trace"

WAVE8_TIMEOUT_S = 900
PROBE_TIMEOUT_S = 180

# Temporary same-package probe: drives the real Main.compile + Linker
# pipeline (package-private Main.compile is only visible inside
# ghcjvm.compiler) and the real ErrorBelchOps stderr leg. Written to a
# scratch dir per run, never committed.
PROBE_SOURCE = """\
package ghcjvm.compiler;

import ghcjvm.rts.Addr;
import ghcjvm.rts.ErrorBelchOps;
import ghcjvm.rts.Linker;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

public final class W182RecconProbe {
  private W182RecconProbe() {}

  public static void main(String[] argv) throws Exception {
    String mode = argv[0];
    Path src = Path.of(argv[1]);
    Map<String, byte[]> entries;
    try {
      entries = Main.compile(List.of(src));
    } catch (Exception refused) {
      if ("neg".equals(mode)) {
        // Schema-level fail-closed: the reader refuses the mutated
        // foreign op before admission runs, so there is nothing to link.
        String need = argv[2];
        String msg = String.valueOf(refused.getMessage());
        System.out.println("COMPILE_REFUSED=" + (msg.contains(need) || msg.contains("foreign")));
        System.out.println("MANIFEST_REFUSED=false");
        System.out.println("LINK_REFUSED=true");
        return;
      }
      throw refused;
    }
    if ("neg".equals(mode)) {
      System.out.println("COMPILE_REFUSED=false");
    }
    String manifest = null;
    String blob = "";
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (e.getKey().endsWith("DebugBelchOk.link.json")) {
        manifest = new String(e.getValue(), StandardCharsets.UTF_8);
      }
      if (e.getKey().endsWith("DebugBelchOk.class")) {
        blob = new String(e.getValue(), StandardCharsets.ISO_8859_1);
      }
    }
    if ("ok".equals(mode)) {
      System.out.println("MANIFEST_ADMITS=" + (manifest != null && !manifest.contains("foreign operation")));
      System.out.println("LOWERS_TO_BELCH2=" + (blob.contains("ghcjvm/rts/ErrorBelchOps")
          && blob.contains("debugBelch2")
          && blob.contains("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V")));
      Object entry = new Linker(entries).link("DebugBelchOk", "entry", 2,
          List.of("addr", "addr"), List.of("int"));
      System.out.println("LINK_OK=" + (entry != null));
      Addr fmt = Addr.staticBytes(new byte[] {'%', 's', 0});
      Addr msg = Addr.staticBytes("w182-pixel-trace\\0".getBytes(StandardCharsets.UTF_8));
      ErrorBelchOps.debugBelch2(null, fmt, msg);
      System.out.println("BELCH_DONE=true");
    } else if ("neg".equals(mode)) {
      String needle = argv[2];
      System.out.println("MANIFEST_REFUSED=" + (manifest != null && manifest.contains(needle)));
      String rejected;
      try {
        new Linker(entries).link("DebugBelchOk", "entry", 2,
            List.of("addr", "addr"), List.of("int"));
        rejected = null;
      } catch (Linker.Refused bad) {
        rejected = bad.getMessage();
      }
      System.out.println("LINK_REFUSED=" + (rejected != null && rejected.contains(needle)));
    } else {
      throw new IllegalArgumentException("unknown mode " + mode);
    }
  }
}
"""


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _java() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _javac() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "javac"
        if cand.is_file():
            return str(cand)
    return shutil.which("javac")


def _built_jvm() -> Path | None:
    probe = (
        BUILD_JVM / "compiler-test" / "ghcjvm" / "compiler"
        / "Wave8ContinuationCheck.class"
    )
    if not probe.is_file():
        return None
    for module in ("rts", "compiler", "compiler-test"):
        if not (BUILD_JVM / module).is_dir():
            return None
    return BUILD_JVM


def _run_java(
    classpath: str,
    main: str,
    args: list[str],
    timeout_s: int,
    extra_flags: list[str] | None = None,
) -> subprocess.CompletedProcess:
    java = _java()
    assert java is not None
    cmd = [java]
    cmd += extra_flags or []
    cmd += ["-Xmx1g", "-cp", classpath, main] + args
    return subprocess.run(
        cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=timeout_s
    )


_wave8_cache: dict[str, subprocess.CompletedProcess] = {}


def _wave8_result() -> subprocess.CompletedProcess:
    """Run Wave8ContinuationCheck once per session; share the output."""
    if "proc" not in _wave8_cache:
        build = _built_jvm()
        assert build is not None
        cp = ":".join(str(build / m) for m in ("rts", "compiler", "compiler-test"))
        _wave8_cache["proc"] = _run_java(
            cp, "ghcjvm.compiler.Wave8ContinuationCheck", [], WAVE8_TIMEOUT_S
        )
    return _wave8_cache["proc"]


def _probe_classes(workdir: Path) -> Path:
    """Compile the temporary probe against the built modules."""
    build = _built_jvm()
    assert build is not None
    javac = _javac()
    assert javac is not None
    srcdir = workdir / "src" / "ghcjvm" / "compiler"
    srcdir.mkdir(parents=True, exist_ok=True)
    src = srcdir / "W182RecconProbe.java"
    src.write_text(PROBE_SOURCE, encoding="utf-8")
    outdir = workdir / "probe-classes"
    outdir.mkdir(parents=True, exist_ok=True)
    cp = ":".join(str(build / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-cp", cp, "-d", str(outdir), str(src)],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=PROBE_TIMEOUT_S,
    )
    assert proc.returncode == 0, f"probe javac failed:\n{proc.stdout}\n{proc.stderr}"
    return outdir


def _run_probe(
    workdir: Path, classes: Path, mode_args: list[str], timeout_s: int = PROBE_TIMEOUT_S
) -> subprocess.CompletedProcess:
    build = _built_jvm()
    assert build is not None
    cp = ":".join(
        [str(build / m) for m in ("rts", "compiler", "compiler-test")] + [str(classes)]
    )
    return _run_java(
        cp,
        "ghcjvm.compiler.W182RecconProbe",
        mode_args,
        timeout_s,
        extra_flags=["--enable-native-access=ALL-UNNAMED"],
    )


def _mutate_fixture(workdir: Path, name: str, mutate) -> Path:
    payload = json.loads(FIXTURE.read_text(encoding="utf-8"))
    mutate(payload)
    out = workdir / name
    # The V1.1 document reader is whitespace-strict: keep the fixture's
    # minified separators so the mutant reaches admission, not the lexer.
    out.write_text(json.dumps(payload, separators=(",", ":")), encoding="utf-8")
    return out


def _op_of(payload: dict) -> dict:
    for group in payload["bindings"]:
        for bind in group["binds"]:
            scrut = bind["rhs"]["body"]["scrut"]
            if scrut.get("e") == "op" and scrut.get("op", {}).get("k") == "foreign":
                return scrut["op"]
    raise AssertionError("fixture shape changed: no foreign op scrutinee")


def _scrut_of(payload: dict) -> dict:
    for group in payload["bindings"]:
        for bind in group["binds"]:
            scrut = bind["rhs"]["body"]["scrut"]
            if scrut.get("e") == "op" and scrut.get("op", {}).get("k") == "foreign":
                return scrut
    raise AssertionError("fixture shape changed: no foreign op scrutinee")


def _code_literals(text: str) -> str:
    no_block = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(ln.split("//", 1)[0] for ln in no_block.splitlines())


def _method_body(text: str, start_marker: str, end_marker: str) -> str:
    body = text[text.index(start_marker):]
    return body[:body.index(end_marker)]


class W182RegressionTests(unittest.TestCase):
    """Regression leg: the Note, label, and byte/semantic pins."""

    def test_pure_knot_note_and_gate_intact(self) -> None:
        admission = read(COMPILER_SRC / "Admission.java")
        self.assertIn(f"Note [{NOTE_TITLE}]", admission)
        self.assertIn(f"See Note [{NOTE_TITLE}]", admission)
        self.assertIn("static boolean pureConKnot", admission)
        self.assertIn(KNOT_REFUSAL, admission)
        self.assertIn("if (let.rec() && !allowUserFfi && !pureKnot)", admission)
        gate = _method_body(
            admission, "static boolean pureConKnot", "Top topIn("
        )
        self.assertIn("instanceof ConRhs", gate)
        self.assertIn("!let.binds().isEmpty()", gate)

    def test_pure_knot_gate_has_no_name_recognition(self) -> None:
        admission = _code_literals(read(COMPILER_SRC / "Admission.java"))
        gate = _method_body(admission, "static boolean pureConKnot", "Top topIn(")
        for token in ("repeat", "Cons", "W8L", "W8M", "rose", "pair"):
            self.assertNotIn(
                f'"{token}"', gate,
                f"regression: pureConKnot recognizes a test name: {token}",
            )

    def test_debug_belch_label_contract_intact(self) -> None:
        admission = read(COMPILER_SRC / "Admission.java")
        self.assertIn(f'DEBUG_BELCH_LABEL = "{BELCH_LABEL}"', admission)
        body = _method_body(admission, "boolean debugBelch(OpE op)", "boolean progArgv(OpE op)")
        for needle in (
            '"ccall".equals(o.conv())',
            '"unsafe".equals(o.safety())',
            '"static".equals(o.target())',
            "op.args().size() != 3",
            "!op.resultReps().isEmpty()",
            "ONE_ADDR",
        ):
            self.assertIn(needle, body, f"regression: debugBelch lost pin {needle}")

    def test_debug_belch_lowering_and_runtime_pins(self) -> None:
        codegen = read(COMPILER_SRC / "Codegen.java")
        self.assertIn("emitDebugBelch", codegen)
        self.assertIn("CD_ERRORBELCHOPS", codegen)
        self.assertIn(f'ClassDesc.of("{BELCH_RUNTIME}")', codegen)
        self.assertIn("MT_ERRORBELCHOPS_BELCH2", codegen)
        self.assertIn(BELCH_LABEL, codegen)
        self.assertIn(
            "MethodTypeDesc.of(CD_void, CD_FIBER, CD_Object, CD_Object)", codegen,
            "regression: belch2 descriptor shape changed",
        )
        rts = read(RTS_SRC / "ErrorBelchOps.java")
        self.assertIn("public static void debugBelch2", rts)
        self.assertIn("FMT_PCT_S", rts)
        self.assertIn('only \\"%s\\" is supported', rts)
        self.assertIn("DeviceWrite.write(2L", rts)

    def test_pure_knot_legs_need_no_ffi_flag(self) -> None:
        wave8 = read(WAVE8_SRC)
        for leg in ("pureRepeatKnot", "pureMutualKnot"):
            body = _method_body(wave8, f"private static void {leg}()", "private static void ")
            self.assertNotIn(
                "allowUserFfi", body,
                f"regression: {leg} now depends on the user-FFI flag",
            )

    def test_fixture_pins_intact(self) -> None:
        payload = json.loads(FIXTURE.read_text(encoding="utf-8"))
        op = _op_of(payload)
        self.assertEqual(op["label"], BELCH_LABEL)
        self.assertEqual(op["conv"], "ccall")
        self.assertEqual(op["safety"], "unsafe")
        self.assertEqual(op["target"], "static")
        self.assertTrue(op["is_function"])
        scrut = _scrut_of(payload)
        self.assertEqual(scrut["result_reps"], [])
        self.assertEqual(len(scrut["args"]), 3)


class W182PositiveTests(unittest.TestCase):
    """Positive (+) leg: valid knots and the exact belch shape run."""

    def test_repeat_knot_admits_and_chases_cycle(self) -> None:
        if _java() is None or _built_jvm() is None:
            self.skipTest("no built compiler-test classes here")
        proc = _wave8_result()
        self.assertEqual(
            proc.returncode, 0,
            "positive: Wave8ContinuationCheck failed:\n"
            + proc.stdout[-2000:] + proc.stderr[-2000:],
        )
        for line in (
            "ok w8l: pure repeat knot admits without user FFI",
            "ok w8l: repeat knot never CCEs",
            "ok w8l: repeat knot chases the cycle exactly",
        ):
            self.assertIn(line, proc.stdout, f"positive: missing {line}")

    def test_mutual_knot_admits_and_projects_both_heads(self) -> None:
        if _java() is None or _built_jvm() is None:
            self.skipTest("no built compiler-test classes here")
        proc = _wave8_result()
        self.assertEqual(proc.returncode, 0, "positive: Wave8 check failed")
        for line in (
            "ok w8m: mutual pure knot admits without user FFI",
            "ok w8m: mutual knot never CCEs",
            "ok w8m: mutual knot projects both heads exactly",
        ):
            self.assertIn(line, proc.stdout, f"positive: missing {line}")

    def test_debug_belch_admits_lowers_links_and_traces(self) -> None:
        if _java() is None or _built_jvm() is None or _javac() is None:
            self.skipTest("no built modules or javac here")
        with tempfile.TemporaryDirectory(prefix="w182-reccon-positive-") as tmp:
            workdir = Path(tmp)
            classes = _probe_classes(workdir)
            proc = _run_probe(workdir, classes, ["ok", str(FIXTURE)])
            self.assertEqual(
                proc.returncode, 0,
                "positive: belch probe failed:\n" + proc.stdout + proc.stderr,
            )
            for line in ("MANIFEST_ADMITS=true", "LOWERS_TO_BELCH2=true", "LINK_OK=true",
                         "BELCH_DONE=true"):
                self.assertIn(line, proc.stdout, f"positive: missing {line}")
            self.assertIn(
                TRACE_LINE, proc.stderr,
                "positive: debugBelch2 emitted no stderr trace line",
            )


class W182NegativeTests(unittest.TestCase):
    """Negative (-) leg: mixed knots and mutated belch shapes fail closed."""

    def test_mixed_rec_group_still_refuses_by_default(self) -> None:
        if _java() is None or _built_jvm() is None:
            self.skipTest("no built compiler-test classes here")
        proc = _wave8_result()
        self.assertEqual(proc.returncode, 0, "negative: Wave8 check failed")
        for line in (
            "ok w8ln: mixed rec group still refuses by default",
            "ok w8ln: mixed refusal is never a CCE",
            "ok w8h: rec constructors refuse by default",
            "ok w8i: rec constructors refuse by default",
        ):
            self.assertIn(line, proc.stdout, f"negative: missing {line}")

    def _refuses(self, workdir: Path, classes: Path, doc: Path, needle: str,
                 label: str) -> None:
        proc = _run_probe(workdir, classes, ["neg", str(doc), needle])
        self.assertEqual(
            proc.returncode, 0,
            f"negative: {label} probe crashed:\n" + proc.stdout + proc.stderr,
        )
        refused_early = ("MANIFEST_REFUSED=true" in proc.stdout
                         or "COMPILE_REFUSED=true" in proc.stdout)
        self.assertTrue(
            refused_early,
            f"negative: {label} admitted at admission:\n" + proc.stdout,
        )
        self.assertIn(
            "LINK_REFUSED=true", proc.stdout,
            f"negative: {label} linked despite refusal:\n" + proc.stdout,
        )

    def test_mutated_belch_shapes_refuse_fail_closed(self) -> None:
        if _java() is None or _built_jvm() is None or _javac() is None:
            self.skipTest("no built modules or javac here")
        needle = f"foreign operation {BELCH_LABEL}"
        with tempfile.TemporaryDirectory(prefix="w182-reccon-negative-") as tmp:
            workdir = Path(tmp)
            classes = _probe_classes(workdir)
            base = FIXTURE.read_text(encoding="utf-8")

            def raw(name: str, old: str, new: str, expect: str) -> Path:
                self.assertIn(old, base, f"negative: fixture shape changed for {name}")
                out = workdir / name
                out.write_text(base.replace(old, new, 1), encoding="utf-8")
                self._refuses(workdir, classes, out, expect, name)
                return out

            raw("mut-safe.json", '"safety":"unsafe"', '"safety":"safe"', needle)
            raw("mut-conv.json", '"conv":"ccall"', '"conv":"capi"', needle)
            raw("mut-target.json", '"target":"static"', '"target":"dynamic"', needle)
            raw("mut-fun.json", '"is_function":true', '"is_function":false', needle)
            raw("mut-result.json", '"result_reps":[]', '"result_reps":["int"]', needle)
            raw("mut-argrep.json", '"reps":["addr"]', '"reps":["int"]', needle)
            raw("mut-label.json", f'"label":"{BELCH_LABEL}"',
                f'"label":"{BELCH_LABEL}Bogus"',
                f"foreign operation {BELCH_LABEL}Bogus")
            # Non-trace foreign op: an arbitrary C function is never
            # admitted without user FFI (INV-FFI-001..003).
            raw("mut-arbitrary.json", f'"label":"{BELCH_LABEL}"',
                '"label":"arbitrary_c_fn"', "foreign operation arbitrary_c_fn")

            arity = _mutate_fixture(
                workdir, "mut-arity.json",
                lambda payload: _scrut_of(payload)["args"].pop(),
            )
            self._refuses(workdir, classes, arity, needle, "mut-arity.json")


if __name__ == "__main__":
    unittest.main()
