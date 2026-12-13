#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""smt171 triad: straight-line bridge methods carry an explicit StackMapTable.

Regression (cfw168): ``check failed: hello StackMapTable``. The bridge
assembler in ``MstgToJvmClass.assembleMethod`` interned the
``StackMapTable`` pool name but emitted no attribute when layout produced
no frames, so the constant-only scalar class (``pjHello``/``kHello``)
failed the structural ``hasStackMapTable`` assertion. The fix emits a
single ``same_frame`` at offset 0 (payload ``[0, 1, 0]``) for such
methods, preserving real branch/handler frames through
``encodeFrames`` untouched; ``<init>`` is exempt (entry local 0 is
uninitializedThis, unstated by the tracked verification types). A
restated ``full_frame`` over the entry locals is invalid there: every
reference parameter collapses to ``VRef``/``Object`` (e.g. ``String[]``
widened to ``Object`` at offset 0), while ``same_frame`` inherits the
initial descriptor locals exactly.
A prescribed zero-entry table is not used: the bridge emission gate
(``JvmEmitVerify``) refuses any empty table as dead weight on the
``jvmAssembleJar`` path, and the verifier must not be weakened.
(+) entry-frame form verifies and runs on HotSpot; the genuine checker
    leg (when its binary is present) compiles the scalar bridge class.
(-) malformed tables (truncated, trailing bytes) and the widened
    ``full_frame`` are rejected by the JVM; a zero-entry table stays
    refused by the emission gate source.
The ``no StackMapTable`` assertions in the checker belong to the
``writeCodeClass`` sample writer, not this bridge path.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SRC = (ROOT / "native-hs/mstg/MstgToJvmClass.hs").read_text(encoding="utf-8")
VERIFY = (ROOT / "native-hs/mstg/JvmEmitVerify.hs").read_text(encoding="utf-8")
CHECKER = (ROOT / "native-hs/codegen/ClassFileWriterCheck.hs").read_text(encoding="utf-8")
def u2(n): return n.to_bytes(2, "big")
def utf8(s):
    b = s.encode(); return b"\x01" + u2(len(b)) + b
def klass(i): return b"\x07" + u2(i)
POOL = (utf8("SmtScalar") + klass(1) + utf8("java/lang/Object") + klass(3)
        + utf8("answer") + utf8("([Ljava/lang/String;)I") + utf8("Code") + utf8("StackMapTable"))
def smt_class(body: bytes) -> bytes:
    code = bytes([0x2a, 0xbe, 0x10, 42, 0x60, 0xac])  # args.length + 42 requires array local 0
    attr = (u2(2) + u2(1) + len(code).to_bytes(4, "big") + code + u2(0) + u2(1)
            + u2(8) + len(body).to_bytes(4, "big") + body)
    meth = u2(0x0009) + u2(5) + u2(6) + u2(1) + u2(7) + len(attr).to_bytes(4, "big") + attr
    return (b"\xca\xfe\xba\xbe" + u2(0) + u2(69) + u2(9) + POOL + u2(0x0021)
            + u2(2) + u2(4) + u2(0) + u2(0) + u2(1) + meth + u2(0))
ENTRY_FRAME = bytes([0, 1, 0])  # count=1 same_frame@0 (tag 0, delta 0): inherits descriptor locals
WIDENED_FRAME = bytes([0, 1, 255, 0, 0, 0, 1, 7, 0, 4, 0, 0])  # full_frame@0: String[] param as Object
PROBE = """
import java.nio.file.*;
class L extends ClassLoader {
  public Class<?> def(byte[] x) { return defineClass("SmtScalar", x, 0, x.length); }
}
public class Probe {
  public static void main(String[] a) throws Exception {
    byte[] b = Files.readAllBytes(Path.of(a[0]));
    try {
      Class<?> c = new L().def(b);
      System.out.println("OK " + c.getDeclaredMethod("answer", String[].class).invoke(null, (Object) new String[0]));
    } catch (ClassFormatError | VerifyError t) { System.out.println("REJECT " + t.getClass().getName()); }
  }
}
"""
def java_bin():
    jh = Path(os.environ.get("JAVA_HOME", ""))
    if (jh / "bin/java").is_file(): return jh / "bin"
    f = shutil.which("java")
    return Path(f).parent if f else Path("")
def checker_bin():
    env = os.environ.get("CLASSFILE_WRITER_CHECK", "")
    if env: return Path(env)
    build = Path(os.environ.get("BUILD_ROOT", ROOT / ".build"))
    return build / "native-cli/bin/classfile-writer-check"
class Smt171Triad(unittest.TestCase):
    def asm_region(self):
        a = SRC.index("assembleMethod ::"); b = SRC.index("widenOps ::", a)
        return SRC[a:b]
    def jdk(self):
        b = java_bin()
        if not (b / "java").is_file() or not (b / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        return b
    def run_probe(self, body: bytes) -> subprocess.CompletedProcess:
        jdk = self.jdk()
        tmp = tempfile.TemporaryDirectory(prefix="smt171-"); self.addCleanup(tmp.cleanup)
        d = Path(tmp.name); (d / "Probe.java").write_text(PROBE, encoding="utf-8")
        (d / "SmtScalar.class").write_bytes(smt_class(body))
        subprocess.run([str(jdk / "javac"), "--release", "25", "-d", str(d), str(d / "Probe.java")],
                       check=True, timeout=120, capture_output=True)
        return subprocess.run([str(jdk / "java"), "-Xverify:all", "-cp", str(d), "Probe",
                               str(d / "SmtScalar.class")], timeout=120, capture_output=True, text=True)
    def test_regression_straightline_entry_frame_and_bridge_assert(self):
        region = self.asm_region()
        self.assertNotIn("if null frames then 0 else 1", SRC)
        self.assertNotIn("encodeFrames _ [] = Right [0, 0]", SRC)
        self.assertNotIn("[(0, Map.toList entryLive, [])]", region)
        self.assertNotIn("effectiveFrames", SRC)
        self.assertIn("Right [0, 1, 0]", region)
        self.assertIn('let straightLineEntry = null frames && amName method /= "<init>"', region)
        self.assertIn("encodeFrames objCls frames", region)
        for fixture in ("hello", "pjHello", "kHello", "fib20", "tak"):
            self.assertNotIn(fixture, region)
        self.assertIn('assert (label ++ " StackMapTable") (hasStackMapTable mainBytes)', CHECKER)
        self.assertIn("jvmLinkDrivenModules", CHECKER)
    def test_positive_entry_frame_form_verifies_and_runs(self):
        r = self.run_probe(ENTRY_FRAME)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("OK 42", r.stdout)
    def test_negative_malformed_and_widened_tables_rejected_by_jvm(self):
        for body in (bytes([0, 1]), ENTRY_FRAME + bytes([0xFF]), bytes([0, 2]) + ENTRY_FRAME[2:], WIDENED_FRAME):
            r = self.run_probe(body)
            self.assertIn("REJECT", r.stdout, (body.hex(), r.stdout, r.stderr))
            self.assertNotIn("OK 42", r.stdout)
    def test_negative_zero_entry_refused_by_gate_and_no_bridge_no_smt_assert(self):
        # The bridge emission gate itself refuses zero-entry tables; the
        # fix must not weaken it (verifier untouched by this change).
        self.assertIn("empty dead StackMapTable", VERIFY)
        self.assertIn("smtBodyEmpty (hi : lo : _) = hi == 0 && lo == 0", VERIFY)
        # [0, 1, 0] is accepted unchanged: count 1, tag <= 63 same_frame.
        self.assertIn("tag <= 63 = Right (prev + tag + 1, rest)", VERIFY)
        self.assertIn("(branches || excN > 0) && all null frameLists", VERIFY)
        # Checker's no-table assertions sit on the writeCodeClass sample
        # class (sampleBytes -> checkStructure), a different writer.
        self.assertIn("straight-line b0 has no StackMapTable", CHECKER)
        self.assertIn("case writeCodeClass className methods of", CHECKER)
        self.assertIn("bytes <- sampleBytes", CHECKER)
    def test_regression_genuine_compiled_scalar_bridge_class(self):
        exe = checker_bin()
        if not exe.is_file(): raise unittest.SkipTest(f"missing checker binary: {exe}")
        r = subprocess.run([str(exe)], cwd=str(ROOT), timeout=600, capture_output=True, text=True)
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        self.assertNotIn("check failed: hello StackMapTable", r.stdout + r.stderr)
if __name__ == "__main__":
    unittest.main()
