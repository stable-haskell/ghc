# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: keep StandardCharsets/MemorySegment out of Loader-checked classes.

Regression: Codegen's emitDebugErrLn/emitDecodeCString/emitDirRealpath emitted direct
refs to StandardCharsets/Charset/MemorySegment/NativeSegment, failing Loader.verify.
Positive (+): emitted debugErrLn/unlink/realpath ops pass Loader.verify cleanly;
Loader.RTS_ALLOWLIST admits the RTS facades; NUL/capacity bounds hold.
Negative (-): generated classes referencing StandardCharsets or MemorySegment fail
Loader.verify closed; null/bad-carrier RTS helper calls throw.
"""

import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

BUILD = REPO / ".build" / "jvm"

PROBE_SRC = r"""
import ghcjvm.rts.*;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;

import java.util.jar.*;

public final class LoaderAllowlistProbe {
  public static void main(String[] args) throws Exception {
    byte[] genBytes;
    try (JarFile jf = new JarFile(args[0])) {
      JarEntry je = jf.getJarEntry("hs/main/W268DebugDir.class");
      if (je == null) throw new AssertionError("missing hs/main/W268DebugDir.class in " + args[0]);
      genBytes = jf.getInputStream(je).readAllBytes();
    }
    String genOwner = "hs/main/W268DebugDir";
    Loader genLoader = new Loader(Map.of(genOwner, genBytes));
    genLoader.verify(genOwner, genOwner);
    Class<?> loaded = genLoader.load(genOwner, genOwner);
    if (loaded == null) throw new AssertionError("failed to load generated class");

    for (String rts : List.of("ghcjvm/rts/PosixOpenFlags", "ghcjvm/rts/PosixPidOps",
        "ghcjvm/rts/DirectoryAndProcessOps", "ghcjvm/rts/RtsErrorAndMonadOps",
        "ghcjvm/rts/ClosurePtrOps", "ghcjvm/rts/ErrorBelchOps", "ghcjvm/rts/CStringOps")) {
      if (!Loader.RTS_ALLOWLIST.contains(rts)) throw new AssertionError("missing RTS_ALLOWLIST: " + rts);
    }

    ErrorBelchOps.debugErrLn("hello-nul\0ignored".getBytes(StandardCharsets.UTF_8));
    try {
      ErrorBelchOps.debugErrLn(null);
      throw new AssertionError("expected NPE on null debugErrLn");
    } catch (NullPointerException expected) {}

    Addr buf = DirectoryAndProcessOps.writeRealpathBuffer(Addr.nullAddr(), null);
    if (buf != Addr.nullAddr()) throw new AssertionError("expected nullAddr on null resolved");
    try {
      DirectoryAndProcessOps.writeRealpathBuffer(Addr.nullAddr(), "/tmp");
      throw new AssertionError("expected IAE on non-NATIVE buf");
    } catch (IllegalArgumentException expected) {}

    for (String cls : List.of("java/nio/charset/StandardCharsets", "java/lang/foreign/MemorySegment")) {
      String owner = "hs/main/BadRef";
      byte[] bad = ClassFile.of().build(ClassDesc.ofInternalName(owner), cb -> cb
        .withMethodBody("f", MethodTypeDesc.of(ConstantDescs.CD_Object), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, m -> {
          m.aconst_null();
          m.checkcast(ClassDesc.ofInternalName(cls));
          m.areturn();
        }));
      try {
        new Loader(Map.of(owner, bad)).verify(owner, owner);
        throw new AssertionError("expected Loader.Rejected for " + cls);
      } catch (Loader.Rejected expected) {}
    }
    System.out.println("PROBE_OK");
  }
}
"""


def _jstg_doc(tmp: Path) -> Path:
    def sym(name, mod=None, unit=None, ord_=None):
        d = {"entity": "binding", "name": name, "ns": "v"}
        for k, v in (("module", mod), ("unit", unit), ("ord", ord_)):
            if v is not None:
                d[k] = v
        return d
    s0, mba, p1, p2 = sym("s0", ord_=0), sym("mba", ord_=1), sym("p1", ord_=2), sym("p2", ord_=3)
    dbg = {"args": [{"var": mba}, {"var": s0}], "e": "op", "result_reps": [],
           "op": {"conv": "ccall", "is_function": True, "k": "foreign", "label": "debugErrLn", "safety": "unsafe", "target": "static"}}
    unl = {"args": [{"var": p1}, {"var": s0}], "e": "op", "result_reps": ["int32"],
           "op": {"conv": "ccall", "is_function": True, "k": "foreign", "label": "unlink", "safety": "unsafe", "target": "static"}}
    rlp = {"args": [{"var": p1}, {"var": p2}, {"var": s0}], "e": "op", "result_reps": ["addr"],
           "op": {"conv": "ccall", "is_function": True, "k": "foreign", "label": "realpath", "safety": "unsafe", "target": "static"}}
    clos = lambda a, b, tr: {"args": a, "body": b, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": tr, "update": "reentrant"}
    doc = {
        "format": "jstg", "version": "2.0-draft", "opt": "-O0", "opt_flags": [], "constructors": [], "tycons": [],
        "requires": [], "externals": [{"arity": 0, "details": "other", "id": sym("void#", "GHC.Internal.Prim", "ghc-internal"), "lf": "absent", "reps": []}],
        "module": {"name": "W268DebugDir", "unit": "main"}, "interface": {"hash": "a" * 32, "imports": []},
        "producer": {"frontend": "w268", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "bindings": [
            {"kind": "bind", "rec": False, "binds": [{"binder": {"id": sym("dbg", "W268DebugDir", "main"), "reps": []}, "rhs": clos([{"id": mba, "reps": ["unlifted"]}, {"id": s0, "reps": []}], dbg, [])}]},
            {"kind": "bind", "rec": False, "binds": [{"binder": {"id": sym("unl", "W268DebugDir", "main"), "reps": ["int32"]}, "rhs": clos([{"id": p1, "reps": ["addr"]}, {"id": s0, "reps": []}], unl, ["int32"])}]},
            {"kind": "bind", "rec": False, "binds": [{"binder": {"id": sym("rlp", "W268DebugDir", "main"), "reps": ["addr"]}, "rhs": clos([{"id": p1, "reps": ["addr"]}, {"id": p2, "reps": ["addr"]}, {"id": s0, "reps": []}], rlp, ["addr"])}]},
        ],
    }
    p = tmp / "W268DebugDir.jstg.json"
    p.write_text(json.dumps(doc, sort_keys=True, separators=(",", ":")), encoding="utf-8")
    return p


class LoaderCharsetAllowlistTriadTests(unittest.TestCase):
    def test_regression_positive_and_negative_under_verify_all(self):
        cp = [BUILD / "rts", BUILD / "compiler"]
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            jstg = _jstg_doc(td)
            out_jar = td / "out.jar"
            c = subprocess.run(["java", "-cp", f"{BUILD / 'compiler'}:{BUILD / 'rts'}",
                                "ghcjvm.compiler.Main", "--jar", str(out_jar), str(jstg)],
                               cwd=td, capture_output=True, text=True, timeout=60)
            self.assertEqual(c.returncode, 0, c.stderr)
            self.assertTrue(out_jar.is_file())
            probe_src = td / "LoaderAllowlistProbe.java"
            probe_src.write_text(PROBE_SRC, encoding="utf-8")
            cls_dir = cached_javac([probe_src], cp, extra_flags=("-Xlint:all",))
            r = subprocess.run(["java", "-Xverify:all", "-cp", f"{cls_dir}:{BUILD / 'rts'}:{BUILD / 'compiler'}",
                                "LoaderAllowlistProbe", str(out_jar)],
                               cwd=td, capture_output=True, text=True, timeout=60)
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertEqual(r.stdout.strip(), "PROBE_OK")


if __name__ == "__main__":
    unittest.main()
