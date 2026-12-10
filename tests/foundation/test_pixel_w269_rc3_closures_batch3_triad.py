#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w269 rc=3 closures batch 3 (PosixFdOps/RtsError legs).

Regression: Admission refused pinned ``lseek64``, ``__hscore_f_getfd``/
``__hscore_f_dupfd`` and ``debugLn`` (legs unwired/missing) -- each rc=3.
Positive (+): exact-shape docs compile; F_GETFD=1/F_DUPFD=0; debugLn writes
stdout trimmed at NUL plus LF. Negative (-): safe/capi twins and wrong-rep
debugLn refuse closed; null debugLn payload refuses with NPE.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
BUILD = ROOT / ".build/jvm"
def _bin(n: str) -> str | None:
    h = os.environ.get("JAVA_HOME", ""); c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
def _built() -> bool: return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    d.update({k: v for k, v in (("module", mod), ("unit", unit), ("ord", o)) if v is not None})
    return d
def B(i, reps, exp=False): return {"id": i, "reps": reps, **({"exported": True} if exp else {})}
def doc(mod, binds, ext):
    return {"bindings": binds, "constructors": [], "externals": ext, "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": "main"},
      "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w269", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64",
                  "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
      "requires": [], "tycons": [], "version": "2.0-draft"}
def clos(args, body, treps):
    return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure",
            "type_reps": treps, "update": "reentrant"}
VOID_EXT = [{"arity": 0, "details": "other", "id": I("void#", "GHC.Internal.Prim", "ghc-internal"),
             "lf": "absent", "reps": []}]
def opdoc(mod, label, argreps, resreps, conv="ccall", safety="unsafe"):
    ids = [I(f"a{i}", o=i) for i in range(len(argreps))] or [I("s0", o=0)]
    binders = [B(x, [r]) for x, r in zip(ids, argreps)] or [B(ids[0], [])]
    binders.append(B(I("tok", o=9), []))
    op = {"args": [{"var": x} for x in ids] + [{"var": I("tok", o=9)}], "e": "op", "result_reps": resreps,
          "op": {"conv": conv, "is_function": True, "k": "foreign", "label": label,
                 "safety": safety, "target": "static"}}
    bind = {"binds": [{"binder": B(I("entry", mod, "main"), ["int"], True),
                       "rhs": clos(binders, op, resreps or [])}], "kind": "bind", "rec": False}
    return doc(mod, [bind], VOID_EXT)
def _docs(td: Path) -> dict[str, Path]:
    specs = {
        "lseek64": opdoc("W269Lseek64", "lseek64", ["int32", "int64", "int32"], ["int64"]),
        "lseek64safe": opdoc("W269Lseek64Safe", "lseek64", ["int32", "int64", "int32"], ["int64"], safety="safe"),
        "lseek64capi": opdoc("W269Lseek64Capi", "lseek64", ["int32", "int64", "int32"], ["int64"], conv="capi"),
        "fgetfd": opdoc("W269FGetfd", "__hscore_f_getfd", [], ["int32"]),
        "fdupfd": opdoc("W269FDupfd", "__hscore_f_dupfd", [], ["int32"]),
        "fgetfdsafe": opdoc("W269FGetfdSafe", "__hscore_f_getfd", [], ["int32"], safety="safe"),
        "debugln": opdoc("W269DebugLn", "debugLn", ["unlifted"], []),
        "debuglnbad": opdoc("W269DebugLnBad", "debugLn", ["int32"], []),
    }
    out = {}
    for name, d in specs.items():
        p = td / f"W269{name}.jstg.json"
        p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True), encoding="utf-8")
        out[name] = p
    return out
RTS_PROBE = r'''
package ghcjvm.rts;
import java.io.*;
import java.nio.charset.StandardCharsets;
import java.util.Map;
public final class W269RtsProbe {
  static void ok(String n, boolean c) { if (!c) throw new AssertionError(n); System.out.println("PASS " + n); }
  public static void main(String[] a) throws Exception {
    ok("fgetfd", PosixFdOps.F_GETFD == 1 && PosixFdOps.fcntlGetfd() == 1);
    ok("fdupfd", PosixFdOps.F_DUPFD == 0 && PosixFdOps.fcntlDupfd() == 0);
    ok("allowlist", Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/PosixFdOps")
        && Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/RtsErrorAndMonadOps"));
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    PrintStream old = System.out;
    System.setOut(new PrintStream(out, true, StandardCharsets.UTF_8));
    try { RtsErrorAndMonadOps.debugLn("hi-stdout\0ignored".getBytes(StandardCharsets.UTF_8)); }
    finally { System.setOut(old); }
    ok("debugln-stdout", "hi-stdout\n".equals(out.toString(StandardCharsets.UTF_8)));
    try { RtsErrorAndMonadOps.debugLn(null); throw new AssertionError("null accepted"); }
    catch (NullPointerException expected) { System.out.println("PASS debugln-null"); }
  }
}
'''
COMP_PROBE = r'''
package ghcjvm.compiler;
import java.nio.file.Path; import java.util.List;
public final class W269Probe {
  public static void main(String[] a) throws Exception {
    List<Path> ps = java.util.Arrays.stream(a[0].split(",")).map(Path::of).toList();
    try { Main.compile(ps); System.out.println("OK " + a[1]); }
    catch (Throwable t) { System.out.println("REFUSED " + a[1] + " " + t.getMessage()); }
  }
}
'''
class W269Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        docs = _docs(Path(cls.td.name))
        rts_src = Path(cls.td.name) / "ghcjvm/rts"; rts_src.mkdir(parents=True)
        comp_src = Path(cls.td.name) / "ghcjvm/compiler"; comp_src.mkdir(parents=True)
        (rts_src / "W269RtsProbe.java").write_text(RTS_PROBE, encoding="utf-8")
        (comp_src / "W269Probe.java").write_text(COMP_PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        srcs = [COMP / "Admission.java", COMP / "Codegen.java", RTS / "PosixFdOps.java",
                RTS / "RtsErrorAndMonadOps.java", rts_src / "W269RtsProbe.java",
                comp_src / "W269Probe.java"]
        fresh = cached_javac(srcs, classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
        cls.docs = docs
    @classmethod
    def tearDownClass(cls) -> None: cls.td.cleanup()
    def _run(self, main: str, arg: str) -> str:
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp, main, arg, "x"],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.stdout + p.stderr
    def test_rts_probe(self) -> None:
        out = self._run("ghcjvm.rts.W269RtsProbe", "")
        for n in ("fgetfd", "fdupfd", "allowlist", "debugln-stdout", "debugln-null"):
            self.assertIn(f"PASS {n}", out, n)
    def test_compiler_docs(self) -> None:
        d = self.docs
        for k in ("lseek64", "fgetfd", "fdupfd", "debugln"):
            out = self._run("ghcjvm.compiler.W269Probe", str(d[k]))
            self.assertIn("OK x", out, k); self.assertNotIn("REFUSED", out, k)
        for k in ("lseek64safe", "lseek64capi", "fgetfdsafe", "debuglnbad"):
            self.assertIn("refused", self._run("ghcjvm.compiler.W269Probe", str(d[k])), k)
    def test_source_pins(self) -> None:
        adm = (COMP / "Admission.java").read_text(); cg = (COMP / "Codegen.java").read_text()
        for s in ("__hscore_f_getfd", "__hscore_f_dupfd", "fdLseek64", "debugLn"):
            self.assertIn(s, adm)
        for s in ("emitFdLseek64", "emitDebugLn", "fcntlGetfd", "fcntlDupfd", "lseek64"):
            self.assertIn(s, cg)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
