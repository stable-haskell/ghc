#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w268-02 rc=3 closures batch 2: sibling-descriptor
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
    h = os.environ.get("JAVA_HOME", "")
    c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
def _built() -> bool: return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))  # noqa: E501
# --- minimal JSTG doc builders (sorted compact JSON, real shapes) ---
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    d.update({k: v for k, v in (("module", mod), ("unit", unit), ("ord", o)) if v is not None})
    return d
def B(i, reps, exp=False):
    b = {"id": i, "reps": reps}
    if exp: b["exported"] = True
    return b
def doc(mod, unit, binds, ctors, tcs, ext=[]):
    return {"bindings": binds, "constructors": ctors, "externals": ext, "format": "jstg", "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": unit},  # noqa: E501
      "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w268", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": [], "tycons": tcs, "version": "2.0-draft"}
def clos(args, body, treps=["lifted"]):
    return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": treps, "update": "reentrant"}  # noqa: E501
def bind1(b, rhs): return [{"binds": [{"binder": b, "rhs": rhs}], "kind": "bind", "rec": False}]
CONS = {"entity": "constructor", "module": "GHC.Internal.Types", "name": ":", "ns": "d", "unit": "ghc-internal"}
NIL = {"entity": "constructor", "module": "GHC.Internal.Types", "name": "[]", "ns": "d", "unit": "ghc-internal"}
TC = {"entity": "tycon", "module": "GHC.Internal.Types", "name": "[]:", "ns": "t", "unit": "ghc-internal"}
CDESC = {"field_reps": ["lifted", "lifted"], "id": CONS, "rep_arity": 2, "tag": 1, "tycon": TC}
NDESC = {"field_reps": [], "id": NIL, "rep_arity": 0, "tag": 2, "tycon": TC}
TCS = [{"constructors": [{"id": CONS, "tag": 1}, {"id": NIL, "tag": 2}], "id": TC}]
ABSENT = I("absentSumFieldError", "GHC.Internal.Prim.Panic", "ghc-internal")
def _docs(td: Path) -> dict[str, Path]:
    x, xs = I("x", o=0), I("xs", o=0)
    types = doc("GHC.Internal.Types", "ghc-internal",
      bind1(B(I("entry", "GHC.Internal.Types", "ghc-internal"), ["lifted"], True),
            clos([B(I("s0", o=0), [])], {"arg_reps": [], "args": [], "con": NIL, "e": "con"})), [CDESC, NDESC], TCS)
    repbody = {"binds": [{"binder": B(xs, ["lifted"]), "rhs": {"args": [{"var": x}, {"var": xs}], "ccs": "current", "con": CONS, "kind": "con"}}],
               "body": {"args": [], "e": "app", "fun": xs}, "e": "let", "rec": True}
    rep = doc("W268Repeat", "main", bind1(B(I("entry", "W268Repeat", "main"), ["lifted"], True), clos([B(x, ["lifted"])], repbody)), [NDESC], TCS)
    ext = [{"arity": 0, "details": "other", "id": ABSENT, "lf": "absent", "reps": ["lifted"]}]
    def ab(body): return doc("W268Absent", "main", bind1(B(I("entry", "W268Absent", "main"), ["lifted"], True), clos([B(I("s0", o=0), [])], body)), [], [], ext)  # noqa: E501
    op = {"args": [{"var": I("s0", o=0)}], "e": "op", "result_reps": ["int32"],
          "op": {"conv": "ccall", "is_function": True, "k": "foreign", "label": "__hscore_o_cloexec",
                 "safety": "unsafe", "target": "static"}}
    flag = doc("W268Flag", "main",
      bind1(B(I("entry", "W268Flag", "main"), ["int"], True),
            clos([B(I("s0", o=0), [])], op, ["int"])), [], [],
      [{"arity": 0, "details": "other", "id": I("void#", "GHC.Internal.Prim", "ghc-internal"),
        "lf": "absent", "reps": []}])
    out = {}
    for name, d in (("types", types), ("repeat", rep),
                    ("absent", ab({"args": [], "e": "app", "fun": ABSENT})),
                    ("absentarg", ab({"args": [{"lit": {"l": "number", "type": "int", "value": "1"}}],
                                      "e": "app", "fun": ABSENT})), ("flag", flag)):
        p = td / f"W268{name}.jstg.json"
        p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True), encoding="utf-8")
        out[name] = p
    return out
RTS_PROBE = r'''
package ghcjvm.rts;
public final class W268RtsProbe {
  static void ok(String n, boolean c) { if (!c) throw new AssertionError(n); System.out.println("PASS " + n); }
  static boolean refused(Runnable r) { try { r.run(); } catch (IllegalStateException | IllegalArgumentException e) { return true; } return false; }
  public static void main(String[] a) {
    ok("cloexec-darwin", PosixOpenFlags.constantFor("Mac OS X", "__hscore_o_cloexec") == 0x1000000); ok("cloexec-linux", PosixOpenFlags.constantFor("Linux", "O_CLOEXEC") == 0x80000);
    ok("nofollow-darwin", PosixOpenFlags.constantFor("Darwin", "__hscore_o_nofollow") == 0x100); ok("nofollow-linux", PosixOpenFlags.constantFor("Linux", "O_NOFOLLOW") == 0x20000);
    ok("directory-darwin", PosixOpenFlags.constantFor("macOS", "__hscore_o_directory") == 0x100000); ok("directory-linux", PosixOpenFlags.constantFor("Linux", "O_DIRECTORY") == 0x10000);
    ok("host-fields", PosixFdOps.oCloexec() == PosixOpenFlags.O_CLOEXEC
        && PosixFdOps.oNofollow() == PosixOpenFlags.O_NOFOLLOW
        && PosixFdOps.oDirectory() == PosixOpenFlags.O_DIRECTORY
        && PosixOpenFlags.lookupConstant("__hscore_o_cloexec") == PosixOpenFlags.O_CLOEXEC);
    ok("sync-refused", refused(() -> PosixOpenFlags.constantFor("Linux", "__hscore_o_sync")));
    Addr fmt = Addr.staticBytes(new byte[] {'%', 's', 0}), msg = Addr.staticBytes(new byte[] {'w','2','6','8',0});
    Addr badFmt = Addr.staticBytes(new byte[] {'%', 'x', 0});
    ErrorBelchOps.debugBelch2(null, fmt, msg); ok("belch2-ok", true);
    ok("belch2-badfmt-refused", refused(() -> ErrorBelchOps.debugBelch2(null, badFmt, msg)));
    ok("absent-null-refused", refused(() -> ErrorBelchOps.absentSumFieldError(null)));
  }
}
'''
COMP_PROBE = r'''
package ghcjvm.compiler;
import java.nio.file.Path; import java.util.List;
public final class W268Probe {
  public static void main(String[] a) throws Exception {
    List<Path> ps = java.util.Arrays.stream(a[0].split(",")).map(Path::of).toList();
    try { Main.compile(ps); System.out.println("OK " + a[1]); }
    catch (Throwable t) { System.out.println("REFUSED " + a[1] + " " + t.getMessage()); }
  }
}
'''
class W268Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        docs = _docs(Path(cls.td.name))
        rts_src = Path(cls.td.name) / "ghcjvm/rts"; rts_src.mkdir(parents=True)
        comp_src = Path(cls.td.name) / "ghcjvm/compiler"; comp_src.mkdir(parents=True)
        (rts_src / "W268RtsProbe.java").write_text(RTS_PROBE, encoding="utf-8")
        (comp_src / "W268Probe.java").write_text(COMP_PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        srcs = [COMP / "Admission.java", COMP / "Codegen.java", RTS / "PosixOpenFlags.java", RTS / "PosixFdOps.java",
                RTS / "ErrorBelchOps.java", rts_src / "W268RtsProbe.java", comp_src / "W268Probe.java"]
        fresh = cached_javac(srcs, classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
        cls.docs = docs
    @classmethod
    def tearDownClass(cls) -> None: cls.td.cleanup()
    def _run(self, main: str, arg: str) -> str:
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp, main, arg, "x"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.stdout + p.stderr
    def test_rts_probe(self) -> None:
        out = self._run("ghcjvm.rts.W268RtsProbe", "")
        for n in ("cloexec-darwin", "cloexec-linux", "nofollow-darwin", "nofollow-linux", "directory-darwin",
                  "directory-linux", "host-fields", "sync-refused", "belch2-ok", "belch2-badfmt-refused", "absent-null-refused"):
            self.assertIn(f"PASS {n}", out, n)
    def test_compiler_docs(self) -> None:
        d = self.docs
        for arg in (f"{d['flag']}", f"{d['absent']}", f"{d['types']},{d['repeat']}"):
            out = self._run("ghcjvm.compiler.W268Probe", arg); self.assertIn("OK x", out, arg); self.assertNotIn("refused", out, arg)
        for arg in (f"{d['absentarg']}", f"{d['repeat']}"):
            self.assertIn("refused", self._run("ghcjvm.compiler.W268Probe", arg), arg)
    def test_source_pins(self) -> None:
        adm = (COMP / "Admission.java").read_text(); cg = (COMP / "Codegen.java").read_text()
        for s in ("__hscore_o_cloexec", "__hscore_o_nofollow", "__hscore_o_directory", "isAbsentSumBottom", "siblingConstructorByKey"):
            self.assertIn(s, adm)
        for s in ("oCloexec", "oNofollow", "oDirectory", "emitAbsentSumBottom", "absentSumFieldError"):
            self.assertIn(s, cg)
        self.assertIn("has no descriptor", adm); self.assertIn("has no descriptor", cg)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
