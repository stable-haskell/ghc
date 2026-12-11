#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w281-s1a): StaticPtr admission + insert bridge.
Regression: hs_spt_insert had no named StableTable leg and never reached
the live MallocOps lookup table; Data.Fixed/Data.Array.Byte TH ref-docs
could go unstaged. Positive: lookup/key_count compile clean; sptInsert
first-wins + bridges Con into MallocOps (foreign hit), keys sorted, TH
refs resolve. Negative: insert/keys foreign ops, safe lookup, null
insert, and absent TH.Lift all refuse/stay missing."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"; RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
BUILD = ROOT / ".build/jvm"
def _bin(n):
    c = Path(os.environ.get("JAVA_HOME", "")) / "bin" / n
    return str(c) if c.is_file() else shutil.which(n)
def _built(): return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    d.update({k: v for k, v in (("module", mod), ("unit", unit), ("ord", o)) if v is not None}); return d
def _doc(label, safety, specs, result):
    binders = [{"id": I(n, o=i), "reps": [r]} for i, (n, r) in enumerate(specs)]
    binders.append({"id": I("s0", o=len(specs)), "reps": []})
    args = [{"var": I(n, o=i)} for i, (n, _r) in enumerate(specs)] + [{"var": I("s0", o=len(specs))}]
    op = {"args": args, "e": "op", "result_reps": result, "op": {"conv": "ccall", "is_function": True,
          "k": "foreign", "label": label, "safety": safety, "target": "static"}}
    clos = {"args": binders, "body": op, "ccs": "dont-care", "free": [], "kind": "closure",
            "type_reps": result, "update": "reentrant"}
    entry = {"id": I("entry", "W281Mod", "main"), "reps": result, "exported": True}
    prof = {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14", "word_bits": 64}
    return {"bindings": [{"binds": [{"binder": entry, "rhs": clos}], "kind": "bind", "rec": False}],
      "constructors": [], "externals": [], "format": "jstg", "interface": {"hash": "a" * 32, "imports": []},
      "module": {"name": "W281Mod", "unit": "main"}, "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w281", "ghc": "9.14"},
      "profile": prof, "requires": [], "tycons": [], "version": "2.0-draft"}
CASES = {
  "spt_lookup": ("hs_spt_lookup", "unsafe", [("k", "addr")], ["addr"]),
  "spt_key_count": ("hs_spt_key_count", "unsafe", [], ["word64"]),
  "neg_insert": ("hs_spt_insert", "unsafe", [("k", "addr"), ("v", "addr")], []),
  "neg_keys": ("hs_spt_keys", "unsafe", [("a", "addr"), ("m", "int32")], ["int32"]),
  "neg_lookup_safe": ("hs_spt_lookup", "safe", [("k", "addr")], ["addr"]),
}
POS = [n for n in CASES if not n.startswith("neg_")]; NEG = [n for n in CASES if n.startswith(("neg_"))]
PROBE = r'''
package ghcjvm.compiler;
import java.nio.file.Path;
public final class W281Probe {
  public static void main(String[] a) throws Exception {
    try { Main.compile(java.util.Arrays.stream(a[0].split(",")).map(Path::of).toList());
      System.out.println("OK " + a[1]); }
    catch (Throwable t) { System.out.println("REFUSED " + a[1] + " " + t.getMessage()); }
  }
}
'''
RTPROBE = r'''
package ghcjvm.rts;
import java.lang.foreign.*;
import java.util.*;
public final class W281RtProbe {
  static int fails = 0;
  static void ck(String n, boolean ok) { System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
  static void rf(String n, Runnable r) {
    try { r.run(); ck(n, false); }
    catch (IllegalStateException e) { ck(n, e.getMessage() != null && e.getMessage().startsWith("REFUSED:")); } }
  static MemorySegment keep; static Addr key(long w0, long w1) {
    MemorySegment s = Arena.ofAuto().allocate(16, 8); keep = s;
    s.set(ValueLayout.JAVA_LONG_UNALIGNED, 0, w0); s.set(ValueLayout.JAVA_LONG_UNALIGNED, 8, w1); return Addr.pure(s.address()); }
  public static void main(String[] a) {
    StableTable t = new StableTable();
    ck("insert-returns-referent", "a".equals(t.sptInsert(1, 9, "a")));
    t.sptInsert(1, 3, "c"); t.sptInsert(2, 1, "b");
    ck("insert-first-wins", "a".equals(t.sptInsert(1, 9, "dup")));
    ck("insert-count", t.sptKeyCount() == 3);
    ck("insert-hit", "a".equals(t.sptLookup(1, 9)) && "c".equals(t.sptLookup(1, 3)));
    ck("insert-miss-null", t.sptLookup(9, 9) == null);
    List<long[]> ks = t.sptKeysSorted();
    ck("insert-sorted", ks.size() == 3 && ks.get(0)[1] == 3 && ks.get(2)[0] == 2);
    rf("insert-null-refused", () -> t.sptInsert(5, 5, null));
    new StableTable().sptInsert(7, -3, Con.ofRef1(0, new Object()));
    Object hit = MallocOps.invokeForeign("hs_spt_lookup", "addr->addr", new Object[] {key(7, -3)});
    ck("bridge-lookup-hit", hit != null);
    Object cnt = MallocOps.invokeForeign("hs_spt_key_count", "->word64", new Object[0]);
    ck("bridge-key-count", cnt instanceof Number n && n.longValue() >= 1);
    ck("bridge-lookup-miss", MallocOps.invokeForeign("hs_spt_lookup", "addr->addr", new Object[] {key(9, 9)}) != null);
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
'''
def _th_missing(refs, staged):
    present = set(refs) | set(staged); miss, seen, stack = set(), set(), list(refs)
    while stack:
        m = stack.pop()
        if m in seen: continue
        seen.add(m)
        for r in list(refs.get(m, [])) + list(staged.get(m, [])):
            mod = r.split(".$")[0]
            if mod not in present: miss.add(mod)
            elif mod not in seen: stack.append(mod)
    return sorted(miss)
class W281Tests(unittest.TestCase):
    def test_th_refdocs_present_resolve_absent_stays_missing(self):
        refs = {"Data.Array.Byte": ["Data.Fixed", "GHC.Internal.TH.Lift"], "Data.Fixed": ["GHC.Internal.TH.Syntax.$p1Quote"], "GHC.Internal.StaticPtr": ["GHC.Internal.TH.Syntax"]}
        both = {"GHC.Internal.TH.Syntax": [], "GHC.Internal.TH.Lift": []}; self.assertEqual(_th_missing(refs, both), [])
        self.assertEqual(_th_missing(refs, {"GHC.Internal.TH.Syntax": []}), ["GHC.Internal.TH.Lift"])
    def test_source_pins(self):
        adm = (COMP / "Admission.java").read_text(); st = (RTS / "StableTable.java").read_text()
        for s in ("SPT_LOOKUP_LABEL", "SPT_KEY_COUNT_LABEL", "SPT_INSERT_LABEL", "sptForeign"): self.assertIn(s, adm)
        for s in ("sptInsert", "MallocOps.registerStaticPtr", "sptLookup", "sptKeyCount"): self.assertIn(s, st)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_spt_insert_bridge_rts(self):
        if not (BUILD / "rts").is_dir() or not _bin("javac"):
            raise unittest.SkipTest("no built rts/JDK here")
        with tempfile.TemporaryDirectory(prefix="w281rt-") as td:
            src = Path(td) / "ghcjvm/rts"; src.mkdir(parents=True)
            (src / "W281RtProbe.java").write_text(RTPROBE, encoding="utf-8")
            out = cached_javac([RTS / "StableTable.java", src / "W281RtProbe.java"], classpath=[BUILD / "rts"], timeout_s=600)
            java = str(Path(_bin("javac")).parent / "java")
            run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-cp", f"{out}:{BUILD / 'rts'}", "ghcjvm.rts.W281RtProbe"], capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout[-1500:] + run.stderr[-1500:])
            self.assertIn("PROBE-OK", run.stdout)
    def test_admission_compile_clean_and_refused(self):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        with tempfile.TemporaryDirectory(prefix="w281-") as td:
            td = Path(td); docs = {}
            for name, (label, safety, specs, result) in CASES.items():
                p = td / f"W281{name}.jstg.json"
                p.write_text(json.dumps(_doc(label, safety, specs, result), separators=(",", ":"), sort_keys=True), encoding="utf-8")
                docs[name] = p
            src = td / "ghcjvm/compiler"; src.mkdir(parents=True)
            (src / "W281Probe.java").write_text(PROBE, encoding="utf-8")
            deps = [BUILD / m for m in ("compiler", "rts", "validator")]
            fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java", src / "W281Probe.java"], classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
            cp = os.pathsep.join(str(p) for p in [fresh] + deps)
            for name in POS + NEG:
                p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", cp, "ghcjvm.compiler.W281Probe", str(docs[name]), name], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
                out = p.stdout + p.stderr
                if name in POS: self.assertIn(f"OK {name}", out, out); self.assertNotIn("refused", out)
                else: self.assertIn("refused", out, name)
if __name__ == "__main__": unittest.main()
