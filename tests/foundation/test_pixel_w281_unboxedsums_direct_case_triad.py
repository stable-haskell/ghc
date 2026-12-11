#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w281-s1b): unboxed-sum tag/slots in $jvmDirect workers.
Regression: Scan.appRef/Scan.kase demanded exact rep/lane equality while
laneOf+Admission cross INT/WORD (sameWordLane; loads are lane-blind), so a
recursive sum worker (Int# tag lit to Word# formal, Word# payload arm joining
Int# lits) lost its worker; wordCase took the FIRST default while the Codegen
partition keeps the LAST (FoldCasePass upstream keeps the first). Positive:
worker admitted, normalized default wins, bit-duplicate lit arms keep first-match. Negative: INT8 tag lit to Word# still refuses."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"; BUILD = ROOT / ".build/jvm"
def _bin(n):
    h = os.environ.get("JAVA_HOME", ""); c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
def _built(): return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    d.update({k: v for k, v in (("module", mod), ("unit", unit), ("ord", o)) if v is not None}); return d
def B(i, reps, exp=False):
    b = {"id": i, "reps": reps, **({"exported": True} if exp else {})}; return b
def doc(mod, binds, ext):
    return {"bindings": binds, "constructors": [], "externals": ext, "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": "main"},
      "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w281", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
        "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": [], "tycons": [], "version": "2.0-draft"}
def clos(args, body, tr=None, upd="reentrant"):
    return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": tr or ["lifted"], "update": upd}
def bind1(b, rhs): return [{"binds": [{"binder": b, "rhs": rhs}], "kind": "bind", "rec": False}]
def E(i): return {"args": [], "e": "app", "fun": i}  # noqa
def AV(i): return {"var": i}
def lit(t, v): return {"lit": {"l": "number", "type": t, "value": v}}
def case(b, s, at, alts): return {"alt_type": at, "alts": alts, "binder": b, "e": "case", "scrut": s}
def dalt(rhs): return {"binders": [], "con": {"c": "default"}, "rhs": rhs}
def lalt(l, rhs): return {"binders": [], "con": {"c": "lit", "lit": l}, "rhs": rhs}
def LE(t, v): return {"e": "lit", "lit": {"l": "number", "type": t, "value": v}}
PW, POLY = {"rep": "word", "t": "prim"}, {"t": "poly"}
VOID = I("void#", "GHC.Internal.Prim", "ghc-internal"); N, T = I("n", o=0), I("t", o=0)
EXT0 = [{"arity": 0, "details": "other", "id": VOID, "lf": "absent", "reps": []}]
def sumdoc(mod, taglit):
    fn = I("fn", mod, "main")
    tag, wp = B(I("tag", o=0), ["word"]), B(I("wp", o=0), ["word"])
    alts = [dalt(LE("int", "111")),
            lalt({"l": "number", "type": "int", "value": "2"}, E(wp["id"])),
            lalt({"l": "number", "type": "int", "value": "3"},
                 {"args": [taglit, AV(wp["id"]), AV(I("nn", o=0))], "e": "app", "fun": fn}),
            dalt(LE("int", "222"))]
    nn = B(I("nn", o=0), ["int"])
    body = case(B(I("tb", o=0), ["int"]), E(tag["id"]), PW, alts)
    callee = bind1(B(fn, ["lifted"], True), clos([tag, wp, nn], body, ["int"]))
    ret = case(B(I("r", o=0), ["int"]), {"args": [AV(N), lit("word", "41"), lit("int", "0")], "e": "app", "fun": fn}, POLY, [dalt(E(I("r", o=0)))])
    thunk = {"binds": [{"binder": B(T, ["lifted"]), "rhs": clos([], E(fn), ["lifted"], "single-entry")}],
             "body": ret, "e": "let", "rec": False}
    caller = bind1(B(I("entry", mod, "main"), ["lifted"], True), clos([B(N, ["int"])], thunk, ["int"]))
    return doc(mod, callee + caller, EXT0)
def colddoc(mod):
    fn, dummy = I("fn", mod, "main"), I("dummy", mod, "main")
    heavy = {"args": [lit("int", "0")] * 30, "e": "app", "fun": dummy}
    tag = B(I("tag", o=0), ["word"])
    body = case(B(I("tb", o=0), ["int"]), E(tag["id"]), PW,
        [dalt(LE("int", "7")),
         lalt({"l": "number", "type": "int", "value": "-1"}, heavy),
         lalt({"l": "number", "type": "word", "value": "18446744073709551615"}, heavy)])
    callee = bind1(B(fn, ["lifted"], True), clos([tag, B(I("x", o=0), ["int"])], body, ["int"]))
    dform = [B(I(f"d{i}", o=i), ["int"]) for i in range(30)]
    dcallee = bind1(B(dummy, ["lifted"], True), clos(dform, LE("int", "5"), ["int"]))
    ret = case(B(I("r", o=0), ["int"]), {"args": [AV(N), lit("int", "0")], "e": "app", "fun": fn}, POLY, [dalt(E(I("r", o=0)))])
    caller = bind1(B(I("entry", mod, "main"), ["lifted"], True), clos([B(N, ["int"])], ret, ["int"]))
    return doc(mod, dcallee + callee + caller, EXT0)
def _docs(td):
    docs = {"W281Sum": sumdoc("W281Sum", lit("int", "2")),
            "W281Neg": sumdoc("W281Neg", lit("int8", "2")),
            "W281Cold": colddoc("W281Cold")}
    out = {}
    for nm, d in docs.items():
        p = td / f"{nm}.jstg.json"; p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True), encoding="utf-8"); out[nm] = p
    return out
PROBE = r'''
package ghcjvm.compiler;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import java.util.zip.*;
public final class W281Probe {
  public static void main(String[] a) throws Exception {
    for (String p : a[0].split(",")) {
      String tag = Path.of(p).getFileName().toString().replace(".jstg.json", "");
      try {
        Map<String, byte[]> es = Main.compile(List.of(Path.of(p)));
        boolean jd = false;
        for (byte[] b : es.values()) { if (new String(b, StandardCharsets.ISO_8859_1).contains("$jvmDirect")) { jd = true; } }
        try (ZipOutputStream z = new ZipOutputStream(Files.newOutputStream(Path.of(a[1], tag + ".jar")))) {
          for (var e : es.entrySet()) { z.putNextEntry(new ZipEntry(e.getKey())); z.write(e.getValue()); z.closeEntry(); }
        }
        System.out.println("OK " + tag + " jvmDirect=" + jd);
      } catch (Throwable t) { System.out.println("REFUSED " + tag + " :: " + t.getMessage()); }
    }
  }
}
'''
CASES = {"W281Sum": [(2, "41"), (3, "41"), (9, "111"), (1, "111")], "W281Cold": [(0, "7")]}
class W281Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory(); td = Path(cls.td.name); cls.docs = _docs(td)
        src = td / "ghcjvm/compiler"; src.mkdir(parents=True); (src / "W281Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java",
            COMP / "JvmDirectWorkerLowering.java", COMP / "ColdArmOutlining.java",
            src / "W281Probe.java"], classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps); cls.outdir = td
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", cls.cp, "ghcjvm.compiler.W281Probe",
            ",".join(str(x) for x in cls.docs.values()), str(td)], cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        cls.compile_out = p.stdout + p.stderr
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def _run(self, mod, n):
        p = subprocess.run([_bin("java"), "--enable-native-access=ALL-UNNAMED", "-cp", str(BUILD / "rts"),
            "ghcjvm.rts.Main", str(self.outdir / f"{mod}.jar"), f"{mod}.entry", str(n)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.returncode, p.stdout.strip(), p.stdout + p.stderr
    def test_regression_worker_admitted_normalized_default_wins(self):
        self.assertIn("OK W281Sum jvmDirect=true", self.compile_out, self.compile_out)
        for n, want in CASES["W281Sum"]:
            rc, got, allout = self._run("W281Sum", n)
            self.assertEqual((rc, got), (0, want), f"W281Sum n={n}: {allout}")
    def test_positive_cold_duplicate_lits_first_match(self):
        self.assertIn("OK W281Cold", self.compile_out, self.compile_out)
        rc, got, allout = self._run("W281Cold", 0)
        self.assertEqual((rc, got), (0, "7"), allout)
    def test_negative_int8_tag_still_refused(self):
        self.assertNotIn("OK W281Neg jvmDirect=true", self.compile_out, self.compile_out); self.assertIn("REFUSED W281Neg", self.compile_out, self.compile_out)
    def test_source_pins(self):
        jd = (COMP / "JvmDirectWorkerLowering.java").read_text()
        ca = (COMP / "ColdArmOutlining.java").read_text()
        self.assertIn("W281-s1b", jd); self.assertIn("W281-s1b", ca)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
