// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.cas.CasStore;
import ghcjvm.compiler.cas.Hash256;
import ghcjvm.compiler.cas.MstgSccHasher;
import ghcjvm.compiler.cas.SccAddress;
import ghcjvm.compiler.cas.SymbolSidecar;
import ghcjvm.compiler.cas.TyConHasher;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.Set;
import java.util.TreeMap;

/**
 * Slice 1 acceptance: canonical MSTG SCC hashing, {@link SymbolSidecar}, and
 * the lossless CAS store.
 *
 * <p>Covers declaration-order invariance, Weisfeiler-Lehman tie-breaking and
 * true automorphisms, alpha-equivalence, SourceNote-shift invariance with
 * sidecar fidelity, negative discrimination, transitive cross-module
 * propagation with store round-trip and tamper detection, and the full
 * 207-module boot-archive corpus.
 */
public final class WaveCasSlice1MstgHasherCheck {
  private WaveCasSlice1MstgHasherCheck() {}

  static int checks;
  static int failures;

  static void check(boolean cond, String name) {
    checks++;
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  // ------------------------------------------------------------- builders

  static Jstg.Ident top(String unit, String module, String ns, String name, int ord) {
    String key = unit + "\0" + module + "\0" + ns + "\0" + name + "\0" + ord;
    return new Jstg.Ident(key, "binding", unit, module, ns, name, null, ord);
  }

  static Jstg.Ident con(String unit, String module, String name) {
    String key = unit + "\0" + module + "\0d\0" + name;
    return new Jstg.Ident(key, "constructor", unit, module, "d", name, null, -1);
  }

  static Jstg.Ident tycon(String unit, String module, String name) {
    String key = unit + "\0" + module + "\0t\0" + name;
    return new Jstg.Ident(key, "tycon", unit, module, "t", name, null, -1);
  }

  static Jstg.Ident local(String name, int ord) {
    return new Jstg.Ident("local:" + name + "#" + ord, "binding", null, null, "v", name, null, ord);
  }

  static Jstg.Binder binder(Jstg.Ident id, Jstg.Rep... reps) {
    return new Jstg.Binder(id, List.of(reps), false);
  }

  static Jstg.Lit numLit(String type, String value) {
    return new Jstg.Lit("number", type, value, null, null, null, null, null);
  }

  static Jstg.Expr var(Jstg.Ident id) {
    return new Jstg.App(id, List.of());
  }

  static Jstg.Closure clos(List<Jstg.Binder> args, Jstg.Expr body, Jstg.Ident... free) {
    return new Jstg.Closure(
        "reentrant", "ccs", List.of(free), List.copyOf(args), body, null, false);
  }

  static Jstg.Op primop(String name) {
    return new Jstg.Op("primop", name, null, null, null, null, null);
  }

  static Jstg.Doc doc(
      String unit,
      String module,
      List<Jstg.Item> bindings,
      Map<String, Jstg.Constructor> cons,
      Map<String, Jstg.TyConEntry> tycons,
      Map<String, Jstg.External> externals) {
    return new Jstg.Doc(
        unit,
        module,
        List.of(),
        List.copyOf(bindings),
        Map.copyOf(cons),
        Map.copyOf(tycons),
        Map.copyOf(externals),
        new Jstg.Interface("00000000000000000000000000000000", Map.of()));
  }

  /** A Bool-like ADT: Bool { True#0, False#1 } with unboxed-slot constructors. */
  static Map<String, Jstg.Constructor> boolCons(String unit, String module) {
    Jstg.Ident t = tycon(unit, module, "Bool");
    Jstg.Ident tr = con(unit, module, "True");
    Jstg.Ident fa = con(unit, module, "False");
    Map<String, Jstg.Constructor> m = new LinkedHashMap<>();
    m.put(tr.key(), new Jstg.Constructor(tr, t, 0, 0, List.of(), null));
    m.put(fa.key(), new Jstg.Constructor(fa, t, 1, 0, List.of(), null));
    return m;
  }

  static Map<String, Jstg.TyConEntry> boolTycons(String unit, String module) {
    Jstg.Ident t = tycon(unit, module, "Bool");
    Map<String, Jstg.TyConEntry> m = new LinkedHashMap<>();
    m.put(
        t.key(),
        new Jstg.TyConEntry(
            t, List.of(con(unit, module, "True"), con(unit, module, "False")), List.of(0, 1)));
    return m;
  }

  // ------------------------------------------------------------- entry point

  // evenN n = case n of { 0 -> True; _ -> oddN n }
  // oddN  n = case n of { 0 -> False; _ -> evenN n }
  static Jstg.Bind evenBind(boolean trueBranch, Jstg.Ident self, Jstg.Ident other) {
    Jstg.Ident n = local("n", 0);
    Jstg.Ident w = local("w", 1);
    Jstg.Expr zero = new Jstg.LitE(numLit("Int", "0"));
    Jstg.Ident tc = con("test", "EvenOdd", trueBranch ? "True" : "False");
    Jstg.Expr base = new Jstg.ConE(tc, List.of(), List.of());
    Jstg.Alt litAlt = new Jstg.Alt("lit", null, numLit("Int", "0"), List.of(), base);
    Jstg.Expr recCall = new Jstg.App(other, List.of(new Jstg.VarArg(n)));
    Jstg.Alt defAlt = new Jstg.Alt("default", null, null, List.of(), recCall);
    Jstg.Expr body =
        new Jstg.CaseE(
            var(n),
            binder(w, Jstg.Rep.LIFTED),
            new Jstg.AltType("prim", 0, null, Jstg.Rep.INT),
            List.of(litAlt, defAlt));
    // Reference `zero` check keeps the literal-shape helper honest below.
    check(zero instanceof Jstg.LitE, "evenOdd literal fixture well-formed");
    return new Jstg.Bind(
        binder(self, Jstg.Rep.LIFTED), clos(List.of(binder(n, Jstg.Rep.LIFTED)), body));
  }

  static Jstg.Doc evenOddDoc(boolean swapped, boolean splitGroups) {
    Jstg.Ident even = top("test", "EvenOdd", "v", "evenN", 0);
    Jstg.Ident odd = top("test", "EvenOdd", "v", "oddN", 1);
    Jstg.Bind e = evenBind(true, even, odd);
    Jstg.Bind o = evenBind(false, odd, even);
    List<Jstg.Item> items;
    if (splitGroups) {
      items =
          List.of(
              new Jstg.BindGroup(false, List.of(e)), new Jstg.BindGroup(false, List.of(o)));
    } else if (swapped) {
      items = List.of(new Jstg.BindGroup(true, List.of(o, e)));
    } else {
      items = List.of(new Jstg.BindGroup(true, List.of(e, o)));
    }
    return doc("test", "EvenOdd", items, boolCons("test", "EvenOdd"), boolTycons("test", "EvenOdd"), Map.of());
  }

  static void declarationOrderInvariance() {
    MstgSccHasher.Result a = MstgSccHasher.hashDoc(evenOddDoc(false, false));
    MstgSccHasher.Result b = MstgSccHasher.hashDoc(evenOddDoc(true, false));
    MstgSccHasher.Result c = MstgSccHasher.hashDoc(evenOddDoc(false, true));
    String even = top("test", "EvenOdd", "v", "evenN", 0).key();
    String odd = top("test", "EvenOdd", "v", "oddN", 1).key();
    SccAddress ae = a.addressOf(even);
    SccAddress ao = a.addressOf(odd);
    check(ae != null && ao != null, "evenOdd both bindings addressed");
    check(ae.equals(b.addressOf(even)), "evenOdd evenN stable under declaration swap");
    check(ao.equals(b.addressOf(odd)), "evenOdd oddN stable under declaration swap");
    check(ae.equals(c.addressOf(even)), "evenOdd evenN stable across split groups");
    check(ao.equals(c.addressOf(odd)), "evenOdd oddN stable across split groups");
    check(ae.sccHash().equals(ao.sccHash()), "evenOdd mutual pair shares H_scc");
    check(ae.projectionIndex() != ao.projectionIndex(), "evenOdd distinct projection indices");
    check(a.componentCount() == 1, "evenOdd single minimal SCC, not per-group");
    check(b.componentCount() == 1 && c.componentCount() == 1, "evenOdd SCC count stable");
    check(a.danglingLocalRefs().isEmpty(), "evenOdd no dangling locals");
  }

  // f0 x = f1 x ; f1 x = f2 x ; f2 x = case x of { 0 -> x; _ -> f0 x }
  static Jstg.Bind cycleBind(String name, int ord, Jstg.Ident target, boolean rich) {
    Jstg.Ident self = top("test", "Cycle", "v", name, ord);
    Jstg.Ident x = local("x", 0);
    Jstg.Expr body;
    if (!rich) {
      body = new Jstg.App(target, List.of(new Jstg.VarArg(x)));
    } else {
      Jstg.Ident w = local("w", 1);
      Jstg.Alt lit =
          new Jstg.Alt("lit", null, numLit("Int", "0"), List.of(), var(x));
      Jstg.Alt def =
          new Jstg.Alt(
              "default",
              null,
              null,
              List.of(),
              new Jstg.App(target, List.of(new Jstg.VarArg(x))));
      body =
          new Jstg.CaseE(
              var(x),
              binder(w, Jstg.Rep.LIFTED),
              new Jstg.AltType("prim", 0, null, Jstg.Rep.INT),
              List.of(lit, def));
    }
    return new Jstg.Bind(binder(self, Jstg.Rep.LIFTED), clos(List.of(binder(x, Jstg.Rep.LIFTED)), body));
  }

  static void asymmetricCycleTieBreaking() {
    String[] names = {"f0", "f1", "f2"};
    List<int[]> perms = new ArrayList<>();
    permute(new int[] {0, 1, 2}, 0, perms);
    check(perms.size() == 6, "cycle all 3!=6 permutations enumerated");
    List<MstgSccHasher.Result> results = new ArrayList<>();
    for (int[] p : perms) {
      List<Jstg.Bind> binds = new ArrayList<>();
      for (int i : p) {
        // f0->f1, f1->f2, f2->f0 regardless of declaration slot.
        String tgt = names[i].equals("f0") ? "f1" : names[i].equals("f1") ? "f2" : "f0";
        binds.add(
            cycleBind(
                names[i], i, top("test", "Cycle", "v", tgt, indexOf(names, tgt)), names[i].equals("f2")));
      }
      MstgSccHasher.Result r =
          MstgSccHasher.hashDoc(
              doc("test", "Cycle", List.of(new Jstg.BindGroup(true, binds)), Map.of(), Map.of(), Map.of()));
      results.add(r);
      check(r.componentCount() == 1, "cycle permutation forms one SCC");
    }
    MstgSccHasher.Result first = results.get(0);
    for (String n : names) {
      String key = top("test", "Cycle", "v", n, indexOf(names, n)).key();
      SccAddress want = first.addressOf(key);
      check(want != null, "cycle " + n + " addressed");
      for (int i = 1; i < results.size(); i++) {
        check(want.equals(results.get(i).addressOf(key)), "cycle " + n + " stable over permutation " + i);
      }
    }
    // f0 and f1 tie on preHash (identical modulo outgoing edge) yet land on
    // distinct, deterministic slots after WL refinement.
    Set<Integer> slots = new HashSet<>();
    for (String n : names) {
      slots.add(first.addressOf(top("test", "Cycle", "v", n, indexOf(names, n)).key()).projectionIndex());
    }
    check(slots.equals(Set.of(0, 1, 2)), "cycle WL assigns distinct slots 0,1,2");
  }

  static int indexOf(String[] xs, String v) {
    for (int i = 0; i < xs.length; i++) {
      if (xs[i].equals(v)) {
        return i;
      }
    }
    throw new IllegalArgumentException(v);
  }

  static void permute(int[] a, int from, List<int[]> out) {
    if (from == a.length) {
      out.add(a.clone());
      return;
    }
    for (int i = from; i < a.length; i++) {
      int t = a[from];
      a[from] = a[i];
      a[i] = t;
      permute(a, from + 1, out);
      t = a[from];
      a[from] = a[i];
      a[i] = t;
    }
  }

  // p x = q (x -# 1#) ; q x = p (x -# 1#): a genuine 2-node automorphism.
  static Jstg.Bind subBind(String name, int ord, Jstg.Ident target) {
    Jstg.Ident self = top("test", "Auto", "v", name, ord);
    Jstg.Ident x = local("x", 7);
    Jstg.Expr dec =
        new Jstg.OpE(
            primop("-#"),
            List.of(new Jstg.VarArg(x), new Jstg.LitArg(numLit("Int#", "1"))),
            List.of(),
            null);
    // Apply the decremented value: q (x -# 1#) via a let to keep it a tree.
    Jstg.Ident d = local("d", 8);
    Jstg.Expr body =
        new Jstg.LetE(
            false,
            false,
            List.of(new Jstg.Bind(binder(d, Jstg.Rep.INT), clos(List.of(), dec))),
            new Jstg.App(target, List.of(new Jstg.VarArg(d))));
    return new Jstg.Bind(binder(self, Jstg.Rep.LIFTED), clos(List.of(binder(x, Jstg.Rep.LIFTED)), body));
  }

  static void genuineAutomorphism() {
    MstgSccHasher.Result fwd =
        MstgSccHasher.hashDoc(
            doc(
                "test",
                "Auto",
                List.of(
                    new Jstg.BindGroup(
                        true,
                        List.of(
                            subBind("p", 0, top("test", "Auto", "v", "q", 1)),
                            subBind("q", 1, top("test", "Auto", "v", "p", 0))))),
                Map.of(),
                Map.of(),
                Map.of()));
    MstgSccHasher.Result rev =
        MstgSccHasher.hashDoc(
            doc(
                "test",
                "Auto",
                List.of(
                    new Jstg.BindGroup(
                        true,
                        List.of(
                            subBind("q", 1, top("test", "Auto", "v", "p", 0)),
                            subBind("p", 0, top("test", "Auto", "v", "q", 1))))),
                Map.of(),
                Map.of(),
                Map.of()));
    String p = top("test", "Auto", "v", "p", 0).key();
    String q = top("test", "Auto", "v", "q", 1).key();
    check(fwd.addressOf(p).equals(rev.addressOf(p)), "automorphism p stable under swap");
    check(fwd.addressOf(q).equals(rev.addressOf(q)), "automorphism q stable under swap");
    check(
        fwd.addressOf(p).sccHash().equals(fwd.addressOf(q).sccHash()),
        "automorphism pair shares H_scc");
  }

  public static void main(String[] args) throws Exception {
    declarationOrderInvariance();
    asymmetricCycleTieBreaking();
    genuineAutomorphism();
    alphaEquivalence();
    sourceNoteShift();
    negativeDiscrimination();
    nominalTag();
    transitivePropagationAndStore();
    corpusQualification();
    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " checks failed");
    }
  }

  // big f n = let rec h a = f a; k b = h b in
  //           case n of { _ -> case (Pair n n) of { MkPair p q -> let r = h p in k r } }
  static Map<String, Jstg.Constructor> pairCons(String unit, String module) {
    Jstg.Ident t = tycon(unit, module, "Pair");
    Jstg.Ident mk = con(unit, module, "MkPair");
    Map<String, Jstg.Constructor> m = new LinkedHashMap<>();
    m.put(
        mk.key(),
        new Jstg.Constructor(mk, t, 0, 2, List.of(Jstg.Rep.LIFTED, Jstg.Rep.LIFTED), null));
    return m;
  }

  static Map<String, Jstg.TyConEntry> pairTycons(String unit, String module) {
    Jstg.Ident t = tycon(unit, module, "Pair");
    Map<String, Jstg.TyConEntry> m = new LinkedHashMap<>();
    m.put(t.key(), new Jstg.TyConEntry(t, List.of(con(unit, module, "MkPair")), List.of(0)));
    return m;
  }

  static Jstg.Doc bigDoc(boolean renamed, boolean swapGroup) {
    String s = renamed ? "2" : "";
    int o = renamed ? 100 : 0;
    Jstg.Ident f = local("f" + s, 10 + o);
    Jstg.Ident n = local("n" + s, 11 + o);
    Jstg.Ident h = local("h" + s, 20 + o);
    Jstg.Ident k = local("k" + s, 21 + o);
    Jstg.Ident a = local("a" + s, 30 + o);
    Jstg.Ident b = local("b" + s, 31 + o);
    Jstg.Ident cb = local("cb" + s, 40 + o);
    Jstg.Ident w = local("w" + s, 41 + o);
    Jstg.Ident p = local("p" + s, 50 + o);
    Jstg.Ident q = local("q" + s, 51 + o);
    Jstg.Ident r = local("r" + s, 60 + o);
    Jstg.Bind hb =
        new Jstg.Bind(
            binder(h, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(a, Jstg.Rep.LIFTED)),
                new Jstg.App(f, List.of(new Jstg.VarArg(a))),
                f));
    Jstg.Bind kb =
        new Jstg.Bind(
            binder(k, Jstg.Rep.LIFTED),
            clos(List.of(binder(b, Jstg.Rep.LIFTED)), new Jstg.App(h, List.of(new Jstg.VarArg(b))), h));
    List<Jstg.Bind> group = swapGroup ? List.of(kb, hb) : List.of(hb, kb);
    Jstg.Ident mk = con("test", "Alpha", "MkPair");
    Jstg.Expr innerCase =
        new Jstg.CaseE(
            new Jstg.ConE(mk, List.of(new Jstg.VarArg(n), new Jstg.VarArg(n)), List.of()),
            binder(w, Jstg.Rep.LIFTED),
            new Jstg.AltType("alg", 0, tycon("test", "Alpha", "Pair"), null),
            List.of(
                new Jstg.Alt(
                    "data",
                    mk,
                    null,
                    List.of(binder(p, Jstg.Rep.LIFTED), binder(q, Jstg.Rep.LIFTED)),
                    new Jstg.LetE(
                        false,
                        false,
                        List.of(
                            new Jstg.Bind(
                                binder(r, Jstg.Rep.LIFTED),
                                clos(List.of(), new Jstg.App(h, List.of(new Jstg.VarArg(p)))))),
                        new Jstg.App(k, List.of(new Jstg.VarArg(r)))))));
    Jstg.Expr body =
        new Jstg.LetE(
            false,
            true,
            group,
            new Jstg.CaseE(
                var(n),
                binder(cb, Jstg.Rep.LIFTED),
                new Jstg.AltType("prim", 0, null, Jstg.Rep.INT),
                List.of(new Jstg.Alt("default", null, null, List.of(), innerCase))));
    Jstg.Ident big = top("test", "Alpha", "v", "big", 0);
    Jstg.Bind top =
        new Jstg.Bind(
            binder(big, Jstg.Rep.LIFTED),
            clos(List.of(binder(f, Jstg.Rep.LIFTED), binder(n, Jstg.Rep.LIFTED)), body));
    return doc(
        "test",
        "Alpha",
        List.of(new Jstg.BindGroup(false, List.of(top))),
        pairCons("test", "Alpha"),
        pairTycons("test", "Alpha"),
        Map.of());
  }

  static void alphaEquivalence() {
    MstgSccHasher.Result base = MstgSccHasher.hashDoc(bigDoc(false, false));
    MstgSccHasher.Result renamed = MstgSccHasher.hashDoc(bigDoc(true, true));
    String big = top("test", "Alpha", "v", "big", 0).key();
    check(base.addressOf(big) != null, "alpha base addressed");
    check(
        base.addressOf(big).equals(renamed.addressOf(big)),
        "alpha renamed locals plus swapped rec group identical H_mstg");
    check(base.addresses().equals(renamed.addresses()), "alpha full address maps identical");
    check(base.componentCount() == 1, "alpha single top-level component");
    check(base.danglingLocalRefs().isEmpty(), "alpha no dangling locals");
  }

  static Jstg.Doc tickedEvenOdd(String file, int base) {
    Jstg.Ident even = top("test", "EvenOdd", "v", "evenN", 0);
    Jstg.Ident odd = top("test", "EvenOdd", "v", "oddN", 1);
    Jstg.Bind e = evenBind(true, even, odd);
    Jstg.Bind o = evenBind(false, odd, even);
    Jstg.Closure ec = (Jstg.Closure) e.rhs();
    Jstg.Closure oc = (Jstg.Closure) o.rhs();
    Jstg.Bind et =
        new Jstg.Bind(
            e.binder(),
            new Jstg.Closure(
                ec.update(),
                ec.ccs(),
                ec.free(),
                ec.args(),
                new Jstg.TickE("source " + file + ":" + base + ":5:" + base + ":20:ticked", ec.body()),
                ec.typeReps(),
                ec.deadEnd()));
    Jstg.Bind ot =
        new Jstg.Bind(
            o.binder(),
            new Jstg.Closure(
                oc.update(),
                oc.ccs(),
                oc.free(),
                oc.args(),
                new Jstg.TickE(
                    "source " + file + ":" + (base + 30) + ":7:" + (base + 30) + ":22:tocked",
                    oc.body()),
                oc.typeReps(),
                oc.deadEnd()));
    return doc(
        "test",
        "EvenOdd",
        List.of(new Jstg.BindGroup(true, List.of(et, ot))),
        boolCons("test", "EvenOdd"),
        boolTycons("test", "EvenOdd"),
        Map.of());
  }

  static void sourceNoteShift() {
    MstgSccHasher.Result pre = MstgSccHasher.hashDoc(tickedEvenOdd("Even/Orig.hs", 10));
    MstgSccHasher.Result post = MstgSccHasher.hashDoc(tickedEvenOdd("Even/Moved.hs", 60));
    String even = top("test", "EvenOdd", "v", "evenN", 0).key();
    String odd = top("test", "EvenOdd", "v", "oddN", 1).key();
    check(pre.addressOf(even).equals(post.addressOf(even)), "sourceNote evenN H_mstg shift-invariant");
    check(pre.addressOf(odd).equals(post.addressOf(odd)), "sourceNote oddN H_mstg shift-invariant");
    check(
        pre.addressOf(even).lexicalCostCenterId() == post.addressOf(even).lexicalCostCenterId(),
        "sourceNote evenN costCenterId shift-invariant");
    check(
        pre.addressOf(odd).lexicalCostCenterId() == post.addressOf(odd).lexicalCostCenterId(),
        "sourceNote oddN costCenterId shift-invariant");
    SymbolSidecar.SymbolEntry pe = pre.sidecar().byKey(even);
    SymbolSidecar.SymbolEntry qe = post.sidecar().byKey(even);
    check(pe != null && qe != null, "sourceNote sidecar entries present");
    check(
        pe.spans().equals(List.of(new SymbolSidecar.SourceSpan("Even/Orig.hs", 10, 5, 10, 20, "ticked"))),
        "sourceNote pre-shift span exact");
    check(
        qe.spans()
            .equals(List.of(new SymbolSidecar.SourceSpan("Even/Moved.hs", 60, 5, 60, 20, "ticked"))),
        "sourceNote post-shift span exact");
    SymbolSidecar.SymbolEntry byCc = post.sidecar().byCostCenterId(qe.lexicalCostCenterId());
    check(byCc != null && byCc.occName().equals("evenN"), "sourceNote costCenterId resolves to evenN");
    MstgSccHasher.Result plain = MstgSccHasher.hashDoc(evenOddDoc(false, false));
    check(
        plain.addressOf(even).equals(pre.addressOf(even)),
        "sourceNote stripped tick equals unticked hash");
    // Semantic ticks are preserved: two singleton docs differing only by a
    // prof tick (same unresolved oddN reference on both sides) hash distinctly.
    Jstg.Ident evenId = top("test", "EvenOdd", "v", "evenN", 0);
    Jstg.Ident oddId = top("test", "EvenOdd", "v", "oddN", 1);
    Jstg.Closure ec0 = (Jstg.Closure) evenBind(true, evenId, oddId).rhs();
    Jstg.Bind plainBind =
        new Jstg.Bind(
            binder(evenId, Jstg.Rep.LIFTED),
            new Jstg.Closure(
                ec0.update(), ec0.ccs(), ec0.free(), ec0.args(), ec0.body(), ec0.typeReps(), ec0.deadEnd()));
    Jstg.Bind profBind =
        new Jstg.Bind(
            binder(evenId, Jstg.Rep.LIFTED),
            new Jstg.Closure(
                ec0.update(),
                ec0.ccs(),
                ec0.free(),
                ec0.args(),
                new Jstg.TickE("prof", ec0.body()),
                ec0.typeReps(),
                ec0.deadEnd()));
    MstgSccHasher.Result plainSingle =
        MstgSccHasher.hashDoc(
            doc(
                "test",
                "EvenOdd",
                List.of(new Jstg.BindGroup(false, List.of(plainBind))),
                boolCons("test", "EvenOdd"),
                boolTycons("test", "EvenOdd"),
                Map.of()));
    MstgSccHasher.Result profSingle =
        MstgSccHasher.hashDoc(
            doc(
                "test",
                "EvenOdd",
                List.of(new Jstg.BindGroup(false, List.of(profBind))),
                boolCons("test", "EvenOdd"),
                boolTycons("test", "EvenOdd"),
                Map.of()));
    check(
        plainSingle.unresolvedExternals().equals(profSingle.unresolvedExternals()),
        "sourceNote prof vs plain share the unresolved oddN reference");
    check(
        !plainSingle.addressOf(evenId.key()).sccHash().equals(profSingle.addressOf(evenId.key()).sccHash()),
        "sourceNote semantic prof tick changes H_mstg");
  }

  static Jstg.Expr intPlusBody(Jstg.Ident x, String op, String lit) {
    return new Jstg.OpE(
        primop(op),
        List.of(new Jstg.VarArg(x), new Jstg.LitArg(numLit("Int#", lit))),
        List.of(),
        null);
  }

  static MstgSccHasher.Result singleOpDoc(String op, String lit) {
    Jstg.Ident f = top("test", "Disc", "v", "f", 0);
    Jstg.Ident x = local("x", 0);
    Jstg.Bind b =
        new Jstg.Bind(
            binder(f, Jstg.Rep.LIFTED),
            clos(List.of(binder(x, Jstg.Rep.LIFTED)), intPlusBody(x, op, lit)));
    return MstgSccHasher.hashDoc(
        doc("test", "Disc", List.of(new Jstg.BindGroup(false, List.of(b))), Map.of(), Map.of(), Map.of()));
  }

  static Jstg.Ident extFun() {
    return top("test", "Disc", "v", "ext", 9);
  }

  static void negativeDiscrimination() {
    String f = top("test", "Disc", "v", "f", 0).key();
    Hash256 plus = singleOpDoc("+#", "1").addressOf(f).sccHash();
    Hash256 minus = singleOpDoc("-#", "1").addressOf(f).sccHash();
    check(!plus.equals(minus), "discriminate +# vs -#");
    Hash256 one = singleOpDoc("+#", "1").addressOf(f).sccHash();
    Hash256 zero = singleOpDoc("+#", "0").addressOf(f).sccHash();
    check(!one.equals(zero), "discriminate literal 1 vs 0");
    Jstg.Ident g = top("test", "Disc", "v", "g", 1);
    Jstg.Ident x = local("x", 0);
    Jstg.Ident y = local("y", 1);
    Jstg.Bind xy =
        new Jstg.Bind(
            binder(g, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(x, Jstg.Rep.LIFTED), binder(y, Jstg.Rep.LIFTED)),
                new Jstg.App(extFun(), List.of(new Jstg.VarArg(x), new Jstg.VarArg(y)))));
    Jstg.Bind yx =
        new Jstg.Bind(
            binder(g, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(x, Jstg.Rep.LIFTED), binder(y, Jstg.Rep.LIFTED)),
                new Jstg.App(extFun(), List.of(new Jstg.VarArg(y), new Jstg.VarArg(x)))));
    Hash256 hxy =
        MstgSccHasher.hashDoc(
                doc("test", "Disc", List.of(new Jstg.BindGroup(false, List.of(xy))), Map.of(), Map.of(), Map.of()))
            .addressOf(g.key())
            .sccHash();
    Hash256 hyx =
        MstgSccHasher.hashDoc(
                doc("test", "Disc", List.of(new Jstg.BindGroup(false, List.of(yx))), Map.of(), Map.of(), Map.of()))
            .addressOf(g.key())
            .sccHash();
    check(!hxy.equals(hyx), "discriminate argument order f(x,y) vs f(y,x)");
    Jstg.Ident t = top("test", "Disc", "v", "t", 2);
    Jstg.Bind bt =
        new Jstg.Bind(
            binder(t, Jstg.Rep.LIFTED),
            clos(List.of(), new Jstg.ConE(con("test", "Disc", "True"), List.of(), List.of())));
    Jstg.Bind bf =
        new Jstg.Bind(
            binder(t, Jstg.Rep.LIFTED),
            clos(List.of(), new Jstg.ConE(con("test", "Disc", "False"), List.of(), List.of())));
    Hash256 ht =
        MstgSccHasher.hashDoc(
                doc(
                    "test",
                    "Disc",
                    List.of(new Jstg.BindGroup(false, List.of(bt))),
                    boolCons("test", "Disc"),
                    boolTycons("test", "Disc"),
                    Map.of()))
            .addressOf(t.key())
            .sccHash();
    Hash256 hf =
        MstgSccHasher.hashDoc(
                doc(
                    "test",
                    "Disc",
                    List.of(new Jstg.BindGroup(false, List.of(bf))),
                    boolCons("test", "Disc"),
                    boolTycons("test", "Disc"),
                    Map.of()))
            .addressOf(t.key())
            .sccHash();
    check(!ht.equals(hf), "discriminate constructor tag True vs False");
  }

  static Jstg.Doc newtypeDoc(String name, String conName) {
    Jstg.Ident t = tycon("test", "Money", name);
    Jstg.Ident c = con("test", "Money", conName);
    Map<String, Jstg.Constructor> cons = new LinkedHashMap<>();
    cons.put(c.key(), new Jstg.Constructor(c, t, 0, 1, List.of(Jstg.Rep.LIFTED), null));
    Map<String, Jstg.TyConEntry> tys = new LinkedHashMap<>();
    tys.put(t.key(), new Jstg.TyConEntry(t, List.of(c), List.of(0)));
    return doc("test", "Money", List.of(), cons, tys, Map.of());
  }

  static void nominalTag() {
    Jstg.Doc usd = newtypeDoc("Usd", "MkUsd");
    Jstg.Doc eur = newtypeDoc("Eur", "MkEur");
    String usdKey = tycon("test", "Money", "Usd").key();
    String eurKey = tycon("test", "Money", "Eur").key();
    Hash256 structUsd = TyConHasher.hashDoc(usd, Set.of()).componentOfTycon(usdKey).hash();
    Hash256 structEur = TyConHasher.hashDoc(eur, Set.of()).componentOfTycon(eurKey).hash();
    check(structUsd.equals(structEur), "nominal structural Usd/Eur collide");
    Hash256 nomUsd = TyConHasher.hashDoc(usd, Set.of(usdKey)).componentOfTycon(usdKey).hash();
    Hash256 nomEur = TyConHasher.hashDoc(eur, Set.of(eurKey)).componentOfTycon(eurKey).hash();
    check(!nomUsd.equals(nomEur), "nominal NominalTag Usd/Eur distinct");
    check(!nomUsd.equals(structUsd), "nominal salt changes Usd itself");
    Hash256 vStructUsd = wrapNewtypeValue(usd, usdKey, Set.of());
    Hash256 vStructEur = wrapNewtypeValue(eur, eurKey, Set.of());
    check(vStructUsd.equals(vStructEur), "nominal value-level structural collision");
    Hash256 vNomUsd = wrapNewtypeValue(usd, usdKey, Set.of(usdKey));
    Hash256 vNomEur = wrapNewtypeValue(eur, eurKey, Set.of(eurKey));
    check(!vNomUsd.equals(vNomEur), "nominal value-level NominalTag distinct");
  }

  static Hash256 wrapNewtypeValue(Jstg.Doc adtDoc, String tyconKey, Set<String> nominal) {
    Jstg.TyConEntry entry = adtDoc.tycons().get(tyconKey);
    Jstg.Ident conId = entry.constructors().get(0);
    Jstg.Ident w = top("test", "Money", "v", "wrap", 0);
    Jstg.Ident x = local("x", 0);
    Jstg.Bind b =
        new Jstg.Bind(
            binder(w, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(x, Jstg.Rep.LIFTED)),
                new Jstg.ConE(conId, List.of(new Jstg.VarArg(x)), List.of())));
    Jstg.Doc full =
        new Jstg.Doc(
            adtDoc.unit(),
            adtDoc.module(),
            List.of(),
            List.of(new Jstg.BindGroup(false, List.of(b))),
            adtDoc.constructors(),
            adtDoc.tycons(),
            Map.of(),
            new Jstg.Interface("00000000000000000000000000000000", Map.of()));
    return MstgSccHasher.hashDoc(full, Map.of(), nominal).addressOf(w.key()).sccHash();
  }

  static Jstg.Doc libDoc(String lit, boolean renamed) {
    Jstg.Ident libF = top("lib", "Lib", "v", "libF", 0);
    Jstg.Ident x = renamed ? local("x2", 99) : local("x", 0);
    Jstg.Bind b =
        new Jstg.Bind(
            binder(libF, Jstg.Rep.LIFTED), clos(List.of(binder(x, Jstg.Rep.LIFTED)), intPlusBody(x, "+#", lit)));
    return doc("lib", "Lib", List.of(new Jstg.BindGroup(false, List.of(b))), Map.of(), Map.of(), Map.of());
  }

  static MstgSccHasher.Result appDoc(Map<String, SccAddress> upstream) {
    Jstg.Ident appF = top("app", "App", "v", "appF", 0);
    Jstg.Ident y = local("y", 0);
    Jstg.Bind b =
        new Jstg.Bind(
            binder(appF, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(y, Jstg.Rep.LIFTED)),
                new Jstg.App(
                    top("lib", "Lib", "v", "libF", 0), List.of(new Jstg.VarArg(y)))));
    return MstgSccHasher.hashDoc(
        doc("app", "App", List.of(new Jstg.BindGroup(false, List.of(b))), Map.of(), Map.of(), Map.of()),
        upstream,
        Set.of());
  }

  static void transitivePropagationAndStore() throws Exception {
    String libF = top("lib", "Lib", "v", "libF", 0).key();
    String appF = top("app", "App", "v", "appF", 0).key();
    MstgSccHasher.Result lib = MstgSccHasher.hashDoc(libDoc("1", false));
    MstgSccHasher.Result app = appDoc(lib.addresses());
    check(lib.addressOf(libF) != null && app.addressOf(appF) != null, "transitive both modules addressed");
    // Alpha-renaming inside Lib: zero downstream invalidation.
    MstgSccHasher.Result libAlpha = MstgSccHasher.hashDoc(libDoc("1", true));
    check(libAlpha.addressOf(libF).equals(lib.addressOf(libF)), "transitive alpha Lib H_mstg unchanged");
    MstgSccHasher.Result appAlpha = appDoc(libAlpha.addresses());
    check(
        appAlpha.addressOf(appF).equals(app.addressOf(appF)),
        "transitive alpha Lib leaves App H_mstg unchanged");
    // Semantic edit inside Lib propagates downstream.
    MstgSccHasher.Result libEdit = MstgSccHasher.hashDoc(libDoc("2", false));
    check(!libEdit.addressOf(libF).equals(lib.addressOf(libF)), "transitive edit changes Lib H_mstg");
    MstgSccHasher.Result appEdit = appDoc(libEdit.addresses());
    check(
        !appEdit.addressOf(appF).equals(app.addressOf(appF)), "transitive edit changes App H_mstg");
    // CasStore round-trip (in-memory).
    CasStore mem = CasStore.inMemory();
    byte[] payload = app.addressOf(appF).sccHash().bytes();
    String sidecarJson = app.sidecar().toJson();
    Hash256 put =
        mem.putScc(payload, sidecarJson, Map.of("Entry", new byte[] {1, 2, 3, 4}));
    check(put.equals(Hash256.hash(payload)), "store put returns content address");
    check(mem.contains(put), "store contains fresh entry");
    CasStore.Entry got = mem.readScc(put);
    check(java.util.Arrays.equals(got.canonicalBytes(), payload), "store round-trip payload bytes");
    check(got.sidecarJson().equals(sidecarJson), "store round-trip sidecar JSON");
    check(
        java.util.Arrays.equals(mem.readClassArtifact(put, "Entry"), new byte[] {1, 2, 3, 4}),
        "store round-trip class artifact");
    check(!mem.contains(Hash256.hash(new byte[] {9})), "store missing entry reported absent");
    // Dir-backed store: round-trip, tamper detection, missing entry.
    Path tmp = Files.createTempDirectory("cas-slice1");
    CasStore disk = CasStore.at(tmp);
    Hash256 dput = disk.putScc(payload, sidecarJson, Map.of("Entry", new byte[] {5, 6, 7}));
    check(dput.equals(put), "store dir-backed agrees with in-memory address");
    CasStore.Entry dgot = disk.readScc(dput);
    check(java.util.Arrays.equals(dgot.canonicalBytes(), payload), "store dir-backed round-trip");
    SymbolSidecar round = SymbolSidecar.fromJson(dgot.sidecarJson());
    check(
        round.byKey(appF) != null
            && round.byKey(appF).address().equals(app.addressOf(appF)),
        "store sidecar JSON survives CasStore round-trip");
    Path sccFile =
        tmp.resolve("v1/mstg/" + dput.toHex().substring(0, 2) + "/" + dput.toHex() + ".scc.json");
    byte[] raw = Files.readAllBytes(sccFile);
    raw[raw.length - 2] ^= 0x01;
    Files.write(sccFile, raw);
    boolean sccTamper = false;
    try {
      CasStore.at(tmp).readScc(dput);
    } catch (CasStore.CorruptedException e) {
      sccTamper = true;
    }
    check(sccTamper, "store tampered scc payload fails closed");
    Hash256 reput = disk.putScc(payload, sidecarJson, Map.of());
    check(reput.equals(dput), "store re-put restores entry");
    Path sidecarFile =
        tmp.resolve("v1/mstg/" + dput.toHex().substring(0, 2) + "/" + dput.toHex() + ".sidecar.json");
    byte[] sraw = Files.readAllBytes(sidecarFile);
    sraw[sraw.length - 3] ^= 0x02;
    Files.write(sidecarFile, sraw);
    boolean sidecarTamper = false;
    try {
      CasStore.at(tmp).readScc(dput);
    } catch (CasStore.CorruptedException e) {
      sidecarTamper = true;
    }
    check(sidecarTamper, "store tampered sidecar fails closed");
    boolean missingFails = false;
    try {
      CasStore.at(tmp).readScc(Hash256.hash(new byte[] {7, 7, 7}));
    } catch (java.io.IOException e) {
      missingFails = e instanceof CasStore.CorruptedException;
    }
    check(missingFails, "store missing entry fails closed");
    boolean classTamper = false;
    try {
      disk.readClassArtifact(Hash256.hash(new byte[] {7, 7, 7}), "Entry");
    } catch (java.io.IOException e) {
      classTamper = e instanceof CasStore.CorruptedException;
    }
    check(classTamper, "store missing class artifact fails closed");
  }

  // ------------------------------------------------------------- corpus

  static Path asDocsDir(Path candidate) {
    if (candidate == null || !Files.isDirectory(candidate)) {
      return null;
    }
    try (DirectoryStream<Path> ds = Files.newDirectoryStream(candidate, "*.jstg.json")) {
      if (ds.iterator().hasNext()) {
        return candidate;
      }
    } catch (Exception e) {
      return null;
    }
    Path docs = candidate.resolve("docs");
    if (!Files.isDirectory(docs)) {
      return null;
    }
    try (DirectoryStream<Path> ds = Files.newDirectoryStream(docs, "*.jstg.json")) {
      if (ds.iterator().hasNext()) {
        return docs;
      }
    } catch (Exception e) {
      return null;
    }
    return null;
  }

  static Path bootDocsDir() {
    String prop = System.getProperty("ghcjvm.bootDocsDir");
    if (prop != null && !prop.isBlank()) {
      Path p = asDocsDir(Path.of(prop));
      if (p != null) {
        return p;
      }
    }
    String env = System.getenv("GHC_JVM_BOOT_DOCS");
    if (env != null && !env.isBlank()) {
      Path p = asDocsDir(Path.of(env));
      if (p != null) {
        return p;
      }
    }
    Path rel = asDocsDir(Path.of(".build/boot-archive"));
    if (rel != null) {
      return rel;
    }
    Path relUp = asDocsDir(Path.of("../.build/boot-archive"));
    if (relUp != null) {
      return relUp;
    }
    Path abs = asDocsDir(Path.of("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive"));
    if (abs != null) {
      return abs;
    }
    return null;
  }

  static int topLevelBinders(Jstg.Doc d) {
    int n = 0;
    for (Jstg.Item item : d.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        n += g.binds().size();
      } else if (item instanceof Jstg.StringItem) {
        n++;
      }
    }
    return n;
  }

  static Jstg.Doc permuted(Jstg.Doc d, int seed) {
    List<Jstg.Bind> all = new ArrayList<>();
    List<Jstg.Item> strings = new ArrayList<>();
    for (Jstg.Item item : d.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        all.addAll(g.binds());
      } else {
        strings.add(item);
      }
    }
    Collections.shuffle(all, new Random(seed));
    List<Jstg.Bind> wrapped = new ArrayList<>();
    int i = 0;
    for (Jstg.Bind b : all) {
      Jstg.Rhs rhs = b.rhs();
      if (rhs instanceof Jstg.Closure c) {
        String tick =
            "source Corpus/Shifted.hs:"
                + (1000 + i * 10)
                + ":1:"
                + (1005 + i * 10)
                + ":80:auto"
                + i;
        rhs =
            new Jstg.Closure(
                c.update(), c.ccs(), c.free(), c.args(), new Jstg.TickE(tick, c.body()), c.typeReps(), c.deadEnd());
      }
      wrapped.add(new Jstg.Bind(b.binder(), rhs));
      i++;
    }
    List<Jstg.Item> items = new ArrayList<>(strings);
    items.add(new Jstg.BindGroup(true, wrapped));
    return new Jstg.Doc(
        d.unit(), d.module(), d.requires(), items, d.constructors(), d.tycons(), d.externals(), d.iface());
  }

  static void corpusQualification() throws Exception {
    Path dir = bootDocsDir();
    check(dir != null, "corpus boot-archive docs directory found");
    if (dir == null) {
      return;
    }
    List<Path> files = new ArrayList<>();
    try (DirectoryStream<Path> ds = Files.newDirectoryStream(dir, "*.jstg.json")) {
      for (Path p : ds) {
        files.add(p);
      }
    }
    files.sort((a, b) -> a.getFileName().toString().compareTo(b.getFileName().toString()));
    check(files.size() == 207, "corpus has all 207 module docs (found " + files.size() + ")");
    Set<String> sample = Set.of("GHC.Internal.Base", "GHC.Internal.List", "Data.Either");
    Map<String, MstgSccHasher.Result> originals = new TreeMap<>();
    Map<String, Jstg.Doc> docs = new TreeMap<>();
    for (Path p : files) {
      String name = p.getFileName().toString().replace(".jstg.json", "");
      byte[] bytes = Files.readAllBytes(p);
      Jstg.Doc d = Reader.read(bytes);
      docs.put(name, d);
      MstgSccHasher.Result r = MstgSccHasher.hashDoc(d);
      check(r.addresses().size() == topLevelBinders(d), "corpus " + name + " every binding addressed");
      check(r.danglingLocalRefs().isEmpty(), "corpus " + name + " no dangling locals");
      if (sample.contains(name)) {
        originals.put(name, r);
      }
    }
    check(!originals.isEmpty(), "corpus sample modules present");
    for (Map.Entry<String, MstgSccHasher.Result> e : originals.entrySet()) {
      Jstg.Doc shuffled = permuted(docs.get(e.getKey()), 0xC0FFEE);
      MstgSccHasher.Result r = MstgSccHasher.hashDoc(shuffled);
      for (Map.Entry<String, SccAddress> a : e.getValue().addresses().entrySet()) {
        check(a.getValue().equals(r.addressOf(a.getKey())), "corpus " + e.getKey() + " permuted stable " + shortKey(a.getKey()));
      }
    }
  }

  static String shortKey(String key) {
    int i = Math.max(key.lastIndexOf('\0'), key.lastIndexOf(':'));
    return i < 0 ? key : key.substring(i + 1);
  }
}
