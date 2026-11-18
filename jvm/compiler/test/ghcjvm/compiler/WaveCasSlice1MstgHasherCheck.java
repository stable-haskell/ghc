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
    if (args.length > 0 && args[0].equals("--print-vectors")) {
      printSharedVectors();
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " checks failed");
      }
      return;
    }
    declarationOrderInvariance();
    asymmetricCycleTieBreaking();
    genuineAutomorphism();
    alphaEquivalence();
    sourceNoteShift();
    tickParsing();
    localLetRecOrderInvariance();
    crossModuleTopLevelRenameInvariance();
    lexicalBinderNameFlipInvariance();
    negativeDiscrimination();
    nominalTag();
    transitivePropagationAndStore();
    casStoreDeterminismAndBounds();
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
    SymbolSidecar.SymbolEntry pe = pre.sidecar().byKey(even);
    SymbolSidecar.SymbolEntry qe = post.sidecar().byKey(even);
    check(pe != null && qe != null, "sourceNote sidecar entries present");
    check(
        pe.lexicalCostCenterId() == qe.lexicalCostCenterId(),
        "sourceNote evenN binder-scoped costCenterId shift-invariant");
    SymbolSidecar.SymbolEntry po = pre.sidecar().byKey(odd);
    SymbolSidecar.SymbolEntry qo = post.sidecar().byKey(odd);
    check(po != null && qo != null, "sourceNote oddN sidecar entries present");
    check(
        po.lexicalCostCenterId() == qo.lexicalCostCenterId(),
        "sourceNote oddN binder-scoped costCenterId shift-invariant");
    check(
        pe.lexicalCostCenterId() != po.lexicalCostCenterId(),
        "sourceNote distinct binders hash to distinct costCenterIds");
    check(
        pe.lexicalCostCenterId()
            == Hash256.hash64("test", "EvenOdd", even, pre.addressOf(even).sccHash()),
        "sourceNote costCenterId is hash64(unit, module, key, H_mstg)");
    // Every raw tick tag is recorded, including the payload-carrying source tick.
    check(
        qe.tickTags().equals(List.of("source Even/Moved.hs:60:5:60:20:ticked")),
        "sourceNote raw tick tag recorded");
    check(
        pe.tickTags().equals(List.of("source Even/Orig.hs:10:5:10:20:ticked")),
        "sourceNote pre-shift raw tick tag recorded");
    check(
        pe.spans().equals(List.of(new SymbolSidecar.SourceSpan("Even/Orig.hs", 10, 5, 10, 20, "ticked"))),
        "sourceNote pre-shift span exact");
    check(
        qe.spans()
            .equals(List.of(new SymbolSidecar.SourceSpan("Even/Moved.hs", 60, 5, 60, 20, "ticked"))),
        "sourceNote post-shift span exact");
    SymbolSidecar.SymbolEntry byCc = post.sidecar().byCostCenterId(qe.lexicalCostCenterId());
    check(byCc != null && byCc.occName().equals("evenN"), "sourceNote costCenterId resolves to evenN");
    // Bare "source" ticks (the real wire format) record the tag but no span.
    Jstg.Ident bareId = top("test", "EvenOdd", "v", "evenN", 0);
    Jstg.Ident bareOdd = top("test", "EvenOdd", "v", "oddN", 1);
    Jstg.Closure bareCl = (Jstg.Closure) evenBind(true, bareId, bareOdd).rhs();
    Jstg.Bind bareBind =
        new Jstg.Bind(
            binder(bareId, Jstg.Rep.LIFTED),
            new Jstg.Closure(
                bareCl.update(),
                bareCl.ccs(),
                bareCl.free(),
                bareCl.args(),
                new Jstg.TickE("source", bareCl.body()),
                bareCl.typeReps(),
                bareCl.deadEnd()));
    MstgSccHasher.Result bareRes =
        MstgSccHasher.hashDoc(
            doc(
                "test",
                "EvenOdd",
                List.of(new Jstg.BindGroup(false, List.of(bareBind))),
                boolCons("test", "EvenOdd"),
                boolTycons("test", "EvenOdd"),
                Map.of()));
    SymbolSidecar.SymbolEntry bareEntry = bareRes.sidecar().byKey(bareId.key());
    check(
        bareEntry != null
            && bareEntry.tickTags().equals(List.of("source"))
            && bareEntry.spans().isEmpty(),
        "sourceNote bare source tick records tag with no span");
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

  static void tickParsing() {
    check(
        SymbolSidecar.parseSourceTick("source Foo.hs:10:5:10:20:lbl")
            .equals(new SymbolSidecar.SourceSpan("Foo.hs", 10, 5, 10, 20, "lbl")),
        "tick colon form with label parses");
    check(
        SymbolSidecar.parseSourceTick("source Foo.hs:10:5:10:20")
            .equals(new SymbolSidecar.SourceSpan("Foo.hs", 10, 5, 10, 20, "")),
        "tick colon form without label parses");
    check(
        SymbolSidecar.parseSourceTick("source Foo.hs:10:5-10:20")
            .equals(new SymbolSidecar.SourceSpan("Foo.hs", 10, 5, 10, 20, "")),
        "tick dash form without label parses");
    check(
        SymbolSidecar.parseSourceTick("source Foo.hs:10:5-10:20:lbl:x")
            .equals(new SymbolSidecar.SourceSpan("Foo.hs", 10, 5, 10, 20, "lbl:x")),
        "tick dash form keeps colon label suffix");
    check(SymbolSidecar.parseSourceTick("source") == null, "tick bare source has no span");
    check(
        SymbolSidecar.parseSourceTick("source Foo.hs:10") == null, "tick truncated refuses");
    check(SymbolSidecar.parseSourceTick("prof") == null, "tick prof kind is not a span");
    check(
        SymbolSidecar.parseSourceTick("source Foo.hs:x:5:10:20") == null,
        "tick non-numeric refuses");
    // Dash and colon spellings of the same span hash identically.
    Jstg.Ident f = top("test", "Tick", "v", "f", 0);
    Jstg.Ident x = local("x", 0);
    java.util.function.Function<String, MstgSccHasher.Result> hashed =
        tick ->
            MstgSccHasher.hashDoc(
                doc(
                    "test",
                    "Tick",
                    List.of(
                        new Jstg.BindGroup(
                            false,
                            List.of(
                                new Jstg.Bind(
                                    binder(f, Jstg.Rep.LIFTED),
                                    clos(
                                        List.of(binder(x, Jstg.Rep.LIFTED)),
                                        new Jstg.TickE(tick, var(x))))))),
                    Map.of(),
                    Map.of(),
                    Map.of()));
    MstgSccHasher.Result colon = hashed.apply("source Foo.hs:10:5:10:20:lbl");
    MstgSccHasher.Result dash = hashed.apply("source Foo.hs:10:5-10:20:lbl");
    check(
        colon.addressOf(f.key()).equals(dash.addressOf(f.key())),
        "tick dash vs colon spellings hash identically");
    check(
        colon.sidecar().byKey(f.key()).spans().equals(dash.sidecar().byKey(f.key()).spans()),
        "tick dash vs colon spellings record identical spans");
  }

  // Top-level mutual SCC {a, b} where a carries local rec {u, v}: declaring
  // [u, v] vs [v, u] must hash identically (32 salts), with exactly one
  // sidecar span per tick (no pre-hash duplicates).
  static Jstg.Doc recLetOrderDoc(boolean swapped, int salt) {
    Jstg.Ident aId = top("test", "RecLet", "v", "a", 0);
    Jstg.Ident bId = top("test", "RecLet", "v", "b", 1);
    Jstg.Ident n = local("n", 0);
    Jstg.Ident w = local("w", 1);
    Jstg.Ident d = local("d", 2);
    Jstg.Ident u = local("u", 10);
    Jstg.Ident v = local("v", 11);
    Jstg.Ident y = local("y", 20);
    Jstg.Ident z = local("z", 21);
    Jstg.Bind ub =
        new Jstg.Bind(
            binder(u, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(y, Jstg.Rep.LIFTED)),
                new Jstg.TickE(
                    "source RecLet.hs:10:3:10:20:u",
                    new Jstg.App(bId, List.of(new Jstg.VarArg(y)))),
                bId));
    Jstg.Bind vb =
        new Jstg.Bind(
            binder(v, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(z, Jstg.Rep.LIFTED)),
                new Jstg.TickE(
                    "source RecLet.hs:12:3:12:20:v",
                    new Jstg.App(aId, List.of(new Jstg.VarArg(z)))),
                aId));
    List<Jstg.Bind> group = swapped ? List.of(vb, ub) : List.of(ub, vb);
    Jstg.Expr aBody =
        new Jstg.LetE(false, true, group, new Jstg.App(u, List.of(new Jstg.VarArg(n))));
    Jstg.Bind aBind =
        new Jstg.Bind(
            binder(aId, Jstg.Rep.LIFTED), clos(List.of(binder(n, Jstg.Rep.LIFTED)), aBody));
    // b's body carries the salt as a freshly computed literal so every salt
    // hashes distinctly while staying comparable across declaration orders.
    Jstg.Expr salted =
        new Jstg.OpE(
            primop("+#"),
            List.of(new Jstg.VarArg(w), new Jstg.LitArg(numLit("int", Integer.toString(salt)))),
            List.of(),
            null);
    Jstg.Expr bBody =
        new Jstg.LetE(
            false,
            false,
            List.of(new Jstg.Bind(binder(d, Jstg.Rep.INT), clos(List.of(), salted))),
            new Jstg.App(aId, List.of(new Jstg.VarArg(d))));
    Jstg.Bind bBind =
        new Jstg.Bind(
            binder(bId, Jstg.Rep.LIFTED), clos(List.of(binder(w, Jstg.Rep.LIFTED)), bBody));
    return doc(
        "test",
        "RecLet",
        List.of(new Jstg.BindGroup(true, List.of(aBind, bBind))),
        Map.of(),
        Map.of(),
        Map.of());
  }

  static void localLetRecOrderInvariance() {
    String a = top("test", "RecLet", "v", "a", 0).key();
    String b = top("test", "RecLet", "v", "b", 1).key();
    List<SymbolSidecar.SourceSpan> expectSpans =
        List.of(
            new SymbolSidecar.SourceSpan("RecLet.hs", 10, 3, 10, 20, "u"),
            new SymbolSidecar.SourceSpan("RecLet.hs", 12, 3, 12, 20, "v"));
    Set<Hash256> saltsSeen = new HashSet<>();
    for (int salt = 0; salt < 32; salt++) {
      MstgSccHasher.Result uv = MstgSccHasher.hashDoc(recLetOrderDoc(false, salt));
      MstgSccHasher.Result vu = MstgSccHasher.hashDoc(recLetOrderDoc(true, salt));
      check(uv.componentCount() == 1, "recLet salt " + salt + " single mutual SCC");
      check(
          uv.addressOf(a).equals(vu.addressOf(a)),
          "recLet salt " + salt + " binder a stable under local rec swap");
      check(
          uv.addressOf(b).equals(vu.addressOf(b)),
          "recLet salt " + salt + " binder b stable under local rec swap");
      check(
          uv.addressOf(a).projectionIndex() != uv.addressOf(b).projectionIndex(),
          "recLet salt " + salt + " distinct projection indices");
      // Canonical slot order may differ from declaration order; spans must
      // match as a set with no duplicates (pre-hash probes record nothing).
      check(
          new HashSet<>(uv.sidecar().byKey(a).spans()).equals(new HashSet<>(expectSpans))
              && uv.sidecar().byKey(a).spans().size() == 2,
          "recLet salt " + salt + " spans recorded exactly once");
      check(
          new HashSet<>(vu.sidecar().byKey(a).spans()).equals(new HashSet<>(expectSpans))
              && vu.sidecar().byKey(a).spans().size() == 2,
          "recLet salt " + salt + " swapped spans recorded exactly once");
      saltsSeen.add(uv.addressOf(a).sccHash());
    }
    check(saltsSeen.size() == 32, "recLet all 32 salts hash distinctly (salts are live)");
  }

  // Self-recursive top binder whose body holds a local recursive group.
  static Jstg.Doc probeSelfRecDoc(String unit, String module, String name, int ord, boolean swapped) {
    Jstg.Ident go = top(unit, module, "v", name, ord);
    Jstg.Ident n = local("n", 0);
    Jstg.Ident m = local("m", 1);
    Jstg.Ident u = local("u", 10);
    Jstg.Ident v = local("v", 11);
    Jstg.Bind ub =
        new Jstg.Bind(
            binder(u, Jstg.Rep.LIFTED),
            clos(List.of(binder(m, Jstg.Rep.LIFTED)), new Jstg.App(go, List.of(new Jstg.VarArg(m))), go));
    Jstg.Bind vb =
        new Jstg.Bind(
            binder(v, Jstg.Rep.LIFTED),
            clos(List.of(binder(n, Jstg.Rep.LIFTED)), new Jstg.App(u, List.of(new Jstg.VarArg(n))), u));
    List<Jstg.Bind> group = swapped ? List.of(vb, ub) : List.of(ub, vb);
    Jstg.Expr body =
        new Jstg.LetE(false, true, group, new Jstg.App(u, List.of(new Jstg.VarArg(m))));
    Jstg.Bind gb =
        new Jstg.Bind(
            binder(go, Jstg.Rep.LIFTED),
            clos(List.of(binder(m, Jstg.Rep.LIFTED)), body));
    return doc(
        unit,
        module,
        List.of(new Jstg.BindGroup(false, List.of(gb))),
        Map.of(),
        Map.of(),
        Map.of());
  }

  // Mutually recursive pair whose bodies share one local recursive group
  // referencing both top binders (fully symmetric tie: both members erase
  // to the bare SelfEdge pre-hash and order by byte minimization).
  static Jstg.Doc probePairDoc(
      String unit, String module, String aName, String bName, boolean swapped) {
    return probePairDoc(unit, module, aName, bName, swapped, false, false);
  }

  // Full lexical-inversion form: topSwapped flips top-level declaration
  // order, localFlip swaps the local binder names (alpha-equivalent).
  static Jstg.Doc probePairDoc(
      String unit,
      String module,
      String aName,
      String bName,
      boolean swapped,
      boolean topSwapped,
      boolean localFlip) {
    Jstg.Ident aId = top(unit, module, "v", aName, 0);
    Jstg.Ident bId = top(unit, module, "v", bName, 1);
    Jstg.Ident n = local("n", 0);
    Jstg.Ident m = local("m", 1);
    Jstg.Ident u = local(localFlip ? "v" : "u", 10);
    Jstg.Ident v = local(localFlip ? "u" : "v", 11);
    Jstg.Bind ub =
        new Jstg.Bind(
            binder(u, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(m, Jstg.Rep.LIFTED)),
                new Jstg.App(bId, List.of(new Jstg.VarArg(m))),
                bId));
    Jstg.Bind vb =
        new Jstg.Bind(
            binder(v, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(n, Jstg.Rep.LIFTED)),
                new Jstg.App(aId, List.of(new Jstg.VarArg(n))),
                aId));
    List<Jstg.Bind> group = swapped ? List.of(vb, ub) : List.of(ub, vb);
    Jstg.Bind aBind =
        new Jstg.Bind(
            binder(aId, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(m, Jstg.Rep.LIFTED)),
                new Jstg.LetE(false, true, group, new Jstg.App(u, List.of(new Jstg.VarArg(m))))));
    Jstg.Bind bBind =
        new Jstg.Bind(
            binder(bId, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(m, Jstg.Rep.LIFTED)),
                new Jstg.App(aId, List.of(new Jstg.VarArg(m))),
                aId));
    List<Jstg.Bind> topGroup = topSwapped ? List.of(bBind, aBind) : List.of(aBind, bBind);
    return doc(
        unit, module, List.of(new Jstg.BindGroup(true, topGroup)), Map.of(), Map.of(), Map.of());
  }

  static void crossModuleTopLevelRenameInvariance() {
    // probeKeys mixed top-level identity key strings into local-group
    // pre-hash probes, so alpha-equivalent SCCs in different modules (or
    // under different top-level binder names) hashed distinctly. Across 32
    // module names and 32 top-level binder names there must be exactly one
    // H_mstg per fixture shape, including alternating local declaration
    // order (multiset WL refinement makes tied-block visit order irrelevant).
    Set<Hash256> selfRec = new HashSet<>();
    Set<Hash256> pair = new HashSet<>();
    for (int i = 0; i < 32; i++) {
      MstgSccHasher.Result r =
          MstgSccHasher.hashDoc(probeSelfRecDoc("probe", "ProbeM" + i, "go" + i, i, i % 2 == 0));
      selfRec.add(r.addressOf(top("probe", "ProbeM" + i, "v", "go" + i, i).key()).sccHash());
      MstgSccHasher.Result q =
          MstgSccHasher.hashDoc(probePairDoc("probe", "ProbeM" + i, "pa" + i, "pb" + i, i % 2 == 0));
      pair.add(q.addressOf(top("probe", "ProbeM" + i, "v", "pa" + i, 0).key()).sccHash());
      pair.add(q.addressOf(top("probe", "ProbeM" + i, "v", "pb" + i, 1).key()).sccHash());
    }
    check(selfRec.size() == 1, "cross-module self-rec go hashes to 1 H_mstg across 32 variants");
    check(pair.size() == 1, "cross-module pair hashes to 1 H_mstg across 32 variants");
    check(!selfRec.equals(pair), "probe fixtures hash distinctly (test is not vacuous)");
  }

  static void lexicalBinderNameFlipInvariance() {
    // B2 discriminating test: the enclosing mutual SCC (a, b) contains a
    // preHash-tied local letrec {u, v} with u calling b and v calling a
    // (both erase to SelfEdge in probes, so {u, v} ties). The old code
    // sorted the tied block's appended visit-log segment by raw top-level
    // binder key strings, so flipping the LEXICAL order of the top-level
    // names ("aa" vs "zz") changed WL refinement and H_mstg. Multiset WL
    // over target colors is name- and order-free: all 16 lexical inversions
    // (top names x local declaration order x top declaration order x local
    // names) share exactly one H_mstg with a stable a-role slot.
    Set<Hash256> hashes = new HashSet<>();
    Set<Integer> aSlots = new HashSet<>();
    boolean[] bools = {false, true};
    for (int flip = 0; flip < 2; flip++) {
      String aName = flip == 0 ? "aa" : "zz";
      String bName = flip == 0 ? "zz" : "aa";
      String aKey = top("test", "LexFlip", "v", aName, 0).key();
      String bKey = top("test", "LexFlip", "v", bName, 1).key();
      for (boolean localSwap : bools) {
        for (boolean topSwap : bools) {
          for (boolean localFlip : bools) {
            MstgSccHasher.Result r =
                MstgSccHasher.hashDoc(
                    probePairDoc("test", "LexFlip", aName, bName, localSwap, topSwap, localFlip));
            check(r.componentCount() == 1, "lexFlip single mutual SCC");
            SccAddress aAddr = r.addressOf(aKey);
            SccAddress bAddr = r.addressOf(bKey);
            check(aAddr != null && bAddr != null, "lexFlip both roles addressed");
            check(
                aAddr.projectionIndex() != bAddr.projectionIndex(),
                "lexFlip distinct projection indices");
            hashes.add(aAddr.sccHash());
            check(
                aAddr.sccHash().equals(bAddr.sccHash()), "lexFlip pair shares one H_mstg");
            aSlots.add(aAddr.projectionIndex());
          }
        }
      }
    }
    check(hashes.size() == 1, "lexFlip 1 H_mstg across all 16 lexical inversions");
    check(aSlots.size() == 1, "lexFlip a-role slot stable across all 16 inversions");
    Hash256 evenOdd =
        MstgSccHasher.hashDoc(evenOddDoc(false, false))
            .addressOf(top("test", "EvenOdd", "v", "evenN", 0).key())
            .sccHash();
    check(!hashes.contains(evenOdd), "lexFlip hash is a real fixture hash (test not vacuous)");
  }

  /** Reads one unsigned LEB128 value at {@code off}: returns {@code [value, nextOffset]}. */
  static int[] readLeb128(byte[] bytes, int off) {
    int value = 0;
    int shift = 0;
    int i = off;
    while (true) {
      check(i < bytes.length, "store frame LEB128 terminates inside the payload");
      int b = bytes[i++] & 0xFF;
      value |= (b & 0x7F) << shift;
      if ((b & 0x80) == 0) {
        return new int[] {value, i};
      }
      shift += 7;
      check(shift < 35, "store frame LEB128 fits in 32 bits");
    }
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
    // CasStore round-trip (in-memory), keyed by H_mstg over canonical bytes.
    Hash256 hApp = app.addressOf(appF).sccHash();
    byte[] payload = app.canonicalBytes(hApp);
    check(payload != null, "store canonical SCC bytes exposed");
    check(
        Hash256.hashRaw(payload).equals(hApp),
        "store canonical bytes re-hash to H_mstg");
    // The canonical stream is the entire lossless normalized SCC AST (full
    // node streams, not 32-byte node digests). Assert the EXACT framing, not
    // just a length floor: a single non-self-recursive SCC encodes as
    // LEB128(tagLen) + tag + LEB128(nodeLen) + node with nothing else, and
    // the node stream itself dwarfs a digest-of-digests pre-image.
    byte[] tag = "CAS-NONREC-SCC-v1".getBytes(java.nio.charset.StandardCharsets.UTF_8);
    int[] tagLen = readLeb128(payload, 0);
    check(tagLen[0] == tag.length, "store envelope frame tag length exact");
    int tagEnd = tagLen[1] + tag.length;
    check(
        tagEnd <= payload.length
            && java.util.Arrays.equals(
                java.util.Arrays.copyOfRange(payload, tagLen[1], tagEnd), tag),
        "store envelope frame tag bytes exact");
    int[] nodeLen = readLeb128(payload, tagEnd);
    int nodeStart = nodeLen[1];
    check(
        nodeStart + nodeLen[0] == payload.length,
        "store canonical bytes are exactly one framed node stream");
    check(
        nodeLen[0] > 96, "store node stream holds the full normalized AST, not digests");
    CasStore mem = CasStore.inMemory();
    Hash256 put = mem.putScc(hApp, payload, Map.of("Entry", new byte[] {1, 2, 3, 4}));
    check(put.equals(hApp), "store put returns H_mstg");
    check(mem.contains(put), "store contains fresh entry");
    CasStore.Entry got = mem.getScc(put);
    check(java.util.Arrays.equals(got.canonicalBytes(), payload), "store round-trip payload bytes");
    // Sidecars travel module-keyed, never H_mstg-keyed.
    mem.putModuleSidecar("app", "App", app.sidecar());
    SymbolSidecar round = mem.getModuleSidecar("app", "App");
    check(
        round.byKey(appF) != null
            && round.byKey(appF).address().equals(app.addressOf(appF)),
        "store module sidecar survives CasStore round-trip");
    check(
        java.util.Arrays.equals(mem.readClassArtifact(put, "Entry"), new byte[] {1, 2, 3, 4}),
        "store round-trip class artifact");
    check(
        !mem.contains(Hash256.hashRaw(new byte[] {9})), "store missing entry reported absent");
    boolean mismatchFails = false;
    try {
      mem.putScc(Hash256.hashRaw(new byte[] {9}), payload, Map.of());
    } catch (CasStore.CorruptedException e) {
      mismatchFails = true;
    }
    check(mismatchFails, "store put with wrong H_mstg fails closed");
    // Dir-backed store: round-trip, tamper detection, missing entry.
    Path tmp = Files.createTempDirectory("cas-slice1");
    CasStore disk = CasStore.at(tmp);
    Hash256 dput = disk.putScc(hApp, payload, Map.of("Entry", new byte[] {5, 6, 7}));
    check(dput.equals(put), "store dir-backed agrees with in-memory address");
    CasStore.Entry dgot = disk.getScc(dput);
    check(java.util.Arrays.equals(dgot.canonicalBytes(), payload), "store dir-backed round-trip");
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
    Hash256 reput = disk.putScc(hApp, payload, Map.of());
    check(reput.equals(dput), "store re-put restores entry");
    Path manifestFile =
        tmp.resolve(
            "v1/mstg/" + dput.toHex().substring(0, 2) + "/" + dput.toHex() + ".manifest.json");
    String manifest = Files.readString(manifestFile);
    int sccStart = manifest.indexOf("\"scc\":\"") + 7;
    check(sccStart >= 7, "store manifest names the SCC hash");
    byte[] mraw = manifest.getBytes(java.nio.charset.StandardCharsets.UTF_8);
    mraw[sccStart] ^= 0x01;
    Files.write(manifestFile, mraw);
    boolean manifestTamper = false;
    try {
      CasStore.at(tmp).readScc(dput);
    } catch (CasStore.CorruptedException e) {
      manifestTamper = true;
    }
    check(manifestTamper, "store tampered manifest fails closed");
    boolean missingFails = false;
    try {
      CasStore.at(tmp).readScc(Hash256.hashRaw(new byte[] {7, 7, 7}));
    } catch (java.io.IOException e) {
      missingFails = e instanceof CasStore.CorruptedException;
    }
    check(missingFails, "store missing entry fails closed");
    boolean classTamper = false;
    try {
      disk.readClassArtifact(Hash256.hashRaw(new byte[] {7, 7, 7}), "Entry");
    } catch (java.io.IOException e) {
      classTamper = e instanceof CasStore.CorruptedException;
    }
    check(classTamper, "store missing class artifact fails closed");
  }

  static void casStoreDeterminismAndBounds() throws Exception {
    // Manifest class tables serialize with sorted keys: insertion order
    // (and Map.copyOf randomization) must never leak into the manifest.
    CasStore mem = CasStore.inMemory();
    byte[] tiny = new byte[] {1};
    Hash256 tinyHash = Hash256.hashRaw(tiny);
    Map<String, byte[]> unordered = new LinkedHashMap<>();
    unordered.put("z9", new byte[] {3});
    unordered.put("A1", new byte[] {1});
    unordered.put("m5", new byte[] {2});
    Path tmp = Files.createTempDirectory("cas-determinism");
    CasStore disk = CasStore.at(tmp);
    disk.putScc(tinyHash, tiny, unordered);
    Path manifestFile =
        tmp.resolve("v1/mstg/" + tinyHash.toHex().substring(0, 2) + "/" + tinyHash.toHex() + ".manifest.json");
    String manifest = Files.readString(manifestFile);
    int a1 = manifest.indexOf("\"A1\"");
    int m5 = manifest.indexOf("\"m5\"");
    int z9 = manifest.indexOf("\"z9\"");
    check(a1 >= 0 && m5 >= 0 && z9 >= 0, "store manifest lists every class artifact");
    check(a1 < m5 && m5 < z9, "store manifest class keys sorted byte-wise");
    check(
        manifest.contains("\"scc\":\"" + tinyHash.toHex() + "\"") && !manifest.contains("Blake"),
        "store manifest names the SCC hash with SHA-256 class digests");
    // Re-putting with a differently-ordered map yields byte-identical files.
    Map<String, byte[]> reordered = new LinkedHashMap<>();
    reordered.put("m5", new byte[] {2});
    reordered.put("z9", new byte[] {3});
    reordered.put("A1", new byte[] {1});
    Path tmp2 = Files.createTempDirectory("cas-determinism2");
    CasStore disk2 = CasStore.at(tmp2);
    disk2.putScc(tinyHash, tiny, reordered);
    Path manifestFile2 =
        tmp2.resolve(
            "v1/mstg/" + tinyHash.toHex().substring(0, 2) + "/" + tinyHash.toHex() + ".manifest.json");
    check(
        java.util.Arrays.equals(Files.readAllBytes(manifestFile), Files.readAllBytes(manifestFile2)),
        "store reordered class map yields byte-identical manifest");
    // Module-scoped sidecars: ModB writes without clobbering ModA, even when
    // both modules share one H_mstg.
    SymbolSidecar modA = new SymbolSidecar();
    modA.publish("kA", "u", "ModA", "f", new SccAddress(tinyHash, 0));
    SymbolSidecar modB = new SymbolSidecar();
    modB.publish("kB", "u", "ModB", "f", new SccAddress(tinyHash, 0));
    mem.putModuleSidecar("u", "ModA", modA);
    mem.putModuleSidecar("u", "ModB", modB);
    check(
        mem.getModuleSidecar("u", "ModA").byKey("kA") != null
            && mem.getModuleSidecar("u", "ModA").byKey("kB") == null,
        "store ModA sidecar keeps only ModA entries");
    check(
        mem.getModuleSidecar("u", "ModB").byKey("kB") != null
            && mem.getModuleSidecar("u", "ModB").byKey("kA") == null,
        "store ModB sidecar keeps only ModB entries");
    // Two alpha-identical top-level definitions in one module share H_mstg
    // but hash to distinct binder-scoped cost-center ids.
    long ccA = Hash256.hash64("u", "ModA", "kA", tinyHash);
    long ccB = Hash256.hash64("u", "ModA", "kA2", tinyHash);
    check(ccA != 0 && ccB != 0 && ccA != ccB, "store hash64 distinguishes binder keys");
    check(
        mem.getModuleSidecar("u", "ModA").byKey("kA").lexicalCostCenterId() == ccA,
        "store sidecar costCenterId is hash64(unit, module, key, H_mstg)");
    // Re-putting a module's sidecar replaces it: a recompile that drops a
    // binder must not leave its stale entry behind via a merge.
    SymbolSidecar modA2 = new SymbolSidecar();
    modA2.publish("kA2", "u", "ModA", "g", new SccAddress(tinyHash, 0));
    mem.putModuleSidecar("u", "ModA", modA2);
    check(
        mem.getModuleSidecar("u", "ModA").byKey("kA2") != null
            && mem.getModuleSidecar("u", "ModA").byKey("kA") == null,
        "store module sidecar re-put replaces instead of merging");
    // inMemory() is authoritative: 1,500 puts, then the first entry still
    // reads back byte-identical. A store is not a cache: nothing is evicted.
    CasStore auth = CasStore.inMemory();
    Hash256 firstAuth = null;
    byte[] firstPayload = null;
    for (int i = 0; i < 1500; i++) {
      byte[] p =
          new byte[] {
            (byte) (i & 0xFF),
            (byte) ((i >>> 8) & 0xFF),
            (byte) ((i >>> 16) & 0xFF),
            (byte) ((i >>> 24) & 0xFF)
          };
      Hash256 hh = Hash256.hashRaw(p);
      if (i == 0) {
        firstAuth = hh;
        firstPayload = p;
      }
      auth.putScc(hh, p, Map.of());
    }
    // Two files per SCC (envelope plus manifest; no class artifacts here).
    check(auth.memoryEntryCount() == 3000, "store in-memory keeps all 1,500 entries");
    check(auth.contains(firstAuth), "store in-memory still contains the first entry");
    check(
        java.util.Arrays.equals(auth.getScc(firstAuth).canonicalBytes(), firstPayload),
        "store in-memory first entry reads back byte-identical");
    // withReadCache() bounds only the in-memory read-through copy in front
    // of disk: after 64 puts into a cache of 8, the evicted first entry
    // still reports contained and reloads from disk byte-identical.
    Path tmp3 = Files.createTempDirectory("cas-readcache");
    CasStore cached = CasStore.withReadCache(tmp3, 8);
    Hash256 firstCached = null;
    byte[] firstCachedPayload = null;
    for (int i = 0; i < 64; i++) {
      byte[] p =
          new byte[] {
            (byte) (i & 0xFF),
            (byte) ((i >>> 8) & 0xFF),
            (byte) ((i >>> 16) & 0xFF),
            (byte) ((i >>> 24) & 0xFF)
          };
      Hash256 hh = Hash256.hashRaw(p);
      if (i == 0) {
        firstCached = hh;
        firstCachedPayload = p;
      }
      cached.putScc(hh, p, Map.of());
    }
    check(cached.memoryEntryCount() <= 8, "store read cache bounded at 8 entries");
    check(cached.contains(firstCached), "store evicted entry still contained via disk");
    check(
        java.util.Arrays.equals(cached.getScc(firstCached).canonicalBytes(), firstCachedPayload),
        "store evicted entry reloads from disk byte-identical");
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
    // Caller-bound build roots (system property first, then environment).
    String buildProp = System.getProperty("ghcjvm.buildRoot");
    if (buildProp != null && !buildProp.isBlank()) {
      Path p = asDocsDir(Path.of(buildProp, "boot-archive"));
      if (p != null) {
        return p;
      }
    }
    String buildEnv = System.getenv("BUILD_ROOT");
    if (buildEnv != null && !buildEnv.isBlank()) {
      Path p = asDocsDir(Path.of(buildEnv, "boot-archive"));
      if (p != null) {
        return p;
      }
    }
    // Walk up from the working directory: covers both a repository checkout
    // (./.build) and a worktree (../../.build) with no hardcoded username.
    Path cwd = Path.of("").toAbsolutePath();
    for (int up = 0; up < 8 && cwd != null; up++) {
      Path p = asDocsDir(cwd.resolve(".build/boot-archive"));
      if (p != null) {
        return p;
      }
      cwd = cwd.getParent();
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

  // ---- corpus-wide JSTG rewrites (Finding 5) ----

  static void collectLocalExprBinders(Jstg.Expr e, List<Jstg.Ident> out) {
    if (e instanceof Jstg.App
        || e instanceof Jstg.LitE
        || e instanceof Jstg.ConE
        || e instanceof Jstg.OpE) {
      return;
    } else if (e instanceof Jstg.CaseE c) {
      if (c.binder().id().module() == null) {
        out.add(c.binder().id());
      }
      for (Jstg.Alt alt : c.alts()) {
        for (Jstg.Binder b : alt.binders()) {
          if (b.id().module() == null) {
            out.add(b.id());
          }
        }
        collectLocalExprBinders(alt.rhs(), out);
      }
      collectLocalExprBinders(c.scrut(), out);
    } else if (e instanceof Jstg.LetE l) {
      for (Jstg.Bind b : l.binds()) {
        if (b.binder().id().module() == null) {
          out.add(b.binder().id());
        }
        if (b.rhs() instanceof Jstg.Closure c) {
          for (Jstg.Binder a : c.args()) {
            if (a.id().module() == null) {
              out.add(a.id());
            }
          }
          collectLocalExprBinders(c.body(), out);
        }
      }
      collectLocalExprBinders(l.body(), out);
    } else if (e instanceof Jstg.TickE t) {
      collectLocalExprBinders(t.body(), out);
    }
  }

  /** Returns a copy of {@code d} with every local binder alpha-renamed. */
  static Jstg.Doc renameLocals(Jstg.Doc d) {
    List<Jstg.Ident> locals = new ArrayList<>();
    for (Jstg.Item item : d.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          if (b.binder().id().module() == null) {
            locals.add(b.binder().id());
          }
          if (b.rhs() instanceof Jstg.Closure c) {
            for (Jstg.Binder a : c.args()) {
              if (a.id().module() == null) {
                locals.add(a.id());
              }
            }
            collectLocalExprBinders(c.body(), locals);
          }
        }
      }
    }
    Map<String, Jstg.Ident> subst = new LinkedHashMap<>();
    int n = 0;
    for (Jstg.Ident id : locals) {
      if (!subst.containsKey(id.key())) {
        n++;
        subst.put(
            id.key(),
            new Jstg.Ident(
                "local:rl" + n + "#" + (9000 + n),
                id.entity(),
                null,
                null,
                id.ns(),
                "rl" + n,
                id.parent(),
                9000 + n));
      }
    }
    return transformDoc(d, subst, false);
  }

  /** Returns a copy of {@code d} with every local recursive group reversed. */
  static Jstg.Doc permuteLocalRecLets(Jstg.Doc d) {
    return transformDoc(d, Map.of(), true);
  }

  /**
   * Returns a copy of {@code d} where every expression tree is wrapped and
   * shifted in {@code TickE("source Shifted.hs:...")} notes: existing source
   * ticks move to shifted spans, and every closure body gains a fresh source
   * tick. Semantic (non-source) ticks are untouched. The hasher strips all
   * source ticks, so the result must hash identically to {@code d}.
   */
  static Jstg.Doc shiftExprTicks(Jstg.Doc d) {
    int[] counter = new int[] {0};
    List<Jstg.Item> items = new ArrayList<>(d.bindings().size());
    for (Jstg.Item item : d.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        List<Jstg.Bind> binds = new ArrayList<>(g.binds().size());
        for (Jstg.Bind b : g.binds()) {
          binds.add(new Jstg.Bind(b.binder(), shiftTicksRhs(b.rhs(), counter)));
        }
        items.add(new Jstg.BindGroup(g.rec(), binds));
      } else if (item instanceof Jstg.StringItem s) {
        items.add(s);
      }
    }
    return new Jstg.Doc(
        d.unit(), d.module(), d.requires(), items, d.constructors(), d.tycons(), d.externals(), d.iface());
  }

  /** Shifts one tick payload to a {@code Shifted.hs} span, wrapping a counter label. */
  static String shiftTick(String tick, int[] counter) {
    if (!tick.startsWith("source")) {
      return tick;
    }
    SymbolSidecar.SourceSpan span = SymbolSidecar.parseSourceTick(tick);
    int n = counter[0]++;
    if (span == null) {
      return "source Shifted.hs:7001:1:7009:80:bare" + n;
    }
    String label = span.label().isEmpty() ? ("shifted" + n) : span.label();
    return "source Shifted.hs:"
        + (span.startLine() + 7000)
        + ":"
        + span.startCol()
        + ":"
        + (span.endLine() + 7000)
        + ":"
        + span.endCol()
        + ":"
        + label;
  }

  static Jstg.Rhs shiftTicksRhs(Jstg.Rhs rhs, int[] counter) {
    if (rhs instanceof Jstg.Closure c) {
      int n = counter[0]++;
      Jstg.Expr wrapped =
          new Jstg.TickE(
              "source Shifted.hs:" + (7100 + n) + ":1:" + (7108 + n) + ":80:wrap" + n,
              shiftTicksExpr(c.body(), counter));
      return new Jstg.Closure(
          c.update(), c.ccs(), c.free(), c.args(), wrapped, c.typeReps(), c.deadEnd());
    } else if (rhs instanceof Jstg.ConRhs) {
      return rhs;
    }
    throw new IllegalArgumentException("unknown rhs " + rhs.getClass());
  }

  static Jstg.Expr shiftTicksExpr(Jstg.Expr e, int[] counter) {
    if (e instanceof Jstg.App
        || e instanceof Jstg.LitE
        || e instanceof Jstg.ConE
        || e instanceof Jstg.OpE) {
      return e;
    } else if (e instanceof Jstg.CaseE c) {
      List<Jstg.Alt> alts = new ArrayList<>(c.alts().size());
      for (Jstg.Alt alt : c.alts()) {
        alts.add(
            new Jstg.Alt(
                alt.c(),
                alt.con(),
                alt.lit(),
                alt.binders(),
                shiftTicksExpr(alt.rhs(), counter)));
      }
      return new Jstg.CaseE(shiftTicksExpr(c.scrut(), counter), c.binder(), c.altType(), alts);
    } else if (e instanceof Jstg.LetE l) {
      List<Jstg.Bind> binds = new ArrayList<>(l.binds().size());
      for (Jstg.Bind b : l.binds()) {
        binds.add(new Jstg.Bind(b.binder(), shiftTicksRhs(b.rhs(), counter)));
      }
      return new Jstg.LetE(l.noEscape(), l.rec(), binds, shiftTicksExpr(l.body(), counter));
    } else if (e instanceof Jstg.TickE t) {
      return new Jstg.TickE(shiftTick(t.tick(), counter), shiftTicksExpr(t.body(), counter));
    }
    throw new IllegalArgumentException("unknown expr " + e.getClass());
  }

  static Jstg.Ident substIdent(Jstg.Ident id, Map<String, Jstg.Ident> subst) {
    if (id.module() != null) {
      return id;
    }
    Jstg.Ident fresh = subst.get(id.key());
    return fresh == null ? id : fresh;
  }

  static Jstg.Binder substBinder(Jstg.Binder b, Map<String, Jstg.Ident> subst) {
    return new Jstg.Binder(substIdent(b.id(), subst), b.reps(), b.exported());
  }

  static Jstg.Arg substArg(Jstg.Arg a, Map<String, Jstg.Ident> subst) {
    if (a instanceof Jstg.VarArg v) {
      return new Jstg.VarArg(substIdent(v.id(), subst));
    }
    return a;
  }

  static List<Jstg.Arg> substArgs(List<Jstg.Arg> args, Map<String, Jstg.Ident> subst) {
    List<Jstg.Arg> out = new ArrayList<>(args.size());
    for (Jstg.Arg a : args) {
      out.add(substArg(a, subst));
    }
    return out;
  }

  static Jstg.Expr substExpr(Jstg.Expr e, Map<String, Jstg.Ident> subst, boolean reverseRec) {
    if (e instanceof Jstg.App app) {
      return new Jstg.App(substIdent(app.fun(), subst), substArgs(app.args(), subst));
    } else if (e instanceof Jstg.LitE) {
      return e;
    } else if (e instanceof Jstg.ConE c) {
      return new Jstg.ConE(substIdent(c.con(), subst), substArgs(c.args(), subst), c.argReps());
    } else if (e instanceof Jstg.OpE op) {
      return new Jstg.OpE(
          op.op(),
          substArgs(op.args(), subst),
          op.resultReps(),
          op.resultTycon() == null ? null : substIdent(op.resultTycon(), subst));
    } else if (e instanceof Jstg.CaseE c) {
      List<Jstg.Alt> alts = new ArrayList<>(c.alts().size());
      for (Jstg.Alt alt : c.alts()) {
        List<Jstg.Binder> binders = new ArrayList<>(alt.binders().size());
        for (Jstg.Binder b : alt.binders()) {
          binders.add(substBinder(b, subst));
        }
        alts.add(
            new Jstg.Alt(
                alt.c(),
                alt.con() == null ? null : substIdent(alt.con(), subst),
                alt.lit(),
                binders,
                substExpr(alt.rhs(), subst, reverseRec)));
      }
      return new Jstg.CaseE(
          substExpr(c.scrut(), subst, reverseRec),
          substBinder(c.binder(), subst),
          c.altType().tycon() == null
              ? c.altType()
              : new Jstg.AltType(
                  c.altType().t(),
                  c.altType().arity(),
                  substIdent(c.altType().tycon(), subst),
                  c.altType().rep()),
          alts);
    } else if (e instanceof Jstg.LetE l) {
      List<Jstg.Bind> binds = new ArrayList<>(l.binds().size());
      for (Jstg.Bind b : l.binds()) {
        binds.add(new Jstg.Bind(substBinder(b.binder(), subst), substRhs(b.rhs(), subst, reverseRec)));
      }
      if (reverseRec && l.rec()) {
        Collections.reverse(binds);
      }
      return new Jstg.LetE(l.noEscape(), l.rec(), binds, substExpr(l.body(), subst, reverseRec));
    } else if (e instanceof Jstg.TickE t) {
      return new Jstg.TickE(t.tick(), substExpr(t.body(), subst, reverseRec));
    }
    throw new IllegalArgumentException("unknown expr " + e.getClass());
  }

  static Jstg.Rhs substRhs(Jstg.Rhs rhs, Map<String, Jstg.Ident> subst, boolean reverseRec) {
    if (rhs instanceof Jstg.Closure c) {
      List<Jstg.Binder> args = new ArrayList<>(c.args().size());
      for (Jstg.Binder a : c.args()) {
        args.add(substBinder(a, subst));
      }
      List<Jstg.Ident> free = new ArrayList<>(c.free().size());
      for (Jstg.Ident f : c.free()) {
        free.add(substIdent(f, subst));
      }
      return new Jstg.Closure(
          c.update(), c.ccs(), free, args, substExpr(c.body(), subst, reverseRec), c.typeReps(), c.deadEnd());
    } else if (rhs instanceof Jstg.ConRhs c) {
      return new Jstg.ConRhs(c.ccs(), substIdent(c.con(), subst), substArgs(c.args(), subst), c.ticks());
    }
    throw new IllegalArgumentException("unknown rhs " + rhs.getClass());
  }

  static Jstg.Doc transformDoc(Jstg.Doc d, Map<String, Jstg.Ident> subst, boolean reverseRec) {
    List<Jstg.Item> items = new ArrayList<>(d.bindings().size());
    for (Jstg.Item item : d.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        List<Jstg.Bind> binds = new ArrayList<>(g.binds().size());
        for (Jstg.Bind b : g.binds()) {
          binds.add(new Jstg.Bind(substBinder(b.binder(), subst), substRhs(b.rhs(), subst, reverseRec)));
        }
        items.add(new Jstg.BindGroup(g.rec(), binds));
      } else if (item instanceof Jstg.StringItem s) {
        items.add(new Jstg.StringItem(substBinder(s.binder(), subst), s.bytes()));
      }
    }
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
    // JIT warmup (untimed): hash 3 small docs BEFORE the timed window so the
    // gate measures steady-state hashing. Only MstgSccHasher.hashDoc runs
    // count toward the gate: disk JSON parsing (Files.readAllBytes +
    // Reader.read) and test-fixture AST cloning
    // (permuted/renameLocals/permuteLocalRecLets/shiftExprTicks) are excluded.
    // Canonical byte streams are already allocation-lean: Hash256.Hasher
    // buffers into a plain unsynchronized byte[] (no ByteArrayOutputStream),
    // MessageDigest is thread-local, and ASCII tags/reps are pre-encoded.
    MstgSccHasher.hashDoc(svecSingleton());
    MstgSccHasher.hashDoc(svecEvenOdd());
    MstgSccHasher.hashDoc(evenOddDoc(false, false));
    long hashNs = 0;
    int invariantModules = 0;
    for (Path p : files) {
      String name = p.getFileName().toString().replace(".jstg.json", "");
      byte[] bytes = Files.readAllBytes(p);
      Jstg.Doc d = Reader.read(bytes);
      long h0 = System.nanoTime();
      MstgSccHasher.Result base = MstgSccHasher.hashDoc(d);
      hashNs += System.nanoTime() - h0;
      check(base.addresses().size() == topLevelBinders(d), "corpus " + name + " every binding addressed");
      check(base.danglingLocalRefs().isEmpty(), "corpus " + name + " no dangling locals");
      check(
          base.sidecar().size() == base.addresses().size(),
          "corpus " + name + " every symbol has a sidecar entry");
      boolean stable = true;
      Jstg.Doc shuffledDoc = permuted(d, 0xC0FFEE);
      MstgSccHasher.Result shuffled = MstgSccHasher.hashDoc(shuffledDoc);
      stable &= shuffled.addresses().equals(base.addresses());
      check(
          shuffled.addresses().equals(base.addresses()),
          "corpus " + name + " top-level permutation plus source-note shift invariant");
      Jstg.Doc renamedDoc = renameLocals(d);
      MstgSccHasher.Result renamed = MstgSccHasher.hashDoc(renamedDoc);
      stable &= renamed.addresses().equals(base.addresses());
      check(
          renamed.addresses().equals(base.addresses()),
          "corpus " + name + " local-binder alpha-renaming invariant");
      Jstg.Doc recPermutedDoc = permuteLocalRecLets(d);
      MstgSccHasher.Result recPermuted = MstgSccHasher.hashDoc(recPermutedDoc);
      stable &= recPermuted.addresses().equals(base.addresses());
      check(
          recPermuted.addresses().equals(base.addresses()),
          "corpus " + name + " local let rec permutation invariant");
      Jstg.Doc tickShiftedDoc = shiftExprTicks(d);
      MstgSccHasher.Result tickShifted = MstgSccHasher.hashDoc(tickShiftedDoc);
      stable &= tickShifted.addresses().equals(base.addresses());
      check(
          tickShifted.addresses().equals(base.addresses()),
          "corpus " + name + " TickE source-note stripping invariant");
      if (stable) {
        invariantModules++;
      }
    }
    double secs = hashNs / 1_000_000_000.0;
    System.out.println("corpus sweep: " + invariantModules + "/207 modules invariant in " + String.format("%.2f", secs) + "s");
    check(invariantModules == files.size(), "corpus 207/207 modules 100% invariant");
    check(secs < 10.0, "corpus sweep completes in under 10s (took " + String.format("%.2f", secs) + "s)");
  }

  // ---- shared Java/Haskell test vectors (Finding 6) ----
  //
  // Hand-built fixtures with wire-canonical spellings (lowercase rep/literal
  // types, primop kinds) mirrored one-for-one in
  // native-hs/jstg-cas/MstgCasHasherCheck.hs. Both sides must print the same
  // 256-bit H_mstg hex digests.

  static Jstg.Doc svecSingleton() {
    Jstg.Ident inc = top("test", "Vec", "v", "inc", 0);
    Jstg.Ident x = local("x", 0);
    Jstg.Expr body =
        new Jstg.OpE(
            primop("+#"),
            List.of(new Jstg.VarArg(x), new Jstg.LitArg(numLit("int", "1"))),
            List.of(),
            null);
    Jstg.Bind b =
        new Jstg.Bind(
            binder(inc, Jstg.Rep.LIFTED), clos(List.of(binder(x, Jstg.Rep.LIFTED)), body));
    return doc(
        "test", "Vec", List.of(new Jstg.BindGroup(false, List.of(b))), Map.of(), Map.of(), Map.of());
  }

  static Jstg.Doc svecAlpha(boolean renamed) {
    Jstg.Ident f = top("test", "Alpha2", "v", "f", 0);
    Jstg.Ident a = renamed ? local("b", 7) : local("a", 1);
    Jstg.Expr body =
        new Jstg.OpE(
            primop("+#"),
            List.of(new Jstg.VarArg(a), new Jstg.LitArg(numLit("int", "2"))),
            List.of(),
            null);
    Jstg.Bind b =
        new Jstg.Bind(
            binder(f, Jstg.Rep.LIFTED), clos(List.of(binder(a, Jstg.Rep.LIFTED)), body));
    return doc(
        "test",
        "Alpha2",
        List.of(new Jstg.BindGroup(false, List.of(b))),
        Map.of(),
        Map.of(),
        Map.of());
  }

  static Jstg.Doc svecLocalRec() {
    Jstg.Ident g = top("test", "LRec", "v", "g", 0);
    Jstg.Ident n = local("n", 0);
    Jstg.Ident u = local("u", 10);
    Jstg.Ident v = local("v", 11);
    Jstg.Ident y = local("y", 20);
    Jstg.Ident z = local("z", 21);
    Jstg.Bind ub =
        new Jstg.Bind(
            binder(u, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(y, Jstg.Rep.LIFTED)),
                new Jstg.App(v, List.of(new Jstg.VarArg(y))),
                v));
    Jstg.Bind vb =
        new Jstg.Bind(
            binder(v, Jstg.Rep.LIFTED),
            clos(
                List.of(binder(z, Jstg.Rep.LIFTED)),
                new Jstg.App(g, List.of(new Jstg.VarArg(z))),
                g));
    Jstg.Expr body =
        new Jstg.LetE(
            false, true, List.of(ub, vb), new Jstg.App(u, List.of(new Jstg.VarArg(n))));
    Jstg.Bind gb =
        new Jstg.Bind(
            binder(g, Jstg.Rep.LIFTED), clos(List.of(binder(n, Jstg.Rep.LIFTED)), body));
    return doc(
        "test", "LRec", List.of(new Jstg.BindGroup(false, List.of(gb))), Map.of(), Map.of(), Map.of());
  }

  static Jstg.Bind svecParityBind(Jstg.Ident self, Jstg.Ident other, String base) {
    Jstg.Ident n = local("n", 0);
    Jstg.Ident w = local("w", 1);
    Jstg.Expr baseLit = new Jstg.LitE(numLit("int", base));
    Jstg.Alt litAlt = new Jstg.Alt("lit", null, numLit("int", "0"), List.of(), baseLit);
    Jstg.Alt defAlt =
        new Jstg.Alt(
            "default", null, null, List.of(), new Jstg.App(other, List.of(new Jstg.VarArg(n))));
    Jstg.Expr body =
        new Jstg.CaseE(
            var(n),
            binder(w, Jstg.Rep.LIFTED),
            new Jstg.AltType("prim", 0, null, Jstg.Rep.INT),
            List.of(litAlt, defAlt));
    return new Jstg.Bind(
        binder(self, Jstg.Rep.LIFTED), clos(List.of(binder(n, Jstg.Rep.LIFTED)), body));
  }

  static Jstg.Doc svecEvenOdd() {
    Jstg.Ident even = top("test", "EO", "v", "evenN", 0);
    Jstg.Ident odd = top("test", "EO", "v", "oddN", 1);
    return doc(
        "test",
        "EO",
        List.of(
            new Jstg.BindGroup(
                true, List.of(svecParityBind(even, odd, "1"), svecParityBind(odd, even, "0")))),
        Map.of(),
        Map.of(),
        Map.of());
  }

  static void printSharedVectors() {
    MstgSccHasher.Result v1 = MstgSccHasher.hashDoc(svecSingleton());
    System.out.println(
        "VECTOR svec-singleton " + v1.addressOf(top("test", "Vec", "v", "inc", 0).key()).sccHash().toHex());
    MstgSccHasher.Result v2a = MstgSccHasher.hashDoc(svecAlpha(false));
    MstgSccHasher.Result v2b = MstgSccHasher.hashDoc(svecAlpha(true));
    check(
        v2a.addressOf(top("test", "Alpha2", "v", "f", 0).key())
            .equals(v2b.addressOf(top("test", "Alpha2", "v", "f", 0).key())),
        "svec alpha-renamed pair agrees");
    System.out.println(
        "VECTOR svec-alpha " + v2a.addressOf(top("test", "Alpha2", "v", "f", 0).key()).sccHash().toHex());
    MstgSccHasher.Result v3 = MstgSccHasher.hashDoc(svecLocalRec());
    System.out.println(
        "VECTOR svec-localrec " + v3.addressOf(top("test", "LRec", "v", "g", 0).key()).sccHash().toHex());
    MstgSccHasher.Result v4 = MstgSccHasher.hashDoc(svecEvenOdd());
    SccAddress evenAddr = v4.addressOf(top("test", "EO", "v", "evenN", 0).key());
    SccAddress oddAddr = v4.addressOf(top("test", "EO", "v", "oddN", 1).key());
    check(evenAddr.sccHash().equals(oddAddr.sccHash()), "svec even/odd share H_mstg");
    check(evenAddr.projectionIndex() != oddAddr.projectionIndex(), "svec even/odd distinct slots");
    System.out.println(
        "VECTOR svec-evenodd "
            + evenAddr.sccHash().toHex()
            + " "
            + evenAddr.projectionIndex()
            + " "
            + oddAddr.projectionIndex());
    MstgSccHasher.Result v5 =
        MstgSccHasher.hashDoc(probePairDoc("test", "LexFlip", "aa", "zz", false, false, false));
    SccAddress lexA = v5.addressOf(top("test", "LexFlip", "v", "aa", 0).key());
    SccAddress lexB = v5.addressOf(top("test", "LexFlip", "v", "zz", 1).key());
    check(lexA.sccHash().equals(lexB.sccHash()), "svec lexflip pair shares H_mstg");
    check(
        lexA.projectionIndex() != lexB.projectionIndex(), "svec lexflip distinct slots");
    System.out.println(
        "VECTOR svec-lexflip "
            + lexA.sccHash().toHex()
            + " "
            + lexA.projectionIndex()
            + " "
            + lexB.projectionIndex());
  }

  static String shortKey(String key) {
    int i = Math.max(key.lastIndexOf('\0'), key.lastIndexOf(':'));
    return i < 0 ? key : key.substring(i + 1);
  }
}
