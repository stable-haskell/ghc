// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * F1: a {@code StaticString} shared outside a {@code SrcLoc} file
 * position is never normalized in place.
 *
 * <p>Covers Astra's shared-literal probe (one unpacked string feeding
 * {@code SrcLoc} positions 0, 1 and 2 at once): the original binding
 * keeps its exact bytes in the manifest while only the file position
 * moves to a dedicated synthetic normalized binding. Also covers the
 * private case (unshared, unexported): the original is normalized in
 * place and no synthetic binding appears.
 */
public final class SrcLocFileSharingCheck {
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static int run() {
    FAILURES.clear();
    sharedLiteralKeepsOriginalBytes();
    privateLiteralNormalizesInPlace();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static Ident ident(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident local(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "test");
    return new Ident(Json.render(m), "binding", "test", null, "v", name, null, -1);
  }

  private static LitArg intLit(long n) {
    return new LitArg(new Lit("number", "int", Long.toString(n), null, null, null, null, null));
  }

  private static final String ORIG = "/nix/store/example/libraries/base/Probe.hs";
  private static final String NORMALIZED = "libraries/base/Probe.hs";

  private static Ident srcLocCon() {
    return conIdent("ghc-internal", "GHC.Internal.Stack.Types", "SrcLoc");
  }

  private static Jstg.Constructor srcLocDescriptor() {
    Ident con = srcLocCon();
    Map<String, Object> t = new LinkedHashMap<>();
    t.put("entity", "tycon");
    t.put("module", "GHC.Internal.Stack.Types");
    t.put("name", "SrcLoc");
    t.put("ns", "t");
    t.put("unit", "ghc-internal");
    Ident tycon = new Ident(Json.render(t), "tycon", "ghc-internal", "GHC.Internal.Stack.Types", "t",
        "SrcLoc", null, -1);
    return new Jstg.Constructor(con, tycon, 1, 7,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED, Rep.INT, Rep.INT, Rep.INT, Rep.INT), null);
  }

  /** Unpack stub plus its mutually-recursive helper, both admitted functions. */
  private static List<Bind> unpackStubs(Ident unpack, Ident helper) {
    Binder p = new Binder(local("p"), List.of(Rep.ADDR), false);
    Binder q = new Binder(local("q"), List.of(Rep.ADDR), false);
    Bind u = new Bind(new Binder(unpack, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), List.of(p),
            new App(helper, List.of(new VarArg(p.id()))), List.of(Rep.LIFTED), false));
    Bind h = new Bind(new Binder(helper, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), List.of(q),
            new App(unpack, List.of(new VarArg(q.id()))), List.of(Rep.LIFTED), false));
    return List.of(u, h);
  }

  private static List<Arg> srcLocArgs(Ident file) {
    return List.of(new VarArg(file), new VarArg(file), new VarArg(file), intLit(1), intLit(1),
        intLit(1), intLit(1));
  }

  private static List<List<Rep>> srcLocArgReps() {
    return List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.INT),
        List.of(Rep.INT), List.of(Rep.INT), List.of(Rep.INT));
  }

  private record Fixture(Doc doc, Admission admission, List<Verdict> order, Map<String, Verdict> verdicts) {}

  private static Fixture fixture(boolean exportedRaw, boolean exportedThunk) {
    Ident raw = ident("test", "Probe", "raw");
    Ident ordinary = ident("test", "Probe", "ordinaryString");
    Ident loc = ident("test", "Probe", "loc");
    Ident dyn = ident("test", "Probe", "dynLoc");
    Ident unpack = ident("test", "Probe", "unpackCString#");
    Ident helper = ident("test", "Probe", "unpackHelper");
    List<Item> items = new ArrayList<>();
    items.add(new StringItem(new Binder(raw, List.of(Rep.ADDR), exportedRaw),
        ORIG.getBytes(StandardCharsets.UTF_8)));
    List<Bind> binds = new ArrayList<>(unpackStubs(unpack, helper));
    binds.add(new Bind(new Binder(ordinary, List.of(Rep.LIFTED), exportedThunk),
        new Closure("updatable", "none", List.of(), List.of(),
            new App(unpack, List.of(new VarArg(raw))), List.of(Rep.LIFTED), false)));
    binds.add(new Bind(new Binder(loc, List.of(Rep.LIFTED), true),
        new ConRhs("none", srcLocCon(), srcLocArgs(ordinary), List.of())));
    binds.add(new Bind(new Binder(dyn, List.of(Rep.LIFTED), true),
        new Closure("updatable", "none", List.of(), List.of(),
            new ConE(srcLocCon(), srcLocArgs(ordinary), srcLocArgReps()), List.of(Rep.LIFTED),
            false)));
    items.add(new BindGroup(false, List.copyOf(binds)));
    Map<String, Constructor> cons = Map.of(srcLocCon().key(), srcLocDescriptor());
    Doc doc = new Doc("test", "Probe", List.of(), List.copyOf(items), cons, Map.of(), Map.of(),
        new Interface("0", Map.of()));
    Admission admission = new Admission(Map.of("Probe", doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    List<Verdict> order = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      } else if (item instanceof StringItem s) {
        Verdict v = admission.admit(doc, s);
        verdicts.put(v.id().key(), v);
        order.add(v);
      }
    }
    return new Fixture(doc, admission, order, verdicts);
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> findBinding(List<Object> bindings, String name) {
    for (Object o : bindings) {
      Map<String, Object> b = (Map<String, Object>) o;
      Map<String, Object> id = (Map<String, Object>) b.get("id");
      if (name.equals(id.get("name"))) {
        return b;
      }
    }
    return null;
  }

  @SuppressWarnings("unchecked")
  private static void sharedLiteralKeepsOriginalBytes() {
    // Astra probe shape: exported thunk shared across SrcLoc positions 0, 1 and 2.
    Fixture f = fixture(false, true);
    for (Verdict v : f.order()) {
      check("shared: admitted " + v.id().pretty(), v.refusal() == null, String.valueOf(v.refusal()));
    }
    try {
      Codegen cg = new Codegen(f.admission(), f.doc(), f.verdicts());
      byte[] cls = cg.compile();
      check("shared: compiles", cls != null && cls.length > 0, "no class bytes");
      Map<String, Object> manifest =
          (Map<String, Object>) Json.parse(cg.manifest(f.order()).getBytes(StandardCharsets.UTF_8));
      List<Object> bindings = (List<Object>) manifest.get("bindings");
      String origHex = HexFormat.of().formatHex(ORIG.getBytes(StandardCharsets.UTF_8));
      String normHex = HexFormat.of().formatHex(NORMALIZED.getBytes(StandardCharsets.UTF_8));
      Map<String, Object> raw = findBinding(bindings, "raw");
      check("shared: raw binding present", raw != null, "missing");
      check("shared: raw keeps original bytes",
          raw != null && origHex.equals(raw.get("bytes")), String.valueOf(raw == null ? null : raw.get("bytes")));
      // Static SrcLoc def: positions 0/1 keep the ordinary thunk, position 2 is synthetic.
      Map<String, Object> locDef = null;
      for (Object o : (List<Object>) manifest.get("static_defs")) {
        Map<String, Object> d = (Map<String, Object>) o;
        Map<String, Object> id = (Map<String, Object>) d.get("id");
        if ("loc".equals(id.get("name"))) {
          locDef = d;
        }
      }
      check("shared: static loc def present", locDef != null, "missing");
      if (locDef != null) {
        List<Object> args = (List<Object>) locDef.get("args");
        Map<String, Object> a0 = (Map<String, Object>) args.get(0);
        Map<String, Object> a1 = (Map<String, Object>) args.get(1);
        Map<String, Object> a2 = (Map<String, Object>) args.get(2);
        Map<String, Object> s0 = (Map<String, Object>) a0.get("static");
        Map<String, Object> s1 = (Map<String, Object>) a1.get("static");
        Map<String, Object> s2 = (Map<String, Object>) a2.get("static");
        check("shared: arg0 stays ordinary", "ordinaryString".equals(s0.get("name")), String.valueOf(s0));
        check("shared: arg1 stays ordinary", "ordinaryString".equals(s1.get("name")), String.valueOf(s1));
        check("shared: arg2 leaves ordinary",
            !"ordinaryString".equals(s2.get("name")), String.valueOf(s2));
        check("shared: arg2 is synthetic",
            s2.get("name") != null && s2.get("name").toString().contains("$srcloc"),
            String.valueOf(s2));
        // Synthetic addr binding carries the normalized bytes.
        Map<String, Object> synthThunk = findBinding(bindings, (String) s2.get("name"));
        check("shared: synthetic thunk in manifest", synthThunk != null, String.valueOf(s2));
        check("shared: synthetic thunk is a caf",
            synthThunk != null && "caf".equals(synthThunk.get("kind")),
            String.valueOf(synthThunk == null ? null : synthThunk.get("kind")));
        boolean normAddr = false;
        for (Object o : bindings) {
          Map<String, Object> b = (Map<String, Object>) o;
          if (normHex.equals(b.get("bytes"))) {
            Map<String, Object> id = (Map<String, Object>) b.get("id");
            normAddr = id.get("name") != null && id.get("name").toString().contains("$srcloc");
          }
        }
        check("shared: synthetic normalized addr present", normAddr, "missing");
      }
      // No binding carries in-place normalized bytes under the original id.
      check("shared: raw id is not normalized",
          raw == null || !NORMALIZED.equals(new String(HexFormat.of().parseHex((String) raw.get("bytes")),
              StandardCharsets.UTF_8)),
          String.valueOf(raw == null ? null : raw.get("bytes")));
    } catch (Throwable t) {
      check("shared: compiles and links manifest", false, t.toString());
    }
  }

  @SuppressWarnings("unchecked")
  private static void privateLiteralNormalizesInPlace() {
    // Exclusive private use: unexported string + thunk feeding only SrcLoc position 2.
    Ident raw = ident("test", "Probe", "raw");
    Ident file = ident("test", "Probe", "file");
    Ident loc = ident("test", "Probe", "loc");
    Ident unpack = ident("test", "Probe", "unpackCString#");
    Ident helper = ident("test", "Probe", "unpackHelper");
    List<Item> items = new ArrayList<>();
    items.add(
        new StringItem(new Binder(raw, List.of(Rep.ADDR), false), ORIG.getBytes(StandardCharsets.UTF_8)));
    List<Bind> binds = new ArrayList<>(unpackStubs(unpack, helper));
    binds.add(new Bind(new Binder(file, List.of(Rep.LIFTED), false),
        new Closure("updatable", "none", List.of(), List.of(),
            new App(unpack, List.of(new VarArg(raw))), List.of(Rep.LIFTED), false)));
    binds.add(new Bind(new Binder(loc, List.of(Rep.LIFTED), true),
        new ConRhs("none", srcLocCon(),
            List.of(new VarArg(file), new VarArg(file), new VarArg(file), intLit(1), intLit(1),
                intLit(1), intLit(1)),
            List.of())));
    items.add(new BindGroup(false, List.copyOf(binds)));
    // Ordinary uses are a DIFFERENT string, so raw/file stay exclusive to the file position.
    Map<String, Constructor> cons = Map.of(srcLocCon().key(), srcLocDescriptor());
    Doc doc = new Doc("test", "Probe", List.of(), List.copyOf(items), cons, Map.of(), Map.of(),
        new Interface("0", Map.of()));
    Admission admission = new Admission(Map.of("Probe", doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    List<Verdict> order = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      } else if (item instanceof StringItem s) {
        Verdict v = admission.admit(doc, s);
        verdicts.put(v.id().key(), v);
        order.add(v);
      }
    }
    for (Verdict v : order) {
      check("private: admitted " + v.id().pretty(), v.refusal() == null, String.valueOf(v.refusal()));
    }
    try {
      // NOTE: file is used in positions 0/1 too here, so this is NOT exclusive;
      // build the exclusive variant below instead.
      Codegen probe = new Codegen(admission, doc, verdicts);
      probe.compile();
      Map<String, Object> manifest =
          (Map<String, Object>) Json.parse(probe.manifest(order).getBytes(StandardCharsets.UTF_8));
      List<Object> bindings = (List<Object>) manifest.get("bindings");
      boolean anySynth = false;
      for (Object o : bindings) {
        Map<String, Object> b = (Map<String, Object>) o;
        Map<String, Object> id = (Map<String, Object>) b.get("id");
        if (id.get("name") != null && id.get("name").toString().contains("$srcloc")) {
          anySynth = true;
        }
      }
      // Shared across 0/1/2: must synthesize, never normalize in place.
      check("private-shape: shared positions synthesize", anySynth, "no synthetic binding");
    } catch (Throwable t) {
      check("private-shape: compiles", false, t.toString());
    }
    // Exclusive variant: only position 2 references the thunk.
    List<Bind> binds2 = new ArrayList<>(unpackStubs(unpack, helper));
    binds2.add(new Bind(new Binder(file, List.of(Rep.LIFTED), false),
        new Closure("updatable", "none", List.of(), List.of(),
            new App(unpack, List.of(new VarArg(raw))), List.of(Rep.LIFTED), false)));
    // A second distinct ordinary string feeds positions 0/1.
    Ident rawOther = ident("test", "Probe", "rawOther");
    Ident other = ident("test", "Probe", "other");
    binds2.add(new Bind(new Binder(other, List.of(Rep.LIFTED), false),
        new Closure("updatable", "none", List.of(), List.of(),
            new App(unpack, List.of(new VarArg(rawOther))), List.of(Rep.LIFTED), false)));
    binds2.add(new Bind(new Binder(loc, List.of(Rep.LIFTED), true),
        new ConRhs("none", srcLocCon(),
            List.of(new VarArg(other), new VarArg(other), new VarArg(file), intLit(1), intLit(1),
                intLit(1), intLit(1)),
            List.of())));
    List<Item> items2 = new ArrayList<>();
    items2.add(
        new StringItem(new Binder(raw, List.of(Rep.ADDR), false), ORIG.getBytes(StandardCharsets.UTF_8)));
    items2.add(new StringItem(new Binder(rawOther, List.of(Rep.ADDR), false),
        "other".getBytes(StandardCharsets.UTF_8)));
    items2.add(new BindGroup(false, List.copyOf(binds2)));
    Doc doc2 = new Doc("test", "Probe", List.of(), List.copyOf(items2), cons, Map.of(), Map.of(),
        new Interface("0", Map.of()));
    Admission admission2 = new Admission(Map.of("Probe", doc2));
    Map<String, Verdict> verdicts2 = new LinkedHashMap<>();
    List<Verdict> order2 = new ArrayList<>();
    for (Item item : doc2.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission2.admitBind(doc2, b);
          verdicts2.put(v.id().key(), v);
          order2.add(v);
        }
      } else if (item instanceof StringItem s) {
        Verdict v = admission2.admit(doc2, s);
        verdicts2.put(v.id().key(), v);
        order2.add(v);
      }
    }
    for (Verdict v : order2) {
      check("exclusive: admitted " + v.id().pretty(), v.refusal() == null, String.valueOf(v.refusal()));
    }
    try {
      Codegen cg = new Codegen(admission2, doc2, verdicts2);
      cg.compile();
      Map<String, Object> manifest =
          (Map<String, Object>) Json.parse(cg.manifest(order2).getBytes(StandardCharsets.UTF_8));
      List<Object> bindings = (List<Object>) manifest.get("bindings");
      String normHex = HexFormat.of().formatHex(NORMALIZED.getBytes(StandardCharsets.UTF_8));
      Map<String, Object> rawRow = findBinding(bindings, "raw");
      check("exclusive: raw present", rawRow != null, "missing");
      check("exclusive: raw normalized in place",
          rawRow != null && normHex.equals(rawRow.get("bytes")),
          String.valueOf(rawRow == null ? null : rawRow.get("bytes")));
      boolean anySynth = false;
      for (Object o : bindings) {
        Map<String, Object> b = (Map<String, Object>) o;
        Map<String, Object> id = (Map<String, Object>) b.get("id");
        if (id.get("name") != null && id.get("name").toString().contains("$srcloc")) {
          anySynth = true;
        }
      }
      check("exclusive: no synthetic bindings", !anySynth, "synthetic binding emitted");
    } catch (Throwable t) {
      check("exclusive: compiles and links manifest", false, t.toString());
    }
  }
}
