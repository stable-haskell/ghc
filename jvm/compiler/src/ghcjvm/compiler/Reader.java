// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static ghcjvm.rts.Json.arr;
import static ghcjvm.rts.Json.bool;
import static ghcjvm.rts.Json.get;
import static ghcjvm.rts.Json.num;
import static ghcjvm.rts.Json.obj;
import static ghcjvm.rts.Json.str;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import ghcjvm.rts.Json.Refused;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Builds the {@link Jstg} model from a canonical JSON document.
 *
 * <p>The validator in {@code jstg2/} is the independent judge of a document;
 * the driver runs it first. This reader still refuses every shape it does not
 * understand, so the compiler never proceeds on a guess.
 */
public final class Reader {
  private Reader() {}

  private static final Set<String> TOP_KEYS =
      Set.of("bindings", "constructors", "externals", "format", "interface", "module", "opt", "opt_flags", "producer", "profile", "requires", "tycons", "version");

  private static final Set<String> PROFILE_KEYS = Set.of("jstg_abi", "machine_model", "profile_id", "source_profile", "word_bits");

  public static Doc read(byte[] bytes) throws Refused {
    Map<String, Object> top = obj(Json.parse(bytes), "document");
    exactKeys(top, TOP_KEYS, "document");
    if (!"jstg".equals(get(top, "format", "document"))) {
      throw new Refused("V1.2: format is not \"jstg\"");
    }
    if (!ghcjvm.rts.Abi.JSTG_ABI.equals("jstg-" + get(top, "version", "document"))) {
      throw new Refused("V1.2: unsupported version " + get(top, "version", "document"));
    }
    Map<String, Object> profile = obj(get(top, "profile", "document"), "profile");
    exactKeys(profile, PROFILE_KEYS, "profile");
    if (!ghcjvm.rts.Abi.JSTG_ABI.equals(get(profile, "jstg_abi", "profile"))
        || !"jvm64".equals(get(profile, "machine_model", "profile"))
        || num(get(profile, "word_bits", "profile"), "word_bits") != 64) {
      throw new Refused("V2.6: this compiler was not built for profile " + Json.render(profile));
    }
    Map<String, Object> module = obj(get(top, "module", "document"), "module");
    Map<String, Object> ifaceObj = obj(get(top, "interface", "document"), "interface");
    exactKeys(ifaceObj, Set.of("hash", "imports"), "interface");
    Map<String, String> importHashes = new LinkedHashMap<>();
    String lastImport = "";
    for (Object o : arr(get(ifaceObj, "imports", "interface"), "interface imports")) {
      Map<String, Object> m = obj(o, "interface import");
      exactKeys(m, Set.of("hash", "module"), "interface import");
      String importName = str(get(m, "module", "interface import"), "module");
      if (!importHashes.isEmpty() && importName.compareTo(lastImport) <= 0) {
        throw new Refused(importName.equals(lastImport)
            ? "V2.7: interface imports a module twice"
            : "V2.7: interface imports are not sorted by module");
      }
      lastImport = importName;
      importHashes.put(importName, hash(get(m, "hash", "interface import")));
    }
    Interface iface = new Interface(hash(get(ifaceObj, "hash", "interface")), Map.copyOf(importHashes));
    List<String> requires = new ArrayList<>();
    for (Object o : arr(get(top, "requires", "document"), "requires")) {
      requires.add(str(o, "requires"));
    }
    List<Item> items = new ArrayList<>();
    for (Object o : arr(get(top, "bindings", "document"), "bindings")) {
      items.add(item(obj(o, "binding item")));
    }
    Map<String, Constructor> cons = new LinkedHashMap<>();
    for (Object o : arr(get(top, "constructors", "document"), "constructors")) {
      Constructor c = constructor(obj(o, "constructor"));
      cons.put(c.id().key(), c);
    }
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    for (Object o : arr(get(top, "tycons", "document"), "tycons")) {
      Map<String, Object> m = obj(o, "tycon");
      List<Ident> ids = new ArrayList<>();
      List<Integer> tags = new ArrayList<>();
      for (Object e : arr(get(m, "constructors", "tycon"), "tycon constructors")) {
        Map<String, Object> em = obj(e, "tycon constructor");
        ids.add(ident(get(em, "id", "tycon constructor")));
        tags.add(num(get(em, "tag", "tycon constructor"), "tag"));
      }
      Ident id = ident(get(m, "id", "tycon"));
      tycons.put(id.key(), new TyConEntry(id, List.copyOf(ids), List.copyOf(tags)));
    }
    Map<String, External> externals = new LinkedHashMap<>();
    for (Object o : arr(get(top, "externals", "document"), "externals")) {
      Map<String, Object> m = obj(o, "external");
      Ident id = ident(get(m, "id", "external"));
      List<Rep> reps = m.containsKey("reps") ? reps(m.get("reps")) : null;
      externals.put(id.key(), new External(id, num(get(m, "arity", "external"), "arity"), str(get(m, "lf", "external"), "lf"), str(get(m, "details", "external"), "details"), reps));
    }
    return new Doc(
        str(get(module, "unit", "module"), "unit"),
        str(get(module, "name", "module"), "name"),
        List.copyOf(requires),
        List.copyOf(items),
        Map.copyOf(cons),
        Map.copyOf(tycons),
        Map.copyOf(externals),
        iface);
  }

  private static String hash(Object o) throws Refused {
    String s = str(o, "hash");
    if (!s.matches("[0-9a-f]{32}")) {
      throw new Refused("V2.7: a hash is 32 lowercase hexadecimal digits");
    }
    return s;
  }

  private static void exactKeys(Map<String, Object> m, Set<String> keys, String what) throws Refused {
    if (!m.keySet().equals(keys)) {
      throw new Refused(what + ": keys " + m.keySet() + " are not " + keys);
    }
  }

  static Ident ident(Object o) throws Refused {
    Map<String, Object> m = obj(o, "identity");
    String entity = str(get(m, "entity", "identity"), "entity");
    String unit = m.containsKey("unit") ? str(m.get("unit"), "unit") : null;
    String module = m.containsKey("module") ? str(m.get("module"), "module") : null;
    String parent = m.containsKey("parent") ? str(m.get("parent"), "parent") : null;
    int ord = m.containsKey("ord") ? num(m.get("ord"), "ord") : -1;
    if ((unit == null) != (module == null)) {
      throw new Refused("V3.1: identity has one of unit and module");
    }
    return new Ident(Json.render(m), entity, unit, module, str(get(m, "ns", "identity"), "ns"), str(get(m, "name", "identity"), "name"), parent, ord);
  }

  private static List<Rep> reps(Object o) throws Refused {
    List<Rep> out = new ArrayList<>();
    for (Object r : arr(o, "reps")) {
      out.add(rep(str(r, "rep")));
    }
    return List.copyOf(out);
  }

  private static Rep rep(String s) throws Refused {
    if (s.startsWith("vec:")) {
      return Rep.VEC;
    }
    return switch (s) {
      case "lifted" -> Rep.LIFTED;
      case "unlifted" -> Rep.UNLIFTED;
      case "boxed" -> Rep.BOXED;
      case "int" -> Rep.INT;
      case "int8" -> Rep.INT8;
      case "int16" -> Rep.INT16;
      case "int32" -> Rep.INT32;
      case "int64" -> Rep.INT64;
      case "word" -> Rep.WORD;
      case "word8" -> Rep.WORD8;
      case "word16" -> Rep.WORD16;
      case "word32" -> Rep.WORD32;
      case "word64" -> Rep.WORD64;
      case "addr" -> Rep.ADDR;
      case "float" -> Rep.FLOAT;
      case "double" -> Rep.DOUBLE;
      default -> throw new Refused("V8.1: unknown representation " + s);
    };
  }

  private static Binder binder(Object o) throws Refused {
    Map<String, Object> m = obj(o, "binder");
    boolean exported = m.containsKey("exported") && bool(m.get("exported"), "exported");
    return new Binder(ident(get(m, "id", "binder")), reps(get(m, "reps", "binder")), exported);
  }

  private static Item item(Map<String, Object> m) throws Refused {
    String kind = str(get(m, "kind", "item"), "kind");
    return switch (kind) {
      case "bind" -> new BindGroup(bool(get(m, "rec", "bind"), "rec"), binds(get(m, "binds", "bind")));
      case "string" -> new StringItem(binder(get(m, "binder", "string")), HexFormat.of().parseHex(str(get(m, "bytes", "string"), "bytes")));
      default -> throw new Refused("V5.1: unknown item kind " + kind);
    };
  }

  private static List<Bind> binds(Object o) throws Refused {
    List<Bind> out = new ArrayList<>();
    for (Object b : arr(o, "binds")) {
      Map<String, Object> m = obj(b, "bind");
      out.add(new Bind(binder(get(m, "binder", "bind")), rhs(obj(get(m, "rhs", "bind"), "rhs"))));
    }
    return List.copyOf(out);
  }

  private static Rhs rhs(Map<String, Object> m) throws Refused {
    String kind = str(get(m, "kind", "rhs"), "kind");
    String ccs = str(get(m, "ccs", "rhs"), "ccs");
    return switch (kind) {
      case "closure" -> {
        List<Ident> free = new ArrayList<>();
        for (Object f : arr(get(m, "free", "closure"), "free")) {
          free.add(ident(f));
        }
        List<Binder> args = new ArrayList<>();
        for (Object a : arr(get(m, "args", "closure"), "args")) {
          args.add(binder(a));
        }
        yield new Closure(str(get(m, "update", "closure"), "update"), ccs, List.copyOf(free), List.copyOf(args), expr(get(m, "body", "closure")),
            m.containsKey("type_reps") ? reps(m.get("type_reps")) : null);
      }
      case "con" -> new ConRhs(ccs, ident(get(m, "con", "con rhs")), args(get(m, "args", "con rhs")), m.containsKey("ticks"));
      default -> throw new Refused("V5.3: unknown rhs kind " + kind);
    };
  }

  private static List<Arg> args(Object o) throws Refused {
    List<Arg> out = new ArrayList<>();
    for (Object a : arr(o, "args")) {
      Map<String, Object> m = obj(a, "arg");
      if (m.containsKey("var")) {
        out.add(new VarArg(ident(m.get("var"))));
      } else {
        out.add(new LitArg(lit(get(m, "lit", "arg"))));
      }
    }
    return List.copyOf(out);
  }

  static Lit lit(Object o) throws Refused {
    Map<String, Object> m = obj(o, "literal");
    String l = str(get(m, "l", "literal"), "l");
    return switch (l) {
      case "number" -> new Lit(l, str(get(m, "type", "number"), "type"), str(get(m, "value", "number"), "value"), null, null);
      case "char" -> new Lit(l, null, str(get(m, "value", "char"), "value"), null, null);
      case "float", "double" -> new Lit(l, null, null, str(get(m, "bits", l), "bits"), null);
      case "string" -> new Lit(l, null, null, null, HexFormat.of().parseHex(str(get(m, "bytes", "string"), "bytes")));
      case "null-addr", "rubbish", "label" -> new Lit(l, null, null, null, null);
      default -> throw new Refused("V7.2: unknown literal kind " + l);
    };
  }

  private static Expr expr(Object o) throws Refused {
    Map<String, Object> m = obj(o, "expression");
    String e = str(get(m, "e", "expression"), "e");
    switch (e) {
      case "app":
        return new App(ident(get(m, "fun", "app")), args(get(m, "args", "app")));
      case "lit":
        return new LitE(lit(get(m, "lit", "lit")));
      case "con": {
        List<List<Rep>> argReps = new ArrayList<>();
        for (Object r : arr(get(m, "arg_reps", "con"), "arg_reps")) {
          argReps.add(reps(r));
        }
        return new ConE(ident(get(m, "con", "con")), args(get(m, "args", "con")), List.copyOf(argReps));
      }
      case "op": {
        Map<String, Object> op = obj(get(m, "op", "op"), "op");
        String k = str(get(op, "k", "op"), "k");
        String name = switch (k) {
          case "primop" -> str(get(op, "name", "primop"), "name");
          case "primcall", "foreign" -> op.containsKey("label") ? str(op.get("label"), "label") : "<dynamic>";
          default -> throw new Refused("V6.3: unknown operation kind " + k);
        };
        return new OpE(new Op(k, name), args(get(m, "args", "op")), reps(get(m, "result_reps", "op")));
      }
      case "case": {
        Map<String, Object> at = obj(get(m, "alt_type", "case"), "alt_type");
        String t = str(get(at, "t", "alt_type"), "t");
        AltType altType = switch (t) {
          case "poly" -> new AltType(t, 0, null, null);
          case "multi" -> new AltType(t, num(get(at, "arity", "multi"), "arity"), null, null);
          case "alg" -> new AltType(t, 0, ident(get(at, "tycon", "alg")), null);
          case "prim" -> new AltType(t, 0, null, rep(str(get(at, "rep", "prim"), "rep")));
          default -> throw new Refused("V6.4: unknown alt type " + t);
        };
        List<Alt> alts = new ArrayList<>();
        for (Object a : arr(get(m, "alts", "case"), "alts")) {
          Map<String, Object> am = obj(a, "alt");
          Map<String, Object> con = obj(get(am, "con", "alt"), "alt con");
          String c = str(get(con, "c", "alt con"), "c");
          List<Binder> bs = new ArrayList<>();
          for (Object b : arr(get(am, "binders", "alt"), "binders")) {
            bs.add(binder(b));
          }
          alts.add(new Alt(
              c,
              c.equals("data") ? ident(get(con, "con", "data alt")) : null,
              c.equals("lit") ? lit(get(con, "lit", "lit alt")) : null,
              List.copyOf(bs),
              expr(get(am, "rhs", "alt"))));
        }
        return new CaseE(expr(get(m, "scrut", "case")), binder(get(m, "binder", "case")), altType, List.copyOf(alts));
      }
      case "let":
      case "let-no-escape":
        return new LetE(e.equals("let-no-escape"), bool(get(m, "rec", e), "rec"), binds(get(m, "binds", e)), expr(get(m, "body", e)));
      case "tick":
        return new TickE(str(get(m, "tick", "tick"), "tick"), expr(get(m, "body", "tick")));
      default:
        throw new Refused("V6.1: unknown expression " + e);
    }
  }

  private static Constructor constructor(Map<String, Object> m) throws Refused {
    List<Rep> fieldReps = m.containsKey("field_reps") ? reps(m.get("field_reps")) : null;
    String unboxed = m.containsKey("unboxed") ? str(m.get("unboxed"), "unboxed") : null;
    return new Constructor(
        ident(get(m, "id", "constructor")),
        ident(get(m, "tycon", "constructor")),
        num(get(m, "tag", "constructor"), "tag"),
        num(get(m, "rep_arity", "constructor"), "rep_arity"),
        fieldReps,
        unboxed);
  }
}
