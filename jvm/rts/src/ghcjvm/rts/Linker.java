// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Links a program from its classes and link manifests (ADR 0012 section 8).
 *
 * <p>From the entry binding it computes the reachable bindings. A reachable
 * refused binding, a missing identity, an import whose arity or argument
 * representations disagree, a module import cycle, or a cycle among
 * reachable top-level constructors stops the link before any block runs.
 * Unreachable imports and statics stay null.
 *
 * <p>Linking has two phases. {@link #plan} makes every check for every module
 * the entry needs, including the class checks, and builds the statics; only
 * then does {@link #instance} define and construct classes. A generated
 * class's constructor therefore never runs for a program that is refused.
 */
public final class Linker {
  /** A link refusal. */
  public static final class Refused extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public Refused(String message) {
      super(message);
    }
  }

  private record Binding(String module, Map<String, Object> entry) {}

  /** A checked module: its class, the module and label of each needed import, its statics and constructors. */
  private record Plan(String className, String[] importModules, int[] importLabels, Object[] statics, Info[] constructors) {}

  /** A static under construction: its arguments, the next one to visit, and the words and references so far. */
  private static final class StaticFrame {
    final String key;
    final Info info;
    final List<Object> reps;
    final List<Object> args;
    final List<Long> words = new ArrayList<>();
    final List<Object> refs = new ArrayList<>();
    int next;

    StaticFrame(String key, Info info, List<Object> reps, List<Object> args) {
      this.key = key;
      this.info = info;
      this.reps = reps;
      this.args = args;
    }
  }

  private final Map<String, Map<String, Object>> manifests = new HashMap<>();
  private final Map<String, Binding> bindings = new HashMap<>();
  private final Map<String, Info> constructors = new HashMap<>();
  private final Map<String, List<Object>> constructorReps = new HashMap<>();
  private final Loader loader;
  private final Set<String> reachable = new HashSet<>();
  private final Map<String, Plan> plans = new HashMap<>();
  private final Set<String> planning = new LinkedHashSet<>();
  private final Map<String, Code> instances = new HashMap<>();
  private final Map<String, Object> staticValues = new HashMap<>();
  private final Set<String> building = new LinkedHashSet<>();
  private final Map<String, Con> nullary = new HashMap<>();

  /** {@code files} maps JAR entry names to bytes. */
  public Linker(Map<String, byte[]> files) throws Refused, Json.Refused {
    Map<String, byte[]> classes = new HashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      String name = e.getKey();
      if (name.endsWith(".class")) {
        classes.put(name.substring(0, name.length() - ".class".length()), e.getValue());
      } else if (name.endsWith(".link.json")) {
        Object parsed;
        try {
          parsed = Json.parse(e.getValue(), Json.MAX_MANIFEST_DEPTH);
        } catch (Json.Refused r) {
          throw new Json.Refused(name + ": " + r.getMessage());
        }
        Map<String, Object> m = Json.obj(parsed, name);
        if (!"ghc-jvm-link".equals(m.get("format")) || !Integer.valueOf(1).equals(m.get("version"))) {
          throw new Refused(name + ": not a version 1 link manifest");
        }
        if (!Abi.RTS_ABI.equals(m.get("rts_abi"))) {
          throw new Refused(name + ": built for RTS ABI " + m.get("rts_abi") + ", this runtime is " + Abi.RTS_ABI);
        }
        String module = Json.str(m.get("module"), "module");
        manifests.put(module, m);
      }
    }
    this.loader = new Loader(classes);
    for (Map.Entry<String, Map<String, Object>> e : manifests.entrySet()) {
      for (Object b : Json.arr(e.getValue().get("bindings"), "bindings")) {
        Map<String, Object> bm = Json.obj(b, "binding");
        bindings.put(key(bm.get("id")), new Binding(e.getKey(), bm));
      }
      for (Object c : Json.arr(e.getValue().get("constructors"), "constructors")) {
        Map<String, Object> cm = Json.obj(c, "constructor");
        String k = key(cm.get("id"));
        List<Object> reps = Json.arr(cm.get("field_reps"), "field_reps");
        int tag = Json.num(cm.get("tag"), "tag");
        Info prior = constructors.get(k);
        if (prior != null && (prior.tag != tag || !constructorReps.get(k).equals(reps))) {
          throw new Refused("constructor " + pretty(cm.get("id")) + " is described two different ways");
        }
        if (prior == null) {
          byte[] rb = new byte[reps.size()];
          for (int i = 0; i < rb.length; i++) {
            rb[i] = repCode(Json.str(reps.get(i), "rep"));
          }
          constructors.put(k, Info.constructor(pretty(cm.get("id")), tag, rb));
          constructorReps.put(k, reps);
        }
      }
    }
  }

  /** Link the program whose entry is {@code module.name} and return the entry Info. */
  public Info link(String module, String name, int arity, List<String> argReps, List<String> resultReps)
      throws Refused, Loader.Rejected, Json.Refused {
    Binding entry = null;
    for (Map.Entry<String, Binding> e : bindings.entrySet()) {
      Map<String, Object> id = Json.obj(e.getValue().entry().get("id"), "id");
      if (e.getValue().module().equals(module) && name.equals(id.get("name")) && !id.containsKey("ord")) {
        entry = e.getValue();
      }
    }
    if (entry == null) {
      throw new Refused("no exported binding " + module + "." + name);
    }
    String entryKey = key(entry.entry().get("id"));
    reach(entryKey);
    Map<String, Object> e = entry.entry();
    if (!"function".equals(e.get("kind"))) {
      throw new Refused("entry " + module + "." + name + " is not a function");
    }
    if (Json.num(e.get("arity"), "arity") != arity || !Json.arr(e.get("arg_reps"), "arg_reps").equals(List.copyOf(argReps))) {
      throw new Refused("entry " + module + "." + name + " must take " + arity + " argument(s) of " + argReps + ", it takes " + e.get("arg_reps"));
    }
    Object result = e.get("result_reps");
    if (result == null || !Json.arr(result, "result_reps").equals(List.copyOf(resultReps))) {
      throw new Refused("entry " + module + "." + name + " must return " + resultReps + ", it returns "
          + (result == null ? "an unrecorded representation" : result));
    }
    plan(module);
    return instance(module).info(Json.num(e.get("label"), "label"));
  }

  private void reach(String start) throws Refused, Json.Refused {
    Deque<String> work = new ArrayDeque<>();
    work.push(start);
    while (!work.isEmpty()) {
      String k = work.pop();
      if (!reachable.add(k)) {
        continue;
      }
      Binding b = bindings.get(k);
      if (b == null) {
        throw new Refused("missing identity " + prettyKey(k));
      }
      if ("refused".equals(b.entry().get("kind"))) {
        throw new Refused("reachable binding " + pretty(b.entry().get("id")) + " is refused: " + b.entry().get("refusal"));
      }
      for (Object r : Json.arr(b.entry().get("refs"), "refs")) {
        Map<String, Object> rm = Json.obj(r, "ref");
        String rk = key(rm);
        if ("constructor".equals(rm.get("entity"))) {
          if (!constructors.containsKey(rk)) {
            throw new Refused("missing constructor " + pretty(rm));
          }
          continue;
        }
        work.push(rk);
      }
    }
  }

  /** Check {@code module} and every module it needs; construct nothing. */
  private void plan(String module) throws Refused, Loader.Rejected, Json.Refused {
    if (plans.containsKey(module)) {
      return;
    }
    if (!planning.add(module)) {
      throw new Refused("module import cycle through " + planning);
    }
    Map<String, Object> m = manifests.get(module);
    if (m == null) {
      throw new Refused("no manifest for module " + module);
    }
    List<Object> imp = Json.arr(m.get("imports"), "imports");
    String[] importModules = new String[imp.size()];
    int[] importLabels = new int[imp.size()];
    for (int j = 0; j < importModules.length; j++) {
      Map<String, Object> im = Json.obj(imp.get(j), "import");
      String k = key(im.get("id"));
      if (!reachable.contains(k)) {
        continue;
      }
      Binding target = bindings.get(k);
      if (target == null || !"function".equals(target.entry().get("kind"))) {
        throw new Refused(module + " imports " + pretty(im.get("id")) + ", which is not a function");
      }
      if (!im.get("arity").equals(target.entry().get("arity")) || !im.get("arg_reps").equals(target.entry().get("arg_reps"))) {
        throw new Refused(module + " imports " + pretty(im.get("id")) + " with arity " + im.get("arity") + " and representations "
            + im.get("arg_reps") + ", but it has arity " + target.entry().get("arity") + " and representations " + target.entry().get("arg_reps"));
      }
      plan(target.module());
      importModules[j] = target.module();
      importLabels[j] = Json.num(target.entry().get("label"), "label");
    }
    List<Object> st = Json.arr(m.get("statics"), "statics");
    Object[] statics = new Object[st.size()];
    for (int k = 0; k < statics.length; k++) {
      Map<String, Object> sm = Json.obj(st.get(k), "static");
      String sk = key(sm.get("id"));
      statics[k] = staticValue(sk, Json.str(sm.get("kind"), "kind"));
    }
    List<Object> cs = Json.arr(m.get("constructors"), "constructors");
    Info[] cons = new Info[cs.size()];
    for (int c = 0; c < cons.length; c++) {
      cons[c] = constructors.get(key(Json.obj(cs.get(c), "constructor").get("id")));
    }
    String className = Json.str(m.get("class"), "class");
    loader.verify(className);
    planning.remove(module);
    plans.put(module, new Plan(className, importModules, importLabels, statics, cons));
  }

  /** Define and construct a planned module and the modules it imports. */
  private Code instance(String module) throws Loader.Rejected {
    Code done = instances.get(module);
    if (done != null) {
      return done;
    }
    Plan p = plans.get(module);
    Info[] imports = new Info[p.importModules().length];
    for (int j = 0; j < imports.length; j++) {
      if (p.importModules()[j] != null) {
        imports[j] = instance(p.importModules()[j]).info(p.importLabels()[j]);
      }
    }
    Class<?> cls = loader.load(p.className(), p.className());
    Code code;
    try {
      code = (Code) cls.getConstructor(Info[].class, Object[].class, Info[].class).newInstance(imports, p.statics(), p.constructors());
    } catch (ReflectiveOperationException e) {
      throw new Loader.Rejected(p.className() + ": cannot be instantiated: " + e);
    }
    instances.put(module, code);
    return code;
  }

  /**
   * A static value, or null when nothing reachable needs it.
   *
   * <p>Built with an explicit stack of frames, one per static under construction,
   * visiting arguments in the order a recursive build would: a chain of top-level
   * constructors can be longer than the Java stack allows (periodic review H1).
   */
  private Object staticValue(String k, String kind) throws Refused, Json.Refused {
    if (kind.equals("caf")) {
      // Code.<init> fills a Thunk from the owning module's infos; not a constructor cycle.
      return null;
    }
    if (kind.equals("constructor")) {
      return nullaryValue(k);
    }
    if (!reachable.contains(k)) {
      return null;
    }
    Object done = staticValues.get(k);
    if (done != null) {
      return done;
    }
    Deque<StaticFrame> stack = new ArrayDeque<>();
    stack.push(enter(k));
    while (true) {
      StaticFrame f = stack.peek();
      if (f.next == f.args.size()) {
        long[] w = new long[f.words.size()];
        for (int i = 0; i < w.length; i++) {
          w[i] = f.words.get(i);
        }
        Con value = Con.make(f.info, w, f.refs.toArray());
        building.remove(f.key);
        staticValues.put(f.key, value);
        stack.pop();
        if (stack.isEmpty()) {
          return value;
        }
        continue;
      }
      Map<String, Object> am = Json.obj(f.args.get(f.next), "arg");
      boolean ref = repCode(Json.str(f.reps.get(f.next), "rep")) == Abi.REP_REF;
      if (am.containsKey("word")) {
        f.words.add(Long.parseLong(Json.str(am.get("word"), "word")));
      } else {
        String ak = key(am.get("static"));
        Object v = null;
        if (Json.str(am.get("kind"), "kind").equals("constructor")) {
          v = nullaryValue(ak);
        } else if (reachable.contains(ak)) {
          v = staticValues.get(ak);
          if (v == null) {
            // Build the argument first; this argument is visited again once it is built.
            stack.push(enter(ak));
            continue;
          }
        }
        if (v == null) {
          throw new Refused("static " + prettyKey(f.key) + " refers to an unavailable static");
        }
        if (!ref) {
          throw new Refused("static " + prettyKey(f.key) + " puts a reference in a word field");
        }
        f.refs.add(v);
      }
      f.next++;
    }
  }

  /** The shared value of a nullary constructor. */
  private Con nullaryValue(String k) throws Refused, Json.Refused {
    Info info = constructors.get(k);
    if (info == null) {
      throw new Refused("missing constructor " + prettyKey(k));
    }
    return nullary.computeIfAbsent(k, x -> Con.make(info, new long[0], new Object[0]));
  }

  /** A frame for {@code k}, refusing a cycle or a reachable binding with no static definition. */
  private StaticFrame enter(String k) throws Refused, Json.Refused {
    if (!building.add(k)) {
      throw new Refused("cyclic top-level constructors: " + prettyKey(k));
    }
    Binding b = bindings.get(k);
    Map<String, Object> def = null;
    for (Object d : Json.arr(manifests.get(b.module()).get("static_defs"), "static_defs")) {
      Map<String, Object> dm = Json.obj(d, "static_def");
      if (key(dm.get("id")).equals(k)) {
        def = dm;
      }
    }
    if (def == null) {
      throw new Refused("reachable binding " + prettyKey(k) + " is not a static constructor");
    }
    String conKey = key(def.get("con"));
    return new StaticFrame(k, constructors.get(conKey), constructorReps.get(conKey), Json.arr(def.get("args"), "args"));
  }

  static byte repCode(String rep) {
    return switch (rep) {
      case "lifted", "unlifted", "boxed" -> Abi.REP_REF;
      case "int", "int64" -> Abi.REP_INT;
      case "word", "word64" -> Abi.REP_WORD;
      case "int8" -> Abi.REP_INT8;
      case "int16" -> Abi.REP_INT16;
      case "int32" -> Abi.REP_INT32;
      case "word8" -> Abi.REP_WORD8;
      case "word16" -> Abi.REP_WORD16;
      case "word32" -> Abi.REP_WORD32;
      case "double" -> Abi.REP_DOUBLE;
      case "float" -> Abi.REP_FLOAT;
      default -> throw new IllegalArgumentException("representation " + rep);
    };
  }

  private static String key(Object id) {
    return Json.render(id);
  }

  private static String pretty(Object id) {
    if (id instanceof Map<?, ?> m) {
      String base = m.containsKey("module") ? m.get("module") + "." + m.get("name") : String.valueOf(m.get("name"));
      return m.containsKey("ord") ? base + "#" + m.get("ord") : base;
    }
    return String.valueOf(id);
  }

  private static String prettyKey(String k) {
    try {
      return pretty(Json.parse(k.getBytes(StandardCharsets.UTF_8)));
    } catch (Json.Refused e) {
      return k;
    }
  }
}
