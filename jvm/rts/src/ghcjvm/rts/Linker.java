// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.HexFormat;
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
 * A reachable cross-module CAF reference resolves to the defining module's
 * registry cell, so the owner's module is planned and constructed like an
 * imported one.
 *
 * <p>Both {@code plan} and {@code instance} walk the module-import graph with
 * an explicit work list (RC-10): a chain of imports can be longer than the
 * Java stack allows. Manifest field representations and static word literals
 * become {@link Refused}, never unchecked parse exceptions (RC-9). Module
 * classes must live under {@code hs/<unit>/<module>} (RC-16).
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

  /** A checked module: its class, namespace prefix, imports, statics and constructors. */
  private record Plan(String className, String modulePrefix, String[] importModules, int[] importLabels, Object[] statics,
      Info[] constructors, List<CafFill> cafFills) {}

  /**
   * A reachable cross-module CAF slot. The cell cannot be built during {@link #plan}: it needs the owning module's
   * instance. {@link #link} fills it from the owner's registered cell in one pass after all instances exist.
   */
  private record CafFill(int index, String module, String key, int label) {}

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

  /** Iterative plan/instance frame: phase 0 expands imports; phase 1 finishes the module. */
  private static final class ModuleFrame {
    final String module;
    int phase;
    String[] importModules;
    int[] importLabels;
    Object[] statics;
    Info[] constructors;
    List<CafFill> cafFills;
    String className;
    String modulePrefix;

    ModuleFrame(String module) {
      this.module = module;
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
        if (!"ghc-jvm-link".equals(m.get("format")) || !Integer.valueOf(2).equals(m.get("version"))) {
          throw new Refused(name + ": not a version 2 link manifest");
        }
        if (!Abi.RTS_ABI.equals(m.get("rts_abi"))) {
          throw new Refused(name + ": built for RTS ABI " + m.get("rts_abi") + ", this runtime is " + Abi.RTS_ABI);
        }
        String module = Json.str(m.get("module"), "module");
        // FE-08: a second manifest for the same module silently overwrote the first.
        if (manifests.containsKey(module)) {
          throw new Refused(name + ": duplicate manifest for module " + module);
        }
        manifests.put(module, m);
      }
    }
    this.loader = new Loader(classes);
    for (Map.Entry<String, Map<String, Object>> e : manifests.entrySet()) {
      for (Object b : Json.arr(e.getValue().get("bindings"), "bindings")) {
        Map<String, Object> bm = Json.obj(b, "binding");
        Object idRaw = bm.get("id");
        // N3: missing id must be Refused, not IllegalArgumentException from Json.render(null).
        if (idRaw == null) {
          throw new Refused("binding in module " + e.getKey() + " is missing id");
        }
        Map<String, Object> idObj = Json.obj(idRaw, "id");
        // N1: binding identity module must match the declaring manifest.
        // H0: GHC's root-main binder (:Main.main) is inserted into the main
        // module, so its identity module is :Main while the manifest module is
        // Main (or whatever -main-is names). Same exception as validator V3.2.
        if (!e.getKey().equals(idObj.get("module")) && !rootMain(e.getValue(), idObj)) {
          throw new Refused("binding " + pretty(idRaw) + " is declared in module " + e.getKey()
              + " but names module " + idObj.get("module"));
        }
        String bk = key(idRaw);
        // FE-08: duplicate binding entries silently overwrote.
        if (bindings.containsKey(bk)) {
          throw new Refused("duplicate binding " + pretty(idRaw));
        }
        bindings.put(bk, new Binding(e.getKey(), bm));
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
      // Identity module, not only the manifest module. A Hello document holds
      // both Main.main and :Main.main; the launcher asks for Main.main.
      if (e.getValue().module().equals(module)
          && module.equals(id.get("module"))
          && name.equals(id.get("name"))
          && !id.containsKey("ord")) {
        if (entry != null) {
          throw new Refused("ambiguous entry " + module + "." + name);
        }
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
    Code entryCode = instance(module);
    fillCafs();
    checkFormalArity();
    return entryCode.info(Json.num(e.get("label"), "label"));
  }

  /**
   * R-7 (ADR 0018 §1): cross-check every reachable function binding's
   * {@link Info#formalArity} against its manifest {@code arity}. The entry
   * check and the import check already compare manifest arities; this pass
   * guards the cross-module path against a skewed count by tying the defining
   * module's {@link Info} to the same manifest number (transitively covering
   * imports).
   */
  private void checkFormalArity() throws Refused, Json.Refused {
    for (String k : reachable) {
      Binding b = bindings.get(k);
      if (b == null) {
        continue;
      }
      Map<String, Object> e = b.entry();
      if (!"function".equals(e.get("kind"))) {
        continue;
      }
      Code code = instances.get(b.module());
      if (code == null) {
        continue;
      }
      int label = Json.num(e.get("label"), "label");
      Info info;
      try {
        info = code.info(label);
      } catch (RuntimeException ex) {
        throw new Refused("binding " + pretty(e.get("id")) + " has no Info at label " + label);
      }
      if (info == null) {
        // VSF-3: no silent skip. Production codegen always materialises a
        // FUNCTION Info, and test stubs must do the same.
        throw new Refused("binding " + pretty(e.get("id")) + " has no Info at label " + label);
      }
      if (info.kind != Abi.FUNCTION) {
        throw new Refused("binding " + pretty(e.get("id")) + " is a manifest function but not a FUNCTION Info");
      }
      int manifestArity = Json.num(e.get("arity"), "arity");
      if (info.formalArity != manifestArity) {
        throw new Refused("binding " + pretty(e.get("id")) + " has formal arity " + info.formalArity
            + " but manifest arity " + manifestArity);
      }
    }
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

  /**
   * Check {@code module} and every module it needs; construct nothing.
   *
   * <p>Walks the import graph with an explicit stack so a long import chain
   * cannot overflow the host Java stack (RC-10).
   */
  private void plan(String start) throws Refused, Loader.Rejected, Json.Refused {
    Deque<ModuleFrame> stack = new ArrayDeque<>();
    stack.push(new ModuleFrame(start));
    while (!stack.isEmpty()) {
      ModuleFrame frame = stack.peek();
      String module = frame.module;
      if (plans.containsKey(module)) {
        stack.pop();
        continue;
      }
      if (frame.phase == 0) {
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
          // N3: missing import fields are Refused, not NPE.
          Object imArity = im.get("arity");
          Object imArgs = im.get("arg_reps");
          if (imArity == null || imArgs == null) {
            throw new Refused(module + " import " + pretty(im.get("id")) + " is missing arity or arg_reps");
          }
          if (!imArity.equals(target.entry().get("arity")) || !imArgs.equals(target.entry().get("arg_reps"))) {
            throw new Refused(module + " imports " + pretty(im.get("id")) + " with arity " + imArity + " and representations "
                + imArgs + ", but it has arity " + target.entry().get("arity") + " and representations " + target.entry().get("arg_reps"));
          }
          // C8: result reps must agree (tampered JARs from separate builds).
          Object imResult = im.get("result_reps");
          Object targetResult = target.entry().get("result_reps");
          if (!java.util.Objects.equals(imResult, targetResult)) {
            throw new Refused(module + " imports " + pretty(im.get("id")) + " with result representations "
                + imResult + ", but it returns " + targetResult);
          }
          importModules[j] = target.module();
          importLabels[j] = Json.num(target.entry().get("label"), "label");
        }
        List<Object> st = Json.arr(m.get("statics"), "statics");
        Object[] statics = new Object[st.size()];
        List<CafFill> cafFills = new ArrayList<>();
        for (int k = 0; k < statics.length; k++) {
          Map<String, Object> sm = Json.obj(st.get(k), "static");
          String sk = key(sm.get("id"));
          String kind = Json.str(sm.get("kind"), "kind");
          if (kind.equals("caf")) {
            CafFill fill = cafFill(module, k, sk);
            if (fill != null) {
              cafFills.add(fill);
            }
          }
          statics[k] = staticValue(sk, kind);
        }
        List<Object> cs = Json.arr(m.get("constructors"), "constructors");
        Info[] cons = new Info[cs.size()];
        for (int c = 0; c < cons.length; c++) {
          cons[c] = constructors.get(key(Json.obj(cs.get(c), "constructor").get("id")));
        }
        String unit = Json.str(m.get("unit"), "unit");
        String className = Json.str(m.get("class"), "class");
        String modulePrefix = modulePrefix(unit, module);
        if (!className.equals(modulePrefix) && !className.startsWith(modulePrefix + "$")) {
          throw new Refused(module + ": class " + className + " is outside unit/module namespace " + modulePrefix);
        }
        loader.verify(className, modulePrefix);
        frame.importModules = importModules;
        frame.cafFills = cafFills;
        frame.importLabels = importLabels;
        frame.statics = statics;
        frame.constructors = cons;
        frame.className = className;
        frame.modulePrefix = modulePrefix;
        frame.phase = 1;
        for (int j = importModules.length - 1; j >= 0; j--) {
          String dep = importModules[j];
          if (dep != null && !plans.containsKey(dep)) {
            stack.push(new ModuleFrame(dep));
          }
        }
        // A reachable foreign CAF needs its owner's instance, like an import.
        for (int j = cafFills.size() - 1; j >= 0; j--) {
          String dep = cafFills.get(j).module();
          if (!plans.containsKey(dep)) {
            stack.push(new ModuleFrame(dep));
          }
        }
      } else {
        planning.remove(module);
        plans.put(module,
            new Plan(frame.className, frame.modulePrefix, frame.importModules, frame.importLabels, frame.statics, frame.constructors,
                List.copyOf(frame.cafFills)));
        stack.pop();
      }
    }
  }

  /**
   * Define and construct a planned module and the modules it imports.
   *
   * <p>Like {@link #plan}, uses an explicit stack over the import graph (RC-10).
   */
  private Code instance(String start) throws Loader.Rejected {
    Deque<ModuleFrame> stack = new ArrayDeque<>();
    stack.push(new ModuleFrame(start));
    while (!stack.isEmpty()) {
      ModuleFrame frame = stack.peek();
      String module = frame.module;
      Code done = instances.get(module);
      if (done != null) {
        stack.pop();
        continue;
      }
      Plan p = plans.get(module);
      if (frame.phase == 0) {
        frame.phase = 1;
        String[] deps = p.importModules();
        for (int j = deps.length - 1; j >= 0; j--) {
          String dep = deps[j];
          if (dep != null && !instances.containsKey(dep)) {
            stack.push(new ModuleFrame(dep));
          }
        }
        // A reachable foreign CAF needs its owner's instance, like an
        // import. Construction order no longer matters for the fill:
        // fillCafs runs after every instance exists.
        for (CafFill f : p.cafFills()) {
          if (!instances.containsKey(f.module())) {
            stack.push(new ModuleFrame(f.module()));
          }
        }
      } else {
        Info[] imports = new Info[p.importModules().length];
        for (int j = 0; j < imports.length; j++) {
          if (p.importModules()[j] != null) {
            imports[j] = instances.get(p.importModules()[j]).info(p.importLabels()[j]);
          }
        }
        Class<?> cls = loader.load(p.className(), p.modulePrefix());
        Code code;
        try {
          code = (Code) cls.getConstructor(Info[].class, Object[].class, Info[].class).newInstance(imports, p.statics(), p.constructors());
        } catch (ReflectiveOperationException e) {
          throw new Loader.Rejected(p.className() + ": cannot be instantiated: " + e);
        }
        instances.put(module, code);
        stack.pop();
      }
    }
    return instances.get(start);
  }

  /**
   * Fill every reachable cross-module CAF slot in one pass, after all instances exist (XS-OD-1). Modules are visited
   * in sorted order so the fill order is deterministic. A slot resolves to the defining module's registry cell,
   * shared by identity with the owner's own slot: the same defining key the owner's constructor registers
   * (INV-RTS-003). Like the per-importer fill before it, this runs on the linking thread inside {@link #link}, before
   * any {@code Fiber} exists.
   */
  private void fillCafs() {
    List<String> modules = new ArrayList<>(plans.keySet());
    modules.sort(null);
    for (String module : modules) {
      Plan p = plans.get(module);
      for (CafFill f : p.cafFills()) {
        Code owner = instances.get(f.module());
        Object cell =
            CafRegistry.RUNTIME.putIfAbsent(f.module() + "." + f.key(), new Thunk(owner.info(f.label())));
        p.statics()[f.index()] = cell;
      }
    }
  }

  /**
   * A deferred fill for a reachable cross-module CAF static, or null when the slot needs no linker fill: an own CAF,
   * filled by the module's own constructor, or an unreached CAF, which stays unresolved.
   */
  private CafFill cafFill(String module, int index, String sk) throws Refused, Json.Refused {
    if (!reachable.contains(sk)) {
      return null;
    }
    Binding target = bindings.get(sk);
    if (target == null) {
      throw new Refused("missing identity " + prettyKey(sk));
    }
    Object kind = target.entry().get("kind");
    if ("refused".equals(kind)) {
      throw new Refused(
          "reachable binding " + pretty(target.entry().get("id")) + " is refused: " + target.entry().get("refusal"));
    }
    if (!"caf".equals(kind)) {
      throw new Refused("static " + prettyKey(sk) + " is declared a CAF but " + target.module() + " binds it as " + kind);
    }
    if (target.module().equals(module)) {
      return null;
    }
    return new CafFill(index, target.module(), sk, Json.num(target.entry().get("label"), "label"));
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
      // Null here; the cell arrives later. An own CAF is filled by Code.<init>
      // from the module's infos; a reachable foreign CAF is filled by
      // fillCafs() from the owner's registered cell after all instances
      // exist. Not a constructor cycle.
      return null;
    }
    if (kind.equals("addr")) {
      if (!reachable.contains(k)) {
        return null;
      }
      return addrValue(k);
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
      String repName = Json.str(f.reps.get(f.next), "rep");
      boolean ref = repCode(repName) == Abi.REP_REF;
      if (am.containsKey("word")) {
        // C1: a word in a reference field was accepted and shifted ConN lanes.
        if (ref) {
          throw new Refused("static " + prettyKey(f.key) + " puts a word in a reference field");
        }
        long word = parseWord(Json.str(am.get("word"), "word"));
        // N2: sub-word reps must be in range (word8 "300" was accepted).
        checkWordRange(word, repName, f.key);
        f.words.add(word);
      } else {
        String ak = key(am.get("static"));
        Object v = null;
        String argKind = Json.str(am.get("kind"), "kind");
        if (argKind.equals("constructor")) {
          v = nullaryValue(ak);
        } else if (argKind.equals("addr")) {
          v = addrValue(ak);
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
    if (b == null) {
      throw new Refused("missing identity " + prettyKey(k));
    }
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
    Info info = constructors.get(conKey);
    List<Object> reps = constructorReps.get(conKey);
    if (info == null || reps == null) {
      throw new Refused("static " + prettyKey(k) + " names unknown constructor " + prettyKey(conKey));
    }
    List<Object> args = Json.arr(def.get("args"), "args");
    // C1: args length must match field_reps (undersized linked; oversized threw unchecked).
    if (args.size() != reps.size()) {
      throw new Refused("static " + prettyKey(k) + " has " + args.size() + " args for " + reps.size() + " fields");
    }
    return new StaticFrame(k, info, reps, args);
  }

  /**
   * Representation code for a manifest field; unknown names are a typed refusal
   * (RC-9), not {@link IllegalArgumentException}.
   */
  static byte repCode(String rep) throws Refused {
    return switch (rep) {
      case "lifted", "unlifted", "boxed", "addr" -> Abi.REP_REF;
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
      default -> throw new Refused("representation " + rep);
    };
  }

  /**
   * GHC root-main identity in a home-unit {@code main} document (spec V3.2).
   */
  private static boolean rootMain(Map<String, Object> manifest, Map<String, Object> id) {
    return "main".equals(manifest.get("unit"))
        && "main".equals(id.get("unit"))
        && ":Main".equals(id.get("module"))
        && "main".equals(id.get("name"))
        && "v".equals(id.get("ns"))
        && !id.containsKey("ord");
  }

  /** Static Addr# bytes recorded on an {@code addr} binding. */
  private Object addrValue(String k) throws Refused, Json.Refused {
    Object done = staticValues.get(k);
    if (done != null) {
      return done;
    }
    if (!reachable.contains(k)) {
      throw new Refused("static address " + prettyKey(k) + " is not reachable");
    }
    Binding b = bindings.get(k);
    if (b == null || !"addr".equals(b.entry().get("kind"))) {
      throw new Refused("static address " + prettyKey(k) + " is not an addr binding");
    }
    Object raw = b.entry().get("bytes");
    if (!(raw instanceof String hex)) {
      throw new Refused("static address " + prettyKey(k) + " has no bytes");
    }
    byte[] bytes;
    if ((hex.length() & 1) != 0 || !hex.equals(hex.toLowerCase(java.util.Locale.ROOT))) {
      throw new Refused("static address " + prettyKey(k) + " has bytes that are not even-length lowercase hex");
    }
    try {
      bytes = HexFormat.of().parseHex(hex);
    } catch (IllegalArgumentException ex) {
      throw new Refused("static address " + prettyKey(k) + " has bytes that are not even-length lowercase hex");
    }
    Addr value = Addr.staticBytes(bytes);
    staticValues.put(k, value);
    return value;
  }

  private static long parseWord(String text) throws Refused {
    try {
      return Long.parseLong(text);
    } catch (NumberFormatException e) {
      throw new Refused("word " + text);
    }
  }

  /** N2: refuse a static word literal outside the named sub-word representation. */
  private static void checkWordRange(long word, String rep, String staticKey) throws Refused {
    boolean ok = switch (rep) {
      case "word8" -> word >= 0 && word <= 0xffL;
      case "word16" -> word >= 0 && word <= 0xffffL;
      case "word32" -> word >= 0 && word <= 0xffffffffL;
      case "int8" -> word >= Byte.MIN_VALUE && word <= Byte.MAX_VALUE;
      case "int16" -> word >= Short.MIN_VALUE && word <= Short.MAX_VALUE;
      case "int32" -> word >= Integer.MIN_VALUE && word <= Integer.MAX_VALUE;
      case "float" -> word >= 0 && word <= 0xffffffffL;
      default -> true; // int/int64/word/word64/double: full signed long from parseWord
    };
    if (!ok) {
      throw new Refused("static " + prettyKey(staticKey) + " word " + word + " is out of range for " + rep);
    }
  }

  /** Internal class prefix for unit/module, matching the compiler's {@code classNameOf}. */
  static String modulePrefix(String unit, String module) {
    return "hs/" + unit + "/" + module.replace('.', '/');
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
