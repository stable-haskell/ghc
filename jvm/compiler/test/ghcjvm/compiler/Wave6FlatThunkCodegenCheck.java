// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 6 ({@code WT-W6-CODEGEN-FLAT-THUNKS}) flat-thunk codegen check: a
 * let-bound saturated constructor body allocates its value cell directly
 * (W8-3 Cause A: one {@code new Con$R1/R2/W1/W1R1/...}, closed thunks as a
 * single static constructor value), recursive groups knot-tie through
 * {@code setEnvRef1/setEnvWord1/...} specialized fills, with no array
 * payload, no general {@code setEnv} on the small shapes, and no
 * {@code Thunk.ofN} factory on the direct-allocated shapes.
 */
public final class Wave6FlatThunkCodegenCheck {
  private Wave6FlatThunkCodegenCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      thunkSetEnvShapes();
      thunkSpecializedSetters();
      thunkEnterRegisters();
      thunkPublishClears();
      thunkPostEntryRefuses();
      thunkNullNormalizes();
      thunkOverwriteClears();
      flatNonRecursive("FlatT00", List.of(), List.of(), "of0");
      flatNonRecursive("FlatT01", List.of("r1"), List.of(), "ofRef1");
      flatNonRecursive("FlatT02", List.of("r1", "r2"), List.of(), "ofRef2");
      flatNonRecursive("FlatT10", List.of(), List.of("w1"), "ofWord1");
      flatNonRecursive("FlatT11", List.of("r1"), List.of("w1"), "ofWord1Ref1");
      flatRecursive();
      flatEscapingMutual();
      flatLarge();
    } catch (Exception e) {
      FAILURES.add("unexpected exception: " + e);
    }
    if (FAILURES.isEmpty()) {
      System.out.println(
          "WAVE6-FLAT-THUNK-CODEGEN-CHECK: PASS (" + checks + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE6-FLAT-THUNK-CODEGEN-CHECK: FAILURES=" + FAILURES.size());
      for (String f : FAILURES) {
        System.out.println("FAIL " + f);
      }
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    } else {
      System.out.println("ok " + name);
    }
  }

  // ---------------------------------------------------------- RTS-level legs

  private static final class Probe extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static Info probeInfo() {
    return Info.thunk(new Probe(), 0, "<flat-probe>");
  }

  private static void thunkSetEnvShapes() {
    Info info = probeInfo();
    Object a = new Object();
    Object b = new Object();

    Thunk e = new Thunk(info);
    e.setEnv(new long[0], new Object[0]);
    check("setenv.empty", e.wordCount() == 0 && e.refCount() == 0
        && e.words().length == 0 && e.refs().length == 0, "not empty");

    Thunk r1 = new Thunk(info);
    r1.setEnv(new long[0], new Object[] {a});
    check("setenv.r1", r1.wordCount() == 0 && r1.refCount() == 1
        && r1.refAt(0) == a && r1.refs().length == 1 && r1.refs()[0] == a,
        "w=" + r1.wordCount() + " r=" + r1.refCount());

    Thunk r2 = new Thunk(info);
    r2.setEnv(new long[0], new Object[] {a, b});
    check("setenv.r2", r2.wordCount() == 0 && r2.refCount() == 2
        && r2.refAt(0) == a && r2.refAt(1) == b, "bad r2");

    Thunk w1 = new Thunk(info);
    w1.setEnv(new long[] {7L}, new Object[0]);
    check("setenv.w1", w1.wordCount() == 1 && w1.refCount() == 0
        && w1.wordAt(0) == 7L && w1.words().length == 1 && w1.words()[0] == 7L,
        "bad w1");

    Thunk w1r1 = new Thunk(info);
    w1r1.setEnv(new long[] {7L}, new Object[] {a});
    check("setenv.w1r1", w1r1.wordCount() == 1 && w1r1.refCount() == 1
        && w1r1.wordAt(0) == 7L && w1r1.refAt(0) == a, "bad w1r1");

    Thunk arr1 = new Thunk(info);
    arr1.setEnv(new long[] {1L, 2L}, new Object[0]);
    check("setenv.array-20", arr1.wordCount() == 2 && arr1.refCount() == 0
        && arr1.wordAt(0) == 1L && arr1.wordAt(1) == 2L, "bad (2,0)");

    Thunk arr2 = new Thunk(info);
    arr2.setEnv(new long[0], new Object[] {a, b, a});
    check("setenv.array-03", arr2.wordCount() == 0 && arr2.refCount() == 3
        && arr2.refAt(2) == a, "bad (0,3)");

    Thunk arr3 = new Thunk(info);
    arr3.setEnv(new long[] {9L}, new Object[] {a, b});
    check("setenv.array-12", arr3.wordCount() == 1 && arr3.refCount() == 2
        && arr3.wordAt(0) == 9L && arr3.refAt(1) == b, "bad (1,2)");
  }

  private static void thunkSpecializedSetters() {
    Info info = probeInfo();
    Object a = new Object();
    Object b = new Object();

    Thunk r1 = new Thunk(info);
    r1.setEnvRef1(a);
    check("setter.ref1", r1.wordCount() == 0 && r1.refCount() == 1
        && r1.refAt(0) == a && r1.words().length == 0
        && r1.refs().length == 1 && r1.refs()[0] == a, "bad setEnvRef1");

    Thunk r2 = new Thunk(info);
    r2.setEnvRef2(a, b);
    check("setter.ref2", r2.wordCount() == 0 && r2.refCount() == 2
        && r2.refAt(0) == a && r2.refAt(1) == b, "bad setEnvRef2");

    Thunk w1 = new Thunk(info);
    w1.setEnvWord1(11L);
    check("setter.word1", w1.wordCount() == 1 && w1.refCount() == 0
        && w1.wordAt(0) == 11L && w1.refs().length == 0
        && w1.words().length == 1 && w1.words()[0] == 11L, "bad setEnvWord1");

    Thunk w1r1 = new Thunk(info);
    w1r1.setEnvWord1Ref1(13L, a);
    check("setter.word1ref1", w1r1.wordCount() == 1 && w1r1.refCount() == 1
        && w1r1.wordAt(0) == 13L && w1r1.refAt(0) == a, "bad setEnvWord1Ref1");

    // Populated-then-overwritten scalar lanes are cleared.
    Thunk over = new Thunk(info);
    over.setEnvWord1Ref1(5L, a);
    over.setEnvRef2(a, b);
    check("setter.overwrite", over.wordCount() == 0 && over.refCount() == 2
        && over.refAt(0) == a && over.refAt(1) == b, "stale w0 survived");
    boolean wordGone = false;
    try {
      over.wordAt(0);
    } catch (IndexOutOfBoundsException expected) {
      wordGone = true;
    }
    check("setter.overwrite-word-gone", wordGone, "wordAt(0) survived setEnvRef2");
  }

  private static Fiber freshFiber() {
    return new Fiber(1000, 1 << 20, true);
  }

  private static void thunkEnterRegisters() {
    Info info = probeInfo();
    Object a = new Object();
    Object b = new Object();

    Thunk e = Thunk.of0(info);
    check("enter.empty-status", e.enter(freshFiber()) == Abi.CONTINUE, "status");
    Fiber f0 = freshFiber();
    Thunk e0 = Thunk.of0(info);
    e0.enter(f0);
    check("enter.empty-lanes", f0.r[0] == null, "r0=" + f0.r[0]);

    Thunk r1 = Thunk.ofRef1(info, a);
    Fiber f1 = freshFiber();
    check("enter.r1-status", r1.enter(f1) == Abi.CONTINUE, "status");
    check("enter.r1-lanes", f1.r[0] == a, "r0 mismatch");

    Thunk r2 = Thunk.ofRef2(info, a, b);
    Fiber f2 = freshFiber();
    r2.enter(f2);
    check("enter.r2-lanes", f2.r[0] == a && f2.r[1] == b, "lanes mismatch");

    Thunk w1 = Thunk.ofWord1(info, 7L);
    Fiber f3 = freshFiber();
    w1.enter(f3);
    check("enter.w1-lanes", f3.w[0] == 7L && f3.r[0] == null,
        "w0=" + f3.w[0]);

    Thunk w1r1 = Thunk.ofWord1Ref1(info, 9L, a);
    Fiber f4 = freshFiber();
    w1r1.enter(f4);
    check("enter.w1r1-lanes", f4.w[0] == 9L && f4.r[0] == a,
        "w0=" + f4.w[0]);

    // Setter-filled carriers load the same registers.
    Thunk s1 = new Thunk(info);
    s1.setEnvRef2(a, b);
    Fiber f5 = freshFiber();
    s1.enter(f5);
    check("enter.setter-r2", f5.r[0] == a && f5.r[1] == b, "setter r2 lanes");

    Thunk s2 = new Thunk(info);
    s2.setEnvWord1Ref1(3L, a);
    Fiber f6 = freshFiber();
    s2.enter(f6);
    check("enter.setter-w1r1", f6.w[0] == 3L && f6.r[0] == a, "setter w1r1 lanes");

    Thunk s3 = new Thunk(info);
    s3.setEnv(new long[] {4L}, new Object[] {a});
    Fiber f7 = freshFiber();
    s3.enter(f7);
    check("enter.setenv-w1r1", f7.w[0] == 4L && f7.r[0] == a, "setEnv w1r1 lanes");
  }

  private static void thunkPublishClears() {
    Info info = probeInfo();
    Object a = new Object();
    Thunk t = Thunk.ofWord1Ref1(info, 7L, a);
    t.publish(new Object());
    check("publish.clears", t.wordCount() == 0 && t.refCount() == 0
        && t.words().length == 0 && t.refs().length == 0, "env retained");
    boolean refGone = false;
    try {
      t.refAt(0);
    } catch (IndexOutOfBoundsException expected) {
      refGone = true;
    }
    check("publish.ref-gone", refGone, "refAt(0) survived publish");
    boolean wordGone = false;
    try {
      t.wordAt(0);
    } catch (IndexOutOfBoundsException expected) {
      wordGone = true;
    }
    check("publish.word-gone", wordGone, "wordAt(0) survived publish");

    Thunk u = Thunk.ofRef2(info, a, a);
    u.publishRaise(new HsException(HsException.USER, "boom"));
    check("publishRaise.clears", u.wordCount() == 0 && u.refCount() == 0
        && u.words().length == 0 && u.refs().length == 0, "env retained");
  }

  private interface EnvFill {
    void fill(Thunk t);
  }

  private static void thunkPostEntryRefuses() {
    Info info = probeInfo();
    Object a = new Object();
    Object b = new Object();
    List<Map.Entry<String, EnvFill>> fills = List.of(
        Map.entry("setEnv", t -> t.setEnv(new long[0], new Object[] {a})),
        Map.entry("setEnvRef1", t -> t.setEnvRef1(a)),
        Map.entry("setEnvRef2", t -> t.setEnvRef2(a, b)),
        Map.entry("setEnvWord1", t -> t.setEnvWord1(1L)),
        Map.entry("setEnvWord1Ref1", t -> t.setEnvWord1Ref1(1L, a)));
    for (Map.Entry<String, EnvFill> fill : fills) {
      Thunk indir = Thunk.of0(info);
      indir.publish(new Object());
      try {
        fill.getValue().fill(indir);
        check("post-indirection." + fill.getKey(), false, "no throw");
      } catch (IllegalStateException expected) {
        check("post-indirection." + fill.getKey(), true, "");
      }
      Thunk blackholed = Thunk.of0(info);
      int status = blackholed.enter(freshFiber());
      check("post-blackhole." + fill.getKey() + "-entered", status == Abi.CONTINUE,
          "status=" + status);
      try {
        fill.getValue().fill(blackholed);
        check("post-blackhole." + fill.getKey(), false, "no throw");
      } catch (IllegalStateException expected) {
        check("post-blackhole." + fill.getKey(), true, "");
      }
    }
  }

  private static void thunkNullNormalizes() {
    Info info = probeInfo();
    Object x = new Object();

    Thunk e = new Thunk(info);
    e.setEnv(null, null);
    check("null.empty", e.wordCount() == 0 && e.refCount() == 0
        && e.words().length == 0 && e.refs().length == 0, "not empty");

    Thunk r1 = new Thunk(info);
    r1.setEnv(null, new Object[] {x});
    check("null.r1", r1.wordCount() == 0 && r1.refCount() == 1
        && r1.refAt(0) == x && r1.words().length == 0
        && r1.refs().length == 1 && r1.refs()[0] == x, "bad ENV_R1");

    Thunk w1 = new Thunk(info);
    w1.setEnv(new long[] {42L}, null);
    check("null.w1", w1.wordCount() == 1 && w1.refCount() == 0
        && w1.wordAt(0) == 42L && w1.refs().length == 0
        && w1.words().length == 1 && w1.words()[0] == 42L, "bad ENV_W1");
  }

  private static void thunkOverwriteClears() {
    Info info = probeInfo();
    Object a = new Object();
    Thunk t = new Thunk(info);
    t.setEnvWord1(77L);
    t.setEnvRef1(a);
    check("overwrite.cleared", t.wordCount() == 0 && t.refCount() == 1
        && t.refAt(0) == a, "stale w0");
    boolean wordGone = false;
    try {
      t.wordAt(0);
    } catch (IndexOutOfBoundsException expected) {
      wordGone = true;
    }
    check("overwrite.word-gone", wordGone, "wordAt(0) survived");
  }

  // -------------------------------------------------------- codegen helpers

  private static Map<String, Object> lid(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> gid(String module, String entity, String ns,
      String name) {
    return Map.of("entity", entity, "unit", "main", "module", module, "ns", ns,
        "name", name);
  }

  private static Map<String, Object> var(String name) {
    return Map.of("var", lid(name));
  }

  private static Map<String, Object> litInt(String value) {
    return Map.of("e", "lit", "lit", Map.of("l", "number", "type", "int", "value", value));
  }

  private static Map<String, Object> primop(String name, List<?> args,
      List<String> results) {
    return Map.of("e", "op", "op", Map.of("k", "primop", "name", name), "args", args,
        "result_reps", results);
  }

  private static Map<String, Object> app(Object fun, List<?> args) {
    return Map.of("e", "app", "fun", fun, "args", args);
  }

  private static Map<String, Object> kone(String module, String name, List<?> args) {
    return Map.of("e", "con", "con", gid(module, "constructor", "d", name), "args", args,
        "arg_reps", List.of());
  }

  private static Map<String, Object> polyCase(Object scrut, String binder, Object rhs) {
    return Map.of("e", "case", "scrut", scrut,
        "binder", Map.of("id", lid(binder), "reps", List.of("lifted")),
        "alt_type", Map.of("t", "poly"), "alts",
        List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(), "rhs", rhs)));
  }

  private static Map<String, Object> formal(String name, List<String> reps) {
    return Map.of("id", lid(name), "reps", reps);
  }

  private static Map<String, Object> closure(String update, List<?> formals, Object body,
      List<String> results) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", update);
    rhs.put("ccs", "dont-care");
    rhs.put("args", formals);
    rhs.put("free", List.of());
    rhs.put("body", body);
    rhs.put("type_reps", results);
    return rhs;
  }

  /**
   * A let-bound thunk closure. {@code freeNames} must list every outer local
   * the body references (entry formals and, for {@code rec} groups, group
   * siblings): JstgVerify Rule 3 requires all non-top-level captures in
   * {@code free} (top-level closures keep {@code free} empty via
   * {@link #topBind}).
   */
  private static Map<String, Object> thunkBind(String name, Object body, List<String> freeNames) {
    Map<String, Object> rhs = closure("updatable", List.of(), body, List.of("lifted"));
    rhs.put("free", freeNames.stream().map(Wave6FlatThunkCodegenCheck::lid).toList());
    return Map.of("binder", Map.of("id", lid(name), "reps", List.of("lifted")), "rhs", rhs);
  }

  private static Map<String, Object> topBind(String module, String name, List<?> formals,
      Object body, List<String> results) {
    return Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder",
            Map.of("id", gid(module, "binding", "v", name), "reps", List.of("lifted"),
                "exported", true),
            "rhs", closure("reentrant", formals, body, results))));
  }

  private static Map<String, Object> constructor(String module, String name,
      List<String> fields) {
    Map<String, Object> con = new LinkedHashMap<>();
    con.put("id", gid(module, "constructor", "d", name));
    con.put("tycon", gid(module, "tycon", "t", name + "Type"));
    con.put("tag", 1);
    con.put("rep_arity", fields.size());
    con.put("field_reps", fields);
    return con;
  }

  private static Map<String, Object> document(String module, List<Object> bindings,
      List<Object> constructors) {
    List<Object> tycons = new ArrayList<>();
    for (Object c : constructors) {
      @SuppressWarnings("unchecked")
      Map<String, Object> con = (Map<String, Object>) c;
      tycons.add(Map.of("id", con.get("tycon"), "constructors",
          List.of(Map.of("id", con.get("id"), "tag", 1))));
    }
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "flat-thunk-check")),
        Map.entry("profile",
            Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
                "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface",
            Map.of("hash", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", constructors), Map.entry("tycons", tycons),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, String module,
      Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static byte[] classBytes(Map<String, byte[]> files, String module) {
    String prefix = "hs/main/" + module;
    byte[] bytes = files.get(prefix + ".class");
    if (bytes == null) {
      bytes = files.get(prefix);
    }
    if (bytes == null) {
      throw new IllegalStateException("no class bytes for " + module + ": " + files.keySet());
    }
    return bytes;
  }

  private static Map<String, byte[]> classesOnly(Map<String, byte[]> files) {
    Map<String, byte[]> out = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        out.put(e.getKey().substring(0, e.getKey().length() - ".class".length()),
            e.getValue());
      }
    }
    return out;
  }

  private record ThunkCalls(boolean hasNew, boolean hasInit, List<String> factories,
      List<String> fills, int arrayNews, List<String> conAllocs) {}

  /** Counts manifest {@code statics} rows of kind {@code constructor} for the module. */
  @SuppressWarnings("unchecked")
  private static int countStaticConstructors(Map<String, byte[]> files, String module) {
    try {
      Object parsed = Json.parse(files.get("hs/main/" + module + ".link.json"));
      if (!(parsed instanceof Map<?, ?> manifest)) {
        return -1;
      }
      Object statics = manifest.get("statics");
      if (!(statics instanceof List<?> rows)) {
        return -1;
      }
      int n = 0;
      for (Object row : rows) {
        if (row instanceof Map<?, ?> entry && "constructor".equals(entry.get("kind"))) {
          n++;
        }
      }
      return n;
    } catch (Throwable t) {
      return -1;
    }
  }

  private static List<Instruction> instructions(MethodModel method) {
    List<Instruction> out = new ArrayList<>();
    method.code().ifPresent(code -> code.elementStream()
        .filter(Instruction.class::isInstance).map(Instruction.class::cast)
        .forEach(out::add));
    return out;
  }

  private static ThunkCalls thunkCalls(MethodModel method) {
    boolean hasNew = false;
    boolean hasInit = false;
    List<String> factories = new ArrayList<>();
    List<String> fills = new ArrayList<>();
    List<String> conAllocs = new ArrayList<>();
    int arrayNews = 0;
    for (Instruction ins : instructions(method)) {
      if (ins.opcode() == Opcode.NEW) {
        hasNew = true;
        if (ins instanceof NewObjectInstruction nw) {
          // Internal name: ghcjvm/rts/Con$R1 for Con subclasses.
          String internal = nw.className().asInternalName();
          if (internal.startsWith("ghcjvm/rts/Con$")) {
            conAllocs.add(internal.substring(internal.indexOf('$') + 1));
          }
        }
      }
      if (ins.opcode() == Opcode.NEWARRAY || ins.opcode() == Opcode.ANEWARRAY) {
        arrayNews++;
      }
      if (ins instanceof InvokeInstruction ii
          && "ghcjvm/rts/Thunk".equals(ii.method().owner().asInternalName())) {
        String name = ii.method().name().stringValue();
        if (ii.opcode() == Opcode.INVOKESTATIC
            && (name.equals("of0") || name.equals("ofRef1") || name.equals("ofRef2")
                || name.equals("ofWord1") || name.equals("ofWord1Ref1"))) {
          factories.add(name);
        }
        if (ii.opcode() == Opcode.INVOKESPECIAL && name.equals("<init>")) {
          hasInit = true;
        }
        if (ii.opcode() == Opcode.INVOKEVIRTUAL
            && (name.equals("setEnv") || name.equals("setEnvRef1") || name.equals("setEnvRef2")
                || name.equals("setEnvWord1") || name.equals("setEnvWord1Ref1"))) {
          fills.add(name);
        }
      }
    }
    return new ThunkCalls(hasNew, hasInit, List.copyOf(factories), List.copyOf(fills),
        arrayNews, List.copyOf(conAllocs));
  }

  private static Object runEntry(Info entry, Object[] refs, long[] words) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new IllegalStateException(
          "entry failed status=" + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  // ------------------------------------------------------------ codegen legs

  private static Object thunkBodyFor(String module, String factory, List<String> refs,
      List<String> words) {
    return switch (factory) {
      case "of0" -> kone(module, "Unit", List.of());
      case "ofRef1" -> kone(module, "Box1", List.of(var(refs.get(0))));
      case "ofRef2" -> kone(module, "Pair", List.of(var(refs.get(0)), var(refs.get(1))));
      case "ofWord1" -> kone(module, "BoxW", List.of(var(words.get(0))));
      case "ofWord1Ref1" ->
          kone(module, "BoxWR", List.of(var(words.get(0)), var(refs.get(0))));
      default -> throw new IllegalArgumentException(factory);
    };
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(Wave6FlatThunkCodegenCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void verifyClass(String tag, byte[] bytes) {
    ProbeLoader loader = new ProbeLoader();
    loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption
        .of(ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check(tag + ".verify", errors.isEmpty(), String.valueOf(errors));
  }

  private static List<Object> constructorsFor(String module, String factory) {
    List<Object> out = new ArrayList<>();
    switch (factory) {
      case "of0" -> out.add(constructor(module, "Unit", List.of()));
      case "ofRef1" -> out.add(constructor(module, "Box1", List.of("lifted")));
      case "ofRef2" -> out.add(constructor(module, "Pair", List.of("lifted", "lifted")));
      case "ofWord1" -> out.add(constructor(module, "BoxW", List.of("int")));
      case "ofWord1Ref1" ->
          out.add(constructor(module, "BoxWR", List.of("int", "lifted")));
      default -> { }
    }
    return out;
  }

  private static void flatNonRecursive(String module, List<String> refs, List<String> words,
      String factory) throws Exception {
    List<Object> formals = new ArrayList<>();
    List<String> argReps = new ArrayList<>();
    for (String r : refs) {
      formals.add(formal(r, List.of("lifted")));
      argReps.add("lifted");
    }
    for (String w : words) {
      formals.add(formal(w, List.of("int")));
      argReps.add("int");
    }
    formals.add(formal("s", List.of()));
    List<String> captured = new ArrayList<>(refs);
    captured.addAll(words);
    Object body = Map.of("e", "let", "rec", false, "binds",
        List.of(thunkBind("t", thunkBodyFor(module, factory, refs, words), captured)),
        "body", app(lid("t"), List.of()));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "entry", formals, body, List.of("lifted"))),
        constructorsFor(module, factory));

    Path work = Files.createTempDirectory("flat-" + module + "-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass(module, bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);

    List<String> conAllocs = new ArrayList<>();
    List<String> ofnCalls = new ArrayList<>();
    int arrayNews = 0;
    boolean strayInit = false;
    boolean strayFill = false;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      ThunkCalls calls = thunkCalls(m);
      conAllocs.addAll(calls.conAllocs());
      ofnCalls.addAll(calls.factories());
      // Class-lifecycle methods build link metadata, not thunk payloads:
      // <init> allocates the Info[]/Object[]/byte[]/long[] descriptor tables
      // (measured: 4 array news, zero Con allocs, zero fills), so only code
      // methods (entry, bN families) count toward the no-array-payload pin.
      // The name match is exact: any other method is still scanned.
      String name = m.methodName().stringValue();
      if (!name.equals("<init>") && !name.equals("<clinit>")) {
        arrayNews += calls.arrayNews();
      }
      if (calls.hasInit() && calls.factories().isEmpty() && !calls.fills().isEmpty()) {
        strayInit = true;
      }
      if (!calls.fills().isEmpty()) {
        strayFill = true;
      }
    }
    // W8-3 Cause A: a saturated constructor body allocates its value cell
    // directly (one NEW of the matching Con subclass, no Thunk.ofN call, no
    // fill, no arrays). A closed flat thunk (no captured refs/words) goes
    // further and becomes a single static constructor value with no
    // per-entry allocation at all; an open thunk must never be staticized.
    String wantCon = switch (factory) {
      case "of0" -> null;
      case "ofRef1" -> "R1";
      case "ofRef2" -> "R2";
      case "ofWord1" -> "W1";
      case "ofWord1Ref1" -> "W1R1";
      default -> throw new IllegalArgumentException(factory);
    };
    int staticCons = countStaticConstructors(files, module);
    if (wantCon == null) {
      check(module + ".one-static-thunk",
          conAllocs.isEmpty() && staticCons == 1, "news=" + conAllocs);
    } else {
      check(module + ".one-flat-alloc", conAllocs.equals(List.of(wantCon)),
          String.valueOf(conAllocs));
      check(module + ".no-static-thunk", staticCons == 0, "open thunk staticized");
    }
    check(module + ".no-ofn", ofnCalls.isEmpty(), String.valueOf(ofnCalls));
    check(module + ".no-arrays", arrayNews == 0, "arrays=" + arrayNews);
    check(module + ".no-new-thunk", !strayInit, "new Thunk emitted");
    check(module + ".no-setenv", !strayFill, "setEnv emitted");

    Info entry = new Linker(files).link(module, "entry", formals.size(), argReps,
        List.of("lifted"));
    Object o1 = new Object();
    Object o2 = new Object();
    Object[] refVals = refs.stream().map(r -> r.equals(refs.get(0)) ? o1 : o2).toArray();
    long[] wordVals = new long[words.size()];
    for (int i = 0; i < words.size(); i++) {
      wordVals[i] = 41L;
    }
    Object got = runEntry(entry, refVals, wordVals);
    switch (factory) {
      case "of0" -> check(module + ".eval",
          got instanceof Con c && c.refCount() == 0 && c.wordCount() == 0, String.valueOf(got));
      case "ofRef1" -> check(module + ".eval",
          got instanceof Con c && c.refCount() == 1 && c.ref(0) == o1,
          String.valueOf(got));
      case "ofRef2" -> check(module + ".eval",
          got instanceof Con c && c.refCount() == 2 && c.ref(0) == o1 && c.ref(1) == o2,
          String.valueOf(got));
      case "ofWord1" -> check(module + ".eval",
          got instanceof Con c && c.wordCount() == 1 && c.word(0) == 41L,
          String.valueOf(got));
      case "ofWord1Ref1" -> check(module + ".eval",
          got instanceof Con c && c.wordCount() == 1 && c.word(0) == 41L
              && c.refCount() == 1 && c.ref(0) == o1,
          String.valueOf(got));
      default -> throw new IllegalArgumentException(factory);
    }
  }

  private static void flatRecursive() throws Exception {
    String module = "FlatRec";
    List<Object> formals = List.of(formal("w", List.of("int")), formal("s", List.of()));
    Map<String, Object> papRhs =
        closure("reentrant", List.of(formal("y", List.of("int"))),
            polyCase(app(lid("z"), List.of()), "u3", kone(module, "BoxW", List.of(var("y")))),
            List.of("lifted"));
    papRhs.put("free", List.of(lid("z")));
    Map<String, Object> papBind = Map.of("binder",
        Map.of("id", lid("f"), "reps", List.of("lifted")), "rhs", papRhs);
    Object binds = List.of(thunkBind("z", kone(module, "Unit", List.of()), List.of()),
        thunkBind("o", app(lid("z"), List.of()), List.of("z")),
        thunkBind("p",
            polyCase(app(lid("z"), List.of()), "u1", app(lid("o"), List.of())), List.of("z", "o")),
        thunkBind("q", kone(module, "BoxW", List.of(var("w"))), List.of("w")),
        thunkBind("u",
            polyCase(app(lid("z"), List.of()), "u2",
                kone(module, "BoxW", List.of(var("w")))),
            List.of("z", "w")),
        papBind);
    Object body = Map.of("e", "let", "rec", true, "binds", binds,
        "body", polyCase(app(lid("z"), List.of()), "v1",
            polyCase(app(lid("o"), List.of()), "v2",
                polyCase(app(lid("p"), List.of()), "v3",
                    polyCase(app(lid("q"), List.of()), "v4",
                        polyCase(app(lid("u"), List.of()), "v5",
                            app(lid("f"), List.of(var("w")))))))));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "entry", formals, body, List.of("lifted"))),
        List.of(constructor(module, "Unit", List.of()),
            constructor(module, "BoxW", List.of("int"))));

    Path work = Files.createTempDirectory("flat-rec-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("rec", bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);

    int initMethods = 0;
    List<String> fills = new ArrayList<>();
    boolean anyFactory = false;
    boolean generalSetEnv = false;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      ThunkCalls calls = thunkCalls(m);
      if (calls.hasInit()) {
        initMethods++;
        fills.addAll(calls.fills());
      }
      if (!calls.factories().isEmpty()) {
        anyFactory = true;
      }
      if (calls.fills().contains("setEnv")) {
        generalSetEnv = true;
      }
    }
    check("rec.one-init-method", initMethods == 1, "methods=" + initMethods);
    // Case-of-known-static folds: z is a static Unit, so the scrutinee
    // vanishes — p collapses to a forwarder over o (one ref) and u to
    // BoxW(w) (one word); o keeps its single z capture and q its single w
    // capture. Verified per-binder by isolation variants (V-O/V-P/V-Q/V-U).
    // All specialized, none general, exact multiset (sorted, order-free).
    List<String> sortedFills = fills.stream().sorted().toList();
    check("rec.fills",
        sortedFills.equals(
            List.of("setEnvRef1", "setEnvRef1", "setEnvWord1", "setEnvWord1")),
        String.valueOf(fills));
    check("rec.no-general-setenv", !generalSetEnv, String.valueOf(fills));
    check("rec.no-factory", !anyFactory, "factory emitted");

    Info entry = new Linker(files).link(module, "entry", formals.size(), List.of("int"),
        List.of("lifted"));
    Object got = runEntry(entry, new Object[0], new long[] {5L});
    check("rec.eval",
        got instanceof Con c && c.wordCount() == 1 && c.word(0) == 5L && c.refCount() == 0,
        String.valueOf(got));
  }

  /**
   * True escaping mutual capture: {@code f} is a local {@code let rec}
   * function that escapes as a heap {@code Pap} (stored by value in sibling
   * thunk {@code t}'s constructor, an {@code OTHER} use that keeps {@code f}
   * out of {@link LocalFunctions}), while {@code f} captures {@code t} in its
   * {@code free} list and forces it. Both fills must appear: {@code
   * Pap.unsafeSharingEnv} for {@code f} and a {@code Thunk.setEnv*} fill for
   * {@code t}.
   */
  private static void flatEscapingMutual() throws Exception {
    String module = "FlatEsc";
    List<Object> formals = List.of(formal("w", List.of("int")), formal("s", List.of()));
    Map<String, Object> funRhs =
        closure("reentrant", List.of(formal("y", List.of("int"))),
            polyCase(app(lid("t"), List.of()), "u",
                kone(module, "BoxW", List.of(var("y")))),
            List.of("lifted"));
    funRhs.put("free", List.of(lid("t")));
    Map<String, Object> funBind = Map.of("binder",
        Map.of("id", lid("f"), "reps", List.of("lifted")), "rhs", funRhs);
    Object binds = List.of(funBind,
        thunkBind("t", kone(module, "Box1", List.of(var("f"))), List.of("f")));
    Object body = Map.of("e", "let", "rec", true, "binds", binds,
        "body", app(lid("f"), List.of(var("w"))));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "entry", formals, body, List.of("lifted"))),
        List.of(constructor(module, "BoxW", List.of("int")),
            constructor(module, "Box1", List.of("lifted"))));

    Path work = Files.createTempDirectory("flat-esc-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("esc", bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);

    boolean hasPapFill = false;
    List<String> fills = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction ins : instructions(m)) {
        if (ins instanceof InvokeInstruction ii
            && "ghcjvm/rts/Pap".equals(ii.method().owner().asInternalName())
            && "unsafeSharingEnv".equals(ii.method().name().stringValue())
            && ii.opcode() == Opcode.INVOKESTATIC) {
          hasPapFill = true;
        }
      }
      fills.addAll(thunkCalls(m).fills());
    }
    check("esc.pap-fill", hasPapFill, String.valueOf(fills));
    check("esc.thunk-fill", fills.stream().anyMatch(f ->
        f.equals("setEnvRef1") || f.equals("setEnvRef2") || f.equals("setEnvWord1")
            || f.equals("setEnvWord1Ref1") || f.equals("setEnv")),
        String.valueOf(fills));

    Info entry = new Linker(files).link(module, "entry", formals.size(), List.of("int"),
        List.of("lifted"));
    Object got = runEntry(entry, new Object[0], new long[] {5L});
    check("esc.eval",
        got instanceof Con c && c.wordCount() == 1 && c.word(0) == 5L && c.refCount() == 0,
        String.valueOf(got));
  }

  private static void flatLarge() throws Exception {
    String module = "FlatBig";
    List<Object> formals = List.of(formal("w1", List.of("int")),
        formal("w2", List.of("int")), formal("r1", List.of("lifted")),
        formal("r2", List.of("lifted")), formal("r3", List.of("lifted")),
        formal("s", List.of()));
    Object force = polyCase(app(lid("a"), List.of()), "u1",
        polyCase(app(lid("b"), List.of()), "u2", app(lid("c"), List.of())));
    Object body = Map.of("e", "let", "rec", false, "binds",
        List.of(thunkBind("a", kone(module, "Box2", List.of(var("w1"), var("w2"))),
            List.of("w1", "w2"))),
        "body", Map.of("e", "let", "rec", false, "binds",
            List.of(thunkBind("b",
                kone(module, "Box3", List.of(var("r1"), var("r2"), var("r3"))),
                List.of("r1", "r2", "r3"))),
            "body", Map.of("e", "let", "rec", false, "binds",
                List.of(thunkBind("c",
                    kone(module, "BoxM", List.of(var("w1"), var("r1"), var("r2"))),
                    List.of("w1", "r1", "r2"))),
                "body", force)));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "entry", formals, body, List.of("lifted"))),
        List.of(constructor(module, "Box2", List.of("int", "int")),
            constructor(module, "Box3", List.of("lifted", "lifted", "lifted")),
            constructor(module, "BoxM", List.of("int", "lifted", "lifted"))));

    Path work = Files.createTempDirectory("flat-big-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("big", bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);

    int general = 0;
    boolean specialized = false;
    boolean factory = false;
    List<String> bigAllocs = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      ThunkCalls calls = thunkCalls(m);
      for (String fill : calls.fills()) {
        if (fill.equals("setEnv")) {
          general++;
        } else {
          specialized = true;
        }
      }
      if (!calls.factories().isEmpty()) {
        factory = true;
      }
      bigAllocs.addAll(calls.conAllocs());
    }
    // W8-3 Cause A again: all three bodies are saturated constructor
    // applications, so each allocates its Con directly (Box2 as W2, Box3 as
    // R3, BoxM as W1R2) with no thunk allocation and no environment fill at
    // all. Capturing formals rules out statics.
    check("big.direct-allocs",
        bigAllocs.stream().sorted().toList().equals(List.of("R3", "W1R2", "W2")),
        String.valueOf(bigAllocs));
    check("big.general-setenv", general == 0, "general=" + general);
    check("big.no-specialized", !specialized, "specialized fill emitted");
    check("big.no-factory", !factory, "factory emitted");
    check("big.no-statics", countStaticConstructors(files, module) == 0,
        "capturing thunk staticized");

    Info entry = new Linker(files).link(module, "entry", formals.size(),
        List.of("int", "int", "lifted", "lifted", "lifted"), List.of("lifted"));
    Object o1 = new Object();
    Object o2 = new Object();
    Object o3 = new Object();
    Object got =
        runEntry(entry, new Object[] {o1, o2, o3}, new long[] {41L, 42L});
    check("big.eval",
        got instanceof Con c && c.wordCount() == 1 && c.word(0) == 41L && c.refCount() == 2
            && c.ref(0) == o1 && c.ref(1) == o2,
        String.valueOf(got));
  }
}
