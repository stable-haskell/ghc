// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * The 16 prefetch primops ({@code prefetchByteArray{N}#}, {@code
 * prefetchMutableByteArray{N}#}, {@code prefetchAddr{N}#}, {@code
 * prefetchValue{N}#}, N in 0..3) lower to pure erasure: 0-byte emitters that
 * never read argument slots, never force, and never fault on any input.
 *
 * <p>Modes (exact; anything else prints usage to stderr and exits 2):
 * direct family-emitter emit/verify/run (default, green before wiring);
 * {@code --registered} proves the 16 registered Spec shapes, admission, and
 * end-to-end no-op execution through the real pipeline. {@code --registered}
 * fails until the coordinator wires the Spec rows (failing-first red:
 * {@code Primops.supported} is false for the unknown names).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.compiler.PrefetchCheck [--registered]}.
 */
public final class PrefetchCheck {
  private PrefetchCheck() {}
  private static int checks;
  private static int failures;

  private static final PrefetchFamily FAMILY = new PrefetchFamily();

  private static final List<String> BYTE_ARRAY = List.of(
      "prefetchByteArray0#", "prefetchByteArray1#",
      "prefetchByteArray2#", "prefetchByteArray3#");
  private static final List<String> MUTABLE_BYTE_ARRAY = List.of(
      "prefetchMutableByteArray0#", "prefetchMutableByteArray1#",
      "prefetchMutableByteArray2#", "prefetchMutableByteArray3#");
  private static final List<String> ADDR = List.of(
      "prefetchAddr0#", "prefetchAddr1#",
      "prefetchAddr2#", "prefetchAddr3#");
  private static final List<String> VALUE = List.of(
      "prefetchValue0#", "prefetchValue1#",
      "prefetchValue2#", "prefetchValue3#");

  /** Hostile offsets: zero, negative, huge, unaligned, OOB, lane extremes. */
  private static final long[] OFFSETS = {
    0L, 1L, -1L, 7L, -7L, 1099511627776L, Long.MAX_VALUE, Long.MIN_VALUE,
  };

  /** Run frontend/compiler output per native corpus line (reg_suite haskell-diff). */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var jarEntry = entries.nextElement();
        if (!jarEntry.isDirectory()) {
          try (var input = jar.getInputStream(jarEntry)) {
            files.put(jarEntry.getName(), input.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("PrefetchEntry", "entry", 1, List.of("int"), List.of("int"));
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      String[] parts = line.split(" ");
      long arg = Long.parseLong(parts[0]);
      long expected = Long.parseLong(parts[1]);
      Fiber fiber = new Fiber(100_000, 1000, true);
      if (!fiber.reserve(0, 1)) {
        throw new AssertionError("cannot reserve STOP frame");
      }
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = arg;
      fiber.next = entry;
      if (Dispatcher.run(fiber) != Abi.DONE) {
        throw new AssertionError("Haskell execution failed: " + line);
      }
      if (fiber.w[0] != expected) {
        throw new AssertionError("native/JVM mismatch: " + line + " got " + fiber.w[0]);
      }
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    if (count != 33) {
      throw new AssertionError("incomplete native corpus: " + count);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && "--haskell".equals(args[0])) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    if (args.length == 0) {
      direct();
    } else if (args.length == 1 && "--registered".equals(args[0])) {
      registered();
    } else {
      System.err.println("usage: PrefetchCheck [--registered]");
      System.exit(2);
    }
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("PrefetchCheck: " + checks + " checks passed"
        + (args.length == 1 ? " --registered" : ""));
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  // Direct mode: the family class alone, no registration. -------------------

  private static void direct() throws Throwable {
    check("family id", "prefetch".equals(FAMILY.id()));
    check("no handlers", FAMILY.handlers().isEmpty());
    check("nothing codegen-owned", FAMILY.codegenOwned().isEmpty());
    check("no control effects", FAMILY.controlEffects().isEmpty());
    Map<String, Primops.Emitter> e = FAMILY.emitters();
    check("16 emitters", e.size() == 16
        && e.keySet().containsAll(BYTE_ARRAY)
        && e.keySet().containsAll(MUTABLE_BYTE_ARRAY)
        && e.keySet().containsAll(ADDR)
        && e.keySet().containsAll(VALUE));
    for (String name : BYTE_ARRAY) {
      directArrayOp(name);
    }
    for (String name : MUTABLE_BYTE_ARRAY) {
      directArrayOp(name);
    }
    for (String name : ADDR) {
      directArrayOp(name);
    }
    for (String name : VALUE) {
      directValueOp(name);
    }
  }

  /** Stub body with and without the emitter must be byte-identical: 0 bytes. */
  private static byte[] arrayStub(String name, Primops.Emitter emitter, boolean withEmit) {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.PrefetchStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void,
        ConstantDescs.CD_Object, ConstantDescs.CD_long);
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          if (withEmit) {
            emitter.emit(cb, new int[] {0, 1}, new int[] {});
          }
          cb.return_();
        }));
  }

  private static byte[] valueStub(String name, Primops.Emitter emitter,
      boolean withEmit, boolean wordLane) {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.PrefetchValueStub");
    MethodTypeDesc mt = wordLane
        ? MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_long)
        : MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object);
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          if (withEmit) {
            emitter.emit(cb, new int[] {0}, new int[] {});
          }
          cb.return_();
        }));
  }

  private static void directArrayOp(String name) throws Throwable {
    Primops.Emitter emitter = FAMILY.emitters().get(name);
    check(name + " emitter present", emitter != null);
    byte[] with = arrayStub(name, emitter, true);
    byte[] without = arrayStub(name, emitter, false);
    check(name + " emits 0 bytes", Arrays.equals(with, without));
    check(name + " verifies", ClassFile.of().verify(with).isEmpty());
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(with, true);
    MethodHandle op = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class));
    Object[] refs = hostileRefs();
    boolean quiet = true;
    String detail = "";
    for (Object ref : refs) {
      for (long off : OFFSETS) {
        try {
          op.invokeExact(ref, off);
        } catch (Throwable t) {
          quiet = false;
          detail = " ref=" + describe(ref) + " off=" + off + " threw " + t;
        }
      }
    }
    check(name + " no-op on " + (refs.length * OFFSETS.length) + " hostile inputs" + detail, quiet);
  }

  private static void directValueOp(String name) throws Throwable {
    Primops.Emitter emitter = FAMILY.emitters().get(name);
    check(name + " emitter present", emitter != null);
    for (boolean wordLane : new boolean[] {false, true}) {
      String tag = name + (wordLane ? "[word]" : "[ref]");
      byte[] with = valueStub(name, emitter, true, wordLane);
      byte[] without = valueStub(name, emitter, false, wordLane);
      check(tag + " emits 0 bytes", Arrays.equals(with, without));
      check(tag + " verifies", ClassFile.of().verify(with).isEmpty());
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(valueStub(name, emitter, true, false), true);
    MethodHandle op = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class));
    MethodHandles.Lookup wlookup = MethodHandles.lookup()
        .defineHiddenClass(valueStub(name, emitter, true, true), true);
    MethodHandle wop = wlookup.findStatic(wlookup.lookupClass(), "op",
        MethodType.methodType(void.class, long.class));
    Object[] refs = hostileRefs();
    boolean quiet = true;
    String detail = "";
    for (Object ref : refs) {
      try {
        op.invokeExact(ref);
      } catch (Throwable t) {
        quiet = false;
        detail = " ref=" + describe(ref) + " threw " + t;
      }
    }
    for (long w : OFFSETS) {
      try {
        wop.invokeExact(w);
      } catch (Throwable t) {
        quiet = false;
        detail = " word=" + w + " threw " + t;
      }
    }
    check(name + " no-op on " + (refs.length + OFFSETS.length)
        + " hostile inputs (ref+word lanes)" + detail, quiet);
  }

  /** Inputs that must all no-op: nulls, wrong types, every array state, poison. */
  private static Object[] hostileRefs() {
    ByteArray mut = new ByteArray(16);
    ByteArray frozenAlias = mut.freeze();
    return new Object[] {
      null, new Object(), "wrong-type", new byte[4],
      new ByteArray(0), new ByteArray(0).freeze(), mut, frozenAlias,
      new ByteArray(8, true), new ByteArray(8, true).freeze(),
      Addr.nullAddr(), Addr.pure(123L), Addr.pure(-1L),
      Addr.staticBytes(new byte[] {1, 2, 3}),
      new Poison().self(),
    };
  }

  private static String describe(Object ref) {
    if (ref == null) {
      return "null";
    }
    if (ref instanceof ByteArray b) {
      return "ByteArray[len=" + b.length() + ",frozen=" + b.isFrozen()
          + ",pinned=" + b.isPinned() + "]";
    }
    return ref.getClass().getName();
  }

  /** Entered only if an emitter forces the value it must ignore. */
  private static final class Poison extends Code {
    int calls;
    private final Info self = Info.blockWithFormal(
        this, 0, Abi.FUNCTION, "prefetch-poison", 0, 1, 1, 0, 0);
    Info self() {
      return self;
    }
    @Override public int run(int label, Fiber f) {
      calls++;
      return f.fault("prefetch forced its value");
    }
    @Override public Info info(int label) {
      return self;
    }
  }

  // Registered mode: Spec pins + pipeline admission + exec + refusals. -------

  private static void registered() throws Exception {
    specPins();
    if (failures != 0) {
      throw new AssertionError(failures + " failed spec pins of " + checks);
    }
    Path work = Files.createTempDirectory("prefetch-check-");
    for (int n = 0; n < 4; n++) {
      arrayExec(work, BYTE_ARRAY.get(n), n, false);
      arrayExec(work, MUTABLE_BYTE_ARRAY.get(n), n, true);
      addrExec(work, ADDR.get(n), n);
      valueExec(work, VALUE.get(n), n);
    }
    refusals(work);
  }

  private static void specPins() {
    for (String name : BYTE_ARRAY) {
      specPin(name, 3, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
          List.of(false, false, false));
    }
    for (String name : MUTABLE_BYTE_ARRAY) {
      specPin(name, 3, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID),
          List.of(false, false, false));
    }
    for (String name : ADDR) {
      specPin(name, 3, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID),
          List.of(false, false, false));
    }
    for (String name : VALUE) {
      specPin(name, 2, 1,
          List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID),
          List.of(true, false));
    }
  }

  private static void specPin(String name, int arity, int results,
      List<Rep> argReps, List<Rep> resultReps, List<Boolean> poly) {
    check(name + " supported", Primops.supported(name));
    if (!Primops.supported(name)) {
      return;
    }
    Primops.Spec spec = Primops.spec(name);
    check(name + " spec shape " + arity + "|" + results,
        spec.arity() == arity && spec.results() == results
            && spec.argReps().equals(argReps) && spec.resultReps().equals(resultReps));
    boolean ap = true;
    for (int i = 0; i < arity; i++) {
      ap &= Primops.argRepPoly(name, i) == poly.get(i);
    }
    boolean rp = true;
    for (int i = 0; i < results; i++) {
      rp &= !Primops.resultRepPoly(name, i);
    }
    check(name + " argRepPoly " + poly, ap);
    check(name + " no resultRepPoly/control", rp && !Primops.isControlEffect(name));
  }

  private static Map<String, Object> id(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> var(String name) {
    return Map.of("var", id(name));
  }

  /** Expression-position variable: nullary application (frontend shape). */
  private static Map<String, Object> appOf(String name) {
    return Map.of("args", List.of(), "e", "app", "fun", id(name));
  }

  private static Map<String, Object> binder(String name, List<String> reps) {
    return Map.of("id", id(name), "reps", reps);
  }

  private static Map<String, Object> op(String name, List<?> args, List<String> results) {
    return Map.of("e", "op", "op", Map.of("k", "primop", "name", name),
        "args", args, "result_reps", results);
  }

  private static Map<String, Object> unitDecl() {
    return Map.of("id", Map.of("entity", "constructor", "module", "GHC.Internal.Types",
        "name", "(##)", "ns", "d", "unit", "ghc-internal"),
        "rep_arity", 0, "tag", 1,
        "tycon", Map.of("entity", "tycon", "module", "GHC.Internal.Types",
            "name", "Unit#", "ns", "t", "unit", "ghc-internal"),
        "unboxed", "tuple");
  }

  /** Case of a state-only primop on (# #), continuing with {@code rhs}. */
  private static Map<String, Object> stateCase(Object scrut, String tag, Object rhs) {
    return Map.of("e", "case", "scrut", scrut, "binder", binder("ds" + tag, List.of()),
        "alt_type", Map.of("t", "multi", "arity", 0), "alts", List.of(Map.of(
            "con", Map.of("c", "data", "con", Map.of("entity", "constructor",
                "module", "GHC.Internal.Types", "name", "(##)", "ns", "d",
                "unit", "ghc-internal")),
            "binders", List.of(),
            "rhs", rhs)));
  }

  private static Map<String, Object> binding(
      String module, String name, List<?> formals, Object body, Object results) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure",
        "update", "reentrant", "ccs", "dont-care", "free", List.of(),
        "args", formals, "body", body));
    if (results != null) {
      rhs.put("type_reps", results);
    }
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of("binder",
        Map.of("id", Map.of("entity", "binding", "unit", "main", "module", module,
            "ns", "v", "name", name),
            "reps", List.of("lifted"), "exported", true),
        "rhs", rhs)));
  }

  private static Map<String, Object> document(String module, List<Object> bindings) {
    return Map.ofEntries(
        Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "prefetch-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14",
            "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft",
            "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee",
            "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", List.of(unitDecl())),
        Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, String module, Map<String, Object> doc)
      throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static String manifestOf(Map<String, byte[]> files, String module) {
    return new String(files.get("hs/main/" + module + ".link.json"), StandardCharsets.UTF_8);
  }

  private static void arrayExec(Path work, String name, int level, boolean mutable)
      throws Exception {
    String module = "Prefetch" + (mutable ? "MBA" : "BA") + level;
    Object body = stateCase(
        op(name, List.of(var("arr"), var("off"), var("state")), List.of()),
        module, appOf("arr"));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("arr", List.of("unlifted")), binder("off", List.of("int")),
            binder("state", List.of())),
        body, List.of("unlifted"))));
    Map<String, byte[]> files = compile(work, module, doc);
    check(name + " admits to function",
        manifestOf(files, module).contains("\"kind\":\"function\""));
    Info entry = new Linker(files).link(module, "entry", 3,
        List.of("unlifted", "int"), List.of("unlifted"));
    // Rotate array states across locality levels: frozen zero-length,
    // mutable, pinned, frozen-aliased. All must no-op identically.
    ByteArray mut = new ByteArray(16);
    ByteArray arr = switch (level) {
      case 0 -> new ByteArray(0).freeze();
      case 1 -> mut;
      case 2 -> new ByteArray(8, true);
      default -> mut.freeze();
    };
    boolean ok = true;
    String detail = "";
    for (long off : OFFSETS) {
      Fiber f = new Fiber(1000, 1 << 20, true);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = arr;
      f.w[0] = off;
      f.next = entry;
      int status = Dispatcher.run(f);
      if (status != Abi.DONE || f.faultMessage() != null || f.r[0] != arr
          || f.stackDepthRefs() != 0 || f.stackDepthWords() != 0) {
        ok = false;
        detail = " off=" + off + " status=" + status + " fault=" + f.faultMessage();
        break;
      }
    }
    check(name + " pipeline no-op (" + OFFSETS.length + " offsets, "
        + describe(arr) + ")" + detail, ok);
  }

  private static void addrExec(Path work, String name, int level) throws Exception {
    String module = "PrefetchAddr" + level;
    Object body = stateCase(
        op(name, List.of(var("addr"), var("off"), var("state")), List.of()),
        module, appOf("addr"));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("addr", List.of("addr")), binder("off", List.of("int")),
            binder("state", List.of())),
        body, List.of("addr"))));
    Map<String, byte[]> files = compile(work, module, doc);
    check(name + " admits to function",
        manifestOf(files, module).contains("\"kind\":\"function\""));
    Info entry = new Linker(files).link(module, "entry", 3,
        List.of("addr", "int"), List.of("addr"));
    // Rotate address profiles across locality levels: null token first.
    Addr addr = switch (level) {
      case 0 -> Addr.nullAddr();
      case 1 -> Addr.pure(123L);
      case 2 -> Addr.pure(-1L);
      default -> Addr.staticBytes(new byte[] {9, 9, 9});
    };
    boolean ok = true;
    String detail = "";
    for (long off : OFFSETS) {
      Fiber f = new Fiber(1000, 1 << 20, true);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = addr;
      f.w[0] = off;
      f.next = entry;
      int status = Dispatcher.run(f);
      if (status != Abi.DONE || f.faultMessage() != null || f.r[0] != addr
          || f.stackDepthRefs() != 0 || f.stackDepthWords() != 0) {
        ok = false;
        detail = " off=" + off + " status=" + status + " fault=" + f.faultMessage();
        break;
      }
    }
    check(name + " pipeline no-op (" + OFFSETS.length + " offsets, "
        + addr.profile() + ":" + addr.token + ")" + detail, ok);
  }

  private static void valueExec(Path work, String name, int level) throws Exception {
    String module = "PrefetchValue" + level;
    Object liftedBody = stateCase(
        op(name, List.of(var("v"), var("state")), List.of()), module, appOf("v"));
    Map<String, Object> liftedDoc = document(module, List.of(binding(module, "entry",
        List.of(binder("v", List.of("lifted")), binder("state", List.of())),
        liftedBody, List.of("lifted"))));
    Map<String, byte[]> files = compile(work, module, liftedDoc);
    check(name + " admits to function",
        manifestOf(files, module).contains("\"kind\":\"function\""));
    Info entry = new Linker(files).link(module, "entry", 2,
        List.of("lifted"), List.of("lifted"));
    // Poison closure: returned untouched, never entered (no force, no hang).
    Poison poison = new Poison();
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = poison.self();
    f.next = entry;
    int status = Dispatcher.run(f);
    check(name + " never forces its value (status=" + status
        + " fault=" + f.faultMessage() + " calls=" + poison.calls + ")",
        status == Abi.DONE && f.faultMessage() == null && poison.calls == 0
            && f.r[0] == poison.self()
            && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
    // Unlifted lane at the poly position: same erasure, other carrier.
    String umodule = "PrefetchValueU" + level;
    Object unliftedBody = stateCase(
        op(name, List.of(var("v"), var("state")), List.of()), umodule, appOf("v"));
    Map<String, Object> unliftedDoc = document(umodule, List.of(binding(umodule, "entry",
        List.of(binder("v", List.of("unlifted")), binder("state", List.of())),
        unliftedBody, List.of("unlifted"))));
    Info uentry = new Linker(compile(work, umodule, unliftedDoc)).link(umodule, "entry", 2,
        List.of("unlifted"), List.of("unlifted"));
    Fiber g = new Fiber(1000, 1 << 20, true);
    g.pushInfo(Stop.frame(0, 1));
    Addr token = Addr.nullAddr();
    g.r[0] = token;
    g.next = uentry;
    int ustatus = Dispatcher.run(g);
    check(name + " unlifted dummy no-op (status=" + ustatus + ")",
        ustatus == Abi.DONE && g.faultMessage() == null && g.r[0] == token);
    // Word lane at the poly position: the slot stays unread, value intact.
    String imodule = "PrefetchValueI" + level;
    Object intBody = stateCase(
        op(name, List.of(var("v"), var("state")), List.of()), imodule, appOf("v"));
    Map<String, Object> intDoc = document(imodule, List.of(binding(imodule, "entry",
        List.of(binder("v", List.of("int")), binder("state", List.of())),
        intBody, List.of("int"))));
    // Word lane at the value position: source-invalid (plain-a is
    // lifted-only per the pinned vendor decl) and unlowerable, so the
    // link refuses with a reference-lane diagnostic. UNLIFTED/ADDR
    // reference lanes still admit (above + edge fixture).
    String refusal;
    try {
      new Linker(compile(work, imodule, intDoc)).link(imodule, "entry", 2,
          List.of("int"), List.of("int"));
      refusal = null;
    } catch (Linker.Refused r) {
      refusal = r.getMessage();
    }
    check(name + " word dummy refused (refusal=" + refusal + ")",
        refusal != null && refusal.contains("argument 0 expects reference lane"));
  }

  private static void refusals(Path work) throws Exception {
    // Wrong arity on a 3-arg row.
    refuseArity(work, "PrefetchRefArity", BYTE_ARRAY.get(0),
        List.of(var("arr"), var("off"), var("state"), var("arr")),
        List.of("unlifted"), 3, List.of("unlifted", "int"),
        "with 4 arguments, arity 3", "arity 4");
    // Non-void result count on a state-only row.
    refuseResults(work, "PrefetchRefResults", MUTABLE_BYTE_ARRAY.get(0),
        List.of("int"), "with 1 results, expected 0 non-void", "result count");
    // Word literal where the UNLIFTED carrier goes.
    refuseLane(work, "PrefetchRefLane", BYTE_ARRAY.get(0), 0,
        Map.of("lit", Map.of("l", "number", "type", "int", "value", "7")),
        "argument 0 expects UNLIFTED, got [INT]", "carrier lane");
    // Address variable where the INT offset goes.
    refuseLane(work, "PrefetchRefOff", ADDR.get(0), 1, var("addr"),
        "argument 1 expects INT, got [ADDR]", "offset lane");
    // Zero-width dummy at the poly position.
    refuseValueLane(work, "PrefetchRefVoid", "argument 0 is zero-width", "void dummy");
    // Multi binder count must match the 0 non-void results.
    refuseMultiBinder(work, "PrefetchRefMulti");
  }

  private static Map<String, Object> arrayDoc(String opName, String module,
      List<?> args, List<String> results) {
    Object body = stateCase(op(opName, args, results), module, appOf("arr"));
    return document(module, List.of(binding(module, "entry",
        List.of(binder("arr", List.of("unlifted")), binder("off", List.of("int")),
            binder("state", List.of())),
        body, List.of("unlifted"))));
  }

  private static Map<String, Object> addrDoc(String opName, String module,
      List<?> args, List<String> results) {
    Object body = stateCase(op(opName, args, results), module, appOf("addr"));
    return document(module, List.of(binding(module, "entry",
        List.of(binder("addr", List.of("addr")), binder("off", List.of("int")),
            binder("state", List.of())),
        body, List.of("addr"))));
  }

  private static void refuseArity(Path work, String module, String opName,
      List<?> args, List<String> resReps, int arity, List<String> linkArgs,
      String needle, String label) throws Exception {
    Map<String, Object> doc = "prefetchAddr0#".equals(opName)
        ? addrDoc(opName, module, args, resReps)
        : arrayDoc(opName, module, args, resReps);
    refuseDoc(work, module, doc, needle, label, () ->
        new Linker(compile(work, module, doc)).link(module, "entry", arity, linkArgs,
            "prefetchAddr0#".equals(opName) ? List.of("addr") : List.of("unlifted")));
  }

  private static void refuseResults(Path work, String module, String opName,
      List<String> results, String needle, String label) throws Exception {
    Map<String, Object> doc = arrayDoc(opName, module,
        List.of(var("arr"), var("off"), var("state")), results);
    refuseDoc(work, module, doc, needle, label, () ->
        new Linker(compile(work, module, doc)).link(module, "entry", 3,
            List.of("unlifted", "int"), List.of("unlifted")));
  }

  private static void refuseLane(Path work, String module, String opName, int index,
      Object badArg, String needle, String label) throws Exception {
    List<Object> args;
    Map<String, Object> doc;
    LinkCall link;
    if ("prefetchAddr0#".equals(opName)) {
      args = new java.util.ArrayList<>(List.of(var("addr"), var("off"), var("state")));
      args.set(index, badArg);
      doc = addrDoc(opName, module, args, List.of());
      link = () -> new Linker(compile(work, module, doc)).link(module, "entry", 3,
          List.of("addr", "int"), List.of("addr"));
    } else {
      args = new java.util.ArrayList<>(List.of(var("arr"), var("off"), var("state")));
      args.set(index, badArg);
      doc = arrayDoc(opName, module, args, List.of());
      link = () -> new Linker(compile(work, module, doc)).link(module, "entry", 3,
          List.of("unlifted", "int"), List.of("unlifted"));
    }
    refuseDoc(work, module, doc, needle, label, link);
  }

  private static void refuseValueLane(Path work, String module, String needle, String label)
      throws Exception {
    Object body = stateCase(
        op(VALUE.get(0), List.of(var("state"), var("state")), List.of()), module, appOf("v"));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("v", List.of("lifted")), binder("state", List.of())),
        body, List.of("lifted"))));
    refuseDoc(work, module, doc, needle, label, () ->
        new Linker(compile(work, module, doc)).link(module, "entry", 2,
            List.of("lifted"), List.of("lifted")));
  }

  private static void refuseMultiBinder(Path work, String module) throws Exception {
    String opName = MUTABLE_BYTE_ARRAY.get(0);
    Map<String, Object> scrut = op(opName,
        List.of(var("arr"), var("off"), var("state")), List.of());
    Object body = Map.of("e", "case", "scrut", scrut, "binder", binder("ds" + module, List.of()),
        "alt_type", Map.of("t", "multi", "arity", 0), "alts", List.of(Map.of(
            "con", Map.of("c", "data", "con", Map.of("entity", "constructor",
                "module", "GHC.Internal.Types", "name", "(##)", "ns", "d",
                "unit", "ghc-internal")),
            "binders", List.of(binder("x", List.of("int"))),
            "rhs", appOf("arr"))));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("arr", List.of("unlifted")), binder("off", List.of("int")),
            binder("state", List.of())),
        body, List.of("unlifted"))));
    refuseDoc(work, module, doc,
        "multi alternative has 1 binders, expected 0 results", "multi binder", () ->
        new Linker(compile(work, module, doc)).link(module, "entry", 3,
            List.of("unlifted", "int"), List.of("unlifted")));
  }

  private interface LinkCall {
    Info call() throws Exception;
  }

  private static void refuseDoc(Path work, String module, Map<String, Object> doc,
      String needle, String label, LinkCall link) throws Exception {
    Map<String, byte[]> files = compile(work, module, doc);
    check("refusal recorded " + label, manifestOf(files, module).contains(needle));
    try {
      link.call();
      check("refusal refuses link " + label, false);
    } catch (Linker.Refused r) {
      check("refusal refuses link " + label, true);
    }
  }
}
