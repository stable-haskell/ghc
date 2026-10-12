// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Actual-{@code Main} observer for the synthetic single-capability {@code --io}
 * bootstrap (Goal 0024 R4/D6, R4F CAF bridge).
 *
 * <p>Each scenario links a generated owned-output jar whose entry publishes the
 * running fiber under {@link #OWNED_KEY} on every call, then behaves per
 * scenario. The host resets {@link CafRegistry#RUNTIME} before and after the
 * run, drives {@code Main.run --io}, retrieves the fiber, and asserts the owned
 * scheduler/cap0/config/trace/status/binding/exit/stdout contract. This file is
 * durable deliverable collateral: the minimal clean reproducer below must fail
 * on the parent (detached fiber, no scheduler) and pass with the slice.
 */
public final class StartupCheck {
  private StartupCheck() {}

  /** Owned CAF key the synthetic entries publish the running fiber under. */
  static final String OWNED_KEY = "StartupCheck.root";

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Synthetic entry behaviors. Minimal reproducer: CLEAN only. */
  enum Scenario {
    CLEAN,
  }

  public static void main(String[] args) throws Exception {
    cleanBootstrap();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ clean (RED)

  private static void cleanBootstrap() throws Exception {
    CafRegistry.RUNTIME.resetForTest();
    Path dir = null;
    Path jar = null;
    int exit;
    String out;
    String err;
    Fiber f;
    try {
      dir = Files.createTempDirectory("ghc-jvm-startupcheck-");
      jar = dir.resolve("prog.jar");
      writeJar(jar, ioJar("hs/main/Main", Scenario.CLEAN));
      ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
      ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
      PrintStream prevOut = System.out;
      PrintStream prevErr = System.err;
      System.setOut(new PrintStream(outBuf, true, StandardCharsets.UTF_8));
      System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
      try {
        exit = Main.run(new String[] {"--io", jar.toString(), "Main.main"});
      } finally {
        System.setOut(prevOut);
        System.setErr(prevErr);
      }
      out = outBuf.toString(StandardCharsets.UTF_8);
      err = errBuf.toString(StandardCharsets.UTF_8);
      f = (Fiber) CafRegistry.RUNTIME.get(OWNED_KEY);
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      if (jar != null) {
        Files.deleteIfExists(jar);
      }
      if (dir != null) {
        Files.deleteIfExists(dir);
      }
    }
    check("startup: clean entry published its fiber", f != null, "no fiber under " + OWNED_KEY);
    check("startup: clean exits 0", exit == Abi.EXIT_OK, "exit " + exit + " err=" + trunc(err));
    check("startup: clean stdout is empty", out.isEmpty(), "stdout=" + trunc(out));
    check("startup: clean stderr is empty", err.isEmpty(), "stderr=" + trunc(err));
    boolean owned = f != null && f.scheduler != null;
    check("startup: owned fiber runs on a scheduler", owned,
        f == null ? "no fiber" : "detached fiber (scheduler null)");
    if (!owned) {
      Scheduler probe = f == null ? null : f.scheduler;
      check("startup: scheduler is single-capability", false, ownedDetail(f, probe));
      check("startup: root is owned by cap0", false, ownedDetail(f, probe));
      check("startup: root config matches CLI", false, ownedDetail(f, probe));
      check("startup: root stack limit matches CLI", false, ownedDetail(f, probe));
      check("startup: trace shows a cap0 dispatch", false, ownedDetail(f, probe));
      check("startup: raw root status is DONE", false, ownedDetail(f, probe));
      check("startup: cap0 carrier released", false, ownedDetail(f, probe));
    } else {
      Scheduler s = f.scheduler;
      check("startup: scheduler is single-capability", s.caps.size() == 1,
          "ncaps=" + s.caps.size());
      check("startup: root is owned by cap0",
          f.capId == 0 && f.asyncHarness == s.caps.get(0).async && s.caps.get(0).scheduler == s,
          "capId=" + f.capId);
      check("startup: root config matches CLI",
          !f.checking && f.fuel == Abi.DEFAULT_FUEL && f.yieldToScheduler,
          "checking=" + f.checking + " fuel=" + f.fuel + " yieldToScheduler=" + f.yieldToScheduler);
      check("startup: root stack limit matches CLI",
          stackLimitOf(f) == Abi.DEFAULT_STACK_LIMIT, "stackLimit=" + stackLimitOf(f));
      check("startup: trace shows a cap0 dispatch",
          s.trace.contains("run " + f.id + " cap=0"), "trace=" + s.trace);
      check("startup: raw root status is DONE", rootStatusIs(s, f, Abi.DONE), rootStatusDetail(s, f));
      check("startup: cap0 carrier released", s.caps.get(0).carrier == null,
          "carrier=" + s.caps.get(0).carrier);
    }
    if (f != null) {
      check("startup: entry yielded exactly once", f.yields == 1, "yields=" + f.yields);
      check("startup: entry left f.next installed",
          f.next != null && f.next.kind == Abi.FUNCTION,
          f.next == null ? "next=null" : "kind=" + f.next.kind);
    } else {
      check("startup: entry yielded exactly once", false, "no fiber");
      check("startup: entry left f.next installed", false, "no fiber");
    }
  }

  private static String ownedDetail(Fiber f, Scheduler s) {
    if (f == null) {
      return "no fiber";
    }
    return s == null ? "detached fiber (scheduler null)" : "unowned";
  }

  private static int stackLimitOf(Fiber f) {
    try {
      java.lang.reflect.Field fld = Fiber.class.getDeclaredField("stackLimit");
      fld.setAccessible(true);
      return fld.getInt(f);
    } catch (ReflectiveOperationException e) {
      return -1;
    }
  }

  /**
   * Raw root dispatch status via the frozen seam. Reflective so this reproducer
   * compiles and runs (RED) on the parent, which has no status map. A missing
   * method is a behavioral failure, never a compile-failure proof.
   */
  private static int rootStatusReflective(Scheduler s, Fiber f) throws Exception {
    java.lang.reflect.Method m = Scheduler.class.getDeclaredMethod("rootDispatchStatus", Fiber.class);
    m.setAccessible(true);
    return (Integer) m.invoke(s, f);
  }

  private static boolean rootStatusIs(Scheduler s, Fiber f, int want) {
    try {
      return rootStatusReflective(s, f) == want;
    } catch (Exception e) {
      return false;
    }
  }

  private static String rootStatusDetail(Scheduler s, Fiber f) {
    try {
      return "status=" + rootStatusReflective(s, f);
    } catch (Exception e) {
      return "rootDispatchStatus absent: " + e;
    }
  }

  private static String trunc(String s) {
    return s.length() > 200 ? s.substring(0, 200) + "..." : s.replace("\n", "\\n");
  }

  // ------------------------------------------------------------ jar builders

  private static void writeJar(Path jar, Map<String, byte[]> files) throws Exception {
    try (JarOutputStream o = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        o.putNextEntry(new JarEntry(e.getKey()));
        o.write(e.getValue());
        o.closeEntry();
      }
    }
  }

  private static Map<String, byte[]> ioJar(String internal, Scenario sc) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put(internal + ".class", entryModule(internal, sc));
    jar.put("hs/main/Main.link.json", ioManifest("Main", internal));
    return jar;
  }

  private static byte[] ioManifest(String module, String klass) {
    Map<String, Object> id =
        Map.of("entity", "binding", "module", module, "name", "main", "ns", "v", "unit", "main");
    Map<String, Object> fn = Map.of("id", id, "refs", List.of(), "kind", "function", "label", 0,
        "arity", 1, "arg_reps", List.of(), "result_reps", List.of("lifted"));
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 2),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", module),
        Map.entry("class", klass), Map.entry("bindings", List.of(fn)),
        Map.entry("imports", List.of()), Map.entry("statics", List.of()),
        Map.entry("constructors", List.of()), Map.entry("static_defs", List.of())))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static final MethodTypeDesc MT_INFO_BLOCK_WITH_FORMAL = MethodTypeDesc.of(
      ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int,
      ConstantDescs.CD_int, ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
      ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /**
   * A generated module whose entry publishes the running fiber under
   * {@link #OWNED_KEY} on every call. CLEAN returns YIELD on the first call and
   * DONE on re-dispatch, and never mutates {@code f.next}. Status literals are
   * embedded ints: {@code Abi} is not loader-allowlisted.
   */
  private static byte[] entryModule(String name, Scenario sc) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc registry = ClassDesc.of("ghcjvm.rts.CafRegistry");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            switch (sc) {
              case CLEAN -> {
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.invokevirtual(registry, "get",
                    MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_String));
                cb.astore(3);
                cb.getstatic(registry, "RUNTIME", registry);
                cb.ldc(OWNED_KEY);
                cb.aload(2);
                cb.invokevirtual(registry, "putIfAbsent", MethodTypeDesc.of(
                    ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
                cb.pop();
                Label second = cb.newLabel();
                cb.aload(3);
                cb.ifnonnull(second);
                cb.ldc(Abi.YIELD);
                cb.ireturn();
                cb.labelBinding(second);
                cb.ldc(Abi.DONE);
                cb.ireturn();
              }
            }
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(name);
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(
                ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal", MT_INFO_BLOCK_WITH_FORMAL);
            cb.areturn();
          });
    });
  }
}
