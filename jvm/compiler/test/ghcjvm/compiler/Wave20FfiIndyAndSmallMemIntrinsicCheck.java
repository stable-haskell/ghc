// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.DeviceErrno;
import ghcjvm.rts.FfiDowncallBootstrap;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MallocOps;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.DirectMethodHandleDesc;
import java.lang.constant.DynamicCallSiteDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * Wave 20 track W20-2: {@code invokedynamic FfiDowncallBootstrap} wiring
 * (ADR 0012 §1b) with inline {@code checkPostCall}, verified-leaf {@code
 * markCStdioDirty} elision, and pure-Java small {@code memcmp}/{@code
 * memcpy}/{@code memmove}/{@code memset} intrinsics ({@code n <= 64}).
 *
 * <p>Sections: (A) {@code Codegen} emits {@code invokedynamic
 * FfiDowncallBootstrap} plus inline {@code MallocOps.checkPostCall} on
 * {@code ccall unsafe} scalar downcalls of every arity {@code 0..6}
 * (byte-identical plan path for safe/pointer shapes), and the emitted class
 * passes {@link Loader#check}; (B) the bootstrap binds verified leaves
 * directly to the zero-box {@code long} handle (a compile-time constant for
 * C2) and unverified symbols to the zero-box {@code invokeForeignPlan<N>L}
 * adapter, with pending {@code f.raised} async exceptions delivered by the
 * immediate post-call poll (INV-RTS-002); (C) verified-leaf downcalls bump
 * no C-stdio epoch while unverified calls still do; (D) exhaustive small
 * {@code memcmp} (signed vs <em>unsigned</em> {@code 0x80 vs 0x7F} order,
 * lengths {@code 0..65}, alignments {@code 0..7}), {@code memcpy}/{@code
 * memmove} (including overlapping {@code [off, off+n) -> [off+1, off+1+n)}
 * for {@code 0..64}), {@code memset}, and out-of-bounds refusal parity
 * between the small and bulk paths.
 *
 * <p>W20-HF1: narrow-return coverage. Unsigned {@code word8}/{@code
 * word16}/{@code word32} verified leaves zero-extend through the direct
 * {@code ConstantCallSite} binding (signed {@code int8}/{@code int16}/
 * {@code int32} stay sign-extended), narrow reps take the same
 * {@code invokedynamic} shape as the {@code int64} lanes, and the tier-3
 * {@code bench_transform} kernel accumulates the exact unsigned total
 * over 10,000 calls.
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and {@link
 * #run} returns nonzero.
 */
public final class Wave20FfiIndyAndSmallMemIntrinsicCheck {
  private Wave20FfiIndyAndSmallMemIntrinsicCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println(
        (ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    String prevUserLibs = System.getProperty("ghcjvm.user.libs");
    String prevAllowFfi = System.getProperty("ghcjvm.allowUserFfi");
    String lib = null;
    try {
      lib = compileRealLeafLib();
      check("w20-cc-compiled", lib != null, "no compiler?");
    } catch (Throwable t) {
      check("w20-cc-compiled", false, String.valueOf(t));
    }
    if (lib != null) {
      System.setProperty("ghcjvm.user.libs", lib);
      try {
        codegenIndy();
      } catch (Throwable t) {
        check("w20-codegen-ran", false, String.valueOf(t));
      }
      try {
        bootstrapLink();
      } catch (Throwable t) {
        check("w20-bootstrap-ran", false, String.valueOf(t));
      }
      try {
        narrowReturns();
      } catch (Throwable t) {
        check("w20-narrow-ran", false, String.valueOf(t));
      }
      try {
        asyncDelivery();
      } catch (Throwable t) {
        check("w20-async-ran", false, String.valueOf(t));
      }
      try {
        stdioElision();
      } catch (Throwable t) {
        check("w20-stdio-ran", false, String.valueOf(t));
      }
      try {
        memIntrinsics();
      } catch (Throwable t) {
        check("w20-mem-ran", false, String.valueOf(t));
      }
      try {
        loaderFfi();
      } catch (Throwable t) {
        check("w20-loader-ran", false, String.valueOf(t));
      }
    }
    if (prevUserLibs == null) {
      System.clearProperty("ghcjvm.user.libs");
    } else {
      System.setProperty("ghcjvm.user.libs", prevUserLibs);
    }
    if (prevAllowFfi == null) {
      System.clearProperty("ghcjvm.allowUserFfi");
    } else {
      System.setProperty("ghcjvm.allowUserFfi", prevAllowFfi);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- real C library

  private static final String C_SOURCE = """
      #include <stdint.h>
      #include <errno.h>
      long w20_f0(void) { return 7L; }
      long w20_f1(long a) { return a * 3L + 1L; }
      long w20_f2(long a, long b) { return a + b; }
      long w20_f3(long a, long b, long c) { return a + b + c; }
      long w20_f4(long a, long b, long c, long d) { return a + b + c + d; }
      long w20_f5(long a, long b, long c, long d, long e) { return a + b + c + d + e; }
      long w20_f6(long a, long b, long c, long d, long e, long f) { return a + b + c + d + e + f; }
      long w20_nl2(long a, long b) { long s = 0; for (volatile long i = 0; i < a + b; i++) s += i; return s; }
      long w20_nl3(long a, long b, long c) { long s = 0; for (volatile long i = 0; i < a + b + c; i++) s += i; return s; }
      long w20_nl4(long a, long b, long c, long d) { long s = 0; for (volatile long i = 0; i < a + b + c + d; i++) s += i; return s; }
      long w20_nl5(long a, long b, long c, long d, long e) { long s = 0; for (volatile long i = 0; i < a + b + c + d + e; i++) s += i; return s; }
      long w20_nl6(long a, long b, long c, long d, long e, long f) { long s = 0; for (volatile long i = 0; i < a + b + c + d + e + f; i++) s += i; return s; }
      long w20_touch_errno(long x) { errno = EINVAL; return x + 1; }
      uint8_t w20_u8id(uint8_t x) { return x; }
      uint16_t w20_u16id(uint16_t x) { return x; }
      uint32_t w20_u32id(uint32_t x) { return x; }
      int8_t w20_i8id(int8_t x) { return x; }
      int16_t w20_i16id(int16_t x) { return x; }
      int32_t w20_i32id(int32_t x) { return x; }
      uint32_t bench_transform(uint32_t x) { return x * 2654435761u + 1013904223u; }
      """;

  /** Compile the probe C file to a user shared library; returns its path. */
  private static String compileRealLeafLib() throws Exception {
    String cc = findCompiler();
    check("w20-cc-found", cc != null, "need cc/clang/gcc on PATH");
    if (cc == null) {
      throw new IllegalStateException("no C compiler on PATH");
    }
    boolean darwin = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac");
    Path dir = Files.createTempDirectory("w20leaf-");
    Path src = dir.resolve("w20leaf.c");
    Files.writeString(src, C_SOURCE);
    String libName = darwin ? "libw20leaf.dylib" : "libw20leaf.so";
    Path lib = dir.resolve(libName);
    List<String> cmd = new ArrayList<>();
    cmd.add(cc);
    if (darwin) {
      cmd.addAll(List.of("-dynamiclib", "-O2", "-o", lib.toString(), src.toString()));
    } else {
      cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", lib.toString(), src.toString()));
    }
    Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes());
    int rc = p.waitFor();
    check("w20-cc-rc", rc == 0, "rc=" + rc + " out=" + out);
    if (rc != 0) {
      throw new IllegalStateException("C compile failed: " + out);
    }
    check("w20-cc-output", Files.size(lib) > 0, "empty lib");
    return lib.toString();
  }

  private static String findCompiler() {
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      for (String dir : System.getenv("PATH").split(java.io.File.pathSeparator)) {
        Path p = Path.of(dir, cand);
        if (Files.isExecutable(p)) {
          return p.toString();
        }
      }
    }
    return null;
  }

  private static String intSig(int arity) {
    if (arity == 0) {
      return "->int64";
    }
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < arity; i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append("int64");
    }
    return sb.append("->int64").toString();
  }

  private static long tri(long n) {
    return n * (n + 1) / 2;
  }

  // ---------------------------------------------------------- section A: Codegen

  /** Sorted map: rendered keys are always canonical regardless of put order. */
  private static Map<String, Object> m(Object... kv) {
    Map<String, Object> out = new TreeMap<>();
    for (int i = 0; i < kv.length; i += 2) {
      out.put((String) kv[i], kv[i + 1]);
    }
    return out;
  }

  private static Map<String, Object> gid(String unit, String module, String name) {
    return m("entity", "binding", "module", module, "name", name, "ns", "v", "unit", unit);
  }

  private static Map<String, Object> lid(String name, int ord) {
    return m("entity", "binding", "name", name, "ns", "v", "ord", ord);
  }

  private static Map<String, Object> voidToken() {
    return m("var", m("entity", "binding", "module", "GHC.Internal.Prim", "name", "void#",
        "ns", "v", "unit", "ghc-internal"));
  }

  private static Map<String, Object> foreignOp(String label, String conv, String safety,
      String target, List<Object> args, List<String> resultReps) {
    return m("args", args, "e", "op",
        "op", m("conv", conv, "is_function", true, "k", "foreign", "label", label,
            "safety", safety, "target", target),
        "result_reps", resultReps);
  }

  private static Map<String, Object> caseInt(Object scrut) {
    return caseRep(scrut, "int");
  }

  private static Map<String, Object> caseRep(Object scrut, String rep) {
    return m("alt_type", m("rep", rep, "t", "prim"),
        "alts", List.of(m("binders", List.of(), "con", m("c", "default"),
            "rhs", m("e", "lit", "lit", m("l", "number", "type", rep, "value", "0")))),
        "binder", m("id", lid("wild", 0), "reps", List.of(rep)),
        "e", "case", "scrut", scrut);
  }

  /** One top-level scalar foreign entry of the given arity. */
  private static Map<String, Object> scalarBind(String unit, String module, String fn,
      String label, int arity) {
    return scalarBindRep(unit, module, fn, label, arity, "int64", "int");
  }

  /**
   * W20-HF1: one top-level scalar foreign entry with explicit argument and
   * result reps (narrow {@code word8}/{@code word16}/{@code word32} and
   * signed {@code int8}/{@code int16}/{@code int32} downcalls take the same
   * {@code invokedynamic} shape as the {@code int64} lanes: {@code (J)J}).
   */
  private static Map<String, Object> scalarBindRep(String unit, String module, String fn,
      String label, int arity, String argRep, String resRep) {
    List<Object> params = new ArrayList<>();
    List<Object> callArgs = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      params.add(m("id", lid("a" + i, i), "reps", List.of(argRep)));
      callArgs.add(m("var", lid("a" + i, i)));
    }
    if (arity == 0) {
      // Admission refuses argument-less top-level closures (a function
      // value or CAF): carry one dummy parameter. The downcall itself
      // still takes zero value lanes and links bootstrapPlan0.
      params.add(m("id", lid("a0", 0), "reps", List.of(argRep)));
    }
    callArgs.add(voidToken());
    Map<String, Object> body =
        caseRep(foreignOp(label, "ccall", "unsafe", "static", callArgs, List.of(resRep)), resRep);
    return m("binder",
        m("exported", true, "id", gid(unit, module, fn), "reps", List.of("lifted")),
        "rhs", m("args", params, "body", body, "ccs", "dont-care", "free", List.of(),
            "kind", "closure", "type_reps", List.of(resRep), "update", "reentrant"));
  }

  /** W20-HF1: narrow reps covered by the indy-emission and leaf-binding checks. */
  private static final String[] NARROW_REPS =
      {"word8", "word16", "word32", "int8", "int16", "int32"};

  private static byte[] indyDoc(String module, boolean safeVariant, boolean addrVariant) {
    List<Object> binds = new ArrayList<>();
    if (!safeVariant && !addrVariant) {
      for (int k = 0; k <= 6; k++) {
        binds.add(scalarBind("main", module, "w20f" + k, "w20_indy_f" + k, k));
      }
      // W20-HF1: one arity-1 entry per narrow rep: the downcall takes the
      // same invokedynamic shape ((long) -> long) as the int64 lanes.
      for (String rep : NARROW_REPS) {
        binds.add(scalarBindRep("main", module, "w20n_" + rep, "w20_indy_n_" + rep, 1, rep, rep));
      }
    } else {
      // Safe-safety scalar shape: stays on the plan path (no indy).
      List<Object> params = List.of(m("id", lid("a0", 0), "reps", List.of("int64")));
      List<Object> callArgs =
          new ArrayList<>(List.of(m("var", lid("a0", 0)), voidToken()));
      Map<String, Object> body = caseInt(
          foreignOp("w20_safe_add", "ccall", "safe", "static", callArgs, List.of("int")));
      binds.add(m("binder",
          m("exported", true, "id", gid("main", module, "w20safe"), "reps", List.of("lifted")),
          "rhs", m("args", params, "body", body, "ccs", "dont-care", "free", List.of(),
              "kind", "closure", "type_reps", List.of("int"), "update", "reentrant")));
      // Pointer-lane unsafe shape: stays on the boxed plan path (no indy).
      List<Object> pparams = List.of(m("id", lid("p", 0), "reps", List.of("addr")));
      List<Object> pcallArgs =
          new ArrayList<>(List.of(m("var", lid("p", 0)), voidToken()));
      Map<String, Object> pbody =
          caseInt(foreignOp("w20_ptr_fn", "ccall", "unsafe", "static", pcallArgs, List.of("int")));
      binds.add(m("binder",
          m("exported", true, "id", gid("main", module, "w20ptr"), "reps", List.of("lifted")),
          "rhs", m("args", pparams, "body", pbody, "ccs", "dont-care", "free", List.of(),
              "kind", "closure", "type_reps", List.of("int"), "update", "reentrant")));
    }
    Map<String, Object> doc = m("bindings", List.of(m("binds", binds, "kind", "bind", "rec", false)),
        "constructors", List.of(), "externals",
        List.of(m("arity", 0, "details", "other",
            "id", m("entity", "binding", "module", "GHC.Internal.Prim", "name", "void#",
                "ns", "v", "unit", "ghc-internal"),
            "lf", "absent", "reps", List.of())),
        "format", "jstg",
        "interface", m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of()),
        "module", m("name", module, "unit", "main"), "opt", "-O0",
        "opt_flags", List.of("Opt_ForceRecomp"),
        "producer", m("frontend", "w20-check", "ghc", "9.14"),
        "profile", m("jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64",
            "profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "word_bits", 64),
        "requires", List.of("ffi"), "tycons", List.of(), "version", "2.0-draft");
    return Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  /** One emitted {@code invokedynamic} site: bootstrap owner/name and call type. */
  private record IndySite(ClassDesc owner, String name, MethodTypeDesc type) {}

  private static final ClassDesc FFI_BOOTSTRAP_OWNER =
      ClassDesc.of("ghcjvm.rts.FfiDowncallBootstrap");

  private static List<IndySite> indySites(byte[] bytes) throws Exception {
    List<IndySite> out = new ArrayList<>();
    ClassModel model = ClassFile.of().parse(bytes);
    for (MethodModel mm : model.methods()) {
      if (mm.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof InvokeDynamicInstruction indy) {
          DirectMethodHandleDesc bsm = indy.bootstrapMethod();
          out.add(new IndySite(bsm.owner(), bsm.methodName(),
              MethodTypeDesc.ofDescriptor(indy.type().stringValue())));
        }
      }
    }
    return out;
  }

  private static boolean hasInvokeTo(byte[] bytes, String owner, String name) throws Exception {
    ClassModel model = ClassFile.of().parse(bytes);
    for (MethodModel mm : model.methods()) {
      if (mm.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * Section A: {@code Codegen} emits {@code invokedynamic
   * FfiDowncallBootstrap} plus an inline {@code checkPostCall} on every
   * {@code ccall unsafe} scalar arity, keeps safe/pointer shapes on the plan
   * path, and every emitted class passes {@link Loader#check}.
   */
  private static void codegenIndy() throws Exception {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Path dir = Files.createTempDirectory("w20indy-");
    Path jstg = dir.resolve("W20IndyOk.jstg.json");
    Files.write(jstg, indyDoc("W20IndyOk", false, false));
    Map<String, byte[]> entries = Main.compile(List.of(jstg));
    List<String> classes = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        classes.add(e.getKey());
      }
    }
    check("w20-codegen-emitted", !classes.isEmpty(), "no class in " + entries.keySet());
    // Every arity 0..6 links through FfiDowncallBootstrap with the exact
    // zero-box (long x arity) -> long call type, followed by checkPostCall,
    // and no plan-call invoke remains anywhere in the module.
    boolean[] seenArity = new boolean[7];
    // W20-HF1: every scalar downcall in the module — the 7 int64 arities
    // plus the 6 narrow-rep arity-1 entries — emits an FFI-owner
    // longs-only long-return indy site. The narrow entries share
    // bootstrapPlan1/(J)J with the arity-1 int64 entry, so they are
    // counted rather than matched by name.
    int indyLongSites = 0;
    boolean sawCheckPostCall = false;
    boolean sawPlanCall = false;
    for (String key : classes) {
      byte[] bytes = entries.get(key);
      String blob = new String(bytes, StandardCharsets.ISO_8859_1);
      for (IndySite site : indySites(bytes)) {
        if (!FFI_BOOTSTRAP_OWNER.equals(site.owner())) {
          continue;
        }
        if (site.type().returnType().equals(ConstantDescs.CD_long)) {
          boolean longsOnly = true;
          for (ClassDesc p : site.type().parameterList()) {
            longsOnly &= p.equals(ConstantDescs.CD_long);
          }
          if (longsOnly) {
            indyLongSites++;
          }
        }
        for (int k = 0; k <= 6; k++) {
          if (site.name().equals("bootstrapPlan" + k) && site.type().parameterCount() == k
              && site.type().returnType().equals(ConstantDescs.CD_long)) {
            boolean longsOnly = true;
            for (ClassDesc p : site.type().parameterList()) {
              longsOnly &= p.equals(ConstantDescs.CD_long);
            }
            if (longsOnly) {
              seenArity[k] = true;
            }
          }
        }
      }
      sawCheckPostCall |= hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "checkPostCall");
      sawPlanCall |= hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeignPlan")
          || hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeignPlan0L")
          || hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeignPlan1L")
          || hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeignPlan2L")
          || hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeignPlan3L")
          || hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeignPlan4L")
          || hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeignPlan5L")
          || hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeignPlan6L")
          || hasInvokeTo(bytes, "ghcjvm/rts/MallocOps", "invokeForeign")
          || blob.contains("invokeForeignPlan");
      try {
        String internal = key.substring(0, key.length() - ".class".length());
        Loader.check(internal, internal, bytes);
      } catch (Loader.Rejected rej) {
        check("w20-codegen-loader-clean", false, key + ": " + rej.getMessage());
      }
    }
    check("w20-codegen-loader-clean", true, null);
    for (int k = 0; k <= 6; k++) {
      check("w20-codegen-indy-" + k, seenArity[k], "no (long x " + k + ") -> long indy site");
    }
    check("w20-codegen-check-post-call", sawCheckPostCall, "no checkPostCall after indy");
    check("w20-codegen-no-plan-call", !sawPlanCall, "scalar site stayed on the plan path");
    // W20-HF1: 7 int64 arities + 6 narrow-rep entries, all on the indy path.
    check("w20-codegen-indy-count", indyLongSites == 7 + NARROW_REPS.length,
        "expected " + (7 + NARROW_REPS.length) + " longs-only indy sites, saw " + indyLongSites);
    // Safe-safety and pointer-lane shapes keep the plan path (no indy).
    Path jstg2 = dir.resolve("W20LegacyOk.jstg.json");
    Files.write(jstg2, indyDoc("W20LegacyOk", true, true));
    Map<String, byte[]> entries2 = Main.compile(List.of(jstg2));
    boolean sawIndy = false;
    boolean sawPlan = false;
    for (Map.Entry<String, byte[]> e : entries2.entrySet()) {
      if (!e.getKey().endsWith(".class")) {
        continue;
      }
      for (IndySite site : indySites(e.getValue())) {
        sawIndy |= FFI_BOOTSTRAP_OWNER.equals(site.owner());
      }
      sawPlan |= hasInvokeTo(e.getValue(), "ghcjvm/rts/MallocOps", "invokeForeignPlan")
          || hasInvokeTo(e.getValue(), "ghcjvm/rts/MallocOps", "invokeForeign");
      try {
        String internal = e.getKey().substring(0, e.getKey().length() - ".class".length());
        Loader.check(internal, internal, e.getValue());
      } catch (Loader.Rejected rej) {
        check("w20-codegen-legacy-loader-clean", false, e.getKey() + ": " + rej.getMessage());
      }
    }
    check("w20-codegen-legacy-loader-clean", true, null);
    check("w20-codegen-legacy-no-indy", !sawIndy, "safe/pointer shape took the indy path");
    check("w20-codegen-legacy-plan-call", sawPlan, "safe/pointer shape lost its plan call");
  }

  // ---------------------------------------------------------- section B: bootstrap

  private static MethodType longType(int arity) {
    Class<?>[] params = new Class<?>[arity];
    java.util.Arrays.fill(params, long.class);
    return MethodType.methodType(long.class, params);
  }

  private static long callSiteLong(CallSite cs, long... args) throws Throwable {
    MethodHandle t = cs.getTarget();
    return switch (args.length) {
      case 0 -> (long) t.invokeExact();
      case 1 -> (long) t.invokeExact(args[0]);
      case 2 -> (long) t.invokeExact(args[0], args[1]);
      case 3 -> (long) t.invokeExact(args[0], args[1], args[2]);
      case 4 -> (long) t.invokeExact(args[0], args[1], args[2], args[3]);
      case 5 -> (long) t.invokeExact(args[0], args[1], args[2], args[3], args[4]);
      case 6 ->
        (long) t.invokeExact(args[0], args[1], args[2], args[3], args[4], args[5]);
      default -> throw new IllegalArgumentException("arity " + args.length);
    };
  }

  /**
   * Section B: the bootstrap binds verified leaves directly to the zero-box
   * {@code long} handle (the plan's own handle: a compile-time constant for
   * C2) for every arity {@code 0..6}, and unverified symbols to the zero-box
   * {@code invokeForeignPlan<N>L} adapter with identical errno semantics.
   */
  private static void bootstrapLink() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    long[] expected = {7L, 40L, 42L, 6L, 10L, 15L, 21L};
    long[][] argv = {{}, {13L}, {40L, 2L}, {1L, 2L, 3L}, {1L, 2L, 3L, 4L},
        {1L, 2L, 3L, 4L, 5L}, {1L, 2L, 3L, 4L, 5L, 6L}};
    for (int k = 0; k <= 6; k++) {
      String sym = "w20_f" + k;
      check("w20-verify-f" + k,
          ghcjvm.rts.StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(
              Path.of(System.getProperty("ghcjvm.user.libs")), sym),
          sym + " not a verified leaf");
      Object plan = MallocOps.resolveDowncallPlan(sym, intSig(k));
      check("w20-plan-leaf-" + k, plan != null && MallocOps.planIsVerifiedLeaf(plan),
          sym + " plan not a verified leaf");
      check("w20-plan-nostdio-" + k, plan != null && !MallocOps.planTouchesStdio(plan),
          sym + " plan touches stdio");
      check("w20-plan-unboxed-" + k,
          MallocOps.directUnboxedHandle(plan, k) != null, sym + " has no unboxed handle");
      CallSite cs = switch (k) {
        case 0 -> FfiDowncallBootstrap.bootstrapPlan0(lookup, sym, longType(0), intSig(0));
        case 1 -> FfiDowncallBootstrap.bootstrapPlan1(lookup, sym, longType(1), intSig(1));
        case 2 -> FfiDowncallBootstrap.bootstrapPlan2(lookup, sym, longType(2), intSig(2));
        case 3 -> FfiDowncallBootstrap.bootstrapPlan3(lookup, sym, longType(3), intSig(3));
        case 4 -> FfiDowncallBootstrap.bootstrapPlan4(lookup, sym, longType(4), intSig(4));
        case 5 -> FfiDowncallBootstrap.bootstrapPlan5(lookup, sym, longType(5), intSig(5));
        default -> FfiDowncallBootstrap.bootstrapPlan6(lookup, sym, longType(6), intSig(6));
      };
      check("w20-site-constant-" + k, cs instanceof ConstantCallSite,
          sym + " site is " + cs.getClass().getSimpleName());
      check("w20-site-direct-" + k,
          cs.getTarget() != null && cs.getTarget().equals(MallocOps.directUnboxedHandle(plan, k)),
          sym + " site did not bind the plan handle directly");
      check("w20-site-type-" + k,
          cs.getTarget() != null && cs.getTarget().type().equals(longType(k)),
          sym + " site type " + (cs.getTarget() == null ? "null" : cs.getTarget().type()));
      check("w20-call-direct-" + k, callSiteLong(cs, argv[k]) == expected[k],
          sym + "() wrong value");
    }
    // Unverified symbols: the zero-box adapter preserves errno semantics.
    Object pidPlan = MallocOps.resolveDowncallPlan("getpid", "->int32");
    check("w20-plan-getpid", pidPlan != null && !MallocOps.planIsVerifiedLeaf(pidPlan)
        && MallocOps.planTouchesStdio(pidPlan), "getpid plan shape");
    CallSite pidSite =
        FfiDowncallBootstrap.bootstrapPlan0(lookup, "getpid", longType(0), "->int32");
    check("w20-site-pid-constant", pidSite instanceof ConstantCallSite, "getpid site shape");
    check("w20-call-getpid", callSiteLong(pidSite) > 0L, "getpid() <= 0");
    Object labsPlan = MallocOps.resolveDowncallPlan("labs", "int64->int64");
    check("w20-plan-labs", labsPlan != null && !MallocOps.planIsVerifiedLeaf(labsPlan),
        "labs plan shape");
    CallSite labsSite =
        FfiDowncallBootstrap.bootstrapPlan1(lookup, "labs", longType(1), "int64->int64");
    DeviceErrno.set(0);
    check("w20-call-labs", callSiteLong(labsSite, -42L) == 42L, "labs(-42) != 42");
    check("w20-labs-errno-clean", DeviceErrno.get() == 0, "errno=" + DeviceErrno.get());
    // Loop-carrying (non-leaf) user functions take the adapter too.
    Object nl2Plan = MallocOps.resolveDowncallPlan("w20_nl2", "int64,int64->int64");
    check("w20-plan-nl2", nl2Plan != null && !MallocOps.planIsVerifiedLeaf(nl2Plan)
        && MallocOps.planTouchesStdio(nl2Plan), "nl2 plan shape");
    CallSite nl2Site = FfiDowncallBootstrap.bootstrapPlan2(lookup, "w20_nl2", longType(2),
        "int64,int64->int64");
    check("w20-site-nl2-constant", nl2Site instanceof ConstantCallSite, "nl2 site shape");
    check("w20-call-nl2", callSiteLong(nl2Site, 3L, 4L) == tri(6), "nl2(3,4) wrong");
    Object nl3Plan =
        MallocOps.resolveDowncallPlan("w20_nl3", "int64,int64,int64->int64");
    CallSite nl3Site = FfiDowncallBootstrap.bootstrapPlan3(lookup, "w20_nl3", longType(3),
        "int64,int64,int64->int64");
    check("w20-call-nl3", nl3Plan != null && callSiteLong(nl3Site, 2L, 3L, 4L) == tri(8),
        "nl3(2,3,4) wrong");
    Object nl4Plan =
        MallocOps.resolveDowncallPlan("w20_nl4", "int64,int64,int64,int64->int64");
    CallSite nl4Site = FfiDowncallBootstrap.bootstrapPlan4(lookup, "w20_nl4", longType(4),
        "int64,int64,int64,int64->int64");
    check("w20-call-nl4", nl4Plan != null && callSiteLong(nl4Site, 1L, 1L, 1L, 1L) == tri(3),
        "nl4 wrong");
    Object nl5Plan =
        MallocOps.resolveDowncallPlan("w20_nl5", "int64,int64,int64,int64,int64->int64");
    CallSite nl5Site = FfiDowncallBootstrap.bootstrapPlan5(lookup, "w20_nl5", longType(5),
        "int64,int64,int64,int64,int64->int64");
    check("w20-call-nl5", nl5Plan != null && callSiteLong(nl5Site, 1L, 1L, 1L, 1L, 1L) == tri(4),
        "nl5 wrong");
    Object nl6Plan = MallocOps.resolveDowncallPlan("w20_nl6",
        "int64,int64,int64,int64,int64,int64->int64");
    CallSite nl6Site = FfiDowncallBootstrap.bootstrapPlan6(lookup, "w20_nl6", longType(6),
        "int64,int64,int64,int64,int64,int64->int64");
    check("w20-call-nl6",
        nl6Plan != null && callSiteLong(nl6Site, 1L, 1L, 1L, 1L, 1L, 1L) == tri(5), "nl6 wrong");
    // errno capture through the adapter: the C function sets EINVAL.
    Object errnoPlan = MallocOps.resolveDowncallPlan("w20_touch_errno", "int64->int64");
    check("w20-plan-errno", errnoPlan != null && !MallocOps.planIsVerifiedLeaf(errnoPlan),
        "touch_errno plan shape");
    CallSite errnoSite = FfiDowncallBootstrap.bootstrapPlan1(lookup, "w20_touch_errno",
        longType(1), "int64->int64");
    DeviceErrno.set(0);
    check("w20-call-errno", callSiteLong(errnoSite, 41L) == 42L, "touch_errno(41) != 42");
    check("w20-errno-captured", DeviceErrno.get() == 22, "errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
    // Pointer lanes keep the boxed adapter with identical borrow semantics.
    CallSite ptrSite = FfiDowncallBootstrap.bootstrapPlan3(lookup, "memcmp",
        MethodType.methodType(Object.class, Object.class, Object.class, long.class),
        "addr,addr,word64->int32");
    check("w20-site-ptr-boxed", ptrSite instanceof ConstantCallSite, "memcmp site shape");
    check("w20-site-ptr-type",
        ptrSite.getTarget() != null && ptrSite.getTarget().type().equals(MethodType.methodType(
            Object.class, Object.class, Object.class, long.class)),
        "memcmp site type " + ptrSite.getTarget());
  }

  /**
   * W20-HF1: unsigned narrow returns are zero-extended (not sign-extended)
   * through the verified-leaf {@code ConstantCallSite} direct binding, and
   * signed narrow returns stay sign-extended. Every probe resolves its
   * plan, links {@code bootstrapPlan1} against the plan's own unboxed
   * handle (the exact direct-binding shape), and checks the boundary
   * values plus the 10,000-call {@code bench_transform} accumulation.
   */
  private static void narrowReturns() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    narrowIdentity(lookup, "w20_u8id", "word8",
        new long[] {0x00L, 0x7fL, 0x80L, 0xffL},
        new long[] {0L, 127L, 128L, 255L});
    narrowIdentity(lookup, "w20_u16id", "word16",
        new long[] {0x0000L, 0x7fffL, 0x8000L, 0xffffL},
        new long[] {0L, 32767L, 32768L, 65535L});
    narrowIdentity(lookup, "w20_u32id", "word32",
        new long[] {0x00000000L, 0x7fffffffL, 0x80000000L, 0xffffffffL},
        new long[] {0L, 2147483647L, 2147483648L, 4294967295L});
    narrowIdentity(lookup, "w20_i8id", "int8",
        new long[] {-1L, -128L}, new long[] {-1L, -128L});
    narrowIdentity(lookup, "w20_i16id", "int16",
        new long[] {-1L, -32768L}, new long[] {-1L, -32768L});
    narrowIdentity(lookup, "w20_i32id", "int32",
        new long[] {-1L, (long) Integer.MIN_VALUE},
        new long[] {-1L, (long) Integer.MIN_VALUE});
    benchTransformSum(lookup);
  }

  /**
   * W20-HF1: one arity-1 narrow identity through the verified-leaf direct
   * path. {@code args} double as the return-value probes (identity), so
   * the checked values also exercise narrow *parameter* narrowing on the
   * direct handle.
   */
  private static void narrowIdentity(MethodHandles.Lookup lookup, String sym, String rep,
      long[] args, long[] want) throws Throwable {
    String sig = rep + "->" + rep;
    check("w20-narrow-verify-" + sym,
        ghcjvm.rts.StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(
            Path.of(System.getProperty("ghcjvm.user.libs")), sym),
        sym + " not a verified leaf");
    Object plan = MallocOps.resolveDowncallPlan(sym, sig);
    check("w20-narrow-leaf-" + sym, plan != null && MallocOps.planIsVerifiedLeaf(plan),
        sym + " plan not a verified leaf");
    check("w20-narrow-nostdio-" + sym,
        plan != null && !MallocOps.planTouchesStdio(plan),
        sym + " plan touches stdio");
    CallSite cs = FfiDowncallBootstrap.bootstrapPlan1(lookup, sym, longType(1), sig);
    check("w20-narrow-site-constant-" + sym, cs instanceof ConstantCallSite,
        sym + " site is " + cs.getClass().getSimpleName());
    check("w20-narrow-site-direct-" + sym,
        cs.getTarget() != null && cs.getTarget().equals(MallocOps.directUnboxedHandle(plan, 1)),
        sym + " site did not bind the plan handle directly");
    check("w20-narrow-site-type-" + sym,
        cs.getTarget() != null && cs.getTarget().type().equals(longType(1)),
        sym + " site type " + (cs.getTarget() == null ? "null" : cs.getTarget().type()));
    for (int i = 0; i < args.length; i++) {
      long got = callSiteLong(cs, args[i]);
      check("w20-narrow-direct-" + sym + "-" + args[i], got == want[i],
          sym + "(" + args[i] + ") direct answered " + got + ", want " + want[i]);
      // The unboxed plan adapter agrees (its & wordResMask is now a
      // second, idempotent layer over the in-handle mask).
      long via = MallocOps.invokeForeignPlan1L(plan, sym, sig, args[i]);
      check("w20-narrow-plan1l-" + sym + "-" + args[i], via == want[i],
          sym + "(" + args[i] + ") plan1L answered " + via + ", want " + want[i]);
      Object boxed = MallocOps.invokeForeign(sym, sig, new Object[] {args[i]});
      long back = boxed instanceof Number n ? n.longValue() : Long.MIN_VALUE;
      check("w20-narrow-boxed-" + sym + "-" + args[i], back == want[i],
          sym + "(" + args[i] + ") boxed answered " + boxed + ", want " + want[i]);
    }
  }

  /**
   * W20-HF1: {@code bench_transform} is the tier-3 {@code unsafe-downcall}
   * kernel ({@code Word32 -> Word32}). Summed as unsigned {@code Word32 ->
   * Int64} over 10,000 calls with successive inputs starting at seed
   * 670615 through the verified-leaf direct binding, the total is exactly
   * {@code 21_475_849_766_360L} (the sign-extending bug answered {@code
   * 1_013_286_360L}). A pure-Java unsigned-32-bit oracle pins the constant
   * independently of the FFI.
   */
  private static void benchTransformSum(MethodHandles.Lookup lookup) throws Throwable {
    String sym = "bench_transform";
    String sig = "word32->word32";
    check("w20-bench-verify",
        ghcjvm.rts.StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(
            Path.of(System.getProperty("ghcjvm.user.libs")), sym),
        sym + " not a verified leaf");
    Object plan = MallocOps.resolveDowncallPlan(sym, sig);
    check("w20-bench-leaf", plan != null && MallocOps.planIsVerifiedLeaf(plan),
        sym + " plan not a verified leaf");
    CallSite cs = FfiDowncallBootstrap.bootstrapPlan1(lookup, sym, longType(1), sig);
    check("w20-bench-site-constant", cs instanceof ConstantCallSite,
        sym + " site is " + cs.getClass().getSimpleName());
    check("w20-bench-site-direct",
        cs.getTarget() != null && cs.getTarget().equals(MallocOps.directUnboxedHandle(plan, 1)),
        sym + " site did not bind the plan handle directly");
    long oracle = 0L;
    for (int i = 0; i < 10_000; i++) {
      oracle += ((670615L + i) * 2654435761L + 1013904223L) & 0xffffffffL;
    }
    check("w20-bench-oracle", oracle == 21_475_849_766_360L, "oracle=" + oracle);
    long total = 0L;
    for (int i = 0; i < 10_000; i++) {
      total += callSiteLong(cs, 670615L + i);
    }
    check("w20-bench-ffi-sum", total == 21_475_849_766_360L, "ffi sum=" + total);
    check("w20-bench-ffi-oracle-agree", total == oracle,
        "ffi sum=" + total + " oracle=" + oracle);
  }

  /**
   * INV-RTS-002: the inline post-call poll observes a pending {@code
   * f.raised} async exception (and scheduler exit requests) immediately.
   */
  private static void asyncDelivery() {
    Fiber fresh = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    check("w20-postcall-clean", MallocOps.checkPostCall(fresh) == 0, "fresh fiber polls nonzero");
    check("w20-postcall-null", MallocOps.checkPostCall(null) == 0, "null fiber polls nonzero");
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.raised = new HsException(HsException.USER, "w20-probe");
    check("w20-postcall-raised", MallocOps.checkPostCall(f) == Abi.RAISE,
        "pending async exception not delivered, status=" + MallocOps.checkPostCall(f));
    f.raised = null;
    check("w20-postcall-cleared", MallocOps.checkPostCall(f) == 0, "cleared fiber polls nonzero");
  }

  /**
   * Section C: verified-leaf downcalls bump no C-stdio epoch (both marks
   * elided: {@code plan.touchesStdio == false}); unverified C calls still
   * bump it.
   */
  private static void stdioElision() throws Throwable {
    Object leaf = MallocOps.resolveDowncallPlan("w20_f2", "int64,int64->int64");
    check("w20-stdio-leaf-plan",
        leaf != null && MallocOps.planIsVerifiedLeaf(leaf) && !MallocOps.planTouchesStdio(leaf),
        "w20_f2 plan shape");
    long before = MallocOps.stdioDirtyCount();
    long r = MallocOps.invokeForeignPlan2L(leaf, "w20_f2", "int64,int64->int64", 40L, 2L);
    check("w20-stdio-leaf-value", r == 42L, "w20_f2(40,2)=" + r);
    check("w20-stdio-leaf-clean", MallocOps.stdioDirtyCount() == before,
        "verified leaf bumped stdioDirty by " + (MallocOps.stdioDirtyCount() - before));
    Object boxed = MallocOps.invokeForeign("w20_f2", "int64,int64->int64",
        new Object[] {40L, 2L});
    check("w20-stdio-leaf-boxed",
        boxed instanceof Number n && n.longValue() == 42L
            && MallocOps.stdioDirtyCount() == before,
        "boxed verified leaf bumped stdioDirty or wrong value " + boxed);
    Object noisy = MallocOps.resolveDowncallPlan("w20_touch_errno", "int64->int64");
    check("w20-stdio-noisy-plan",
        noisy != null && !MallocOps.planIsVerifiedLeaf(noisy)
            && MallocOps.planTouchesStdio(noisy),
        "touch_errno plan shape");
    long beforeNoisy = MallocOps.stdioDirtyCount();
    Object er = MallocOps.invokeForeign("w20_touch_errno", "int64->int64", new Object[] {41L});
    check("w20-stdio-noisy-value",
        er instanceof Number n && n.longValue() == 42L, "touch_errno(41)=" + er);
    check("w20-stdio-noisy-dirty", MallocOps.stdioDirtyCount() > beforeNoisy,
        "unverified call did not bump stdioDirty");
    DeviceErrno.set(0);
  }

  // ---------------------------------------------------------- section D: mem intrinsics

  private static long memcmpCall(Object a, Object b, long n) {
    Object r = MallocOps.invokeForeign("memcmp", "addr,addr,word64->int32",
        new Object[] {a, b, n});
    if (!(r instanceof Number num)) {
      throw new IllegalStateException("memcmp answered " + r);
    }
    return num.longValue();
  }

  private static void memcpyCall(Object dst, Object src, long n) {
    MallocOps.invokeForeign("memcpy", "addr,addr,word64->void", new Object[] {dst, src, n});
  }

  private static void memmoveCall(Object dst, Object src, long n) {
    MallocOps.invokeForeign("memmove", "addr,addr,word64->void", new Object[] {dst, src, n});
  }

  private static void memsetCall(Object dst, long c, long n) {
    MallocOps.invokeForeign("memset", "addr,int32,word64->void",
        new Object[] {dst, c, n});
  }

  private static byte[] nativeBytes(NativeSegment seg, long off, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(off + i);
    }
    return out;
  }

  private static void fillNative(NativeSegment seg, long off, int n, int seed) {
    for (int i = 0; i < n; i++) {
      seg.setByte(off + i, (byte) ((i * 31 + seed) & 0xFF));
    }
  }

  private static ByteArray freshHeap(int n, int seed) {
    ByteArray ba = new ByteArray(n);
    for (int i = 0; i < n; i++) {
      ByteArrayOps.writeWord8(ba, i, (i * 31 + seed) & 0xFFL);
    }
    return ba;
  }

  /**
   * Section D: exhaustive small {@code memcmp} (unsigned {@code 0x80 vs
   * 0x7F} order, lengths {@code 0..65}, alignments {@code 0..7}) over
   * native/heap/static carriers against the independent
   * {@code Arrays.compareUnsigned} oracle; overlapping {@code
   * memcpy}/{@code memmove}; {@code memset} byte conversion; errno/stdio
   * neutrality; and small-vs-bulk refusal parity.
   */
  private static void memIntrinsics() {
    // The intrinsic gate: genuine system-libc symbols resolve direct even
    // with a user library loaded (a library that merely re-exports libc
    // does not shadow it; a divergent definition would).
    Object memcmpPlan = MallocOps.resolveDowncallPlan("memcmp", "addr,addr,word64->int32");
    check("w20-mem-plan-direct", MallocOps.planSmallMemDirect(memcmpPlan),
        "memcmp plan not direct");
    Object memcpyPlan = MallocOps.resolveDowncallPlan("memcpy", "addr,addr,word64->void");
    check("w20-memcpy-plan-direct", MallocOps.planSmallMemDirect(memcpyPlan),
        "memcpy plan not direct");
    Object memsetPlan = MallocOps.resolveDowncallPlan("memset", "addr,int32,word64->void");
    check("w20-memset-plan-direct", MallocOps.planSmallMemDirect(memsetPlan),
        "memset plan not direct");
    Object memmovePlan = MallocOps.resolveDowncallPlan("memmove", "addr,addr,word64->void");
    check("w20-memmove-plan-direct", MallocOps.planSmallMemDirect(memmovePlan),
        "memmove plan not direct");
    memcmpNative();
    memcmpHeapAndStatic();
    memcpyMemmove();
    memset();
    memNeutrality();
    memRefusals();
  }

  private static void memcmpNative() {
    NativeSegment sa = new NativeSegment(80);
    NativeSegment sb = new NativeSegment(80);
    try {
      int checked = 0;
      for (int align = 0; align < 8; align++) {
        for (int n = 0; n <= 65; n++) {
          fillNative(sa, align, n, 7);
          fillNative(sb, align, n, 7);
          Addr a = sa.addr(align);
          Addr b = sb.addr(align);
          byte[] ea = nativeBytes(sa, align, n);
          byte[] eb = nativeBytes(sb, align, n);
          // Equal spans compare zero (unsigned oracle agrees).
          check("w20-memcmp-eq-a" + align + "-n" + n, memcmpCall(a, b, n) == 0L,
              "native equal compares nonzero");
          checked++;
          if (n == 0) {
            continue;
          }
          for (int pos : new int[] {0, n - 1}) {
            // Unsigned order: 0x80 sorts AFTER 0x7F (signed would invert).
            sa.setByte(align + pos, (byte) 0x80);
            sb.setByte(align + pos, (byte) 0x7F);
            int want =
                java.util.Arrays.compareUnsigned(nativeBytes(sa, align, n), 0, n,
                    nativeBytes(sb, align, n), 0, n);
            long got = memcmpCall(a, b, n);
            check("w20-memcmp-u80-pos" + pos + "-a" + align + "-n" + n,
                Long.signum(got) == Integer.signum(want) && got > 0L,
                "0x80 vs 0x7F at " + pos + ": got " + got + " want sign " + want);
            checked++;
            sa.setByte(align + pos, (byte) 0x7F);
            sb.setByte(align + pos, (byte) 0x80);
            int wantRev =
                java.util.Arrays.compareUnsigned(nativeBytes(sa, align, n), 0, n,
                    nativeBytes(sb, align, n), 0, n);
            long gotRev = memcmpCall(a, b, n);
            check("w20-memcmp-u7f-pos" + pos + "-a" + align + "-n" + n,
                Long.signum(gotRev) == Integer.signum(wantRev) && gotRev < 0L,
                "0x7F vs 0x80 at " + pos + ": got " + gotRev + " want sign " + wantRev);
            checked++;
            // Restore equality for the next position.
            sa.setByte(align + pos, ea[pos]);
            sb.setByte(align + pos, eb[pos]);
          }
          if (!java.util.Arrays.equals(ea, eb)) {
            check("w20-memcmp-restore-a" + align + "-n" + n, false, "restore failed");
          }
        }
      }
      System.out.println("ok w20-memcmp-native-sweep (" + checked + " native compares)");
    } finally {
      sa.close();
      sb.close();
    }
  }

  private static void memcmpHeapAndStatic() {
    int checked = 0;
    for (int n = 0; n <= 65; n++) {
      ByteArray ha = freshHeap(Math.max(n, 1), 11);
      ByteArray hb = freshHeap(Math.max(n, 1), 11);
      check("w20-memcmp-heap-eq-n" + n, memcmpCall(ha, hb, n) == 0L, "heap equal nonzero");
      checked++;
      if (n > 0) {
        ByteArrayOps.writeWord8(ha, n - 1, 0x80L);
        ByteArrayOps.writeWord8(hb, n - 1, 0x7FL);
        check("w20-memcmp-heap-u80-n" + n, memcmpCall(ha, hb, n) > 0L, "heap 0x80 not greater");
        checked++;
        ByteArrayOps.writeWord8(ha, n - 1, 0x7FL);
        ByteArrayOps.writeWord8(hb, n - 1, 0x80L);
        check("w20-memcmp-heap-u7f-n" + n, memcmpCall(ha, hb, n) < 0L, "heap 0x7F not smaller");
        checked++;
      }
      check("w20-memcmp-heap-unpinned-n" + n, !ha.isPinned() && !hb.isPinned(),
          "heap compare pinned");
      // Frozen sources stay read-eligible with identical values.
      ByteArray fa = ha.freeze();
      ByteArray fb = hb.freeze();
      check("w20-memcmp-frozen-n" + n, memcmpCall(fa, fb, n) == memcmpCall(ha, hb, n),
          "frozen differs");
      checked++;
      // STATIC literal, including the NUL terminator one past the payload.
      byte[] payload = new byte[Math.max(n, 1)];
      for (int i = 0; i < payload.length; i++) {
        payload[i] = (byte) ((i * 31 + 11) & 0xFF);
      }
      Addr s = Addr.staticBytes(payload);
      check("w20-memcmp-static-eq-n" + n, memcmpCall(s, s, n) == 0L, "static self nonzero");
      checked++;
      if (n > 0 && n <= payload.length) {
        byte[] other = payload.clone();
        other[n - 1] ^= (byte) 0xFF;
        Addr t = Addr.staticBytes(other);
        int want = java.util.Arrays.compareUnsigned(payload, 0, n, other, 0, n);
        long got = memcmpCall(s, t, n);
        check("w20-memcmp-static-diff-n" + n,
            Long.signum(got) == Integer.signum(want)
                && (want == 0) == (got == 0L),
            "static diff got " + got + " want sign " + want);
        checked++;
      }
    }
    // The NUL terminator itself reads as 0.
    Addr ab = Addr.staticBytes(new byte[] {'a', 'b'});
    check("w20-memcmp-static-nul", memcmpCall(ab, ab, 3) == 0L, "NUL self-compare nonzero");
    // W20-HF2: non-zero token offset via plusAddr# over a STATIC table (e.g.
    // Data.ByteString.singleton1 + 10# == '\n' in shootout/fasta): byte, word,
    // bulk (>64B), and NUL-terminated slices must honour Addr.token, never read
    // from index 0.
    byte[] table = new byte[256];
    for (int i = 0; i < 256; i++) {
      table[i] = (byte) i;
    }
    Addr tableAddr = Addr.staticBytes(table);
    NativeSegment nlSeg = new NativeSegment(80);
    try {
      memcpyCall(nlSeg.addr(0), tableAddr.plus(10), 1);
      check("w20-memcpy-static-plus10-nl", nlSeg.getByte(0) == (byte) '\n',
          "singleton1+10 copied " + nlSeg.getByte(0) + ", want 10 ('\\n')");
      memcpyCall(nlSeg.addr(0), tableAddr.plus(37), 9);
      boolean wordSliceOk = true;
      for (int i = 0; i < 9; i++) {
        wordSliceOk &= nlSeg.getByte(i) == (byte) (37 + i);
      }
      check("w20-memcpy-static-plus37-word", wordSliceOk, "STATIC plus37 9B copy mismatch");
      memcpyCall(nlSeg.addr(0), tableAddr.plus(100), 70);
      boolean bulkSliceOk = true;
      for (int i = 0; i < 70; i++) {
        bulkSliceOk &= nlSeg.getByte(i) == (byte) (100 + i);
      }
      check("w20-memcpy-static-plus100-bulk", bulkSliceOk, "STATIC plus100 70B bulk copy mismatch");
      check("w20-memcmp-static-plus100-bulk",
          memcmpCall(nlSeg.addr(0), tableAddr.plus(100), 70) == 0L,
          "STATIC plus100 70B memcmp mismatch");
      memcpyCall(nlSeg.addr(0), tableAddr.plus(250), 7);
      boolean nulTailOk = nlSeg.getByte(6) == 0;
      for (int i = 0; i < 6; i++) {
        nulTailOk &= nlSeg.getByte(i) == (byte) (250 + i);
      }
      check("w20-memcpy-static-plus250-nultail", nulTailOk,
          "STATIC plus250 NUL-tail copy mismatch");
    } finally {
      nlSeg.close();
    }
    System.out.println("ok w20-memcmp-heap-static-sweep (" + checked + " compares)");
  }

  private static void memcpyMemmove() {
    int checked = 0;
    for (int align = 0; align < 8; align++) {
      for (int n = 0; n <= 65; n++) {
        NativeSegment src = new NativeSegment(align + n + 8);
        NativeSegment dst = new NativeSegment(align + n + 8);
        try {
          fillNative(src, align, n, 21);
          for (int i = 0; i < align + n + 8; i++) {
            dst.setByte(i, (byte) 0xA5);
          }
          memcpyCall(dst.addr(align), src.addr(align), n);
          boolean landed = true;
          for (int i = 0; i < n; i++) {
            if (dst.getByte(align + i) != src.getByte(align + i)) {
              landed = false;
              break;
            }
          }
          check("w20-memcpy-land-a" + align + "-n" + n, landed, "bytes did not land");
          checked++;
          // Guard bytes around the span are untouched.
          boolean guards = true;
          for (int i = 0; i < align; i++) {
            guards &= dst.getByte(i) == (byte) 0xA5;
          }
          for (int i = align + n; i < align + n + 8; i++) {
            guards &= dst.getByte(i) == (byte) 0xA5;
          }
          check("w20-memcpy-guards-a" + align + "-n" + n, guards, "guard bytes clobbered");
          checked++;
          // Overlapping forward move [off,off+n) -> [off+1,off+1+n).
          NativeSegment ov = new NativeSegment(n + 9);
          try {
            fillNative(ov, 1, n + 1, 33);
            byte[] before = nativeBytes(ov, 0, n + 9);
            byte[] expect = before.clone();
            System.arraycopy(expect, 1, expect, 2, n);
            memmoveCall(ov.addr(2), ov.addr(1), n);
            byte[] after = nativeBytes(ov, 0, n + 9);
            check("w20-memmove-fwd-a" + align + "-n" + n,
                java.util.Arrays.equals(expect, after), "forward overlap wrong");
            checked++;
            // Overlapping backward move [off+1,off+1+n) -> [off,off+n).
            fillNative(ov, 1, n + 1, 33);
            before = nativeBytes(ov, 0, n + 9);
            expect = before.clone();
            System.arraycopy(expect, 2, expect, 1, n);
            memmoveCall(ov.addr(1), ov.addr(2), n);
            after = nativeBytes(ov, 0, n + 9);
            check("w20-memmove-bwd-a" + align + "-n" + n,
                java.util.Arrays.equals(expect, after), "backward overlap wrong");
            checked++;
          } finally {
            ov.close();
          }
        } finally {
          src.close();
          dst.close();
        }
      }
    }
    // Fresh heap pairs take the zero-pin intrinsic with identical values.
    for (int n : new int[] {0, 1, 7, 8, 9, 18, 63, 64, 65}) {
      ByteArray hs = freshHeap(Math.max(n, 1), 41);
      ByteArray hd = freshHeap(Math.max(n, 1), 0);
      memcpyCall(hd, hs, n);
      boolean same = true;
      for (int i = 0; i < n; i++) {
        if (ByteArrayOps.indexWord8(hd, i) != ByteArrayOps.indexWord8(hs, i)) {
          same = false;
          break;
        }
      }
      check("w20-memcpy-heap-n" + n, same, "heap copy wrong");
      check("w20-memcpy-heap-unpinned-n" + n, !hd.isPinned() && !hs.isPinned(),
          "heap copy pinned");
    }
    System.out.println("ok w20-memcpy-memmove-sweep (" + checked + " copies)");
  }

  private static void memset() {
    int checked = 0;
    for (int align = 0; align < 8; align++) {
      for (int n = 0; n <= 65; n++) {
        for (long c : new long[] {0L, 1L, 0x7FL, 0x80L, 0xFFL, 0x1FFL, -1L}) {
          NativeSegment seg = new NativeSegment(align + n + 8);
          try {
            for (int i = 0; i < align + n + 8; i++) {
              seg.setByte(i, (byte) 0x5A);
            }
            memsetCall(seg.addr(align), c, n);
            byte want = (byte) (c & 0xFFL);
            boolean painted = true;
            for (int i = 0; i < n; i++) {
              if (seg.getByte(align + i) != want) {
                painted = false;
                break;
              }
            }
            boolean guards = true;
            for (int i = 0; i < align; i++) {
              guards &= seg.getByte(i) == (byte) 0x5A;
            }
            for (int i = align + n; i < align + n + 8; i++) {
              guards &= seg.getByte(i) == (byte) 0x5A;
            }
            if (!(painted && guards)) {
              check("w20-memset-a" + align + "-n" + n + "-c" + c, false,
                  "painted=" + painted + " guards=" + guards);
            }
            checked++;
          } finally {
            seg.close();
          }
        }
      }
    }
    check("w20-memset-sweep", true, null);
    System.out.println("ok w20-memset-sweep (" + checked + " fills)");
    // Heap destination paints without pinning.
    ByteArray paint = freshHeap(64, 0);
    memsetCall(paint, 0x41L, 64);
    boolean painted = true;
    for (int i = 0; i < 64; i++) {
      if (ByteArrayOps.indexWord8(paint, i) != 0x41L) {
        painted = false;
        break;
      }
    }
    check("w20-memset-heap", painted && !paint.isPinned(), "heap fill wrong or pinned");
  }

  /** mem intrinsics touch neither errno nor the C-stdio epoch. */
  private static void memNeutrality() {
    NativeSegment seg = new NativeSegment(72);
    try {
      fillNative(seg, 0, 72, 5);
      DeviceErrno.set(33);
      long dirty = MallocOps.stdioDirtyCount();
      check("w20-mem-neutral-cmp", memcmpCall(seg.addr(0), seg.addr(0), 65L) == 0L,
          "self-compare nonzero");
      memcpyCall(seg.addr(8), seg.addr(0), 64L);
      memsetCall(seg.addr(0), 0x77L, 8L);
      check("w20-mem-neutral-errno", DeviceErrno.get() == 33, "errno=" + DeviceErrno.get());
      check("w20-mem-neutral-stdio", MallocOps.stdioDirtyCount() == dirty, "stdio bumped");
    } finally {
      seg.close();
      DeviceErrno.set(0);
    }
  }

  private static String memRefuse(Object a, Object b, long n, String op) {
    try {
      switch (op) {
        case "memcmp" -> memcmpCall(a, b, n);
        case "memcpy" -> memcpyCall(a, b, n);
        case "memmove" -> memmoveCall(a, b, n);
        case "memset" -> memsetCall(a, 0x41L, n);
        default -> throw new IllegalArgumentException(op);
      }
      return "ok";
    } catch (Throwable t) {
      StringBuilder chain = new StringBuilder(t.getClass().getName());
      if (t.getMessage() != null) {
        chain.append("(").append(t.getMessage()).append(")");
      }
      for (Throwable c = t.getCause(); c != null && chain.length() < 400; c = c.getCause()) {
        chain.append(" <- ").append(c.getClass().getName());
        if (c.getMessage() != null) {
          chain.append("(").append(c.getMessage()).append(")");
        }
      }
      return chain.toString();
    }
  }

  /**
   * Small-vs-bulk refusal parity: out-of-bounds native spans and
   * closed segments refuse identically at {@code n <= 64} and {@code n >
   * 64}; frozen destinations stay unmutated without throwing on both paths.
   */
  private static void memRefusals() {
    NativeSegment seg = new NativeSegment(72);
    try {
      fillNative(seg, 0, 72, 9);
      Addr base = seg.addr(64);
      // Overrun by one: small (n=8 over an 8-byte tail at off 68) and bulk.
      String small = memRefuse(base.plus(4), seg.addr(0), 8L, "memcmp");
      String bulk = memRefuse(base.plus(4), seg.addr(0), 70L, "memcmp");
      check("w20-refuse-oob-small", small.contains("IndexOutOfBoundsException"),
          "small oob answered " + small);
      check("w20-refuse-oob-bulk", bulk.contains("IndexOutOfBoundsException"),
          "bulk oob answered " + bulk);
      String smallCp = memRefuse(seg.addr(0), base.plus(4), 8L, "memcpy");
      String bulkCp = memRefuse(seg.addr(0), base.plus(4), 70L, "memcpy");
      check("w20-refuse-oob-cp-small", smallCp.contains("IndexOutOfBoundsException"),
          "small oob copy answered " + smallCp);
      check("w20-refuse-oob-cp-bulk", bulkCp.contains("IndexOutOfBoundsException"),
          "bulk oob copy answered " + bulkCp);
      // NULL with nonzero length fails closed on both paths.
      String nullSmall = memRefuse(null, seg.addr(0), 8L, "memcmp");
      String nullBulk = memRefuse(null, seg.addr(0), 70L, "memcmp");
      check("w20-refuse-null-small", nullSmall.contains("IndexOutOfBoundsException"),
          "small NULL answered " + nullSmall);
      check("w20-refuse-null-bulk", nullBulk.contains("IndexOutOfBoundsException"),
          "bulk NULL answered " + nullBulk);
    } finally {
      seg.close();
    }
    // Closed segments: the legacy path refuses (fail closed) identically.
    NativeSegment dead = new NativeSegment(72);
    fillNative(dead, 0, 72, 9);
    Addr deadAddr = dead.addr(0);
    dead.close();
    String deadSmall = memRefuse(deadAddr, deadAddr, 8L, "memcmp");
    String deadBulk = memRefuse(deadAddr, deadAddr, 70L, "memcmp");
    check("w20-refuse-closed-small", deadSmall.contains("use-after-close"),
        "small closed answered " + deadSmall);
    check("w20-refuse-closed-bulk", deadBulk.contains("use-after-close"),
        "bulk closed answered " + deadBulk);
    // Frozen destinations: no throw, no mutation, on both paths.
    for (long n : new long[] {8L, 70L}) {
      ByteArray frozenDst = freshHeap(72, 3).freeze();
      ByteArray src = freshHeap(72, 4);
      long[] before = new long[72];
      for (int i = 0; i < 72; i++) {
        before[i] = ByteArrayOps.indexWord8(frozenDst, i);
      }
      String outcome;
      try {
        memcpyCall(frozenDst, src, n);
        memsetCall(frozenDst, 0x5AL, n);
        outcome = "ok";
      } catch (Throwable t) {
        outcome = t.toString();
      }
      boolean clean = true;
      for (int i = 0; i < 72; i++) {
        if (ByteArrayOps.indexWord8(frozenDst, i) != before[i]) {
          clean = false;
          break;
        }
      }
      check("w20-refuse-frozen-n" + n, "ok".equals(outcome) && clean,
          "n=" + n + " outcome=" + outcome + " clean=" + clean);
    }
  }

  // ---------------------------------------------------------- section E: Loader

  /**
   * One hand-built carrier class with a single {@code invokedynamic} site
   * (stack-correct shape mirroring the compiler's emission): the bootstrap
   * static arguments ride as {@code ConstantDesc}s.
   */
  private static byte[] indyClass(String bsmOwner, String bootName, String methodDesc,
      String indyName, String callDesc,
      List<? extends java.lang.constant.ConstantDesc> bsmArgs) {
    DirectMethodHandleDesc bsm = java.lang.constant.MethodHandleDesc.ofMethod(
        DirectMethodHandleDesc.Kind.STATIC, ClassDesc.of(bsmOwner.replace('/', '.')), bootName,
        MethodTypeDesc.ofDescriptor(methodDesc));
    MethodTypeDesc callType = MethodTypeDesc.ofDescriptor(callDesc);
    DynamicCallSiteDesc dcsd = DynamicCallSiteDesc.of(bsm, indyName, callType,
        bsmArgs.toArray(new java.lang.constant.ConstantDesc[0]));
    return ClassFile.of()
        .build(ClassDesc.of("hs.w20.W20FfiProbe"), clb -> {
          clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
          clb.withMethodBody("run", callType,
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cob -> {
                int slot = 0;
                for (int i = 0; i < callType.parameterCount(); i++) {
                  cob.lload(slot);
                  slot += 2;
                }
                cob.invokedynamic(dcsd);
                cob.lreturn();
              });
        });
  }

  private static String loaderVerdict(String internal, byte[] bytes) {
    try {
      Loader.check(internal, internal, bytes);
      return null;
    } catch (Loader.Rejected rej) {
      return String.valueOf(rej.getMessage());
    }
  }

  /**
   * Section E: {@link Loader} accepts the exact {@code invokedynamic
   * FfiDowncallBootstrap} shape the compiler emits (one {@code String}
   * static argument, zero guest handles) and refuses forged variants.
   */
  private static void loaderFfi() throws Exception {
    String internal = "hs/w20/W20FfiProbe";
    byte[] clean = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan0",
        FfiDowncallBootstrap.BOOTSTRAP_DESC, "w20_probe_fn", "()J", List.of("->int64"));
    check("w20-loader-ffi-accept", loaderVerdict(internal, clean) == null,
        loaderVerdict(internal, clean));
    // Empty bootstrap arguments: refused.
    byte[] noArgs = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan0",
        FfiDowncallBootstrap.BOOTSTRAP_DESC, "w20_probe_fn", "()J", List.of());
    check("w20-loader-ffi-noargs-refused", loaderVerdict(internal, noArgs) != null,
        "empty bsm args accepted");
    // Non-String (int) bootstrap argument: refused.
    byte[] intArg = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan0",
        FfiDowncallBootstrap.BOOTSTRAP_DESC, "w20_probe_fn", "()J",
        List.<java.lang.constant.ConstantDesc>of(7));
    check("w20-loader-ffi-intarg-refused", loaderVerdict(internal, intArg) != null,
        "int bsm arg accepted");
    // Guest MethodHandle argument: refused (zero guest handles allowed).
    byte[] handleArg = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan0",
        FfiDowncallBootstrap.BOOTSTRAP_DESC, "w20_probe_fn", "()J",
        List.of(java.lang.constant.MethodHandleDesc.ofMethod(DirectMethodHandleDesc.Kind.STATIC,
            ClassDesc.of("hs.w20.W20FfiProbe"), "evil",
            MethodTypeDesc.ofDescriptor("()V"))));
    check("w20-loader-ffi-handle-refused", loaderVerdict(internal, handleArg) != null,
        "handle bsm arg accepted");
    // Forged bootstrap owner: refused.
    byte[] forgedOwner = indyClass("ghcjvm/rts/Evil", "bootstrapPlan0",
        FfiDowncallBootstrap.BOOTSTRAP_DESC, "w20_probe_fn", "()J", List.of("->int64"));
    check("w20-loader-ffi-owner-refused", loaderVerdict(internal, forgedOwner) != null,
        "forged owner accepted");
    // Forged bootstrap name: refused.
    byte[] forgedName = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapEvil",
        FfiDowncallBootstrap.BOOTSTRAP_DESC, "w20_probe_fn", "()J", List.of("->int64"));
    check("w20-loader-ffi-name-refused", loaderVerdict(internal, forgedName) != null,
        "forged name accepted");
    linkAndRunFfi();
  }

  /**
   * True end-to-end: define hand-built {@code invokedynamic} carriers in a
   * child loader and run them, so the JVM itself resolves through {@code
   * FfiDowncallBootstrap} (verified leaf binds directly; checkPostCall
   * still observes the fiber). Arity 0 and the k-nucleotide-shaped arity 2.
   */
  private static void linkAndRunFfi() throws Exception {
    ClassLoader parent = Wave20FfiIndyAndSmallMemIntrinsicCheck.class.getClassLoader();
    // Arity 0: the verified w20_f0 leaf answers 7 with no FFM transition.
    byte[] zero = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan0",
        FfiDowncallBootstrap.BOOTSTRAP_DESC, "w20_f0", "()J", List.of("->int64"));
    Class<?> zc = new ClassLoader(parent) {
      Class<?> define() {
        return defineClass(null, zero, 0, zero.length);
      }
    }.define();
    check("w20-link-run-0", ((Long) zc.getMethod("run").invoke(null)).longValue() == 7L,
        "indy w20_f0 did not answer 7");
    // Arity 2: (40, 2) through a real indy site answers 42.
    byte[] two = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan2",
        FfiDowncallBootstrap.BOOTSTRAP_DESC, "w20_f2", "(JJ)J", List.of("int64,int64->int64"));
    Class<?> tc = new ClassLoader(parent) {
      Class<?> define() {
        return defineClass(null, two, 0, two.length);
      }
    }.define();
    Object r2 = tc.getMethod("run", long.class, long.class).invoke(null, 40L, 2L);
    check("w20-link-run-2",
        r2 instanceof Long l && l.longValue() == 42L, "indy w20_f2(40,2) answered " + r2);
  }
}
