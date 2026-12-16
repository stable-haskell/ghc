// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * XC-6 mutant kills for the linker's fill pass: an admitted intra-module
 * constructor cycle must publish every holder to its own member's {@code Con}
 * (XR-6, q11), and an own-CAF slot must hold the registry resident, not a
 * second cell (m3, XR-7).
 *
 * <p>Test-only (rts-test, never on the production path). Links synthetic
 * in-memory jars shaped like the Q11 cycle and a single own CAF, then
 * asserts on the linked graph; also drives the CAS entry points through a
 * published holder with a read-back (XF-2, the p4/p5 shape). Driven by
 * {@code scripts/rts_mutation_check.py} (mutants {@code xs-skip-publish},
 * {@code xs-wrong-member-publish}, {@code xs-owncaf-second-cell}, {@code
 * xs-cas-mutvar-raw} (M-A), {@code xs-cas-hsarray-raw} (M-B)); also runnable
 * directly as a control. Prints one line per check and exits 1 if any fails.
 */
public final class XsFillCheck {
  private XsFillCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    cycle();
    ownCaf();
    casThroughHolder();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("xs-fill-cases " + passed);
  }

  private static Map<String, Object> id(String module, String bindingName) {
    return Map.of("entity", "binding", "module", module, "name", bindingName, "ns", "v", "unit", "main");
  }

  private static Map<String, Object> conId(String module, String name) {
    return Map.of("entity", "constructor", "module", module, "name", name, "ns", "d", "unit", "main");
  }

  private static Map<String, Object> function(String module, String bindingName, int label, List<Object> refs) {
    return Map.of("id", id(module, bindingName), "refs", refs, "kind", "function", "label", label, "arity", 1,
        "arg_reps", List.of("int"), "result_reps", List.of("int"));
  }

  private static byte[] xmanifest(String module, List<Object> bindings, List<Object> statics,
      List<Object> constructors, List<Object> staticDefs, String className) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", module),
        Map.entry("class", className), Map.entry("bindings", bindings), Map.entry("imports", List.of()),
        Map.entry("statics", statics), Map.entry("constructors", constructors),
        Map.entry("static_defs", staticDefs))).getBytes(StandardCharsets.UTF_8);
  }

  /** {@code Info.blockWithFormal} descriptor, mirroring production codegen (Codegen.MT_INFO_BLOCK_WITH_FORMAL). */
  private static final MethodTypeDesc MT_STUB_INFO_BLOCK_WITH_FORMAL = MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
      ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
      ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /** A generated class with the linker's constructor shape; {@code info} answers a real FUNCTION Info (R-7). */
  private static byte[] module(String name) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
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
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int), ClassFile.ACC_PUBLIC, cb -> {
        // VSF-4 repair (VSF-3 doctrine): a real FUNCTION Info like production
        // codegen emits, so the R-7 formal-arity cross-check exercises this
        // stub. Every function binding in these manifests has arity 1.
        cb.aload(0);
        cb.iload(1);
        cb.ldc(Abi.FUNCTION);
        cb.ldc(name);
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_1();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal", MT_STUB_INFO_BLOCK_WITH_FORMAL);
        cb.areturn();
      });
    });
  }

  /**
   * A generated class with a {@code statics} field whose constructor fills one
   * own-CAF slot exactly like the compiler emits (register a {@code Thunk} via
   * {@code CafRegistry.RUNTIME}), and whose {@code info} answers label 0
   * with a THUNK info and every other label with a real FUNCTION Info
   * (VSF-4 repair: R-7 consults the entry binding's label).
   */
  private static byte[] cafModule(String name, int slotIndex, String cafKey) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc thunk = ClassDesc.of("ghcjvm.rts.Thunk");
    ClassDesc registry = ClassDesc.of("ghcjvm.rts.CafRegistry");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc thunkInfo =
        MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_String);
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withField("statics", ConstantDescs.CD_Object.arrayType(),
          ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.aload(0);
        cb.aload(2);
        cb.putfield(self, "statics", ConstantDescs.CD_Object.arrayType());
        cb.aload(2);
        cb.ldc(slotIndex);
        cb.getstatic(registry, "RUNTIME", registry);
        cb.ldc(cafKey);
        cb.new_(thunk);
        cb.dup();
        cb.aload(0);
        cb.ldc(0);
        cb.ldc("caf");
        cb.invokestatic(info, "thunk", thunkInfo);
        cb.invokespecial(thunk, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void, info));
        cb.invokevirtual(registry, "putIfAbsent",
            MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_String, ConstantDescs.CD_Object));
        cb.aastore();
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int), ClassFile.ACC_PUBLIC, cb -> {
        Label fun = cb.newLabel();
        cb.iload(1);
        cb.ifne(fun);
        cb.aload(0);
        cb.iload(1);
        cb.ldc("caf");
        cb.invokestatic(info, "thunk", thunkInfo);
        cb.areturn();
        cb.labelBinding(fun);
        cb.aload(0);
        cb.iload(1);
        cb.ldc(Abi.FUNCTION);
        cb.ldc(name);
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_1();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal", MT_STUB_INFO_BLOCK_WITH_FORMAL);
        cb.areturn();
      });
    });
  }

  private static String linkOutcome(Linker linker, String module, String entry) {
    try {
      linker.link(module, entry, 1, List.of("int"), List.of("int"));
      return "linked";
    } catch (Linker.Refused e) {
      return "refused: " + e.getMessage();
    } catch (Loader.Rejected e) {
      return "rejected: " + e.getMessage();
    } catch (Json.Refused e) {
      return "json: " + e.getMessage();
    } catch (RuntimeException | LinkageError e) {
      return "rte: " + e;
    }
  }

  /** Reference fields of a constructor in field order (mirrors XsProbe). */
  private static List<Object> conRefs(Con c) throws ReflectiveOperationException {
    if (c instanceof Con.C0 || c instanceof Con.W1 || c instanceof Con.W2
        || c instanceof Con.W3 || c instanceof Con.W4) {
      return List.of();
    }
    if (c instanceof Con.R1 r) {
      return List.of(r.r0);
    }
    if (c instanceof Con.R2 r) {
      return List.of(r.r0, r.r1);
    }
    if (c instanceof Con.W1R1 r) {
      return List.of(r.r0);
    }
    if (c instanceof Con.R3 r) {
      return List.of(r.r0, r.r1, r.r2);
    }
    if (c instanceof Con.R4 r) {
      return List.of(r.r0, r.r1, r.r2, r.r3);
    }
    if (c instanceof Con.W1R2 r) {
      return List.of(r.r0, r.r1);
    }
    if (c instanceof Con.W1R3 r) {
      return List.of(r.r0, r.r1, r.r2);
    }
    if (c instanceof Con.W1R4 r) {
      return List.of(r.r0, r.r1, r.r2, r.r3);
    }
    if (c instanceof Con.W2R1 r) {
      return List.of(r.r0);
    }
    if (c instanceof Con.W2R2 r) {
      return List.of(r.r0, r.r1);
    }
    if (c instanceof Con.W2R3 r) {
      return List.of(r.r0, r.r1, r.r2);
    }
    if (c instanceof Con.ConN n) {
      List<Object> out = new ArrayList<>();
      Field r = Con.ConN.class.getDeclaredField("r");
      r.setAccessible(true);
      for (Object o : (Object[]) r.get(n)) {
        out.add(o);
      }
      return out;
    }
    throw new IllegalStateException("unknown Con shape " + c.getClass());
  }

  /** Q11-shaped admitted 2-cycle: every holder published, each to its own member. */
  private static void cycle() throws Exception {
    Map<String, Object> kCon =
        Map.of("id", conId("A", "K"), "tag", 1, "field_reps", List.of("int", "lifted"));
    Map<String, Object> sBind =
        Map.of("id", id("A", "s"), "refs", List.of(id("A", "t")), "kind", "static");
    Map<String, Object> tBind =
        Map.of("id", id("A", "t"), "refs", List.of(id("A", "s")), "kind", "static");
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", module("hs/main/A"));
    jar.put("hs/main/A.link.json", xmanifest("A",
        List.of(function("A", "entry", 0, List.of(id("A", "s"))), sBind, tBind),
        List.of(Map.of("id", id("A", "s"), "kind", "binding"), Map.of("id", id("A", "t"), "kind", "binding")),
        List.of(kCon),
        List.of(
            Map.of("id", id("A", "s"), "con", conId("A", "K"), "args",
                List.of(Map.of("word", "1"), Map.of("static", id("A", "t"), "kind", "binding"))),
            Map.of("id", id("A", "t"), "con", conId("A", "K"), "args",
                List.of(Map.of("word", "2"), Map.of("static", id("A", "s"), "kind", "binding")))),
        "hs/main/A"));
    Linker linker = new Linker(jar);
    String out = linkOutcome(linker, "A", "entry");
    check("xs-fill: cyclic statics link (control)", out.equals("linked"), out);
    if (!out.equals("linked")) {
      return;
    }
    Field valuesField = Linker.class.getDeclaredField("staticValues");
    valuesField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Object> values = (Map<String, Object>) valuesField.get(linker);
    String sKey = Json.render(id("A", "s"));
    String tKey = Json.render(id("A", "t"));
    boolean built = values.get(sKey) instanceof Con && values.get(tKey) instanceof Con;
    check("xs-fill: cycle members build (control)", built, "s=" + cls(values.get(sKey)) + " t=" + cls(values.get(tKey)));
    if (!built) {
      return;
    }
    boolean published = true;
    String publishedDetail = "";
    for (String k : List.of(sKey, tKey)) {
      for (Object ref : conRefs((Con) values.get(k))) {
        if (ref instanceof Thunk h && Thunk.isLinkHolder(h)
            && (h.stateAcquire() != Thunk.INDIRECTION || !(h.payload() instanceof Con))) {
          published = false;
          publishedDetail = "unpublished holder in " + k;
        }
      }
    }
    check("xs-fill: every cycle holder is published (XR-6)", published, publishedDetail);
    boolean own = true;
    String ownDetail = "";
    for (Map.Entry<String, String> e : Map.of(sKey, tKey, tKey, sKey).entrySet()) {
      List<Object> refs = conRefs((Con) values.get(e.getKey()));
      if (refs.size() != 1) {
        own = false;
        ownDetail = e.getKey() + " has " + refs.size() + " refs";
        continue;
      }
      Object ref = refs.get(0);
      Object resolved = ref instanceof Thunk h && Thunk.isLinkHolder(h) ? h.payload() : ref;
      if (resolved != values.get(e.getValue())) {
        own = false;
        ownDetail = e.getKey() + " resolves to " + cls(resolved) + "@" + System.identityHashCode(resolved)
            + ", not its member";
      }
    }
    check("xs-fill: each holder resolves to its own member (q11)", own, ownDetail);
  }

  /** Single own CAF: the slot must hold the registry resident (XR-7). */
  private static void ownCaf() throws Exception {
    String kKey = Json.render(id("A", "k"));
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", cafModule("hs/main/A", 0, Linker.cafKey("A", kKey)));
    jar.put("hs/main/A.link.json", xmanifest("A",
        List.of(function("A", "entry", 1, List.of(id("A", "k"))),
            Map.of("id", id("A", "k"), "refs", List.of(), "kind", "caf", "label", 0)),
        List.of(Map.of("id", id("A", "k"), "kind", "caf")),
        List.of(), List.of(), "hs/main/A"));
    Linker linker = new Linker(jar);
    String out = linkOutcome(linker, "A", "entry");
    check("xs-fill: own-CAF module links (control)", out.equals("linked"), out);
    if (!out.equals("linked")) {
      return;
    }
    Field instancesField = Linker.class.getDeclaredField("instances");
    instancesField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Code> instances = (Map<String, Code>) instancesField.get(linker);
    Code code = instances.get("A");
    if (code == null) {
      for (Map.Entry<String, Code> e : instances.entrySet()) {
        if (e.getKey().startsWith("A\u0000")) { code = e.getValue(); break; }
      }
    }
    Field staticsField = code.getClass().getDeclaredField("statics");
    staticsField.setAccessible(true);
    Object[] slots = (Object[]) staticsField.get(code);
    Field cellsField = CafRegistry.class.getDeclaredField("cells");
    cellsField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Object> cells = (Map<String, Object>) cellsField.get(CafRegistry.RUNTIME);
    Object resident = cells.get(Linker.cafKey("A", kKey));
    check("xs-fill: own-CAF slot holds the registry resident (XR-7)",
        slots.length == 1 && resident != null && slots[0] == resident,
        "slot=" + cls(slots.length == 1 ? slots[0] : null) + " resident=" + cls(resident));
  }

  /**
   * XF-2 (p4/p5 at the RTS entry point): a CAS through a published link
   * holder must swap the cell, not merely report success. The read-back
   * kills M-A ({@code xs-cas-mutvar-raw}) and M-B ({@code
   * xs-cas-hsarray-raw}), which report flag 0 while the cell keeps the
   * holder.
   */
  private static void casThroughHolder() {
    Info kInfo = Info.constructor("K", 1, new byte[] {Abi.REP_INT});
    Con con = Con.make(kInfo, new long[] {1}, new Object[0]);
    Con update = Con.make(kInfo, new long[] {9}, new Object[0]);
    Thunk holder = Thunk.linkHolder();
    holder.publish(con);
    MutVar mv = new MutVar(holder);
    Object mprev = mv.compareAndExchange(con, update);
    check("xs-cas: MutVar CAS through a published holder swaps the cell (M-A)",
        mprev == holder && mv.read() == update, "prev=" + cls(mprev) + " cell=" + cls(mv.read()));
    HsArray arr = new HsArray(1);
    arr.write(0, holder);
    Object aprev = arr.compareAndExchange(0, con, update);
    check("xs-cas: HsArray CAS through a published holder swaps the slot (M-B)",
        aprev == holder && arr.read(0) == update, "prev=" + cls(aprev) + " slot=" + cls(arr.read(0)));
  }

  private static String cls(Object o) {
    return o == null ? "null" : o.getClass().getSimpleName();
  }
}
