// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Focused pins for NULLARY-STATIC-REUSE (Goal 0024): admitted boxed
 * nullary constructors share one canonical linker carrier instead of
 * fresh dynamic {@code Con} values. One jar links two modules: module
 * A owns a 0-arg static def for nullary constructor {@code Nul} (plus
 * a second nullary {@code Oth}), and module B names both constructors
 * through constructor-kind statics while reaching across into A's
 * static binding. Slot arrays are read white-box via reflection over
 * linker internals (test-only, no production seam). The legs pin: the
 * static-def carrier aliases the constructor slot (same identity,
 * observed twice in the snapshot and in both modules' slot arrays);
 * cross-module same-constructor sharing with different-constructor
 * separation; the {@code isGuestStatic()} mark and the copy seam's
 * {@link CompactGraphOps#isStaticLinker} predicate on slot versus
 * hand-built carriers; and explicit linker-owned nullary roots in
 * {@link Linker#staticsSnapshot}.
 *
 * <p>Not covered here: copy-session charging/elision end to end (the
 * compact Chain166 re-qualification proves the elided 498 words), and
 * {@link WeakTrace} strong-seeding of snapshot statics (existing weak
 * family behavior, unchanged by this slice).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.NullaryStaticSlotCheck}. Prints one deterministic summary line.
 */
public final class NullaryStaticSlotCheck {
  private NullaryStaticSlotCheck() {}

  private static int checks;

  /**
   * White-box read of a linked module's statics slot array. Test-only
   * reflection over linker internals (the loader allowlist rightly
   * refuses stub-to-test callbacks, and no production accessor
   * exists); any failure is a loud test failure, never a skip.
   */
  private static Object[] slotArray(Linker linker, String module) {
    try {
      Field plansF = Linker.class.getDeclaredField("plans");
      plansF.setAccessible(true);
      @SuppressWarnings("unchecked")
      Map<String, Object> plans = (Map<String, Object>) plansF.get(linker);
      Object plan = plans.get(module);
      if (plan == null) {
        for (Map.Entry<String, Object> e : plans.entrySet()) {
          if (e.getKey().startsWith(module + "\u0000")) { plan = e.getValue(); break; }
        }
      }
      if (plan == null) {
        throw new AssertionError("NullaryStaticSlotCheck: no plan for " + module);
      }
      Method staticsM = plan.getClass().getDeclaredMethod("statics");
      staticsM.setAccessible(true);
      return (Object[]) staticsM.invoke(plan);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("NullaryStaticSlotCheck: slot read failed: " + e);
    }
  }

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("NullaryStaticSlotCheck: " + name);
    }
    checks++;
  }

  private static Map<String, Object> conId(String module, String name) {
    return Map.of("entity", "constructor", "module", module, "name", name, "ns", "d", "unit",
        "main");
  }

  private static Map<String, Object> bindId(String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v", "unit", "main");
  }

  /** {@code Info.blockWithFormal} descriptor, mirroring production codegen. */
  private static final MethodTypeDesc MT_STUB_INFO_BLOCK_WITH_FORMAL =
      MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
          ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int,
          ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
          ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /** A generated class with the linker's constructor shape (mirrors SelfCheck.module). */
  private static byte[] module(String name) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(ClassDesc.of("ghcjvm.rts.Code"), "<init>",
            MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int,
              ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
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
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MT_STUB_INFO_BLOCK_WITH_FORMAL);
            cb.areturn();
          });
    });
  }

  private static Map<String, Object> funBinding(String module, String name, List<Object> refs) {
    return Map.of("id", bindId(module, name), "refs", refs,
        "kind", "function", "label", 0, "arity", 1,
        "arg_reps", List.of("int"), "result_reps", List.of("int"));
  }

  private static byte[] manifest(String module, String cls, List<Object> bindings,
      List<Object> statics, List<Object> cons, List<Object> defs) {
    return Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"), Map.entry("module", module),
        Map.entry("class", cls), Map.entry("bindings", bindings),
        Map.entry("imports", List.of()), Map.entry("statics", statics),
        Map.entry("constructors", cons), Map.entry("static_defs", defs)))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static void crossModule() {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", module("hs/main/A"));
    jar.put("hs/main/B.class", module("hs/main/B"));
    List<Object> aBindings = List.of(
        funBinding("A", "aEntry", List.of()),
        Map.of("id", bindId("A", "sNul"), "refs", List.of(), "kind", "static", "label", 0));
    List<Object> aStatics = List.of(
        Map.of("id", bindId("A", "sNul"), "kind", "binding"));
    List<Object> aCons = List.of(
        Map.of("id", conId("A", "Nul"), "tag", 1, "field_reps", List.of()),
        Map.of("id", conId("A", "Oth"), "tag", 2, "field_reps", List.of()));
    List<Object> aDefs = List.of(
        Map.of("id", bindId("A", "sNul"), "con", conId("A", "Nul"), "args", List.of()));
    jar.put("hs/main/A.link.json",
        manifest("A", "hs/main/A", aBindings, aStatics, aCons, aDefs));
    List<Object> bBindings = List.of(
        funBinding("B", "bEntry", List.of(bindId("A", "sNul"))));
    List<Object> bStatics = List.of(
        Map.of("id", conId("A", "Nul"), "kind", "constructor"),
        Map.of("id", conId("A", "Oth"), "kind", "constructor"));
    jar.put("hs/main/B.link.json",
        manifest("B", "hs/main/B", bBindings, bStatics, List.of(), List.of()));
    Linker linker;
    Info[] infos;
    try {
      linker = new Linker(jar);
      infos = linker.linkUnion("B", "bEntry", 1, List.of("int"), List.of("int"),
          "A", "aEntry", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      throw new AssertionError("NullaryStaticSlotCheck: link refused: " + e.getMessage());
    }
    check("both infos", infos[0] != null && infos[1] != null);
    List<Object> snap = linker.staticsSnapshot();
    List<Con> nuls = new ArrayList<>();
    List<Con> oths = new ArrayList<>();
    for (Object o : snap) {
      if (o instanceof Con c && "A.Nul".equals(c.info.name)) {
        nuls.add(c);
      } else if (o instanceof Con c && "A.Oth".equals(c.info.name)) {
        oths.add(c);
      }
    }
    check("nul entries", nuls.size() == 2);
    check("nul alias", nuls.get(0) == nuls.get(1));
    check("oth entries", oths.size() == 1);
    check("nul/oth separation", oths.get(0) != nuls.get(0));
    check("snapshot size", snap.size() == 3);
    Con nul = nuls.get(0);
    check("nul tag", nul.tag() == 1);
    check("nul guestStatic", nul.isGuestStatic());
    check("nul isStaticLinker", CompactGraphOps.isStaticLinker(nul));
    Con hand = Con.make(nul.info, new long[0], new Object[0]);
    check("hand fresh", hand != nul);
    check("hand not guestStatic", !hand.isGuestStatic());
    check("hand not isStaticLinker", !CompactGraphOps.isStaticLinker(hand));
    check("nul rooted", snap.stream().anyMatch(o -> o == nul));
    check("oth rooted", snap.stream().anyMatch(o -> o == oths.get(0)));
    Object[] regA = slotArray(linker, "A");
    Object[] regB = slotArray(linker, "B");
    check("slotA length", regA.length == 1);
    check("slotA sNul", regA[0] == nul);
    check("slotB length", regB.length == 2);
    check("slotB nul", regB[0] == nul);
    check("slotB oth", regB[1] == oths.get(0));
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: NullaryStaticSlotCheck");
    }
    crossModule();
    System.out.println("nullarystaticslot-cases " + checks);
  }
}
