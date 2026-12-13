// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * X-cycle link probe: links one synthetic scenario and prints the outcome.
 *
 * <p>Usage: {@code XCycleProbe <cross-unit|self>}. Prints exactly one line:
 * {@code linked}, {@code refused: <message>}, {@code rejected: <message>},
 * {@code json: <message>}, {@code soe}, or {@code rte: <exception>}, and
 * exits 0. Driven by {@code tests/e2e/test_xcycle_negatives.py}. The jars
 * are synthetic manifests plus generated classes, so multi-unit layouts the
 * single-unit driver never builds can be linked without running any block.
 */
public final class XCycleProbe {
  private XCycleProbe() {}

  public static void main(String[] args) {
    if (args.length != 1 || (!args[0].equals("cross-unit") && !args[0].equals("self"))) {
      System.err.println("usage: XCycleProbe <cross-unit|self>");
      System.exit(2);
    }
    Map<String, byte[]> jar = args[0].equals("cross-unit") ? crossUnit() : selfImport();
    System.out.println(link(jar, "A", "entry"));
  }

  /** A and B import each other but live in different units: SCC-D2 refuses. */
  private static Map<String, byte[]> crossUnit() {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", module("hs/main/A"));
    jar.put("hs/main/A.link.json", manifest("main", "A",
        List.of(function("main", "A", "entry", 0, List.of(id("other", "B", "f")))),
        List.of(Map.of("id", id("other", "B", "f"), "arity", 1, "arg_reps", List.of("int"), "result_reps",
            List.of("int")))));
    jar.put("hs/other/B.class", module("hs/other/B"));
    jar.put("hs/other/B.link.json", manifest("other", "B",
        List.of(function("other", "B", "f", 0, List.of(id("main", "A", "entry")))),
        List.of(Map.of("id", id("main", "A", "entry"), "arity", 1, "arg_reps", List.of("int"), "result_reps",
            List.of("int")))));
    return jar;
  }

  /** A imports its own binding: a singleton SCC with a self-edge links. */
  private static Map<String, byte[]> selfImport() {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", module("hs/main/A"));
    jar.put("hs/main/A.link.json", manifest("main", "A",
        List.of(function("main", "A", "entry", 0, List.of(id("main", "A", "f"))),
            function("main", "A", "f", 1, List.of())),
        List.of(Map.of("id", id("main", "A", "f"), "arity", 1, "arg_reps", List.of("int"), "result_reps",
            List.of("int")))));
    return jar;
  }

  private static String link(Map<String, byte[]> jar, String module, String entry) {
    try {
      new Linker(jar).link(module, entry, 1, List.of("int"), List.of("int"));
      return "linked";
    } catch (Linker.Refused e) {
      return "refused: " + e.getMessage();
    } catch (Loader.Rejected e) {
      return "rejected: " + e.getMessage();
    } catch (Json.Refused e) {
      return "json: " + e.getMessage();
    } catch (StackOverflowError e) {
      return "soe";
    } catch (RuntimeException e) {
      return "rte: " + e;
    }
  }

  /** {@code Info.blockWithFormal} descriptor, mirroring production codegen (Codegen.MT_INFO_BLOCK_WITH_FORMAL). */
  private static final MethodTypeDesc MT_STUB_INFO_BLOCK_WITH_FORMAL = MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
      ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
      ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int);

  /** A generated class with the linker's constructor shape. */
  private static byte[] module(String name) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc superCls = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init =
        MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(), ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(superCls);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(superCls, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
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
        // stub. Every function binding in the probe manifests has arity 1.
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

  private static Map<String, Object> id(String unit, String module, String bindingName) {
    return Map.of("entity", "binding", "module", module, "name", bindingName, "ns", "v", "unit", unit);
  }

  private static Map<String, Object> function(
      String unit, String module, String bindingName, int label, List<Object> refs) {
    return Map.of("id", id(unit, module, bindingName), "refs", refs, "kind", "function", "label", label, "arity", 1,
        "arg_reps", List.of("int"), "result_reps", List.of("int"));
  }

  private static byte[] manifest(String unit, String module, List<Object> bindings, List<Object> imports) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", unit), Map.entry("module", module),
        Map.entry("class", "hs/" + unit + "/" + module), Map.entry("bindings", bindings), Map.entry("imports", imports),
        Map.entry("statics", List.of()), Map.entry("constructors", List.of()), Map.entry("static_defs", List.of())))
        .getBytes(StandardCharsets.UTF_8);
  }
}
