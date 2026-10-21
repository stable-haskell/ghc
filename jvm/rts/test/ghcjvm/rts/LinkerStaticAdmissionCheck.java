// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Malformed-manifest refusal checks for reachable static definitions and
 * constructor-kind slots/arguments. All bytecode and manifests belong to
 * this fixture; linking uses the real Loader without running guest code.
 * Source expectations are contract-derived, not native-observed outcomes.
 */
public final class LinkerStaticAdmissionCheck {
  private static int checks;

  private LinkerStaticAdmissionCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static Map<String, Object> bindingId(String name) {
    return Map.of("entity", "binding", "module", "A", "name", name, "ns", "v", "unit", "main");
  }

  private static Map<String, Object> constructorId(String name) {
    return Map.of("entity", "constructor", "module", "A", "name", name, "ns", "d", "unit", "main");
  }

  private static Map<String, Object> constructor(String name, int tag, List<String> reps) {
    return Map.of("id", constructorId(name), "tag", tag, "field_reps", reps);
  }

  private static Map<String, Object> slot(String name, boolean constructor) {
    return Map.of("id", constructor ? constructorId(name) : bindingId(name),
        "kind", constructor ? "constructor" : "binding");
  }

  private static Map<String, Object> definition(String name, String con, List<Object> args) {
    return Map.of("id", bindingId(name), "con", constructorId(con), "args", args);
  }

  private static Map<String, Object> constructorArg(String name) {
    return Map.of("static", constructorId(name), "kind", "constructor");
  }

  /** Legal generated module shape, following the existing SelfCheck fixtures. */
  private static byte[] module() {
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc block = MethodTypeDesc.of(info, code,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
        ConstantDescs.CD_int, ConstantDescs.CD_int);
    return ClassFile.of().build(ClassDesc.ofInternalName("hs/main/A"), clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int,
          ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")), ClassFile.ACC_PUBLIC, cb -> {
            // The declared one-word identity function is never entered here.
            cb.ldc(Abi.RETURN);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc("A.entry");
            cb.iconst_1(); // word arguments
            cb.iconst_0(); // reference arguments
            cb.iconst_1(); // formal arity
            cb.iconst_0(); // word slots
            cb.iconst_0(); // reference slots
            cb.invokestatic(info, "blockWithFormal", block);
            cb.areturn();
          });
    });
  }

  /** In-memory JAR entries, with explicit bindings and reachability. */
  private static Map<String, byte[]> fixture(List<Object> constructors,
      List<Object> slots, List<Object> definitions, List<String> staticNames,
      List<String> reachableNames) {
    List<Object> refs = new ArrayList<>();
    for (String name : reachableNames) {
      refs.add(bindingId(name));
    }
    List<Object> bindings = new ArrayList<>();
    bindings.add(Map.of("id", bindingId("entry"), "refs", refs, "kind", "function",
        "label", 0, "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int")));
    for (String name : staticNames) {
      bindings.add(Map.of("id", bindingId(name), "refs", List.of(), "kind", "static", "label", 0));
    }
    byte[] manifest = Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 2),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"),
        Map.entry("module", "A"), Map.entry("class", "hs/main/A"),
        Map.entry("bindings", bindings), Map.entry("imports", List.of()),
        Map.entry("constructors", constructors), Map.entry("statics", slots),
        Map.entry("static_defs", definitions))).getBytes(StandardCharsets.UTF_8);
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/main/A.class", module());
    jar.put("hs/main/A.link.json", manifest);
    return jar;
  }

  private static Linker link(Map<String, byte[]> jar)
      throws Linker.Refused, Loader.Rejected, Json.Refused {
    Linker linker = new Linker(jar);
    Info entry = linker.link("A", "entry", 1, List.of("int"), List.of("int"));
    check("linked entry kind", entry != null && entry.kind == Abi.FUNCTION);
    check("linked entry arity", entry.formalArity == 1 && entry.wordArgs == 1 && entry.refArgs == 0);
    return linker;
  }

  /** Only the exact semantic Refused diagnostic satisfies a negative case. */
  private static void refused(Map<String, byte[]> jar, String expected)
      throws Loader.Rejected, Json.Refused {
    try {
      link(jar);
      throw new AssertionError("linked malformed manifest: expected " + expected);
    } catch (Linker.Refused problem) {
      check("exact refusal: " + expected, expected.equals(problem.getMessage()));
    }
  }

  private static void definitions() throws Linker.Refused, Loader.Rejected, Json.Refused {
    List<Object> cons = List.of(constructor("K", 1, List.of("int")));
    Map<String, Object> first = definition("s", "K", List.of(Map.of("word", "7")));
    Map<String, Object> other = definition("s", "K", List.of(Map.of("word", "9")));
    for (Map<String, Object> second : List.of(first, other)) {
      refused(fixture(cons, List.of(slot("s", false)), List.of(first, second),
          List.of("s"), List.of("s")), "duplicate static definition A.s");
    }

    Map<String, Object> unique = definition("t", "K", List.of(Map.of("word", "9")));
    Linker legal = link(fixture(cons, List.of(slot("s", false), slot("t", false)),
        List.of(first, unique), List.of("s", "t"), List.of("s", "t")));
    List<Object> values = legal.staticsSnapshot();
    check("unique definitions have two values", values.size() == 2);
    long sum = 0;
    for (Object value : values) {
      check("unique definition shape", value instanceof Con.W1);
      Con.W1 word = (Con.W1) value;
      check("unique definition payload", word.w0 == 7 || word.w0 == 9);
      check("unique definition metadata", word.info.fieldCount() == 1 && word.guestStatic);
      sum += word.w0;
    }
    check("unique definition payloads preserved", sum == 16);

    // Duplicate unused rows are outside this reachable-static check.
    Linker unused = link(fixture(cons, List.of(slot("s", false)), List.of(first, other),
        List.of("s"), List.of()));
    check("unreachable duplicate rows remain unused", unused.staticsSnapshot().isEmpty());
    refused(fixture(cons, List.of(slot("s", false)), List.of(), List.of("s"), List.of("s")),
        "reachable binding A.s is not a static constructor");
    refused(fixture(cons, List.of(slot("s", false)),
        List.of(definition("s", "Missing", List.of())), List.of("s"), List.of("s")),
        "static A.s names unknown constructor A.Missing");
  }

  private static void constructorKinds() throws Linker.Refused, Loader.Rejected, Json.Refused {
    for (List<String> fields : List.of(List.of("int"), List.of("lifted"), List.of("int", "lifted"))) {
      List<Object> cons = List.of(constructor("K", 1, fields));
      String expected = "constructor A.K has " + fields.size() + " fields; a nullary value requires 0";
      refused(fixture(cons, List.of(slot("K", true)), List.of(), List.of(), List.of()), expected);
      List<Object> withBox = List.of(constructor("K", 1, fields),
          constructor("Box", 2, List.of("lifted")));
      refused(fixture(withBox, List.of(slot("s", false)),
          List.of(definition("s", "Box", List.of(constructorArg("K")))),
          List.of("s"), List.of("s")), expected);
    }
    refused(fixture(List.of(), List.of(slot("Missing", true)), List.of(), List.of(), List.of()),
        "missing constructor A.Missing");
    refused(fixture(List.of(constructor("Box", 2, List.of("lifted"))),
        List.of(slot("s", false)), List.of(definition("s", "Box", List.of(constructorArg("Missing")))),
        List.of("s"), List.of("s")), "missing constructor A.Missing");
  }

  private static void nullarySharing() throws Linker.Refused, Loader.Rejected, Json.Refused {
    Linker linker = link(fixture(
        List.of(constructor("Nul", 1, List.of()), constructor("Other", 2, List.of())),
        List.of(slot("s", false), slot("t", false), slot("Nul", true),
            slot("Nul", true), slot("Other", true), slot("box", false)),
        List.of(definition("s", "Nul", List.of()), definition("t", "Nul", List.of()),
            definition("box", "Nul", List.of())),
        List.of("s", "t", "box"), List.of("s", "t", "box")));
    // Three distinct zero-field static bindings alias the canonical slot.
    List<Object> values = linker.staticsSnapshot();
    check("nullary snapshot entries", values.size() == 5);
    Con canonical = null;
    Con other = null;
    int aliases = 0;
    for (Object value : values) {
      check("nullary physical shape", value instanceof Con.C0);
      Con con = (Con) value;
      check("nullary physical field count", con.info.fieldCount() == 0 && con.guestStatic);
      if ("A.Nul".equals(con.info.name)) {
        if (canonical == null) {
          canonical = con;
        }
        check("same constructor shares identity", con == canonical);
        aliases++;
      } else {
        check("other constructor name", "A.Other".equals(con.info.name));
        other = con;
      }
    }
    check("nullary aliases and separation", aliases == 4 && other != null && canonical != other);

    // Legal zero-field constructor arguments still resolve through nullaryValue.
    Linker boxed = link(fixture(List.of(constructor("Nul", 1, List.of()),
        constructor("Box", 2, List.of("lifted"))),
        List.of(slot("s", false), slot("Nul", true)),
        List.of(definition("s", "Box", List.of(constructorArg("Nul")))),
        List.of("s"), List.of("s")));
    Con nul = null;
    Con.R1 box = null;
    for (Object value : boxed.staticsSnapshot()) {
      if (value instanceof Con.C0 con) {
        nul = con;
      } else if (value instanceof Con.R1 con) {
        box = con;
      }
    }
    check("constructor argument uses canonical nullary", box != null && nul != null && box.r0 == nul);
  }

  public static void main(String[] args) throws Linker.Refused, Loader.Rejected, Json.Refused {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: LinkerStaticAdmissionCheck");
    }
    definitions();
    constructorKinds();
    nullarySharing();
    System.out.println("linker-static-admission-checks " + checks);
  }
}
