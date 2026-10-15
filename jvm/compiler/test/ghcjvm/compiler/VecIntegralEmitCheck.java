// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * The {@code vecintegral} family emit/admission check: frozen
 * {@code quot}/{@code rem} Spec shapes over the 24 pinned integral vectors
 * (48 concrete names), the committed positive fixtures compiled through
 * {@link Main#compile} with per-name emission pins, the seven negative
 * fixtures with refusal pins, and live registration pins.
 *
 * <p>Every probe compiles a committed fixture document; no bytecode is built
 * by hand here. Positive binds must admit and each must emit exactly one
 * {@code VecIntegralOps} helper call ({@code quot} or {@code rem} matching
 * the primop verb). Negative binds must refuse with the diagnostic of their
 * intended defect; their other identities (ordinals, cross-references,
 * singleton groups, {@code vec} requirement) stay valid so each refusal
 * discriminates exactly one defect.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.compiler.VecIntegralEmitCheck} from the repository root (fixtures
 * resolve relative to it).
 */
public final class VecIntegralEmitCheck {
  private VecIntegralEmitCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkRefused(String name, String op, String refusal, String diagnostic) {
    check(name, refusal != null && refusal.contains(op) && refusal.contains(diagnostic));
  }

  private static final String[] POSITIVE_FIXTURES = {
      "IntDivInt8Ok.jstg.json", "IntDivInt16Ok.jstg.json", "IntDivInt32Ok.jstg.json",
      "IntDivInt64Ok.jstg.json", "IntDivWord8Ok.jstg.json", "IntDivWord16Ok.jstg.json",
      "IntDivWord32Ok.jstg.json", "IntDivWord64Ok.jstg.json"
  };

  private static final String[] NEGATIVE_FIXTURES = {
      "IntDivBadArity.jstg.json", "IntDivBadArity3.jstg.json", "IntDivBadOperandRep.jstg.json",
      "IntDivBadResultRep.jstg.json", "IntDivElemMismatch.jstg.json",
      "IntDivLaneMismatch.jstg.json", "IntDivUnknownOp.jstg.json"
  };

  // Independent catalog input: pinned INT_VECTOR_TYPES, not family keys.
  private static final String[] CATALOG = {
      "Int8X16", "Int8X32", "Int8X64",
      "Int16X8", "Int16X16", "Int16X32",
      "Int32X4", "Int32X8", "Int32X16",
      "Int64X2", "Int64X4", "Int64X8",
      "Word8X16", "Word8X32", "Word8X64",
      "Word16X8", "Word16X16", "Word16X32",
      "Word32X4", "Word32X8", "Word32X16",
      "Word64X2", "Word64X4", "Word64X8"
  };

  private record Shape(String element, int lanes) {
    Rep rep() {
      return Rep.vec(lanes, element.toLowerCase(Locale.ROOT));
    }

    String vector() {
      return element + "X" + lanes;
    }

    String quotName() {
      return "quot" + vector() + "#";
    }

    String remName() {
      return "rem" + vector() + "#";
    }
  }

  private static List<Shape> shapes() {
    List<Shape> out = new ArrayList<>();
    for (String vector : CATALOG) {
      int x = vector.lastIndexOf('X');
      out.add(new Shape(vector.substring(0, x), Integer.parseInt(vector.substring(x + 1))));
    }
    return List.copyOf(out);
  }

  private static Map<String, Shape> shapeByName() {
    Map<String, Shape> out = new HashMap<>();
    for (Shape shape : shapes()) {
      out.put(shape.quotName(), shape);
      out.put(shape.remName(), shape);
    }
    return out;
  }

  private static void catalogPins() {
    Map<String, Shape> byName = shapeByName();
    check("catalog-48-exact-names", byName.size() == 48 && shapes().size() == 24);
    check("catalog-no-float-names", byName.keySet().stream()
        .noneMatch(name -> name.contains("Float") || name.contains("Double")));
    for (Shape shape : shapes()) {
      int[] tiers = switch (shape.element()) {
        case "Int8", "Word8" -> new int[] {16, 32, 64};
        case "Int16", "Word16" -> new int[] {8, 16, 32};
        case "Int32", "Word32" -> new int[] {4, 8, 16};
        case "Int64", "Word64" -> new int[] {2, 4, 8};
        default -> throw new AssertionError("catalog element " + shape.element());
      };
      boolean tiered = false;
      for (int lanes : tiers) {
        tiered |= lanes == shape.lanes();
      }
      check("catalog-tier-" + shape.vector(), tiered);
    }
  }

  private static Path fixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/vecintdiv/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Doc readFixture(String name) throws Exception {
    Path path = fixture(name);
    check("fixture-present-" + name, path != null);
    return Reader.read(Files.readAllBytes(path));
  }

  /** Canonical local identities: sequential ordinals with matching var refs. */
  private static void pinIdentities(String tag, Bind bind) {
    Closure closure = (Closure) bind.rhs();
    Map<String, Integer> ords = new HashMap<>();
    List<Binder> params = closure.args();
    for (int i = 0; i < params.size(); i++) {
      Binder param = params.get(i);
      check(tag + "-ord-" + param.id().name(),
          param.id().isLocal() && param.id().ord() == i && ords.put(param.id().name(), i) == null);
    }
    OpE operation = (OpE) closure.body();
    for (Arg arg : operation.args()) {
      VarArg var = (VarArg) arg;
      Integer want = ords.get(var.id().name());
      check(tag + "-ref-" + var.id().name(),
          want != null && var.id().isLocal() && var.id().ord() == want);
    }
  }

  private static List<Rep> paramReps(Closure closure) {
    return closure.args().stream().flatMap(a -> a.reps().stream()).toList();
  }

  private static void pinPositiveBind(String file, Bind bind, Map<String, Shape> byName,
      Set<String> seen) {
    Closure closure = (Closure) bind.rhs();
    OpE operation = (OpE) closure.body();
    String op = operation.op().name();
    Shape shape = byName.get(op);
    check("positive-known-op-" + file + "-" + op, shape != null);
    Rep vec = shape.rep();
    check("positive-shape-" + op, operation.args().size() == 2
        && paramReps(closure).equals(List.of(vec, vec))
        && operation.resultReps().equals(List.of(vec))
        && closure.typeReps().equals(List.of(vec)));
    seen.add(op);
  }

  private static void pinNegativeBind(String file, Bind bind) {
    Closure closure = (Closure) bind.rhs();
    OpE operation = (OpE) closure.body();
    String op = operation.op().name();
    List<Rep> params = paramReps(closure);
    switch (file) {
      case "IntDivBadArity.jstg.json" -> check("negative-shape-" + file,
          op.equals("quotInt8X16#") && operation.args().size() == 1
              && params.equals(List.of(Rep.vec(16, "int8"))));
      case "IntDivBadArity3.jstg.json" -> check("negative-shape-" + file,
          op.equals("remInt8X16#") && operation.args().size() == 3);
      case "IntDivBadOperandRep.jstg.json" -> check("negative-shape-" + file,
          op.equals("quotInt16X8#") && params.equals(List.of(Rep.vec(8, "int16"), Rep.INT)));
      case "IntDivBadResultRep.jstg.json" -> check("negative-shape-" + file,
          op.equals("remWord32X4#") && operation.resultReps().equals(List.of(Rep.WORD)));
      case "IntDivElemMismatch.jstg.json" -> check("negative-shape-" + file,
          op.equals("remWord8X16#")
              && params.equals(List.of(Rep.vec(16, "word8"), Rep.vec(16, "int8"))));
      case "IntDivLaneMismatch.jstg.json" -> check("negative-shape-" + file,
          op.equals("quotInt8X16#")
              && params.equals(List.of(Rep.vec(16, "int8"), Rep.vec(32, "int8"))));
      case "IntDivUnknownOp.jstg.json" -> check("negative-shape-" + file,
          op.equals("quotInt8X15#") && operation.args().size() == 2);
      default -> throw new AssertionError("unexpected negative " + file);
    }
  }

  private static String negativeDiagnostic(String file) {
    return switch (file) {
      case "IntDivBadArity.jstg.json", "IntDivBadArity3.jstg.json" -> "arity";
      case "IntDivUnknownOp.jstg.json" -> "is not supported";
      default -> "expects";
    };
  }

  private static void fixtures() throws Exception {
    Map<String, Shape> byName = shapeByName();
    Set<String> seen = new HashSet<>();
    for (String name : POSITIVE_FIXTURES) {
      Doc doc = readFixture(name);
      int binds = 0;
      for (Item item : doc.bindings()) {
        BindGroup group = (BindGroup) item;
        check(name + "-singleton-group", !group.rec() && group.binds().size() == 1);
        for (Bind bind : group.binds()) {
          String refusal =
              new Admission(Map.of(doc.module(), doc)).admitBind(doc, bind).refusal();
          check("positive-admits-" + bind.binder().id().name(), refusal == null);
          pinIdentities("positive-" + bind.binder().id().name(), bind);
          pinPositiveBind(name, bind, byName, seen);
          binds++;
        }
      }
      check(name + "-six-binds", binds == 6);
    }
    check("positive-covers-all-48", seen.equals(byName.keySet()));
    int files = 0;
    for (String name : NEGATIVE_FIXTURES) {
      Doc doc = readFixture(name);
      check(name + "-single-bind-group", doc.bindings().size() == 1);
      for (Item item : doc.bindings()) {
        BindGroup group = (BindGroup) item;
        for (Bind bind : group.binds()) {
          pinIdentities("negative-" + name, bind);
          pinNegativeBind(name, bind);
          String refusal =
              new Admission(Map.of(doc.module(), doc)).admitBind(doc, bind).refusal();
          Expr body = ((Closure) bind.rhs()).body();
          String op = ((OpE) body).op().name();
          checkRefused("fixture-" + name + "-" + op, op, refusal, negativeDiagnostic(name));
          files++;
        }
      }
    }
    check("seven-refusal-fixtures-consumed", files == 7);
  }

  private static void registered() {
    for (Shape shape : shapes()) {
      for (String name : List.of(shape.quotName(), shape.remName())) {
        Primops.Spec spec = Primops.spec(name);
        Rep vec = shape.rep();
        check("registered-" + name, spec.arity() == 2 && spec.results() == 1
            && spec.argReps().equals(List.of(vec, vec))
            && spec.resultReps().equals(List.of(vec))
            && spec.argSlots() == 2 && spec.resultSlots() == 1);
        check("vec-physical-reference-" + name,
            spec.argIsRef(0) && spec.argIsRef(1) && spec.resultIsRef(0));
      }
    }
  }

  private static List<InvokeInstruction> vecOpsInvokes(Map<String, byte[]> classes) {
    return classes.entrySet().stream()
        .filter(entry -> entry.getKey().endsWith(".class"))
        .flatMap(entry -> ClassFile.of().parse(entry.getValue()).methods().stream())
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals("ghcjvm/rts/VecIntegralOps"))
        .map(e -> (InvokeInstruction) e)
        .toList();
  }

  private static void emission() throws Exception {
    int quot = 0;
    int rem = 0;
    for (String name : POSITIVE_FIXTURES) {
      Path path = fixture(name);
      check("emission-fixture-present-" + name, path != null);
      Map<String, byte[]> classes = Main.compile(List.of(path));
      // Every module class self-references (thisClass field access in <init>),
      // which bare ClassFile.verify cannot resolve: it fails every module
      // class, good or bad, with "Could not resolve class <Module>". The
      // production gate is Loader (parse + superclass + resolver-aware
      // verify + clinit/allowlist + defineClass through the JVM verifier),
      // which already allowlists VecIntegralOps/VecCarrier/Kind; a mistyped
      // helper call dies there. Same Loader.load idiom as
      // KillThreadResumeCheck.
      Map<String, byte[]> byInternal = new java.util.TreeMap<>();
      for (Map.Entry<String, byte[]> entry : classes.entrySet()) {
        if (entry.getKey().endsWith(".class")) {
          String key = entry.getKey();
          byInternal.put(key.substring(0, key.length() - ".class".length()), entry.getValue());
        }
      }
      Loader loader = new Loader(byInternal);
      for (Map.Entry<String, byte[]> entry : classes.entrySet()) {
        if (entry.getKey().endsWith(".class")) {
          String key = entry.getKey();
          String internalName = key.substring(0, key.length() - ".class".length());
          String rejection = null;
          try {
            loader.load(internalName, internalName);
          } catch (Loader.Rejected bad) {
            rejection = bad.getMessage();
          }
          if (rejection != null) {
            throw new AssertionError(
                "emission-verifies-" + name + "-" + key + ": " + rejection);
          }
          check("emission-verifies-" + name + "-" + key, true);
        }
      }
      List<InvokeInstruction> calls = vecOpsInvokes(classes);
      long fileQuot = calls.stream()
          .filter(call -> call.method().name().stringValue().equals("quot")).count();
      long fileRem = calls.stream()
          .filter(call -> call.method().name().stringValue().equals("rem")).count();
      check("emission-only-quot-rem-" + name,
          calls.stream().allMatch(call -> {
            String method = call.method().name().stringValue();
            return method.equals("quot") || method.equals("rem");
          }));
      check("emission-quot-thrice-" + name, fileQuot == 3);
      check("emission-rem-thrice-" + name, fileRem == 3);
      quot += (int) fileQuot;
      rem += (int) fileRem;
    }
    check("emission-quot-total-24", quot == 24);
    check("emission-rem-total-24", rem == 24);
  }

  private static void run() throws Exception {
    catalogPins();
    registered();
    fixtures();
    emission();
    System.out.println("vec-integral-emit-checks " + checks);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: VecIntegralEmitCheck");
    }
    run();
  }
}
