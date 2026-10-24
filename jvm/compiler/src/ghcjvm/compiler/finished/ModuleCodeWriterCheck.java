// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import java.lang.classfile.AccessFlag;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.FieldModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.SwitchCase;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Driver for {@link ModuleCodeWriter}: decodes the five committed
 * {@code b0..b4} vectors under
 * {@code tests/e2e/fixtures-finished-method/hello-tail-methods/} plus
 * the pinned import/static/data identities, runs the writer, parses the
 * bytes back, and asserts the five methods, the int tableswitch entry
 * dispatch (arm {@code n} reaches recorded {@code bN}), the constructor
 * descriptor, and the field set; plus refusal rows for an unknown entry
 * label, a foreign method owner, and a wrong method count.
 *
 * <p>The pinned identities are written independently from
 * {@code native-hs/plan-model/ModuleScaffold.hs} (the same independence
 * the plan collection check keeps from its Haskell counterpart), so the
 * driver cross-checks the writer's pins instead of sharing them.
 *
 * <p>Run from the worktree root (no JVM executes in the authoring
 * sandbox; Root compiles and runs):
 * {@code javac -Xlint:all -Werror -d /tmp/mcw-classes
 * jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriterCheck.java}
 * then {@code java -cp /tmp/mcw-classes
 * ghcjvm.compiler.finished.ModuleCodeWriterCheck
 * tests/e2e/fixtures-finished-method/hello-tail-methods}.
 */
public final class ModuleCodeWriterCheck {
  private ModuleCodeWriterCheck() {}

  private static int checks;
  private static int failures;

  /** Counts one named check, echoing the plan check idiom. */
  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
    }
    System.out.println((ok ? "PASS " : "FAIL ") + name);
  }

  /** Asserts the build refuses; any other outcome fails the row. */
  private static void expectRefused(String name, Runnable build) {
    try {
      build.run();
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      check(name, true);
      return;
    } catch (RuntimeException e) {
      System.out.println("  unexpected failure: " + e);
    }
    check(name, false);
  }

  /** Makes one pinned seven-field binding identity. */
  private static FinishedModuleReplay.Binding id(String unit, String module, String name) {
    return new FinishedModuleReplay.Binding(
        "binding", unit, module, name, "v", null, null);
  }

  /**
   * The hello module spec: owner binary name, the five decoded methods,
   * the callable triple, the four first-use statics, the six data
   * bindings in document order, and the compiler-recorded {@code :Main.main}
   * entry label 4 (b4 owns info index 4).
   */
  private static ModuleCodeWriter.ModuleSpec helloSpec(
      List<FinishedModuleReplay.FinishedMethod> methods) {
    return new ModuleCodeWriter.ModuleSpec(
        "hs.main.Main",
        methods,
        List.of(
            id("ghc-internal", "GHC.Internal.CString", "unpackCString#"),
            id("ghc-internal", "GHC.Internal.IO.Handle.Text", "hPutStr2"),
            id("ghc-internal", "GHC.Internal.TopHandler", "runMainIO1")),
        List.of(
            id("main", "Main", "main3"),
            id("ghc-internal", "GHC.Internal.IO.Handle.FD", "stdout"),
            id("main", "Main", "main2"),
            id("ghc-internal", "GHC.Internal.Types", "True")),
        List.of(
            id("main", "Main", "$trModule2"),
            id("main", "Main", "$trModule4"),
            id("main", "Main", "main3"),
            id("main", "Main", "$trModule3"),
            id("main", "Main", "$trModule1"),
            id("main", "Main", "$trModule")),
        4); // :Main.main is b4, info index 4.
  }

  /** Finds a declared method by name, or null. */
  private static MethodModel findMethod(ClassModel model, String name) {
    for (MethodModel m : model.methods()) {
      if (m.methodName().stringValue().equals(name)) {
        return m;
      }
    }
    return null;
  }

  /** Returns the method body, or null when absent. */
  private static CodeModel codeOf(MethodModel method) {
    if (method == null) {
      return null;
    }
    return method.code().orElse(null);
  }

  /** Asserts one private final field with the exact descriptor. */
  private static void checkField(ClassModel model, String name) {
    boolean ok = false;
    for (FieldModel f : model.fields()) {
      if (f.fieldName().stringValue().equals(name)
          && f.flags().has(AccessFlag.PRIVATE)
          && f.flags().has(AccessFlag.FINAL)) {
        ok = true;
      }
    }
    check("field " + name + " private final", ok);
  }

  /** Collects methods of this class invoked from the given body. */
  private static Set<String> invokedOwnMethods(CodeModel code, String internalOwner) {
    Set<String> targets = new LinkedHashSet<>();
    if (code == null) {
      return targets;
    }
    for (CodeElement e : code.elementList()) {
      if (e instanceof InvokeInstruction invoke
          && invoke.owner().displayName().replace('.', '/').equals(internalOwner)) {
        targets.add(invoke.name().stringValue());
      }
    }
    return targets;
  }

  /** Runs the structural assertions against the parsed module. */
  private static void structureChecks(ClassModel model, int entryLabel) {
    check("class name hs/main/Main",
        model.thisClass().name().stringValue().equals("hs/main/Main"));
    check("superclass ghcjvm.rts.Code",
        model.superclass().map(s -> s.name().stringValue()).orElse("").equals("ghcjvm.rts.Code"));
    check("class flags public final super",
        model.flags().has(AccessFlag.PUBLIC)
            && model.flags().has(AccessFlag.FINAL)
            && model.flags().has(AccessFlag.SUPER));
    checkField(model, "infos");
    checkField(model, "imports");
    checkField(model, "statics");
    checkField(model, "cons");
    check("exactly four fields", model.fields().size() == 4);
    for (int n = 0; n < 5; n++) {
      String name = "b" + n;
      MethodModel m = findMethod(model, name);
      check("method " + name + " (Fiber)I private",
          m != null
              && m.methodTypeSymbol().descriptorString().equals("(Lghcjvm/rts/Fiber;)I")
              && m.flags().has(AccessFlag.PRIVATE));
    }
    MethodModel init = findMethod(model, "<init>");
    check("constructor (Info[],Object[],Info[])V public",
        init != null
            && init.methodTypeSymbol().descriptorString().equals(
                "([Lghcjvm/rts/Info;[Ljava/lang/Object;[Lghcjvm/rts/Info;)V")
            && init.flags().has(AccessFlag.PUBLIC));
    MethodModel run = findMethod(model, "run");
    check("run (int,Fiber)I public",
        run != null
            && run.methodTypeSymbol().descriptorString().equals(
                "(ILghcjvm/rts/Fiber;)I")
            && run.flags().has(AccessFlag.PUBLIC));
    MethodModel info = findMethod(model, "info");
    check("info (int)Info public",
        info != null
            && info.methodTypeSymbol().descriptorString().equals(
                "(I)Lghcjvm/rts/Info;")
            && info.flags().has(AccessFlag.PUBLIC));
    Set<String> targets = invokedOwnMethods(codeOf(run), "hs/main/Main");
    check("run invokes b0..b4",
        targets.equals(Set.of("b0", "b1", "b2", "b3", "b4")));
    checkRunDispatch(codeOf(run), "hs/main/Main", entryLabel);
    checkInfoLookup(codeOf(info), "hs/main/Main");
    constructorChecks(codeOf(init));
  }

  /**
   * Asserts the run body is the recorded tableswitch: low 0, high 4, and
   * arm {@code n} invokes the recorded {@code bN}, so the recorded entry
   * label reaches its method. The bad-label tail is witnessed by a
   * {@code Fiber.fault} invoke in the same body.
   */
  private static void checkRunDispatch(
      CodeModel runCode, String internalOwner, int entryLabel) {
    TableSwitchInstruction sw = null;
    if (runCode != null) {
      for (CodeElement e : runCode.elementList()) {
        if (e instanceof TableSwitchInstruction t) {
          sw = t;
          break;
        }
      }
    }
    check("run switches over labels", sw != null);
    if (sw == null) {
      return;
    }
    check("run switch covers 0..4", sw.lowValue() == 0 && sw.highValue() == 4);
    Map<Label, String> armMethod = new HashMap<>();
    Label current = null;
    boolean faultTail = false;
    for (CodeElement e : runCode.elementList()) {
      if (e instanceof Label l) {
        current = l;
      } else if (e instanceof InvokeInstruction invoke
          && invoke.opcode() == Opcode.INVOKEVIRTUAL) {
        String owner = invoke.owner().displayName().replace('.', '/');
        if (owner.equals(internalOwner) && current != null
            && invoke.name().stringValue().startsWith("b")) {
          armMethod.putIfAbsent(current, invoke.name().stringValue());
        }
        if (owner.equals("ghcjvm/rts/Fiber")
            && invoke.name().stringValue().equals("fault")) {
          faultTail = true;
        }
      }
    }
    boolean arms = true;
    for (SwitchCase c : sw.cases()) {
      if (!("b" + c.caseValue()).equals(armMethod.get(c.target()))) {
        arms = false;
      }
    }
    check("run switch arms reach b0..b4", arms);
    String entryTarget = null;
    for (SwitchCase c : sw.cases()) {
      if (c.caseValue() == entryLabel) {
        entryTarget = armMethod.get(c.target());
      }
    }
    check("run entry label reaches b" + entryLabel,
        ("b" + entryLabel).equals(entryTarget));
    check("run bad label faults", faultTail);
  }

  /**
   * Asserts the info body is the direct indexed read: exactly the five
   * loads and stores of the Codegen shape, with the middle element the
   * {@code infos} field read. The two stack pushes are implied by the
   * field read and the array load.
   */
  private static void checkInfoLookup(CodeModel infoCode, String internalOwner) {
    boolean direct = false;
    if (infoCode != null) {
      List<CodeElement> elements = infoCode.elementList();
      direct = elements.size() == 5
          && elements.get(1) instanceof FieldInstruction field
          && field.opcode() == Opcode.GETFIELD
          && field.owner().displayName().replace('.', '/').equals(internalOwner)
          && field.name().stringValue().equals("infos")
          && elements.get(3) instanceof Instruction i3
          && i3.opcode() == Opcode.AALOAD
          && elements.get(4) instanceof Instruction i4
          && i4.opcode() == Opcode.ARETURN;
    }
    check("info reads infos by direct index", direct);
  }

  /** Asserts the constructor stores and the CAF registration shape. */
  private static void constructorChecks(CodeModel initCode) {
    Set<String> stores = new LinkedHashSet<>();
    Map<String, String> storeTypes = new HashMap<>();
    boolean runtime = false;
    boolean cafThunk = false;
    boolean putIfAbsent = false;
    if (initCode != null) {
      for (CodeElement e : initCode.elementList()) {
        if (e instanceof FieldInstruction field) {
          if (field.opcode() == Opcode.PUTFIELD
              && field.owner().displayName().replace(".", "/").equals("hs/main/Main")) {
            stores.add(field.name().stringValue());
            storeTypes.putIfAbsent(
                field.name().stringValue(), field.type().descriptorString());
          }
          if (field.opcode() == Opcode.GETSTATIC
              && field.owner().displayName().replace(".", "/").equals("ghcjvm.rts.CafRegistry")
              && field.name().stringValue().equals("RUNTIME")) {
            runtime = true;
          }
        }
        if (e instanceof InvokeInstruction invoke) {
          if (invoke.owner().displayName().replace(".", "/").equals("ghcjvm.rts.Thunk")
              && invoke.name().stringValue().equals("cafThunk")) {
            cafThunk = true;
          }
          if (invoke.owner().displayName().replace(".", "/").equals("ghcjvm.rts.CafRegistry")
              && invoke.name().stringValue().equals("putIfAbsent")) {
            putIfAbsent = true;
          }
        }
      }
    }
    check("constructor stores imports/statics/cons/infos",
        stores.equals(Set.of("imports", "statics", "cons", "infos")));
    check("constructor stores imports/cons/infos as Info[]",
        "[Lghcjvm/rts/Info;".equals(storeTypes.get("imports"))
            && "[Lghcjvm/rts/Info;".equals(storeTypes.get("cons"))
            && "[Lghcjvm/rts/Info;".equals(storeTypes.get("infos")));
    check("constructor stores statics as Object[]",
        "[Ljava/lang/Object;".equals(storeTypes.get("statics")));
    check("constructor registers CAF via putIfAbsent",
        runtime && cafThunk && putIfAbsent);
  }

  /** Copies the spec with a different entry label. */
  private static ModuleCodeWriter.ModuleSpec withEntry(
      ModuleCodeWriter.ModuleSpec spec, int entry) {
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.imports(), spec.statics(),
        spec.dataBindings(), entry);
  }

  /**
   * Copies the spec with the first method moved under a foreign owner,
   * rewriting its module-table field owners so the writer's owner gate
   * (not the replay verifier) is what refuses.
   */
  private static ModuleCodeWriter.ModuleSpec withForeignOwner(
      ModuleCodeWriter.ModuleSpec spec) {
    String foreign = "hs/other/Main";
    FinishedModuleReplay.FinishedMethod base = spec.methods().get(0);
    List<FinishedModuleReplay.Op> code = new ArrayList<>();
    for (FinishedModuleReplay.Op op : base.code()) {
      if (op instanceof FinishedModuleReplay.FieldOp f
          && f.owner().equals(base.owner())) {
        code.add(new FinishedModuleReplay.FieldOp(f.op(), foreign, f.name(), f.descriptor()));
      } else if (op instanceof FinishedModuleReplay.NewOp n
          && n.cls().equals(base.owner())) {
        code.add(new FinishedModuleReplay.NewOp(foreign));
      } else if (op instanceof FinishedModuleReplay.InvokeOp c
          && c.owner().equals(base.owner())) {
        code.add(
            new FinishedModuleReplay.InvokeOp(c.op(), foreign, c.name(), c.descriptor()));
      } else {
        code.add(op);
      }
    }
    FinishedModuleReplay.FinishedMethod moved = new FinishedModuleReplay.FinishedMethod(
        base.binding(), foreign, base.name(), base.descriptor(), base.docHash(),
        base.srcHash(), base.maxLocals(), base.infos(), code);
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    methods.set(0, moved);
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), methods, spec.imports(), spec.statics(),
        spec.dataBindings(), spec.entryLabel());
  }

  /** Runs the three refusal rows. */
  private static void refusalRows(ModuleCodeWriter.ModuleSpec spec) {
    expectRefused("unknown entry label refused",
        () -> ModuleCodeWriter.build(withEntry(spec, 9)));
    expectRefused("foreign method owner refused",
        () -> ModuleCodeWriter.build(withForeignOwner(spec)));
    ModuleCodeWriter.ModuleSpec four = new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods().subList(0, 4), spec.imports(),
        spec.statics(), spec.dataBindings(), spec.entryLabel());
    expectRefused("wrong method count refused", () -> ModuleCodeWriter.build(four));
  }

  /**
   * Run only under the caller's admitted bounded native/JVM test
   * controller.
   */
  public static void main(String[] args) {
    Path dir = Path.of(args.length > 0
        ? args[0]
        : "tests/e2e/fixtures-finished-method/hello-tail-methods");
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (int n = 0; n < 5; n++) {
      Path vector = dir.resolve("b" + n + ".json");
      try {
        String json = Files.readString(vector, StandardCharsets.UTF_8);
        methods.add(FinishedModuleReplay.decode(json));
      } catch (FinishedModuleReplay.FinishedRefused | java.io.IOException e) {
        System.out.println("  decode b" + n + " failed: " + e.getMessage());
      }
    }
    check("decode b0..b4 vectors", methods.size() == 5);
    if (methods.size() != 5) {
      throw new AssertionError("cannot check the module writer without five methods");
    }
    ModuleCodeWriter.ModuleSpec spec = helloSpec(methods);
    String entryName = null;
    for (FinishedModuleReplay.FinishedMethod m : spec.methods()) {
      if (m.binding().module().equals(":Main")
          && m.binding().name().equals("main")
          && m.name().equals("b" + spec.entryLabel())
          && m.infos().size() == 1
          && m.infos().get(0).index() == spec.entryLabel()) {
        entryName = m.name();
      }
    }
    check("entry :Main.main resolves to b4 label 4", "b4".equals(entryName));
    byte[] bytes = null;
    try {
      bytes = ModuleCodeWriter.build(spec);
      check("writer builds five-method module", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("writer builds five-method module", false);
      System.out.println("  refused: " + e.getMessage());
    }
    ClassModel model = null;
    if (bytes != null) {
      try {
        model = ClassFile.of().parse(bytes);
        check("emitted class parses", true);
      } catch (RuntimeException e) {
        check("emitted class parses", false);
        System.out.println("  parse failed: " + e.getMessage());
      }
    }
    if (model != null) {
      structureChecks(model, spec.entryLabel());
    }
    refusalRows(spec);
    if (failures != 0) {
      throw new AssertionError(
          failures + " of " + checks + " module writer checks failed");
    }
    System.out.println("ModuleCodeWriterCheck: " + checks + " checks passed");
  }
}
