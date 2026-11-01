// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.rts.CafRegistry;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Thunk;
import java.lang.reflect.AccessFlag;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.FieldModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.classfile.instruction.SwitchCase;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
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
 * the pinned method/import/static/data identities, runs the writer,
 * parses the bytes back, and asserts the five methods, the int
 * tableswitch entry dispatch (arm {@code n} reaches the recorded info
 * index {@code n}), the exact tableswitch case set plus the
 * {@code defaultTarget} fault tail, the constructor descriptor and
 * per-info factory operand order, the field set with descriptors, and
 * the exact canonical CAF key; plus refusal rows for an unknown entry
 * label, a foreign method owner, a wrong method count, a foreign
 * binding, a duplicate binding, a CAF kind flip, oversize table indices,
 * and a formal mutant, and fidelity mutants proving the emission tracks
 * the input.
 *
 * <p>The generic collection profile reuses decoded vectors only: b0
 * plus a worker-geometry b1 and a b2 re-indexed to b5 (a placement gap
 * at 2..4, entry at b5). It asserts the gapped three-method build, the
 * sparse tableswitch, entry placement, the constructor and per-info
 * fills, fidelity of names and lane counts, and refusal rows for an
 * empty collection, an unplaced entry, a name outside its info index,
 * a duplicate binding, duplicate indices, a THUNK off the static cell,
 * a frame resume, void imports, duplicate statics, and negative lane
 * counts, plus operand-bounds rows proving a placed high read
 * (infos[5]) builds while a hole read (infos[2]) and an out-of-range
 * read (infos[6]) refuse, and a Hello byte-identity pin proving the
 * collection path replays Hello-shaped specs byte-identically.
 *
 * <p>The entry/resume pair extension reuses the same decoded vectors:
 * b1 (worker FUNCTION) plus the b5 re-index carrying b1's binding as
 * the RETURN_POINT resume (legacy generic formal 0, one incoming word,
 * no saved refs, the entry's capture width). It asserts the pair
 * build, both dispatched targets with correct roles (entry arm reaches
 * the FUNCTION method, resume arm reaches the RETURN_POINT method),
 * the resume {@code Info.blockWithFormal} fill with its recorded
 * formal 0, and the swapped method order build; a second profile admits
 * two genuine pairs at once (each resume checked against its own entry
 * only); and refusal rows for a shared info, a repeated label, two
 * FUNCTIONs or two resumes or any THUNK half for one binding, a tripled
 * binding, two duplicated bindings where one half rides the CAF cell,
 * a cross-pair entry reuse, a pair on the static cell, and
 * resume geometry mutants (arity, incoming, saved, capture). A
 * pair-less frame resume still refuses exactly as before.
 *
 * <p>The frozen pair profile reuses the same pair specs with the resume
 * formal 1 and savedW 1 (the closed f914 profile: one incoming result
 * word, one saved word): the same builds, fills (with the {@code ldc}
 * formal 1), and order-independence run, plus refusal rows for
 * formal 2, a mutated entry formal, and for incoming/saved/capture
 * mutants that keep the valid frozen geometry. The legacy generic
 * profile (formal 0) and every refusal above are unchanged; the former
 * formal-1-refuses row is retired because the frozen profile now
 * admits it.
 *
 * <p>The sat-group extension builds a coordinated two-method group over
 * the same decoded vectors (b1 entry plus b2 as the refs-only
 * {@code main1_sat} sat action): it asserts the sat fill keeps the
 * recorded {@code <owner>_sat} runtime Info name while the entry fill
 * keeps the canonical public name, both in the emitted fills and
 * through the generated {@code info} lookup, and refusal rows for a
 * forged sat geometry, an unknown owner, a duplicated owner, an
 * unlisted public same-binding method, and a table-shadowed group
 * member, so listed groups route only when exactly admitted (the
 * admittedMainGroups size gate).
 *
 * <p>Scope: these rows are dispatch-shape controls only — they pin
 * which labels dispatch to which roles with which recorded geometry,
 * not frame execution.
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

  /** Asserts the build refuses with a message naming the requirement. */
  private static void expectRefusedContaining(String name, Runnable build, String want) {
    try {
      build.run();
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      boolean named = expected.getMessage() != null && expected.getMessage().contains(want);
      if (!named) {
        System.out.println("  refusal misses " + want + ": " + expected.getMessage());
      }
      check(name, named);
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

  /** The five expected full method bindings in b0..b4 order. */
  private static List<FinishedModuleReplay.Binding> expectedMethodBindings() {
    return List.of(
        id("main", "Main", "main2"),
        id("main", "Main", "main1"),
        id("main", "Main", "main"),
        id("main", "Main", "main4"),
        id("main", ":Main", "main"));
  }

  /** Factory signatures rebuilt to mirror the writer's emission. */
  private static final ClassDesc CD_INFO_RTS = ClassDesc.of("ghcjvm.rts.Info");

  /** Block-factory descriptors, rebuilt rather than transcribed. */
  private static final MethodTypeDesc MT_BLOCK_WITH_FORMAL = MethodTypeDesc.of(
      CD_INFO_RTS,
      ClassDesc.of("ghcjvm.rts.Code"),
      CD_int,
      CD_int,
      ClassDesc.ofDescriptor("Ljava/lang/String;"),
      CD_int,
      CD_int,
      CD_int,
      CD_int,
      CD_int);

  /** Thunk-factory descriptor, rebuilt rather than transcribed. */
  private static final MethodTypeDesc MT_THUNK_BLOCK = MethodTypeDesc.of(
      CD_INFO_RTS,
      ClassDesc.of("ghcjvm.rts.Code"),
      CD_int,
      ClassDesc.ofDescriptor("Ljava/lang/String;"),
      CD_int,
      CD_int,
      CD_int,
      CD_int,
      ClassDesc.ofDescriptor("Z"));

  /** Plain-block descriptor, rebuilt rather than transcribed. */
  private static final MethodTypeDesc MT_BLOCK = MethodTypeDesc.of(
      CD_INFO_RTS,
      ClassDesc.of("ghcjvm.rts.Code"),
      CD_int,
      CD_int,
      ClassDesc.ofDescriptor("Ljava/lang/String;"),
      CD_int,
      CD_int,
      CD_int,
      CD_int);

  /**
   * The hello module spec: owner binary name, the five decoded methods,
   * the five expected full method bindings in b0..b4 order, the callable
   * triple, the four first-use statics, the six data bindings in document
   * order, and the compiler-recorded {@code :Main.main} entry label 4
   * (b4 owns info index 4).
   */
  private static ModuleCodeWriter.ModuleSpec helloSpec(
      List<FinishedModuleReplay.FinishedMethod> methods) {
    List<FinishedModuleReplay.Binding> bindings = expectedMethodBindings();
    boolean agree = methods.size() == 5;
    if (agree) {
      for (int n = 0; n < 5; n++) {
        if (!methods.get(n).binding().equals(bindings.get(n))) {
          agree = false;
        }
      }
    }
    check("vectors carry the five expected bindings", agree);
    return new ModuleCodeWriter.ModuleSpec(
        "hs.main.Main",
        methods,
        bindings,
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
  private static void checkField(ClassModel model, String name, String descriptor) {
    boolean ok = false;
    for (FieldModel f : model.fields()) {
      if (f.fieldName().stringValue().equals(name)
          && f.fieldTypeSymbol().descriptorString().equals(descriptor)
          && f.flags().has(AccessFlag.PRIVATE)
          && f.flags().has(AccessFlag.FINAL)) {
        ok = true;
      }
    }
    check("field " + name + " " + descriptor + " private final", ok);
  }

  /** Collects methods of this class invoked from the given body. */
  private static Set<String> invokedOwnMethods(CodeModel code, String internalOwner) {
    Set<String> targets = new LinkedHashSet<>();
    if (code == null) {
      return targets;
    }
    for (CodeElement e : code.elementList()) {
      if (e instanceof InvokeInstruction invoke
          && invoke.method().owner().asInternalName().equals(internalOwner)) {
        targets.add(invoke.method().name().stringValue());
      }
    }
    return targets;
  }

  /** Mirrors the HeapClosureEmitCheck load idiom for one load slot. */
  private static boolean isLoadSlot(CodeElement e, String prefix, int slot) {
    return e instanceof LoadInstruction load
        && load.opcode().name().startsWith(prefix)
        && load.slot() == slot;
  }

  /**
   * Renders one body element as a comparable token for fill matching. The
   * constant token carries the constant's runtime type: a bare value would
   * erase an int {@code 1} versus a String {@code "1"} into the same token.
   */
  private static String token(CodeElement e) {
    if (e instanceof ConstantInstruction c) {
      Object value = c.constantValue();
      String type = value == null ? "null" : value.getClass().getSimpleName();
      return "C:" + type + ":" + value;
    }
    if (e instanceof InvokeInstruction invoke) {
      return "INVOKE:" + invoke.opcode().name() + ":"
          + invoke.method().owner().asInternalName() + "."
          + invoke.method().name().stringValue() + ":"
          + invoke.method().type().stringValue();
    }
    if (e instanceof FieldInstruction field) {
      return "FIELD:" + field.opcode().name() + ":"
          + field.field().owner().asInternalName() + "."
          + field.name().stringValue() + ":"
          + field.type().stringValue();
    }
    if (e instanceof LoadInstruction load) {
      return "LOAD:" + load.opcode().name() + ":" + load.slot();
    }
    if (e instanceof Instruction in) {
      return "OP:" + in.opcode().name();
    }
    return "OTHER:" + e.getClass().getSimpleName();
  }

  /** Runs the structural assertions against the parsed module. */
  private static void structureChecks(
      ClassModel model, ModuleCodeWriter.ModuleSpec spec) {
    int entryLabel = spec.entryLabel();
    check("class name hs/main/Main",
        model.thisClass().asInternalName().equals("hs/main/Main"));
    check("superclass ghcjvm.rts.Code",
        model.superclass().map(s -> s.asInternalName().equals("ghcjvm/rts/Code")).orElse(false));
    check("class flags public final super",
        model.flags().has(AccessFlag.PUBLIC)
            && model.flags().has(AccessFlag.FINAL)
            && model.flags().has(AccessFlag.SUPER));
    checkField(model, "infos", "[Lghcjvm/rts/Info;");
    checkField(model, "imports", "[Lghcjvm/rts/Info;");
    checkField(model, "statics", "[Ljava/lang/Object;");
    checkField(model, "cons", "[Lghcjvm/rts/Info;");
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
    checkRunDispatch(codeOf(run), "hs/main/Main", entryLabel, spec.methods());
    checkInfoLookup(codeOf(info), "hs/main/Main");
    constructorChecks(codeOf(init), spec);
  }

  /**
   * Asserts the run body is the recorded tableswitch: low 0, high 4, the
   * exact case set {0,1,2,3,4} with arm {@code n} invoking the method
   * whose recorded info index is {@code n}, and the default target
   * reaching the {@code Fiber.fault} tail. The tail call is outside the
   * replay grammar (only {@code Fiber.pushInfo} is admittable), so it is
   * asserted structurally (Codegen {@code runSingle} lines 973-1003).
   */
  private static void checkRunDispatch(
      CodeModel runCode, String internalOwner, int entryLabel,
      List<FinishedModuleReplay.FinishedMethod> methods) {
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
    Set<Integer> values = new LinkedHashSet<>();
    for (SwitchCase c : sw.cases()) {
      values.add(c.caseValue());
    }
    check("run switch cases are exactly 0..4",
        sw.cases().size() == 5 && values.equals(Set.of(0, 1, 2, 3, 4)));
    Map<Integer, String> indexToName = new HashMap<>();
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      if (m.infos().size() == 1) {
        indexToName.put(m.infos().get(0).index(), m.name());
      }
    }
    Map<Label, String> armMethod = new HashMap<>();
    Label current = null;
    Label faultLabel = null;
    for (CodeElement e : runCode.elementList()) {
      if (e instanceof Label l) {
        current = l;
      } else if (e instanceof InvokeInstruction invoke
          && invoke.opcode() == Opcode.INVOKEVIRTUAL) {
        if (invoke.method().owner().asInternalName().equals(internalOwner)
            && current != null) {
          armMethod.putIfAbsent(current, invoke.method().name().stringValue());
        }
        if (invoke.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && invoke.method().name().stringValue().equals("fault")) {
          faultLabel = current;
        }
      }
    }
    boolean arms = true;
    for (SwitchCase c : sw.cases()) {
      String want = indexToName.get(c.caseValue());
      if (want == null || !want.equals(armMethod.get(c.target()))) {
        arms = false;
      }
    }
    check("run switch arms reach their own index", arms);
    String entryWant = indexToName.get(entryLabel);
    String entryTarget = null;
    for (SwitchCase c : sw.cases()) {
      if (c.caseValue() == entryLabel) {
        entryTarget = armMethod.get(c.target());
      }
    }
    check("run entry label reaches its own method",
        entryWant != null && entryWant.equals(entryTarget));
    boolean tail = faultLabel != null && sw.defaultTarget() == faultLabel
        && tailShape(runCode, faultLabel);
    check("run default reaches the Fiber.fault tail", tail);
  }

  /**
   * Asserts the bad-label tail is structurally the fault sequence: the
   * default-target label is immediately followed by exactly aload_2, the
   * message ldc, the {@code Fiber.fault} call, and ireturn.
   */
  private static boolean tailShape(CodeModel runCode, Label bad) {
    List<CodeElement> elements = runCode.elementList();
    int at = -1;
    for (int i = 0; i < elements.size(); i++) {
      if (elements.get(i) == bad) {
        at = i;
      }
    }
    if (at < 0) {
      return false;
    }
    List<Instruction> rest = new ArrayList<>();
    for (int i = at + 1; i < elements.size(); i++) {
      if (elements.get(i) instanceof Instruction in) {
        rest.add(in);
      }
    }
    if (rest.size() != 4) {
      return false;
    }
    if (!isLoadSlot(rest.get(0), "ALOAD", 2)) {
      return false;
    }
    if (!(rest.get(1) instanceof ConstantInstruction ldc)
        || !ldc.constantValue().equals("no block with this label")) {
      return false;
    }
    if (!(rest.get(2) instanceof InvokeInstruction invoke)
        || invoke.opcode() != Opcode.INVOKEVIRTUAL
        || !invoke.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
        || !invoke.method().name().stringValue().equals("fault")) {
      return false;
    }
    return rest.get(3).opcode() == Opcode.IRETURN;
  }

  /**
   * Asserts the info body is the direct indexed read: the operand load
   * order first (aload_0 for the receiver, iload_1 for the index), then
   * the five-element Codegen shape with the {@code infos} field read in
   * the middle. The two stack pushes are implied by the field read and
   * the array load.
   */
  private static void checkInfoLookup(CodeModel infoCode, String internalOwner) {
    boolean prefix = false;
    boolean body = false;
    if (infoCode != null) {
      List<CodeElement> elements = infoCode.elementList();
      prefix = elements.size() == 5
          && isLoadSlot(elements.get(0), "ALOAD", 0)
          && isLoadSlot(elements.get(2), "ILOAD", 1);
      if (elements.size() == 5
          && elements.get(1) instanceof FieldInstruction field
          && field.opcode() == Opcode.GETFIELD
          && field.field().owner().asInternalName().equals(internalOwner)
          && field.name().stringValue().equals("infos")
          && elements.get(3) instanceof Instruction i3
          && i3.opcode() == Opcode.AALOAD
          && elements.get(4) instanceof Instruction i4
          && i4.opcode() == Opcode.ARETURN) {
        body = true;
      }
    }
    check("info loads receiver then operand", prefix);
    check("info reads infos by direct index", prefix && body);
  }

  /** Asserts the constructor stores and the CAF registration shape. */
  private static void constructorChecks(
      CodeModel initCode, ModuleCodeWriter.ModuleSpec spec) {
    Set<String> stores = new LinkedHashSet<>();
    Map<String, String> storeTypes = new HashMap<>();
    List<String> putOrder = new ArrayList<>();
    boolean runtime = false;
    boolean cafThunk = false;
    boolean putIfAbsent = false;
    String cafKey = null;
    int cafKeyCount = 0;
    if (initCode != null) {
      for (CodeElement e : initCode.elementList()) {
        if (e instanceof FieldInstruction field) {
          if (field.opcode() == Opcode.PUTFIELD
              && field.field().owner().asInternalName().equals("hs/main/Main")) {
            stores.add(field.name().stringValue());
            storeTypes.putIfAbsent(
                field.name().stringValue(), field.type().stringValue());
            putOrder.add(field.name().stringValue());
          }
          if (field.opcode() == Opcode.GETSTATIC
              && field.field().owner().asInternalName().equals("ghcjvm/rts/CafRegistry")
              && field.name().stringValue().equals("RUNTIME")) {
            runtime = true;
          }
        }
        if (e instanceof InvokeInstruction invoke) {
          if (invoke.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")
              && invoke.method().name().stringValue().equals("cafThunk")) {
            cafThunk = true;
          }
          if (invoke.method().owner().asInternalName().equals("ghcjvm/rts/CafRegistry")
              && invoke.method().name().stringValue().equals("putIfAbsent")) {
            putIfAbsent = true;
          }
        }
        if (e instanceof ConstantInstruction c
            && c.constantValue() instanceof String s
            && s.startsWith("Main.{")) {
          cafKey = s;
          cafKeyCount++;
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
    check("constructor stores each field exactly once in order",
        putOrder.equals(List.of("imports", "statics", "cons", "infos")));
    check("constructor registers CAF via putIfAbsent",
        runtime && cafThunk && putIfAbsent);
    String exactKey =
        "Main.{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main2\",\"ns\":\"v\",\"unit\":\"main\"}";
    check("constructor CAF key is the exact canonical string",
        exactKey.equals(cafKey) && cafKeyCount == 1);
    check("writer canonicalKey agrees with the exact string",
        ModuleCodeWriter.canonicalKey(spec.methods().get(0).binding()).equals(exactKey));
    checkFactoryFills(initCode, spec);
  }

  /** Accepted public runtime name mirroring the writer's publicInfoNames. */
  private static String runtimeInfoName(
      FinishedModuleReplay.Binding binding, FinishedModuleReplay.MethodInfo info) {
    String base = binding.module() + "." + binding.name();
    return binding.ord() == null ? base : base + "#" + binding.ord();
  }

  /**
   * Mechanical parity with the writer's {@code emitMethodInfo}: a public
   * entry carries {@code module.name[#ord]}, while a resume
   * ({@code RETURN_POINT}) keeps its recorded name. Private, lexical,
   * algebraic and local-function positions likewise keep recorded names;
   * no profile built through these helpers carries such contexts, so the
   * kind gate alone decides here.
   */
  private static String expectedRuntimeName(FinishedModuleReplay.FinishedMethod method) {
    FinishedModuleReplay.MethodInfo info = method.infos().get(0);
    if (info.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT)) {
      return info.name();
    }
    return runtimeInfoName(method.binding(), info);
  }

  private static List<String> expectedFill(FinishedModuleReplay.MethodInfo info) {
    return expectedFill(info, info.name());
  }

  /**
   * Builds the expected token window for one {@code infos} fill,
   * mirroring the operand order and count of the writer's
   * {@code emitMethodInfo}: the DUP opening the fill, the slot label,
   * the receiver, the info label, the kind or name head, the lane
   * counts, the formal or slots, the factory call, and the aastore
   * close.
   */
  private static List<String> expectedFill(FinishedModuleReplay.MethodInfo info, String runtimeName) {
    List<String> tokens = new ArrayList<>();
    tokens.add("OP:DUP");
    tokens.add("C:Integer:" + info.index());
    tokens.add("LOAD:ALOAD_0:0");
    tokens.add("C:Integer:" + info.index());
    if (info.kind().equals(FinishedModuleReplay.InfoKind.THUNK)) {
      tokens.add("C:String:" + runtimeName);
      tokens.add("C:Integer:" + info.incomingW());
      tokens.add("C:Integer:" + info.incomingR());
      tokens.add("C:Integer:" + info.savedW());
      tokens.add("C:Integer:" + info.savedR());
      tokens.add("C:Integer:" + (info.captureWordsFullWidth() ? 1 : 0));
      tokens.add("INVOKE:INVOKESTATIC:ghcjvm/rts/Info.thunkBlock:"
          + MT_THUNK_BLOCK.descriptorString());
    } else {
      int kind = info.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION) ? 1 : 2;
      tokens.add("C:Integer:" + kind);
      tokens.add("C:String:" + runtimeName);
      tokens.add("C:Integer:" + info.incomingW());
      tokens.add("C:Integer:" + info.incomingR());
      if (info.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
          || info.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT)) {
        // Explicit formal arity for both dispatch roles: the resume
        // half carries its recorded closed-profile formal (0 legacy
        // generic, 1 frozen pair) through blockWithFormal.
        tokens.add("C:Integer:" + info.formalArity());
        tokens.add("C:Integer:" + info.savedW());
        tokens.add("C:Integer:" + info.savedR());
        tokens.add("INVOKE:INVOKESTATIC:ghcjvm/rts/Info.blockWithFormal:"
            + MT_BLOCK_WITH_FORMAL.descriptorString());
      } else {
        tokens.add("C:Integer:" + info.savedW());
        tokens.add("C:Integer:" + info.savedR());
        tokens.add("INVOKE:INVOKESTATIC:ghcjvm/rts/Info.block:"
            + MT_BLOCK.descriptorString());
      }
    }
    tokens.add("OP:AASTORE");
    return tokens;
  }

  /**
   * Asserts each of the five fills matches its expected token window
   * exactly: one DUP opens each fill (the CAF tail has none), and the
   * window comparison pins operand order and count, so a dropped or
   * reordered operand fails the row.
   */
  private static void checkFactoryFills(
      CodeModel initCode, ModuleCodeWriter.ModuleSpec spec) {
    List<String> actual = new ArrayList<>();
    if (initCode != null) {
      for (CodeElement e : initCode.elementList()) {
        if (e instanceof Instruction) {
          actual.add(token(e));
        }
      }
    }
    List<Integer> dups = new ArrayList<>();
    for (int i = 0; i < actual.size(); i++) {
      if (actual.get(i).equals("OP:DUP")) {
        dups.add(i);
      }
    }
    check("constructor has five info fills", dups.size() == 5);
    if (dups.size() != 5) {
      return;
    }
    boolean order = true;
    for (int n = 0; n < 5; n++) {
      FinishedModuleReplay.FinishedMethod method = spec.methods().get(n);
      List<String> want = expectedFill(method.infos().get(0),
          runtimeInfoName(method.binding(), method.infos().get(0)));
      int from = dups.get(n);
      int to = Math.min(from + want.size(), actual.size());
      if (!actual.subList(from, to).equals(want)) {
        order = false;
        System.out.println("  fill b" + n + " differs: want " + want
            + " got " + actual.subList(from, to));
      }
    }
    check("constructor fills mirror emitBlockInfo operand order/count", order);
  }

  /** Tokenizes the constructor body of freshly built class bytes. */
  private static List<String> initTokens(byte[] bytes) {
    ClassModel model = ClassFile.of().parse(bytes);
    CodeModel code = codeOf(findMethod(model, "<init>"));
    List<String> tokens = new ArrayList<>();
    if (code != null) {
      for (CodeElement e : code.elementList()) {
        if (e instanceof Instruction) {
          tokens.add(token(e));
        }
      }
    }
    return tokens;
  }

  /** Rebuilds the spec with the same methods and new method bindings. */
  private static ModuleCodeWriter.ModuleSpec withMethods(
      ModuleCodeWriter.ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), methods, spec.methodBindings(), spec.imports(),
        spec.statics(), spec.dataBindings(), spec.entryLabel(), spec.ownerModule());
  }

  /** Copies the spec with a different entry label. */
  private static ModuleCodeWriter.ModuleSpec withEntry(
      ModuleCodeWriter.ModuleSpec spec, int entry) {
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.methodBindings(), spec.imports(),
        spec.statics(), spec.dataBindings(), entry);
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
    return withMethods(spec, methods);
  }

  /** Copies the spec with one method's binding name changed. */
  private static ModuleCodeWriter.ModuleSpec withBindingName(
      ModuleCodeWriter.ModuleSpec spec, int method, String name) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.Binding renamed = new FinishedModuleReplay.Binding(
        base.binding().entity(), base.binding().unit(), base.binding().module(),
        name, base.binding().ns(), base.binding().ord(), base.binding().parent());
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        renamed, base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(), base.infos(), base.code()));
    return withMethods(spec, methods);
  }

  /**
   * Copies the spec with one method's binding renamed in both the method
   * record and the bindings table: the coordinated rename shape (unlike
   * {@link #withBindingName}, which renames only the record and keeps the
   * table disagreeing). The admission gates require position-wise
   * record/table agreement, so only the coordinated shape still builds;
   * the fidelity rows use this helper while the refusal rows keep the
   * disagreeing {@link #withBindingName} shape.
   */
  private static ModuleCodeWriter.ModuleSpec withBindingRename(
      ModuleCodeWriter.ModuleSpec spec, int method, String name) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.Binding renamed = new FinishedModuleReplay.Binding(
        base.binding().entity(), base.binding().unit(), base.binding().module(),
        name, base.binding().ns(), base.binding().ord(), base.binding().parent());
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        renamed, base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(), base.infos(), base.code()));
    List<FinishedModuleReplay.Binding> bindings = new ArrayList<>(spec.methodBindings());
    bindings.set(method, renamed);
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), methods, List.copyOf(bindings), spec.imports(),
        spec.statics(), spec.dataBindings(), spec.entryLabel(), spec.ownerModule(),
        spec.constructorBindings(), spec.privateInfos(), spec.lexicalInfos(),
        spec.bodyLiterals(), spec.constructorLayouts(), spec.algebraicInfos(),
        spec.localFunctionInfos(), spec.spineScopes(), spec.capturedThunkInfos(),
        spec.mainGroupInfos());
  }

  /**
   * Copies the spec with source-proven Main-group routing attached,
   * preserving every other table: the groups resolve against the
   * method records while the bindings table stays coordinated.
   */
  private static ModuleCodeWriter.ModuleSpec withMainGroupInfos(
      ModuleCodeWriter.ModuleSpec spec, List<MainGroupInfoContext> groups) {
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.methodBindings(), spec.imports(),
        spec.statics(), spec.dataBindings(), spec.entryLabel(), spec.ownerModule(),
        spec.constructorBindings(), spec.privateInfos(), spec.lexicalInfos(),
        spec.bodyLiterals(), spec.constructorLayouts(), spec.algebraicInfos(),
        spec.localFunctionInfos(), spec.spineScopes(), spec.capturedThunkInfos(),
        groups);
  }

  /**
   * Copies the spec with one bindings-table entry renamed while the
   * method record is kept: the shadowed shape where the table no
   * longer matches the resolved group.
   */
  private static ModuleCodeWriter.ModuleSpec withTableBinding(
      ModuleCodeWriter.ModuleSpec spec, int position,
      FinishedModuleReplay.Binding binding) {
    List<FinishedModuleReplay.Binding> bindings = new ArrayList<>(spec.methodBindings());
    bindings.set(position, binding);
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), List.copyOf(bindings), spec.imports(),
        spec.statics(), spec.dataBindings(), spec.entryLabel(), spec.ownerModule(),
        spec.constructorBindings(), spec.privateInfos(), spec.lexicalInfos(),
        spec.bodyLiterals(), spec.constructorLayouts(), spec.algebraicInfos(),
        spec.localFunctionInfos(), spec.spineScopes(), spec.capturedThunkInfos(),
        spec.mainGroupInfos());
  }

  /** Copies the spec with one method carrying another method's binding. */
  private static ModuleCodeWriter.ModuleSpec withBindingCopy(
      ModuleCodeWriter.ModuleSpec spec, int dst, int src) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(dst);
    methods.set(dst, new FinishedModuleReplay.FinishedMethod(
        methods.get(src).binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(), base.infos(), base.code()));
    return withMethods(spec, methods);
  }

  /** Copies the spec with one method's info kind changed. */
  private static ModuleCodeWriter.ModuleSpec withKind(
      ModuleCodeWriter.ModuleSpec spec, int method,
      FinishedModuleReplay.InfoKind kind) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.MethodInfo info = base.infos().get(0);
    FinishedModuleReplay.MethodInfo changed = new FinishedModuleReplay.MethodInfo(
        info.index(), kind, info.name(), info.formalArity(),
        info.incomingW(), info.incomingR(), info.savedW(), info.savedR(),
        info.captureWordsFullWidth());
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        List.of(changed), base.code()));
    return withMethods(spec, methods);
  }

  /** Copies the spec with one method's info formal arity changed. */
  private static ModuleCodeWriter.ModuleSpec withFormal(
      ModuleCodeWriter.ModuleSpec spec, int method, int formal) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.MethodInfo info = base.infos().get(0);
    FinishedModuleReplay.MethodInfo changed = new FinishedModuleReplay.MethodInfo(
        info.index(), info.kind(), info.name(), formal,
        info.incomingW(), info.incomingR(), info.savedW(), info.savedR(),
        info.captureWordsFullWidth());
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        List.of(changed), base.code()));
    return withMethods(spec, methods);
  }

  /** Copies the spec with one method's info name changed (name lane). */
  private static ModuleCodeWriter.ModuleSpec withInfoName(
      ModuleCodeWriter.ModuleSpec spec, int method, String name) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.MethodInfo info = base.infos().get(0);
    FinishedModuleReplay.MethodInfo renamed = new FinishedModuleReplay.MethodInfo(
        info.index(), info.kind(), name, info.formalArity(),
        info.incomingW(), info.incomingR(), info.savedW(), info.savedR(),
        info.captureWordsFullWidth());
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        List.of(renamed), base.code()));
    return withMethods(spec, methods);
  }

  /**
   * Copies the spec with one module-table read index changed: the
   * {@code occurrence}-th owned {@code getfield} window on
   * {@code field} in the method's code carries {@code value}.
   */
  private static ModuleCodeWriter.ModuleSpec withTableIndex(
      ModuleCodeWriter.ModuleSpec spec, int method, String field,
      int occurrence, int value) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    List<FinishedModuleReplay.Op> code = new ArrayList<>(base.code());
    int seen = 0;
    for (int i = 0; i + 2 < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.FieldOp f
          && f.op().equals("getfield")
          && f.owner().equals(base.owner())
          && f.name().equals(field)
          && code.get(i + 1) instanceof FinishedModuleReplay.LdcIntOp
          && code.get(i + 2) instanceof FinishedModuleReplay.ArrayOp a
          && a.op().equals("aaload")) {
        if (seen == occurrence) {
          code.set(i + 1, new FinishedModuleReplay.LdcIntOp(value));
          break;
        }
        seen++;
      }
    }
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(), base.infos(), code));
    return withMethods(spec, methods);
  }

  /** Copies the spec with one method's info lane counts changed. */
  private static ModuleCodeWriter.ModuleSpec withCounts(
      ModuleCodeWriter.ModuleSpec spec, int method, int formal, int inW, int inR) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.MethodInfo info = base.infos().get(0);
    FinishedModuleReplay.MethodInfo changed = new FinishedModuleReplay.MethodInfo(
        info.index(), info.kind(), info.name(), formal,
        inW, inR, info.savedW(), info.savedR(),
        info.captureWordsFullWidth());
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        List.of(changed), base.code()));
    return withMethods(spec, methods);
  }

  /**
   * Copies the spec with one method re-indexed: the name follows the
   * new module-global index while the binding and code travel
   * unchanged, so a placement gap opens without inventing a body.
   */
  private static ModuleCodeWriter.ModuleSpec withIndex(
      ModuleCodeWriter.ModuleSpec spec, int method, int index) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.MethodInfo info = base.infos().get(0);
    FinishedModuleReplay.MethodInfo changed = new FinishedModuleReplay.MethodInfo(
        index, info.kind(), info.name(), info.formalArity(),
        info.incomingW(), info.incomingR(), info.savedW(), info.savedR(),
        info.captureWordsFullWidth());
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), "b" + index, base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        List.of(changed), base.code()));
    return withMethods(spec, methods);
  }

  /** Copies the spec with one method renamed, index and binding kept. */
  private static ModuleCodeWriter.ModuleSpec withMethodName(
      ModuleCodeWriter.ModuleSpec spec, int method, String name) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), name, base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        base.infos(), base.code()));
    return withMethods(spec, methods);
  }

  /**
   * Copies the spec with one method riding another method's binding in
   * both the method record and the bindings table: the coordinated
   * shared-binding shape (unlike {@link #withBindingCopy}, which
   * copies only the record and keeps the table disagreeing).
   */
  private static ModuleCodeWriter.ModuleSpec withSharedBinding(
      ModuleCodeWriter.ModuleSpec spec, int dst, int src) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(dst);
    FinishedModuleReplay.Binding binding = methods.get(src).binding();
    methods.set(dst, new FinishedModuleReplay.FinishedMethod(
        binding, base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        base.infos(), base.code()));
    List<FinishedModuleReplay.Binding> bindings = new ArrayList<>(spec.methodBindings());
    bindings.set(dst, binding);
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), methods, List.copyOf(bindings), spec.imports(),
        spec.statics(), spec.dataBindings(), spec.entryLabel());
  }

  /** Copies the spec with one method's info saved counts changed. */
  private static ModuleCodeWriter.ModuleSpec withSaved(
      ModuleCodeWriter.ModuleSpec spec, int method, int savedW, int savedR) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.MethodInfo info = base.infos().get(0);
    FinishedModuleReplay.MethodInfo changed = new FinishedModuleReplay.MethodInfo(
        info.index(), info.kind(), info.name(), info.formalArity(),
        info.incomingW(), info.incomingR(), savedW, savedR,
        info.captureWordsFullWidth());
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        List.of(changed), base.code()));
    return withMethods(spec, methods);
  }

  /** Copies the spec with one method's info capture width changed. */
  private static ModuleCodeWriter.ModuleSpec withCapture(
      ModuleCodeWriter.ModuleSpec spec, int method, boolean fullWidth) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(method);
    FinishedModuleReplay.MethodInfo info = base.infos().get(0);
    FinishedModuleReplay.MethodInfo changed = new FinishedModuleReplay.MethodInfo(
        info.index(), info.kind(), info.name(), info.formalArity(),
        info.incomingW(), info.incomingR(), info.savedW(), info.savedR(),
        fullWidth);
    methods.set(method, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        List.of(changed), base.code()));
    return withMethods(spec, methods);
  }

  /** Copies the spec with one method carrying another method's infos. */
  private static ModuleCodeWriter.ModuleSpec withInfoCopy(
      ModuleCodeWriter.ModuleSpec spec, int dst, int src) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    FinishedModuleReplay.FinishedMethod base = methods.get(dst);
    List<FinishedModuleReplay.MethodInfo> infos = methods.get(src).infos();
    methods.set(dst, new FinishedModuleReplay.FinishedMethod(
        base.binding(), base.owner(), base.name(), base.descriptor(),
        base.docHash(), base.srcHash(), base.maxLocals(),
        infos, base.code()));
    return withMethods(spec, methods);
  }

  /** Copies the spec with a replaced statics table. */
  private static ModuleCodeWriter.ModuleSpec withStatics(
      ModuleCodeWriter.ModuleSpec spec, List<FinishedModuleReplay.Binding> statics) {
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.methodBindings(), spec.imports(),
        statics, spec.dataBindings(), spec.entryLabel());
  }

  /** Copies the spec with two method positions swapped with their bindings. */
  private static ModuleCodeWriter.ModuleSpec withMethodOrder(
      ModuleCodeWriter.ModuleSpec spec, int a, int b) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(spec.methods());
    List<FinishedModuleReplay.Binding> bindings = new ArrayList<>(spec.methodBindings());
    FinishedModuleReplay.FinishedMethod held = methods.get(a);
    methods.set(a, methods.get(b));
    methods.set(b, held);
    FinishedModuleReplay.Binding kept = bindings.get(a);
    bindings.set(a, bindings.get(b));
    bindings.set(b, kept);
    return new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), methods, List.copyOf(bindings), spec.imports(),
        spec.statics(), spec.dataBindings(), spec.entryLabel());
  }

  /**
   * The generic collection spec under test: b0 (THUNK CAF) plus b1
   * carrying worker geometry (formal arity 2, two incoming words) and
   * b2 re-indexed to b5, leaving a placement gap at 2..4. Entry is b5,
   * proving entry placement is not pinned to b4. Every vector stays a
   * decoded commit; only indices, names and lane counts are re-placed,
   * never invented bodies.
   */
  private static ModuleCodeWriter.ModuleSpec collectionSpec(
      ModuleCodeWriter.ModuleSpec hello) {
    ModuleCodeWriter.ModuleSpec three = new ModuleCodeWriter.ModuleSpec(
        hello.ownerBinaryName(),
        hello.methods().subList(0, 3),
        hello.methodBindings().subList(0, 3),
        hello.imports(), hello.statics(), hello.dataBindings(), 1);
    three = withCounts(three, 1, 2, 2, 0);
    three = withIndex(three, 2, 5);
    return withEntry(three, 5);
  }

  /**
   * Asserts the gapped run body is the recorded tableswitch over the
   * placed indices: low/high span the lowest to highest placed index,
   * the case set is exactly the declared indices, arm {@code n} invokes
   * the method whose recorded info index is {@code n}, the entry label
   * reaches its own method, and the default target reaches the
   * {@code Fiber.fault} tail.
   */
  private static void checkCollectionDispatch(
      CodeModel runCode, String internalOwner, ModuleCodeWriter.ModuleSpec spec) {
    TableSwitchInstruction sw = null;
    if (runCode != null) {
      for (CodeElement e : runCode.elementList()) {
        if (e instanceof TableSwitchInstruction t) {
          sw = t;
          break;
        }
      }
    }
    check("collection run switches over labels", sw != null);
    if (sw == null) {
      return;
    }
    Set<Integer> want = new LinkedHashSet<>();
    int low = Integer.MAX_VALUE;
    int high = Integer.MIN_VALUE;
    for (FinishedModuleReplay.FinishedMethod m : spec.methods()) {
      int index = m.infos().get(0).index();
      want.add(index);
      if (index < low) {
        low = index;
      }
      if (index > high) {
        high = index;
      }
    }
    check("collection run switch spans the placed indices",
        sw.lowValue() == low && sw.highValue() == high);
    Set<Integer> values = new LinkedHashSet<>();
    for (SwitchCase c : sw.cases()) {
      values.add(c.caseValue());
    }
    check("collection run switch cases are exactly the placed indices",
        sw.cases().size() == want.size() && values.equals(want));
    Map<Integer, String> indexToName = new HashMap<>();
    for (FinishedModuleReplay.FinishedMethod m : spec.methods()) {
      if (m.infos().size() == 1) {
        indexToName.put(m.infos().get(0).index(), m.name());
      }
    }
    Map<Label, String> armMethod = new HashMap<>();
    Label current = null;
    Label faultLabel = null;
    for (CodeElement e : runCode.elementList()) {
      if (e instanceof Label l) {
        current = l;
      } else if (e instanceof InvokeInstruction invoke
          && invoke.opcode() == Opcode.INVOKEVIRTUAL) {
        if (invoke.method().owner().asInternalName().equals(internalOwner)
            && current != null) {
          armMethod.putIfAbsent(current, invoke.method().name().stringValue());
        }
        if (invoke.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && invoke.method().name().stringValue().equals("fault")) {
          faultLabel = current;
        }
      }
    }
    boolean arms = true;
    for (SwitchCase c : sw.cases()) {
      String name = indexToName.get(c.caseValue());
      if (name == null || !name.equals(armMethod.get(c.target()))) {
        arms = false;
      }
    }
    check("collection run switch arms reach their own index", arms);
    String entryWant = indexToName.get(spec.entryLabel());
    String entryTarget = null;
    for (SwitchCase c : sw.cases()) {
      if (c.caseValue() == spec.entryLabel()) {
        entryTarget = armMethod.get(c.target());
      }
    }
    check("collection run entry label reaches its own method",
        entryWant != null && entryWant.equals(entryTarget));
    boolean tail = faultLabel != null && sw.defaultTarget() == faultLabel
        && tailShape(runCode, faultLabel);
    check("collection run default reaches the Fiber.fault tail", tail);
  }

  /**
   * Asserts each placed fill matches its expected token window
   * exactly, mirroring {@code checkFactoryFills} without the
   * five-method pin: one DUP opens each fill and the window comparison
   * pins operand order and count, so a dropped or reordered operand
   * fails the row.
   */
  private static void checkCollectionFills(
      CodeModel initCode, ModuleCodeWriter.ModuleSpec spec) {
    List<String> actual = new ArrayList<>();
    if (initCode != null) {
      for (CodeElement e : initCode.elementList()) {
        if (e instanceof Instruction) {
          actual.add(token(e));
        }
      }
    }
    List<Integer> dups = new ArrayList<>();
    for (int i = 0; i < actual.size(); i++) {
      if (actual.get(i).equals("OP:DUP")) {
        dups.add(i);
      }
    }
    check("collection constructor has one info fill per placed method",
        dups.size() == spec.methods().size());
    if (dups.size() != spec.methods().size()) {
      return;
    }
    boolean order = true;
    for (int n = 0; n < spec.methods().size(); n++) {
      FinishedModuleReplay.FinishedMethod method = spec.methods().get(n);
      List<String> want = expectedFill(method.infos().get(0),
          expectedRuntimeName(method));
      int from = dups.get(n);
      int to = Math.min(from + want.size(), actual.size());
      if (!actual.subList(from, to).equals(want)) {
        order = false;
        System.out.println("  collection fill "
            + spec.methods().get(n).name() + " differs: want " + want
            + " got " + actual.subList(from, to));
      }
    }
    check("collection fills mirror emitBlockInfo operand order/count", order);
  }

  /** Asserts the generic constructor stores and the CAF registration shape. */
  private static void collectionConstructorChecks(
      CodeModel initCode, ModuleCodeWriter.ModuleSpec spec) {
    Set<String> stores = new LinkedHashSet<>();
    Map<String, String> storeTypes = new HashMap<>();
    List<String> putOrder = new ArrayList<>();
    boolean runtime = false;
    boolean cafThunk = false;
    boolean putIfAbsent = false;
    List<String> cafKeys = new ArrayList<>();
    int cafThunkCount = 0;
    int putIfAbsentCount = 0;
    if (initCode != null) {
      for (CodeElement e : initCode.elementList()) {
        if (e instanceof FieldInstruction field) {
          if (field.opcode() == Opcode.PUTFIELD
              && field.field().owner().asInternalName().equals("hs/main/Main")) {
            stores.add(field.name().stringValue());
            storeTypes.putIfAbsent(
                field.name().stringValue(), field.type().stringValue());
            putOrder.add(field.name().stringValue());
          }
          if (field.opcode() == Opcode.GETSTATIC
              && field.field().owner().asInternalName().equals("ghcjvm/rts/CafRegistry")
              && field.name().stringValue().equals("RUNTIME")) {
            runtime = true;
          }
        }
        if (e instanceof InvokeInstruction invoke) {
          if (invoke.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")
              && invoke.method().name().stringValue().equals("cafThunk")) {
            cafThunk = true;
            cafThunkCount++;
          }
          if (invoke.method().owner().asInternalName().equals("ghcjvm/rts/CafRegistry")
              && invoke.method().name().stringValue().equals("putIfAbsent")) {
            putIfAbsent = true;
            putIfAbsentCount++;
          }
        }
        if (e instanceof ConstantInstruction c
            && c.constantValue() instanceof String s
            && s.startsWith("Main.{")) {
          cafKeys.add(s);
        }
      }
    }
    check("collection constructor stores imports/statics/cons/infos",
        stores.equals(Set.of("imports", "statics", "cons", "infos")));
    check("collection constructor stores each field exactly once in order",
        putOrder.equals(List.of("imports", "statics", "cons", "infos")));
    check("collection constructor registers CAF via putIfAbsent",
        runtime && cafThunk && putIfAbsent);
    List<String> expectedCafKeys = new ArrayList<>();
    for (FinishedModuleReplay.FinishedMethod method : spec.methods()) {
      if (spec.statics().contains(method.binding())
          && method.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.THUNK)) {
        expectedCafKeys.add(ModuleCodeWriter.canonicalKey(method.binding()));
      }
    }
    check("collection constructor registers every owned CAF by its canonical key",
        expectedCafKeys.equals(cafKeys)
            && cafThunkCount == expectedCafKeys.size()
            && putIfAbsentCount == expectedCafKeys.size());
    checkCollectionFills(initCode, spec);
  }

  /** Checks plural CAF statics slots and info labels in their emitted registrations. */
  private static void pluralCafChecks(ModuleCodeWriter.ModuleSpec collection) {
    FinishedModuleReplay.Binding second = collection.methods().get(1).binding();
    ModuleCodeWriter.ModuleSpec thunkMethod = withKind(
        collection, 1, FinishedModuleReplay.InfoKind.THUNK);
    List<FinishedModuleReplay.Binding> statics = new ArrayList<>(thunkMethod.statics());
    statics.add(second);
    ModuleCodeWriter.ModuleSpec two = withStatics(thunkMethod, List.copyOf(statics));
    byte[] twoBytes = ModuleCodeWriter.buildCollection(two);
    ClassModel model = ClassFile.of().parse(twoBytes);
    CodeModel initCode = codeOf(findMethod(model, "<init>"));
    collectionConstructorChecks(initCode, two);
    pluralCafRuntimeCheck(twoBytes, two);
    List<String> actual = new ArrayList<>();
    for (CodeElement element : initCode.elementList()) {
      if (element instanceof Instruction) {
        actual.add(token(element));
      }
    }
    boolean registrations = true;
    int cafCount = 0;
    for (FinishedModuleReplay.FinishedMethod method : two.methods()) {
      if (!two.statics().contains(method.binding())
          || !method.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.THUNK)) {
        continue;
      }
      cafCount++;
      List<String> window = List.of(
          "LOAD:ALOAD_2:2",
          "C:Integer:" + two.statics().indexOf(method.binding()),
          "FIELD:GETSTATIC:ghcjvm/rts/CafRegistry.RUNTIME:Lghcjvm/rts/CafRegistry;",
          "C:String:" + ModuleCodeWriter.canonicalKey(method.binding()),
          "LOAD:ALOAD_0:0",
          "FIELD:GETFIELD:hs/main/Main.infos:[Lghcjvm/rts/Info;",
          "C:Integer:" + method.infos().get(0).index(),
          "OP:AALOAD",
          "INVOKE:INVOKESTATIC:ghcjvm/rts/Thunk.cafThunk:(Lghcjvm/rts/Info;)Lghcjvm/rts/Thunk;",
          "INVOKE:INVOKEVIRTUAL:ghcjvm/rts/CafRegistry.putIfAbsent:(Ljava/lang/String;Ljava/lang/Object;)Ljava/lang/Object;",
          "OP:AASTORE");
      registrations &= containsWindow(actual, window);
    }
    check("collection emits two CAF registrations with their own static and info slots",
        cafCount == 2 && registrations);

    List<FinishedModuleReplay.Binding> oneCell = new ArrayList<>(two.statics());
    oneCell.remove(second);
    expectRefusedContaining("collection refuses the second THUNK without a CAF cell",
        () -> ModuleCodeWriter.buildCollection(withStatics(two, List.copyOf(oneCell))),
        "missing its static CAF cell");

    ModuleCodeWriter.ModuleSpec nonThunk = withStatics(
        collection,
        append(collection.statics(), second));
    expectRefusedContaining("collection refuses a non-THUNK static CAF owner",
        () -> ModuleCodeWriter.buildCollection(nonThunk), "declared-THUNK");

    List<FinishedModuleReplay.Binding> duplicateCells = new ArrayList<>(two.statics());
    duplicateCells.add(second);
    expectRefusedContaining("collection refuses a duplicated CAF static identity",
        () -> ModuleCodeWriter.buildCollection(withStatics(two, List.copyOf(duplicateCells))),
        "statics table is not distinct");
    expectRefused("collection refuses two CAF methods aliasing one binding",
        () -> ModuleCodeWriter.buildCollection(withBindingCopy(two, 1, 0)));
  }

  private static List<FinishedModuleReplay.Binding> append(
      List<FinishedModuleReplay.Binding> values, FinishedModuleReplay.Binding value) {
    List<FinishedModuleReplay.Binding> out = new ArrayList<>(values);
    out.add(value);
    return List.copyOf(out);
  }

  private static boolean containsWindow(List<String> actual, List<String> expected) {
    for (int start = 0; start + expected.size() <= actual.size(); start++) {
      if (actual.subList(start, start + expected.size()).equals(expected)) {
        return true;
      }
    }
    return false;
  }

  /** Defines an emitted Code class without adding it to the test class loader. */
  private static Class<?> defineGenerated(byte[] bytes) {
    class GeneratedLoader extends ClassLoader {
      GeneratedLoader() {
        super(ModuleCodeWriterCheck.class.getClassLoader());
      }

      Class<?> define() {
        return defineClass("hs.main.Main", bytes, 0, bytes.length);
      }
    }
    return new GeneratedLoader().define();
  }

  /** Independent Linker key contract; never the emitter's key helper. */
  private static String linkerCafKey(String owner, FinishedModuleReplay.Binding binding)
      throws ReflectiveOperationException {
    Map<String, Object> id = new java.util.LinkedHashMap<>();
    id.put("entity", binding.entity()); id.put("unit", binding.unit());
    id.put("module", binding.module()); id.put("name", binding.name()); id.put("ns", binding.ns());
    if (binding.ord() != null) id.put("ord", binding.ord());
    if (binding.parent() != null) id.put("parent", binding.parent());
    var cafKey = ghcjvm.rts.Linker.class.getDeclaredMethod("cafKey", String.class, String.class);
    cafKey.setAccessible(true);
    return (String) cafKey.invoke(null, owner, ghcjvm.rts.Json.render(id));
  }

  private static void explicitCafOwnerChecks(ModuleCodeWriter.ModuleSpec hello) {
    ModuleCodeWriter.ModuleSpec base = collectionSpec(hello);
    var old = base.methods().get(0);
    var alias = new FinishedModuleReplay.Binding("binding", "main", ":Main", "numbered", "v", 7, "parent-scope");
    var renamed = new FinishedModuleReplay.FinishedMethod(alias, old.owner(), old.name(), old.descriptor(),
        old.docHash(), old.srcHash(), old.maxLocals(), old.infos(), old.code());
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(base.methods());
    methods.set(0, renamed);
    List<FinishedModuleReplay.Binding> statics = new ArrayList<>(base.statics());
    int slot = statics.indexOf(old.binding());
    statics.set(slot, alias);
    ModuleCodeWriter.ModuleSpec source = new ModuleCodeWriter.ModuleSpec(base.ownerBinaryName(), methods,
        methods.stream().map(FinishedModuleReplay.FinishedMethod::binding).toList(), base.imports(), statics,
        base.dataBindings(), base.entryLabel(), "Owner.Module");
    try {
      byte[] bytes = ModuleCodeWriter.buildCollection(source);
      Class<?> cls = defineGenerated(bytes);
      Object instance = cls.getConstructor(Info[].class, Object[].class, Info[].class).newInstance(
          new Info[source.imports().size()], new Object[source.statics().size()], new Info[0]);
      var field = cls.getDeclaredField("statics"); field.setAccessible(true);
      Object resident = ((Object[]) field.get(instance))[slot];
      String expected = linkerCafKey("Owner.Module", alias);
      check("explicit CAF owner matches independent Linker registry key",
          resident instanceof Thunk && CafRegistry.RUNTIME.get(expected) == resident);
      check("explicit CAF owner preserves full :Main/ordinal/parent identity",
          expected.startsWith("Owner.Module.{") && expected.contains("\"module\":\":Main\"")
              && expected.contains("\"ord\":7") && expected.contains("\"parent\":\"parent-scope\""));
      check("explicit CAF owner is not inferred from binding or class",
          CafRegistry.RUNTIME.get(linkerCafKey(":Main", alias)) != resident
              && CafRegistry.RUNTIME.get(linkerCafKey("Main", alias)) != resident);
      ModuleCodeWriter.ModuleSpec explicitHello = new ModuleCodeWriter.ModuleSpec(hello.ownerBinaryName(),
          hello.methods(), hello.methodBindings(), hello.imports(), hello.statics(), hello.dataBindings(),
          hello.entryLabel(), "Main");
      check("explicit matching owner retains exact Hello class bytes",
          java.util.Arrays.equals(ModuleCodeWriter.build(hello), ModuleCodeWriter.build(explicitHello)));
    } catch (ReflectiveOperationException | LinkageError failure) {
      throw new AssertionError("explicit CAF owner constructor check failed", failure);
    }
  }

  /** Runs the generated constructor and checks both exact registry residents. */
  private static void pluralCafRuntimeCheck(
      byte[] bytes, ModuleCodeWriter.ModuleSpec spec) {
    try {
      Class<?> generated = defineGenerated(bytes);
      Object instance = generated.getConstructor(
          Info[].class, Object[].class, Info[].class).newInstance(
              new Info[spec.imports().size()],
              new Object[spec.statics().size()],
              new Info[0]);
      java.lang.reflect.Field field = generated.getDeclaredField("statics");
      field.setAccessible(true);
      Object[] statics = (Object[]) field.get(instance);
      List<Object> residents = new ArrayList<>();
      for (FinishedModuleReplay.FinishedMethod method : spec.methods()) {
        if (!spec.statics().contains(method.binding())
            || !method.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.THUNK)) {
          continue;
        }
        String key = ModuleCodeWriter.canonicalKey(method.binding());
        Object resident = CafRegistry.RUNTIME.get(key);
        int slot = spec.statics().indexOf(method.binding());
        check("generated CAF slot equals its registry resident " + method.binding().name(),
            resident instanceof Thunk && statics[slot] == resident);
        residents.add(resident);
      }
      check("generated two CAF registrations have distinct residents",
          residents.size() == 2 && residents.get(0) != residents.get(1));
    } catch (ReflectiveOperationException | LinkageError failure) {
      check("generated two-CAF constructor runs", false);
      System.out.println("  generated constructor failed: " + failure);
      Throwable cause = failure instanceof java.lang.reflect.InvocationTargetException invocation
          && invocation.getCause() != null ? invocation.getCause() : failure;
      cause.printStackTrace(System.out);
    }
  }

  /** Runs the structural assertions against the parsed collection module. */
  private static void collectionStructureChecks(
      ClassModel model, ModuleCodeWriter.ModuleSpec spec) {
    String internalOwner = spec.ownerBinaryName().replace('.', '/');
    check("collection class name hs/main/Main",
        model.thisClass().asInternalName().equals("hs/main/Main"));
    check("collection superclass ghcjvm.rts.Code",
        model.superclass().map(s -> s.asInternalName().equals("ghcjvm/rts/Code")).orElse(false));
    check("collection class flags public final super",
        model.flags().has(AccessFlag.PUBLIC)
            && model.flags().has(AccessFlag.FINAL)
            && model.flags().has(AccessFlag.SUPER));
    checkField(model, "infos", "[Lghcjvm/rts/Info;");
    checkField(model, "imports", "[Lghcjvm/rts/Info;");
    checkField(model, "statics", "[Ljava/lang/Object;");
    checkField(model, "cons", "[Lghcjvm/rts/Info;");
    check("collection has exactly four fields", model.fields().size() == 4);
    for (FinishedModuleReplay.FinishedMethod m : spec.methods()) {
      MethodModel method = findMethod(model, m.name());
      check("collection method " + m.name() + " (Fiber)I private",
          method != null
              && method.methodTypeSymbol().descriptorString().equals("(Lghcjvm/rts/Fiber;)I")
              && method.flags().has(AccessFlag.PRIVATE));
    }
    MethodModel init = findMethod(model, "<init>");
    check("collection constructor (Info[],Object[],Info[])V public",
        init != null
            && init.methodTypeSymbol().descriptorString().equals(
                "([Lghcjvm/rts/Info;[Ljava/lang/Object;[Lghcjvm/rts/Info;)V")
            && init.flags().has(AccessFlag.PUBLIC));
    MethodModel run = findMethod(model, "run");
    check("collection run (int,Fiber)I public",
        run != null
            && run.methodTypeSymbol().descriptorString().equals(
                "(ILghcjvm/rts/Fiber;)I")
            && run.flags().has(AccessFlag.PUBLIC));
    MethodModel info = findMethod(model, "info");
    check("collection info (int)Info public",
        info != null
            && info.methodTypeSymbol().descriptorString().equals(
                "(I)Lghcjvm/rts/Info;")
            && info.flags().has(AccessFlag.PUBLIC));
    Set<String> targets = invokedOwnMethods(codeOf(run), "hs/main/Main");
    Set<String> want = new LinkedHashSet<>();
    for (FinishedModuleReplay.FinishedMethod m : spec.methods()) {
      want.add(m.name());
    }
    check("collection run invokes exactly the placed methods",
        targets.equals(want));
    checkCollectionDispatch(codeOf(run), "hs/main/Main", spec);
    checkInfoLookup(codeOf(info), "hs/main/Main");
    collectionConstructorChecks(codeOf(init), spec);
  }

  /**
   * Fidelity mutants for the generic profile: the info-name and the
   * lane-count mutants must each build and each change the emission,
   * and the renamed fill must still mirror its own record, proving the
   * emission tracks the placed geometry instead of a hardcoded shape.
   */
  private static void collectionFidelity(ModuleCodeWriter.ModuleSpec spec) {
    FinishedModuleReplay.Binding baseBinding = spec.methods().get(2).binding();
    String renamedBinding = baseBinding.name() + "MUT";
    ModuleCodeWriter.ModuleSpec named = withBindingRename(spec, 2, renamedBinding);
    ModuleCodeWriter.ModuleSpec widened = withCounts(spec, 1, 2, 3, 0);
    byte[] base;
    byte[] mutNamed;
    byte[] mutWide;
    try {
      base = ModuleCodeWriter.buildCollection(spec);
      mutNamed = ModuleCodeWriter.buildCollection(named);
      mutWide = ModuleCodeWriter.buildCollection(widened);
      check("collection mutants still build", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("collection mutants still build", false);
      System.out.println("  refused: " + e.getMessage());
      return;
    }
    check("collection public binding-name mutant changes the emission",
        !java.util.Arrays.equals(base, mutNamed));
    check("collection lane-count mutant changes the emission",
        !java.util.Arrays.equals(base, mutWide));
    ClassModel namedModel = ClassFile.of().parse(mutNamed);
    checkCollectionFills(codeOf(findMethod(namedModel, "<init>")), named);
  }

  /** Runs the generic-profile refusal rows. */
  private static void collectionRefusals(ModuleCodeWriter.ModuleSpec spec) {
    expectRefused("collection refuses no entry methods",
        () -> ModuleCodeWriter.buildCollection(new ModuleCodeWriter.ModuleSpec(
            spec.ownerBinaryName(), List.of(), List.of(),
            spec.imports(), spec.statics(), spec.dataBindings(), 0)));
    expectRefused("collection refuses an unplaced entry label",
        () -> ModuleCodeWriter.buildCollection(withEntry(spec, 9)));
    expectRefused("collection refuses a name outside its info index",
        () -> ModuleCodeWriter.buildCollection(withMethodName(spec, 1, "b9")));
    expectRefused("collection refuses a duplicate binding",
        () -> ModuleCodeWriter.buildCollection(withBindingCopy(spec, 1, 0)));
    expectRefused("collection refuses duplicate info indices",
        () -> ModuleCodeWriter.buildCollection(withIndex(spec, 2, 1)));
    expectRefusedContaining("collection refuses a THUNK off the static cell",
        () -> ModuleCodeWriter.buildCollection(
            withKind(spec, 1, FinishedModuleReplay.InfoKind.THUNK)),
        "static cell");
    expectRefusedContaining("collection refuses a frame resume",
        () -> ModuleCodeWriter.buildCollection(
            withKind(spec, 2, FinishedModuleReplay.InfoKind.RETURN_POINT)),
        "v1.11");
    List<FinishedModuleReplay.Binding> voidImports = new ArrayList<>(spec.imports());
    voidImports.add(id("ghc-internal", "GHC.Internal.Prim", "void#"));
    ModuleCodeWriter.ModuleSpec voidSpec = new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.methodBindings(),
        List.copyOf(voidImports), spec.statics(), spec.dataBindings(),
        spec.entryLabel());
    expectRefused("collection refuses void# in imports",
        () -> ModuleCodeWriter.buildCollection(voidSpec));
    List<FinishedModuleReplay.Binding> dupStatics = new ArrayList<>(spec.statics());
    dupStatics.set(3, dupStatics.get(0));
    ModuleCodeWriter.ModuleSpec dupSpec = new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.methodBindings(),
        spec.imports(), List.copyOf(dupStatics), spec.dataBindings(),
        spec.entryLabel());
    expectRefused("collection refuses duplicate statics",
        () -> ModuleCodeWriter.buildCollection(dupSpec));
    expectRefused("collection refuses negative lane counts",
        () -> ModuleCodeWriter.buildCollection(withCounts(spec, 1, -1, 0, 0)));
  }

  /**
   * Envelope-switch compatibility: a Hello-shaped spec replays
   * byte-identically through the mechanical collection path, so moving
   * the envelope consumer off {@code build} changes no Hello-shaped
   * byte. Both joins admit the dense Hello placement and both share the
   * emission helpers, so the two builds must agree byte for byte.
   */
  private static void collectionHelloIdentity(ModuleCodeWriter.ModuleSpec hello) {
    try {
      byte[] exact = ModuleCodeWriter.build(hello);
      byte[] generic = ModuleCodeWriter.buildCollection(hello);
      check("hello via the collection path is byte-identical",
          java.util.Arrays.equals(exact, generic));
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("hello via the collection path is byte-identical", false);
      System.out.println("  refused: " + e.getMessage());
    }
  }

  /**
   * Operand-bounds rows for the allocated index space on the gapped
   * spec (placed {0,1,5}, allocated six slots): a method reading the
   * placed high index 5 builds, while a hole read (2) and an
   * out-of-range read (6) each refuse. The valid row also proves the
   * rewrite landed (mutated bytes differ from the base build), so the
   * pass is not a vacuous no-window success; the refusal rows fail
   * loudly if the window search ever goes vacuous.
   */
  private static void collectionBoundsChecks(ModuleCodeWriter.ModuleSpec spec) {
    ModuleCodeWriter.ModuleSpec placedHigh = withTableIndex(spec, 2, "infos", 0, 5);
    try {
      byte[] gapBytes = ModuleCodeWriter.buildCollection(placedHigh);
      byte[] gapBase = ModuleCodeWriter.buildCollection(spec);
      check("gapped placed high read builds", true);
      check("gapped placed high read lands in the emission",
          !java.util.Arrays.equals(gapBase, gapBytes));
      try {
        ClassFile.of().parse(gapBytes);
        check("gapped placed high read parses", true);
      } catch (RuntimeException e) {
        check("gapped placed high read parses", false);
        System.out.println("  parse failed: " + e.getMessage());
      }
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("gapped placed high read builds", false);
      System.out.println("  refused: " + e.getMessage());
    }
    expectRefusedContaining("gapped hole read refused",
        () -> ModuleCodeWriter.buildCollection(withTableIndex(spec, 2, "infos", 0, 2)),
        "placed");
    expectRefused("gapped out-of-range read refused",
        () -> ModuleCodeWriter.buildCollection(withTableIndex(spec, 2, "infos", 0, 6)));
  }

  /**
   * The genuine entry/resume pair spec: b0 (THUNK CAF) plus b1 as the
   * FUNCTION entry and the b5 re-index riding b1's binding as the
   * RETURN_POINT resume (legacy generic formal arity 0, one incoming result word, no
   * saved refs, the entry's capture width). Entry is b1, proving the
   * entry label resolves to the FUNCTION half. Every vector stays a
   * decoded commit; only the shared binding, the resume kind, and the
   * resume lane counts are coordinated, never invented bodies.
   */
  private static ModuleCodeWriter.ModuleSpec pairSpec(ModuleCodeWriter.ModuleSpec base) {
    ModuleCodeWriter.ModuleSpec shared = withSharedBinding(base, 2, 1);
    ModuleCodeWriter.ModuleSpec resume =
        withKind(shared, 2, FinishedModuleReplay.InfoKind.RETURN_POINT);
    return withEntry(withCounts(resume, 2, 0, 1, 0), 1);
  }

  /**
   * Runs the entry/resume pair profile: record pins for the shared
   * binding, the distinct labels, the entry/resume roles and the
   * resume geometry; the pair build with full structural checks; the
   * swapped method order build (admission is order-independent); and
   * the pair refusal rows. The generic dispatch rows inside the
   * structural checks prove every admitted method's first info
   * dispatches (the two pair methods yield the two dispatched targets
   * at their own labels); the role rows below name which half each
   * target carries.
   */
  private static void pairChecks(
      ModuleCodeWriter.ModuleSpec hello, ModuleCodeWriter.ModuleSpec base) {
    ModuleCodeWriter.ModuleSpec spec = pairSpec(base);
    FinishedModuleReplay.FinishedMethod entry = spec.methods().get(1);
    FinishedModuleReplay.FinishedMethod resume = spec.methods().get(2);
    FinishedModuleReplay.MethodInfo entryInfo = entry.infos().get(0);
    FinishedModuleReplay.MethodInfo resumeInfo = resume.infos().get(0);
    check("pair shares one binding across entry and resume",
        spec.methodBindings().get(1).equals(spec.methodBindings().get(2))
            && !spec.methodBindings().get(0).equals(spec.methodBindings().get(1)));
    check("pair labels are distinct",
        entryInfo.index() != resumeInfo.index());
    check("pair roles are entry FUNCTION plus resume RETURN_POINT",
        entryInfo.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
            && resumeInfo.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT));
    check("pair entry keeps its worker geometry",
        entryInfo.formalArity() == 2 && entryInfo.incomingW() == 2);
    check("pair resume carries the resume geometry",
        resumeInfo.formalArity() == 0
            && resumeInfo.incomingW() == 1 && resumeInfo.incomingR() == 0
            && resumeInfo.savedR() == 0
            && resumeInfo.captureWordsFullWidth() == entryInfo.captureWordsFullWidth());
    byte[] bytes = null;
    try {
      bytes = ModuleCodeWriter.buildCollection(spec);
      check("pair writer builds the entry/resume module", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("pair writer builds the entry/resume module", false);
      System.out.println("  refused: " + e.getMessage());
    }
    ClassModel model = null;
    if (bytes != null) {
      try {
        model = ClassFile.of().parse(bytes);
        check("pair module class parses", true);
      } catch (RuntimeException e) {
        check("pair module class parses", false);
        System.out.println("  parse failed: " + e.getMessage());
      }
    }
    if (model != null) {
      collectionStructureChecks(model, spec);
      checkCollectionFills(codeOf(findMethod(model, "<init>")), spec);
      check("pair entry label dispatches with the FUNCTION role",
          entry.name().equals("b" + spec.entryLabel())
              && entryInfo.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION));
      check("pair resume label dispatches with the RETURN_POINT role",
          resume.name().equals("b" + resumeInfo.index())
              && resumeInfo.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT));
    }
    ModuleCodeWriter.ModuleSpec swapped = withMethodOrder(spec, 1, 2);
    try {
      ClassModel swappedModel =
          ClassFile.of().parse(ModuleCodeWriter.buildCollection(swapped));
      check("pair admission is order-independent", true);
      collectionStructureChecks(swappedModel, swapped);
      checkCollectionFills(codeOf(findMethod(swappedModel, "<init>")), swapped);
      // One common supertype: FinishedRefused extends
      // IllegalArgumentException, so naming both alternatives would be a
      // javac "related alternatives in a multi-catch" error.
    } catch (RuntimeException e) {
      check("pair admission is order-independent", false);
      System.out.println("  refused: " + e.getMessage());
    }
    pairRefusals(hello, base, spec);
  }

  /**
   * Refusal rows for every non-genuine duplication shape: a shared
   * info record, a repeated dispatch label, two FUNCTIONs, two
   * resumes, any THUNK half, a tripled binding, two duplicated
   * bindings, a pair on the static cell, and resume geometry mutants
   * for arity, incoming, saved, and capture counts. The pair-less
   * frame resume keeps refusing under the existing collection row.
   */
  private static void pairRefusals(
      ModuleCodeWriter.ModuleSpec hello,
      ModuleCodeWriter.ModuleSpec base, ModuleCodeWriter.ModuleSpec spec) {
    ModuleCodeWriter.ModuleSpec sharedInfo = withMethodName(
        withInfoCopy(withSharedBinding(base, 2, 1), 2, 1), 2, "b1");
    expectRefusedContaining("pair sharing one info refuses",
        () -> ModuleCodeWriter.buildCollection(sharedInfo),
        "shares one info");
    expectRefusedContaining("pair repeating one label refuses",
        () -> ModuleCodeWriter.buildCollection(withIndex(withSharedBinding(base, 2, 1), 2, 1)),
        "repeats one dispatch label");
    expectRefusedContaining("pair of two FUNCTIONs refuses",
        () -> ModuleCodeWriter.buildCollection(withSharedBinding(base, 2, 1)),
        "FUNCTION plus resume");
    expectRefusedContaining("pair of two resumes refuses",
        () -> ModuleCodeWriter.buildCollection(
            withKind(spec, 1, FinishedModuleReplay.InfoKind.RETURN_POINT)),
        "FUNCTION plus resume");
    expectRefusedContaining("pair with a THUNK half refuses",
        () -> ModuleCodeWriter.buildCollection(
            withKind(spec, 1, FinishedModuleReplay.InfoKind.THUNK)),
        "FUNCTION plus resume");
    expectRefused("pair binding three times refuses",
        () -> ModuleCodeWriter.buildCollection(withSharedBinding(spec, 0, 1)));
    expectRefusedContaining("two duplicated bindings refuse",
        () -> ModuleCodeWriter.buildCollection(pairTwoDupSpec(hello)),
        "FUNCTION plus resume");
    List<FinishedModuleReplay.Binding> cellStatics = new ArrayList<>(spec.statics());
    cellStatics.set(3, spec.methodBindings().get(1));
    expectRefusedContaining("pair on the static cell refuses",
        () -> ModuleCodeWriter.buildCollection(withStatics(spec, List.copyOf(cellStatics))),
        "static-bound");
    expectRefusedContaining("pair resume arity mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withFormal(spec, 2, 2)),
        "arity");
    expectRefusedContaining("pair resume incoming mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withCounts(spec, 2, 0, 2, 0)),
        "incoming");
    expectRefusedContaining("pair resume saved mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withSaved(spec, 2, 0, 1)),
        "saved");
    expectRefusedContaining("pair resume capture mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withCapture(spec, 2, true)),
        "capture");
  }

  /**
   * Four-method dense spec with two duplicated bindings (b2 riding
   * b1's binding, b3 riding b0's): names, indices, and the bindings
   * table all agree, so the b0/b3 group — a THUNK half, which no
   * genuine entry/resume pair admits — refuses at the pair-role gate.
   */
  private static ModuleCodeWriter.ModuleSpec pairTwoDupSpec(ModuleCodeWriter.ModuleSpec hello) {
    ModuleCodeWriter.ModuleSpec four = new ModuleCodeWriter.ModuleSpec(
        hello.ownerBinaryName(),
        hello.methods().subList(0, 4),
        hello.methodBindings().subList(0, 4),
        hello.imports(), hello.statics(), hello.dataBindings(), 1);
    return withSharedBinding(withSharedBinding(four, 2, 1), 3, 0);
  }

  /**
   * Two-pair spec from the decoded hello vectors: b1 with b2 riding
   * its binding as the RETURN_POINT resume, plus b3 with b4 riding
   * its binding as a second RETURN_POINT resume (formal 0, one
   * incoming word, no saved refs each). The pairs carry different
   * capture widths — set explicitly on both halves of pair two — so a
   * resume checked against the wrong entry refuses at the geometry
   * gate. Entry is b3, proving entry resolution is not pinned to the
   * first pair. Every vector stays a decoded commit; only the shared
   * bindings, the resume kinds, the resume lane counts, and the
   * pair-two capture widths are coordinated, never invented bodies.
   */
  private static ModuleCodeWriter.ModuleSpec pairTwoSpec(ModuleCodeWriter.ModuleSpec hello) {
    ModuleCodeWriter.ModuleSpec one = withCounts(
        withKind(withSharedBinding(hello, 2, 1), 2, FinishedModuleReplay.InfoKind.RETURN_POINT),
        2, 0, 1, 0);
    ModuleCodeWriter.ModuleSpec two = withCounts(
        withKind(withSharedBinding(one, 4, 3), 4, FinishedModuleReplay.InfoKind.RETURN_POINT),
        4, 0, 1, 0);
    return withEntry(withCapture(withCapture(two, 3, true), 4, true), 3);
  }

  /**
   * Runs the two-pair profile: record pins for both shared bindings,
   * the distinct labels, the entry/resume roles, and the per-pair
   * capture widths; the two-pair build with full structural checks
   * including the resume fills; and refusal rows for a cross-pair
   * entry reuse (the resumes swapped onto the other pair's binding, so
   * each resume's capture disagrees with its new entry) and a
   * second-pair geometry mutant. The triple and single-pair geometry
   * rows in {@link #pairRefusals} cover the remaining shapes.
   */
  private static void pairMultiChecks(ModuleCodeWriter.ModuleSpec hello) {
    ModuleCodeWriter.ModuleSpec spec = pairTwoSpec(hello);
    FinishedModuleReplay.FinishedMethod entryOne = spec.methods().get(1);
    FinishedModuleReplay.FinishedMethod resumeOne = spec.methods().get(2);
    FinishedModuleReplay.FinishedMethod entryTwo = spec.methods().get(3);
    FinishedModuleReplay.FinishedMethod resumeTwo = spec.methods().get(4);
    check("two pairs share one binding each",
        spec.methodBindings().get(1).equals(spec.methodBindings().get(2))
            && spec.methodBindings().get(3).equals(spec.methodBindings().get(4))
            && !spec.methodBindings().get(1).equals(spec.methodBindings().get(3)));
    check("two pairs keep distinct labels",
        entryOne.infos().get(0).index() != resumeOne.infos().get(0).index()
            && entryTwo.infos().get(0).index() != resumeTwo.infos().get(0).index());
    check("two pairs carry entry FUNCTION plus resume RETURN_POINT roles",
        entryOne.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
            && resumeOne.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT)
            && entryTwo.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
            && resumeTwo.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT));
    check("second pair resume carries its own entry capture width",
        resumeTwo.infos().get(0).captureWordsFullWidth()
            == entryTwo.infos().get(0).captureWordsFullWidth()
            && resumeTwo.infos().get(0).captureWordsFullWidth()
                != resumeOne.infos().get(0).captureWordsFullWidth());
    byte[] bytes = null;
    try {
      bytes = ModuleCodeWriter.buildCollection(spec);
      check("two-pair writer builds the module", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("two-pair writer builds the module", false);
      System.out.println("  refused: " + e.getMessage());
    }
    ClassModel model = null;
    if (bytes != null) {
      try {
        model = ClassFile.of().parse(bytes);
        check("two-pair module class parses", true);
      } catch (RuntimeException e) {
        check("two-pair module class parses", false);
        System.out.println("  parse failed: " + e.getMessage());
      }
    }
    if (model != null) {
      collectionStructureChecks(model, spec);
      checkCollectionFills(codeOf(findMethod(model, "<init>")), spec);
      check("two-pair entry label dispatches with the FUNCTION role",
          entryTwo.name().equals("b" + spec.entryLabel())
              && entryTwo.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.FUNCTION));
      check("two-pair resume labels dispatch with the RETURN_POINT role",
          resumeOne.name().equals("b" + resumeOne.infos().get(0).index())
              && resumeOne.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT)
              && resumeTwo.name().equals("b" + resumeTwo.infos().get(0).index())
              && resumeTwo.infos().get(0).kind()
                  .equals(FinishedModuleReplay.InfoKind.RETURN_POINT));
    }
    ModuleCodeWriter.ModuleSpec crossed =
        withSharedBinding(withSharedBinding(spec, 2, 3), 4, 1);
    expectRefusedContaining("cross-pair binding reuse refuses",
        () -> ModuleCodeWriter.buildCollection(crossed),
        "capture");
    expectRefusedContaining("second pair resume arity mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withFormal(spec, 4, 2)),
        "arity");
  }

  /**
   * Frozen pair spec: the same admitted entry/resume pair as
   * {@link #pairSpec} with the resume formal 1 and savedW 1 (the
   * closed f914 profile: one incoming result word, one saved word).
   * Only the formal and the saved word travel differently; the shared
   * binding, roles, labels, incoming, saved refs, and capture are the
   * coordinated generic values.
   */
  private static ModuleCodeWriter.ModuleSpec frozenPairSpec(ModuleCodeWriter.ModuleSpec base) {
    return withSaved(withFormal(pairSpec(base), 2, 1), 2, 1, 0);
  }

  /**
   * Runs the frozen pair profile: record pins for the shared binding,
   * the distinct labels, the entry/resume roles and the frozen resume
   * geometry (formal 1, one incoming word, no refs); the frozen build
   * with full structural checks including the factory fills (which pin
   * the {@code ldc} formal 1 through the record-driven window); the
   * swapped method order build; then the frozen refusal rows. The
   * legacy generic profile (formal 0) is asserted untouched by the
   * {@link #pairChecks} rows above, never here.
   */
  private static void frozenPairChecks(
      ModuleCodeWriter.ModuleSpec hello, ModuleCodeWriter.ModuleSpec base) {
    ModuleCodeWriter.ModuleSpec spec = frozenPairSpec(base);
    FinishedModuleReplay.FinishedMethod entry = spec.methods().get(1);
    FinishedModuleReplay.FinishedMethod resume = spec.methods().get(2);
    FinishedModuleReplay.MethodInfo entryInfo = entry.infos().get(0);
    FinishedModuleReplay.MethodInfo resumeInfo = resume.infos().get(0);
    check("frozen pair shares one binding across entry and resume",
        spec.methodBindings().get(1).equals(spec.methodBindings().get(2))
            && !spec.methodBindings().get(0).equals(spec.methodBindings().get(1)));
    check("frozen pair labels are distinct",
        entryInfo.index() != resumeInfo.index());
    check("frozen pair roles are entry FUNCTION plus resume RETURN_POINT",
        entryInfo.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
            && resumeInfo.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT));
    check("frozen pair entry carries the frozen FUNCTION geometry",
        entryInfo.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
            && entryInfo.formalArity() == 2
            && entryInfo.incomingW() == 2 && entryInfo.incomingR() == 0
            && entryInfo.savedW() == 0 && entryInfo.savedR() == 0);
    check("frozen pair resume carries formal 1 with one incoming word and one saved word",
        resumeInfo.formalArity() == 1
            && resumeInfo.incomingW() == 1 && resumeInfo.incomingR() == 0
            && resumeInfo.savedW() == 1 && resumeInfo.savedR() == 0
            && resumeInfo.captureWordsFullWidth() == entryInfo.captureWordsFullWidth());
    byte[] bytes = null;
    try {
      bytes = ModuleCodeWriter.buildCollection(spec);
      check("frozen pair writer builds the entry/resume module", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("frozen pair writer builds the entry/resume module", false);
      System.out.println("  refused: " + e.getMessage());
    }
    ClassModel model = null;
    if (bytes != null) {
      try {
        model = ClassFile.of().parse(bytes);
        check("frozen pair module class parses", true);
      } catch (RuntimeException e) {
        check("frozen pair module class parses", false);
        System.out.println("  parse failed: " + e.getMessage());
      }
    }
    if (model != null) {
      collectionStructureChecks(model, spec);
      checkCollectionFills(codeOf(findMethod(model, "<init>")), spec);
      check("frozen pair entry label dispatches with the FUNCTION role",
          entry.name().equals("b" + spec.entryLabel())
              && entryInfo.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION));
      check("frozen pair resume label dispatches with the RETURN_POINT role",
          resume.name().equals("b" + resumeInfo.index())
              && resumeInfo.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT));
    }
    ModuleCodeWriter.ModuleSpec swapped = withMethodOrder(spec, 1, 2);
    try {
      ClassModel swappedModel =
          ClassFile.of().parse(ModuleCodeWriter.buildCollection(swapped));
      check("frozen pair admission is order-independent", true);
      collectionStructureChecks(swappedModel, swapped);
      checkCollectionFills(codeOf(findMethod(swappedModel, "<init>")), swapped);
    } catch (RuntimeException e) {
      check("frozen pair admission is order-independent", false);
      System.out.println("  refused: " + e.getMessage());
    }
    frozenPairRefusals(hello, base, spec);
  }

  /**
   * Refusal rows for the frozen pair profile: a formal 2 mutant, and
   * incoming/saved/capture mutants that keep the valid formal 1 so each
   * dies at its own geometry gate (never at arity). A formal-0 variant
   * is deliberately absent: it is the legitimate legacy generic
   * profile, asserted passing by {@link #pairChecks}.
   */
  private static void frozenPairRefusals(
      ModuleCodeWriter.ModuleSpec hello,
      ModuleCodeWriter.ModuleSpec base, ModuleCodeWriter.ModuleSpec spec) {
    expectRefusedContaining("frozen pair resume formal-2 mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withFormal(spec, 2, 2)),
        "arity");
    expectRefusedContaining("frozen pair entry formal mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withFormal(spec, 1, 1)),
        "entry");
    expectRefusedContaining("frozen pair resume incoming mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withCounts(spec, 2, 1, 2, 0)),
        "incoming");
    expectRefusedContaining("frozen pair resume saved mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withSaved(spec, 2, 0, 1)),
        "saved");
    expectRefusedContaining("frozen pair resume capture mutant refuses",
        () -> ModuleCodeWriter.buildCollection(withCapture(spec, 2, true)),
        "capture");
    expectRefusedContaining("frozen pair on the static cell refuses",
        () -> ModuleCodeWriter.buildCollection(withStatics(spec, List.copyOf(frozenCellStatics(spec)))),
        "static-bound");
  }

  /**
   * The frozen spec's statics with the entry binding planted on a cell,
   * mirroring the generic static-cell refusal row.
   */
  private static List<FinishedModuleReplay.Binding> frozenCellStatics(
      ModuleCodeWriter.ModuleSpec spec) {
    List<FinishedModuleReplay.Binding> cellStatics = new ArrayList<>(spec.statics());
    cellStatics.set(3, spec.methodBindings().get(1));
    return cellStatics;
  }

  /** Runs the generic collection profile: build, structure, fidelity, refusals. */
  private static void collectionChecks(ModuleCodeWriter.ModuleSpec hello) {
    collectionHelloIdentity(hello);
    ModuleCodeWriter.ModuleSpec spec = collectionSpec(hello);
    zeroCafChecks(spec);
    byte[] bytes = null;
    try {
      bytes = ModuleCodeWriter.buildCollection(spec);
      check("collection writer builds the gapped three-method module", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("collection writer builds the gapped three-method module", false);
      System.out.println("  refused: " + e.getMessage());
    }
    ClassModel model = null;
    if (bytes != null) {
      try {
        model = ClassFile.of().parse(bytes);
        check("gapped collection class parses", true);
      } catch (RuntimeException e) {
        check("gapped collection class parses", false);
        System.out.println("  parse failed: " + e.getMessage());
      }
    }
    if (model != null) {
      collectionStructureChecks(model, spec);
    }
    collectionFidelity(spec);
    collectionRefusals(spec);
    pluralCafChecks(spec);
    collectionBoundsChecks(spec);
    pairChecks(hello, spec);
    pairMultiChecks(hello);
    frozenPairChecks(hello, spec);
  }

  /** Zero own CAFs emit no registry operation; a lost THUNK slot refuses. */
  private static void zeroCafChecks(ModuleCodeWriter.ModuleSpec spec) {
    // Keep decoded FUNCTION bodies/table windows, omitting only the own
    // THUNK method. Actual source-derived zero-CAF envelopes are checked by
    // ModuleEnvelopeMainCheck's --native-local-envelopes mode separately.
    ModuleCodeWriter.ModuleSpec zero = new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods().subList(1, spec.methods().size()),
        spec.methodBindings().subList(1, spec.methodBindings().size()),
        spec.imports(), spec.statics(), spec.dataBindings(), spec.entryLabel());
    ClassModel model = ClassFile.of().parse(ModuleCodeWriter.buildCollection(zero));
    CodeModel init = codeOf(findMethod(model, "<init>"));
    Set<String> stores = new LinkedHashSet<>();
    boolean registryCall = false;
    boolean thunkCall = false;
    for (CodeElement element : init.elementList()) {
      if (element instanceof FieldInstruction field && field.opcode() == Opcode.PUTFIELD) {
        stores.add(field.name().stringValue());
      }
      if (element instanceof InvokeInstruction invoke) {
        registryCall |= invoke.method().name().stringValue().equals("putIfAbsent");
        thunkCall |= invoke.method().name().stringValue().equals("cafThunk");
      }
    }
    check("zero-CAF constructor initializes every module table",
        stores.equals(Set.of("imports", "statics", "cons", "infos")));
    check("zero-CAF constructor invents no registry registration", !registryCall && !thunkCall);
    // Resolve the generated class from its actual header rather than loading
    // it as a guest class. All other hierarchy facts use the normal resolver.
    var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
            model.superclass().orElseThrow().asSymbol()))
            .orElse(ClassHierarchyResolver.defaultResolver())));
    var verificationErrors = verifier.verify(model);
    if (!verificationErrors.isEmpty()) {
      System.out.println("  zero-CAF verification: " + verificationErrors);
    }
    check("zero-CAF class verifies", verificationErrors.isEmpty());
    FinishedModuleReplay.Binding caf = spec.methods().get(0).binding();
    List<FinishedModuleReplay.Binding> missingCell = new ArrayList<>(spec.statics());
    missingCell.remove(caf);
    ModuleCodeWriter.ModuleSpec broken = new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.methodBindings(), spec.imports(),
        List.copyOf(missingCell), spec.dataBindings(), spec.entryLabel());
    expectRefusedContaining("THUNK without CAF slot cannot become zero CAF",
        () -> ModuleCodeWriter.buildCollection(broken), "missing its static CAF cell");
  }

  /** Runs the refusal rows: gates, bindings, CAF kind, and table bounds. */
  private static void refusalRows(ModuleCodeWriter.ModuleSpec spec) {
    expectRefused("unknown entry label refused",
        () -> ModuleCodeWriter.build(withEntry(spec, 9)));
    expectRefused("foreign method owner refused",
        () -> ModuleCodeWriter.build(withForeignOwner(spec)));
    ModuleCodeWriter.ModuleSpec four = new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods().subList(0, 4), spec.methodBindings(),
        spec.imports(), spec.statics(), spec.dataBindings(), spec.entryLabel());
    expectRefused("wrong method count refused", () -> ModuleCodeWriter.build(four));
    expectRefused("foreign binding refused",
        () -> ModuleCodeWriter.build(withBindingName(spec, 0, "zzz")));
    expectRefused("duplicate binding refused",
        () -> ModuleCodeWriter.build(withBindingCopy(spec, 1, 0)));
    expectRefusedContaining("caf kind flip refused naming declared THUNK",
        () -> ModuleCodeWriter.build(
            withKind(spec, 0, FinishedModuleReplay.InfoKind.FUNCTION)),
        "THUNK");
    // Each bounds row below proves the writer-side operand-bounds gate: the
    // old gates cannot fire on it. Method b2 has no Pap call (so the old
    // Pap-operand gate is vacuous) and every window keeps its read shape
    // (so the old window-shape gate passes); only the new bounds gate
    // refuses the oversize index. The same holds for the imports/statics
    // rows, which no old gate bounds at all.
    expectRefused("oversize infos index refused",
        () -> ModuleCodeWriter.build(withTableIndex(spec, 2, "infos", 0, 5)));
    expectRefused("oversize imports index refused",
        () -> ModuleCodeWriter.build(withTableIndex(spec, 3, "imports", 0, 3)));
    expectRefused("oversize statics index refused",
        () -> ModuleCodeWriter.build(withTableIndex(spec, 1, "statics", 0, 4)));
  }

  /** Constructor table context is immutable, full-identity keyed, and closed. */
  private static void constructorContextChecks(ModuleCodeWriter.ModuleSpec base) {
    FinishedModuleReplay.Binding con = new FinishedModuleReplay.Binding(
        "constructor", "ghc-internal", "GHC.Internal.Types", "I#", "d", null, null);
    List<FinishedModuleReplay.Binding> input = new ArrayList<>(List.of(con));
    ModuleCodeWriter.ModuleSpec withConstructor = new ModuleCodeWriter.ModuleSpec(
        base.ownerBinaryName(), base.methods(), base.methodBindings(), base.imports(),
        base.statics(), base.dataBindings(), base.entryLabel(), base.ownerModule(), input);
    input.clear();
    check("constructor context is copied in caller order",
        withConstructor.constructorBindings().equals(List.of(con)));
    check("legacy ModuleSpec has no constructor-read context",
        base.constructorBindings().isEmpty());
    expectRefused("duplicate constructor identity context refuses",
        () -> new ModuleCodeWriter.ModuleSpec(base.ownerBinaryName(), base.methods(),
            base.methodBindings(), base.imports(), base.statics(), base.dataBindings(),
            base.entryLabel(), base.ownerModule(), List.of(con, con)));
    expectRefused("non-constructor identity in constructor context refuses",
        () -> new ModuleCodeWriter.ModuleSpec(base.ownerBinaryName(), base.methods(),
            base.methodBindings(), base.imports(), base.statics(), base.dataBindings(),
            base.entryLabel(), base.ownerModule(), List.of(id("main", "Main", "x"))));

    FinishedModuleReplay.FinishedMethod original = base.methods().get(2);
    List<FinishedModuleReplay.Op> code = new ArrayList<>(original.code());
    code.addAll(1, List.of(
        new FinishedModuleReplay.LoadOp("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", original.owner(), "cons",
            "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.PopOp()));
    FinishedModuleReplay.FinishedMethod withConsRead =
        new FinishedModuleReplay.FinishedMethod(original.binding(), original.owner(),
            original.name(), original.descriptor(), original.docHash(), original.srcHash(),
            original.maxLocals(), original.infos(), code);
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(base.methods());
    methods.set(2, withConsRead);
    ModuleCodeWriter.ModuleSpec bounded = new ModuleCodeWriter.ModuleSpec(
        base.ownerBinaryName(), methods, base.methodBindings(), base.imports(), base.statics(),
        base.dataBindings(), base.entryLabel(), base.ownerModule(), List.of(con));
    ModuleCodeWriter.checkOperandBounds(bounded, methods);
    check("cons index zero fits one constructor identity", true);
    expectRefusedContaining("cons read without constructor context refuses",
        () -> ModuleCodeWriter.checkOperandBounds(base, methods), "cons[0]");
    List<FinishedModuleReplay.Op> oversizeCode = new ArrayList<>(code);
    oversizeCode.set(3, new FinishedModuleReplay.LdcIntOp(1));
    methods.set(2, new FinishedModuleReplay.FinishedMethod(original.binding(),
        original.owner(), original.name(), original.descriptor(), original.docHash(),
        original.srcHash(), original.maxLocals(), original.infos(), oversizeCode));
    expectRefusedContaining("cons read beyond constructor context refuses",
        () -> ModuleCodeWriter.checkOperandBounds(bounded, methods), "cons[1]");
  }

  /** Full buildCollection consumers for the new bounded owner.cons read window. */
  private static void constructorReadWindowChecks(ModuleCodeWriter.ModuleSpec base) {
    FinishedModuleReplay.Binding con = new FinishedModuleReplay.Binding(
        "constructor", "ghc-internal", "GHC.Internal.Types", "I#", "d", null, null);
    FinishedModuleReplay.FinishedMethod original = base.methods().get(2);
    List<FinishedModuleReplay.Op> code = new ArrayList<>(original.code());
    code.addAll(1, List.of(
        new FinishedModuleReplay.LoadOp("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", original.owner(), "cons",
            "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.PopOp()));
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(base.methods());
    methods.set(2, new FinishedModuleReplay.FinishedMethod(original.binding(),
        original.owner(), original.name(), original.descriptor(), original.docHash(),
        original.srcHash(), original.maxLocals(), original.infos(), code));
    ModuleCodeWriter.ModuleSpec withCon = new ModuleCodeWriter.ModuleSpec(
        base.ownerBinaryName(), methods, base.methodBindings(), base.imports(), base.statics(),
        base.dataBindings(), base.entryLabel(), base.ownerModule(), List.of(con));
    try {
      ModuleCodeWriter.buildCollection(withCon);
      check("full collection build admits cons[0] with matching constructor context", true);
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      check("full collection build admits cons[0] with matching constructor context", false);
      System.out.println("  refused: " + refused.getMessage());
    }
    expectRefused("full collection build refuses cons[0] with missing context",
        () -> ModuleCodeWriter.buildCollection(new ModuleCodeWriter.ModuleSpec(
            base.ownerBinaryName(), methods, base.methodBindings(), base.imports(),
            base.statics(), base.dataBindings(), base.entryLabel(), base.ownerModule())));

    List<FinishedModuleReplay.Op> oversize = new ArrayList<>(code);
    oversize.set(3, new FinishedModuleReplay.LdcIntOp(1));
    methods.set(2, new FinishedModuleReplay.FinishedMethod(original.binding(),
        original.owner(), original.name(), original.descriptor(), original.docHash(),
        original.srcHash(), original.maxLocals(), original.infos(), oversize));
    expectRefused("full collection build refuses cons index past context",
        () -> ModuleCodeWriter.buildCollection(new ModuleCodeWriter.ModuleSpec(
            base.ownerBinaryName(), methods, base.methodBindings(), base.imports(),
            base.statics(), base.dataBindings(), base.entryLabel(), base.ownerModule(),
            List.of(con))));

    List<FinishedModuleReplay.Op> foreign = new ArrayList<>(code);
    foreign.set(2, new FinishedModuleReplay.FieldOp("getfield", "hs/main/Other", "cons",
        "[Lghcjvm/rts/Info;"));
    methods.set(2, new FinishedModuleReplay.FinishedMethod(original.binding(),
        original.owner(), original.name(), original.descriptor(), original.docHash(),
        original.srcHash(), original.maxLocals(), original.infos(), foreign));
    expectRefused("full collection build refuses foreign cons table owner",
        () -> ModuleCodeWriter.buildCollection(new ModuleCodeWriter.ModuleSpec(
            base.ownerBinaryName(), methods, base.methodBindings(), base.imports(),
            base.statics(), base.dataBindings(), base.entryLabel(), base.ownerModule(),
            List.of(con))));

    List<FinishedModuleReplay.Op> escaped = new ArrayList<>(code);
    escaped.remove(3); // Remove the literal/index window after owner.cons.
    methods.set(2, new FinishedModuleReplay.FinishedMethod(original.binding(),
        original.owner(), original.name(), original.descriptor(), original.docHash(),
        original.srcHash(), original.maxLocals(), original.infos(), escaped));
    expectRefused("full collection build refuses escaped cons table reference",
        () -> ModuleCodeWriter.buildCollection(new ModuleCodeWriter.ModuleSpec(
            base.ownerBinaryName(), methods, base.methodBindings(), base.imports(),
            base.statics(), base.dataBindings(), base.entryLabel(), base.ownerModule(),
            List.of(con))));
  }

  /** Full native envelope consumer check for the source-produced I# constructor read. */
  private static void nativeConsEnvelopeChecks(Path envelopePath) {
    try {
      byte[] input = Files.readAllBytes(envelopePath);
      Map<String, Object> root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(new String(input, StandardCharsets.UTF_8)),
          "envelope");
      check("constructor envelope source hash is pinned",
          "2a1b3968e5104e7c7cf32fc1f49a9f778e148937ff40c7ac7a468723e681f5dd"
              .equals(root.get("source_sha256")));
      List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
      for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(root.get("methods"), "methods")) {
        methods.add(FinishedModuleReplay.decode(Json.render(item)));
      }
      long consReads = methods.stream().flatMap(method -> method.code().stream())
          .filter(op -> op instanceof FinishedModuleReplay.FieldOp field
              && field.op().equals("getfield")
              && field.owner().equals(methods.get(0).owner())
              && field.name().equals("cons")
              && field.descriptor().equals("[Lghcjvm/rts/Info;"))
          .count();
      check("source envelope includes constructor table read", consReads > 0);
      Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(List.of(input));
      check("native constructor envelope builds its generated class",
          entries.containsKey("hs/main/Main.class"));
      Map<String, Object> sourceManifest = ModuleEnvelopeMain.EnvelopeJson.obj(
          root.get("manifest"), "manifest");
      Map<String, Object> emittedLink = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(new String(
              entries.get("hs/main/Main.link.json"), StandardCharsets.UTF_8)), "link");
      check("native consumer preserves complete constructor order",
          sourceManifest.get("constructors").equals(emittedLink.get("constructors")));
    } catch (java.io.IOException e) {
      throw new AssertionError("cannot read native constructor envelope", e);
    }
  }

  /** Source-produced boxed-Double CAF entry and its sole R1 formatter resume. */
  private static void nativeDoubleEnvelopeChecks(Path envelopePath) {
    try {
      byte[] envelope = Files.readAllBytes(envelopePath);
      Map<String, Object> root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(new String(envelope, StandardCharsets.UTF_8)),
          "envelope");
      check("native boxed-Double source hash is pinned",
          "8cb818c1bd39b2dc6ed4cbcfb1bc24b4928e28c5d02d589600927bbb3af5f984"
              .equals(root.get("source_sha256")));
      check("native boxed-Double document hash is pinned",
          "ff4fba22afa96ce753e558c4e4e73178c3360e4f98f9e1be516734ddc8f761fe"
              .equals(root.get("doc_sha256")));
      List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
      for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(root.get("methods"), "methods")) {
        methods.add(FinishedModuleReplay.decode(Json.render(item)));
      }
      ModuleCodeWriter.ModuleSpec spec = doubleCaseSpec(root, methods, caseIds(root.get("statics")));
      check("native boxed-Double envelope has six source methods", methods.size() == 6);
      check("native boxed-Double entry and resume share one full binding",
          methods.size() >= 2 && methods.get(0).binding().equals(methods.get(1).binding())
              && methods.get(0).infos().get(0).kind() == FinishedModuleReplay.InfoKind.THUNK
              && methods.get(1).infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT
              && methods.stream().filter(method -> method.binding().equals(
                  methods.get(0).binding())).count() == 2);
      byte[] direct = ModuleCodeWriter.buildCollection(spec);
      check("native boxed-Double CAF builds through collection writer", direct.length > 0);
      ClassModel model = ClassFile.of().parse(direct);
      var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
          ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
              model.superclass().orElseThrow().asSymbol()))
              .orElse(ClassHierarchyResolver.defaultResolver())));
      var errors = verifier.verify(model);
      if (!errors.isEmpty()) {
        System.out.println("  boxed-Double class verification: " + errors);
      }
      check("native boxed-Double generated class verifies", errors.isEmpty());
      List<FinishedModuleReplay.FinishedMethod> oldStoreMethods = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod oldStoreEntry = oldStoreMethods.get(0);
      List<FinishedModuleReplay.Op> oldStoreCode = new ArrayList<>(oldStoreEntry.code());
      boolean oldStoreChanged = replaceStaticRootStoreWithOldOrder(oldStoreCode);
      check("boxed-Double old static root store mutant is located", oldStoreChanged);
      oldStoreMethods.set(0, new FinishedModuleReplay.FinishedMethod(
          oldStoreEntry.binding(), oldStoreEntry.owner(), oldStoreEntry.name(),
          oldStoreEntry.descriptor(), oldStoreEntry.docHash(), oldStoreEntry.srcHash(),
          oldStoreEntry.maxLocals(), oldStoreEntry.infos(), oldStoreCode));
      boolean oldStoreRejected = false;
      try {
        byte[] invalid = ModuleCodeWriter.buildCollection(doubleCaseSpec(
            root, oldStoreMethods, caseIds(root.get("statics"))));
        ClassModel invalidModel = ClassFile.of().parse(invalid);
        oldStoreRejected = !verifier.verify(invalidModel).isEmpty();
      } catch (FinishedModuleReplay.FinishedRefused refused) {
        oldStoreRejected = true;
      }
      check("boxed-Double old object,array,index root store refuses", oldStoreRejected);
      try {
        Class<?> generated = defineGenerated(direct);
        Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
            .newInstance(new Info[spec.imports().size()], new Object[spec.statics().size()],
                new Info[spec.constructorBindings().size()]);
        Info entryInfo = (Info) generated.getMethod("info", int.class)
            .invoke(instance, methods.get(0).infos().get(0).index());
        Info resumeInfo = (Info) generated.getMethod("info", int.class)
            .invoke(instance, methods.get(1).infos().get(0).index());
        check("native boxed-Double generated constructor loads both infos",
            entryInfo.kind == ghcjvm.rts.Abi.THUNK
                && resumeInfo.kind == ghcjvm.rts.Abi.RETURN_POINT);
        int cafSlot = spec.statics().indexOf(methods.get(0).binding());
        var staticsField = generated.getDeclaredField("statics");
        staticsField.setAccessible(true);
        Object[] staticResidents = (Object[]) staticsField.get(instance);
        check("native boxed-Double generated constructor registers the CAF",
            cafSlot >= 0 && staticResidents[cafSlot] instanceof Thunk);
      } catch (ReflectiveOperationException | LinkageError failure) {
        check("native boxed-Double generated class loads and constructs", false);
        System.out.println("  generated class failed: " + failure);
      }
      Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(List.of(envelope));
      byte[] consumed = entries.get("hs/main/Main.class");
      check("native boxed-Double envelope consumer retains class",
          consumed != null && java.util.Arrays.equals(consumed,
              ModuleCodeWriter.buildCollection(spec)));

      List<FinishedModuleReplay.FinishedMethod> missing = new ArrayList<>(methods);
      missing.remove(1);
      expectRefused("boxed-Double entry cannot lose its owned resume",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, missing, caseIds(root.get("statics")))));
      List<FinishedModuleReplay.FinishedMethod> savedWordMutant = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod resume = savedWordMutant.get(1);
      FinishedModuleReplay.MethodInfo resumeInfo = resume.infos().get(0);
      savedWordMutant.set(1, new FinishedModuleReplay.FinishedMethod(resume.binding(),
          resume.owner(), resume.name(), resume.descriptor(), resume.docHash(), resume.srcHash(),
          resume.maxLocals(), List.of(new FinishedModuleReplay.MethodInfo(
              resumeInfo.index(), resumeInfo.kind(), resumeInfo.name(),
              resumeInfo.formalArity(), resumeInfo.incomingW(), resumeInfo.incomingR(),
              1, resumeInfo.savedR(), resumeInfo.captureWordsFullWidth())), resume.code()));
      expectRefusedContaining("boxed-Double resume cannot carry saved words",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, savedWordMutant, caseIds(root.get("statics")))),
          "boxed-Double resume geometry");
      List<FinishedModuleReplay.FinishedMethod> selfEdge = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod entry = selfEdge.get(0);
      List<FinishedModuleReplay.Op> selfCode = new ArrayList<>(entry.code());
      boolean changed = replaceOwnResumeTarget(selfCode, methods.get(0).infos().get(0).index());
      check("boxed-Double self-edge mutant targets its entry", changed);
      selfEdge.set(0, new FinishedModuleReplay.FinishedMethod(entry.binding(), entry.owner(),
          entry.name(), entry.descriptor(), entry.docHash(), entry.srcHash(), entry.maxLocals(),
          entry.infos(), selfCode));
      expectRefused("boxed-Double self-loop refuses",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, selfEdge, caseIds(root.get("statics")))));
      List<FinishedModuleReplay.Binding> noCaf = new ArrayList<>(caseIds(root.get("statics")));
      noCaf.remove(methods.get(0).binding());
      expectRefusedContaining("boxed-Double entry without its CAF cell refuses",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(root, methods, noCaf)),
          "missing its static CAF cell");
    } catch (java.io.IOException e) {
      throw new AssertionError("cannot read native boxed-Double envelope", e);
    }
  }

  /** Actual source-owned THUNK0 -> one W1/R0 result-string resume. */
  private static void nativeWordResultEnvelopeChecks(Path envelopePath)
      throws ReflectiveOperationException {
    nativeWordResultEnvelopeChecks(envelopePath, false);
  }

  private static void nativeWordResultEnvelopeChecks(Path envelopePath, boolean doubleResult)
      throws ReflectiveOperationException {
    try {
      byte[] envelope = Files.readAllBytes(envelopePath);
      String raw = new String(envelope, StandardCharsets.UTF_8);
      Map<String, Object> root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(raw), "envelope");
      check("native word-result source hash is pinned",
          (doubleResult
              ? "897552ef806645f5670b9dd80f391d0df9f74dc5c6997d5b5d9ad9c31a96aa59"
              : "38960623ca937d1d134bde4fbbac00c60181fa4f87c978f74e463bd52ab06915")
              .equals(root.get("source_sha256")));
      check("native word-result document hash is pinned",
          (doubleResult
              ? "6686524493702b4a23abb3bb3df7ea5b24677fc4f9f7c0d48b9dc37cd1888494"
              : "06999dde86e17b7bf63471da5210b30c3f0f282679befd32ba51c87e0ccc1f46")
              .equals(root.get("doc_sha256")));
      check("native word-result envelope hash is pinned",
          (doubleResult
              ? "9a5ced4206f070751c2c7626948f0d91fcbb88735227325b648efec0e7999832"
              : "8250e494114428d40b3a2ca40878f242f721e0ab0c7a6c925e90b2beb2c76cfb")
              .equals(hexDigest(envelope)));
      List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
      for (String methodJson : rawObjectArray(raw, "methods")) {
        methods.add(FinishedModuleReplay.decode(methodJson));
      }
      ModuleCodeWriter.ModuleSpec spec = doubleCaseSpec(root, methods, caseIds(root.get("statics")));
      check("word-result envelope carries seven source methods", methods.size() == 7);
      check("word-result CAF entry and resume share one binding and occupy b1/b2",
          methods.size() >= 3
              && methods.get(1).binding().equals(methods.get(2).binding())
              && methods.get(1).binding().name().equals("resultString")
              && methods.get(1).infos().get(0).kind() == FinishedModuleReplay.InfoKind.THUNK
              && methods.get(2).infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT
              && methods.get(1).infos().get(0).index() == 1
              && methods.get(2).infos().get(0).index() == 2
              && methods.stream().filter(m -> m.binding().equals(methods.get(1).binding())).count() == 2);
      check("word-result worker is a distinct source-owned W3 function",
          methods.get(0).binding().name().equals("fused")
              && methods.get(0).infos().get(0).kind() == FinishedModuleReplay.InfoKind.FUNCTION
              && methods.get(0).infos().get(0).formalArity() == 3
              && methods.get(0).infos().get(0).incomingW() == 3);

      byte[] direct = ModuleCodeWriter.buildCollection(spec);
      check("native word-result CAF builds through collection writer", direct.length > 0);
      ClassModel model = ClassFile.of().parse(direct);
      var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
          ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
              model.superclass().orElseThrow().asSymbol()))
              .orElse(ClassHierarchyResolver.defaultResolver())));
      var errors = verifier.verify(model);
      if (!errors.isEmpty()) System.out.println("  word-result class verification: " + errors);
      check("native word-result class verifies", errors.isEmpty());

      Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(List.of(envelope));
      check("native word-result envelope consumer retains collection class",
          java.util.Arrays.equals(entries.get("hs/main/Main.class"), direct));
      Class<?> generated = defineGenerated(direct);
      Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
          .newInstance(new Info[spec.imports().size()], new Object[spec.statics().size()],
              new Info[spec.constructorBindings().size()]);
      Info entryInfo = (Info) generated.getMethod("info", int.class)
          .invoke(instance, methods.get(1).infos().get(0).index());
      Info resumeInfo = (Info) generated.getMethod("info", int.class)
          .invoke(instance, methods.get(2).infos().get(0).index());
      Info workerInfo = (Info) generated.getMethod("info", int.class)
          .invoke(instance, methods.get(0).infos().get(0).index());
      check("native word-result info table retains THUNK, RETURN_POINT, FUNCTION",
          entryInfo.kind == ghcjvm.rts.Abi.THUNK
              && resumeInfo.kind == ghcjvm.rts.Abi.RETURN_POINT
              && workerInfo.kind == ghcjvm.rts.Abi.FUNCTION);
      var staticsField = generated.getDeclaredField("statics");
      staticsField.setAccessible(true);
      Object[] residents = (Object[]) staticsField.get(instance);
      int cafSlot = spec.statics().indexOf(methods.get(1).binding());
      check("native word-result generated constructor registers only its CAF entry",
          cafSlot >= 0 && residents[cafSlot] instanceof Thunk
              && java.util.Arrays.stream(residents).filter(value -> value instanceof Thunk).count() == 1);
      Fiber fiber = new Fiber(1000L, 128, false);
      int status = (int) generated.getMethod("run", int.class, Fiber.class)
          .invoke(instance, methods.get(1).infos().get(0).index(), fiber);
      check("word-result CAF entry returns CONTINUE", status == ghcjvm.rts.Abi.CONTINUE);
      check("word-result CAF entry sets next to the exact W3 worker", fiber.next == workerInfo);
      check("word-result CAF entry stages all three source bit words",
          doubleResult
              ? fiber.w[0] == 0x3ff0000000000001L && fiber.w[1] == 0x3feffffffffffffeL
                  && fiber.w[2] == 0xbff0000000000000L
              : fiber.w[0] == 1065353217L && fiber.w[1] == 1065353214L
                  && fiber.w[2] == 3212836864L);
      check("word-result CAF entry pushes exactly its continuation Info",
          fiber.stackDepthRefs() == 1 && fiber.popR() == resumeInfo
              && fiber.stackDepthRefs() == 0);

      var observer = methods.get(2);
      List<FinishedModuleReplay.Op> wrongWidth = new ArrayList<>(observer.code());
      boolean widthMutated = false;
      for (int i = 0; i < wrongWidth.size(); i++) {
        if (wrongWidth.get(i).equals(new FinishedModuleReplay.LdcLongOp(
                doubleResult ? -1L : 0xffff_ffffL))) {
          wrongWidth.set(i, new FinishedModuleReplay.LdcLongOp(
              doubleResult ? 0xffff_ffffL : -1L));
          widthMutated = true;
          break;
        }
      }
      check("word-result observer width mutant is located", widthMutated);
      List<FinishedModuleReplay.FinishedMethod> wrongWidthMethods = new ArrayList<>(methods);
      wrongWidthMethods.set(2, new FinishedModuleReplay.FinishedMethod(observer.binding(),
          observer.owner(), observer.name(), observer.descriptor(), observer.docHash(), observer.srcHash(),
          observer.maxLocals(), observer.infos(), wrongWidth));
      expectRefusedContaining("word-result observer cannot truncate Double or widen Float",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, wrongWidthMethods, caseIds(root.get("statics")))), "matching result-width mask");

      List<FinishedModuleReplay.FinishedMethod> missingResume = new ArrayList<>(methods);
      missingResume.remove(2);
      expectRefused("word-result CAF cannot lose its resume",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, missingResume, caseIds(root.get("statics")))));

      List<FinishedModuleReplay.FinishedMethod> detached = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod originalEntry = detached.get(1);
      List<FinishedModuleReplay.Op> detachedCode = new ArrayList<>(originalEntry.code());
      boolean edgeRemoved = removeOwnResumeReference(detachedCode);
      check("word-result detached-resume mutant is located", edgeRemoved);
      detached.set(1, new FinishedModuleReplay.FinishedMethod(originalEntry.binding(),
          originalEntry.owner(), originalEntry.name(), originalEntry.descriptor(),
          originalEntry.docHash(), originalEntry.srcHash(), originalEntry.maxLocals(),
          originalEntry.infos(), detachedCode));
      expectRefused("word-result detached resume refuses",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, detached, caseIds(root.get("statics")))));

      List<FinishedModuleReplay.FinishedMethod> foreign = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod foreignMethod = foreign.get(3);
      List<FinishedModuleReplay.Op> foreignCode = new ArrayList<>(foreignMethod.code());
      int foreignReturn = foreignCode.size() - 1;
      foreignCode.addAll(foreignReturn, List.of(
          new FinishedModuleReplay.LoadOp("aload", 1),
          new FinishedModuleReplay.LoadOp("aload", 0),
          new FinishedModuleReplay.FieldOp("getfield", foreignMethod.owner(), "infos",
              "[Lghcjvm/rts/Info;"),
          new FinishedModuleReplay.LdcIntOp(originalEntry.infos().get(0).index() + 1),
          new FinishedModuleReplay.ArrayOp("aaload"),
          new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber", "pushInfo",
              "(Lghcjvm/rts/Info;)V")));
      foreign.set(3, new FinishedModuleReplay.FinishedMethod(foreignMethod.binding(),
          foreignMethod.owner(), foreignMethod.name(), foreignMethod.descriptor(),
          foreignMethod.docHash(), foreignMethod.srcHash(), foreignMethod.maxLocals(),
          foreignMethod.infos(), foreignCode));
      expectRefused("word-result resume refuses a foreign method owner",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, foreign, caseIds(root.get("statics")))));

      List<FinishedModuleReplay.Op> selfCode = new ArrayList<>(originalEntry.code());
      boolean selfTargeted = replaceOwnResumeTarget(
          selfCode, originalEntry.infos().get(0).index());
      check("word-result self-edge mutant is located", selfTargeted);
      List<FinishedModuleReplay.FinishedMethod> selfEdge = new ArrayList<>(methods);
      selfEdge.set(1, new FinishedModuleReplay.FinishedMethod(originalEntry.binding(),
          originalEntry.owner(), originalEntry.name(), originalEntry.descriptor(),
          originalEntry.docHash(), originalEntry.srcHash(), originalEntry.maxLocals(),
          originalEntry.infos(), selfCode));
      expectRefused("word-result self-edge refuses",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, selfEdge, caseIds(root.get("statics")))));

      List<FinishedModuleReplay.FinishedMethod> extraResume = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod originalContinuation = extraResume.get(2);
      var continuationInfo = originalContinuation.infos().get(0);
      extraResume.add(new FinishedModuleReplay.FinishedMethod(originalContinuation.binding(),
          originalContinuation.owner(), "extraWordResult", originalContinuation.descriptor(),
          originalContinuation.docHash(), originalContinuation.srcHash(),
          originalContinuation.maxLocals(), List.of(new FinishedModuleReplay.MethodInfo(
              7, continuationInfo.kind(), "b7", continuationInfo.formalArity(),
              continuationInfo.incomingW(), continuationInfo.incomingR(),
              continuationInfo.savedW(), continuationInfo.savedR(),
              continuationInfo.captureWordsFullWidth())), originalContinuation.code()));
      expectRefused("word-result extra same-binding resume refuses",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, extraResume, caseIds(root.get("statics")))));

      List<FinishedModuleReplay.FinishedMethod> wrongGeometry = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod originalResume = wrongGeometry.get(2);
      FinishedModuleReplay.MethodInfo originalInfo = originalResume.infos().get(0);
      wrongGeometry.set(2, new FinishedModuleReplay.FinishedMethod(originalResume.binding(),
          originalResume.owner(), originalResume.name(), originalResume.descriptor(),
          originalResume.docHash(), originalResume.srcHash(), originalResume.maxLocals(),
          List.of(new FinishedModuleReplay.MethodInfo(originalInfo.index(), originalInfo.kind(),
              originalInfo.name(), originalInfo.formalArity(), 0, 1,
              originalInfo.savedW(), originalInfo.savedR(), originalInfo.captureWordsFullWidth())),
          originalResume.code()));
      expectRefused("word-result resume cannot claim REF geometry",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
              root, wrongGeometry, caseIds(root.get("statics")))));

      List<FinishedModuleReplay.FinishedMethod> wrongReceiver = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod resume = wrongReceiver.get(2);
      List<FinishedModuleReplay.Op> wrongReceiverCode = new ArrayList<>(resume.code());
      int applyWord = -1;
      for (int i = 0; i < wrongReceiverCode.size(); i++) {
        if (wrongReceiverCode.get(i) instanceof FinishedModuleReplay.InvokeOp call
            && call.owner().equals("ghcjvm.rts.Apply") && call.name().equals("applyWord")) {
          applyWord = i;
          break;
        }
      }
      boolean receiverChanged = applyWord >= 6
          && wrongReceiverCode.get(applyWord - 6).equals(new FinishedModuleReplay.LoadOp("aload", 1));
      check("word-result ApplyWord wrong-receiver mutant is located", receiverChanged);
      if (receiverChanged) {
        wrongReceiverCode.set(applyWord - 6, new FinishedModuleReplay.LoadOp("aload", 0));
        wrongReceiver.set(2, new FinishedModuleReplay.FinishedMethod(resume.binding(),
            resume.owner(), resume.name(), resume.descriptor(), resume.docHash(), resume.srcHash(),
            resume.maxLocals(), resume.infos(), wrongReceiverCode));
        expectRefused("word-result ApplyWord refuses the wrong Fiber receiver",
            () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(
                root, wrongReceiver, caseIds(root.get("statics")))));
      }
      List<FinishedModuleReplay.Binding> noCaf = new ArrayList<>(caseIds(root.get("statics")));
      noCaf.remove(methods.get(1).binding());
      expectRefusedContaining("word-result THUNK cannot lose its CAF slot",
          () -> ModuleCodeWriter.buildCollection(doubleCaseSpec(root, methods, noCaf)),
          "missing its static CAF cell");
    } catch (java.io.IOException e) {
      throw new AssertionError("cannot read native word-result envelope", e);
    }
  }

  private static String hexDigest(byte[] bytes) {
    try {
      byte[] digest = MessageDigest.getInstance("SHA-256").digest(bytes);
      StringBuilder out = new StringBuilder(digest.length * 2);
      for (byte value : digest) out.append(String.format("%02x", value & 0xff));
      return out.toString();
    } catch (NoSuchAlgorithmException impossible) {
      throw new AssertionError("SHA-256 is unavailable", impossible);
    }
  }

  private static boolean removeOwnResumeReference(List<FinishedModuleReplay.Op> code) {
    for (int i = 0; i + 5 < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.LoadOp("aload", 0))
          && code.get(i + 2) instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield") && field.name().equals("infos")
          && code.get(i + 3) instanceof FinishedModuleReplay.LdcIntOp
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          && code.get(i + 5) instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("pushInfo")) {
        code.subList(i, i + 6).clear();
        return true;
      }
    }
    return false;
  }

  /** Actual boxed-Float envelope and the old, invalid static-root store order. */
  private static void nativeFloatStoreEnvelopeChecks(Path envelopePath) {
    try {
      byte[] envelope = Files.readAllBytes(envelopePath);
      String rawEnvelope = new String(envelope, StandardCharsets.UTF_8);
      Map<String, Object> root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(rawEnvelope),
          "envelope");
      List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
      for (String methodJson : rawObjectArray(rawEnvelope, "methods")) {
        methods.add(FinishedModuleReplay.decode(methodJson));
      }
      ModuleCodeWriter.ModuleSpec spec = doubleCaseSpec(
          root, methods, caseIds(root.get("statics")));
      byte[] valid = ModuleCodeWriter.buildCollection(spec);
      check("actual boxed-Float envelope builds through collection writer", valid.length > 0);
      ClassModel model = ClassFile.of().parse(valid);
      var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
          ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
              model.superclass().orElseThrow().asSymbol()))
              .orElse(ClassHierarchyResolver.defaultResolver())));
      check("actual boxed-Float emitted class verifies", verifier.verify(model).isEmpty());
      try {
        Class<?> generated = defineGenerated(valid);
        Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
            .newInstance(new Info[spec.imports().size()],
                new Object[spec.statics().size()], new Info[spec.constructorBindings().size()]);
        check("actual boxed-Float class loads and constructs", instance != null);
      } catch (ReflectiveOperationException | LinkageError failure) {
        check("actual boxed-Float class loads and constructs", false);
        System.out.println("  generated class failed: " + failure);
      }
      List<FinishedModuleReplay.FinishedMethod> mutant = new ArrayList<>(methods);
      FinishedModuleReplay.FinishedMethod original = mutant.get(0);
      List<FinishedModuleReplay.Op> badOrder = new ArrayList<>(original.code());
      boolean changed = replaceStaticRootStoreWithOldOrder(badOrder);
      check("actual Float static root store sequence is uniquely locatable", changed);
      mutant.set(0, new FinishedModuleReplay.FinishedMethod(original.binding(), original.owner(),
          original.name(), original.descriptor(), original.docHash(), original.srcHash(),
          original.maxLocals(), original.infos(), badOrder));
      boolean rejected = false;
      try {
        byte[] invalid = ModuleCodeWriter.buildCollection(doubleCaseSpec(
            root, mutant, caseIds(root.get("statics"))));
        ClassModel invalidModel = ClassFile.of().parse(invalid);
        rejected = !verifier.verify(invalidModel).isEmpty();
      } catch (FinishedModuleReplay.FinishedRefused expected) {
        rejected = true;
      }
      check("old object,array,index static root order is refused or verifier-invalid", rejected);
    } catch (java.io.IOException e) {
      throw new AssertionError("cannot read actual boxed-Float envelope", e);
    }
  }

  /** Extracts raw object values from one top-level array without narrowing integer payloads. */
  private static List<String> rawObjectArray(String json, String key) {
    int keyAt = json.indexOf("\"" + key + "\"");
    int arrayAt = keyAt < 0 ? -1 : json.indexOf('[', keyAt + key.length() + 2);
    if (arrayAt < 0) throw new IllegalArgumentException("missing array " + key);
    List<String> objects = new ArrayList<>();
    int pos = arrayAt + 1;
    while (pos < json.length()) {
      while (pos < json.length()
          && (Character.isWhitespace(json.charAt(pos)) || json.charAt(pos) == ',')) pos++;
      if (pos < json.length() && json.charAt(pos) == ']') return objects;
      if (pos >= json.length() || json.charAt(pos) != '{') {
        throw new IllegalArgumentException("expected object in array " + key);
      }
      int start = pos;
      int depth = 0;
      boolean inString = false;
      boolean escaped = false;
      for (; pos < json.length(); pos++) {
        char c = json.charAt(pos);
        if (inString) {
          if (escaped) escaped = false;
          else if (c == '\\') escaped = true;
          else if (c == '"') inString = false;
          continue;
        }
        if (c == '"') inString = true;
        else if (c == '{') depth++;
        else if (c == '}' && --depth == 0) {
          objects.add(json.substring(start, pos + 1));
          pos++;
          break;
        }
      }
      if (depth != 0) throw new IllegalArgumentException("unterminated object in " + key);
    }
    throw new IllegalArgumentException("unterminated array " + key);
  }

  private static boolean replaceStaticRootStoreWithOldOrder(
      List<FinishedModuleReplay.Op> code) {
    for (int i = 7; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.ArrayOp array
          && array.op().equals("aastore")
          && code.get(i - 7).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i - 6).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
          && code.get(i - 5) instanceof FinishedModuleReplay.LdcIntOp
          && code.get(i - 4).equals(new FinishedModuleReplay.LoadOp("aload", 0))
          && code.get(i - 3) instanceof FinishedModuleReplay.FieldOp field
          && field.name().equals("statics")
          && code.get(i - 2) instanceof FinishedModuleReplay.LdcIntOp
          && code.get(i - 1) instanceof FinishedModuleReplay.ArrayOp load
          && load.op().equals("aaload")) {
        List<FinishedModuleReplay.Op> oldOrder = List.of(
            code.get(i - 4), code.get(i - 3), code.get(i - 2), code.get(i - 1),
            code.get(i - 7), code.get(i - 6), code.get(i - 5), code.get(i));
        code.subList(i - 7, i + 1).clear();
        code.addAll(i - 7, oldOrder);
        return true;
      }
    }
    return false;
  }

  private static ModuleCodeWriter.ModuleSpec doubleCaseSpec(
      Map<String, Object> root, List<FinishedModuleReplay.FinishedMethod> methods,
      List<FinishedModuleReplay.Binding> statics) {
    Map<String, Object> manifest = ModuleEnvelopeMain.EnvelopeJson.obj(
        root.get("manifest"), "manifest");
    List<FinishedModuleReplay.Binding> constructors = new ArrayList<>();
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(
        manifest.get("constructors"), "constructors");
    for (Object item : rows) {
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(item, "constructor row");
      constructors.add(caseIds(List.of(row.get("id"))).get(0));
    }
    return new ModuleCodeWriter.ModuleSpec(root.get("owner").toString().replace('/', '.'),
        methods, methods.stream().map(FinishedModuleReplay.FinishedMethod::binding).toList(),
        caseIds(root.get("imports")), statics, caseIds(root.get("data_bindings")),
        (Integer) root.get("entry_label"), (String) root.get("module"), constructors);
  }

  private static boolean replaceOwnResumeTarget(
      List<FinishedModuleReplay.Op> code, int target) {
    for (int i = 0; i + 5 < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.LoadOp("aload", 0))
          && code.get(i + 2) instanceof FinishedModuleReplay.FieldOp field
          && field.name().equals("infos")
          && code.get(i + 3) instanceof FinishedModuleReplay.LdcIntOp
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          && code.get(i + 5) instanceof FinishedModuleReplay.InvokeOp call
          && call.name().equals("pushInfo")) {
        code.set(i + 3, new FinishedModuleReplay.LdcIntOp(target));
        return true;
      }
    }
    return false;
  }

  /**
   * Fidelity mutants without name changes: the info-name mutant must
   * appear verbatim in the emission with exactly one token of
   * difference, proving the emission tracks the input record instead of
   * a hardcoded constant. The formal lane is join-pinned, so a formal
   * mutant documents that pin by refusing.
   */
  private static void fidelityMutants(ModuleCodeWriter.ModuleSpec spec) {
    ModuleCodeWriter.ModuleSpec mutant = withBindingRename(spec, 2, "mainMUT");
    byte[] baseBytes;
    byte[] mutBytes;
    try {
      baseBytes = ModuleCodeWriter.build(spec);
      mutBytes = ModuleCodeWriter.build(mutant);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("public binding-name mutant still builds", false);
      System.out.println("  refused: " + e.getMessage());
      return;
    }
    check("public binding-name mutant still builds", true);
    List<String> baseTokens = initTokens(baseBytes);
    List<String> mutTokens = initTokens(mutBytes);
    List<Integer> diffs = new ArrayList<>();
    if (baseTokens.size() == mutTokens.size()) {
      for (int i = 0; i < baseTokens.size(); i++) {
        if (!baseTokens.get(i).equals(mutTokens.get(i))) {
          diffs.add(i);
        }
      }
    }
    FinishedModuleReplay.FinishedMethod baseMethod = spec.methods().get(2);
    FinishedModuleReplay.FinishedMethod mutMethod = mutant.methods().get(2);
    String baseName = runtimeInfoName(baseMethod.binding(), baseMethod.infos().get(0));
    String mutName = runtimeInfoName(mutMethod.binding(), mutMethod.infos().get(0));
    boolean exact = diffs.size() == 1
        && baseTokens.get(diffs.get(0)).equals("C:String:" + baseName)
        && mutTokens.get(diffs.get(0)).equals("C:String:" + mutName);
    if (!exact) {
      System.out.println("  base size " + baseTokens.size()
          + " mut size " + mutTokens.size() + " diffs " + diffs);
    }
    check("mutated public binding name appears verbatim (exact one-token difference)", exact);
    expectRefused("mutated formal refused (join pins formal)",
        () -> ModuleCodeWriter.build(withFormal(spec, 1, 2)));
  }

  /** Collects the ALOAD slot of every ALOAD in order. */
  private static List<Integer> aloadSlots(List<CodeElement> elements) {
    List<Integer> slots = new ArrayList<>();
    for (CodeElement e : elements) {
      if (e instanceof LoadInstruction load
          && load.opcode().name().startsWith("ALOAD")) {
        slots.add(load.slot());
      }
    }
    return slots;
  }

  /**
   * Pins the constructor parameter-load order per emitBlockInfo: the
   * receiver and parameter loads run {@code 0,0,1,0,2,0,3,0}, one
   * receiver load per info fill, then the statics parameter and the
   * receiver for the CAF tail. The mutant swaps two differently
   * slotted loads.
   */
  private static void pinCtorParamLoads(List<CodeElement> init) {
    List<Integer> want =
        List.of(0, 0, 1, 0, 2, 0, 3, 0, 0, 0, 0, 0, 0, 2, 0);
    boolean ok = aloadSlots(init).equals(want);
    check("constructor parameter loads mirror emitBlockInfo order", ok);
    if (!ok) {
      return;
    }
    List<Integer> at = new ArrayList<>();
    for (int i = 0; i < init.size() && at.size() < 4; i++) {
      if (init.get(i) instanceof LoadInstruction) {
        at.add(i);
      }
    }
    List<CodeElement> mutant = new ArrayList<>(init);
    CodeElement a = mutant.get(at.get(2));
    mutant.set(at.get(2), mutant.get(at.get(3)));
    mutant.set(at.get(3), a);
    check("constructor load order is sensitive to swaps",
        !aloadSlots(mutant).equals(want));
  }

  /** True when the body sizes the infos array with exactly one ldc. */
  private static boolean anewarraySized(List<CodeElement> elements, int size) {
    int at = -1;
    int count = 0;
    for (int i = 0; i < elements.size(); i++) {
      if (elements.get(i) instanceof Instruction in
          && in.opcode() == Opcode.ANEWARRAY) {
        at = i;
        count++;
      }
    }
    return count == 1 && at > 0
        && elements.get(at - 1) instanceof ConstantInstruction ldc
        && Integer.valueOf(size).equals(ldc.constantValue());
  }

  /**
   * Pins the Info array size: exactly one ANEWARRAY whose size operand
   * is the five-method ldc. The mutant drops the size operand.
   */
  private static void pinInfoArraySize(List<CodeElement> init) {
    boolean ok = anewarraySized(init, 5);
    check("constructor sizes infos as one array of five", ok);
    if (!ok) {
      return;
    }
    int at = -1;
    for (int i = 0; i < init.size(); i++) {
      if (init.get(i) instanceof Instruction in
          && in.opcode() == Opcode.ANEWARRAY) {
        at = i;
      }
    }
    List<CodeElement> mutant = new ArrayList<>(init);
    mutant.remove(at - 1);
    check("infos size pin is sensitive to the operand",
        !anewarraySized(mutant, 5));
  }

  /**
   * True when the CAF tail mirrors Codegen lines 788-798 exactly: the
   * statics parameter with the expected statics slot, the registry,
   * the expected canonical key, the receiver with the infos field, the
   * expected info slot, the thunk wrap, the registry put, the store,
   * and the return with nothing after.
   */
  private static boolean cafTailOk(
      List<CodeElement> init, String internalOwner, String key,
      int staticsSlot, int infoSlot) {
    int at = -1;
    int count = 0;
    for (int i = 0; i < init.size(); i++) {
      if (init.get(i) instanceof FieldInstruction field
          && field.opcode() == Opcode.GETSTATIC
          && field.field().owner().asInternalName().equals("ghcjvm/rts/CafRegistry")
          && field.name().stringValue().equals("RUNTIME")) {
        at = i;
        count++;
      }
    }
    if (count != 1 || at < 2 || at + 9 >= init.size()) {
      return false;
    }
    if (!isLoadSlot(init.get(at - 2), "ALOAD", 2)) {
      return false;
    }
    if (!(init.get(at - 1) instanceof ConstantInstruction slot)
        || !Integer.valueOf(staticsSlot).equals(slot.constantValue())) {
      return false;
    }
    if (!(init.get(at + 1) instanceof ConstantInstruction rendered)
        || !rendered.constantValue().equals(key)) {
      return false;
    }
    if (!isLoadSlot(init.get(at + 2), "ALOAD", 0)) {
      return false;
    }
    if (!(init.get(at + 3) instanceof FieldInstruction get
        && get.opcode() == Opcode.GETFIELD
        && get.field().owner().asInternalName().equals(internalOwner)
        && get.name().stringValue().equals("infos"))) {
      return false;
    }
    if (!(init.get(at + 4) instanceof ConstantInstruction info)
        || !Integer.valueOf(infoSlot).equals(info.constantValue())) {
      return false;
    }
    if (!(init.get(at + 5) instanceof Instruction aaload
        && aaload.opcode() == Opcode.AALOAD)) {
      return false;
    }
    if (!(init.get(at + 6) instanceof InvokeInstruction caf
        && caf.opcode() == Opcode.INVOKESTATIC
        && caf.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")
        && caf.method().name().stringValue().equals("cafThunk")
        && caf.method().type().stringValue().equals(
            "(Lghcjvm/rts/Info;)Lghcjvm/rts/Thunk;"))) {
      return false;
    }
    if (!(init.get(at + 7) instanceof InvokeInstruction put
        && put.opcode() == Opcode.INVOKEVIRTUAL
        && put.method().owner().asInternalName().equals("ghcjvm/rts/CafRegistry")
        && put.method().name().stringValue().equals("putIfAbsent")
        && put.method().type().stringValue().equals(
            "(Ljava/lang/String;Ljava/lang/Object;)Ljava/lang/Object;"))) {
      return false;
    }
    if (!(init.get(at + 8) instanceof Instruction aastore
        && aastore.opcode() == Opcode.AASTORE)) {
      return false;
    }
    if (!(init.get(at + 9) instanceof Instruction ret
        && ret.opcode() == Opcode.RETURN)) {
      return false;
    }
    for (int i = at + 10; i < init.size(); i++) {
      if (init.get(i) instanceof Instruction) {
        return false;
      }
    }
    return true;
  }

  /**
   * Pins the CAF registration slots and tail: the statics slot is the
   * spec's CAF position (2) and the info slot is b0's recorded index
   * (0), with the exact putIfAbsent tail after. The mutant drops the
   * statics-slot operand.
   */
  private static void pinCafSlotsAndTail(
      List<CodeElement> init, ModuleCodeWriter.ModuleSpec spec) {
    FinishedModuleReplay.Binding caf = spec.methods().get(0).binding();
    String internalOwner = spec.ownerBinaryName().replace('.', '/');
    // canonicalKey already carries the defining module prefix (module
    // + "." + render); a second prefix would double it to
    // "Main.Main.{...}", matching nothing the constructor emits.
    String key = ModuleCodeWriter.canonicalKey(caf);
    int staticsSlot = spec.statics().indexOf(caf);
    int infoSlot = spec.methods().get(0).infos().get(0).index();
    boolean ok = staticsSlot == 2 && infoSlot == 0
        && cafTailOk(init, internalOwner, key, staticsSlot, infoSlot);
    check("constructor CAF slots and tail mirror Codegen 788-798", ok);
    if (!ok) {
      return;
    }
    int at = -1;
    for (int i = 0; i < init.size(); i++) {
      if (init.get(i) instanceof FieldInstruction field
          && field.opcode() == Opcode.GETSTATIC
          && field.name().stringValue().equals("RUNTIME")) {
        at = i;
      }
    }
    List<CodeElement> mutant = new ArrayList<>(init);
    mutant.remove(at - 1);
    check("CAF tail pin is sensitive to the slots",
        !cafTailOk(mutant, internalOwner, key, staticsSlot, infoSlot));
  }

  /** True when the run body opens with the int selector tableswitch. */
  private static boolean selectorOk(List<CodeElement> run) {
    return run.size() >= 2 && isLoadSlot(run.get(0), "ILOAD", 1)
        && run.get(1) instanceof Instruction in
        && in.opcode() == Opcode.TABLESWITCH;
  }

  /**
   * Pins the run-dispatch selector load: the first body element loads
   * the int operand before the tableswitch. The mutant drops it.
   */
  private static void pinRunSelectorLoad(List<CodeElement> run) {
    boolean ok = selectorOk(run);
    check("run loads the int selector before the tableswitch", ok);
    if (!ok) {
      return;
    }
    List<CodeElement> mutant = new ArrayList<>(run);
    mutant.remove(0);
    check("run selector pin is sensitive to prefix edits",
        !selectorOk(mutant));
  }

  /**
   * True when every switch arm loads the receiver pair and dispatches:
   * exactly {@code aload_0}, {@code aload_2}, the virtual call of the
   * arm's own {@code (Fiber)I} method, and {@code ireturn}.
   */
  private static boolean armWindowsOk(List<CodeElement> run, String internalOwner) {
    TableSwitchInstruction sw = null;
    for (CodeElement e : run) {
      if (e instanceof TableSwitchInstruction t) {
        sw = t;
      }
    }
    if (sw == null || sw.cases().size() != 5) {
      return false;
    }
    for (SwitchCase c : sw.cases()) {
      int at = -1;
      for (int i = 0; i < run.size(); i++) {
        if (run.get(i) == c.target()) {
          at = i;
        }
      }
      if (at < 0) {
        return false;
      }
      List<Instruction> body = new ArrayList<>();
      for (int i = at + 1; i < run.size(); i++) {
        if (run.get(i) instanceof Label) {
          break;
        }
        if (run.get(i) instanceof Instruction in) {
          body.add(in);
        }
      }
      if (body.size() != 4) {
        return false;
      }
      if (!isLoadSlot(body.get(0), "ALOAD", 0)) {
        return false;
      }
      if (!isLoadSlot(body.get(1), "ALOAD", 2)) {
        return false;
      }
      if (!(body.get(2) instanceof InvokeInstruction invoke)
          || invoke.opcode() != Opcode.INVOKEVIRTUAL
          || !invoke.method().owner().asInternalName().equals(internalOwner)
          || !invoke.method().type().stringValue().equals(
              "(Lghcjvm/rts/Fiber;)I")) {
        return false;
      }
      if (body.get(3).opcode() != Opcode.IRETURN) {
        return false;
      }
    }
    return true;
  }

  /**
   * Pins the receiver aloads: every dispatch arm opens with the
   * receiver and the Fiber before its virtual call. The mutant swaps
   * the first arm's pair.
   */
  private static void pinArmReceivers(List<CodeElement> run, String internalOwner) {
    boolean ok = armWindowsOk(run, internalOwner);
    check("run arms load the receivers before dispatch", ok);
    if (!ok) {
      return;
    }
    List<CodeElement> mutant = new ArrayList<>(run);
    int first = -1;
    int second = -1;
    for (int i = 0; i + 1 < mutant.size(); i++) {
      if (isLoadSlot(mutant.get(i), "ALOAD", 0)
          && isLoadSlot(mutant.get(i + 1), "ALOAD", 2)) {
        first = i;
        second = i + 1;
        break;
      }
    }
    CodeElement a = mutant.get(first);
    mutant.set(first, mutant.get(second));
    mutant.set(second, a);
    check("receiver pin is sensitive to the pair order",
        !armWindowsOk(mutant, internalOwner));
  }

  /** True when the Fiber fault call carries the wanted descriptor. */
  private static boolean faultDescriptorOk(List<CodeElement> run, String want) {
    for (CodeElement e : run) {
      if (e instanceof InvokeInstruction invoke
          && invoke.opcode() == Opcode.INVOKEVIRTUAL
          && invoke.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
          && invoke.method().name().stringValue().equals("fault")) {
        return invoke.method().type().stringValue().equals(want);
      }
    }
    return false;
  }

  /**
   * Pins the Fiber call descriptor: the fault tail calls {@code
   * (String)I}. The mutant demands a different descriptor of the
   * same call, proving the pin reads it.
   */
  private static void pinFaultDescriptor(List<CodeElement> run) {
    boolean ok = faultDescriptorOk(run, "(Ljava/lang/String;)I");
    check("run fault call carries the (String)I Fiber descriptor", ok);
    if (!ok) {
      return;
    }
    check("fault descriptor pin reads the call",
        !faultDescriptorOk(run, "(Ljava/lang/String;)V"));
  }

  /** True when an ldc of int 0 is immediately followed by ireturn. */
  private static boolean hasLdcZeroIreturn(List<CodeElement> elements) {
    for (int i = 0; i + 1 < elements.size(); i++) {
      if (elements.get(i) instanceof ConstantInstruction ldc
          && Integer.valueOf(0).equals(ldc.constantValue())
          && elements.get(i + 1) instanceof Instruction next
          && next.opcode() == Opcode.IRETURN) {
        return true;
      }
    }
    return false;
  }

  /**
   * Pins ireturn-immediately-after-ldc-0 in every replayed body: the
   * terminal constant and return stay adjacent through replay. The
   * mutant drops the constant from a copy of b2.
   */
  private static void pinLdcZeroIreturn(ClassModel model) {
    boolean ok = true;
    List<CodeElement> second = null;
    for (int n = 0; n < 5; n++) {
      CodeModel code = codeOf(findMethod(model, "b" + n));
      List<CodeElement> elements =
          code == null ? List.of() : code.elementList();
      if (n == 2) {
        second = new ArrayList<>(elements);
      }
      if (!hasLdcZeroIreturn(elements)) {
        ok = false;
      }
    }
    check("replayed bodies keep ldc-0 immediately before ireturn", ok);
    if (!ok || second == null) {
      return;
    }
    List<CodeElement> mutant = new ArrayList<>();
    boolean dropped = false;
    for (int i = 0; i < second.size(); i++) {
      if (!dropped && second.get(i) instanceof ConstantInstruction ldc
          && Integer.valueOf(0).equals(ldc.constantValue())
          && i + 1 < second.size() && second.get(i + 1) instanceof Instruction next
          && next.opcode() == Opcode.IRETURN) {
        dropped = true;
        continue;
      }
      mutant.add(second.get(i));
    }
    check("ldc-0/ireturn adjacency pin is sensitive",
        dropped && !hasLdcZeroIreturn(mutant));
  }

  /**
   * Runs the writer-discrimination pins against the parsed module: a
   * positive pin plus a sensitivity mutant each.
   */
  private static void discriminationPins(
      ClassModel model, ModuleCodeWriter.ModuleSpec spec) {
    CodeModel init = codeOf(findMethod(model, "<init>"));
    CodeModel run = codeOf(findMethod(model, "run"));
    List<CodeElement> initElements =
        init == null ? List.of() : init.elementList();
    List<CodeElement> runElements =
        run == null ? List.of() : run.elementList();
    pinCtorParamLoads(initElements);
    pinInfoArraySize(initElements);
    pinCafSlotsAndTail(initElements, spec);
    pinRunSelectorLoad(runElements);
    pinArmReceivers(runElements, model.thisClass().asInternalName());
    pinFaultDescriptor(runElements);
    pinLdcZeroIreturn(model);
  }

  /** Asserts the canonical key unit checks: exact and ord/parent order. */
  private static void canonicalKeyChecks(ModuleCodeWriter.ModuleSpec spec) {
    String exactKey =
        "Main.{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main2\",\"ns\":\"v\",\"unit\":\"main\"}";
    check("canonicalKey renders the CAF binding exactly",
        ModuleCodeWriter.canonicalKey(spec.methods().get(0).binding()).equals(exactKey));
    FinishedModuleReplay.Binding ordained = new FinishedModuleReplay.Binding(
        "binding", "u", "M", "n", "v", 3, "p");
    check("canonicalKey orders ord/parent by code point",
        ModuleCodeWriter.canonicalKey(ordained).equals(
            "M.{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"n\",\"ns\":\"v\","
                + "\"ord\":3,\"parent\":\"p\",\"unit\":\"u\"}"));
  }

  /** Actual native args envelope; no hand-authored method substitutes. */
  private static void nativeRefCaseChecks(Path envelopePath) {
    try {
      byte[] envelope = Files.readAllBytes(envelopePath);
      var root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(new String(envelope, StandardCharsets.UTF_8)), "envelope");
      check("REF case fixture original document hash", root.get("doc_sha256").equals(
          "f19875c63e7aad2718c74b2ef65ac774a1333e5461d05119e3b42a7a42fe58cd"));
      check("REF case fixture original source hash", root.get("source_sha256").equals(
          "960f20ff8152b20470aea78516fd30ff620d9d0c32a540f7b68169c52a14783b"));
      List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
      for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(root.get("methods"), "methods")) {
        methods.add(FinishedModuleReplay.decode(Json.render(item)));
      }
      ModuleCodeWriter.ModuleSpec spec = new ModuleCodeWriter.ModuleSpec(
          ((String) root.get("owner")).replace('/', '.'), methods,
          methods.stream().map(FinishedModuleReplay.FinishedMethod::binding).toList(),
          caseIds(root.get("imports")), caseIds(root.get("statics")),
          caseIds(root.get("data_bindings")), (Integer) root.get("entry_label"), (String) root.get("module"));
      check("actual args has twelve entry/resume methods", methods.size() == 12);
      check("actual args owns six REF case return points", methods.stream().filter(
          m -> m.infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT).count() == 6);
      byte[] bytes = ModuleCodeWriter.buildCollection(spec);
      ClassModel model = ClassFile.of().parse(bytes);
      var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
          ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
              model.superclass().orElseThrow().asSymbol()))
              .orElse(ClassHierarchyResolver.defaultResolver())));
      var errors = verifier.verify(model);
      if (!errors.isEmpty()) {
        System.out.println("  REF case class verification: " + errors);
      }
      check("actual REF case class verifies", errors.isEmpty());
      checkCollectionDispatch(codeOf(findMethod(model, "run")), "hs/main/Main", spec);
      List<String> tokens = initTokens(bytes);
      for (var method : methods) {
        check("REF case exact Info factory operands " + method.name(),
            containsWindow(tokens, expectedFill(method.infos().get(0),
                expectedRuntimeName(method))));
      }
      Class<?> generated = defineGenerated(bytes);
      Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
          .newInstance(new Info[spec.imports().size()], new Object[spec.statics().size()], new Info[0]);
      var infoLookup = generated.getMethod("info", int.class);
      for (var method : methods) {
        var expected = method.infos().get(0);
        Info actual = (Info) infoLookup.invoke(instance, expected.index());
        check("runtime Info preserves formal/result distinction " + method.name(),
            actual.formalArity == expected.formalArity()
                && actual.wordArgs == expected.incomingW() && actual.refArgs == expected.incomingR()
                && actual.wordSlots == expected.savedW() && actual.refSlots == expected.savedR());
      }
      // The full envelope consumer keeps exactly one manifest entry per
      // source binding while the mechanical writer owns all resume methods.
      Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(List.of(envelope));
      check("actual args terminal consumer retains emitted class", entries.containsKey("hs/main/Main.class"));
      check("consumer class equals checked collection class", java.util.Arrays.equals(bytes, entries.get("hs/main/Main.class")));
      List<FinishedModuleReplay.FinishedMethod> missing = new ArrayList<>(methods);
      missing.remove(3);
      expectRefused("REF case missing resume refuses", () -> ModuleCodeWriter.buildCollection(caseMethods(spec, missing)));
      List<FinishedModuleReplay.FinishedMethod> extra = new ArrayList<>(methods);
      extra.add(3, methods.get(3));
      expectRefused("REF case extra resume refuses", () -> ModuleCodeWriter.buildCollection(caseMethods(spec, extra)));
      expectRefused("REF case foreign resume kind refuses", () -> ModuleCodeWriter.buildCollection(
          withKind(spec, 2, FinishedModuleReplay.InfoKind.THUNK)));
      expectRefused("REF case second FUNCTION refuses", () -> ModuleCodeWriter.buildCollection(
          withKind(spec, 2, FinishedModuleReplay.InfoKind.FUNCTION)));
      expectRefused("REF case word result mixture refuses", () -> ModuleCodeWriter.buildCollection(withCounts(spec, 1, 1, 1, 0)));
      expectRefused("REF case zero-result pair cannot become word profile", () -> ModuleCodeWriter.buildCollection(withCounts(spec, 8, 0, 1, 0)));
      expectRefused("REF case duplicate label refuses", () -> ModuleCodeWriter.buildCollection(withIndex(spec, 2, 1)));
      expectRefused("REF case saved word refuses", () -> ModuleCodeWriter.buildCollection(withSaved(spec, 1, 1, 0)));
      expectRefused("REF case saved REF overflow refuses", () -> ModuleCodeWriter.buildCollection(withSaved(spec, 2, 0, 2)));
      expectRefused("REF case zero-result saved REF refuses", () -> ModuleCodeWriter.buildCollection(withSaved(spec, 8, 0, 1)));
      expectRefused("REF case resume formal differs from physical result refuses", () -> ModuleCodeWriter.buildCollection(withFormal(spec, 1, 0)));
      expectRefused("REF case capture width refuses", () -> ModuleCodeWriter.buildCollection(withCapture(spec, 1, true)));
      expectRefused("REF case empty entry formal refuses", () -> ModuleCodeWriter.buildCollection(withFormal(spec, 0, 0)));
      expectRefused("REF case two VOID entry formal refuses", () -> ModuleCodeWriter.buildCollection(withCounts(spec, 0, 2, 0, 0)));
      // Inject a foreign binding's explicit frame edge. Complete native
      // source replay also rejects this mutation; no AST interpretation here.
      var tail = methods.get(9);
      List<FinishedModuleReplay.Op> foreignCode = new ArrayList<>(tail.code());
      foreignCode.addAll(1, List.of(new FinishedModuleReplay.LoadOp("aload", 1),
          new FinishedModuleReplay.LoadOp("aload", 0),
          new FinishedModuleReplay.FieldOp("getfield", tail.owner(), "infos", "[Lghcjvm/rts/Info;"),
          new FinishedModuleReplay.LdcIntOp(1), new FinishedModuleReplay.ArrayOp("aaload"),
          new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V")));
      List<FinishedModuleReplay.FinishedMethod> foreign = new ArrayList<>(methods);
      foreign.set(9, new FinishedModuleReplay.FinishedMethod(tail.binding(), tail.owner(), tail.name(),
          tail.descriptor(), tail.docHash(), tail.srcHash(), tail.maxLocals(), tail.infos(), foreignCode));
      expectRefused("REF case foreign frame owner refuses", () -> ModuleCodeWriter.buildCollection(caseMethods(spec, foreign)));
    } catch (java.io.IOException | ReflectiveOperationException | LinkageError failure) {
      throw new AssertionError("actual native REF case consumer failed", failure);
    }
  }

  private static ModuleCodeWriter.ModuleSpec caseMethods(ModuleCodeWriter.ModuleSpec spec,
      List<FinishedModuleReplay.FinishedMethod> methods) {
    return new ModuleCodeWriter.ModuleSpec(spec.ownerBinaryName(), methods,
        methods.stream().map(FinishedModuleReplay.FinishedMethod::binding).toList(),
        spec.imports(), spec.statics(), spec.dataBindings(), spec.entryLabel(), spec.ownerModule());
  }

  private static List<FinishedModuleReplay.Binding> caseIds(Object value) {
    List<FinishedModuleReplay.Binding> result = new ArrayList<>();
    for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(value, "identities")) {
      var id = ModuleEnvelopeMain.EnvelopeJson.obj(item, "identity");
      result.add(new FinishedModuleReplay.Binding((String) id.get("entity"), (String) id.get("unit"),
          (String) id.get("module"), (String) id.get("name"), (String) id.get("ns"),
          (Integer) id.get("ord"), (String) id.get("parent")));
    }
    return List.copyOf(result);
  }

  /** Actual native scheduling envelope; no hand-authored method substitutes. */
  private static void nativeSchedulingEnvelopeChecks(Path envelopePath) {
    try {
      byte[] envelope = Files.readAllBytes(envelopePath);
      var root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(new String(envelope, StandardCharsets.UTF_8)), "envelope");
      check("scheduling fixture original document hash", root.get("doc_sha256").equals(
          "d2fb105264434ef3252d049b61977eda4969f9e4a79c626db1d242ec909ebbce"));
      check("scheduling fixture original source hash", root.get("source_sha256").equals(
          "d999d42779ced194011265eeb89af07b65811714e78fb9bd8f0f28af0755e7a1"));
      List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
      for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(root.get("methods"), "methods")) {
        String text = ModuleEnvelopeMain.renderMethodJson(
            ModuleEnvelopeMain.EnvelopeJson.obj(item, "envelope.methods[]"));
        methods.add(FinishedModuleReplay.decode(text));
      }
      check("actual scheduling envelope has thirty-one physical methods", methods.size() == 31);
      List<FinishedModuleReplay.SpineMethodScope> scopes =
          FinishedModuleReplay.parseSpineScopes(root.get("spine_scopes"));
      check("actual scheduling envelope carries seventeen spine scopes", scopes.size() == 17);
      check("child1 groups six physical methods", methods.stream().filter(
          m -> m.binding().name().equals("child1")).count() == 6);
      check("main1 groups seventeen physical methods", methods.stream().filter(
          m -> m.binding().name().equals("main1")).count() == 17);
      ModuleCodeWriter.ModuleSpec spec = schedulingSpec(root, methods, scopes);
      byte[] bytes = ModuleCodeWriter.buildCollection(spec);
      ClassModel model = ClassFile.of().parse(bytes);
      var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
          ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
              model.superclass().orElseThrow().asSymbol()))
              .orElse(ClassHierarchyResolver.defaultResolver())));
      var errors = verifier.verify(model);
      if (!errors.isEmpty()) {
        System.out.println("  scheduling class verification: " + errors);
      }
      check("actual scheduling class verifies", errors.isEmpty());
      checkCollectionDispatch(codeOf(findMethod(model, "run")), "hs/main/Main", spec);
      java.util.Set<Integer> publicEntries = schedulingPublicEntryLabels(root);
      check("actual scheduling manifest declares ten public entry labels",
          publicEntries.equals(java.util.Set.of(0, 1, 7, 8, 9, 10, 11, 28, 29, 30)));
      List<String> tokens = initTokens(bytes);
      for (var method : methods) {
        check("scheduling exact Info factory operands " + method.name(),
            containsWindow(tokens, expectedFill(method.infos().get(0),
                expectedSchedulingRuntimeName(method, publicEntries))));
      }
      Class<?> generated = defineGenerated(bytes);
      Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
          .newInstance(new Info[spec.imports().size()], new Object[spec.statics().size()], new Info[0]);
      var infoLookup = generated.getMethod("info", int.class);
      for (var method : methods) {
        var expected = method.infos().get(0);
        Info actual = (Info) infoLookup.invoke(instance, expected.index());
        check("runtime Info preserves formal/result distinction " + method.name(),
            actual.formalArity == expected.formalArity()
                && actual.wordArgs == expected.incomingW() && actual.refArgs == expected.incomingR()
                && actual.wordSlots == expected.savedW() && actual.refSlots == expected.savedR());
      }
      // Focused refusals: the admitted sat-capture reads fail closed on
      // writes, wrong descriptors, and unknown Pap siblings.
      expectRefused("scheduling Info.name write refuses",
          () -> ModuleCodeWriter.buildCollection(
              schedulingMethods(spec, withFieldPut(methods, "b14",
                  new FinishedModuleReplay.FieldOp("getfield",
                      "ghcjvm.rts.Info", "name", "Ljava/lang/String;"),
                  new FinishedModuleReplay.FieldOp("putfield",
                      "ghcjvm.rts.Info", "name", "Ljava/lang/String;")))));
      expectRefused("scheduling Pap.descriptor wrong descriptor refuses",
          () -> ModuleCodeWriter.buildCollection(
              schedulingMethods(spec, withInvokeDescriptor(methods, "b14",
                  "ghcjvm.rts.Pap", "descriptor",
                  "(Ljava/lang/String;)Lghcjvm/rts/Info;",
                  "descriptor", "(Ljava/lang/String;)V"))));
      expectRefused("scheduling unknown Pap static refuses",
          () -> ModuleCodeWriter.buildCollection(
              schedulingMethods(spec, withInvokeDescriptor(methods, "b14",
                  "ghcjvm.rts.Pap", "descriptor",
                  "(Ljava/lang/String;)Lghcjvm/rts/Info;",
                  "describe", "(Ljava/lang/String;)Lghcjvm/rts/Info;"))));
      // A scheduling resume with its scope removed cannot join: the group
      // loses coverage and refuses instead of hiding the method.
      FinishedModuleReplay.FinishedMethod b3 =
          methods.stream().filter(m -> m.name().equals("b3")).findFirst().orElseThrow();
      String b3Entry = FinishedModuleReplay.infoDescriptor(b3.infos().get(0));
      List<FinishedModuleReplay.SpineMethodScope> missing = scopes.stream()
          .filter(s -> !s.entryInfo().equals(b3Entry)).toList();
      check("dropping one scope removes exactly one entry", missing.size() == scopes.size() - 1);
      expectRefusedContaining("scheduling missing scope refuses",
          () -> ModuleCodeWriter.buildCollection(schedulingSpec(root, methods, missing)),
          "scheduling labels are not one ordered group");
      // An unused scope (declared owner with no physical method) refuses at
      // the module-collection join, before any group classification.
      FinishedModuleReplay.Binding absent = new FinishedModuleReplay.Binding(
          "binding", "main", "Main", "absent", "v", null, null);
      FinishedModuleReplay.SpineMethodScope unusedOwner =
          FinishedModuleReplay.SpineMethodScope.of(absent, methods.get(0).infos().get(0),
              List.of(), java.util.Set.of(), List.of());
      List<FinishedModuleReplay.SpineMethodScope> padded = new ArrayList<>(scopes);
      padded.add(unusedOwner);
      expectRefusedContaining("scheduling unused owner scope refuses",
          () -> ModuleCodeWriter.buildCollection(schedulingSpec(root, methods, padded)),
          "scheduling scope has no physical method");
      // A duplicated scope refuses at the scope seam, before grouping.
      List<Object> doubledRows = new ArrayList<>(
          ModuleEnvelopeMain.EnvelopeJson.arr(root.get("spine_scopes"), "envelope.spine_scopes"));
      doubledRows.add(doubledRows.get(0));
      expectRefusedContaining("scheduling duplicate scope refuses",
          () -> FinishedModuleReplay.parseSpineScopes(doubledRows),
          "duplicate scheduling spine scope");
      // A foreign-owner continuation edge (child1 resume retargeted at a
      // main1 label) breaks the complete owned label set and refuses.
      expectRefusedContaining("scheduling foreign frame owner refuses",
          () -> ModuleCodeWriter.buildCollection(
              schedulingMethods(spec, withRetargetedPush(methods, "b2", 3, 12))),
          "not the complete owned label set");
    } catch (java.io.IOException | ReflectiveOperationException | LinkageError failure) {
      throw new AssertionError("actual native scheduling consumer failed", failure);
    }
  }

  /**
   * Public entry labels from the source manifest: only {@code function} and
   * {@code caf} bindings carry executable collection entries, so only their
   * labels take {@code module.name[#ord]}; every other method (private sat
   * actions, trampolines, resumes) keeps its recorded name. Never inferred
   * from method names or numeric suffixes.
   */
  private static java.util.Set<Integer> schedulingPublicEntryLabels(Map<String, Object> root) {
    java.util.Set<Integer> labels = new java.util.HashSet<>();
    var manifest = ModuleEnvelopeMain.EnvelopeJson.obj(root.get("manifest"), "envelope.manifest");
    for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(
        manifest.get("bindings"), "envelope.manifest.bindings")) {
      var row = ModuleEnvelopeMain.EnvelopeJson.obj(item, "envelope.manifest.bindings[]");
      Object kind = row.get("kind");
      if ("function".equals(kind) || "caf".equals(kind)) {
        Object label = row.get("label");
        if (label instanceof Number n) {
          labels.add(n.intValue());
        }
      }
    }
    return java.util.Set.copyOf(labels);
  }

  /** Scheduling entry naming: manifest-declared public entries use the
   * public runtime name, every other info keeps its recorded name. */
  private static String expectedSchedulingRuntimeName(FinishedModuleReplay.FinishedMethod method,
      java.util.Set<Integer> publicLabels) {
    if (publicLabels.contains(method.infos().get(0).index())) {
      return runtimeInfoName(method.binding(), method.infos().get(0));
    }
    return method.infos().get(0).name();
  }

  private static ModuleCodeWriter.ModuleSpec schedulingSpec(
      Map<String, Object> root, List<FinishedModuleReplay.FinishedMethod> methods,
      List<FinishedModuleReplay.SpineMethodScope> scopes) {
    return new ModuleCodeWriter.ModuleSpec(
        ((String) root.get("owner")).replace('/', '.'), methods,
        methods.stream().map(FinishedModuleReplay.FinishedMethod::binding).toList(),
        schedulingIds(root.get("imports"), "envelope.imports"),
        schedulingIds(root.get("statics"), "envelope.statics"),
        schedulingIds(root.get("data_bindings"), "envelope.data_bindings"),
        ((Number) root.get("entry_label")).intValue(), (String) root.get("module"),
        List.of(), List.of(), List.of(), List.of(), List.of(), List.of(), List.of(), scopes, List.of(),
        List.of());
  }

  private static List<FinishedModuleReplay.Binding> schedulingIds(Object value, String where) {
    List<FinishedModuleReplay.Binding> result = new ArrayList<>();
    for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(value, where)) {
      var id = ModuleEnvelopeMain.EnvelopeJson.obj(item, where);
      result.add(new FinishedModuleReplay.Binding(
          ModuleEnvelopeMain.EnvelopeJson.str(id.get("entity"), where + ".entity"),
          ModuleEnvelopeMain.EnvelopeJson.str(id.get("unit"), where + ".unit"),
          ModuleEnvelopeMain.EnvelopeJson.str(id.get("module"), where + ".module"),
          ModuleEnvelopeMain.EnvelopeJson.str(id.get("name"), where + ".name"),
          ModuleEnvelopeMain.EnvelopeJson.str(id.get("ns"), where + ".ns"),
          (Integer) id.get("ord"), (String) id.get("parent")));
    }
    return List.copyOf(result);
  }

  private static ModuleCodeWriter.ModuleSpec schedulingMethods(
      ModuleCodeWriter.ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    return new ModuleCodeWriter.ModuleSpec(spec.ownerBinaryName(), methods,
        methods.stream().map(FinishedModuleReplay.FinishedMethod::binding).toList(),
        spec.imports(), spec.statics(), spec.dataBindings(), spec.entryLabel(), spec.ownerModule(),
        spec.constructorBindings(), spec.privateInfos(), spec.lexicalInfos(),
        spec.bodyLiterals(), spec.constructorLayouts(), spec.algebraicInfos(),
        spec.localFunctionInfos(), spec.spineScopes(), spec.capturedThunkInfos(),
        spec.mainGroupInfos());
  }

  private static List<FinishedModuleReplay.FinishedMethod> withFieldPut(
      List<FinishedModuleReplay.FinishedMethod> methods, String name,
      FinishedModuleReplay.Op want, FinishedModuleReplay.Op replacement) {
    List<FinishedModuleReplay.FinishedMethod> out = new ArrayList<>(methods);
    for (int n = 0; n < out.size(); n++) {
      if (!out.get(n).name().equals(name)) {
        continue;
      }
      List<FinishedModuleReplay.Op> code = new ArrayList<>(out.get(n).code());
      boolean changed = false;
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i).equals(want)) {
          code.set(i, replacement);
          changed = true;
        }
      }
      if (!changed) {
        throw new AssertionError("field probe target missing in " + name);
      }
      var base = out.get(n);
      out.set(n, new FinishedModuleReplay.FinishedMethod(base.binding(), base.owner(), base.name(),
          base.descriptor(), base.docHash(), base.srcHash(), base.maxLocals(), base.infos(), code));
    }
    return out;
  }

  private static List<FinishedModuleReplay.FinishedMethod> withInvokeDescriptor(
      List<FinishedModuleReplay.FinishedMethod> methods, String name,
      String invokeOwner, String invokeName, String fromDescriptor,
      String toName, String toDescriptor) {
    List<FinishedModuleReplay.FinishedMethod> out = new ArrayList<>(methods);
    for (int n = 0; n < out.size(); n++) {
      if (!out.get(n).name().equals(name)) {
        continue;
      }
      List<FinishedModuleReplay.Op> code = new ArrayList<>(out.get(n).code());
      boolean changed = false;
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
            && call.owner().equals(invokeOwner) && call.name().equals(invokeName)
            && call.descriptor().equals(fromDescriptor)) {
          code.set(i, new FinishedModuleReplay.InvokeOp(call.op(), call.owner(),
              toName, toDescriptor));
          changed = true;
        }
      }
      if (!changed) {
        throw new AssertionError("invoke probe target missing in " + name);
      }
      var base = out.get(n);
      out.set(n, new FinishedModuleReplay.FinishedMethod(base.binding(), base.owner(), base.name(),
          base.descriptor(), base.docHash(), base.srcHash(), base.maxLocals(), base.infos(), code));
    }
    return out;
  }

  private static List<FinishedModuleReplay.FinishedMethod> withRetargetedPush(
      List<FinishedModuleReplay.FinishedMethod> methods, String name, int fromLabel, int toLabel) {
    List<FinishedModuleReplay.FinishedMethod> out = new ArrayList<>(methods);
    for (int n = 0; n < out.size(); n++) {
      if (!out.get(n).name().equals(name)) {
        continue;
      }
      List<FinishedModuleReplay.Op> code = new ArrayList<>(out.get(n).code());
      boolean changed = false;
      for (int i = 0; i + 2 < code.size(); i++) {
        if (code.get(i) instanceof FinishedModuleReplay.LdcIntOp ldc && ldc.value() == fromLabel
            && code.get(i + 1).equals(new FinishedModuleReplay.ArrayOp("aaload"))
            && code.get(i + 2) instanceof FinishedModuleReplay.InvokeOp push
            && push.owner().equals("ghcjvm.rts.Fiber") && push.name().equals("pushInfo")) {
          code.set(i, new FinishedModuleReplay.LdcIntOp(toLabel));
          changed = true;
        }
      }
      if (!changed) {
        throw new AssertionError("push probe target missing in " + name);
      }
      var base = out.get(n);
      out.set(n, new FinishedModuleReplay.FinishedMethod(base.binding(), base.owner(), base.name(),
          base.descriptor(), base.docHash(), base.srcHash(), base.maxLocals(), base.infos(), code));
    }
    return out;
  }


  /**
   * Focused sat-group coverage for the writer side in the existing
   * synthetic-spec style: a coordinated two-method group over the
   * hello vectors (b1 entry plus b2 as the refs-only
   * {@code main1_sat} sat action) proves sat positions join the
   * non-public positions (the sat fill keeps the recorded
   * {@code <owner>_sat} runtime Info name while the entry fill keeps
   * the canonical public name, both in the emitted fills and through
   * the generated {@code info} lookup), and unknown, duplicated,
   * unlisted, or table-shadowed group rows refuse instead of slipping
   * through (the admittedMainGroups size gate).
   */
  private static void satGroupWriterChecks(ModuleCodeWriter.ModuleSpec hello)
      throws ReflectiveOperationException {
    FinishedModuleReplay.Binding owner = hello.methodBindings().get(1);
    MainGroupInfoContext group = new MainGroupInfoContext(owner, List.of(1, 2), List.of(2));
    ModuleCodeWriter.ModuleSpec sat = withMainGroupInfos(
        withInfoName(withCounts(withSharedBinding(hello, 2, 1), 2, 1, 0, 1),
            2, owner.name() + "_sat"),
        List.of(group));
    byte[] bytes;
    try {
      bytes = ModuleCodeWriter.buildCollection(sat);
      check("sat-group spec builds its entry plus sat action", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("sat-group spec builds its entry plus sat action", false);
      System.out.println("  refused: " + e.getMessage());
      return;
    }
    ClassModel model = ClassFile.of().parse(bytes);
    var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
            model.superclass().orElseThrow().asSymbol()))
            .orElse(ClassHierarchyResolver.defaultResolver())));
    var errors = verifier.verify(model);
    if (!errors.isEmpty()) {
      System.out.println("  sat-group class verification: " + errors);
    }
    check("sat-group class verifies", errors.isEmpty());
    checkCollectionDispatch(codeOf(findMethod(model, "run")), "hs/main/Main", sat);
    List<String> tokens = initTokens(bytes);
    FinishedModuleReplay.MethodInfo entry = sat.methods().get(1).infos().get(0);
    FinishedModuleReplay.MethodInfo action = sat.methods().get(2).infos().get(0);
    check("sat-group entry fill keeps the canonical public runtime name",
        containsWindow(tokens, expectedFill(entry, runtimeInfoName(owner, entry))));
    check("sat-group sat fill keeps the recorded <owner>_sat runtime name",
        containsWindow(tokens, expectedFill(action, owner.name() + "_sat")));
    try {
      Class<?> generated = defineGenerated(bytes);
      Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
          .newInstance(new Info[sat.imports().size()], new Object[sat.statics().size()],
              new Info[0]);
      var infoLookup = generated.getMethod("info", int.class);
      Info entryInfo = (Info) infoLookup.invoke(instance, 1);
      Info satInfo = (Info) infoLookup.invoke(instance, 2);
      check("sat-group runtime entry Info keeps the canonical public name",
          "Main.main1".equals(entryInfo.name));
      check("sat-group runtime sat Info keeps the recorded <owner>_sat name",
          (owner.name() + "_sat").equals(satInfo.name));
      check("sat-group runtime sat Info preserves the refs-only formal geometry",
          satInfo.formalArity == 1 && satInfo.wordArgs == 0 && satInfo.refArgs == 1
              && satInfo.wordSlots == 0 && satInfo.refSlots == 0);
    } catch (ReflectiveOperationException | LinkageError e) {
      check("sat-group runtime Info names resolve", false);
      System.out.println("  reflective failure: " + e);
    }
    expectRefused("sat-group refuses sat formal outside 1|2",
        () -> ModuleCodeWriter.buildCollection(withMainGroupInfos(
            withInfoName(withCounts(withSharedBinding(hello, 2, 1), 2, 3, 0, 1),
                2, owner.name() + "_sat"),
            List.of(group))));
    expectRefused("sat-group refuses sat incoming words",
        () -> ModuleCodeWriter.buildCollection(withMainGroupInfos(
            withInfoName(withCounts(withSharedBinding(hello, 2, 1), 2, 1, 1, 1),
                2, owner.name() + "_sat"),
            List.of(group))));
    expectRefused("sat-group refuses sat name without the _sat suffix",
        () -> ModuleCodeWriter.buildCollection(withMainGroupInfos(
            withInfoName(withCounts(withSharedBinding(hello, 2, 1), 2, 1, 0, 1),
                2, owner.name()),
            List.of(group))));
    // An unlisted public same-binding method breaks the admitted
    // group shape: the owner no longer resolves to exactly the listed
    // positions, so the group is refused instead of silently admitted.
    ModuleCodeWriter.ModuleSpec extra = withMainGroupInfos(
        withInfoName(withCounts(
            withSharedBinding(withSharedBinding(hello, 2, 1), 3, 1), 2, 1, 0, 1),
            2, owner.name() + "_sat"),
        List.of(group));
    expectRefusedContaining("sat-group unlisted same-binding method refuses",
        () -> ModuleCodeWriter.buildCollection(extra),
        "roles are not entry FUNCTION plus resume RETURN_POINT");
    expectRefused("sat-group duplicate group owner refuses",
        () -> ModuleCodeWriter.buildCollection(withMainGroupInfos(sat, List.of(group, group))));
    MainGroupInfoContext unknown =
        new MainGroupInfoContext(id("main", "Main", "absent"), List.of(9), List.of());
    expectRefused("sat-group unknown group owner refuses",
        () -> ModuleCodeWriter.buildCollection(withMainGroupInfos(sat, List.of(group, unknown))));
    expectRefusedContaining("sat-group table-shadowed group row refuses",
        () -> ModuleCodeWriter.buildCollection(
            withTableBinding(sat, 2, id("main", "Main", "shadowed"))),
        "collection method binding disagrees at position 2");
  }

  private static void privateInfoContextChecks() {
    var owner = id("main", "Main", "main_sat");
    var local = new PrivateInfoContext.LocalKey("binding", "v", "main_sat#1", 1, null);
    var path = new ArrayList<>(List.of(1, 0, 1));
    var context = new PrivateInfoContext(owner, local, path, 2, 2);
    path.set(0, 0);
    check("private-info context copies its lexical path",
        context.path().equals(List.of(1, 0, 1)));
    check("private-info context retains owner binding without synthesizing a local binding",
        context.owner().equals(owner) && context.label() == 2 && context.infoIndex() == 2);
    expectRefused("private-info context rejects path component outside binary source path",
        () -> new PrivateInfoContext(owner, local, List.of(2), 2, 2));
    expectRefused("private-info context rejects mismatched label and info index",
        () -> new PrivateInfoContext(owner, local, List.of(1), 2, 3));
    expectRefused("private-info context rejects non-value local identity",
        () -> new PrivateInfoContext(owner,
            new PrivateInfoContext.LocalKey("constructor", "d", "main_sat#1", 1, null),
            List.of(1), 1, 1));
    // An empty path is valid when the local closure is the owner's RHS.
    check("private-info context admits owner-RHS empty path",
        new PrivateInfoContext(owner, local, List.of(), 1, 1).path().isEmpty());
  }

  /**
   * Run only under the caller's admitted bounded native/JVM test
   * controller.
   */
  public static void main(String[] args) throws ReflectiveOperationException {
    if (args.length == 1 && args[0].equals("--private-info-context-only")) {
      privateInfoContextChecks();
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " private-info context checks failed");
      }
      System.out.println("ModuleCodeWriterCheck: " + checks + " private-info context checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--native-ref-case-envelope")) {
      nativeRefCaseChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native REF case writer checks failed");
      }
      System.out.println("ModuleCodeWriterCheck: " + checks + " native REF case checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--native-cons-envelope")) {
      nativeConsEnvelopeChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native cons envelope checks failed");
      }
      System.out.println("ModuleCodeWriterCheck: " + checks + " native cons envelope checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--native-double-envelope")) {
      nativeDoubleEnvelopeChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native Double CAF checks failed");
      }
      System.out.println("ModuleCodeWriterCheck: " + checks + " native Double CAF checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--native-double-word-result-envelope")) {
      nativeWordResultEnvelopeChecks(Path.of(args[1]), true);
      if (failures != 0) throw new AssertionError(failures + " Double word-result checks failed");
      System.out.println("ModuleCodeWriterCheck: " + checks + " native Double word-result checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--native-word-result-envelope")) {
      nativeWordResultEnvelopeChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks
            + " native word-result CAF checks failed");
      }
      System.out.println("ModuleCodeWriterCheck: " + checks
          + " native word-result CAF checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--native-float-store-envelope")) {
      nativeFloatStoreEnvelopeChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native Float store checks failed");
      }
      System.out.println("ModuleCodeWriterCheck: " + checks + " native Float store checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--native-scheduling-envelope")) {
      nativeSchedulingEnvelopeChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native scheduling envelope checks failed");
      }
      System.out.println("ModuleCodeWriterCheck: " + checks + " native scheduling envelope checks passed");
      return;
    }
    Path dir = Path.of(args.length > 0 && !args[0].startsWith("--")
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
    constructorContextChecks(spec);
    if (args.length == 1 && args[0].equals("--cons-context-only")) {
      constructorReadWindowChecks(spec);
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " cons context checks failed");
      }
      System.out.println("ModuleCodeWriterCheck: " + checks + " cons context checks passed");
      return;
    }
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
      structureChecks(model, spec);
      discriminationPins(model, spec);
    }
    canonicalKeyChecks(spec);
    fidelityMutants(spec);
    refusalRows(spec);
    collectionChecks(spec);
    satGroupWriterChecks(spec);
    explicitCafOwnerChecks(spec);
    if (failures != 0) {
      throw new AssertionError(
          failures + " of " + checks + " module writer checks failed");
    }
    System.out.println("ModuleCodeWriterCheck: " + checks + " checks passed");
  }
}
