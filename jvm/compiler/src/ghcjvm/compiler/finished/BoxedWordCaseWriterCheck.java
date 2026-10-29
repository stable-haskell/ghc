// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Json;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;

/** Focused synthetic carrier checks for the closed boxed-W1 CAF case profile. */
public final class BoxedWordCaseWriterCheck {
  private static final String OWNER = "hs/boxed/Main";
  private static final String FIBER = "ghcjvm.rts.Fiber";
  private static final String INFO_DESC = "(Lghcjvm/rts/Info;)V";
  private static final String DOC = sha256("synthetic-doc");
  private static final String SRC = sha256("synthetic-source-shaped-carrier");
  private static int checks;
  private static int failures;

  private BoxedWordCaseWriterCheck() {}

  private static String sha256(String input) {
    try {
      return HexFormat.of().formatHex(
          MessageDigest.getInstance("SHA-256").digest(input.getBytes(StandardCharsets.UTF_8)));
    } catch (java.security.NoSuchAlgorithmException impossible) {
      throw new AssertionError(impossible);
    }
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) failures++;
    System.out.println((ok ? "PASS " : "FAIL ") + name);
  }

  private static void refuses(String name, ModuleCodeWriter.ModuleSpec spec) {
    try {
      ModuleCodeWriter.buildCollection(spec);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      check(name, true);
      return;
    } catch (RuntimeException unexpected) {
      System.out.println("  unexpected refusal type: " + unexpected);
    }
    check(name, false);
  }

  private static FinishedModuleReplay.Binding binding() {
    return new FinishedModuleReplay.Binding("binding", "boxed", "Main", "boxedInt", "v", null, null);
  }

  private static FinishedModuleReplay.MethodInfo info(
      int index, FinishedModuleReplay.InfoKind kind, int formal, int incomingW,
      int incomingR, int savedW, int savedR) {
    return new FinishedModuleReplay.MethodInfo(
        index, kind, "boxed-case-" + index, formal, incomingW, incomingR,
        savedW, savedR, false);
  }

  private static FinishedModuleReplay.LoadOp load(String op, int slot) {
    return new FinishedModuleReplay.LoadOp(op, slot);
  }

  private static FinishedModuleReplay.InvokeOp call(String owner, String name, String descriptor) {
    return new FinishedModuleReplay.InvokeOp("invokevirtual", owner, name, descriptor);
  }

  private static List<FinishedModuleReplay.Op> reservePrefix(int words, int refs, String label) {
    return List.of(load("aload", 1), new FinishedModuleReplay.LdcIntOp(words),
        new FinishedModuleReplay.LdcIntOp(refs),
        call(FIBER, "reserveCurrentSegment", "(II)Z"),
        new FinishedModuleReplay.IfNeOp(label), load("aload", 1),
        call(FIBER, "reserveFailed", "()I"), new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp(label));
  }

  private static List<FinishedModuleReplay.Op> ownedInfoPush(int label) {
    return List.of(load("aload", 1), load("aload", 0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.LdcIntOp(label), new FinishedModuleReplay.ArrayOp("aaload"),
        call(FIBER, "pushInfo", INFO_DESC));
  }

  private static List<FinishedModuleReplay.Op> w1Read(int binderSlot, int wordSlot, int bankIndex) {
    return List.of(load("aload", 1),
        new FinishedModuleReplay.FieldOp("getfield", FIBER, "r", "[Ljava/lang/Object;"),
        new FinishedModuleReplay.LdcIntOp(bankIndex), new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.StoreOp("astore", binderSlot),
        load("aload", 1),
        new FinishedModuleReplay.FieldOp("getfield", FIBER, "r", "[Ljava/lang/Object;"),
        new FinishedModuleReplay.LdcIntOp(bankIndex), new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1"),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Con$W1", "w0", "J"),
        new FinishedModuleReplay.StoreOp("lstore", wordSlot));
  }

  private static FinishedModuleReplay.FinishedMethod method(
      FinishedModuleReplay.Binding id, int index, FinishedModuleReplay.InfoKind kind,
      int formal, int incomingW, int incomingR, int savedW, int savedR,
      List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(id, OWNER, "b" + index,
        "(Lghcjvm/rts/Fiber;)I", DOC, SRC, 8,
        List.of(info(index, kind, formal, incomingW, incomingR, savedW, savedR)), code);
  }

  private static ModuleCodeWriter.ModuleSpec validSpec() {
    FinishedModuleReplay.Binding id = binding();
    List<FinishedModuleReplay.Op> entry = new ArrayList<>(reservePrefix(0, 1, "entry_reserved"));
    entry.addAll(ownedInfoPush(1));
    entry.add(new FinishedModuleReplay.LdcIntOp(1));
    entry.add(new FinishedModuleReplay.IReturnOp());

    List<FinishedModuleReplay.Op> first = new ArrayList<>(reservePrefix(1, 1, "first_reserved"));
    first.addAll(List.of(load("aload", 1), call(FIBER, "popR", "()Ljava/lang/Object;"),
        new FinishedModuleReplay.PopOp()));
    first.addAll(w1Read(2, 4, 0));
    first.addAll(List.of(load("aload", 1), load("lload", 4),
        call(FIBER, "pushW", "(J)V")));
    first.addAll(ownedInfoPush(2));
    first.add(new FinishedModuleReplay.LdcIntOp(1));
    first.add(new FinishedModuleReplay.IReturnOp());

    List<FinishedModuleReplay.Op> second = new ArrayList<>(reservePrefix(1, 1, "second_reserved"));
    second.addAll(List.of(load("aload", 1), call(FIBER, "popR", "()Ljava/lang/Object;"),
        new FinishedModuleReplay.PopOp(), load("aload", 1),
        call(FIBER, "popW", "()J"), new FinishedModuleReplay.StoreOp("lstore", 2),
        load("aload", 1),
        new FinishedModuleReplay.FieldOp("getfield", FIBER, "w", "[J"),
        new FinishedModuleReplay.LdcIntOp(0), load("lload", 2),
        new FinishedModuleReplay.ArrayOp("lastore")));
    second.addAll(w1Read(4, 6, 0));
    second.addAll(List.of(load("aload", 1), load("lload", 6), call(FIBER, "pushW", "(J)V"),
        load("aload", 1), new FinishedModuleReplay.InvokeOp(
            "invokestatic", "ghcjvm.rts.ApplyFrame", "word", "()Lghcjvm/rts/Info;"),
        call(FIBER, "pushInfo", INFO_DESC), new FinishedModuleReplay.LdcIntOp(1),
        new FinishedModuleReplay.IReturnOp()));

    List<FinishedModuleReplay.FinishedMethod> methods = List.of(
        method(id, 0, FinishedModuleReplay.InfoKind.THUNK, 0, 0, 0, 0, 0, entry),
        method(id, 1, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1, 0, 0, first),
        method(id, 2, FinishedModuleReplay.InfoKind.RETURN_POINT, 1, 0, 1, 1, 0, second));
    return new ModuleCodeWriter.ModuleSpec(
        "hs.boxed.Main", methods, methods.stream().map(FinishedModuleReplay.FinishedMethod::binding).toList(),
        List.of(), List.of(id), List.of(), 0, "Main");
  }

  private static ModuleCodeWriter.ModuleSpec withMethod(
      ModuleCodeWriter.ModuleSpec base, int index, FinishedModuleReplay.FinishedMethod method) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(base.methods());
    methods.set(index, method);
    return new ModuleCodeWriter.ModuleSpec(base.ownerBinaryName(), methods,
        methods.stream().map(FinishedModuleReplay.FinishedMethod::binding).toList(),
        base.imports(), base.statics(), base.dataBindings(), base.entryLabel(), base.ownerModule());
  }

  private static FinishedModuleReplay.FinishedMethod changedCode(
      FinishedModuleReplay.FinishedMethod old, List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(old.binding(), old.owner(), old.name(),
        old.descriptor(), old.docHash(), old.srcHash(), old.maxLocals(), old.infos(), code);
  }

  private static FinishedModuleReplay.FinishedMethod changedInfo(
      FinishedModuleReplay.FinishedMethod old, FinishedModuleReplay.MethodInfo info) {
    return new FinishedModuleReplay.FinishedMethod(old.binding(), old.owner(), old.name(),
        old.descriptor(), old.docHash(), old.srcHash(), old.maxLocals(), List.of(info), old.code());
  }

  private static int ownedEdgeStart(FinishedModuleReplay.FinishedMethod method, int label) {
    List<FinishedModuleReplay.Op> code = method.code();
    for (int i = 0; i + 5 < code.size(); i++) {
      if (code.get(i).equals(load("aload", 1)) && code.get(i + 1).equals(load("aload", 0))
          && code.get(i + 2) instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield") && field.owner().equals(method.owner())
          && field.name().equals("infos") && field.descriptor().equals("[Lghcjvm/rts/Info;")
          && code.get(i + 3).equals(new FinishedModuleReplay.LdcIntOp(label))
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          && code.get(i + 5) instanceof FinishedModuleReplay.InvokeOp push
          && push.op().equals("invokevirtual") && push.owner().equals(FIBER)
          && push.name().equals("pushInfo") && push.descriptor().equals(INFO_DESC)) return i;
    }
    throw new AssertionError("missing owned info edge " + label);
  }

  private static void positiveAndMutants() {
    ModuleCodeWriter.ModuleSpec spec = validSpec();
    check("synthetic source-shaped entry edge is present", ownedEdgeStart(spec.methods().get(0), 1) >= 0);
    try {
      byte[] bytes = ModuleCodeWriter.buildCollection(spec);
      ClassModel parsed = ClassFile.of().parse(bytes);
      check("synthetic boxed-W1 CAF case emits a collection", parsed.thisClass().asInternalName().equals(OWNER));
    } catch (RuntimeException refused) {
      System.out.println("  synthetic positive refused: " + refused.getMessage());
      check("synthetic boxed-W1 CAF case emits a collection", false);
      return;
    }

    FinishedModuleReplay.FinishedMethod entry = spec.methods().get(0);
    List<FinishedModuleReplay.Op> noFirstEdge = new ArrayList<>(entry.code());
    int firstEdge = ownedEdgeStart(entry, 1);
    noFirstEdge.subList(firstEdge, firstEdge + 6).clear();
    refuses("missing resume edge refuses", withMethod(spec, 0, changedCode(entry, noFirstEdge)));

    List<FinishedModuleReplay.Op> duplicateEdge = new ArrayList<>(entry.code());
    duplicateEdge.addAll(firstEdge + 6, entry.code().subList(firstEdge, firstEdge + 6));
    refuses("duplicate resume edge refuses", withMethod(spec, 0, changedCode(entry, duplicateEdge)));

    FinishedModuleReplay.FinishedMethod first = spec.methods().get(1);
    List<FinishedModuleReplay.Op> selfLoop = new ArrayList<>(first.code());
    int secondEdge = ownedEdgeStart(first, 2);
    selfLoop.set(secondEdge + 3, new FinishedModuleReplay.LdcIntOp(1));
    refuses("detached self-loop resume edge refuses", withMethod(spec, 1, changedCode(first, selfLoop)));

    FinishedModuleReplay.FinishedMethod terminal = spec.methods().get(2);
    List<FinishedModuleReplay.Op> terminalEdge = new ArrayList<>(terminal.code());
    terminalEdge.addAll(terminalEdge.size() - 2, ownedInfoPush(2));
    refuses("detached terminal resume edge refuses",
        withMethod(spec, 2, changedCode(terminal, terminalEdge)));

    List<FinishedModuleReplay.Op> detachedEdge = new ArrayList<>(entry.code());
    detachedEdge.set(firstEdge + 3, new FinishedModuleReplay.LdcIntOp(0));
    refuses("detached resume edge refuses", withMethod(spec, 0, changedCode(entry, detachedEdge)));

    refuses("boxed CAF without a static cell refuses", new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.methodBindings(), spec.imports(), List.of(),
        spec.dataBindings(), spec.entryLabel(), spec.ownerModule()));
    var foreignCell = new FinishedModuleReplay.Binding(
        "binding", "boxed", "Main", "differentCAF", "v", null, null);
    refuses("boxed CAF with a different full static identity refuses", new ModuleCodeWriter.ModuleSpec(
        spec.ownerBinaryName(), spec.methods(), spec.methodBindings(), spec.imports(), List.of(foreignCell),
        spec.dataBindings(), spec.entryLabel(), spec.ownerModule()));
    var entryInfo = spec.methods().get(0).infos().get(0);
    refuses("boxed group with a non-THUNK entry info refuses", withMethod(spec, 0,
        changedInfo(spec.methods().get(0), new FinishedModuleReplay.MethodInfo(
            entryInfo.index(), FinishedModuleReplay.InfoKind.FUNCTION, entryInfo.name(),
            entryInfo.formalArity(), entryInfo.incomingW(), entryInfo.incomingR(),
            entryInfo.savedW(), entryInfo.savedR(), entryInfo.captureWordsFullWidth()))));

    var savedInfo = spec.methods().get(2).infos().get(0);
    refuses("savedW zero with a popW refuses", withMethod(spec, 2,
        changedInfo(spec.methods().get(2), new FinishedModuleReplay.MethodInfo(
            savedInfo.index(), savedInfo.kind(), savedInfo.name(), savedInfo.formalArity(),
            savedInfo.incomingW(), savedInfo.incomingR(), 0, savedInfo.savedR(), false))));
    refuses("savedW two is outside the closed profile", withMethod(spec, 2,
        changedInfo(spec.methods().get(2), new FinishedModuleReplay.MethodInfo(
            savedInfo.index(), savedInfo.kind(), savedInfo.name(), savedInfo.formalArity(),
            savedInfo.incomingW(), savedInfo.incomingR(), 2, savedInfo.savedR(), false))));

    FinishedModuleReplay.FinishedMethod second = spec.methods().get(2);
    List<FinishedModuleReplay.Op> noRestore = new ArrayList<>(second.code());
    int popW = noRestore.indexOf(call(FIBER, "popW", "()J"));
    noRestore.subList(popW + 2, popW + 7).clear();
    refuses("saved pop without Fiber.w[0] restore refuses", withMethod(spec, 2, changedCode(second, noRestore)));

    List<FinishedModuleReplay.Op> ordinaryReserve = new ArrayList<>(second.code());
    int reserve = ordinaryReserve.indexOf(call(FIBER, "reserveCurrentSegment", "(II)Z"));
    ordinaryReserve.set(reserve, call(FIBER, "reserve", "(II)Z"));
    refuses("ordinary spilling reserve before saved pop refuses",
        withMethod(spec, 2, changedCode(second, ordinaryReserve)));

    List<FinishedModuleReplay.Op> ordinaryBeforePush = new ArrayList<>(first.code());
    int firstReserve = ordinaryBeforePush.indexOf(call(FIBER, "reserveCurrentSegment", "(II)Z"));
    ordinaryBeforePush.set(firstReserve, call(FIBER, "reserve", "(II)Z"));
    refuses("ordinary reserve before savedW0 outgoing frame refuses",
        withMethod(spec, 1, changedCode(first, ordinaryBeforePush)));

    List<FinishedModuleReplay.Op> badBranch = new ArrayList<>(second.code());
    int branch = badBranch.indexOf(new FinishedModuleReplay.IfNeOp("second_reserved"));
    badBranch.set(branch, new FinishedModuleReplay.IfNeOp("wrong_branch"));
    badBranch.add(new FinishedModuleReplay.LabelOp("wrong_branch"));
    badBranch.add(new FinishedModuleReplay.LdcIntOp(1));
    badBranch.add(new FinishedModuleReplay.IReturnOp());
    refuses("stable reserve failure branch mismatch refuses", withMethod(spec, 2, changedCode(second, badBranch)));

    List<FinishedModuleReplay.Op> wrongBank = new ArrayList<>(first.code());
    int w1Cast = wrongBank.indexOf(new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1"));
    wrongBank.set(w1Cast - 1, new FinishedModuleReplay.LdcIntOp(1));
    refuses("boxed W1 read from r1 refuses", withMethod(spec, 1, changedCode(first, wrongBank)));

    List<FinishedModuleReplay.Op> badRestoreLocal = new ArrayList<>(second.code());
    badRestoreLocal.set(popW + 5, load("lload", 4));
    refuses("saved word restore from a different local refuses",
        withMethod(spec, 2, changedCode(second, badRestoreLocal)));

    List<FinishedModuleReplay.Op> outOfRangeWord = new ArrayList<>(first.code());
    int wordLoad = outOfRangeWord.indexOf(new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1")) + 2;
    outOfRangeWord.set(wordLoad, new FinishedModuleReplay.StoreOp("lstore", 7));
    refuses("boxed W1 local outside the physical window refuses",
        withMethod(spec, 1, changedCode(first, outOfRangeWord)));
  }

  private static List<FinishedModuleReplay.Binding> identities(Object value, String label) {
    List<FinishedModuleReplay.Binding> result = new ArrayList<>();
    for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(value, label)) {
      var id = ModuleEnvelopeMain.EnvelopeJson.obj(item, "identity");
      result.add(new FinishedModuleReplay.Binding(
          (String) id.get("entity"), (String) id.get("unit"), (String) id.get("module"),
          (String) id.get("name"), (String) id.get("ns"), (Integer) id.get("ord"),
          (String) id.get("parent")));
    }
    return List.copyOf(result);
  }

  private static MethodModel method(ClassModel model, String name) {
    for (MethodModel candidate : model.methods()) {
      if (candidate.methodName().stringValue().equals(name)) return candidate;
    }
    return null;
  }

  /** Checks the preserved native envelope itself, not the synthetic carrier above. */
  private static void nativeEnvelope(Path path) {
    try {
      byte[] bytes = Files.readAllBytes(path);
      var root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(new String(bytes, StandardCharsets.UTF_8)), "envelope");
      check("native boxed-int source hash is the captured Main", root.get("source_sha256").equals(
          "424e27fd2b61ff9752305197250d797ca0f962a73f2a1ec15fc620372e02ae6c"));
      check("native boxed-int document hash is the captured Main", root.get("doc_sha256").equals(
          "cbf65c3c697799285d62d90c8cf8359bb9bfe0ea96b8acc030d7beaa2c41ce0d"));
      List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
      for (Object item : ModuleEnvelopeMain.EnvelopeJson.arr(root.get("methods"), "methods")) {
        methods.add(FinishedModuleReplay.decode(Json.render(item)));
      }
      List<FinishedModuleReplay.Binding> methodBindings = methods.stream()
          .map(FinishedModuleReplay.FinishedMethod::binding).toList();
      ModuleCodeWriter.ModuleSpec spec = new ModuleCodeWriter.ModuleSpec(
          ((String) root.get("owner")).replace('/', '.'), methods, methodBindings,
          identities(root.get("imports"), "imports"), identities(root.get("statics"), "statics"),
          identities(root.get("data_bindings"), "data_bindings"),
          (Integer) root.get("entry_label"), (String) root.get("module"));
      check("native boxed-int envelope has the entry and two RETURN_POINT methods",
          methods.size() == 5
              && methods.get(1).infos().get(0).kind() == FinishedModuleReplay.InfoKind.THUNK
              && methods.get(2).infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT
              && methods.get(3).infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT
              && methods.get(2).infos().get(0).savedW() == 0
              && methods.get(3).infos().get(0).savedW() == 1);
      check("native boxed-int group retains one full CAF identity",
          methods.get(1).binding().equals(methods.get(2).binding())
              && methods.get(1).binding().equals(methods.get(3).binding())
              && spec.statics().stream().filter(methods.get(1).binding()::equals).count() == 1);
      byte[] emitted = ModuleCodeWriter.buildCollection(spec);
      ClassModel model = ClassFile.of().parse(emitted);
      check("native boxed-int collection class parses",
          model.thisClass().asInternalName().equals(root.get("owner")));
      var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
          ClassHierarchyResolver.of(List.of(), java.util.Map.of(
              model.thisClass().asSymbol(), model.superclass().orElseThrow().asSymbol()))
              .orElse(ClassHierarchyResolver.defaultResolver())));
      List<?> verificationErrors = verifier.verify(model);
      if (!verificationErrors.isEmpty()) {
        System.out.println("  native boxed-int class verification errors: " + verificationErrors);
      }
      check("native boxed-int collection class verifies", verificationErrors.isEmpty());
      MethodModel init = method(model, "<init>");
      long cafFactoryCalls = 0;
      long registryCalls = 0;
      if (init != null && init.code().isPresent()) {
        for (CodeElement element : init.code().orElseThrow().elementList()) {
          if (element instanceof InvokeInstruction invoke) {
            String owner = invoke.method().owner().asInternalName();
            String name = invoke.method().name().stringValue();
            if (owner.equals("ghcjvm/rts/Thunk") && name.equals("cafThunk")) cafFactoryCalls++;
            if (owner.equals("ghcjvm/rts/CafRegistry") && name.equals("putIfAbsent")) registryCalls++;
          }
        }
      }
      check("native boxed-int collection registers both owned CAFs once",
          cafFactoryCalls == 2 && registryCalls == 2);
      var entries = ModuleEnvelopeMain.buildEntries(List.of(bytes));
      check("native boxed-int envelope consumer emits Main",
          entries.containsKey("hs/main/Main.class"));
      check("native boxed-int envelope class equals the checked collection",
          java.util.Arrays.equals(emitted, entries.get("hs/main/Main.class")));
    } catch (Exception failure) {
      throw new AssertionError("native boxed-int writer consumer failed", failure);
    }
  }

  public static void main(String[] args) {
    if (args.length == 2 && args[0].equals("--native-envelope")) {
      nativeEnvelope(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native boxed-int writer checks failed");
      }
      System.out.println("BoxedWordCaseWriterCheck: " + checks + " native boxed-int writer checks passed");
      return;
    }
    positiveAndMutants();
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " boxed-word writer checks failed");
    }
    System.out.println("BoxedWordCaseWriterCheck: " + checks + " synthetic boxed-W1 carrier checks passed");
  }
}
