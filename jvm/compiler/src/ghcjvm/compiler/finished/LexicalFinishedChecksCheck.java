// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Json;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/** Actual request-to-method lexical carrier check, with no compiler or JVM program execution. */
public final class LexicalFinishedChecksCheck {
  private LexicalFinishedChecksCheck() {}

  public static void main(String[] args) throws Exception {
    if (args.length == 2 && args[0].equals("--actual-envelope")) {
      checkActualEnvelope(Path.of(args[1]));
      return;
    }
    if (args.length != 3 || !args[0].equals("--actual-source-methods")) {
      throw new IllegalArgumentException("usage: LexicalFinishedChecksCheck "
          + "--actual-source-methods REQUEST METHODS.json | --actual-envelope ENVELOPE.json");
    }
    Map<String, Object> request = ModuleEnvelopeMain.EnvelopeJson.obj(
        Json.parse(Files.readAllBytes(Path.of(args[1]))), "request");
    List<Object> alts = ModuleEnvelopeMain.EnvelopeJson.arr(request.get("body_alts"),
        "request.body_alts");
    List<Object> rawContexts = new ArrayList<>();
    for (int i = 0; i < alts.size(); i++) {
      Map<String, Object> alt = ModuleEnvelopeMain.EnvelopeJson.obj(alts.get(i),
          "request.body_alts[" + i + "]");
      if (alt.containsKey("lexical_infos")) {
        rawContexts.addAll(ModuleEnvelopeMain.EnvelopeJson.arr(alt.get("lexical_infos"),
            "request.body_alts[" + i + "].lexical_infos"));
      }
    }
    List<LexicalInfoContext> contexts = LexicalInfoContext.parse(rawContexts);
    List<BodyLiteralContext> literals = BodyLiteralContext.sourceProjection(
        request.get("body_alts"));
    List<FinishedModuleReplay.FinishedMethod> methods = readMethods(Path.of(args[2]));
    List<ConstructorLayoutContext> layouts = constructorLayouts(request.get("constructors"));
    LexicalFinishedChecks.verifyModule(methods, contexts, literals, layouts);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      FinishedModuleReplay.verify(method, methods, List.of(), contexts, literals, layouts);
    }
    defineReplayedClass(methods, contexts, literals, layouts);
    checkActualRefusals(methods, contexts, literals, layouts);
    checkEntryDispatchControls();
    System.out.println("PASS actual source and " + methods.size() + " physical methods join "
        + contexts.size() + " lexical contexts and " + literals.size() + " body literals");
    System.out.println("PASS actual-method lexical refusal controls (see count above)");
  }

  private static void checkActualEnvelope(Path path) throws Exception {
    byte[] bytes = Files.readAllBytes(path);
    String hash = java.util.HexFormat.of().formatHex(
        MessageDigest.getInstance("SHA-256").digest(bytes));
    if (!hash.equals("49fa8d0e30a5841ad2b4fdee79b0f487cd52826a7dec5a2001d626ddc6927e7f")) {
      throw new AssertionError("T7689 envelope bytes differ from the captured native envelope");
    }
    Map<String, Object> env = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.parse(new String(bytes, java.nio.charset.StandardCharsets.UTF_8)),
        "envelope");
    if (!env.get("doc_sha256").equals("947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42")
        || !env.get("source_sha256").equals("cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e")
        || !env.get("owner").equals("hs/main/Main") || !env.get("class").equals("hs/main/Main")
        || ModuleEnvelopeMain.EnvelopeJson.num(env.get("entry_label"), "entry_label") != 141) {
      throw new AssertionError("T7689 envelope source or public entry binding changed");
    }
    List<Object> rawMethods = ModuleEnvelopeMain.EnvelopeJson.arr(env.get("methods"), "methods");
    List<Object> rawContexts = ModuleEnvelopeMain.EnvelopeJson.arr(env.get("lexical_infos"),
        "lexical_infos");
    List<Object> rawLiterals = ModuleEnvelopeMain.EnvelopeJson.arr(env.get("body_literals"),
        "body_literals");
    List<Object> rawImports = ModuleEnvelopeMain.EnvelopeJson.arr(env.get("imports"), "imports");
    List<Object> rawStatics = ModuleEnvelopeMain.EnvelopeJson.arr(env.get("statics"), "statics");
    if (rawMethods.size() != 142 || rawContexts.size() != 140 || rawLiterals.size() != 4
        || !rawImports.isEmpty() || rawStatics.size() != 33) {
      throw new AssertionError("T7689 envelope inventory counts changed");
    }
    List<LexicalInfoContext> contexts = LexicalInfoContext.parse(rawContexts);
    List<BodyLiteralContext> literals = BodyLiteralContext.parse(rawLiterals);
    Map<String, Object> manifest = ModuleEnvelopeMain.EnvelopeJson.obj(env.get("manifest"),
        "manifest");
    List<ConstructorLayoutContext> layouts = constructorLayouts(manifest.get("constructors"));
    // This is the same full envelope validation and collection/writer path used by the CLI.
    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(bytes);
    byte[] classBytes = entries.get("hs/main/Main.class");
    if (classBytes == null || !entries.containsKey("hs/main/Main.link.json")
        || !entries.containsKey(ModuleEnvelopeMain.ENTRY_RESOURCE)) {
      throw new AssertionError("full T7689 envelope did not produce all executable outputs");
    }
    ClassFile.of().parse(classBytes);
    try {
      new Loader().define("hs.main.Main", classBytes);
    } catch (LinkageError error) {
      throw new AssertionError("full T7689 generated class failed JVM verification", error);
    }
    System.out.println("PASS native T7689 envelope " + hash + ": 142 methods, 140 lexical "
        + "contexts, 4 body literals, 33 statics, 0 imports; generated executable class verified");
  }

  private static void defineReplayedClass(List<FinishedModuleReplay.FinishedMethod> methods,
      List<LexicalInfoContext> contexts, List<BodyLiteralContext> literals,
      List<ConstructorLayoutContext> layouts) {
    ClassDesc owner = ClassDesc.of("hs.main.Main");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc object = ClassDesc.of("java.lang.Object");
    byte[] classBytes = ClassFile.of().build(owner, builder -> {
      builder.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      builder.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
      builder.withField("infos", info.arrayType(), ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      builder.withField("imports", info.arrayType(), ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      builder.withField("statics", object.arrayType(), ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      builder.withField("cons", info.arrayType(), ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      builder.withField("bodyLiterals", object.arrayType(),
          ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      for (FinishedModuleReplay.FinishedMethod method : methods) {
        MethodTypeDesc descriptor = MethodTypeDesc.ofDescriptor(method.descriptor());
        builder.withMethodBody(method.name(), descriptor, ClassFile.ACC_PRIVATE,
            code -> FinishedModuleReplay.replay(
                code, method, methods, List.of(), contexts, literals, layouts));
      }
    });
    ClassFile.of().parse(classBytes);
    try {
      new Loader().define("hs.main.Main", classBytes);
    } catch (LinkageError error) {
      throw new AssertionError("replayed lexical class did not pass JVM class verification", error);
    }
  }

  private static void checkActualRefusals(List<FinishedModuleReplay.FinishedMethod> methods,
      List<LexicalInfoContext> contexts, List<BodyLiteralContext> literals,
      List<ConstructorLayoutContext> layouts) {
    int copyMethod = -1;
    int copyAt = -1;
    int literalMethod = -1;
    int literalAt = -1;
    int constructorMethod = -1;
    int conC0Method = -1;
    int conC0At = -1;
    int resumeLabel = -1;
    for (int m = 0; m < methods.size(); m++) {
      List<FinishedModuleReplay.Op> code = methods.get(m).code();
      for (int i = 0; i < code.size(); i++) {
        FinishedModuleReplay.Op op = code.get(i);
        if (copyAt < 0 && op instanceof FinishedModuleReplay.InvokeOp call
            && call.owner().equals("ghcjvm.rts.HeapClosureOps")
            && (call.name().equals("captureWords") || call.name().equals("captureRefs"))) {
          copyMethod = m;
          copyAt = i;
        }
        if (literalAt < 0 && op instanceof FinishedModuleReplay.FieldOp field
            && field.name().equals("bodyLiterals")) {
          literalMethod = m;
          literalAt = i;
        }
        if (constructorMethod < 0 && op instanceof FinishedModuleReplay.InvokeOp call
            && call.owner().equals("ghcjvm.rts.Con$ConN")) constructorMethod = m;
        if (conC0At < 0 && op instanceof FinishedModuleReplay.InvokeOp call
            && call.owner().equals("ghcjvm.rts.Con$C0")
            && call.descriptor().equals("(Lghcjvm/rts/Info;)V")) {
          conC0Method = m;
          conC0At = i;
        }
      }
    }
    for (LexicalInfoContext context : contexts) {
      if (context.role() instanceof LexicalInfoContext.Resume resume
          && resume.savedWords() > 0 && resume.savedRefs() > 0) {
        resumeLabel = context.label();
        break;
      }
    }
    if (copyAt < 1 || literalAt < 0 || constructorMethod < 0 || resumeLabel < 0) {
      throw new AssertionError("actual method fixture lacks a required discriminating shape");
    }

    // Positive: the whole actual module joins; the C0-specific positives below run only
    // in the new actual008 mode where a Con$C0 allocation exists. Legacy fixtures
    // without one keep their 14 controls plus the layout-independent underived-class
    // control, with no blind C0 assumption.
    LexicalFinishedChecks.verifyModule(methods, contexts, literals, layouts);
    System.out.println("PASS actual module joins source contexts, literals, and layouts");

    List<FinishedModuleReplay.FinishedMethod> badCopies = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> copyCode = new ArrayList<>(methods.get(copyMethod).code());
    copyCode.set(copyAt - 1, new FinishedModuleReplay.LdcIntOp(65));
    badCopies.set(copyMethod, withCode(methods.get(copyMethod), copyCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(badCopies, contexts, literals, layouts),
        "actual over-limit RTS capture prefix refuses");

    List<FinishedModuleReplay.FinishedMethod> legacyArrayCopy = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> legacyCopyCode = new ArrayList<>(methods.get(copyMethod).code());
    FinishedModuleReplay.InvokeOp captureCall =
        (FinishedModuleReplay.InvokeOp) legacyCopyCode.get(copyAt);
    legacyCopyCode.set(copyAt, new FinishedModuleReplay.InvokeOp("invokestatic",
        "java.util.Arrays", "copyOf", captureCall.descriptor()));
    legacyArrayCopy.set(copyMethod, withCode(methods.get(copyMethod), legacyCopyCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        legacyArrayCopy, contexts, literals, layouts),
        "legacy java.util.Arrays generated capture refuses");

    List<FinishedModuleReplay.FinishedMethod> badLiteral = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> literalCode = new ArrayList<>(methods.get(literalMethod).code());
    FinishedModuleReplay.LdcIntOp oldIndex =
        (FinishedModuleReplay.LdcIntOp) literalCode.get(literalAt + 1);
    literalCode.set(literalAt + 1, new FinishedModuleReplay.LdcIntOp(oldIndex.value() + 1));
    badLiteral.set(literalMethod, withCode(methods.get(literalMethod), literalCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(badLiteral, contexts, literals, layouts),
        "actual literal reader index mismatch refuses");

    List<ConstructorLayoutContext> badLayouts = new ArrayList<>(layouts);
    ConstructorLayoutContext oldLayout = badLayouts.get(0);
    badLayouts.set(0, new ConstructorLayoutContext(oldLayout.identity(), oldLayout.tag(),
        List.of("int", "int", "lifted", "lifted", "lifted", "lifted", "int")));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(methods, contexts, literals, badLayouts),
        "actual Con$ConN source field layout mismatch refuses");

    List<LexicalInfoContext> badResume = new ArrayList<>(contexts);
    for (int i = 0; i < badResume.size(); i++) {
      LexicalInfoContext context = badResume.get(i);
      if (context.label() == resumeLabel) {
        LexicalInfoContext.Resume resume = (LexicalInfoContext.Resume) context.role();
        List<LexicalInfoContext.Slot> saved = resume.saved().subList(1, resume.saved().size());
        badResume.set(i, new LexicalInfoContext(context.owner(), context.path(), context.label(),
            context.infoIndex(), new LexicalInfoContext.Resume(resume.entryLabel(),
                resume.incoming(), saved), context.functionId()));
        break;
      }
    }
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(methods, badResume, literals, layouts),
        "actual RP saved-bank geometry mismatch refuses");

    List<FinishedModuleReplay.FinishedMethod> badCtor = new ArrayList<>(methods);
    FinishedModuleReplay.FinishedMethod target = methods.get(constructorMethod);
    List<FinishedModuleReplay.Op> ctorCode = new ArrayList<>(target.code());
    ctorCode.add(new FinishedModuleReplay.InvokeOp(
        "invokespecial", "ghcjvm.rts.Unlisted", "<init>", "()V"));
    badCtor.set(constructorMethod, withCode(target, ctorCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(badCtor, contexts, literals, layouts),
        "actual unlisted constructor call refuses");
    List<FinishedModuleReplay.FinishedMethod> wrongConN = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> wrongConNCode = new ArrayList<>(target.code());
    boolean changedConN = false;
    for (int i = 0; i < wrongConNCode.size(); i++) {
      if (wrongConNCode.get(i) instanceof FinishedModuleReplay.NewOp fresh
          && fresh.cls().equals("ghcjvm.rts.Con$ConN")) {
        wrongConNCode.set(i, new FinishedModuleReplay.NewOp("ghcjvm.rts.ConN"));
        changedConN = true;
        break;
      }
    }
    if (!changedConN) throw new AssertionError("actual Con$ConN FNew missing");
    wrongConN.set(constructorMethod, withCode(target, wrongConNCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        wrongConN, contexts, literals, layouts),
        "nonexistent unnested ConN allocation refuses");
    int layoutlessConstructorMethod = constructorMethod;
    expectRefusal(() -> FinishedModuleReplay.verify(methods.get(layoutlessConstructorMethod), methods,
        List.of(), contexts, literals), "Con$ConN refuses without source constructor layouts");

    int resumeMethod = methodPosition(methods, resumeLabel);
    List<FinishedModuleReplay.FinishedMethod> badResumeReserve = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> resumeReserveCode =
        new ArrayList<>(methods.get(resumeMethod).code());
    resumeReserveCode.set(2, new FinishedModuleReplay.LdcIntOp(0));
    badResumeReserve.set(resumeMethod, withCode(methods.get(resumeMethod), resumeReserveCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badResumeReserve, contexts, literals, layouts), "actual RP zero reserve refuses");

    FinishedModuleReplay.Binding publicOwner = contexts.get(0).owner();
    int publicLabel = LexicalInfoContext.publicEntryIndices(contexts, methods).get(publicOwner);
    int publicMethod = methodPosition(methods, publicLabel);
    List<FinishedModuleReplay.FinishedMethod> badPublicReserve = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> publicReserveCode =
        new ArrayList<>(methods.get(publicMethod).code());
    publicReserveCode.set(3, new FinishedModuleReplay.LdcIntOp(0));
    badPublicReserve.set(publicMethod, withCode(methods.get(publicMethod), publicReserveCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badPublicReserve, contexts, literals, layouts), "actual non-RP zero reserve refuses");

    List<FinishedModuleReplay.FinishedMethod> badResumePush = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> resumePushCode =
        new ArrayList<>(methods.get(resumeMethod).code());
    resumePushCode.add(new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "pushW", "(J)V"));
    badResumePush.set(resumeMethod, withCode(methods.get(resumeMethod), resumePushCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badResumePush, contexts, literals, layouts), "actual RP extra push refuses");

    List<FinishedModuleReplay.FinishedMethod> badPublicPush = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> publicPushCode =
        new ArrayList<>(methods.get(publicMethod).code());
    publicPushCode.add(new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "pushW", "(J)V"));
    badPublicPush.set(publicMethod, withCode(methods.get(publicMethod), publicPushCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badPublicPush, contexts, literals, layouts), "actual non-RP extra push refuses");

    List<FinishedModuleReplay.FinishedMethod> badBackedge = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> backedgeCode =
        new ArrayList<>(methods.get(resumeMethod).code());
    backedgeCode.add(new FinishedModuleReplay.GotoOp("lexical_reserved"));
    badBackedge.set(resumeMethod, withCode(methods.get(resumeMethod), backedgeCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badBackedge, contexts, literals, layouts), "actual post-ready backedge refuses");

    List<FinishedModuleReplay.FinishedMethod> badSemanticCall = new ArrayList<>(methods);
    List<FinishedModuleReplay.Op> semanticCallCode =
        new ArrayList<>(methods.get(publicMethod).code());
    semanticCallCode.add(10, new FinishedModuleReplay.InvokeOp(
        "invokestatic", "java.lang.Long", "reverse", "(J)J"));
    badSemanticCall.set(publicMethod, withCode(methods.get(publicMethod), semanticCallCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badSemanticCall, contexts, literals, layouts),
        "otherwise-admitted semantic call inside lexical frame refuses");

    List<FinishedModuleReplay.FinishedMethod> badUnderived = new ArrayList<>(methods);
    FinishedModuleReplay.FinishedMethod underivedTarget = methods.get(constructorMethod);
    List<FinishedModuleReplay.Op> underivedCode = new ArrayList<>(underivedTarget.code());
    boolean changedUnderived = false;
    for (int i = 0; i < underivedCode.size(); i++) {
      if (underivedCode.get(i) instanceof FinishedModuleReplay.NewOp fresh
          && fresh.cls().equals("ghcjvm.rts.Con$ConN")) {
        underivedCode.set(i, new FinishedModuleReplay.NewOp("ghcjvm.rts.Con$W3"));
        changedUnderived = true;
      }
      if (underivedCode.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.op().equals("invokespecial")
          && call.owner().equals("ghcjvm.rts.Con$ConN")
          && call.name().equals("<init>")) {
        underivedCode.set(i, new FinishedModuleReplay.InvokeOp(call.op(), "ghcjvm.rts.Con$W3",
            call.name(), call.descriptor()));
        changedUnderived = true;
      }
    }
    if (!changedUnderived) throw new AssertionError("actual Con$ConN allocation window missing");
    badUnderived.set(constructorMethod, withCode(underivedTarget, underivedCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badUnderived, contexts, literals, layouts),
        "underived Con$W3 allocation refuses");

    if (conC0At < 0) {
      System.out.println("SKIP direct-constructor window controls: "
          + "actual method fixture has no Con$C0 allocation; legacy controls only");
      System.out.println("PASS 15 actual-method lexical refusal controls");
      return;
    }
    checkDirectWindowControls(methods, contexts, literals, layouts, conC0Method, conC0At);
    System.out.println("PASS 21 actual-method lexical refusal controls");
  }

  /**
   * New actual008 mode: the actual Con$C0 allocation carries its per-allocation
   * target/window proof, mirroring native {@code checkDirectCtor}. Refusals cover
   * a foreign descriptor, a wrong in-range target, an out-of-range target, a
   * mismatched target layout, and a windowless allocation. Runs only when the
   * actual fixture has a Con$C0 allocation; legacy fixtures return earlier.
   */
  private static void checkDirectWindowControls(List<FinishedModuleReplay.FinishedMethod> methods,
      List<LexicalInfoContext> contexts, List<BodyLiteralContext> literals,
      List<ConstructorLayoutContext> layouts, int conC0Method, int conC0At) {
    System.out.println("PASS actual zero-field layout admits its Con$C0 allocation");
    int conC0New = -1;
    List<FinishedModuleReplay.Op> conC0Code = methods.get(conC0Method).code();
    for (int i = 0; i + 6 <= conC0At && i < conC0Code.size(); i++) {
      if (conC0Code.get(i) instanceof FinishedModuleReplay.NewOp fresh
          && fresh.cls().equals("ghcjvm.rts.Con$C0")
          && conC0Code.get(i + 1).equals(new FinishedModuleReplay.DupOp())) {
        conC0New = i;
      }
    }
    if (conC0New < 0 || !(conC0Code.get(conC0New + 4)
        instanceof FinishedModuleReplay.LdcIntOp conC0Target)) {
      throw new AssertionError("actual Con$C0 allocation window missing");
    }
    int targetRow = conC0Target.value();

    List<FinishedModuleReplay.FinishedMethod> badDescriptor = new ArrayList<>(methods);
    FinishedModuleReplay.FinishedMethod descriptorTarget = methods.get(conC0Method);
    List<FinishedModuleReplay.Op> descriptorCode = new ArrayList<>(descriptorTarget.code());
    FinishedModuleReplay.InvokeOp conC0Call =
        (FinishedModuleReplay.InvokeOp) descriptorCode.get(conC0At);
    descriptorCode.set(conC0At, new FinishedModuleReplay.InvokeOp(conC0Call.op(),
        conC0Call.owner(), conC0Call.name(), "(Lghcjvm/rts/Info;J)V"));
    badDescriptor.set(conC0Method, withCode(descriptorTarget, descriptorCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badDescriptor, contexts, literals, layouts),
        "Con$C0 with a foreign constructor descriptor refuses");

    int wrongRow = -1;
    for (int i = 0; i < layouts.size(); i++) {
      if (i == targetRow) continue;
      ConstructorLayoutContext layout = layouts.get(i);
      boolean sameZero = layout.fieldReps().isEmpty();
      if (!sameZero) {
        wrongRow = i;
        break;
      }
    }
    if (wrongRow < 0) throw new AssertionError("actual fixture lacks a differing constructor row");
    List<FinishedModuleReplay.FinishedMethod> badTarget = new ArrayList<>(methods);
    FinishedModuleReplay.FinishedMethod wrongTarget = methods.get(conC0Method);
    List<FinishedModuleReplay.Op> wrongCode = new ArrayList<>(wrongTarget.code());
    wrongCode.set(conC0New + 4, new FinishedModuleReplay.LdcIntOp(wrongRow));
    badTarget.set(conC0Method, withCode(wrongTarget, wrongCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badTarget, contexts, literals, layouts),
        "Con$C0 with a wrong in-range constructor target refuses");

    List<FinishedModuleReplay.FinishedMethod> badRange = new ArrayList<>(methods);
    FinishedModuleReplay.FinishedMethod rangeTarget = methods.get(conC0Method);
    List<FinishedModuleReplay.Op> rangeCode = new ArrayList<>(rangeTarget.code());
    rangeCode.set(conC0New + 4, new FinishedModuleReplay.LdcIntOp(layouts.size()));
    badRange.set(conC0Method, withCode(rangeTarget, rangeCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badRange, contexts, literals, layouts),
        "Con$C0 with an out-of-range constructor target refuses");

    List<ConstructorLayoutContext> wordLayouts = new ArrayList<>();
    for (int i = 0; i < layouts.size(); i++) {
      ConstructorLayoutContext layout = layouts.get(i);
      if (i == targetRow) {
        wordLayouts.add(new ConstructorLayoutContext(layout.identity(), layout.tag(),
            List.of("int")));
      } else {
        wordLayouts.add(layout);
      }
    }
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(methods, contexts, literals, wordLayouts),
        "Con$C0 against a word-field target layout refuses");

    List<FinishedModuleReplay.FinishedMethod> badWindow = new ArrayList<>(methods);
    FinishedModuleReplay.FinishedMethod windowTarget = methods.get(conC0Method);
    List<FinishedModuleReplay.Op> windowCode = new ArrayList<>(windowTarget.code());
    windowCode.set(conC0New + 1, new FinishedModuleReplay.PopOp());
    badWindow.set(conC0Method, withCode(windowTarget, windowCode));
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        badWindow, contexts, literals, layouts),
        "windowless Con$C0 allocation refuses");

    List<ConstructorLayoutContext> addrLayouts = new ArrayList<>();
    boolean changedAddr = false;
    for (ConstructorLayoutContext layout : layouts) {
      if (layout.fieldReps().isEmpty()) {
        addrLayouts.add(new ConstructorLayoutContext(layout.identity(), layout.tag(),
            List.of("addr")));
        changedAddr = true;
      } else {
        addrLayouts.add(layout);
      }
    }
    if (!changedAddr) throw new AssertionError("actual zero-field constructor layout missing");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(methods, contexts, literals, addrLayouts),
        "address-bank constructor layout derives no direct allocation");
  }

  /**
   * Entry-body tag-dispatch controls over a synthetic two-constructor module. An
   * unanchored resume over the owner entry validates a flat two-arm dispatch (one
   * compare, one goto) and a three-arm dispatch with a DEFAULT fallthrough (two
   * compares, no goto), while every misshapen dispatch refuses. A forged unanchored
   * resume claiming a member FUNCTION entry keeps the straight frame rule.
   */
  private static void checkEntryDispatchControls() {
    EntryDispatchFixture two = entryDispatchFixture(
        List.of(1L), List.of("alt0"), "alt1", List.of("alt0", "alt1"),
        List.of(List.of(0), List.of(1)));
    LexicalFinishedChecks.verifyModule(
        two.methods(), List.of(two.resume()), List.of(), two.layouts());
    EntryDispatchFixture three = entryDispatchFixture(
        List.of(1L, 2L), List.of("alt0", "alt1"), null,
        List.of("alt0", "alt1", "alt2"), List.of(List.of(0), List.of(1), List.of(2)));
    LexicalFinishedChecks.verifyModule(
        three.methods(), List.of(three.resume()), List.of(), three.layouts());
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        replaceResumeCode(two, withExtraCompare(two.resumeCode(), 1L, "alt0")),
        List.of(two.resume()), List.of(), two.layouts()),
        "entry dispatch with a duplicated tag refuses");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        replaceResumeCode(two, withTargets(two.resumeCode(), List.of("alt1"))),
        List.of(two.resume()), List.of(), two.layouts()),
        "entry dispatch with swapped arm targets refuses");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        replaceResumeCode(two, withGoto(two.resumeCode(), "alt0")),
        List.of(two.resume()), List.of(), two.layouts()),
        "entry dispatch with a goto outside the fallthrough refuses");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        replaceResumeCode(two, withExtraCompare(two.resumeCode(), 2L, "alt1")),
        List.of(two.resume()), List.of(), two.layouts()),
        "entry dispatch with an extra compare refuses");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        replaceResumeCode(two, withTag(two.resumeCode(), 99L)),
        List.of(two.resume()), List.of(), two.layouts()),
        "entry dispatch with an unknown tag refuses");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        replaceResumeCode(two, secondTagLoad(two)),
        List.of(two.resume()), List.of(), two.layouts()),
        "entry dispatch with a second tag load refuses");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        replaceResumeCode(two, branchedArm(two)),
        List.of(two.resume()), List.of(), two.layouts()),
        "entry dispatch with a branched arm refuses");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        replaceResumeCode(two, unterminatedArm(two)),
        List.of(two.resume()), List.of(), two.layouts()),
        "entry dispatch with an unterminated arm refuses");
    expectRefusal(() -> LexicalFinishedChecks.verifyModule(
        functionEntryModule(two), List.of(two.resume()), List.of(), two.layouts()),
        "forged unanchored resume over a function entry refuses");
    System.out.println("PASS entry-body tag-dispatch profile controls (2 positives, 9 refusals)");
  }

  private record EntryDispatchFixture(FinishedModuleReplay.Binding owner,
      LexicalInfoContext resume, List<FinishedModuleReplay.FinishedMethod> methods,
      List<ConstructorLayoutContext> layouts, List<FinishedModuleReplay.Op> resumeCode) {}

  private static EntryDispatchFixture entryDispatchFixture(List<Long> tags,
      List<String> compareArms, String gotoTarget, List<String> armLabels,
      List<List<Integer>> armBodies) {
    FinishedModuleReplay.Binding owner =
        new FinishedModuleReplay.Binding("binding", "u", "M", "tmod", "v", null, null);
    LexicalInfoContext resume = new LexicalInfoContext(owner, List.of(0), 1, 1,
        new LexicalInfoContext.Resume(0, List.of(LexicalInfoContext.Rep.LIFTED), List.of()),
        null);
    List<FinishedModuleReplay.Op> code = new ArrayList<>(List.of(
        new FinishedModuleReplay.LabelOp("b1"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserveCurrentSegment", "(II)Z"),
        new FinishedModuleReplay.IfNeOp("b1ready"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserveFailed", "()I"),
        new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp("b1ready"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "popR", "()Ljava/lang/Object;"),
        new FinishedModuleReplay.PopOp(),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Fiber", "r",
            "[Ljava/lang/Object;"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con"),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Con", "info",
            "Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Info", "tag", "I"),
        new FinishedModuleReplay.StoreOp("istore", 3)));
    for (int i = 0; i < tags.size(); i++) {
      code.add(new FinishedModuleReplay.LoadOp("iload", 3));
      code.add(new FinishedModuleReplay.I2LOp());
      code.add(new FinishedModuleReplay.LdcLongOp(tags.get(i)));
      code.add(new FinishedModuleReplay.LCmpOp());
      code.add(new FinishedModuleReplay.IfEqOp(compareArms.get(i)));
    }
    if (gotoTarget != null) code.add(new FinishedModuleReplay.GotoOp(gotoTarget));
    for (int i = 0; i < armLabels.size(); i++) {
      code.add(new FinishedModuleReplay.LabelOp(armLabels.get(i)));
      for (int body : armBodies.get(i)) {
        code.add(new FinishedModuleReplay.LdcIntOp(body));
      }
      code.add(new FinishedModuleReplay.IReturnOp());
    }
    FinishedModuleReplay.MethodInfo resumeInfo = new FinishedModuleReplay.MethodInfo(1,
        FinishedModuleReplay.InfoKind.RETURN_POINT, "b1", 1, 0, 1, 0, 0, false);
    FinishedModuleReplay.MethodInfo entryInfo = new FinishedModuleReplay.MethodInfo(0,
        FinishedModuleReplay.InfoKind.THUNK, "b0", 0, 0, 0, 0, 0, false);
    List<ConstructorLayoutContext> layouts = List.of(
        new ConstructorLayoutContext(
            new FinishedModuleReplay.Binding("constructor", "u", "M", "Nothing", "d", null, null),
            1, List.of()),
        new ConstructorLayoutContext(
            new FinishedModuleReplay.Binding("constructor", "u", "M", "Just", "d", null, null),
            2, List.of("lifted")));
    return new EntryDispatchFixture(owner, resume,
        List.of(
            new FinishedModuleReplay.FinishedMethod(owner, "hs/u/M", "b0",
                "(Lghcjvm/rts/Fiber;)I", "0".repeat(64), "1".repeat(64), 2,
                List.of(entryInfo), entryCode()),
            new FinishedModuleReplay.FinishedMethod(owner, "hs/u/M", "b1",
                "(Lghcjvm/rts/Fiber;)I", "0".repeat(64), "1".repeat(64), 6,
                List.of(resumeInfo), List.copyOf(code))),
        layouts, List.copyOf(code));
  }

  private static List<FinishedModuleReplay.Op> entryCode() {
    return List.of(
        new FinishedModuleReplay.LabelOp("b0"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserve", "(II)Z"),
        new FinishedModuleReplay.IfNeOp("b0ready"),
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.InvokeOp("invokevirtual", "ghcjvm.rts.Fiber",
            "reserveFailed", "()I"),
        new FinishedModuleReplay.IReturnOp(),
        new FinishedModuleReplay.LabelOp("b0ready"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.IReturnOp());
  }

  private static List<FinishedModuleReplay.FinishedMethod> replaceResumeCode(
      EntryDispatchFixture fixture, List<FinishedModuleReplay.Op> code) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(fixture.methods());
    methods.set(1, withCode(methods.get(1), code));
    return List.copyOf(methods);
  }

  private static List<FinishedModuleReplay.Op> withTag(
      List<FinishedModuleReplay.Op> code, long first) {
    List<FinishedModuleReplay.Op> out = new ArrayList<>(code);
    for (int i = 0; i < out.size(); i++) {
      if (out.get(i) instanceof FinishedModuleReplay.LdcLongOp) {
        out.set(i, new FinishedModuleReplay.LdcLongOp(first));
        break;
      }
    }
    return List.copyOf(out);
  }

  private static List<FinishedModuleReplay.Op> withTargets(
      List<FinishedModuleReplay.Op> code, List<String> targets) {
    List<FinishedModuleReplay.Op> out = new ArrayList<>(code);
    int seen = 0;
    for (int i = 0; i < out.size(); i++) {
      if (out.get(i) instanceof FinishedModuleReplay.IfEqOp) {
        out.set(i, new FinishedModuleReplay.IfEqOp(targets.get(seen++)));
      }
    }
    return List.copyOf(out);
  }

  private static List<FinishedModuleReplay.Op> withGoto(
      List<FinishedModuleReplay.Op> code, String target) {
    List<FinishedModuleReplay.Op> out = new ArrayList<>(code);
    for (int i = 0; i < out.size(); i++) {
      if (out.get(i) instanceof FinishedModuleReplay.GotoOp) {
        out.set(i, new FinishedModuleReplay.GotoOp(target));
      }
    }
    return List.copyOf(out);
  }

  private static List<FinishedModuleReplay.Op> withExtraCompare(
      List<FinishedModuleReplay.Op> code, long tag, String arm) {
    List<FinishedModuleReplay.Op> out = new ArrayList<>();
    boolean added = false;
    for (FinishedModuleReplay.Op op : code) {
      out.add(op);
      if (!added && op instanceof FinishedModuleReplay.IfEqOp) {
        out.add(new FinishedModuleReplay.LoadOp("iload", 3));
        out.add(new FinishedModuleReplay.I2LOp());
        out.add(new FinishedModuleReplay.LdcLongOp(tag));
        out.add(new FinishedModuleReplay.LCmpOp());
        out.add(new FinishedModuleReplay.IfEqOp(arm));
        added = true;
      }
    }
    return List.copyOf(out);
  }

  private static List<FinishedModuleReplay.Op> secondTagLoad(EntryDispatchFixture fixture) {
    List<FinishedModuleReplay.Op> code = fixture.resumeCode();
    List<FinishedModuleReplay.Op> out = new ArrayList<>(code);
    int labelAt = -1;
    for (int i = 0; i < out.size(); i++) {
      if (out.get(i) instanceof FinishedModuleReplay.LabelOp label
          && label.name().equals("alt1")) {
        labelAt = i;
        break;
      }
    }
    if (labelAt < 0) throw new AssertionError("entry dispatch fixture lacks its second arm");
    out.addAll(labelAt + 1, List.of(
        new FinishedModuleReplay.LoadOp("aload", 1),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Fiber", "r",
            "[Ljava/lang/Object;"),
        new FinishedModuleReplay.LdcIntOp(0),
        new FinishedModuleReplay.ArrayOp("aaload"),
        new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con"),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Con", "info",
            "Lghcjvm/rts/Info;"),
        new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Info", "tag", "I"),
        new FinishedModuleReplay.StoreOp("istore", 3)));
    return List.copyOf(out);
  }

  private static List<FinishedModuleReplay.Op> branchedArm(EntryDispatchFixture fixture) {
    List<FinishedModuleReplay.Op> out = new ArrayList<>(fixture.resumeCode());
    out.add(out.size() - 1, new FinishedModuleReplay.GotoOp("alt1"));
    return List.copyOf(out);
  }

  private static List<FinishedModuleReplay.Op> unterminatedArm(EntryDispatchFixture fixture) {
    List<FinishedModuleReplay.Op> out = new ArrayList<>(fixture.resumeCode());
    out.remove(out.size() - 1);
    return List.copyOf(out);
  }

  private static List<FinishedModuleReplay.FinishedMethod> functionEntryModule(
      EntryDispatchFixture fixture) {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>(fixture.methods());
    FinishedModuleReplay.FinishedMethod entry = methods.get(0);
    FinishedModuleReplay.MethodInfo info = entry.infos().get(0);
    FinishedModuleReplay.MethodInfo function = new FinishedModuleReplay.MethodInfo(info.index(),
        FinishedModuleReplay.InfoKind.FUNCTION, info.name(), 1, 0, 1, 0, 0, false);
    methods.set(0, new FinishedModuleReplay.FinishedMethod(entry.binding(), entry.owner(),
        entry.name(), entry.descriptor(), entry.docHash(), entry.srcHash(), entry.maxLocals(),
        List.of(function), entry.code()));
    return List.copyOf(methods);
  }

  private static int methodPosition(List<FinishedModuleReplay.FinishedMethod> methods, int label) {
    for (int i = 0; i < methods.size(); i++) {
      if (methods.get(i).infos().size() == 1 && methods.get(i).infos().get(0).index() == label) {
        return i;
      }
    }
    throw new AssertionError("missing actual method at label " + label);
  }

  private static FinishedModuleReplay.FinishedMethod withCode(
      FinishedModuleReplay.FinishedMethod method, List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(method.binding(), method.owner(), method.name(),
        method.descriptor(), method.docHash(), method.srcHash(), method.maxLocals(),
        method.infos(), code);
  }

  private static void expectRefusal(Runnable action, String label) {
    try {
      action.run();
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      return;
    }
    throw new AssertionError(label);
  }

  private static List<FinishedModuleReplay.FinishedMethod> readMethods(Path path) throws Exception {
    String text = Files.readString(path);
    int at = skipSpace(text, 0);
    if (at >= text.length() || text.charAt(at++) != '[') {
      throw new IllegalArgumentException("methods input must be a JSON array");
    }
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    while (true) {
      at = skipSpace(text, at);
      if (at >= text.length()) throw new IllegalArgumentException("unterminated methods array");
      if (text.charAt(at) == ']') {
        if (skipSpace(text, at + 1) != text.length()) {
          throw new IllegalArgumentException("trailing content after methods array");
        }
        return List.copyOf(methods);
      }
      int start = at;
      int depth = 0;
      boolean quoted = false;
      boolean escaped = false;
      for (; at < text.length(); at++) {
        char c = text.charAt(at);
        if (quoted) {
          if (escaped) escaped = false;
          else if (c == '\\') escaped = true;
          else if (c == '"') quoted = false;
          continue;
        }
        if (c == '"') quoted = true;
        else if (c == '{') depth++;
        else if (c == '}' && --depth == 0) {
          methods.add(FinishedModuleReplay.decode(text.substring(start, at + 1)));
          at++;
          break;
        }
      }
      if (at >= text.length() && depth != 0) {
        throw new IllegalArgumentException("unterminated method object");
      }
      at = skipSpace(text, at);
      if (at < text.length() && text.charAt(at) == ',') at++;
      else if (at >= text.length() || text.charAt(at) != ']') {
        throw new IllegalArgumentException("methods array delimiter is invalid");
      }
    }
  }

  private static int skipSpace(String text, int at) {
    while (at < text.length() && Character.isWhitespace(text.charAt(at))) at++;
    return at;
  }

  private static List<ConstructorLayoutContext> constructorLayouts(Object value) {
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(value, "request.constructors");
    List<ConstructorLayoutContext> layouts = new ArrayList<>();
    for (int i = 0; i < rows.size(); i++) {
      String where = "request.constructors[" + i + "]";
      Map<String, Object> row = ModuleEnvelopeMain.EnvelopeJson.obj(rows.get(i), where);
      FinishedModuleReplay.Binding identity = LexicalInfoContext.parseBindingIdentity(
          row.get("id"), where + ".id");
      int tag = ModuleEnvelopeMain.EnvelopeJson.num(row.get("tag"), where + ".tag");
      List<Object> rawReps = ModuleEnvelopeMain.EnvelopeJson.arr(
          row.get("field_reps"), where + ".field_reps");
      List<String> reps = new ArrayList<>();
      for (Object rep : rawReps) {
        reps.add(ModuleEnvelopeMain.EnvelopeJson.str(rep, where + ".field_reps"));
      }
      layouts.add(new ConstructorLayoutContext(identity, tag, reps));
    }
    return List.copyOf(layouts);
  }

  private static final class Loader extends ClassLoader {
    Class<?> define(String name, byte[] bytes) { return defineClass(name, bytes, 0, bytes.length); }
  }
}
