// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler;

import ghcjvm.compiler.finished.AlgebraicInfoContext;
import ghcjvm.compiler.finished.BodyLiteralContext;
import ghcjvm.compiler.finished.CapturedThunkInfoContext;
import ghcjvm.compiler.finished.ConstructorLayoutContext;
import ghcjvm.compiler.finished.FinishedModuleReplay;
import ghcjvm.compiler.finished.LexicalInfoContext;
import ghcjvm.compiler.finished.LocalFunctionInfoContext;
import ghcjvm.compiler.finished.ModuleCodeWriter;
import ghcjvm.compiler.finished.PrivateInfoContext;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave regression suite for the twelve finished-verifier defects
 * {@code D-144} through {@code D-167} (skipping the non-finished
 * numbers): every defect contributes a negative leg (the defect shape
 * refuses) and, where the defect names a still-valid shape, a positive
 * leg (the valid shape keeps passing).
 *
 * <p>Run from the worktree root:
 * {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/finished/*.java
 * jvm/compiler/test/ghcjvm/compiler/DefectsFinishedWaveCheck.java
 * && java -cp <classes>:<rts-classes>
 * ghcjvm.compiler.DefectsFinishedWaveCheck}.
 */
public final class DefectsFinishedWaveCheck {
  private DefectsFinishedWaveCheck() {}

  private static int checks;
  private static int failures;

  private static final String OWNER = "hs/u/M";
  private static final String DESCRIPTOR = "(Lghcjvm/rts/Fiber;)I";
  private static final String DOCHASH = "a".repeat(64);
  private static final String SRCHASH = "b".repeat(64);

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static void expectRefused(String name, Runnable build) {
    boolean refused = false;
    try {
      build.run();
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    } catch (RuntimeException unexpected) {
      System.out.println("  unexpected failure: " + unexpected);
    }
    check(name, refused);
  }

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
    } catch (RuntimeException unexpected) {
      System.out.println("  unexpected failure: " + unexpected);
    }
    check(name, false);
  }

  private static void expectAccepted(String name, Runnable build) {
    boolean ok = false;
    try {
      build.run();
      ok = true;
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      System.out.println("  refused: " + refused.getMessage());
    }
    check(name, ok);
  }

  // ------------------------------------------------------------------
  // Record-level op builders.
  // ------------------------------------------------------------------

  private static FinishedModuleReplay.LoadOp aload(int slot) {
    return new FinishedModuleReplay.LoadOp("aload", slot);
  }

  private static FinishedModuleReplay.LoadOp lload(int slot) {
    return new FinishedModuleReplay.LoadOp("lload", slot);
  }

  private static FinishedModuleReplay.StoreOp astore(int slot) {
    return new FinishedModuleReplay.StoreOp("astore", slot);
  }

  private static FinishedModuleReplay.StoreOp lstore(int slot) {
    return new FinishedModuleReplay.StoreOp("lstore", slot);
  }

  private static FinishedModuleReplay.LdcIntOp ldc(int value) {
    return new FinishedModuleReplay.LdcIntOp(value);
  }

  private static FinishedModuleReplay.LdcLongOp ldcLong(long value) {
    return new FinishedModuleReplay.LdcLongOp(value);
  }

  private static FinishedModuleReplay.LabelOp label(String name) {
    return new FinishedModuleReplay.LabelOp(name);
  }

  private static FinishedModuleReplay.IfNeOp ifne(String target) {
    return new FinishedModuleReplay.IfNeOp(target);
  }

  private static FinishedModuleReplay.InvokeOp vcall(String owner, String name, String descriptor) {
    return new FinishedModuleReplay.InvokeOp("invokevirtual", owner, name, descriptor);
  }

  private static FinishedModuleReplay.InvokeOp scall(String owner, String name, String descriptor) {
    return new FinishedModuleReplay.InvokeOp("invokestatic", owner, name, descriptor);
  }

  private static FinishedModuleReplay.FieldOp get(String owner, String name, String descriptor) {
    return new FinishedModuleReplay.FieldOp("getfield", owner, name, descriptor);
  }

  private static FinishedModuleReplay.Op pop() {
    return new FinishedModuleReplay.PopOp();
  }

  private static FinishedModuleReplay.Op ireturn() {
    return new FinishedModuleReplay.IReturnOp();
  }

  private static FinishedModuleReplay.Op aaload() {
    return new FinishedModuleReplay.ArrayOp("aaload");
  }

  private static FinishedModuleReplay.Op aastore() {
    return new FinishedModuleReplay.ArrayOp("aastore");
  }

  private static FinishedModuleReplay.Op laload() {
    return new FinishedModuleReplay.ArrayOp("laload");
  }

  private static FinishedModuleReplay.Op lastore() {
    return new FinishedModuleReplay.ArrayOp("lastore");
  }

  private static FinishedModuleReplay.FieldOp rBank() {
    return get("ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;");
  }

  private static FinishedModuleReplay.FieldOp wBank() {
    return get("ghcjvm.rts.Fiber", "w", "[J");
  }

  private static FinishedModuleReplay.InvokeOp reserve() {
    return vcall("ghcjvm.rts.Fiber", "reserve", "(II)Z");
  }

  private static FinishedModuleReplay.InvokeOp reserveCurrentSegment() {
    return vcall("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z");
  }

  private static FinishedModuleReplay.InvokeOp reserveFailed() {
    return vcall("ghcjvm.rts.Fiber", "reserveFailed", "()I");
  }

  private static FinishedModuleReplay.InvokeOp popR() {
    return vcall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;");
  }

  private static FinishedModuleReplay.InvokeOp popW() {
    return vcall("ghcjvm.rts.Fiber", "popW", "()J");
  }

  private static FinishedModuleReplay.InvokeOp pushR() {
    return vcall("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V");
  }

  private static FinishedModuleReplay.InvokeOp pushW() {
    return vcall("ghcjvm.rts.Fiber", "pushW", "(J)V");
  }

  private static FinishedModuleReplay.InvokeOp pushInfo() {
    return vcall("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V");
  }

  private static FinishedModuleReplay.InvokeOp applyFrameRef() {
    return scall("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;");
  }

  private static FinishedModuleReplay.InvokeOp applyWord() {
    return scall("ghcjvm.rts.Apply", "applyWord",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I");
  }

  private static FinishedModuleReplay.Binding binding(String entity, String unit, String module,
      String name, String ns, Integer ord, String parent) {
    return new FinishedModuleReplay.Binding(entity, unit, module, name, ns, ord, parent);
  }

  private static FinishedModuleReplay.MethodInfo info(int index,
      FinishedModuleReplay.InfoKind kind, String name, int formal, int inW, int inR,
      int savedW, int savedR, boolean fullWidth) {
    return new FinishedModuleReplay.MethodInfo(
        index, kind, name, formal, inW, inR, savedW, savedR, fullWidth);
  }

  private static FinishedModuleReplay.FinishedMethod method(
      FinishedModuleReplay.Binding binding, String name, int maxLocals,
      List<FinishedModuleReplay.MethodInfo> infos, List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(
        binding, OWNER, name, DESCRIPTOR, DOCHASH, SRCHASH, maxLocals, infos, code);
  }

  /** Ordinary reserve prefix with the untouched failure return. */
  private static List<FinishedModuleReplay.Op> reservePrefix(int words, int refs, String ready) {
    return List.of(aload(1), ldc(words), ldc(refs), reserve(), ifne(ready), aload(1),
        reserveFailed(), ireturn(), label(ready));
  }

  /** Stable-segment reserve prefix with the untouched failure return. */
  private static List<FinishedModuleReplay.Op> stablePrefix(int words, int refs, String ready) {
    return List.of(aload(1), ldc(words), ldc(refs), reserveCurrentSegment(), ifne(ready),
        aload(1), reserveFailed(), ireturn(), label(ready));
  }

  /** Owned resume-edge window publishing the given info index. */
  private static List<FinishedModuleReplay.Op> edgeTo(int index, String owner) {
    return List.of(aload(1), aload(0),
        new FinishedModuleReplay.FieldOp("getfield", owner, "infos", "[Lghcjvm/rts/Info;"),
        ldc(index), aaload(), pushInfo());
  }

  // ------------------------------------------------------------------
  // D-144: frame discipline runs for every frame op.
  // ------------------------------------------------------------------

  private static void d144() {
    FinishedModuleReplay.Binding bank = binding("binding", "u", "M", "v", "v", null, null);
    List<FinishedModuleReplay.MethodInfo> infos =
        List.of(info(0, FinishedModuleReplay.InfoKind.THUNK, "e", 0, 0, 0, 0, 0, false));
    // pushW before a later reserve: the reserve-before-push refusal fires.
    List<FinishedModuleReplay.Op> pushThenReserve = List.of(aload(1), ldcLong(1), pushW(),
        aload(1), ldc(0), ldc(1), reserve(), pop(), ldc(0), ireturn());
    FinishedModuleReplay.FinishedMethod both =
        method(bank, "b0", 2, infos, pushThenReserve);
    expectRefusedContaining("D-144 pushW before reserve refuses",
        () -> FinishedModuleReplay.verify(both, List.of(both)),
        "does not precede the first push");
    // pushW with no reserve at all: the carrier-without-role refusal fires.
    FinishedModuleReplay.FinishedMethod pushOnly = method(bank, "b0", 2, infos,
        List.of(aload(1), ldcLong(7), pushW(), ldc(0), ireturn()));
    expectRefusedContaining("D-144 pushW without reserve refuses",
        () -> FinishedModuleReplay.verify(pushOnly, List.of(pushOnly)),
        "without a reserve or pop role");
    // A bare reserve whose boolean is popped: the failure-return refusal fires.
    FinishedModuleReplay.FinishedMethod bareReserve = method(bank, "b0", 2, infos,
        List.of(aload(1), ldc(0), ldc(1), reserve(), pop(), ldc(0), ireturn()));
    expectRefusedContaining("D-144 bare reserve without failure edge refuses",
        () -> FinishedModuleReplay.verify(bareReserve, List.of(bareReserve)),
        "without a reserve_failed return");
    // A valid reserve+pushR method (the established suite shape) still verifies.
    FinishedModuleReplay.FinishedMethod pushRMethod = method(bank, "b0", 2, infos, List.of(
        aload(1), ldc(0), ldc(1), reserve(), pop(), new FinishedModuleReplay.IfEqOp("s"),
        aload(1), aload(0), pushR(), ldc(0), ireturn(),
        label("s"), aload(1), reserveFailed(), ireturn()));
    expectAccepted("D-144 valid reserve+pushR verifies",
        () -> FinishedModuleReplay.verify(pushRMethod, List.of(pushRMethod)));
    // A valid pop-only resume still verifies.
    FinishedModuleReplay.FinishedMethod popOnly = method(bank, "b0", 2, infos,
        List.of(aload(1), popR(), pop(), ldc(0), ireturn()));
    expectAccepted("D-144 valid pop-only resume verifies",
        () -> FinishedModuleReplay.verify(popOnly, List.of(popOnly)));
  }

  // ------------------------------------------------------------------
  // D-153: pushCompiled keeps its untouched failure edge.
  // ------------------------------------------------------------------

  private static final String PUSH_COMPILED_DESC =
      "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z";

  private static FinishedModuleReplay.InvokeOp pushCompiled() {
    return scall("ghcjvm.rts.CatchFrame", "pushCompiled", PUSH_COMPILED_DESC);
  }

  private static void d153() {
    FinishedModuleReplay.Binding bank = binding("binding", "u", "M", "v", "v", null, null);
    List<FinishedModuleReplay.MethodInfo> infos =
        List.of(info(0, FinishedModuleReplay.InfoKind.THUNK, "e", 0, 0, 0, 0, 0, false));
    // A popped install boolean refuses.
    FinishedModuleReplay.FinishedMethod popped = method(bank, "b0", 4, infos, List.of(
        aload(1), aload(2), aload(3), aload(1),
        get("ghcjvm.rts.Fiber", "mask", "I"), pushCompiled(), pop(), ldc(0), ireturn()));
    expectRefusedContaining("D-153 popped pushCompiled boolean refuses",
        () -> FinishedModuleReplay.verify(popped, List.of(popped)),
        "popped instead of failure-checked");
    // The untouched ifne/reserveFailed/ireturn edge still verifies.
    FinishedModuleReplay.FinishedMethod edged = method(bank, "b0", 4, infos, List.of(
        aload(1), aload(2), aload(3), aload(1),
        get("ghcjvm.rts.Fiber", "mask", "I"), pushCompiled(), ifne("ok"), aload(1),
        reserveFailed(), ireturn(), label("ok"), ldc(0), ireturn()));
    expectAccepted("D-153 pushCompiled with failure edge verifies",
        () -> FinishedModuleReplay.verify(edged, List.of(edged)));
  }

  // ------------------------------------------------------------------
  // D-166: finished-method JSON numbers reject leading zeros and plus.
  // ------------------------------------------------------------------

  private static final String JSON_BINDING =
      "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"v\",\"ns\":\"v\",\"unit\":\"u\"}";
  private static final String JSON_INFO =
      "{\"capture_words_full_width\":false,\"formal_arity\":0,"
          + "\"incoming_r\":0,\"incoming_w\":0,\"index\":0,\"kind\":\"thunk\","
          + "\"name\":\"e\",\"saved_r\":0,\"saved_w\":0}";

  private static String jsonDoc(String code) {
    return "{\"binding\":" + JSON_BINDING + ",\"code\":[" + code + "],"
        + "\"descriptor\":\"(Lghcjvm/rts/Fiber;)I\","
        + "\"doc_sha256\":\"" + "a".repeat(64) + "\","
        + "\"infos\":[" + JSON_INFO + "],\"max_locals\":2,\"method_schema\":1,"
        + "\"name\":\"b0\",\"owner\":\"hs/u/M\",\"profile\":\"mplan-method-v1\","
        + "\"source_sha256\":\"" + "b".repeat(64) + "\"}";
  }

  private static String ldcVal(String raw) {
    return "{\"op\":\"ldc_int\",\"value\":" + raw + "}";
  }

  private static void d166() {
    String tail = ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
    expectRefused("D-166 leading-zero 01 refuses",
        () -> FinishedModuleReplay.decode(jsonDoc(ldcVal("01") + tail)));
    expectRefused("D-166 negative leading-zero -01 refuses",
        () -> FinishedModuleReplay.decode(jsonDoc(ldcVal("-01") + tail)));
    expectRefused("D-166 leading plus refuses",
        () -> FinishedModuleReplay.decode(jsonDoc(ldcVal("+1") + tail)));
    // Zero, negative zero, and a two-digit integer still decode fully.
    for (String raw : List.of("0", "-0", "10")) {
      final String value = raw;
      expectAccepted("D-166 valid number " + value + " decodes",
          () -> FinishedModuleReplay.decode(jsonDoc(ldcVal(value) + tail)));
    }
    // Fractions parse past the number gate (no leading-zero refusal) and
    // fail only at the pre-existing integer-operand gate.
    for (String raw : List.of("0.5", "-0.5", "0.25")) {
      final String value = raw;
      expectRefusedContaining("D-166 fraction " + value + " parses as a number",
          () -> FinishedModuleReplay.decode(jsonDoc(ldcVal(value) + tail)),
          "must be a JSON integer");
    }
  }

  // ------------------------------------------------------------------
  // D-149: bindingId is injective.
  // ------------------------------------------------------------------

  private static void d149() {
    FinishedModuleReplay.Binding base =
        binding("binding", "u", "M", "v", "v", null, null);
    FinishedModuleReplay.Binding nullParent =
        binding("binding", "u", "M", "v", "v", null, null);
    FinishedModuleReplay.Binding stringParent =
        binding("binding", "u", "M", "v", "v", null, "null");
    check("D-149 equal bindings share bindingId",
        FinishedModuleReplay.bindingId(base).equals(
            FinishedModuleReplay.bindingId(nullParent)));
    check("D-149 null parent differs from \"null\" parent",
        !FinishedModuleReplay.bindingId(nullParent).equals(
            FinishedModuleReplay.bindingId(stringParent)));
    FinishedModuleReplay.Binding semiLeft =
        binding("binding", "u", "M", "a;b", "c", null, null);
    FinishedModuleReplay.Binding semiRight =
        binding("binding", "u", "M", "a", "b;c", null, null);
    check("D-149 semicolon shift does not collide",
        !FinishedModuleReplay.bindingId(semiLeft).equals(
            FinishedModuleReplay.bindingId(semiRight)));
    FinishedModuleReplay.Binding slashLeft =
        binding("binding", "u", "M/x", "v", "v", null, null);
    FinishedModuleReplay.Binding slashRight =
        binding("binding", "u", "M", "x/v", "v", null, null);
    check("D-149 slash shift does not collide",
        !FinishedModuleReplay.bindingId(slashLeft).equals(
            FinishedModuleReplay.bindingId(slashRight)));
    // The rendering still joins a scope: equal bindings resolve one scope.
    // This is the established no-payload resume shape with its scope.
    FinishedModuleReplay.MethodInfo entryInfo =
        info(0, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 1, 0, 0, false);
    FinishedModuleReplay.SpineMethodScope scope =
        FinishedModuleReplay.SpineMethodScope.of(base, entryInfo, 0, Set.of(4));
    FinishedModuleReplay.FinishedMethod resume = method(base, "b0", 5, List.of(entryInfo),
        List.of(aload(1), rBank(), ldc(0), aaload(), astore(4), aload(1), popR(), pop(),
            ldc(0), ireturn()));
    expectAccepted("D-149 scope still resolves on an equal binding",
        () -> FinishedModuleReplay.verifyWithSpineScopes(
            resume, List.of(resume), List.of(scope)));
  }

  // ------------------------------------------------------------------
  // D-148: a scheduling-spine scope requires savedW == 0.
  // ------------------------------------------------------------------

  private static FinishedModuleReplay.Binding spineBinding() {
    return binding("binding", "u", "M", "v", "v", null, null);
  }

  private static List<FinishedModuleReplay.Op> spineResumeCode() {
    // The established sparse single-payload shape: bank bind, info pop,
    // one saved pop, then the status return.
    return List.of(aload(1), rBank(), ldc(0), aaload(), astore(7),
        aload(1), popR(), pop(),
        aload(1), popR(), astore(6),
        ldc(0), ireturn());
  }

  private static void d148() {
    FinishedModuleReplay.Binding bank = spineBinding();
    FinishedModuleReplay.MethodInfo savedW1 = info(0,
        FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 1, 1, 1, false);
    FinishedModuleReplay.FinishedMethod resume =
        method(bank, "b0", 8, List.of(savedW1), spineResumeCode());
    FinishedModuleReplay.SpineMethodScope scope =
        FinishedModuleReplay.SpineMethodScope.of(bank, savedW1, List.of(6), Set.of(6, 7),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 7)));
    expectRefusedContaining("D-148 spine scope with savedW=1 refuses",
        () -> FinishedModuleReplay.verifyWithSpineScopes(
            resume, List.of(resume), List.of(scope)),
        "saved lanes disagree");
    // The same shape with savedW=0 keeps passing.
    FinishedModuleReplay.MethodInfo savedW0 = info(0,
        FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 1, 0, 1, false);
    FinishedModuleReplay.FinishedMethod ok =
        method(bank, "b0", 8, List.of(savedW0), spineResumeCode());
    FinishedModuleReplay.SpineMethodScope okScope =
        FinishedModuleReplay.SpineMethodScope.of(bank, savedW0, List.of(6), Set.of(6, 7),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 7)));
    expectAccepted("D-148 spine scope with savedW=0 verifies",
        () -> FinishedModuleReplay.verifyWithSpineScopes(
            ok, List.of(ok), List.of(okScope)));
  }

  // ------------------------------------------------------------------
  // D-167: a function_id resume still names the owner entry.
  // ------------------------------------------------------------------

  private static void d167() {
    FinishedModuleReplay.Binding owner = binding("binding", "u", "M", "f", "v", null, null);
    PrivateInfoContext.LocalKey local =
        new PrivateInfoContext.LocalKey("binding", "v", "t", 0, null);
    PrivateInfoContext.LocalKey fun =
        new PrivateInfoContext.LocalKey("binding", "v", "f", 0, null);
    LexicalInfoContext entry = new LexicalInfoContext(owner, List.of(), 1, 1,
        new LexicalInfoContext.Thunk(local, 0, List.of()), null);
    LexicalInfoContext.Resume badResume =
        new LexicalInfoContext.Resume(5, List.of(LexicalInfoContext.Rep.LIFTED), List.of());
    LexicalInfoContext.Resume goodResume =
        new LexicalInfoContext.Resume(0, List.of(LexicalInfoContext.Rep.LIFTED), List.of());
    LexicalInfoContext bad = new LexicalInfoContext(owner, List.of(0), 2, 2, badResume, fun);
    LexicalInfoContext good = new LexicalInfoContext(owner, List.of(0), 2, 2, goodResume, fun);
    Map<FinishedModuleReplay.Binding, Integer> entries = Map.of(owner, 0);
    expectRefusedContaining("D-167 function_id resume with foreign entry_label refuses",
        () -> LexicalInfoContext.validatePlacement(List.of(entry, bad), entries),
        "entry_label does not name its containing entry");
    expectAccepted("D-167 function_id resume naming the owner entry passes",
        () -> LexicalInfoContext.validatePlacement(List.of(entry, good), entries));
    // A resume dispatching to a reserved member-function label of the same
    // owner is a declared target, not a dangling reference.
    Map<FinishedModuleReplay.Binding, Set<Integer>> members = Map.of(owner, Set.of(5));
    expectAccepted("D-167 function_id resume naming a member entry passes",
        () -> LexicalInfoContext.validatePlacement(List.of(entry, bad), entries, members));
  }

  // ------------------------------------------------------------------
  // D-156: the exact build drops every context except a refused list.
  // ------------------------------------------------------------------

  private static FinishedModuleReplay.Binding helloId(String unit, String module, String name) {
    return binding("binding", unit, module, name, "v", null, null);
  }

  private static List<FinishedModuleReplay.FinishedMethod> helloMethods() throws Exception {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (int n = 0; n < 5; n++) {
      Path vector = Path.of(
          "tests/e2e/fixtures-finished-method/hello-tail-methods/b" + n + ".json");
      methods.add(FinishedModuleReplay.decode(
          Files.readString(vector, StandardCharsets.UTF_8)));
    }
    return List.copyOf(methods);
  }

  private static ModuleCodeWriter.ModuleSpec helloSpec(
      List<FinishedModuleReplay.FinishedMethod> methods) {
    return new ModuleCodeWriter.ModuleSpec("hs.main.Main", methods,
        List.of(helloId("main", "Main", "main2"), helloId("main", "Main", "main1"),
            helloId("main", "Main", "main"), helloId("main", "Main", "main4"),
            helloId("main", ":Main", "main")),
        List.of(helloId("ghc-internal", "GHC.Internal.CString", "unpackCString#"),
            helloId("ghc-internal", "GHC.Internal.IO.Handle.Text", "hPutStr2"),
            helloId("ghc-internal", "GHC.Internal.TopHandler", "runMainIO1")),
        List.of(helloId("main", "Main", "main3"),
            helloId("ghc-internal", "GHC.Internal.IO.Handle.FD", "stdout"),
            helloId("main", "Main", "main2"),
            helloId("ghc-internal", "GHC.Internal.Types", "True")),
        List.of(helloId("main", "Main", "$trModule2"), helloId("main", "Main", "$trModule4"),
            helloId("main", "Main", "main3"), helloId("main", "Main", "$trModule3"),
            helloId("main", "Main", "$trModule1"), helloId("main", "Main", "$trModule")),
        4);
  }

  private static ModuleCodeWriter.ModuleSpec helloFull(
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos,
      List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      List<FinishedModuleReplay.SpineMethodScope> spineScopes,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    ModuleCodeWriter.ModuleSpec base = helloSpec(methods);
    return new ModuleCodeWriter.ModuleSpec(base.ownerBinaryName(), base.methods(),
        base.methodBindings(), base.imports(), base.statics(), base.dataBindings(),
        base.entryLabel(), null, List.of(), privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts, algebraicInfos, localFunctionInfos, spineScopes,
        capturedThunkInfos, List.of());
  }

  private static void d156() throws Exception {
    List<FinishedModuleReplay.FinishedMethod> methods = helloMethods();
    ModuleCodeWriter.ModuleSpec base = helloSpec(methods);
    expectAccepted("D-156 exact build of the five-method spec still emits",
        () -> ModuleCodeWriter.build(base));
    // One representative non-empty list per dropped context refuses.
    FinishedModuleReplay.Binding owner = helloId("main", "Main", "main");
    PrivateInfoContext.LocalKey local =
        new PrivateInfoContext.LocalKey("binding", "v", "t", 0, null);
    List<LexicalInfoContext> lexical = List.of(new LexicalInfoContext(owner, List.of(), 1, 1,
        new LexicalInfoContext.Thunk(local, 0, List.of()), null));
    List<BodyLiteralContext> literals = List.of(new BodyLiteralContext(0, "00",
        List.of(new BodyLiteralContext.Use(owner, 0, List.of(0)))));
    List<ConstructorLayoutContext> layouts = List.of(new ConstructorLayoutContext(
        binding("constructor", "u", "M", "C", "d", null, null), 0, List.of("lifted")));
    List<AlgebraicInfoContext> algebraic = List.of(new AlgebraicInfoContext(owner, 1, 1,
        List.of(new AlgebraicInfoContext.PathStep("let_rhs", null)),
        new AlgebraicInfoContext.Resume(0, List.of("lifted"), List.of())));
    List<LocalFunctionInfoContext> locals = List.of(new LocalFunctionInfoContext(owner, local,
        List.of(new LocalFunctionInfoContext.PathStep("let_body", null, null)), 1, 1, 1,
        List.of("lifted"), List.of("lifted"), List.of(), List.of(), List.of(), 0, 1));
    List<FinishedModuleReplay.SpineMethodScope> scopes = List.of(
        new FinishedModuleReplay.SpineMethodScope("owner", "entry", 0, Set.of(), List.of(),
            List.of()));
    List<CapturedThunkInfoContext> captured =
        List.of(new CapturedThunkInfoContext(owner, 1));
    expectRefusedContaining("D-156 exact build refuses lexical contexts",
        () -> ModuleCodeWriter.build(helloFull(methods, List.of(), lexical, List.of(),
            List.of(), List.of(), List.of(), List.of(), List.of())),
        "require the collection writer");
    // A body-literal pool without lexical contexts refuses at spec-join
    // validation, before emission.
    expectRefusedContaining("D-156 exact build refuses body literals",
        () -> ModuleCodeWriter.build(helloFull(methods, List.of(), List.of(), literals,
            List.of(), List.of(), List.of(), List.of(), List.of())),
        "body literal pool requires lexical-info contexts");
    // Bare constructor layouts refuse at spec-join validation; layouts
    // with a matching constructor table reach the exact-build refusal.
    expectRefusedContaining("D-156 exact build refuses unmatched constructor layouts",
        () -> ModuleCodeWriter.build(helloFull(methods, List.of(), List.of(), List.of(),
            layouts, List.of(), List.of(), List.of(), List.of())),
        "constructor layout rows do not match constructor table size");
    ModuleCodeWriter.ModuleSpec baseSpec = helloSpec(methods);
    ModuleCodeWriter.ModuleSpec layoutsWithTable = new ModuleCodeWriter.ModuleSpec(
        baseSpec.ownerBinaryName(), baseSpec.methods(), baseSpec.methodBindings(),
        baseSpec.imports(), baseSpec.statics(), baseSpec.dataBindings(),
        baseSpec.entryLabel(), null, List.of(layouts.get(0).identity()), List.of(),
        List.of(), List.of(), layouts, List.of(), List.of(), List.of(), List.of(),
        List.of());
    expectRefusedContaining("D-156 exact build refuses constructor layouts",
        () -> ModuleCodeWriter.build(layoutsWithTable),
        "require the collection writer");
    expectRefusedContaining("D-156 exact build refuses algebraic contexts",
        () -> ModuleCodeWriter.build(helloFull(methods, List.of(), List.of(), List.of(),
            List.of(), algebraic, List.of(), List.of(), List.of())),
        "algebraic public owner must be");
    expectRefusedContaining("D-156 exact build refuses local-function contexts",
        () -> ModuleCodeWriter.build(helloFull(methods, List.of(), List.of(), List.of(),
            List.of(), List.of(), locals, List.of(), List.of())),
        "labels are not dense");
    expectRefusedContaining("D-156 exact build refuses spine scopes",
        () -> ModuleCodeWriter.build(helloFull(methods, List.of(), List.of(), List.of(),
            List.of(), List.of(), List.of(), scopes, List.of())),
        "require the collection writer");
    expectRefusedContaining("D-156 exact build refuses captured thunks",
        () -> ModuleCodeWriter.build(helloFull(methods, List.of(), List.of(), List.of(),
            List.of(), List.of(), List.of(), List.of(), captured)),
        "require the collection writer");
  }

  // ------------------------------------------------------------------
  // D-155: a one-resume spine is a scheduling group.
  // ------------------------------------------------------------------

  private static FinishedModuleReplay.FinishedMethod schedulingEntry(
      FinishedModuleReplay.Binding bank, String owner) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(reservePrefix(0, 1, "ok"));
    code.addAll(edgeTo(1, owner));
    code.addAll(List.of(ldc(0), ireturn()));
    return method(bank, "b0", 2,
        List.of(info(0, FinishedModuleReplay.InfoKind.FUNCTION, "e", 1, 0, 0, 0, 0, false)),
        List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod schedulingResume(
      FinishedModuleReplay.Binding bank) {
    FinishedModuleReplay.MethodInfo resumeInfo = info(1,
        FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 1, 0, 1, false);
    return method(bank, "b1", 8, List.of(resumeInfo), List.of(aload(1), rBank(), ldc(0),
        aaload(), astore(7), aload(1), popR(), pop(), aload(1), popR(), astore(6), ldc(0),
        ireturn()));
  }

  private static FinishedModuleReplay.SpineMethodScope schedulingScope(
      FinishedModuleReplay.Binding bank, FinishedModuleReplay.MethodInfo resumeInfo) {
    return FinishedModuleReplay.SpineMethodScope.of(bank, resumeInfo, List.of(6),
        Set.of(6, 7), List.of(new FinishedModuleReplay.IncomingBinding("ref", 7)));
  }

  private static ModuleCodeWriter.ModuleSpec collectionSpec(
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<FinishedModuleReplay.Binding> bindings, int entryLabel,
      List<FinishedModuleReplay.SpineMethodScope> scopes,
      List<FinishedModuleReplay.Binding> constructorBindings) {
    return new ModuleCodeWriter.ModuleSpec("hs.u.M", methods, bindings, List.of(),
        List.of(), List.of(), entryLabel, null, constructorBindings, List.of(), List.of(),
        List.of(), List.of(), List.of(), List.of(), scopes, List.of(), List.of());
  }

  private static void d155() {
    FinishedModuleReplay.Binding bank = spineBinding();
    FinishedModuleReplay.FinishedMethod resume = schedulingResume(bank);
    FinishedModuleReplay.SpineMethodScope scope =
        schedulingScope(bank, resume.infos().get(0));
    List<FinishedModuleReplay.Binding> bindings = List.of(bank, bank);
    // The ordinary pair without scopes builds through the legacy pair lane.
    FinishedModuleReplay.FinishedMethod plainEntry = method(bank, "b0", 2,
        List.of(info(0, FinishedModuleReplay.InfoKind.FUNCTION, "e", 1, 0, 0, 0, 0, false)),
        List.of(ldc(0), ireturn()));
    FinishedModuleReplay.FinishedMethod plainResume = method(bank, "b1", 2,
        List.of(
            info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 1, 0, 0, 0, false)),
        List.of(aload(1), popR(), pop(), ldc(0), ireturn()));
    ModuleCodeWriter.ModuleSpec plain = collectionSpec(
        List.of(plainEntry, plainResume), bindings, 0, List.of(), List.of());
    expectAccepted("D-155 ordinary pair builds through checkEntryResumePair",
        () -> ModuleCodeWriter.buildCollection(plain));
    // A two-FUNCTION mutant refuses at the pair-role gate, proving the lane.
    FinishedModuleReplay.FinishedMethod secondFunction = method(bank, "b1", 2,
        List.of(info(1, FinishedModuleReplay.InfoKind.FUNCTION, "f", 1, 0, 0, 0, 0, false)),
        List.of(ldc(0), ireturn()));
    ModuleCodeWriter.ModuleSpec twoFunctions = collectionSpec(
        List.of(plainEntry, secondFunction), bindings, 0, List.of(), List.of());
    expectRefusedContaining("D-155 two-FUNCTION pair refuses at the pair role",
        () -> ModuleCodeWriter.buildCollection(twoFunctions), "FUNCTION plus resume");
    // The same entry/resume pair with a naming scope builds as a schedule.
    FinishedModuleReplay.FinishedMethod entry = schedulingEntry(bank, OWNER);
    ModuleCodeWriter.ModuleSpec scheduled = collectionSpec(
        List.of(entry, resume), bindings, 0, List.of(scope), List.of());
    expectAccepted("D-155 one-resume spine builds as a scheduling group",
        () -> ModuleCodeWriter.buildCollection(scheduled));
    // The scheduling shape without its scope refuses: a scope-less pair is
    // not a schedule, and this edged pair is not a legacy pair either.
    ModuleCodeWriter.ModuleSpec unscoped = collectionSpec(
        List.of(entry, resume), bindings, 0, List.of(), List.of());
    expectRefused("D-155 edged pair without a scope refuses",
        () -> ModuleCodeWriter.buildCollection(unscoped));
  }

  // ------------------------------------------------------------------
  // D-145: the boxed-Double entry requires the reserve failure window.
  // ------------------------------------------------------------------

  private static FinishedModuleReplay.FinishedMethod doubleEntry(
      FinishedModuleReplay.Binding bank, boolean popReserve) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(List.of(aload(1), rBank(), ldc(0),
        aaload(), new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1"),
        get("ghcjvm.rts.Con$W1", "w0", "J"), lstore(2)));
    code.addAll(List.of(aload(1), ldc(0), ldc(1), reserve()));
    if (popReserve) {
      code.add(pop());
    } else {
      code.addAll(List.of(ifne("ok"), aload(1), reserveFailed(), ireturn(), label("ok")));
    }
    code.addAll(edgeTo(1, OWNER));
    code.addAll(List.of(aload(1), aload(1), rBank(), ldc(1), aaload(), ldcLong(7),
        applyWord(), ireturn()));
    return method(bank, "b0", 4,
        List.of(info(0, FinishedModuleReplay.InfoKind.THUNK, "e", 0, 0, 0, 0, 0, false)),
        List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod doubleResume(
      FinishedModuleReplay.Binding bank) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(
        stablePrefix(0, 4, "ready"));
    code.addAll(List.of(aload(1), popR(), pop()));
    code.addAll(List.of(aload(1), aload(1), rBank(), ldc(0), aaload(), pushR()));
    code.addAll(List.of(aload(1), aload(0), pushR()));
    code.addAll(List.of(aload(1), applyFrameRef(), pushInfo()));
    code.addAll(List.of(aload(1), applyFrameRef(), pushInfo()));
    code.addAll(List.of(aload(1), aload(0), ldcLong(11), applyWord(), ireturn()));
    return method(bank, "b1", 2,
        List.of(info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 0,
            false)),
        List.copyOf(code));
  }

  private static void d145() {
    FinishedModuleReplay.Binding bank = spineBinding();
    List<FinishedModuleReplay.Binding> bindings = List.of(bank, bank);
    FinishedModuleReplay.FinishedMethod resume = doubleResume(bank);
    // The popped-reserve entry is refused before emission.
    ModuleCodeWriter.ModuleSpec popped = collectionSpec(
        List.of(doubleEntry(bank, true), resume), bindings, 0, List.of(), List.of());
    // The static cell join needs the entry binding for the THUNK CAF.
    ModuleCodeWriter.ModuleSpec poppedCaf = withStatics(popped, List.of(bank));
    expectRefusedContaining("D-145 boxed-Double entry with popped reserve refuses",
        () -> ModuleCodeWriter.buildCollection(poppedCaf), "failure branch");
    // The valid boxed-Double entry still builds.
    ModuleCodeWriter.ModuleSpec valid = collectionSpec(
        List.of(doubleEntry(bank, false), resume), bindings, 0, List.of(), List.of());
    expectAccepted("D-145 valid boxed-Double entry builds",
        () -> ModuleCodeWriter.buildCollection(withStatics(valid, List.of(bank))));
  }

  private static ModuleCodeWriter.ModuleSpec withStatics(
      ModuleCodeWriter.ModuleSpec spec, List<FinishedModuleReplay.Binding> statics) {
    return new ModuleCodeWriter.ModuleSpec(spec.ownerBinaryName(), spec.methods(),
        spec.methodBindings(), spec.imports(), statics, spec.dataBindings(),
        spec.entryLabel(), null, spec.constructorBindings(), spec.privateInfos(),
        spec.lexicalInfos(), spec.bodyLiterals(), spec.constructorLayouts(),
        spec.algebraicInfos(), spec.localFunctionInfos(), spec.spineScopes(),
        spec.capturedThunkInfos(), spec.mainGroupInfos());
  }

  // ------------------------------------------------------------------
  // D-150: the boxed-word reserve window pins the single reserve.
  // ------------------------------------------------------------------

  private static FinishedModuleReplay.FinishedMethod wordCallEntry(
      FinishedModuleReplay.Binding bank, boolean doubleReserve) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>();
    if (doubleReserve) {
      // A first (9, 9) reserve whose boolean is popped, ahead of the real one.
      code.addAll(
          List.of(aload(1), ldc(9), ldc(9), reserve(), pop()));
    }
    code.addAll(
        List.of(aload(1), ldc(0), ldc(1), reserve(), ifne("ok"), aload(1), reserveFailed(),
            ireturn(), label("ok")));
    code.addAll(edgeTo(1, OWNER));
    code.addAll(List.of(aload(1), aload(0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "statics",
            "[Ljava/lang/Object;"),
        ldc(0), aaload(), ldcLong(9), applyWord(), ireturn()));
    return method(bank, "b0", 2,
        List.of(info(0, FinishedModuleReplay.InfoKind.THUNK, "e", 0, 0, 0, 0, 0, false)),
        List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod wordCallResume(
      FinishedModuleReplay.Binding bank) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(
        stablePrefix(0, 0, "ready"));
    code.addAll(List.of(aload(1), popR(), pop()));
    code.addAll(List.of(aload(1), wBank(), ldc(0), laload(), lstore(2)));
    code.addAll(List.of(new FinishedModuleReplay.NewOp("ghcjvm.rts.Con$W1"),
        new FinishedModuleReplay.DupOp(), aload(0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "cons", "[Lghcjvm/rts/Info;"),
        ldc(0), aaload(), lload(2),
        new FinishedModuleReplay.InvokeOp("invokespecial", "ghcjvm.rts.Con$W1", "<init>",
            "(Lghcjvm/rts/Info;J)V")));
    code.addAll(List.of(aload(1), ldcLong(16),
        scall("ghcjvm.rts.AllocationCharge", "chargeAfterSuccess",
            "(Lghcjvm/rts/Fiber;J)V")));
    code.addAll(List.of(astore(4)));
    code.addAll(List.of(aload(1), rBank(), ldc(0), aload(4), aastore()));
    code.addAll(List.of(ldc(1), ireturn()));
    return method(bank, "b1", 5,
        List.of(info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 1, 0, 0, 0,
            false)),
        List.copyOf(code));
  }

  /**
   * A doubled entry whose first (9, 9) reserve carries its own intact
   * failure window ahead of the real (0, 1) reserve: both operand
   * windows and both failure branches are well-formed, so only the
   * single-reserve gate refuses it.
   */
  private static FinishedModuleReplay.FinishedMethod wordCallEntryIntactDouble(
      FinishedModuleReplay.Binding bank) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(List.of(aload(1), ldc(9), ldc(9),
        reserve(), ifne("ok1"), aload(1), reserveFailed(), ireturn(), label("ok1")));
    code.addAll(
        List.of(aload(1), ldc(0), ldc(1), reserve(), ifne("ok"), aload(1), reserveFailed(),
            ireturn(), label("ok")));
    code.addAll(edgeTo(1, OWNER));
    code.addAll(List.of(aload(1), aload(0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "statics",
            "[Ljava/lang/Object;"),
        ldc(0), aaload(), ldcLong(9), applyWord(), ireturn()));
    return method(bank, "b0", 2,
        List.of(info(0, FinishedModuleReplay.InfoKind.THUNK, "e", 0, 0, 0, 0, 0, false)),
        List.copyOf(code));
  }

  private static void d150() {
    FinishedModuleReplay.Binding bank = spineBinding();
    List<FinishedModuleReplay.Binding> bindings = List.of(bank, bank);
    FinishedModuleReplay.Binding con =
        binding("constructor", "ghc-internal", "GHC.Internal.Types", "I#", "d", null, null);
    FinishedModuleReplay.FinishedMethod resume = wordCallResume(bank);
    // A first (9, 9) reserve ahead of the (0, 1) reserve is refused.
    ModuleCodeWriter.ModuleSpec doubled = collectionSpec(
        List.of(wordCallEntry(bank, true), resume), bindings, 0, List.of(), List.of(con));
    expectRefusedContaining("D-150 boxed-word entry with two reserves refuses",
        () -> ModuleCodeWriter.buildCollection(withStatics(doubled, List.of(bank))),
        "boxed-word-call entry");
    // Two intact reserves are refused by the single-reserve gate alone:
    // both windows and both failure branches are well-formed.
    ModuleCodeWriter.ModuleSpec intactDoubled = collectionSpec(
        List.of(wordCallEntryIntactDouble(bank), resume), bindings, 0, List.of(),
        List.of(con));
    expectRefusedContaining("D-150 boxed-word entry with two intact reserves refuses",
        () -> ModuleCodeWriter.buildCollection(withStatics(intactDoubled, List.of(bank))),
        "boxed-word-call entry");
    // The single-reserve entry still builds.
    ModuleCodeWriter.ModuleSpec valid = collectionSpec(
        List.of(wordCallEntry(bank, false), resume), bindings, 0, List.of(), List.of(con));
    expectAccepted("D-150 valid boxed-word entry builds",
        () -> ModuleCodeWriter.buildCollection(withStatics(valid, List.of(bank))));
  }

  // ------------------------------------------------------------------
  // D-165: the boxed-word W1 read bounds its lstore slot.
  // ------------------------------------------------------------------

  private static FinishedModuleReplay.FinishedMethod wordCaseEntry(
      FinishedModuleReplay.Binding bank) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(reservePrefix(0, 1, "ok"));
    code.addAll(edgeTo(1, OWNER));
    code.addAll(List.of(ldc(0), ireturn()));
    return method(bank, "b0", 2,
        List.of(info(0, FinishedModuleReplay.InfoKind.THUNK, "e", 0, 0, 0, 0, 0, false)),
        List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod wordCaseFirstResume(
      FinishedModuleReplay.Binding bank, int w1Slot) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(
        stablePrefix(0, 0, "ready"));
    code.addAll(List.of(aload(1), popR(), pop()));
    code.addAll(List.of(aload(1), rBank(), ldc(0), aaload(),
        new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1"),
        get("ghcjvm.rts.Con$W1", "w0", "J"), lstore(w1Slot)));
    code.addAll(edgeTo(2, OWNER));
    code.addAll(List.of(ldc(0), ireturn()));
    return method(bank, "b1", 4,
        List.of(info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "r", 1, 0, 1, 0, 0,
            false)),
        List.copyOf(code));
  }

  private static FinishedModuleReplay.FinishedMethod wordCaseTerminalResume(
      FinishedModuleReplay.Binding bank) {
    List<FinishedModuleReplay.Op> code = new ArrayList<>(
        List.of(aload(1), popR(), pop(), aload(1), popW(), lstore(2), aload(1), wBank(),
            ldc(0), lload(2), lastore()));
    code.addAll(List.of(aload(1), rBank(), ldc(0), aaload(),
        new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1"),
        get("ghcjvm.rts.Con$W1", "w0", "J"), lstore(4)));
    code.addAll(List.of(ldc(0), ireturn()));
    return method(bank, "b2", 6,
        List.of(info(2, FinishedModuleReplay.InfoKind.RETURN_POINT, "t", 1, 0, 1, 1, 0,
            false)),
        List.copyOf(code));
  }

  private static ModuleCodeWriter.ModuleSpec wordCaseSpec(
      FinishedModuleReplay.Binding bank, int w1Slot) {
    List<FinishedModuleReplay.Binding> bindings = List.of(bank, bank, bank);
    ModuleCodeWriter.ModuleSpec spec = collectionSpec(
        List.of(wordCaseEntry(bank), wordCaseFirstResume(bank, w1Slot),
            wordCaseTerminalResume(bank)),
        bindings, 0, List.of(), List.of());
    return withStatics(spec, List.of(bank));
  }

  private static void d165() {
    FinishedModuleReplay.Binding bank = spineBinding();
    expectAccepted("D-165 valid boxed-word W1 read builds",
        () -> ModuleCodeWriter.buildCollection(wordCaseSpec(bank, 2)));
    expectRefusedContaining("D-165 W1 read into lstore 0 refuses",
        () -> ModuleCodeWriter.buildCollection(wordCaseSpec(bank, 0)),
        "incoming W1 read");
    expectRefusedContaining("D-165 W1 read into lstore 1 refuses",
        () -> ModuleCodeWriter.buildCollection(wordCaseSpec(bank, 1)),
        "incoming W1 read");
    expectRefusedContaining("D-165 W1 read past maxLocals refuses",
        () -> ModuleCodeWriter.buildCollection(wordCaseSpec(bank, 9)),
        "incoming W1 read");
    // The last slot (maxLocals - 1) cannot hold the two-wide long:
    // slot 3 with maxLocals 4 needs the out-of-range slot 4.
    expectRefusedContaining("D-165 W1 read into the last slot refuses",
        () -> ModuleCodeWriter.buildCollection(wordCaseSpec(bank, 3)),
        "incoming W1 read");
  }

  // ------------------------------------------------------------------
  // D-160: a factory stage store may not replace the captured bank array.
  // ------------------------------------------------------------------

  private static FinishedModuleReplay.InvokeOp captureRefs() {
    return scall("ghcjvm.rts.HeapClosureOps", "captureRefs",
        "([Ljava/lang/Object;I)[Ljava/lang/Object;");
  }

  private static FinishedModuleReplay.InvokeOp ofRef1() {
    return scall("ghcjvm.rts.Thunk", "ofRef1",
        "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;");
  }

  private static FinishedModuleReplay.InvokeOp ofWord1Ref1() {
    return scall("ghcjvm.rts.Thunk", "ofWord1Ref1",
        "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;");
  }

  private static LexicalInfoContext lexicalCaller() {
    return new LexicalInfoContext(spineBinding(), List.of(0), 1, 1,
        new LexicalInfoContext.Resume(0, List.of(LexicalInfoContext.Rep.LIFTED), List.of()),
        null);
  }

  private static LexicalInfoContext lexicalTargetRef1() {
    PrivateInfoContext.LocalKey local =
        new PrivateInfoContext.LocalKey("binding", "v", "t", 0, null);
    PrivateInfoContext.LocalKey ref =
        new PrivateInfoContext.LocalKey("binding", "v", "r", 0, null);
    return new LexicalInfoContext(spineBinding(), List.of(1), 2, 2,
        new LexicalInfoContext.Thunk(local, 0,
            List.of(new LexicalInfoContext.Slot(ref, LexicalInfoContext.Rep.LIFTED))),
        null);
  }

  private static FinishedModuleReplay.FinishedMethod lexicalEntry() {
    return method(spineBinding(), "b0", 2,
        List.of(info(0, FinishedModuleReplay.InfoKind.FUNCTION, "e", 1, 0, 0, 0, 0, false)),
        List.of(label("b0"), aload(1), ldc(0), ldc(0), reserve(), ifne("ok0"), aload(1),
            reserveFailed(), ireturn(), label("ok0"), ldc(0), ireturn()));
  }

  private static FinishedModuleReplay.FinishedMethod lexicalTarget(int formal, int inW,
      int inR, int savedW, int savedR, boolean fullWidth) {
    return method(spineBinding(), "b2", 2,
        List.of(info(2, FinishedModuleReplay.InfoKind.THUNK, "t", formal, inW, inR, savedW,
            savedR, fullWidth)),
        List.of(label("b2"), aload(1), ldc(0), ldc(0), reserve(), ifne("ok2"), aload(1),
            reserveFailed(), ireturn(), label("ok2"), ldc(0), ireturn()));
  }

  private static List<FinishedModuleReplay.Op> lexicalCallerPrefix() {
    return List.of(label("b1"), aload(1), ldc(0), ldc(0), reserveCurrentSegment(),
        ifne("ok1"), aload(1), reserveFailed(), ireturn(), label("ok1"), aload(1), popR(),
        pop());
  }

  private static List<FinishedModuleReplay.Op> ofRef1Window(int scratch, int result) {
    return List.of(astore(scratch), aload(0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        ldc(2), aaload(), aload(scratch), ofRef1(), astore(result));
  }

  private static List<FinishedModuleReplay.Op> ofWord1Ref1Window(int scratch, int word,
      int result) {
    return List.of(astore(scratch), aload(0),
        new FinishedModuleReplay.FieldOp("getfield", OWNER, "infos", "[Lghcjvm/rts/Info;"),
        ldc(2), aaload(), lload(word), aload(scratch), ofWord1Ref1(), astore(result));
  }

  private static List<FinishedModuleReplay.Op> captureWindow(int slot) {
    return List.of(aload(1), rBank(), ldc(1), captureRefs(), astore(slot));
  }

  private static void verifyLexicalCaller(FinishedModuleReplay.FinishedMethod caller,
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<LexicalInfoContext> contexts) {
    FinishedModuleReplay.verify(caller, methods, List.of(), contexts, List.of(),
        List.of());
  }

  // Note [D-160 distinct result slot]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // ofWord1Ref1Window loads its word with lload(4), a wide local that
  // occupies slots 4 AND 5 (JVMS 2.6.1).  A result slot of 5 therefore
  // aliased the high half of that wide slot, and checkLocalFrameOverlap
  // rightly refuses "narrow slot 5 splits wide slot 4".  The "distinct
  // local verifies" leg uses result slot 6 (max_locals = 7), which
  // overlaps neither half.  The overlap case is pinned by the D-160
  // replay-overlap triad.
  private static void d160() {
    // ofRef1: the scratch stage reusing the captureRefs local refuses.
    {
      List<FinishedModuleReplay.Op> code = new ArrayList<>(lexicalCallerPrefix());
      code.addAll(captureWindow(2));
      code.addAll(ofRef1Window(2, 3));
      code.addAll(List.of(ldc(0), ireturn()));
      FinishedModuleReplay.FinishedMethod caller =
          method(spineBinding(), "b1", 5, List.of(
              info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 0,
                  false)),
              List.copyOf(code));
      List<FinishedModuleReplay.FinishedMethod> methods =
          List.of(lexicalEntry(), caller, lexicalTarget(1, 0, 1, 0, 1, false));
      List<LexicalInfoContext> contexts = List.of(lexicalCaller(), lexicalTargetRef1());
      expectRefusedContaining("D-160 ofRef1 stage on the capture local refuses",
          () -> verifyLexicalCaller(caller, methods, contexts), "captured bank array local");
    }
    // ofRef1: a distinct scratch slot still verifies.
    {
      List<FinishedModuleReplay.Op> code = new ArrayList<>(lexicalCallerPrefix());
      code.addAll(ofRef1Window(3, 4));
      code.addAll(List.of(ldc(0), ireturn()));
      FinishedModuleReplay.FinishedMethod caller =
          method(spineBinding(), "b1", 6, List.of(
              info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 0,
                  false)),
              List.copyOf(code));
      List<FinishedModuleReplay.FinishedMethod> methods =
          List.of(lexicalEntry(), caller, lexicalTarget(1, 0, 1, 0, 1, false));
      List<LexicalInfoContext> contexts = List.of(lexicalCaller(), lexicalTargetRef1());
      expectAccepted("D-160 ofRef1 stage on a distinct local verifies",
          () -> verifyLexicalCaller(caller, methods, contexts));
    }
    // ofWord1Ref1 counterpart: the scratch stage reusing the capture local refuses.
    PrivateInfoContext.LocalKey word =
        new PrivateInfoContext.LocalKey("binding", "v", "w", 0, null);
    PrivateInfoContext.LocalKey ref =
        new PrivateInfoContext.LocalKey("binding", "v", "r", 0, null);
    PrivateInfoContext.LocalKey local =
        new PrivateInfoContext.LocalKey("binding", "v", "t", 0, null);
    LexicalInfoContext target11 = new LexicalInfoContext(spineBinding(), List.of(1), 2, 2,
        new LexicalInfoContext.Thunk(local, 0,
            List.of(new LexicalInfoContext.Slot(word, LexicalInfoContext.Rep.INT),
                new LexicalInfoContext.Slot(ref, LexicalInfoContext.Rep.LIFTED))),
        null);
    {
      List<FinishedModuleReplay.Op> code = new ArrayList<>(lexicalCallerPrefix());
      code.addAll(captureWindow(2));
      code.addAll(ofWord1Ref1Window(2, 4, 3));
      code.addAll(List.of(ldc(0), ireturn()));
      FinishedModuleReplay.FinishedMethod caller =
          method(spineBinding(), "b1", 7, List.of(
              info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 0,
                  false)),
              List.copyOf(code));
      List<FinishedModuleReplay.FinishedMethod> methods =
          List.of(lexicalEntry(), caller, lexicalTarget(2, 1, 1, 1, 1, true));
      List<LexicalInfoContext> contexts = List.of(lexicalCaller(), target11);
      expectRefusedContaining("D-160 ofWord1Ref1 stage on the capture local refuses",
          () -> verifyLexicalCaller(caller, methods, contexts), "captured bank array local");
    }
    {
      List<FinishedModuleReplay.Op> code = new ArrayList<>(lexicalCallerPrefix());
      code.addAll(ofWord1Ref1Window(3, 4, 5));
      code.addAll(List.of(ldc(0), ireturn()));
      FinishedModuleReplay.FinishedMethod caller =
          method(spineBinding(), "b1", 7, List.of(
              info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 0,
                  false)),
              List.copyOf(code));
      List<FinishedModuleReplay.FinishedMethod> methods =
          List.of(lexicalEntry(), caller, lexicalTarget(2, 1, 1, 1, 1, true));
      List<LexicalInfoContext> contexts = List.of(lexicalCaller(), target11);
      expectRefusedContaining("D-160 ofWord1Ref1 result aliasing wide lload high half refuses",
          () -> verifyLexicalCaller(caller, methods, contexts), "splits wide slot");
    }
    {
      List<FinishedModuleReplay.Op> code = new ArrayList<>(lexicalCallerPrefix());
      // See Note [D-160 distinct result slot].
      code.addAll(ofWord1Ref1Window(3, 4, 6));
      code.addAll(List.of(ldc(0), ireturn()));
      FinishedModuleReplay.FinishedMethod caller =
          method(spineBinding(), "b1", 7, List.of(
              info(1, FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 1, 0, 1, 0, 0,
                  false)),
              List.copyOf(code));
      List<FinishedModuleReplay.FinishedMethod> methods =
          List.of(lexicalEntry(), caller, lexicalTarget(2, 1, 1, 1, 1, true));
      List<LexicalInfoContext> contexts = List.of(lexicalCaller(), target11);
      expectAccepted("D-160 ofWord1Ref1 stage on a distinct local verifies",
          () -> verifyLexicalCaller(caller, methods, contexts));
    }
  }

  // ------------------------------------------------------------------
  // Entry point.
  // ------------------------------------------------------------------

  /** Runs every defect leg; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) throws Exception {
    d144();
    d153();
    d166();
    d149();
    d148();
    d167();
    d156();
    d155();
    d145();
    d150();
    d165();
    d160();
    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
