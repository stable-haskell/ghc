// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import ghcjvm.compiler.Admission;
import ghcjvm.compiler.FrameBridge;
import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.PlanBridge;
import ghcjvm.compiler.PlanCollectionBridge;
import ghcjvm.compiler.WorkerBridge;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Actual {@code Codegen.entryFrame} consumer coverage for the Goal29 v1.11
 * non-tail-call frame adapter ({@link PlanFrame111}).
 *
 * <p>The boundary check proves the replayed bytes; this check proves the
 * real consumer honors them: the provided Haskell-owned pair is retained,
 * the caller block lanes take the provided entry Info, the fresh resume
 * block lanes take the provided resume Info, a helper-only {@link
 * PlanFrame111#receipt} without both-halves replay yields no frame
 * receipt (helper receipt never proves ownership), and final callee ABI
 * violations (non-FUNCTION target, non-unary lanes) refuse.
 *
 * <p>It further pins the corrected consumer boundary: a pair whose body
 * and admission workers consistently name another worker still verifies
 * yet refuses at the consumer ({@code is not the admitted caller}); a
 * pair with only the entry admission worker renamed refuses at verify
 * and surfaces through the consumer as {@code frame pair refused};
 * caller REF and VOID lane shapes refuse against the supplied entry Info
 * ({@code differs from supplied entry info}); the fresh resume block is
 * owned by the admitted caller even when the owner cursor is stolen; and
 * the real {@code compile} retains the frame in both binding orders
 * (caller-first and callee-first). Lane assertions read the decoded
 * {@code pair.entryInfo()}/{@code pair.resumeInfo()} values, never Java
 * constants.
 *
 * <p>{@code Codegen} is package-private to {@code ghcjvm.compiler}, so
 * this check drives it through reflection; every assertion reads the
 * consumer's real post-conditions (retained pair, block lanes, receipt,
 * refusal text), never the reflection scaffolding itself. The valid
 * document below is the frozen entry/resume template pair, duplicated
 * here so this file stays disjoint from the boundary check.
 */
public final class PlanFrame111EntryConsumerCheck {
  private PlanFrame111EntryConsumerCheck() {}

  private static int checks;
  private static int failures;

  private static final String D = "d".repeat(64);
  private static final String S = "e".repeat(64);
  private static final String WORKER =
      "{\"module\":\"Main\",\"name\":\"caller\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String METHOD = "{\"name\":\"b7\",\"owner\":\"hs/main/Main\"}";
  private static final String ADMISSION = "{\"doc_sha256\":\"" + D
      + "\",\"gate\":\"" + PlanFrame111.GATE_V111 + "\",\"source_sha256\":\"" + S
      + "\",\"worker\":" + WORKER + "}";
  private static final String CALLEE = "{\"class_entry\":\"hs/main/Main.class\","
      + "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\","
      + "\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"},"
      + "\"method\":{\"name\":\"b9\",\"owner\":\"hs/main/Main\"}}";
  private static final String GETFIELD = "{\"descriptor\":\"[J\",\"name\":\"w\","
      + "\"op\":\"getfield\",\"owner\":\"ghcjvm/rts/Fiber\"}";
  private static final String RESERVED =
      "[{\"cat\":1,\"role\":\"receiver\",\"slot\":0,\"type\":\"ref\"},"
          + "{\"cat\":1,\"role\":\"fiber\",\"slot\":1,\"type\":\"ref\"}]";
  private static final String ENTRY_SLOTS = "[{\"cat\":2,\"start\":2,"
      + "\"type\":\"long\"},{\"cat\":2,\"start\":4,\"type\":\"long\"}]";
  private static final String RESUME_SLOTS = "[{\"cat\":2,\"start\":2,"
      + "\"type\":\"long\"},{\"cat\":2,\"start\":6,\"type\":\"long\"}]";
  private static final String LIMITS = "{\"max_instructions\":64,"
      + "\"max_labels\":16,\"max_slots\":16}";
  private static final String GET_CALLEE =
      "{\"op\":\"get_callee_info\",\"target\":" + CALLEE + "}";
  private static final String RESUME_REF =
      "{\"label\":\"return_point\",\"op\":\"resume_info\"}";
  private static final String RESERVE11 = "{\"op\":\"reserve\",\"refs\":1,\"words\":1}";
  private static final String ENTRY_CODE =
      "{\"initialized\":[0,1],\"name\":\"entry\",\"op\":\"label\"},"
          + "{\"op\":\"aload\",\"slot\":1}," + GETFIELD
          + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"laload\"},"
          + "{\"op\":\"lstore\",\"slot\":2},"
          + "{\"op\":\"aload\",\"slot\":1}," + GETFIELD
          + ",{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"laload\"},"
          + "{\"op\":\"lstore\",\"slot\":4},"
          + "{\"op\":\"aload\",\"slot\":1},{\"op\":\"ldc_int\",\"value\":1},"
          + "{\"op\":\"ldc_int\",\"value\":1}," + RESERVE11
          + ",{\"op\":\"ifeq\",\"target\":\"reserve_failed\"},"
          + "{\"op\":\"goto\",\"target\":\"entry_ok\"},"
          + "{\"initialized\":[0,1,2,4],\"name\":\"reserve_failed\",\"op\":\"label\"},"
          + "{\"op\":\"aload\",\"slot\":1},{\"op\":\"reserve_failed\"},"
          + "{\"op\":\"ireturn\"},"
          + "{\"initialized\":[0,1,2,4],\"name\":\"entry_ok\",\"op\":\"label\"},"
          + "{\"op\":\"aload\",\"slot\":1},{\"op\":\"lload\",\"slot\":2},"
          + "{\"op\":\"push_w\"},"
          + "{\"op\":\"aload\",\"slot\":1},{\"op\":\"aload\",\"slot\":0},"
          + RESUME_REF + ",{\"op\":\"push_info\"},"
          + "{\"op\":\"aload\",\"slot\":1}," + GETFIELD
          + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"lload\",\"slot\":4},"
          + "{\"op\":\"lastore\"},"
          + "{\"op\":\"aload\",\"slot\":1},{\"op\":\"aload\",\"slot\":0},"
          + GET_CALLEE + ",{\"op\":\"put_next\"},"
          + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
  private static final String RESUME_CODE =
      "{\"initialized\":[0,1],\"name\":\"return_point\",\"op\":\"label\"},"
          + "{\"op\":\"aload\",\"slot\":1},{\"op\":\"pop_info\"},"
          + "{\"op\":\"aload\",\"slot\":1},{\"op\":\"pop_w\"},"
          + "{\"op\":\"lstore\",\"slot\":2},"
          + "{\"op\":\"aload\",\"slot\":1}," + GETFIELD
          + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"laload\"},"
          + "{\"op\":\"lload\",\"slot\":2},{\"op\":\"ladd\"},"
          + "{\"op\":\"lstore\",\"slot\":6},"
          + "{\"op\":\"aload\",\"slot\":1}," + GETFIELD
          + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"lload\",\"slot\":6},"
          + "{\"op\":\"lastore\"},"
          + "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}";
  private static final String ENTRY_BODY = body(ENTRY_SLOTS, ENTRY_CODE);
  private static final String RESUME_BODY = body(RESUME_SLOTS, RESUME_CODE);
  private static final String ENTRY_INFO =
      "{\"arity\":2,\"kind\":\"FUNCTION\",\"refs\":0,\"saved_refs\":0,"
          + "\"saved_words\":0,\"words\":2}";
  private static final String RESUME_INFO =
      "{\"arity\":1,\"kind\":\"RETURN_POINT\",\"refs\":0,\"saved_refs\":0,"
          + "\"saved_words\":1,\"words\":1}";
  private static final String GOOD = wrap(ENTRY_BODY, RESUME_BODY);

  private static String body(String slots, String code) {
    return body(slots, code, WORKER, ADMISSION, METHOD);
  }

  private static String body(
      String slots, String code, String worker, String admission, String method) {
    return "{\"admission\":" + admission + ",\"code\":[" + code
        + "],\"descriptor\":\"" + Plan.DESCRIPTOR + "\",\"doc_sha256\":\"" + D
        + "\",\"limits\":" + LIMITS + ",\"method\":" + method
        + ",\"plan_schema\":1,\"profile\":\"" + Plan.PROFILE + "\",\"regions\":[],"
        + "\"reserved\":" + RESERVED + ",\"slots\":" + slots
        + ",\"source_meta\":{},\"source_sha256\":\"" + S + "\",\"worker\":"
        + worker + "}";
  }

  private static String wrap(String entry, String resume) {
    return "{\"entry\":" + entry + ",\"entry_info\":" + ENTRY_INFO
        + ",\"kind\":\"" + PlanFrame111.KIND + "\",\"resume\":" + resume
        + ",\"resume_info\":" + RESUME_INFO + "}";
  }

  /** Worker identity JSON for the given top-level name (unit main, module Main). */
  private static String workerJson(String name) {
    return "{\"module\":\"Main\",\"name\":\"" + name + "\",\"ns\":\"v\",\"unit\":\"main\"}";
  }

  /** Admission JSON whose worker is the given worker JSON. */
  private static String admissionJson(String worker) {
    return "{\"doc_sha256\":\"" + D + "\",\"gate\":\"" + PlanFrame111.GATE_V111
        + "\",\"source_sha256\":\"" + S + "\",\"worker\":" + worker + "}";
  }

  /** Emitted-method binding JSON for the given method name. */
  private static String methodJson(String name) {
    return "{\"name\":\"" + name + "\",\"owner\":\"hs/main/Main\"}";
  }

  /** Callee target JSON for the given callee method name. */
  private static String calleeJson(String methodName) {
    return "{\"class_entry\":\"hs/main/Main.class\","
        + "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\","
        + "\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"},"
        + "\"method\":" + methodJson(methodName) + "}";
  }

  /** Frozen entry code retargeted at the given callee method name. */
  private static String entryCodeFor(String calleeMethod) {
    return ENTRY_CODE.replace(CALLEE, calleeJson(calleeMethod));
  }

  /**
   * A full pair document for the given entry method, callee method, and
   * worker name. Both bodies share the entry method, worker, and
   * admission, exactly as the frozen contract requires.
   */
  private static String pairJson(String entryMethod, String calleeMethod, String workerName) {
    String worker = workerJson(workerName);
    String admission = admissionJson(worker);
    String method = methodJson(entryMethod);
    return wrap(body(ENTRY_SLOTS, entryCodeFor(calleeMethod), worker, admission, method),
        body(RESUME_SLOTS, RESUME_CODE, worker, admission, method));
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
    } else {
      System.out.println("PASS " + name);
    }
  }

  // ---- Package-private Codegen consumer reached through reflection. ----

  private static final Class<?> CODEGEN;
  private static final Constructor<?> CODEGEN_CTOR;
  private static final Constructor<?> CODEGEN_CTOR7;
  private static final Method ENTRY_FRAME;
  private static final Method COMPILE;
  private static final Method FRAME_RECEIPT;
  private static final Class<?> BLOCK_SPEC;
  private static final Constructor<?> BLOCK_SPEC_CTOR;

  static {
    try {
      CODEGEN = Class.forName("ghcjvm.compiler.Codegen");
      CODEGEN_CTOR =
          CODEGEN.getDeclaredConstructor(Admission.class, Jstg.Doc.class, Map.class);
      CODEGEN_CTOR.setAccessible(true);
      CODEGEN_CTOR7 = CODEGEN.getDeclaredConstructor(Admission.class, Jstg.Doc.class, Map.class,
          WorkerBridge.Sub.class, PlanBridge.Selected.class,
          PlanCollectionBridge.Selected.class, FrameBridge.Selected.class);
      CODEGEN_CTOR7.setAccessible(true);
      ENTRY_FRAME = CODEGEN.getDeclaredMethod(
          "entryFrame", Jstg.Ident.class, Jstg.Closure.class, String.class);
      ENTRY_FRAME.setAccessible(true);
      COMPILE = CODEGEN.getDeclaredMethod("compile");
      COMPILE.setAccessible(true);
      FRAME_RECEIPT = CODEGEN.getDeclaredMethod("frameReceipt", byte[].class);
      FRAME_RECEIPT.setAccessible(true);
      BLOCK_SPEC = Class.forName("ghcjvm.compiler.Codegen$BlockSpec");
      BLOCK_SPEC_CTOR = BLOCK_SPEC.getDeclaredConstructor(
          int.class, int.class, String.class, Jstg.Ident.class);
      BLOCK_SPEC_CTOR.setAccessible(true);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private static Jstg.Doc doc() {
    return new Jstg.Doc("main", "Main", List.of(), List.of(),
        Map.of(), Map.of(), Map.of(), new Jstg.Interface("0", Map.of()));
  }

  private static Object newCodegen() throws Exception {
    Jstg.Doc doc = doc();
    return CODEGEN_CTOR.newInstance(new Admission(Map.of("Main", doc)), doc, Map.of());
  }

  /** Top-level binding identity for the given name (unit main, module Main). */
  private static Jstg.Ident bindingIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Main");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Jstg.Ident(Json.render(m), "binding", "main", "Main", "v", name, null, -1);
  }

  private static Jstg.Ident callerFn() {
    return bindingIdent("caller");
  }

  private static Jstg.Closure closureOfReps(Jstg.Rep... reps) {
    List<Jstg.Binder> args = new ArrayList<>();
    for (int i = 0; i < reps.length; i++) {
      Jstg.Ident v = new Jstg.Ident("x" + i, "binding", "main", null, "v", "x" + i, null, -1);
      args.add(new Jstg.Binder(v, List.of(reps[i]), false));
    }
    Jstg.Expr body = new Jstg.LitE(
        new Jstg.Lit("number", "int", "0", null, new byte[0], List.of(), null, null));
    return new Jstg.Closure("reentrant", "none", List.of(), args, body,
        List.of(Jstg.Rep.INT), false);
  }

  private static Jstg.Closure closure(int formals) {
    Jstg.Rep[] reps = new Jstg.Rep[formals];
    for (int i = 0; i < formals; i++) {
      reps[i] = Jstg.Rep.INT;
    }
    return closureOfReps(reps);
  }

  /** Renders the plan-hashed callee key exactly the way the consumer does. */
  private static String calleeKey(Plan.TailTarget hashed) {
    Map<String, Object> keyMap = new LinkedHashMap<>();
    keyMap.put("entity", hashed.identity().entity());
    keyMap.put("module", hashed.identity().module());
    keyMap.put("name", hashed.identity().name());
    keyMap.put("ns", hashed.identity().ns());
    keyMap.put("unit", hashed.identity().unit());
    if (hashed.identity().ord() != null) {
      keyMap.put("ord", hashed.identity().ord());
    }
    return Json.render(keyMap);
  }

  private static void setBlockInt(Object spec, String field, int value) throws Exception {
    Field f = BLOCK_SPEC.getDeclaredField(field);
    f.setAccessible(true);
    f.setInt(spec, value);
  }

  private static int getBlockInt(Object spec, String field) throws Exception {
    Field f = BLOCK_SPEC.getDeclaredField(field);
    f.setAccessible(true);
    return f.getInt(spec);
  }

  @SuppressWarnings("unchecked")
  private static List<Object> blocksOf(Object cg) throws Exception {
    Field f = CODEGEN.getDeclaredField("blocks");
    f.setAccessible(true);
    return (List<Object>) f.get(cg);
  }

  private static Object fieldOf(Object cg, String field) throws Exception {
    Field f = CODEGEN.getDeclaredField(field);
    f.setAccessible(true);
    return f.get(cg);
  }

  /**
   * Stages a consumer that mirrors a lowered module: caller entry block
   * at label 7, callee entry block at label 9 with the given ABI shape.
   */
  private static Object stagedCodegen(Jstg.Ident fn, String key,
      int calleeKind, int calleeArity, int calleeWords, int calleeRefs)
      throws Exception {
    Object cg = newCodegen();
    @SuppressWarnings("unchecked")
    Map<String, Integer> entryLabel =
        (Map<String, Integer>) fieldOf(cg, "entryLabel");
    entryLabel.put(fn.key(), 7);
    entryLabel.put(key, 9);
    List<Object> blocks = blocksOf(cg);
    for (int i = 0; i < 10; i++) {
      blocks.add(BLOCK_SPEC_CTOR.newInstance(i, Abi.FUNCTION, "b" + i, fn));
    }
    Object callee = blocks.get(9);
    setBlockInt(callee, "kind", calleeKind);
    setBlockInt(callee, "formalArity", calleeArity);
    setBlockInt(callee, "wordArgs", calleeWords);
    setBlockInt(callee, "refArgs", calleeRefs);
    return cg;
  }

  /**
   * Invokes the consumer; returns the refusal text when it throws the
   * consumer's own Failure, or null when it accepts.
   */
  private static String entryFrameRefusal(
      Object cg, Jstg.Ident fn, Jstg.Closure cl, String json) throws Exception {
    try {
      ENTRY_FRAME.invoke(cg, fn, cl, json);
    } catch (InvocationTargetException e) {
      Throwable cause = e.getCause();
      if (cause != null
          && cause.getClass().getName().equals("ghcjvm.compiler.Codegen$Failure")) {
        return cause.getMessage();
      }
      throw new AssertionError("unexpected consumer throwable: " + cause);
    }
    return null;
  }

  private static boolean lanesMatch(Object spec, PlanFrame111.InfoDescriptor info)
      throws Exception {
    return getBlockInt(spec, "wordArgs") == info.words()
        && getBlockInt(spec, "refArgs") == info.refs()
        && getBlockInt(spec, "formalArity") == info.arity()
        && getBlockInt(spec, "wordSlots") == info.savedWords()
        && getBlockInt(spec, "refSlots") == info.savedRefs();
  }

  /** The parameterized builders reproduce the frozen GOOD pair byte-for-byte. */
  private static void buildersReproduceFrozenPair() {
    check("parameterized builder reproduces the frozen GOOD pair",
        pairJson("b7", "b9", "caller").equals(GOOD));
  }

  /**
   * The consumer accepts the valid pair and applies the provided
   * Haskell-owned Infos: the caller block takes the entry Info, the
   * fresh resume block takes the resume Info, and the pair itself is
   * retained. A helper-only receipt with no replayed bodies yields no
   * frame receipt: helper receipt never proves ownership.
   */
  private static void consumerUsesProvidedInfos() throws Exception {
    PlanFrame111.FramePair pair = PlanFrame111.decode(GOOD);
    String key = calleeKey(PlanFrame111.entryTarget(pair));
    Jstg.Ident fn = callerFn();
    Object cg = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 0);
    String refusal = entryFrameRefusal(cg, fn, closure(2), GOOD);
    check("consumer accepts the valid pair", refusal == null);
    if (refusal != null) {
      return;
    }
    check("consumer retains the provided pair", pair.equals(fieldOf(cg, "usedFrame")));
    Object callerSpec = blocksOf(cg).get(7);
    check("consumer applies the provided entry Info to the caller block",
        lanesMatch(callerSpec, pair.entryInfo()));
    List<Object> blocks = blocksOf(cg);
    Object resumeSpec = null;
    for (Object spec : blocks) {
      if (getBlockInt(spec, "kind") == Abi.RETURN_POINT) {
        if (resumeSpec != null) {
          resumeSpec = null;
          break;
        }
        resumeSpec = spec;
      }
    }
    check("consumer mints exactly one fresh resume block", resumeSpec != null);
    if (resumeSpec != null) {
      check("consumer applies the provided resume Info to the resume block",
          lanesMatch(resumeSpec, pair.resumeInfo()));
      Object resumeLabel = fieldOf(cg, "usedFrameResumeLabel");
      Field labelF = BLOCK_SPEC.getDeclaredField("label");
      labelF.setAccessible(true);
      check("resume block label matches the retained context",
          resumeLabel.equals(labelF.get(resumeSpec)));
    }
    Object receipt = FRAME_RECEIPT.invoke(cg, (Object) new byte[] {1, 2, 3});
    check("helper-only receipt yields no frame receipt before both-halves replay",
        receipt == null);
  }

  /** Final callee ABI violations refuse at the consumer. */
  private static void consumerRefusesCalleeAbi() throws Exception {
    PlanFrame111.FramePair pair = PlanFrame111.decode(GOOD);
    String key = calleeKey(PlanFrame111.entryTarget(pair));
    Jstg.Ident fn = callerFn();

    Object nonFunction = stagedCodegen(fn, key, Abi.THUNK, 1, 1, 0);
    String refusedKind = entryFrameRefusal(nonFunction, fn, closure(2), GOOD);
    check("consumer refuses a non-FUNCTION callee",
        refusedKind != null && refusedKind.contains("frame target is not a FUNCTION block"));

    Object wrongArity = stagedCodegen(fn, key, Abi.FUNCTION, 2, 1, 0);
    String refusedArity = entryFrameRefusal(wrongArity, fn, closure(2), GOOD);
    check("consumer refuses a non-unary callee arity",
        refusedArity != null
            && refusedArity.contains("frame target is not unary wordArgs 1/refArgs 0"));

    Object wrongLanes = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 1);
    String refusedLanes = entryFrameRefusal(wrongLanes, fn, closure(2), GOOD);
    check("consumer refuses callee reference lanes",
        refusedLanes != null
            && refusedLanes.contains("frame target is not unary wordArgs 1/refArgs 0"));

    Object oneFormal = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 0);
    String refusedFormals = entryFrameRefusal(oneFormal, fn, closure(1), GOOD);
    check("consumer refuses a caller whose ABI differs from the entry info",
        refusedFormals != null
            && refusedFormals.contains("differs from supplied entry info"));
  }

  /**
   * A pair whose entry/resume body workers AND admission workers are
   * consistently renamed still verifies, yet the consumer refuses it:
   * the entry worker is not the admitted caller binding.
   */
  private static void consumerRefusesWrongWorker() throws Exception {
    String worker = workerJson("intruder");
    String admission = admissionJson(worker);
    String json = wrap(body(ENTRY_SLOTS, ENTRY_CODE, worker, admission, METHOD),
        body(RESUME_SLOTS, RESUME_CODE, worker, admission, METHOD));
    PlanFrame111.FramePair renamed = PlanFrame111.decode(json);
    PlanFrame111.verify(renamed);
    check("renamed-worker pair still verifies", true);
    String key = calleeKey(PlanFrame111.entryTarget(renamed));
    Jstg.Ident fn = callerFn();
    Object cg = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 0);
    String refusal = entryFrameRefusal(cg, fn, closure(2), json);
    check("consumer refuses a worker that is not the admitted caller",
        refusal != null && refusal.contains("is not the admitted caller"));
  }

  /**
   * Renaming only the entry admission worker (the body worker stays the
   * caller) breaks the joint admission: verify refuses, and the
   * consumer surfaces the refusal as a refused frame pair. The valid
   * pair still accepts as a control.
   */
  private static void consumerRefusesJointAdmissionMutation() throws Exception {
    String mutatedEntry =
        body(ENTRY_SLOTS, ENTRY_CODE, WORKER, admissionJson(workerJson("intruder")), METHOD);
    String json = wrap(mutatedEntry, RESUME_BODY);
    boolean verifyRefuses;
    try {
      PlanFrame111.verify(PlanFrame111.decode(json));
      verifyRefuses = false;
    } catch (PlanRefused expected) {
      verifyRefuses = true;
    }
    check("joint admission mutation refuses at verify", verifyRefuses);
    PlanFrame111.FramePair good = PlanFrame111.decode(GOOD);
    String key = calleeKey(PlanFrame111.entryTarget(good));
    Jstg.Ident fn = callerFn();
    Object cg = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 0);
    String refusal = entryFrameRefusal(cg, fn, closure(2), json);
    check("consumer reports the refused frame pair",
        refusal != null && refusal.contains("frame pair refused"));
    Object control = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 0);
    check("control: the valid pair still accepts",
        entryFrameRefusal(control, fn, closure(2), GOOD) == null);
  }

  /**
   * Caller lane shapes that are not W2/R0 refuse against the supplied
   * entry Info: a LIFTED second formal reads W1/R1, and a VOID second
   * formal reads W1/R0. Both name the supplied entry info.
   */
  private static void consumerRefusesCallerAbi() throws Exception {
    PlanFrame111.FramePair pair = PlanFrame111.decode(GOOD);
    String key = calleeKey(PlanFrame111.entryTarget(pair));
    Jstg.Ident fn = callerFn();

    Object refCg = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 0);
    String refRefusal = entryFrameRefusal(refCg, fn,
        closureOfReps(Jstg.Rep.INT, Jstg.Rep.LIFTED), GOOD);
    check("consumer refuses a REF caller lane",
        refRefusal != null && refRefusal.contains("differs from supplied entry info"));

    Object voidCg = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 0);
    String voidRefusal = entryFrameRefusal(voidCg, fn,
        closureOfReps(Jstg.Rep.INT, Jstg.Rep.VOID), GOOD);
    check("consumer refuses a VOID caller lane",
        voidRefusal != null && voidRefusal.contains("differs from supplied entry info"));
  }

  /**
   * The fresh resume block is owned by the admitted caller even when
   * the mutable owner cursor was stolen by another binding first.
   */
  private static void consumerOwnsResumeByCaller() throws Exception {
    PlanFrame111.FramePair pair = PlanFrame111.decode(GOOD);
    String key = calleeKey(PlanFrame111.entryTarget(pair));
    Jstg.Ident fn = callerFn();
    Object cg = stagedCodegen(fn, key, Abi.FUNCTION, 1, 1, 0);
    Field ownerCursor = CODEGEN.getDeclaredField("owner");
    ownerCursor.setAccessible(true);
    ownerCursor.set(cg, bindingIdent("intruder"));
    String refusal = entryFrameRefusal(cg, fn, closure(2), GOOD);
    check("consumer accepts despite a stolen owner cursor", refusal == null);
    if (refusal != null) {
      return;
    }
    Object resumeSpec = null;
    int resumeCount = 0;
    for (Object spec : blocksOf(cg)) {
      if (getBlockInt(spec, "kind") == Abi.RETURN_POINT) {
        resumeCount++;
        resumeSpec = spec;
      }
    }
    check("exactly one resume block minted under a stolen owner",
        resumeCount == 1 && resumeSpec != null);
    if (resumeSpec == null) {
      return;
    }
    Field blockOwner = BLOCK_SPEC.getDeclaredField("owner");
    blockOwner.setAccessible(true);
    check("resume block is owned by the admitted caller",
        fn.equals(blockOwner.get(resumeSpec)));
  }

  /**
   * Drives the real {@code compile} on a hand-built document holding a
   * two-word caller and a unary callee in the given binding order.
   * Entry labels allocate in binding order, so the pair names the
   * caller label for the entry method and the callee label for the
   * callee target. Both orders must emit bytes and retain the frame.
   */
  private static void compileOrderRetainsFrame(
      List<String> order, String callerMethod, String calleeMethod) throws Exception {
    Jstg.Ident callerId = bindingIdent("caller");
    Jstg.Ident calleeId = bindingIdent("callee");
    List<Jstg.Bind> binds = new ArrayList<>();
    for (String name : order) {
      if (name.equals("caller")) {
        binds.add(new Jstg.Bind(new Jstg.Binder(callerId, List.of(), false), closure(2)));
      } else {
        binds.add(new Jstg.Bind(new Jstg.Binder(calleeId, List.of(), false), closure(1)));
      }
    }
    Jstg.Doc doc = new Jstg.Doc("main", "Main", List.of(),
        List.of(new Jstg.BindGroup(false, binds)),
        Map.of(), Map.of(), Map.of(), new Jstg.Interface("0", Map.of()));
    Map<String, Admission.Verdict> verdicts = Map.of(
        callerId.key(), new Admission.Verdict(callerId, null, Set.of()),
        calleeId.key(), new Admission.Verdict(calleeId, null, Set.of()));
    String json = pairJson(callerMethod, calleeMethod, "caller");
    PlanFrame111.FramePair pair = PlanFrame111.decode(json);
    PlanFrame111.verify(pair);
    byte[] frameBytes = json.getBytes(StandardCharsets.UTF_8);
    FrameBridge.Selected frameSel = new FrameBridge.Selected(pair, pair.entry().worker(),
        frameBytes, pair.entry().docSha256(), pair.entry().sourceSha256(), new byte[] {9});
    Object cg = CODEGEN_CTOR7.newInstance(new Admission(Map.of("Main", doc)), doc, verdicts,
        null, null, null, frameSel);
    String tag = order.get(0) + "-first";
    byte[] bytes;
    try {
      bytes = (byte[]) COMPILE.invoke(cg);
    } catch (InvocationTargetException e) {
      throw new AssertionError("compile (" + tag + ") threw: " + e.getCause());
    }
    check("compile (" + tag + ") emits non-empty bytes", bytes != null && bytes.length > 0);
    check("compile (" + tag + ") retains the frame pair",
        pair.equals(fieldOf(cg, "usedFrame")));
  }

  public static void main(String[] args) throws Exception {
    buildersReproduceFrozenPair();
    consumerUsesProvidedInfos();
    consumerRefusesCalleeAbi();
    consumerRefusesWrongWorker();
    consumerRefusesJointAdmissionMutation();
    consumerRefusesCallerAbi();
    consumerOwnsResumeByCaller();
    compileOrderRetainsFrame(List.of("caller", "callee"), "b0", "b1");
    compileOrderRetainsFrame(List.of("callee", "caller"), "b1", "b0");

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
