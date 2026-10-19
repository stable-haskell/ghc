// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.List;

/**
 * Focused offline boundary checks for the Goal29 v1.11 non-tail-call frame
 * adapter ({@link PlanFrame111}).
 *
 * <p>Covers the frozen seam only: malformed wrapper documents, non-v1.11
 * gates, reserve requests other than exactly (1,1), missing or duplicated
 * callee bindings, resume-label mismatches, descriptor mismatches, and the
 * reserve-failure replay path (which must return {@code reserveFailed()}
 * with no frame or bank mutation). The valid document below is built inline
 * from the frozen entry/resume templates; no lane fixtures are reused.
 */
public final class PlanFrame111BoundaryCheck {
  private PlanFrame111BoundaryCheck() {}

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
  private static final String GOOD = wrap(ENTRY_BODY, RESUME_BODY);

  private static String body(String slots, String code) {
    return "{\"admission\":" + ADMISSION + ",\"code\":[" + code
        + "],\"descriptor\":\"" + Plan.DESCRIPTOR + "\",\"doc_sha256\":\"" + D
        + "\",\"limits\":" + LIMITS + ",\"method\":" + METHOD
        + ",\"plan_schema\":1,\"profile\":\"" + Plan.PROFILE + "\",\"regions\":[],"
        + "\"reserved\":" + RESERVED + ",\"slots\":" + slots
        + ",\"source_meta\":{},\"source_sha256\":\"" + S + "\",\"worker\":"
        + WORKER + "}";
  }

  private static String wrap(String entry, String resume) {
    return "{\"entry\":" + entry + ",\"kind\":\"" + PlanFrame111.KIND
        + "\",\"resume\":" + resume + "}";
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

  private static boolean refuses(String json) {
    try {
      PlanFrame111.verify(PlanFrame111.decode(json));
      return false;
    } catch (PlanRefused expected) {
      return true;
    }
  }

  private static boolean decodeRefuses(String json) {
    try {
      PlanFrame111.decode(json);
      return false;
    } catch (PlanRefused expected) {
      return true;
    }
  }

  private static String replaceOnce(String source, String before, String after) {
    if (!source.contains(before) || source.indexOf(before) != source.lastIndexOf(before)) {
      throw new IllegalStateException("test mutation did not match exactly once: " + before);
    }
    return source.replace(before, after);
  }

  private static Plan.TailTarget entryCallee(PlanFrame111.FramePair pair) {
    for (PlanFrame111.FrameOp op : pair.entry().code()) {
      if (op instanceof PlanFrame111.GetCalleeInfoOp get) {
        return get.target();
      }
    }
    throw new IllegalStateException("valid pair carries no callee binding");
  }

  private static final class BytesLoader extends ClassLoader {
    BytesLoader() { super(PlanFrame111BoundaryCheck.class.getClassLoader()); }
    Class<?> define(byte[] bytes) { return defineClass(null, bytes, 0, bytes.length); }
  }

  private static void ownerStubs(
      ClassBuilder clb,
      ClassDesc self, ClassDesc code, ClassDesc info, ClassDesc fiber,
      ClassDesc infoArray) {
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, infoArray);
    MethodTypeDesc run = MethodTypeDesc.of(ConstantDescs.CD_int,
        ConstantDescs.CD_int, fiber);
    MethodTypeDesc infoAt = MethodTypeDesc.of(info, ConstantDescs.CD_int);
    clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
      cb.aload(0);
      cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
      cb.aload(0);
      cb.aload(1);
      cb.putfield(self, "infos", infoArray);
      cb.return_();
    });
    clb.withMethodBody("run", run, ClassFile.ACC_PUBLIC, cb -> {
      cb.ldc(Abi.FAULT);
      cb.ireturn();
    });
    clb.withMethodBody("info", infoAt, ClassFile.ACC_PUBLIC, cb -> {
      cb.aload(0);
      cb.getfield(self, "infos", infoArray);
      cb.iload(1);
      cb.aaload();
      cb.areturn();
    });
  }

  private static boolean replayRefuses(
      PlanFrame111.FramePair pair, Plan.ResolvedTarget callee, String resumeLabel) {
    try {
      ClassDesc self = ClassDesc.of("frame111.Replay");
      ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
      ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
      ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
      ClassDesc infoArray = info.arrayType();
      MethodTypeDesc block = MethodTypeDesc.of(ConstantDescs.CD_int, fiber);
      ClassDesc resumeSelf = ClassDesc.of("frame111.ReplayResume");
      ClassFile.of().build(self, clb -> {
        clb.withSuperclass(code);
        clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
        clb.withField("infos", infoArray, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
        ownerStubs(clb, self, code, info, fiber, infoArray);
        clb.withMethodBody("e7", block, ClassFile.ACC_PRIVATE,
            cbEntry -> ClassFile.of().build(resumeSelf, rlb -> {
              rlb.withSuperclass(code);
              rlb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
              rlb.withField("infos", infoArray,
                  ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
              ownerStubs(rlb, resumeSelf, code, info, fiber, infoArray);
              rlb.withMethodBody("r7", block, ClassFile.ACC_PRIVATE,
                  cbResume -> PlanFrame111.replay(
                      cbEntry, cbResume, pair, callee, resumeLabel, 3));
            }));
      });
      return false;
    } catch (PlanRefused expected) {
      return true;
    }
  }

  private static void reserveFailurePath() throws Exception {
    PlanFrame111.FramePair pair = PlanFrame111.decode(GOOD);
    Plan.ResolvedTarget callee =
        new Plan.ResolvedTarget(entryCallee(pair), "hs/main/Main", 9);
    ClassDesc self = ClassDesc.of("hs.main.Main");
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc infoArray = info.arrayType();
    MethodTypeDesc block = MethodTypeDesc.of(ConstantDescs.CD_int, fiber);
    ClassDesc resumeSelf = ClassDesc.of("frame111.FrameResume");
    byte[] entryBytes = ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withField("infos", infoArray, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      ownerStubs(clb, self, code, info, fiber, infoArray);
      clb.withMethodBody("b7", block, ClassFile.ACC_PRIVATE,
          cbEntry -> ClassFile.of().build(resumeSelf, rlb -> {
            rlb.withSuperclass(code);
            rlb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
            rlb.withField("infos", infoArray,
                ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
            ownerStubs(rlb, resumeSelf, code, info, fiber, infoArray);
            rlb.withMethodBody("r7", block, ClassFile.ACC_PRIVATE,
                cbResume -> PlanFrame111.replay(cbEntry, cbResume, pair, callee,
                    PlanFrame111.FRAME_RESUME_LABEL, 3));
          }));
    });
    Class<?> cls = new BytesLoader().define(entryBytes);
    Constructor<?> ctor = cls.getConstructor(Info[].class);
    Object owner = ctor.newInstance((Object) new Info[10]);
    Field infosField = cls.getDeclaredField("infos");
    infosField.setAccessible(true);
    Info[] infos = (Info[]) infosField.get(owner);
    Code ownerCode = (Code) owner;
    infos[9] = Info.blockWithFormal(ownerCode, 9, Abi.FUNCTION, "callee", 1, 0, 1, 0, 0);
    infos[3] = Info.blockWithFormal(ownerCode, 3, Abi.FUNCTION, "resume", 0, 0, 0, 0, 0);
    Fiber capped = new Fiber(1024, 1, false);
    capped.w[0] = 5;
    capped.w[1] = 7;
    capped.pushW(11L);
    capped.pushR(null);
    int wordsBefore = capped.stackDepthWords();
    int refsBefore = capped.stackDepthRefs();
    Method b7 = cls.getDeclaredMethod("b7", Fiber.class);
    b7.setAccessible(true);
    Object result = b7.invoke(owner, capped);
    check("reserve failure returns RAISE", result.equals(Abi.RAISE));
    check("reserve failure leaves next unset", capped.next == null);
    check("reserve failure leaves bank registers unchanged",
        capped.w[0] == 5 && capped.w[1] == 7);
    check("failed reserve mutates no frame slots",
        capped.stackDepthWords() == wordsBefore && capped.stackDepthRefs() == refsBefore);
    check("failed reserve raises stack overflow", capped.raised != null);
  }

  public static void main(String[] args) throws Exception {
    PlanFrame111.FramePair good = PlanFrame111.decode(GOOD);
    PlanFrame111.verify(good);
    check("v1.11 positive decodes and verifies",
        good.entry().admission().gate().equals(PlanFrame111.GATE_V111)
            && good.resume().admission().gate().equals(PlanFrame111.GATE_V111));
    String receipt = PlanFrame111.receipt(good);
    check("receipt pins the v1.11 gate and ownership kind",
        receipt.contains("\"gate\":\"native-plan-v1.11\"")
            && receipt.contains("\"kind\":\"non-tail-call-ownership-v1\""));

    check("wrapper without kind refuses",
        decodeRefuses(replaceOnce(GOOD,
            ",\"kind\":\"" + PlanFrame111.KIND + "\"", "")));
    check("wrapper with an extra key refuses",
        decodeRefuses(replaceOnce(GOOD,
            "\"kind\":\"" + PlanFrame111.KIND + "\"",
            "\"kind\":\"" + PlanFrame111.KIND + "\",\"zz\":1")));
    check("wrapper with a wrong kind refuses",
        decodeRefuses(replaceOnce(GOOD, PlanFrame111.KIND, "non-tail-call-frame-v0")));
    check("wrapper with a duplicate key refuses",
        decodeRefuses("{\"entry\":" + ENTRY_BODY + ",\"kind\":\"" + PlanFrame111.KIND
            + "\",\"kind\":\"" + PlanFrame111.KIND + "\",\"resume\":" + RESUME_BODY + "}"));
    check("wrapper with unsorted keys refuses",
        decodeRefuses("{\"resume\":" + RESUME_BODY + ",\"entry\":" + ENTRY_BODY
            + ",\"kind\":\"" + PlanFrame111.KIND + "\"}"));

    for (String gate : List.of(Plan.GATE_V110, Plan.GATE_V15)) {
      check("frame ops refuse at decode under " + gate,
          decodeRefuses(GOOD.replace(PlanFrame111.GATE_V111, gate)));
    }
    PlanFrame111.Body entry = good.entry();
    Plan.Admission staleGate = new Plan.Admission(entry.admission().worker(),
        entry.admission().docSha256(), entry.admission().sourceSha256(),
        Plan.GATE_V110);
    PlanFrame111.Body staleEntry = new PlanFrame111.Body(entry.planSchema(),
        entry.worker(), entry.method(), entry.sourceSha256(), entry.docSha256(),
        entry.profile(), entry.descriptor(), entry.reserved(), entry.slots(),
        entry.code(), staleGate, entry.limits());
    boolean staleRefused = false;
    try {
      PlanFrame111.verify(new PlanFrame111.FramePair(staleEntry, good.resume()));
    } catch (PlanRefused expected) {
      staleRefused = true;
    }
    check("typed non-v1.11 gate refuses at verify", staleRefused);

    check("reserve words other than (1,1) refuse",
        refuses(replaceOnce(GOOD, "\"refs\":1,\"words\":1", "\"refs\":1,\"words\":2")));
    check("reserve refs other than (1,1) refuse",
        refuses(replaceOnce(GOOD, "\"refs\":1,\"words\":1", "\"refs\":2,\"words\":1")));

    check("missing callee binding refuses",
        refuses(replaceOnce(GOOD, GET_CALLEE + ",", "")));
    check("duplicated callee binding refuses",
        refuses(replaceOnce(GOOD, "{\"op\":\"put_next\"}",
            GET_CALLEE + ",{\"op\":\"put_next\"}")));

    check("entry resume reference away from return_point refuses",
        refuses(replaceOnce(GOOD, "\"label\":\"return_point\"", "\"label\":\"elsewhere\"")));
    Plan.ResolvedTarget callee =
        new Plan.ResolvedTarget(entryCallee(good), "hs/main/Main", 9);
    check("replay with a mismatched resume label refuses",
        replayRefuses(good, callee, "elsewhere"));

    check("descriptor mismatch refuses",
        refuses(GOOD.replace(Plan.DESCRIPTOR, "(Lghcjvm/rts/Fiber;)J")));

    reserveFailurePath();

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) { System.exit(1); }
  }
}
