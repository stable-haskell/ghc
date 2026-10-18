// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.List;

/** Focused source check for the v1.5 resolved tail-transfer contract. */
public final class PlanTailCallCheck {
  private PlanTailCallCheck() {}

  private static int checks;
  private static int failures;

  private static final String D = "d".repeat(64);
  private static final String S = "e".repeat(64);
  private static final String WORKER =
      "{\"module\":\"Main\",\"name\":\"caller\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String ADMISSION = "{\"doc_sha256\":\"" + D
      + "\",\"gate\":\"native-plan-v1.5\",\"source_sha256\":\"" + S
      + "\",\"worker\":" + WORKER + "}";
  private static final String TARGET = "{\"class_entry\":\"hs/main/Main.class\","
      + "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\","
      + "\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"},"
      + "\"method\":{\"name\":\"b9\",\"owner\":\"hs/main/Main\"}}";
  private static final String LABEL =
      "{\"initialized\":[0,1],\"name\":\"L0\",\"op\":\"label\"}";
  private static final String READ = "{\"op\":\"aload\",\"slot\":1},"
      + "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\","
      + "\"owner\":\"ghcjvm/rts/Fiber\"},{\"op\":\"ldc_int\",\"value\":0},"
      + "{\"op\":\"laload\"},{\"op\":\"lstore\",\"slot\":2}";
  private static final String MATH = "{\"op\":\"lload\",\"slot\":2},"
      + "{\"op\":\"ldc_long\",\"value\":\"2\"},{\"op\":\"ladd\"},"
      + "{\"op\":\"lstore\",\"slot\":4}";
  private static final String WRITE = "{\"op\":\"aload\",\"slot\":1},"
      + "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\","
      + "\"owner\":\"ghcjvm/rts/Fiber\"},{\"op\":\"ldc_int\",\"value\":0},"
      + "{\"op\":\"lload\",\"slot\":4},{\"op\":\"lastore\"}";
  private static final String WRITE6 = WRITE.replace("\"slot\":4", "\"slot\":6");
  private static final String TRANSFER = "{\"op\":\"aload\",\"slot\":1},"
      + "{\"op\":\"aload\",\"slot\":0},{\"op\":\"get_own_info\","
      + "\"target\":" + TARGET + "},{\"op\":\"put_next\"},"
      + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
  private static final String BASE = "{\"admission\":" + ADMISSION
      + ",\"code\":[" + LABEL + "," + READ + "," + MATH + "," + WRITE
      + "," + TRANSFER + "],\"descriptor\":\"(Lghcjvm/rts/Fiber;)I\","
      + "\"doc_sha256\":\"" + D + "\",\"limits\":{\"max_instructions\":64,"
      + "\"max_labels\":16,\"max_slots\":16},\"method\":{\"name\":\"b7\","
      + "\"owner\":\"hs/main/Main\"},\"plan_schema\":1,"
      + "\"profile\":\"mplan-blockInt-v1\",\"regions\":[],"
      + "\"reserved\":[{\"cat\":1,\"role\":\"receiver\",\"slot\":0,"
      + "\"type\":\"ref\"},{\"cat\":1,\"role\":\"fiber\",\"slot\":1,"
      + "\"type\":\"ref\"}],\"slots\":[{\"cat\":2,\"start\":2,"
      + "\"type\":\"long\"},{\"cat\":2,\"start\":4,\"type\":\"long\"}],"
      + "\"source_meta\":{},\"source_sha256\":\"" + S
      + "\",\"worker\":" + WORKER + "}";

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
      PlanVerify.verify(PlanDecode.decode(json));
      return false;
    } catch (PlanRefused expected) {
      return true;
    }
  }

  private static boolean decodeRefuses(String json) {
    try {
      PlanDecode.decode(json);
      return false;
    } catch (PlanRefused expected) {
      return true;
    }
  }

  private static String withCode(String code) {
    return replaceOnce(BASE, "[" + LABEL + "," + READ + "," + MATH + "," + WRITE
        + "," + TRANSFER + "]", "[" + code + "]");
  }

  private static String floatV15() {
    String read2 = READ.replace("\"value\":0", "\"value\":1")
        .replace("\"slot\":2", "\"slot\":4");
    String fp = "{\"op\":\"lload\",\"slot\":2},{\"op\":\"l2i\"},"
        + "{\"op\":\"int_bits_to_float\"},{\"op\":\"lload\",\"slot\":4},"
        + "{\"op\":\"l2i\"},{\"op\":\"int_bits_to_float\"},"
        + "{\"op\":\"fadd\"},{\"op\":\"float_to_raw_int_bits\"},"
        + "{\"op\":\"i2l\"},{\"op\":\"ldc_long\","
        + "\"value\":\"4294967295\"},{\"op\":\"land\"},"
        + "{\"op\":\"lstore\",\"slot\":6}";
    String code = LABEL + "," + READ + "," + read2 + "," + fp + ","
        + WRITE6 + "," + TRANSFER;
    String withFpCode = replaceOnce(BASE, "[" + LABEL + "," + READ + "," + MATH
        + "," + WRITE + "," + TRANSFER + "]", "[" + code + "]");
    return replaceOnce(withFpCode,
        "{\"cat\":2,\"start\":4,\"type\":\"long\"}",
        "{\"cat\":2,\"start\":4,\"type\":\"long\"},"
            + "{\"cat\":2,\"start\":6,\"type\":\"long\"}");
  }

  private static String replaceOnce(String source, String before, String after) {
    if (!source.contains(before) || source.indexOf(before) != source.lastIndexOf(before)) {
      throw new IllegalStateException("test mutation did not match exactly once: " + before);
    }
    return source.replace(before, after);
  }

  private static String pairs(int count) {
    return "{\"op\":\"lload\",\"slot\":4},{\"op\":\"lstore\",\"slot\":4},"
        .repeat(count);
  }

  private static final class BytesLoader extends ClassLoader {
    BytesLoader() { super(PlanTailCallCheck.class.getClassLoader()); }
    Class<?> define(byte[] bytes) { return defineClass(null, bytes, 0, bytes.length); }
  }

  private static byte[] ownerBytes(Plan.PlanData plan) {
    ClassDesc self = ClassDesc.of("hs.main.Main");
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc infoArray = info.arrayType();
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, infoArray);
    MethodTypeDesc run = MethodTypeDesc.of(ConstantDescs.CD_int,
        ConstantDescs.CD_int, fiber);
    MethodTypeDesc infoAt = MethodTypeDesc.of(info, ConstantDescs.CD_int);
    MethodTypeDesc block = MethodTypeDesc.of(ConstantDescs.CD_int, fiber);
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withField("infos", infoArray, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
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
      clb.withMethodBody("b7", block, ClassFile.ACC_PRIVATE,
          cb -> PlanReplay.replayResolved(cb, plan,
              new Plan.ResolvedTarget(((Plan.GetOwnInfoOp) plan.code().stream()
                  .filter(Plan.GetOwnInfoOp.class::isInstance).findFirst().orElseThrow())
                  .target(), "hs/main/Main", 9)));
    });
  }

  private static void resolvedReplay() throws Exception {
    Plan.PlanData plan = PlanDecode.decode(BASE);
    Class<?> cls = new BytesLoader().define(ownerBytes(plan));
    Constructor<?> ctor = cls.getConstructor(Info[].class);
    Object self = ctor.newInstance((Object) new Info[10]);
    Field infosField = cls.getDeclaredField("infos");
    infosField.setAccessible(true);
    Info[] infos = (Info[]) infosField.get(self);
    Code code = (Code) self;
    infos[9] = Info.blockWithFormal(code, 9, Abi.FUNCTION, "callee",
        1, 0, 1, 0, 0);
    Fiber fiber = new Fiber(1024, 1024, false);
    fiber.w[0] = 5;
    Method b7 = cls.getDeclaredMethod("b7", Fiber.class);
    b7.setAccessible(true);
    Object result = b7.invoke(self, fiber);
    check("resolved replay returns CONTINUE and writes w0", result.equals(Abi.CONTINUE)
        && fiber.w[0] == 7);
    check("resolved replay installs the bound next Info", fiber.next == infos[9]);
  }

  public static void main(String[] args) throws Exception {
    Plan.PlanData good = PlanDecode.decode(BASE);
    PlanVerify.verify(good);
    check("v1.5 positive decodes and verifies", good.admission().gate().equals(Plan.GATE_V15));
    check("target ordinal absence is retained", good.code().stream()
        .filter(Plan.GetOwnInfoOp.class::isInstance).map(Plan.GetOwnInfoOp.class::cast)
        .findFirst().orElseThrow().target().identity().ord() == null);
    String ordZero = replaceOnce(BASE, "\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"",
        "\"name\":\"callee\",\"ns\":\"v\",\"ord\":0,\"unit\":\"main\"");
    check("explicit ordinal zero remains distinct and valid", PlanDecode.decode(ordZero)
        .code().stream().filter(Plan.GetOwnInfoOp.class::isInstance)
        .map(Plan.GetOwnInfoOp.class::cast).findFirst().orElseThrow()
        .target().identity().ord().equals(0));

    for (String gate : List.of(Plan.GATE, Plan.GATE_V11, Plan.GATE_V12,
        Plan.GATE_V13, Plan.GATE_V14)) {
      check("raw tail ops refuse under " + gate,
          decodeRefuses(BASE.replace("native-plan-v1.5", gate)));
    }
    Plan.PlanData typed = PlanDecode.decode(BASE);
    List<Plan.Op> legacyReturnCode = new java.util.ArrayList<>(typed.code());
    legacyReturnCode.set(legacyReturnCode.size() - 2, new Plan.LdcIntOp(2));
    for (String gate : List.of(Plan.GATE, Plan.GATE_V11, Plan.GATE_V12,
        Plan.GATE_V13, Plan.GATE_V14)) {
      Plan.PlanData wrongGate = new Plan.PlanData(typed.planSchema(), typed.worker(),
          typed.method(), typed.sourceSha256(), typed.docSha256(), typed.profile(),
          typed.descriptor(), typed.reserved(), typed.slots(), legacyReturnCode,
          new Plan.Admission(typed.worker(), typed.docSha256(), typed.sourceSha256(), gate),
          typed.limits());
      boolean refused = false;
      try { PlanVerify.verify(wrongGate); } catch (PlanRefused expected) { refused = true; }
      check("typed tail ops refuse under " + gate, refused);
    }

    check("v1.5 inherits the established adjacent shift template",
        !refuses(withCode(LABEL + "," + READ
            + ",{\"op\":\"lload\",\"slot\":2},{\"op\":\"ldc_int\",\"value\":1},"
            + "{\"op\":\"lshr\"},{\"op\":\"lstore\",\"slot\":4},"
            + WRITE + "," + TRANSFER)));
    check("v1.5 inherits closed v1.4 float conversion and add templates",
        !refuses(floatV15()));
    check("v1.5 terminal stores bank zero before CONTINUE transfer",
        refuses(replaceOnce(BASE, WRITE, WRITE.replace("\"value\":0", "\"value\":1"))));
    check("v1.5 terminal status two is not CONTINUE",
        refuses(replaceOnce(BASE, TRANSFER,
            TRANSFER.replace("\"value\":0", "\"value\":2"))));
    check("renamed binding identity remains structurally valid",
        !refuses(replaceOnce(BASE, "\"name\":\"callee\"", "\"name\":\"other\"")));
    check("tail target unit mismatch refuses", refuses(replaceOnce(BASE,
        "\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"",
        "\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"other\"")));
    check("parent key is refused for value target identity", decodeRefuses(replaceOnce(BASE,
        "\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"",
        "\"name\":\"callee\",\"ns\":\"v\",\"parent\":null,\"unit\":\"main\"")));
    check("tail target method owner mismatch refuses", refuses(replaceOnce(BASE,
        "\"name\":\"b9\",\"owner\":\"hs/main/Main\"",
        "\"name\":\"b9\",\"owner\":\"hs/other/Other\"")));
    check("tail target class mismatch refuses", refuses(replaceOnce(BASE,
        "hs/main/Main.class", "hs/other/Other.class")));
    check("tail target self method refuses", refuses(replaceOnce(BASE,
        "\"name\":\"b9\",\"owner\":\"hs/main/Main\"",
        "\"name\":\"b7\",\"owner\":\"hs/main/Main\"")));
    check("noncanonical target label refuses", refuses(replaceOnce(BASE,
        "\"name\":\"b9\",\"owner\":\"hs/main/Main\"",
        "\"name\":\"b01\",\"owner\":\"hs/main/Main\"")));
    check("out-of-range target label refuses", refuses(replaceOnce(BASE,
        "\"name\":\"b9\",\"owner\":\"hs/main/Main\"",
        "\"name\":\"b2147483648\",\"owner\":\"hs/main/Main\"")));
    check("empty target identity name refuses", decodeRefuses(replaceOnce(BASE,
        "\"name\":\"callee\"", "\"name\":\"\"")));
    Plan.TargetIdent emptyName = new Plan.TargetIdent(
        "binding", "main", "Main", "", "v", null);
    Plan.TailTarget emptyTarget = new Plan.TailTarget(emptyName,
        new Plan.MethodBind("hs/main/Main", "b9"), "hs/main/Main.class");
    List<Plan.Op> emptyNameCode = new java.util.ArrayList<>(good.code());
    for (int i = 0; i < emptyNameCode.size(); i++) {
      if (emptyNameCode.get(i) instanceof Plan.GetOwnInfoOp) {
        emptyNameCode.set(i, new Plan.GetOwnInfoOp(emptyTarget));
      }
    }
    Plan.PlanData emptyNameTyped = new Plan.PlanData(good.planSchema(), good.worker(),
        good.method(), good.sourceSha256(), good.docSha256(), good.profile(),
        good.descriptor(), good.reserved(), good.slots(), emptyNameCode,
        good.admission(), good.limits());
    boolean typedEmptyRefused = false;
    try { PlanVerify.verify(emptyNameTyped); }
    catch (PlanRefused expected) { typedEmptyRefused = true; }
    check("typed empty target identity name refuses", typedEmptyRefused);
    check("negative ordinal refuses", decodeRefuses(replaceOnce(ordZero,
        "\"ord\":0", "\"ord\":-1")));
    check("ordinal above int bound refuses", decodeRefuses(replaceOnce(ordZero,
        "\"ord\":0", "\"ord\":2147483648")));
    String ordMax = replaceOnce(ordZero, "\"ord\":0", "\"ord\":2147483647");
    check("maximum bounded ordinal remains valid", !refuses(ordMax));

    String at64 = withCode(LABEL + "," + READ + "," + MATH + "," + pairs(20)
        + "{\"initialized\":[0,1,2,4],\"name\":\"L1\",\"op\":\"label\"},"
        + WRITE + "," + TRANSFER);
    String at65 = withCode(LABEL + "," + READ + "," + MATH + "," + pairs(21)
        + WRITE + "," + TRANSFER);
    Plan.PlanData plan64 = PlanDecode.decode(at64);
    Plan.PlanData plan65 = PlanDecode.decode(at65);
    check("boundary fixtures contain 62/63 serialized instructions",
        plan64.code().size() == 62 && plan65.code().size() == 63);
    check("boundary fixtures expand to 64/65 instructions",
        plan64.code().size() + 2 == 64 && plan65.code().size() + 2 == 65);
    check("expanded 64-op boundary verifies", !refuses(at64));
    check("expanded 65-op plan refuses", refuses(at65));
    check("declared 22-op cap refuses 23 expanded instructions",
        refuses(BASE.replace("\"max_instructions\":64",
            "\"max_instructions\":22")));
    check("declared 23-op cap accepts 23 expanded instructions",
        !refuses(BASE.replace("\"max_instructions\":64",
            "\"max_instructions\":23")));

    check("legacy replay without target context refuses", legacyReplayRefuses(good));
    check("resolved replay rejects a mismatched target", resolvedReplayRefuses(good,
        new Plan.ResolvedTarget(((Plan.GetOwnInfoOp) good.code().stream()
            .filter(Plan.GetOwnInfoOp.class::isInstance).findFirst().orElseThrow())
            .target(), "hs/other/Other", 9)));
    Plan.TailTarget target = ((Plan.GetOwnInfoOp) good.code().stream()
        .filter(Plan.GetOwnInfoOp.class::isInstance).findFirst().orElseThrow()).target();
    Plan.TailTarget otherTarget = new Plan.TailTarget(
        new Plan.TargetIdent("binding", "main", "Main", "other", "v", null),
        target.method(), target.classEntry());
    check("resolved replay rejects target identity substitution", resolvedReplayRefuses(good,
        new Plan.ResolvedTarget(otherTarget, "hs/main/Main", 9)));
    check("resolved replay rejects info label not matching b9", resolvedReplayRefuses(good,
        new Plan.ResolvedTarget(target, "hs/main/Main", 8)));
    check("resolved replay rejects a negative info label", resolvedReplayRefuses(good,
        new Plan.ResolvedTarget(target, "hs/main/Main", -1)));
    resolvedReplay();

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) { System.exit(1); }
  }

  private static boolean legacyReplayRefuses(Plan.PlanData plan) {
    try {
      ClassFile.of().build(ClassDesc.of("tailcheck.Legacy"), clb ->
          clb.withMethodBody("b7", MethodTypeDesc.of(ConstantDescs.CD_int,
              ClassDesc.of("ghcjvm.rts.Fiber")), ClassFile.ACC_PRIVATE,
              cb -> PlanReplay.replay(cb, plan)));
      return false;
    } catch (PlanRefused expected) { return true; }
  }

  private static boolean resolvedReplayRefuses(
      Plan.PlanData plan, Plan.ResolvedTarget resolved) {
    try {
      ClassFile.of().build(ClassDesc.of("tailcheck.Resolved"), clb ->
          clb.withMethodBody("b7", MethodTypeDesc.of(ConstantDescs.CD_int,
              ClassDesc.of("ghcjvm.rts.Fiber")), ClassFile.ACC_PRIVATE,
              cb -> PlanReplay.replayResolved(cb, plan, resolved)));
      return false;
    } catch (PlanRefused expected) { return true; }
  }
}
