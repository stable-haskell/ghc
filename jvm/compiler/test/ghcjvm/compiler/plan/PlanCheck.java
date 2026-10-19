// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import ghcjvm.rts.Fiber;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Checks for the whole-method plan v1 slice (ADR 0026), the v1.1
 * bitwise-op amendment, the v1.2 shift seam, and the v1.4 FP seam
 * (ADR 0028): decode, verify, and replay.
 *
 * <p>Positive legs decode, verify, and replay a closed linear worker
 * ({@code w[1]+w[1]} into {@code w[0]}) plus a forward-branch worker
 * (two bank reads, {@code lcmp}, both sides deliver {@code w[0]}),
 * then execute both through the Class-File API shape
 * ({@code private b0(Fiber)I}) against a live {@link Fiber}:
 * {@code 21 -> w[0] == 42}, branch legs {@code 9}/{@code 7}, every
 * exit status {@code 2}. Negative legs refuse one contract rule at a
 * time and prove replay of a refused plan fails too.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * -cp <rts-classes> jvm/compiler/src/ghcjvm/compiler/plan/*.java
 * jvm/compiler/test/ghcjvm/compiler/plan/PlanCheck.java
 * && java -cp <classes>:<rts-classes> ghcjvm.compiler.plan.PlanCheck}.
 */
public final class PlanCheck {
  private PlanCheck() {}

  private static int checks;
  private static int failures;

  private static final String D =
      "\"dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd\"";
  private static final String S =
      "\"eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee\"";

  private static final String BASE = "{"
      + "\"admission\":%%ADMISSION%%,"
      + "\"code\":[%%CODE%%],"
      + "\"descriptor\":%%DESC%%,"
      + "\"doc_sha256\":%%DOC%%,"
      + "\"limits\":%%LIMITS%%,"
      + "\"method\":%%METHOD%%,"
      + "\"plan_schema\":%%SCHEMA%%,"
      + "\"profile\":%%PROFILE%%,"
      + "\"regions\":%%REGIONS%%,"
      + "\"reserved\":[%%RESERVED%%],"
      + "\"slots\":[%%SLOTS%%],"
      + "\"source_meta\":%%META%%,"
      + "\"source_sha256\":%%SRC%%,"
      + "\"worker\":%%WORKER%%}";

  private static final String WORKER =
      "{\"module\":\"Main\",\"name\":\"wplus\",\"ns\":\"default\",\"unit\":\"main\"}";
  private static final String ADMISSION = "{\"doc_sha256\":" + D
      + ",\"gate\":\"native-plan-v1\",\"source_sha256\":" + S
      + ",\"worker\":" + WORKER + "}";
  private static final String METHOD = "{\"name\":\"b0\",\"owner\":\"hs/main/Main\"}";
  private static final String LIMITS =
      "{\"max_instructions\":64,\"max_labels\":16,\"max_slots\":16}";
  private static final String RESERVED = "{\"cat\":1,\"role\":\"receiver\","
      + "\"slot\":0,\"type\":\"ref\"},{\"cat\":1,\"role\":\"fiber\","
      + "\"slot\":1,\"type\":\"ref\"}";
  private static final String SLOTS1 = "{\"cat\":2,\"start\":2,\"type\":\"long\"}";
  private static final String SLOTS2 = SLOTS1
      + ",{\"cat\":2,\"start\":4,\"type\":\"long\"}";

  private static final String L0 =
      "{\"initialized\":[0,1],\"name\":\"L0\",\"op\":\"label\"}";
  private static final String GET =
      "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm/rts/Fiber\"}";
  private static final String A1 = "{\"op\":\"aload\",\"slot\":1}";
  private static final String LDC1 = "{\"op\":\"ldc_int\",\"value\":1}";
  private static final String LDC0 = "{\"op\":\"ldc_int\",\"value\":0}";
  private static final String LDC2 = "{\"op\":\"ldc_int\",\"value\":2}";
  private static final String LALOAD = "{\"op\":\"laload\"}";
  private static final String LASTORE = "{\"op\":\"lastore\"}";
  private static final String ST2 = "{\"op\":\"lstore\",\"slot\":2}";
  private static final String LD2 = "{\"op\":\"lload\",\"slot\":2}";
  private static final String READ1 = A1 + "," + GET + "," + LDC1 + ","
      + LALOAD + "," + ST2;
  private static final String EXIT = A1 + "," + GET + "," + LDC0 + ","
      + LD2 + "," + LASTORE + "," + LDC2 + ",{\"op\":\"ireturn\"}";

  private static final String LINEAR = L0 + "," + READ1 + ","
      + LD2 + "," + LD2 + ",{\"op\":\"ladd\"}," + ST2 + "," + EXIT;

  private static final String BRANCH = L0 + "," + READ1 + ","
      + A1 + "," + GET + ",{\"op\":\"ldc_int\",\"value\":2}," + LALOAD + ","
      + "{\"op\":\"lstore\",\"slot\":4},"
      + LD2 + ",{\"op\":\"lload\",\"slot\":4},{\"op\":\"lcmp\"},"
      + "{\"op\":\"ifeq\",\"target\":\"LEQ\"},"
      + "{\"op\":\"ldc_long\",\"value\":\"7\"}," + ST2 + ","
      + "{\"op\":\"goto\",\"target\":\"LEND\"},"
      + "{\"initialized\":[0,1,2,4],\"name\":\"LEQ\",\"op\":\"label\"},"
      + "{\"op\":\"ldc_long\",\"value\":\"9\"}," + ST2 + ","
      + "{\"initialized\":[0,1,2,4],\"name\":\"LEND\",\"op\":\"label\"},"
      + EXIT;

  private static final String SUBMUL = L0 + "," + READ1 + ","
      + A1 + "," + GET + ",{\"op\":\"ldc_int\",\"value\":2}," + LALOAD + ","
      + "{\"op\":\"lstore\",\"slot\":4},"
      + LD2 + ",{\"op\":\"lload\",\"slot\":4},{\"op\":\"lmul\"},"
      + "{\"op\":\"lstore\",\"slot\":4},"
      + "{\"op\":\"lload\",\"slot\":4}," + LD2 + ",{\"op\":\"lsub\"},"
      + ST2 + "," + EXIT;

  private static final String INTLEG = L0 + "," + READ1 + ","
      + "{\"op\":\"ldc_int\",\"value\":5},"
      + "{\"op\":\"istore\",\"slot\":4},"
      + "{\"op\":\"iload\",\"slot\":4},"
      + "{\"op\":\"ifeq\",\"target\":\"LEQ\"},"
      + "{\"op\":\"ldc_long\",\"value\":\"7\"}," + ST2 + ","
      + "{\"op\":\"goto\",\"target\":\"LEND\"},"
      + "{\"initialized\":[0,1,2,4],\"name\":\"LEQ\",\"op\":\"label\"},"
      + "{\"op\":\"ldc_long\",\"value\":\"9\"}," + ST2 + ","
      + "{\"initialized\":[0,1,2,4],\"name\":\"LEND\",\"op\":\"label\"},"
      + EXIT;

  private static final String READ2 = A1 + "," + GET
      + ",{\"op\":\"ldc_int\",\"value\":2}," + LALOAD + ","
      + "{\"op\":\"lstore\",\"slot\":4}";
  private static final String LD4 = "{\"op\":\"lload\",\"slot\":4}";

  private static String bitBody(String op) {
    return L0 + "," + READ1 + "," + READ2 + "," + LD2 + "," + LD4
        + ",{\"op\":\"" + op + "\"}," + ST2 + "," + EXIT;
  }

  private static String shiftBody(String op, int count) {
    return L0 + "," + READ1 + "," + LD2 + ","
        + "{\"op\":\"ldc_int\",\"value\":" + count + "},"
        + "{\"op\":\"" + op + "\"}," + ST2 + "," + EXIT;
  }

  private static final String LD6 = "{\"op\":\"lload\",\"slot\":6}";
  private static final String ST6 = "{\"op\":\"lstore\",\"slot\":6}";
  private static final String L2I = "{\"op\":\"l2i\"}";
  private static final String I2F = "{\"op\":\"int_bits_to_float\"}";
  private static final String F2I = "{\"op\":\"float_to_raw_int_bits\"}";
  private static final String L2D = "{\"op\":\"long_bits_to_double\"}";
  private static final String D2L = "{\"op\":\"double_to_raw_long_bits\"}";
  private static final String FADD = "{\"op\":\"fadd\"}";
  private static final String DADD = "{\"op\":\"dadd\"}";
  private static final String FMUL = "{\"op\":\"fmul\"}";
  private static final String DMUL = "{\"op\":\"dmul\"}";
  private static final String FDIV = "{\"op\":\"fdiv\"}";
  private static final String DDIV = "{\"op\":\"ddiv\"}";
  private static final String F2D = "{\"op\":\"f2d\"}";
  private static final String D2F = "{\"op\":\"d2f\"}";
  private static final String DSQRT = "{\"op\":\"dsqrt\"}";
  private static final String I2L = "{\"op\":\"i2l\"}";
  private static final String MASK32 =
      "{\"op\":\"ldc_long\",\"value\":\"4294967295\"}";
  private static final String LAND = "{\"op\":\"land\"}";
  private static final String SLOTS3 = SLOTS2
      + ",{\"cat\":2,\"start\":6,\"type\":\"long\"}";
  private static final String EXIT6 = A1 + "," + GET + "," + LDC0 + ","
      + LD6 + "," + LASTORE + "," + LDC2 + ",{\"op\":\"ireturn\"}";

  private static String doubleBody() {
    return L0 + "," + READ1 + "," + READ2 + ","
        + LD2 + "," + L2D + "," + LD4 + "," + L2D + ","
        + DADD + "," + D2L + "," + ST6 + "," + EXIT6;
  }

  private static String floatBody() {
    return L0 + "," + READ1 + "," + READ2 + ","
        + LD2 + "," + L2I + "," + I2F + ","
        + LD4 + "," + L2I + "," + I2F + ","
        + FADD + "," + F2I + "," + I2L + ","
        + MASK32 + "," + LAND + "," + ST6 + "," + EXIT6;
  }

  private static String doc(String code, String... kv) {
    Map<String, String> m = new LinkedHashMap<>();
    m.put("%%ADMISSION%%", ADMISSION);
    m.put("%%CODE%%", code);
    m.put("%%DESC%%", "\"(Lghcjvm/rts/Fiber;)I\"");
    m.put("%%DOC%%", D);
    m.put("%%LIMITS%%", LIMITS);
    m.put("%%METHOD%%", METHOD);
    m.put("%%SCHEMA%%", "1");
    m.put("%%PROFILE%%", "\"mplan-blockInt-v1\"");
    m.put("%%REGIONS%%", "[]");
    m.put("%%RESERVED%%", RESERVED);
    m.put("%%SLOTS%%", SLOTS1);
    m.put("%%META%%", "{}");
    m.put("%%SRC%%", S);
    m.put("%%WORKER%%", WORKER);
    for (int i = 0; i < kv.length; i += 2) {
      m.put(kv[i], kv[i + 1]);
    }
    String out = BASE;
    for (Map.Entry<String, String> e : m.entrySet()) {
      out = out.replace(e.getKey(), e.getValue());
    }
    return out;
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static void expectRefused(String name, String json) {
    boolean refused = false;
    try {
      PlanVerify.verify(PlanDecode.decode(json));
    } catch (PlanRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectDecodeRefused(String name, String json) {
    boolean refused = false;
    try {
      PlanDecode.decode(json);
    } catch (PlanRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static final class BytesLoader extends ClassLoader {
    BytesLoader() {
      super(PlanCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static Object runWorker(String json, long w1, long w2,
      String slots) throws Exception {
    return runWorkerDoc(doc(json, "%%SLOTS%%", slots), w1, w2);
  }

  private static Object runWorkerDoc(String fullDoc, long w1, long w2)
      throws Exception {
    Plan.PlanData plan = PlanDecode.decode(fullDoc);
    PlanVerify.verify(plan);
    ClassDesc owner = ClassDesc.of("plancheck.Echo");
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber"));
    byte[] bytes = ClassFile.of().build(owner, clb -> {
      clb.withMethodBody("<init>",
          MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC,
          cb -> {
            cb.aload(0);
            cb.invokespecial(ConstantDescs.CD_Object, "<init>",
                MethodTypeDesc.of(ConstantDescs.CD_void));
            cb.return_();
          });
      clb.withMethodBody("b0", mt, ClassFile.ACC_PRIVATE,
          cb -> PlanReplay.replay(cb, plan));
    });
    MethodModel parsed = ClassFile.of().parse(bytes)
        .methods().stream().filter(mm -> mm.methodName().stringValue().equals("b0"))
        .findFirst().orElseThrow();
    check("replay keeps b0 descriptor",
        parsed.methodTypeSymbol().descriptorString()
            .equals("(Lghcjvm/rts/Fiber;)I"));
    Class<?> cls = new BytesLoader().define(bytes);
    Object self = cls.getDeclaredConstructor().newInstance();
    Method target = cls.getDeclaredMethod("b0", Fiber.class);
    target.setAccessible(true);
    Fiber fiber = new Fiber(1L << 20, 1024, false);
    fiber.w[1] = w1;
    fiber.w[2] = w2;
    Object rc = target.invoke(self, fiber);
    check("exit status is 2", Integer.valueOf(2).equals(rc));
    return fiber.w[0];
  }

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) throws Exception {
    // Positive legs.
    Plan.PlanData linear = PlanDecode.decode(doc(LINEAR));
    PlanVerify.verify(linear);
    check("linear plan verifies", true);
    check("linear replay runs 21+21",
        Long.valueOf(42L).equals(runWorker(LINEAR, 21L, 0L, SLOTS1)));
    PlanVerify.verify(PlanDecode.decode(doc(BRANCH, "%%SLOTS%%", SLOTS2)));
    check("branch plan verifies", true);
    check("branch equal leg delivers 9",
        Long.valueOf(9L).equals(runWorker(BRANCH, 5L, 5L, SLOTS2)));
    check("branch fall leg delivers 7",
        Long.valueOf(7L).equals(runWorker(BRANCH, 5L, 6L, SLOTS2)));
    String iflt = BRANCH.replace("\"ifeq\"", "\"iflt\"");
    PlanVerify.verify(PlanDecode.decode(doc(iflt, "%%SLOTS%%", SLOTS2)));
    check("iflt plan verifies", true);
    check("iflt taken leg delivers 9",
        Long.valueOf(9L).equals(runWorker(iflt, 5L, 6L, SLOTS2)));
    check("iflt fall leg delivers 7",
        Long.valueOf(7L).equals(runWorker(iflt, 6L, 5L, SLOTS2)));
    PlanVerify.verify(PlanDecode.decode(doc(SUBMUL, "%%SLOTS%%", SLOTS2)));
    check("sub/mul plan verifies", true);
    check("sub/mul replays 5*6-5=25",
        Long.valueOf(25L).equals(runWorker(SUBMUL, 5L, 6L, SLOTS2)));
    PlanVerify.verify(PlanDecode.decode(
        doc(INTLEG, "%%SLOTS%%",
            SLOTS1 + ",{\"cat\":1,\"start\":4,\"type\":\"int\"}")));
    check("int-slot plan verifies", true);
    check("int-slot leg delivers 7",
        Long.valueOf(7L).equals(runWorker(INTLEG, 11L, 0L,
            SLOTS1 + ",{\"cat\":1,\"start\":4,\"type\":\"int\"}")));

    // Wire-shape refusals.
    String goodLinear = doc(LINEAR);
    expectRefused("extra top key refuses",
        goodLinear.substring(0, goodLinear.length() - 1) + ",\"zzz\":1}");
    expectRefused("missing profile refuses",
        goodLinear.replace(",\"profile\":\"mplan-blockInt-v1\"", ""));
    expectRefused("unsorted top keys refuse",
        goodLinear.replace(
            "\"plan_schema\":1,\"profile\":\"mplan-blockInt-v1\"",
            "\"profile\":\"mplan-blockInt-v1\",\"plan_schema\":1"));
    expectRefused("schema 2 refuses", doc(LINEAR, "%%SCHEMA%%", "2"));
    expectRefused("null document refuses", null);
    expectRefused("trailing content refuses", doc(LINEAR) + " {}");
    expectRefused("duplicate key refuses",
        doc(LINEAR).replace("{\"op\":\"ireturn\"}",
            "{\"op\":\"ireturn\",\"op\":\"ireturn\"}"));
    expectRefused("unknown op refuses",
        doc(LINEAR).replace("{\"op\":\"ladd\"}", "{\"op\":\"lneg\"}"));
    expectRefused("v16 tail refuses",
        doc(LINEAR).replace("{\"op\":\"ladd\"}", "{\"op\":\"put_next\"}")
            .replace("native-plan-v1\"", "native-plan-v1.6\""));
    expectRefused("v15 cmp refuses",
        doc(LINEAR).replace("{\"op\":\"ladd\"}", "{\"op\":\"fcmpg\"}")
            .replace("native-plan-v1\"", "native-plan-v1.5\""));
    expectRefused("extra op key refuses",
        doc(LINEAR).replace("{\"op\":\"ladd\"}", "{\"op\":\"ladd\",\"x\":1}"));
    expectRefused("ldc_int range refuses",
        doc(LINEAR).replace(LDC2, "{\"op\":\"ldc_int\",\"value\":2147483648}"));
    expectRefused("ldc_int float refuses",
        doc(LINEAR).replace(LDC2, "{\"op\":\"ldc_int\",\"value\":2.0}"));
    expectRefused("ldc_long leading zero refuses",
        doc(BRANCH, "%%SLOTS%%", SLOTS2)
            .replace("{\"op\":\"ldc_long\",\"value\":\"7\"}",
                "{\"op\":\"ldc_long\",\"value\":\"07\"}"));
    expectRefused("ldc_long overflow refuses",
        doc(BRANCH, "%%SLOTS%%", SLOTS2)
            .replace("{\"op\":\"ldc_long\",\"value\":\"7\"}",
                "{\"op\":\"ldc_long\",\"value\":\"9223372036854775808\"}"));
    expectRefused("ldc_long number refuses",
        doc(BRANCH, "%%SLOTS%%", SLOTS2)
            .replace("{\"op\":\"ldc_long\",\"value\":\"7\"}",
                "{\"op\":\"ldc_long\",\"value\":7}"));
    expectRefused("regions nonempty refuses",
        doc(LINEAR, "%%REGIONS%%", "[1]"));
    expectRefused("source_meta nonempty refuses",
        doc(LINEAR, "%%META%%", "{\"a\":1}"));

    // Binding refusals.
    expectRefused("profile refuses",
        doc(LINEAR, "%%PROFILE%%", "\"other\""));
    expectRefused("descriptor refuses",
        doc(LINEAR, "%%DESC%%", "\"(I)I\""));
    expectRefused("reserved role refuses",
        doc(LINEAR, "%%RESERVED%%",
            RESERVED.replace("\"fiber\"", "\"arg\"")));
    expectRefused("method owner refuses",
        doc(LINEAR, "%%METHOD%%",
            "{\"name\":\"b0\",\"owner\":\"hs/other/Mod\"}"));
    expectRefused("method name refuses",
        doc(LINEAR, "%%METHOD%%",
            "{\"name\":\"run\",\"owner\":\"hs/main/Main\"}"));
    expectRefused("admission gate refuses",
        doc(LINEAR, "%%ADMISSION%%",
            ADMISSION.replace("native-plan-v1", "other-gate")));
    expectRefused("admission binding refuses",
        doc(LINEAR, "%%ADMISSION%%", ADMISSION.replace(D, S)));
    expectRefused("worker mismatch refuses",
        doc(LINEAR, "%%WORKER%%",
            WORKER.replace("wplus", "other")));

    // Slot refusals.
    expectRefused("overlap refuses", doc(LINEAR, "%%SLOTS%%",
        SLOTS1 + ",{\"cat\":1,\"start\":3,\"type\":\"int\"}"));
    expectRefused("cat mismatch refuses", doc(LINEAR, "%%SLOTS%%",
        "{\"cat\":1,\"start\":2,\"type\":\"long\"}"));
    expectRefused("slot under 2 refuses", doc(LINEAR, "%%SLOTS%%",
        "{\"cat\":1,\"start\":1,\"type\":\"int\"}"));
    expectRefused("bad slot type refuses", doc(LINEAR, "%%SLOTS%%",
        "{\"cat\":1,\"start\":2,\"type\":\"float\"}"));
    expectRefused("limits envelope refuses", doc(LINEAR, "%%LIMITS%%",
        "{\"max_instructions\":64,\"max_labels\":16,\"max_slots\":17}"));
    expectRefused("limits use refuses", doc(LINEAR, "%%LIMITS%%",
        "{\"max_instructions\":64,\"max_labels\":0,\"max_slots\":16}"));

    // Control-flow refusals.
    expectRefused("undefined label refuses",
        doc(BRANCH, "%%SLOTS%%", SLOTS2)
            .replace("\"target\":\"LEQ\"", "\"target\":\"NOPE\""));
    expectRefused("duplicate label refuses",
        doc(LINEAR.replace(LDC2, L0 + "," + LDC2)));
    expectRefused("backward branch refuses",
        doc((L0 + "," + READ1 + ","
            + "{\"op\":\"goto\",\"target\":\"L0\"}," + EXIT)
            .replace(EXIT, ST2 + "," + EXIT)));
    expectRefused("unreachable refuses",
        doc(L0 + "," + READ1 + ",{\"op\":\"goto\",\"target\":\"LX\"},"
            + LD2 + ","
            + "{\"initialized\":[0,1,2],\"name\":\"LX\",\"op\":\"label\"},"
            + ST2 + "," + EXIT));
    expectRefused("double ireturn refuses",
        doc(LINEAR.replace("{\"op\":\"ireturn\"}",
            "{\"op\":\"ireturn\"},{\"op\":\"ireturn\"}")));
    expectRefused("non-label entry refuses", doc(LD2 + "," + LINEAR));

    // Dataflow refusals.
    expectRefused("uninitialized load refuses",
        doc(L0 + "," + LD2 + "," + ST2 + "," + EXIT));
    expectRefused("load type refuses",
        doc(L0 + "," + READ1 + ",{\"op\":\"iload\",\"slot\":2}," + ST2 + ","
            + EXIT));
    expectRefused("load undeclared refuses",
        doc(L0 + "," + READ1 + ",{\"op\":\"lload\",\"slot\":6}," + ST2 + ","
            + EXIT));
    expectRefused("store reserved refuses",
        doc(L0 + "," + READ1 + ",{\"op\":\"istore\",\"slot\":1}," + ST2 + ","
            + EXIT));
    expectRefused("stack at label refuses",
        doc(BRANCH, "%%SLOTS%%", SLOTS2)
            .replace("{\"op\":\"ldc_long\",\"value\":\"9\"}," + ST2 + ",",
                "{\"op\":\"ldc_long\",\"value\":\"9\"}," + ST2 + "," + LDC1
                    + ","));
    expectRefused("init intersection refuses",
        doc(BRANCH, "%%SLOTS%%", SLOTS2)
            .replace("{\"initialized\":[0,1,2,4],\"name\":\"LEND\"",
                "{\"initialized\":[0,1],\"name\":\"LEND\""));
    expectRefused("missing w0 store refuses",
        doc(L0 + "," + READ1 + "," + LDC2 + ",{\"op\":\"ireturn\"}"));
    expectRefused("exit status refuses",
        doc(LINEAR.replace(LDC2,
            "{\"op\":\"ldc_int\",\"value\":3}")));

    // Template refusals.
    expectRefused("getfield member refuses",
        doc(LINEAR.replace("\"owner\":\"ghcjvm/rts/Fiber\"",
            "\"owner\":\"ghcjvm/rts/Other\"")));
    expectRefused("stray getfield refuses",
        doc(L0 + ",{\"op\":\"aload\",\"slot\":0}," + GET + "," + LDC1 + ","
            + LALOAD + "," + ST2 + "," + EXIT));
    expectRefused("stray laload refuses",
        doc(L0 + "," + READ1 + "," + LD2 + "," + LDC1 + "," + LALOAD + ","
            + ST2 + "," + EXIT));
    expectRefused("write index refuses",
        doc(LINEAR.replace(A1 + "," + GET + "," + LDC0 + "," + LD2 + ","
            + LASTORE, A1 + "," + GET + "," + LDC1 + "," + LD2 + ","
            + LASTORE)));

    // v1.1 gate legs (accepted ADR26 amendment): per-gate opcode
    // vocabulary. v1 carrying a bitwise op refuses at verify (decode
    // stays structural); v1.1 accepts, replays, and executes; unknown
    // gates refuse any code; v1.1 old-ops-only keeps its gate.
    String v11Admission =
        ADMISSION.replace("native-plan-v1", "native-plan-v1.1");
    for (String bitOp : List.of("land", "lor", "lxor")) {
      String bitJson = doc(
          LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"" + bitOp + "\"}"));
      boolean decodeRefused = false;
      try {
        PlanDecode.decode(bitJson);
      } catch (PlanRefused expected) {
        decodeRefused = true;
      }
      check("v1 " + bitOp + " decode refuses", decodeRefused);
      expectRefused("v1 " + bitOp + " refuses", bitJson);
      expectRefused(bitOp + " long underflow refuses",
          doc(L0 + "," + READ1 + "," + LD2 + ",{\"op\":\"" + bitOp + "\"},"
              + ST2 + "," + EXIT,
              "%%ADMISSION%%", v11Admission));
      expectRefused(bitOp + " int operand refuses",
          doc(L0 + "," + READ1 + "," + LD2 + "," + LDC1
              + ",{\"op\":\"" + bitOp + "\"}," + ST2 + "," + EXIT,
              "%%ADMISSION%%", v11Admission));
      expectRefused(bitOp + " ref operand refuses",
          doc(L0 + "," + READ1 + "," + LD2 + "," + A1
              + ",{\"op\":\"" + bitOp + "\"}," + ST2 + "," + EXIT,
              "%%ADMISSION%%", v11Admission));
    }
    expectRefused("v1.1 unknown gate refuses",
        doc(LINEAR, "%%ADMISSION%%",
            ADMISSION.replace("native-plan-v1", "native-plan-v9")));
    boolean v9LandDecodeRefused = false;
    try {
      PlanDecode.decode(doc(
          LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"land\"}"),
          "%%ADMISSION%%",
          ADMISSION.replace("native-plan-v1", "native-plan-v9")));
    } catch (PlanRefused expected) {
      v9LandDecodeRefused = true;
    }
    check("v9 land decode refuses", v9LandDecodeRefused);
    Plan.PlanData otherGate = PlanDecode.decode(doc(LINEAR, "%%ADMISSION%%",
        ADMISSION.replace("native-plan-v1", "other-gate")));
    check("unknown gate old-ops decodes structurally", true);
    boolean otherGateAccepted = true;
    try {
      PlanVerify.verify(otherGate);
    } catch (PlanRefused expected) {
      otherGateAccepted = false;
    }
    check("unknown gate old-ops verify refuses", !otherGateAccepted);
    expectRefused("land extra key refuses",
        doc(LINEAR.replace("{\"op\":\"ladd\"}",
            "{\"op\":\"land\",\"x\":1}")));
    Plan.PlanData v11linear = PlanDecode.decode(
        doc(LINEAR, "%%ADMISSION%%", v11Admission));
    PlanVerify.verify(v11linear);
    check("v1.1 old-ops plan verifies", true);
    check("v1.1 old-ops plan retains gate",
        Plan.GATE_V11.equals(v11linear.admission().gate()));
    Plan.PlanData typedLinear = PlanDecode.decode(doc(LINEAR));
    for (String bitOp : List.of("land", "lor", "lxor")) {
      List<Plan.Op> bitCode = new ArrayList<>();
      for (Plan.Op op : typedLinear.code()) {
        bitCode.add(op instanceof Plan.SimpleOp s && s.op().equals("ladd")
            ? new Plan.SimpleOp(bitOp) : op);
      }
      Plan.Admission v11adm = new Plan.Admission(
          typedLinear.admission().worker(),
          typedLinear.admission().docSha256(),
          typedLinear.admission().sourceSha256(), Plan.GATE_V11);
      Plan.PlanData typedV11 = new Plan.PlanData(
          typedLinear.planSchema(), typedLinear.worker(),
          typedLinear.method(), typedLinear.sourceSha256(),
          typedLinear.docSha256(), typedLinear.profile(),
          typedLinear.descriptor(), typedLinear.reserved(),
          typedLinear.slots(), bitCode, v11adm, typedLinear.limits());
      PlanVerify.verify(typedV11);
      check("typed v1.1 " + bitOp + " verifies", true);
      boolean typedV1refused = false;
      try {
        PlanVerify.verify(new Plan.PlanData(
            typedLinear.planSchema(), typedLinear.worker(),
            typedLinear.method(), typedLinear.sourceSha256(),
            typedLinear.docSha256(), typedLinear.profile(),
            typedLinear.descriptor(), typedLinear.reserved(),
            typedLinear.slots(), bitCode, typedLinear.admission(),
            typedLinear.limits()));
      } catch (PlanRefused expected) {
        typedV1refused = true;
      }
      check("typed v1 " + bitOp + " refuses", typedV1refused);
    }
    check("v1.1 land replays 21&13=5",
        Long.valueOf(5L).equals(runWorkerDoc(
            doc(bitBody("land"), "%%SLOTS%%", SLOTS2, "%%ADMISSION%%",
                v11Admission),
            21L, 13L)));
    check("v1.1 lor replays 21|13=29",
        Long.valueOf(29L).equals(runWorkerDoc(
            doc(bitBody("lor"), "%%SLOTS%%", SLOTS2, "%%ADMISSION%%",
                v11Admission),
            21L, 13L)));
    check("v1.1 lxor replays 21^13=24",
        Long.valueOf(24L).equals(runWorkerDoc(
            doc(bitBody("lxor"), "%%SLOTS%%", SLOTS2, "%%ADMISSION%%",
                v11Admission),
            21L, 13L)));

    // v1.2 gate legs (frozen shift seam): per-gate opcode vocabulary
    // plus the bounded-count guard. v1 and v1.1 carrying a shift op
    // refuse at decode in the historical unknown-op class; v1.2
    // accepts, verifies, and replays; unknown gates refuse shifts at
    // decode; every shift needs its immediately-preceding ldc_int
    // 0..63 count and LONG,INT->LONG stack shape under a passing v1.2
    // gate; v1.2 old-ops-only and v1.2 bitwise plans keep working.
    String v12Admission =
        ADMISSION.replace("native-plan-v1", "native-plan-v1.2");
    for (String shiftOp : List.of("lshl", "lshr", "lushr")) {
      String v1ShiftJson = doc(
          LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"" + shiftOp + "\"}"));
      boolean v1DecodeRefused = false;
      try {
        PlanDecode.decode(v1ShiftJson);
      } catch (PlanRefused expected) {
        v1DecodeRefused = true;
      }
      check("v1 " + shiftOp + " decode refuses", v1DecodeRefused);
      expectRefused("v1 " + shiftOp + " refuses", v1ShiftJson);
      String v11ShiftJson = v1ShiftJson.replace("native-plan-v1",
          "native-plan-v1.1");
      boolean v11DecodeRefused = false;
      try {
        PlanDecode.decode(v11ShiftJson);
      } catch (PlanRefused expected) {
        v11DecodeRefused = true;
      }
      check("v1.1 " + shiftOp + " decode refuses", v11DecodeRefused);
      expectRefused("v1.1 " + shiftOp + " refuses", v11ShiftJson);
      String v9ShiftJson = v1ShiftJson.replace("native-plan-v1",
          "native-plan-v9");
      boolean v9DecodeRefused = false;
      try {
        PlanDecode.decode(v9ShiftJson);
      } catch (PlanRefused expected) {
        v9DecodeRefused = true;
      }
      check("v9 " + shiftOp + " decode refuses", v9DecodeRefused);
      Plan.PlanData typedShift = PlanDecode.decode(
          doc(shiftBody(shiftOp, 3), "%%ADMISSION%%", v12Admission));
      PlanVerify.verify(typedShift);
      check("typed v1.2 " + shiftOp + " verifies", true);
      boolean typedV1refused = false;
      try {
        PlanVerify.verify(new Plan.PlanData(
            typedShift.planSchema(), typedShift.worker(),
            typedShift.method(), typedShift.sourceSha256(),
            typedShift.docSha256(), typedShift.profile(),
            typedShift.descriptor(), typedShift.reserved(),
            typedShift.slots(), typedShift.code(),
            new Plan.Admission(typedShift.admission().worker(),
                typedShift.admission().docSha256(),
                typedShift.admission().sourceSha256(), Plan.GATE),
            typedShift.limits()));
      } catch (PlanRefused expected) {
        typedV1refused = true;
      }
      check("typed v1 " + shiftOp + " refuses", typedV1refused);
      boolean typedV11refused = false;
      try {
        PlanVerify.verify(new Plan.PlanData(
            typedShift.planSchema(), typedShift.worker(),
            typedShift.method(), typedShift.sourceSha256(),
            typedShift.docSha256(), typedShift.profile(),
            typedShift.descriptor(), typedShift.reserved(),
            typedShift.slots(), typedShift.code(),
            new Plan.Admission(typedShift.admission().worker(),
                typedShift.admission().docSha256(),
                typedShift.admission().sourceSha256(), Plan.GATE_V11),
            typedShift.limits()));
      } catch (PlanRefused expected) {
        typedV11refused = true;
      }
      check("typed v1.1 " + shiftOp + " refuses", typedV11refused);
      PlanVerify.verify(PlanDecode.decode(
          doc(shiftBody(shiftOp, 0), "%%ADMISSION%%", v12Admission)));
      check("v1.2 " + shiftOp + " count 0 verifies", true);
      PlanVerify.verify(PlanDecode.decode(
          doc(shiftBody(shiftOp, 63), "%%ADMISSION%%", v12Admission)));
      check("v1.2 " + shiftOp + " count 63 verifies", true);
      expectRefused("v1.2 " + shiftOp + " count 64 refuses",
          doc(shiftBody(shiftOp, 64), "%%ADMISSION%%", v12Admission));
      expectRefused("v1.2 " + shiftOp + " count -1 refuses",
          doc(shiftBody(shiftOp, -1), "%%ADMISSION%%", v12Admission));
      expectRefused("v1.2 " + shiftOp + " missing count refuses",
          doc(L0 + "," + READ1 + "," + LD2 + "," + LD2
              + ",{\"op\":\"" + shiftOp + "\"}," + ST2 + "," + EXIT,
              "%%ADMISSION%%", v12Admission));
      expectRefused("v1.2 " + shiftOp + " label split refuses",
          doc(L0 + "," + READ1 + "," + LD2 + ","
              + "{\"op\":\"ldc_int\",\"value\":3},"
              + "{\"initialized\":[0,1,2],\"name\":\"LX\",\"op\":\"label\"},"
              + "{\"op\":\"" + shiftOp + "\"}," + ST2 + "," + EXIT,
              "%%ADMISSION%%", v12Admission));
      expectRefused("v1.2 " + shiftOp + " ref value refuses",
          doc(L0 + "," + READ1 + "," + A1 + ","
              + "{\"op\":\"ldc_int\",\"value\":3},"
              + "{\"op\":\"" + shiftOp + "\"}," + ST2 + "," + EXIT,
              "%%ADMISSION%%", v12Admission));
      expectRefused("v1.2 " + shiftOp + " missing value refuses",
          doc(L0 + "," + READ1 + ","
              + "{\"op\":\"ldc_int\",\"value\":3},"
              + "{\"op\":\"" + shiftOp + "\"}," + ST2 + "," + EXIT,
              "%%ADMISSION%%", v12Admission));
    }
    Plan.PlanData v12linear = PlanDecode.decode(
        doc(LINEAR, "%%ADMISSION%%", v12Admission));
    PlanVerify.verify(v12linear);
    check("v1.2 old-ops plan verifies", true);
    check("v1.2 old-ops plan retains gate",
        Plan.GATE_V12.equals(v12linear.admission().gate()));
    for (String bitOp : List.of("land", "lor", "lxor")) {
      PlanVerify.verify(PlanDecode.decode(doc(
          LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"" + bitOp + "\"}"),
          "%%ADMISSION%%", v12Admission)));
      check("v1.2 " + bitOp + " verifies", true);
    }
    check("v1.2 lshl replays 21<<3=168",
        Long.valueOf(168L).equals(runWorkerDoc(
            doc(shiftBody("lshl", 3), "%%ADMISSION%%", v12Admission),
            21L, 0L)));
    check("v1.2 lshr replays -16>>2=-4",
        Long.valueOf(-4L).equals(runWorkerDoc(
            doc(shiftBody("lshr", 2), "%%ADMISSION%%", v12Admission),
            -16L, 0L)));
    check("v1.2 lushr replays -16>>>2=4611686018427387900",
        Long.valueOf(4611686018427387900L).equals(runWorkerDoc(
            doc(shiftBody("lushr", 2), "%%ADMISSION%%", v12Admission),
            -16L, 0L)));

    // v1.4 gate legs (frozen FP seam, ADR 0028): per-gate opcode
    // vocabulary, FLOAT/DOUBLE dataflow, the lload/l2i/int_bits_to_float
    // conversion context, and the exact float-return i2l template.
    // Older gates carrying any of the seven FP ops refuse at decode in
    // the historical unknown-op class; v1.4 accepts, verifies, replays,
    // and executes; unknown gates refuse FP ops at decode; v1.4
    // old-ops-only, bitwise, and shift plans keep working.
    String v14Admission =
        ADMISSION.replace("native-plan-v1", "native-plan-v1.4");
    List<String> fpOps = List.of("fadd", "dadd", "int_bits_to_float",
        "float_to_raw_int_bits", "long_bits_to_double",
        "double_to_raw_long_bits", "i2l");
    for (String fpOp : fpOps) {
      String v1FpJson = doc(
          LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"" + fpOp + "\"}"));
      boolean v1DecodeRefused = false;
      try {
        PlanDecode.decode(v1FpJson);
      } catch (PlanRefused expected) {
        v1DecodeRefused = true;
      }
      check("v1 " + fpOp + " decode refuses", v1DecodeRefused);
      expectRefused("v1 " + fpOp + " refuses", v1FpJson);
      expectRefused("v1.1 " + fpOp + " decode refuses",
          v1FpJson.replace("native-plan-v1", "native-plan-v1.1"));
      expectRefused("v1.2 " + fpOp + " decode refuses",
          v1FpJson.replace("native-plan-v1", "native-plan-v1.2"));
      expectRefused("v1.3 " + fpOp + " decode refuses",
          v1FpJson.replace("native-plan-v1", "native-plan-v1.3"));
    }
    String v1FaddJson =
        doc(LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"fadd\"}"));
    expectRefused("v1.1 fadd decode refuses",
        v1FaddJson.replace("native-plan-v1", "native-plan-v1.1"));
    expectRefused("v1.2 fadd decode refuses",
        v1FaddJson.replace("native-plan-v1", "native-plan-v1.2"));
    boolean v9FaddDecodeRefused = false;
    try {
      PlanDecode.decode(
          v1FaddJson.replace("native-plan-v1", "native-plan-v9"));
    } catch (PlanRefused expected) {
      v9FaddDecodeRefused = true;
    }
    check("v9 fadd decode refuses", v9FaddDecodeRefused);
    Plan.PlanData v14linear = PlanDecode.decode(
        doc(LINEAR, "%%ADMISSION%%", v14Admission));
    PlanVerify.verify(v14linear);
    check("v1.4 old-ops plan verifies", true);
    check("v1.4 old-ops plan retains gate",
        Plan.GATE_V14.equals(v14linear.admission().gate()));
    PlanVerify.verify(PlanDecode.decode(doc(
        LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"land\"}"),
        "%%ADMISSION%%", v14Admission)));
    check("v1.4 land verifies", true);
    PlanVerify.verify(PlanDecode.decode(
        doc(shiftBody("lshl", 3), "%%ADMISSION%%", v14Admission)));
    check("v1.4 lshl count 3 verifies", true);
    PlanVerify.verify(PlanDecode.decode(doc(
        L0 + "," + READ1 + "," + READ2 + "," + LD2 + "," + LD4 + ","
            + L2I + ",{\"op\":\"lshl\"}," + ST2 + "," + EXIT,
        "%%SLOTS%%", SLOTS2, "%%ADMISSION%%", v14Admission)));
    check("v1.4 dynamic l2i/shift verifies", true);
    Plan.PlanData typedDouble = PlanDecode.decode(
        doc(doubleBody(), "%%SLOTS%%", SLOTS3, "%%ADMISSION%%",
            v14Admission));
    PlanVerify.verify(typedDouble);
    check("v1.4 double body verifies", true);
    Plan.PlanData typedFloat = PlanDecode.decode(
        doc(floatBody(), "%%SLOTS%%", SLOTS3, "%%ADMISSION%%",
            v14Admission));
    PlanVerify.verify(typedFloat);
    check("v1.4 float body verifies", true);
    check("v1.4 dadd replays 1.5+2.25=3.75",
        Long.valueOf(Double.doubleToRawLongBits(3.75)).equals(runWorkerDoc(
            doc(doubleBody(), "%%SLOTS%%", SLOTS3, "%%ADMISSION%%",
                v14Admission),
            Double.doubleToRawLongBits(1.5),
            Double.doubleToRawLongBits(2.25))));
    long f15 = Float.floatToRawIntBits(1.5f) & 0xFFFFFFFFL;
    long f225 = Float.floatToRawIntBits(2.25f) & 0xFFFFFFFFL;
    long f375 = Float.floatToRawIntBits(3.75f) & 0xFFFFFFFFL;
    check("v1.4 fadd replays 1.5+2.25=3.75",
        Long.valueOf(f375).equals(runWorkerDoc(
            doc(floatBody(), "%%SLOTS%%", SLOTS3, "%%ADMISSION%%",
                v14Admission),
            f15, f225)));
    long fNeg15 = Float.floatToRawIntBits(-1.5f) & 0xFFFFFFFFL;
    long f075 = Float.floatToRawIntBits(0.75f) & 0xFFFFFFFFL;
    check("v1.4 fadd replays -1.5+2.25=0.75 through the mask",
        Long.valueOf(f075).equals(runWorkerDoc(
            doc(floatBody(), "%%SLOTS%%", SLOTS3, "%%ADMISSION%%",
                v14Admission),
            fNeg15, f225)));
    long fNeg225 = Float.floatToRawIntBits(-2.25f) & 0xFFFFFFFFL;
    long fNeg075 = Float.floatToRawIntBits(-0.75f) & 0xFFFFFFFFL;
    check("v1.4 fadd replays 1.5+-2.25=-0.75 through the mask",
        Long.valueOf(fNeg075).equals(runWorkerDoc(
            doc(floatBody(), "%%SLOTS%%", SLOTS3, "%%ADMISSION%%",
                v14Admission),
            f15, fNeg225)));

    // Manually-built plans bypass decode: typed verification still
    // refuses an older gate carrying newer ops.
    boolean typedV1DaddRefused = false;
    try {
      PlanVerify.verify(new Plan.PlanData(
          typedDouble.planSchema(), typedDouble.worker(),
          typedDouble.method(), typedDouble.sourceSha256(),
          typedDouble.docSha256(), typedDouble.profile(),
          typedDouble.descriptor(), typedDouble.reserved(),
          typedDouble.slots(), typedDouble.code(),
          new Plan.Admission(typedDouble.admission().worker(),
              typedDouble.admission().docSha256(),
              typedDouble.admission().sourceSha256(), Plan.GATE),
          typedDouble.limits()));
    } catch (PlanRefused expected) {
      typedV1DaddRefused = true;
    }
    check("typed v1 double body refuses at long_bits_to_double",
        typedV1DaddRefused);
    boolean typedV1I2lRefused = false;
    try {
      PlanVerify.verify(new Plan.PlanData(
          typedFloat.planSchema(), typedFloat.worker(),
          typedFloat.method(), typedFloat.sourceSha256(),
          typedFloat.docSha256(), typedFloat.profile(),
          typedFloat.descriptor(), typedFloat.reserved(),
          typedFloat.slots(), typedFloat.code(),
          new Plan.Admission(typedFloat.admission().worker(),
              typedFloat.admission().docSha256(),
              typedFloat.admission().sourceSha256(), Plan.GATE),
          typedFloat.limits()));
    } catch (PlanRefused expected) {
      typedV1I2lRefused = true;
    }
    check("typed v1 float body refuses at l2i template",
        typedV1I2lRefused);
    boolean typedV13L2iFloatRefused = false;
    try {
      PlanVerify.verify(new Plan.PlanData(
          typedFloat.planSchema(), typedFloat.worker(),
          typedFloat.method(), typedFloat.sourceSha256(),
          typedFloat.docSha256(), typedFloat.profile(),
          typedFloat.descriptor(), typedFloat.reserved(),
          typedFloat.slots(), typedFloat.code(),
          new Plan.Admission(typedFloat.admission().worker(),
              typedFloat.admission().docSha256(),
              typedFloat.admission().sourceSha256(), Plan.GATE_V13),
          typedFloat.limits()));
    } catch (PlanRefused expected) {
      typedV13L2iFloatRefused = true;
    }
    check("typed v1.3 l2i/int_bits_to_float refuses",
        typedV13L2iFloatRefused);

    // Template and stack refusals under the v1.4 gate.
    expectRefused("v1.4 i2l outside float return refuses",
        doc(LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"i2l\"}"),
            "%%ADMISSION%%", v14Admission));
    expectRefused("v1.4 mask mutation refuses",
        doc(floatBody().replace(
                "{\"op\":\"ldc_long\",\"value\":\"4294967295\"}",
                "{\"op\":\"ldc_long\",\"value\":\"4294967294\"}"),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v14Admission));
    expectRefused("v1.4 return land swap refuses",
        doc(floatBody().replace(
                "{\"op\":\"land\"}", "{\"op\":\"lor\"}"),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v14Admission));
    expectRefused("v1.4 missing float_to_raw refuses",
        doc(floatBody().replace(",{\"op\":\"float_to_raw_int_bits\"}", ""),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v14Admission));
    expectRefused("v1.4 fadd int operands refuses",
        doc(LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"fadd\"}"),
            "%%ADMISSION%%", v14Admission));
    expectRefused("v1.4 dadd stack underflow refuses",
        doc(L0 + "," + READ1 + "," + LD2 + "," + DADD + "," + ST2 + ","
            + EXIT,
            "%%ADMISSION%%", v14Admission));
    expectRefused("v1.4 double_to_raw on long refuses",
        doc(L0 + "," + READ1 + "," + LD2 + "," + D2L + "," + ST2 + ","
            + EXIT,
            "%%ADMISSION%%", v14Admission));
    expectRefused("v1.4 float slot refuses",
        doc(LINEAR, "%%SLOTS%%",
            "{\"cat\":1,\"start\":2,\"type\":\"float\"}",
            "%%ADMISSION%%", v14Admission));

    // Additive v1.7 multiply seam: older gates refuse fmul/dmul at
    // decode; v1.7 decodes, verifies with typed pop2/push1 transitions,
    // and replays exact products. Manually-built plans bypassing decode
    // still refuse at typed verification. All execution is UNRUN here
    // until an admitted JVM build runs this check.
    String v17Admission =
        ADMISSION.replace("native-plan-v1", "native-plan-v1.7");
    for (String mulOp : List.of("fmul", "dmul")) {
      String mulJson =
          doc(LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"" + mulOp + "\"}"));
      expectRefused("v1 " + mulOp + " decode refuses", mulJson);
      expectRefused("v1.3 " + mulOp + " decode refuses",
          mulJson.replace("native-plan-v1\"", "native-plan-v1.3\""));
      expectRefused("v1.4 " + mulOp + " decode refuses",
          mulJson.replace("native-plan-v1\"", "native-plan-v1.4\""));
      expectRefused("v1.5 " + mulOp + " decode refuses",
          mulJson.replace("native-plan-v1\"", "native-plan-v1.5\""));
      expectRefused("v1.6 " + mulOp + " decode refuses",
          mulJson.replace("native-plan-v1\"", "native-plan-v1.6\""));
    }
    Plan.PlanData typedFmul = PlanDecode.decode(doc(
        floatBody().replace(FADD, FMUL),
        "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v17Admission));
    PlanVerify.verify(typedFmul);
    check("v1.7 float mul body verifies", true);
    Plan.PlanData typedDmul = PlanDecode.decode(doc(
        doubleBody().replace(DADD, DMUL),
        "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v17Admission));
    PlanVerify.verify(typedDmul);
    check("v1.7 double mul body verifies", true);
    long f3375 = Float.floatToRawIntBits(3.375f) & 0xFFFFFFFFL;
    check("v1.7 fmul replays 1.5*2.25=3.375",
        Long.valueOf(f3375).equals(runWorkerDoc(
            doc(floatBody().replace(FADD, FMUL),
                "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v17Admission),
            f15, f225)));
    long fNeg3375 = Float.floatToRawIntBits(-3.375f) & 0xFFFFFFFFL;
    check("v1.7 fmul replays -1.5*2.25=-3.375 through the mask",
        Long.valueOf(fNeg3375).equals(runWorkerDoc(
            doc(floatBody().replace(FADD, FMUL),
                "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v17Admission),
            fNeg15, f225)));
    check("v1.7 dmul replays 1.5*2.25=3.375",
        Long.valueOf(Double.doubleToRawLongBits(3.375)).equals(runWorkerDoc(
            doc(doubleBody().replace(DADD, DMUL),
                "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v17Admission),
            Double.doubleToRawLongBits(1.5),
            Double.doubleToRawLongBits(2.25))));
    for (String v14v16 : List.of("native-plan-v1.4", "native-plan-v1.6")) {
      boolean typedOldMulRefused = false;
      try {
        PlanVerify.verify(new Plan.PlanData(
            typedFmul.planSchema(), typedFmul.worker(),
            typedFmul.method(), typedFmul.sourceSha256(),
            typedFmul.docSha256(), typedFmul.profile(),
            typedFmul.descriptor(), typedFmul.reserved(),
            typedFmul.slots(), typedFmul.code(),
            new Plan.Admission(typedFmul.admission().worker(),
                typedFmul.admission().docSha256(),
                typedFmul.admission().sourceSha256(), v14v16),
            typedFmul.limits()));
      } catch (PlanRefused expected) {
        typedOldMulRefused = true;
      }
      check("typed " + v14v16 + " fmul body refuses", typedOldMulRefused);
    }
    expectRefused("v1.7 fmul int operands refuses",
        doc(LINEAR.replace("{\"op\":\"ladd\"}", FMUL),
            "%%ADMISSION%%", v17Admission));
    expectRefused("v1.7 dmul stack underflow refuses",
        doc(L0 + "," + READ1 + "," + LD2 + "," + DMUL + "," + ST2 + ","
            + EXIT,
            "%%ADMISSION%%", v17Admission));
    expectRefused("v1.7 dmul float operands refuses",
        doc(floatBody().replace(FADD, DMUL),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v17Admission));
    expectRefused("v1.7 fmul double operands refuses",
        doc(doubleBody().replace(DADD, FMUL),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v17Admission));

    // Additive v1.8 division seam: older gates (including v1.7)
    // refuse fdiv/ddiv at decode; v1.8 decodes, verifies with typed
    // pop2/push1 transitions, and replays exact quotients. Only finite
    // exact cases are replayed here; division edge semantics stay with
    // the scalar oracle. All execution is UNRUN here until an admitted
    // JVM build runs this check.
    String v18Admission =
        ADMISSION.replace("native-plan-v1", "native-plan-v1.8");
    for (String divOp : List.of("fdiv", "ddiv")) {
      String divJson =
          doc(LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"" + divOp + "\"}"));
      expectRefused("v1 " + divOp + " decode refuses", divJson);
      expectRefused("v1.3 " + divOp + " decode refuses",
          divJson.replace("native-plan-v1\"", "native-plan-v1.3\""));
      expectRefused("v1.4 " + divOp + " decode refuses",
          divJson.replace("native-plan-v1\"", "native-plan-v1.4\""));
      expectRefused("v1.5 " + divOp + " decode refuses",
          divJson.replace("native-plan-v1\"", "native-plan-v1.5\""));
      expectRefused("v1.6 " + divOp + " decode refuses",
          divJson.replace("native-plan-v1\"", "native-plan-v1.6\""));
      expectRefused("v1.7 " + divOp + " decode refuses",
          divJson.replace("native-plan-v1\"", "native-plan-v1.7\""));
    }
    Plan.PlanData typedFdiv = PlanDecode.decode(doc(
        floatBody().replace(FADD, FDIV),
        "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v18Admission));
    PlanVerify.verify(typedFdiv);
    check("v1.8 float div body verifies", true);
    Plan.PlanData typedDdiv = PlanDecode.decode(doc(
        doubleBody().replace(DADD, DDIV),
        "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v18Admission));
    PlanVerify.verify(typedDdiv);
    check("v1.8 double div body verifies", true);
    long f35 = Float.floatToRawIntBits(3.5f) & 0xFFFFFFFFL;
    check("v1.8 fdiv replays 7.0/2.0=3.5",
        Long.valueOf(f35).equals(runWorkerDoc(
            doc(floatBody().replace(FADD, FDIV),
                "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v18Admission),
            Float.floatToRawIntBits(7.0f) & 0xFFFFFFFFL,
            Float.floatToRawIntBits(2.0f) & 0xFFFFFFFFL)));
    check("v1.8 ddiv replays 7.0/2.0=3.5",
        Long.valueOf(Double.doubleToRawLongBits(3.5)).equals(runWorkerDoc(
            doc(doubleBody().replace(DADD, DDIV),
                "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v18Admission),
            Double.doubleToRawLongBits(7.0),
            Double.doubleToRawLongBits(2.0))));
    for (String oldGate : List.of("native-plan-v1.4", "native-plan-v1.7")) {
      boolean typedOldDivRefused = false;
      try {
        PlanVerify.verify(new Plan.PlanData(
            typedFdiv.planSchema(), typedFdiv.worker(),
            typedFdiv.method(), typedFdiv.sourceSha256(),
            typedFdiv.docSha256(), typedFdiv.profile(),
            typedFdiv.descriptor(), typedFdiv.reserved(),
            typedFdiv.slots(), typedFdiv.code(),
            new Plan.Admission(typedFdiv.admission().worker(),
                typedFdiv.admission().docSha256(),
                typedFdiv.admission().sourceSha256(), oldGate),
            typedFdiv.limits()));
      } catch (PlanRefused expected) {
        typedOldDivRefused = true;
      }
      check("typed " + oldGate + " fdiv body refuses", typedOldDivRefused);
    }
    expectRefused("v1.8 fdiv int operands refuses",
        doc(LINEAR.replace("{\"op\":\"ladd\"}", FDIV),
            "%%ADMISSION%%", v18Admission));
    expectRefused("v1.8 ddiv stack underflow refuses",
        doc(L0 + "," + READ1 + "," + LD2 + "," + DDIV + "," + ST2 + ","
            + EXIT,
            "%%ADMISSION%%", v18Admission));
    expectRefused("v1.8 ddiv float operands refuses",
        doc(floatBody().replace(FADD, DDIV),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v18Admission));
    expectRefused("v1.8 fdiv double operands refuses",
        doc(doubleBody().replace(DADD, FDIV),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v18Admission));
    check("v1.8 fmul body still verifies",
        runWorkerDoc(
            doc(floatBody().replace(FADD, FMUL),
                "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v18Admission),
            f15, f225).equals(Long.valueOf(f3375)));

    // Additive v1.9 conversion seam: older gates (including v1.8)
    // refuse f2d/d2f at decode; v1.9 decodes, verifies with typed
    // pop1/push1 cross-lane transitions, and replays exact
    // conversions. Widening is exact for every finite binary32 input;
    // narrowing replays exactly-representable values, one RNE halfway
    // case, overflow to infinity, and underflow to zero. NaN payloads
    // and the remaining edge semantics stay with the scalar oracle.
    // All execution is UNRUN here until an admitted JVM build runs
    // this check.
    String v19Admission =
        ADMISSION.replace("native-plan-v1", "native-plan-v1.9");
    String f2dBody = L0 + "," + READ1 + "," + READ2 + ","
        + LD2 + "," + L2I + "," + I2F + ","
        + F2D + "," + D2L + "," + ST6 + "," + EXIT6;
    String d2fBody = L0 + "," + READ1 + "," + READ2 + ","
        + LD2 + "," + L2D + ","
        + D2F + "," + F2I + "," + I2L + ","
        + MASK32 + "," + LAND + "," + ST6 + "," + EXIT6;
    for (String convOp : List.of("f2d", "d2f")) {
      String convJson =
          doc(LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"" + convOp + "\"}"));
      expectRefused("v1 " + convOp + " decode refuses", convJson);
      expectRefused("v1.3 " + convOp + " decode refuses",
          convJson.replace("native-plan-v1\"", "native-plan-v1.3\""));
      expectRefused("v1.4 " + convOp + " decode refuses",
          convJson.replace("native-plan-v1\"", "native-plan-v1.4\""));
      expectRefused("v1.5 " + convOp + " decode refuses",
          convJson.replace("native-plan-v1\"", "native-plan-v1.5\""));
      expectRefused("v1.6 " + convOp + " decode refuses",
          convJson.replace("native-plan-v1\"", "native-plan-v1.6\""));
      expectRefused("v1.7 " + convOp + " decode refuses",
          convJson.replace("native-plan-v1\"", "native-plan-v1.7\""));
      expectRefused("v1.8 " + convOp + " decode refuses",
          convJson.replace("native-plan-v1\"", "native-plan-v1.8\""));
      expectRefused("future gate " + convOp + " decode refuses",
          convJson.replace("native-plan-v1\"", "native-plan-future\""));
    }
    Plan.PlanData typedF2d = PlanDecode.decode(doc(
        f2dBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission));
    PlanVerify.verify(typedF2d);
    check("v1.9 float convert body verifies", true);
    Plan.PlanData typedD2f = PlanDecode.decode(doc(
        d2fBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission));
    PlanVerify.verify(typedD2f);
    check("v1.9 double convert body verifies", true);
    check("v1.9 f2d replays 1.5f widening",
        Long.valueOf(Double.doubleToRawLongBits(1.5)).equals(runWorkerDoc(
            doc(f2dBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            Float.floatToRawIntBits(1.5f) & 0xFFFFFFFFL, 0L)));
    check("v1.9 f2d replays 0.1f widening",
        Long.valueOf(Double.doubleToRawLongBits((double) 0.1f)).equals(runWorkerDoc(
            doc(f2dBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            Float.floatToRawIntBits(0.1f) & 0xFFFFFFFFL, 0L)));
    check("v1.9 f2d replays minus-zero widening",
        Long.valueOf(Double.doubleToRawLongBits(-0.0)).equals(runWorkerDoc(
            doc(f2dBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            Float.floatToRawIntBits(-0.0f) & 0xFFFFFFFFL, 0L)));
    check("v1.9 f2d replays min-subnormal widening",
        Long.valueOf(Double.doubleToRawLongBits(
            (double) Float.intBitsToFloat(1))).equals(runWorkerDoc(
            doc(f2dBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            1L, 0L)));
    check("v1.9 d2f replays 1.5 narrowing",
        Long.valueOf(Float.floatToRawIntBits(1.5f) & 0xFFFFFFFFL).equals(runWorkerDoc(
            doc(d2fBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            Double.doubleToRawLongBits(1.5), 0L)));
    check("v1.9 d2f replays halfway rounds to even 1.0f",
        Long.valueOf(Float.floatToRawIntBits(1.0f) & 0xFFFFFFFFL).equals(runWorkerDoc(
            doc(d2fBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            Double.doubleToRawLongBits(1.0 + Math.scalb(1.0, -24)), 0L)));
    check("v1.9 d2f replays max-double overflow to infinity",
        Long.valueOf(Float.floatToRawIntBits(
            Float.POSITIVE_INFINITY) & 0xFFFFFFFFL).equals(runWorkerDoc(
            doc(d2fBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            Double.doubleToRawLongBits(Double.MAX_VALUE), 0L)));
    check("v1.9 d2f replays min-subnormal underflow to zero",
        Long.valueOf(Float.floatToRawIntBits(0.0f) & 0xFFFFFFFFL).equals(runWorkerDoc(
            doc(d2fBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            Double.doubleToRawLongBits(Double.MIN_VALUE), 0L)));
    for (String oldGate : List.of("native-plan-v1.4", "native-plan-v1.5",
        "native-plan-v1.6", "native-plan-v1.7", "native-plan-v1.8")) {
      boolean typedOldConvRefused = false;
      try {
        PlanVerify.verify(new Plan.PlanData(
            typedF2d.planSchema(), typedF2d.worker(),
            typedF2d.method(), typedF2d.sourceSha256(),
            typedF2d.docSha256(), typedF2d.profile(),
            typedF2d.descriptor(), typedF2d.reserved(),
            typedF2d.slots(), typedF2d.code(),
            new Plan.Admission(typedF2d.admission().worker(),
                typedF2d.admission().docSha256(),
                typedF2d.admission().sourceSha256(), oldGate),
            typedF2d.limits()));
      } catch (PlanRefused expected) {
        typedOldConvRefused = true;
      }
      check("typed " + oldGate + " f2d body refuses", typedOldConvRefused);
    }
    expectRefused("v1.9 f2d double operands refuses",
        doc(doubleBody().replace(DADD, F2D),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission));
    expectRefused("v1.9 d2f float operands refuses",
        doc(floatBody().replace(FADD, D2F),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission));
    expectRefused("v1.9 f2d stack underflow refuses",
        doc(L0 + "," + READ1 + "," + F2D + "," + D2L + "," + ST6 + ","
            + EXIT6,
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission));
    expectRefused("v1.9 d2f int operands refuses",
        doc(LINEAR.replace("{\"op\":\"ladd\"}", D2F),
            "%%ADMISSION%%", v19Admission));
    check("v1.9 fdiv body still verifies",
        runWorkerDoc(
            doc(floatBody().replace(FADD, FDIV),
                "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v19Admission),
            Float.floatToRawIntBits(7.0f) & 0xFFFFFFFFL,
            Float.floatToRawIntBits(2.0f) & 0xFFFFFFFFL)
            .equals(Long.valueOf(f35)));

    // Additive v1.10 sqrt seam: older gates (including v1.9)
    // refuse dsqrt at decode; v1.10 decodes, verifies with the typed
    // pop1/push1 double transition, and replays one fixed
    // Math.sqrt call. Exact integer-square roots, signed zero,
    // subnormal, infinity, and negative inputs replay exactly;
    // negative and NaN inputs yield NaN (class only, no payload
    // claim). The float lane composes the existing f2d/dsqrt/d2f
    // ops. All execution is UNRUN here until an admitted JVM build
    // runs this check.
    String v110Admission =
        ADMISSION.replace("native-plan-v1", "native-plan-v1.10");
    String sqrtBody = L0 + "," + READ1 + "," + READ2 + ","
        + LD2 + "," + L2D + ","
        + DSQRT + "," + D2L + "," + ST6 + "," + EXIT6;
    String floatSqrtBody = L0 + "," + READ1 + "," + READ2 + ","
        + LD2 + "," + L2I + "," + I2F + ","
        + F2D + "," + DSQRT + "," + D2F + "," + F2I + "," + I2L + ","
        + MASK32 + "," + LAND + "," + ST6 + "," + EXIT6;
    for (String oldGate : List.of("native-plan-v1", "native-plan-v1.1",
        "native-plan-v1.2", "native-plan-v1.3", "native-plan-v1.4",
        "native-plan-v1.5", "native-plan-v1.6", "native-plan-v1.7",
        "native-plan-v1.8", "native-plan-v1.9")) {
      String sqrtJson =
          doc(LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"dsqrt\"}"));
      expectDecodeRefused("v110 gate " + oldGate + " dsqrt decode refuses",
          oldGate.equals("native-plan-v1") ? sqrtJson
              : sqrtJson.replace("native-plan-v1\"", oldGate + "\""));
    }
    expectDecodeRefused("future gate dsqrt decode refuses",
        doc(LINEAR.replace("{\"op\":\"ladd\"}", "{\"op\":\"dsqrt\"}"))
            .replace("native-plan-v1\"", "native-plan-future\""));
    Plan.PlanData typedSqrt = PlanDecode.decode(doc(
        sqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission));
    PlanVerify.verify(typedSqrt);
    check("v1.10 double sqrt body verifies", true);
    Plan.PlanData typedFloatSqrt = PlanDecode.decode(doc(
        floatSqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission));
    PlanVerify.verify(typedFloatSqrt);
    check("v1.10 float sqrt body verifies", true);
    check("v1.10 dsqrt replays exact root of four",
        Long.valueOf(Double.doubleToRawLongBits(2.0)).equals(runWorkerDoc(
            doc(sqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Double.doubleToRawLongBits(4.0), 0L)));
    check("v1.10 dsqrt replays root of two",
        Long.valueOf(Double.doubleToRawLongBits(Math.sqrt(2.0))).equals(runWorkerDoc(
            doc(sqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Double.doubleToRawLongBits(2.0), 0L)));
    check("v1.10 dsqrt replays minus-zero root",
        Long.valueOf(Double.doubleToRawLongBits(-0.0)).equals(runWorkerDoc(
            doc(sqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Double.doubleToRawLongBits(-0.0), 0L)));
    check("v1.10 dsqrt replays min-subnormal root",
        Long.valueOf(Double.doubleToRawLongBits(
            Math.sqrt(Double.MIN_VALUE))).equals(runWorkerDoc(
            doc(sqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Double.doubleToRawLongBits(Double.MIN_VALUE), 0L)));
    check("v1.10 dsqrt replays plus-infinity root",
        Long.valueOf(Double.doubleToRawLongBits(
            Double.POSITIVE_INFINITY)).equals(runWorkerDoc(
            doc(sqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Double.doubleToRawLongBits(Double.POSITIVE_INFINITY), 0L)));
    check("v1.10 dsqrt replays negative root as NaN",
        Double.isNaN(Double.longBitsToDouble(((Long) runWorkerDoc(
            doc(sqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Double.doubleToRawLongBits(-1.0), 0L)).longValue())));
    check("v1.10 dsqrt replays max-double root",
        Long.valueOf(Double.doubleToRawLongBits(
            Math.sqrt(Double.MAX_VALUE))).equals(runWorkerDoc(
            doc(sqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Double.doubleToRawLongBits(Double.MAX_VALUE), 0L)));
    check("v1.10 float sqrt replays exact root of nine",
        Long.valueOf(Float.floatToRawIntBits(3.0f) & 0xFFFFFFFFL).equals(runWorkerDoc(
            doc(floatSqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Float.floatToRawIntBits(9.0f) & 0xFFFFFFFFL, 0L)));
    check("v1.10 float sqrt replays root of two",
        Long.valueOf(Float.floatToRawIntBits(
            (float) Math.sqrt((double) 2.0f)) & 0xFFFFFFFFL).equals(runWorkerDoc(
            doc(floatSqrtBody, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Float.floatToRawIntBits(2.0f) & 0xFFFFFFFFL, 0L)));
    for (String oldGate : List.of("native-plan-v1.4",
        "native-plan-v1.6", "native-plan-v1.7", "native-plan-v1.8",
        "native-plan-v1.9")) {
      boolean typedOldSqrtRefused = false;
      try {
        PlanVerify.verify(new Plan.PlanData(
            typedSqrt.planSchema(), typedSqrt.worker(),
            typedSqrt.method(), typedSqrt.sourceSha256(),
            typedSqrt.docSha256(), typedSqrt.profile(),
            typedSqrt.descriptor(), typedSqrt.reserved(),
            typedSqrt.slots(), typedSqrt.code(),
            new Plan.Admission(typedSqrt.admission().worker(),
                typedSqrt.admission().docSha256(),
                typedSqrt.admission().sourceSha256(), oldGate),
            typedSqrt.limits()));
      } catch (PlanRefused expected) {
        typedOldSqrtRefused = expected.getMessage()
            .contains("`dsqrt` requires gate `native-plan-v1.10`");
      }
      check("typed " + oldGate + " dsqrt body refuses", typedOldSqrtRefused);
    }
    // v1.5 demands the tail shape before dataflow, so the return-only
    // body above cannot isolate the sqrt guard there. This carrier is a
    // fully valid v1.5 tail plan (base prefix, canonical 11-op suffix,
    // bound target); the variant splices dsqrt into the typed prefix so
    // the only possible refusal is the manual sqrt guard.
    String A0 = "{\"op\":\"aload\",\"slot\":0}";
    String LDC_LONG2 = "{\"op\":\"ldc_long\",\"value\":\"2\"}";
    String LADD = "{\"op\":\"ladd\"}";
    String ST4 = "{\"op\":\"lstore\",\"slot\":4}";
    String TAIL_TARGET = "{\"class_entry\":\"hs/main/Main.class\","
        + "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\","
        + "\"name\":\"wplus\",\"ns\":\"v\",\"unit\":\"main\"},"
        + "\"method\":{\"name\":\"b1\",\"owner\":\"hs/main/Main\"}}";
    String OWN_INFO =
        "{\"op\":\"get_own_info\",\"target\":" + TAIL_TARGET + "}";
    String PUT_NEXT = "{\"op\":\"put_next\"}";
    String v15Admission =
        ADMISSION.replace("native-plan-v1\"", "native-plan-v1.5\"");
    String v15TailBase = L0 + "," + READ1 + ","
        + LD2 + "," + LDC_LONG2 + "," + LADD + "," + ST4 + ","
        + A1 + "," + GET + "," + LDC0 + "," + LD4 + "," + LASTORE + ","
        + A1 + "," + A0 + "," + OWN_INFO + "," + PUT_NEXT + ","
        + LDC0 + ",{\"op\":\"ireturn\"}";
    Plan.PlanData v15TailCarrier = PlanDecode.decode(doc(
        v15TailBase, "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v15Admission));
    PlanVerify.verify(v15TailCarrier);
    check("v1.5 tail carrier verifies", true);
    boolean v15SqrtIsolated = false;
    try {
      List<Plan.Op> withSqrt = new ArrayList<>(v15TailCarrier.code());
      withSqrt.add(1 + 5 + 4, new Plan.SimpleOp("dsqrt"));
      PlanVerify.verify(new Plan.PlanData(
          v15TailCarrier.planSchema(), v15TailCarrier.worker(),
          v15TailCarrier.method(), v15TailCarrier.sourceSha256(),
          v15TailCarrier.docSha256(), v15TailCarrier.profile(),
          v15TailCarrier.descriptor(), v15TailCarrier.reserved(),
          v15TailCarrier.slots(), withSqrt,
          v15TailCarrier.admission(), v15TailCarrier.limits()));
    } catch (PlanRefused expected) {
      v15SqrtIsolated = expected.getMessage()
          .contains("`dsqrt` requires gate `native-plan-v1.10`");
    }
    check("v1.5 dsqrt refusal isolates sqrt guard", v15SqrtIsolated);
    expectRefused("v1.10 dsqrt float operands refuses",
        doc(floatBody().replace(FADD, DSQRT),
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission));
    expectRefused("v1.10 dsqrt stack underflow refuses",
        doc(L0 + "," + READ1 + "," + DSQRT + "," + D2L + "," + ST6 + ","
            + EXIT6,
            "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission));
    expectRefused("v1.10 dsqrt int operands refuses",
        doc(LINEAR.replace("{\"op\":\"ladd\"}", DSQRT),
            "%%ADMISSION%%", v110Admission));
    check("v1.10 ddiv body still verifies",
        runWorkerDoc(
            doc(doubleBody().replace(DADD, DDIV),
                "%%SLOTS%%", SLOTS3, "%%ADMISSION%%", v110Admission),
            Double.doubleToRawLongBits(7.0),
            Double.doubleToRawLongBits(2.0))
            .equals(Long.valueOf(Double.doubleToRawLongBits(3.5))));

    // Replay of a refused plan fails too.
    boolean replayRefused = false;
    try {
      Plan.PlanData bad =
          PlanDecode.decode(doc(LINEAR.replace(LDC2,
              "{\"op\":\"ldc_int\",\"value\":3}")));
      ClassDesc owner = ClassDesc.of("plancheck.Bad");
      MethodTypeDesc badMt = MethodTypeDesc.of(ConstantDescs.CD_int,
          ClassDesc.of("ghcjvm.rts.Fiber"));
      ClassFile.of().build(owner, clb -> clb.withMethodBody("b0", badMt,
          ClassFile.ACC_PRIVATE, cb -> PlanReplay.replay(cb, bad)));
    } catch (PlanRefused expected) {
      replayRefused = true;
    }
    check("replay of refused plan refuses", replayRefused);

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
