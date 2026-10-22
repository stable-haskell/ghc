// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.plan.Plan;
import ghcjvm.compiler.plan.PlanDecode;
import ghcjvm.compiler.plan.PlanRefused;
import ghcjvm.compiler.plan.PlanReplay;
import ghcjvm.compiler.plan.PlanVerify;
import ghcjvm.rts.Fiber;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

/**
 * Checks for the plan v1.13 unsigned quot/rem seam (Goal29): the
 * Haskell {@code OLUDiv} / {@code OLURem} ops ({@code {"op":"ludiv"}}
 * / {@code {"op":"lurem"}}) under gate {@code native-plan-v1.13}
 * ({@link Plan#GATE_V113}).
 *
 * <p>Positive legs raw-decode {@code ludiv} / {@code lurem} under
 * v1.13 in the exact 22-op bank template the projector emits
 * (dividend bank to slot 2, divisor bank to slot 4, result to slot
 * 6), typed-verify the pop-two-{@code long}/push-one-{@code long}
 * transition, replay the single fixed {@code invokestatic
 * java/lang/Long.divideUnsigned(JJ)J} /
 * {@code remainderUnsigned(JJ)J} call (exactly one call per plan, no
 * caller fields), and execute the generated class ({@code private
 * b0(Fiber)I}) against a live {@link Fiber}: the quotient (or
 * remainder) of {@code w[0]} by {@code w[1]} lands in {@code w[0]},
 * exit status {@code 2}. Execution verdicts come from an independent
 * restoring-division oracle over nonzero/high-bit/max/1 divisors;
 * the oracle is cross-pinned against {@code Long.divideUnsigned} /
 * {@code Long.remainderUnsigned} but the replay under test never
 * consults it. A reversed-bank body proves actual AST operand order
 * survives (division is noncommutative), and a same-bank body pins
 * the repeated-formal edge. Divide-by-zero has no live leg here:
 * the boxed catch-zero control belongs to the E2E pipeline.
 *
 * <p>Negative legs refuse every pre-v1.13 gate at decode and at
 * typed verify, wrong stack types, stack underflow, and extra wire
 * keys. v1.13 rejects FP, tail, frame, conversion, and
 * {@code lreverse} ops, while inherited WORD arithmetic/bit/shift
 * legs still verify. The 64/65-op instruction boundary is
 * gate-independent and stays covered by
 * {@code PlanWordReverseCheck}.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * -cp <rts-classes> jvm/compiler/src/ghcjvm/compiler/plan/*.java
 * jvm/compiler/test/ghcjvm/compiler/PlanWordQuotRemCheck.java
 * && java -cp <classes>:<rts-classes> ghcjvm.compiler.PlanWordQuotRemCheck}.
 */
public final class PlanWordQuotRemCheck {
  private PlanWordQuotRemCheck() {}

  private static int checks;
  private static int failures;

  private static final String D =
      "dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd";
  private static final String S =
      "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee";

  private static final String WORKER =
      "{\"module\":\"Main\",\"name\":\"wquotrem\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String METHOD = "{\"name\":\"b0\",\"owner\":\"hs/main/Main\"}";
  private static final String LIMITS =
      "{\"max_instructions\":64,\"max_labels\":16,\"max_slots\":16}";
  private static final String RESERVED = "{\"cat\":1,\"role\":\"receiver\","
      + "\"slot\":0,\"type\":\"ref\"},{\"cat\":1,\"role\":\"fiber\","
      + "\"slot\":1,\"type\":\"ref\"}";
  private static final String SLOTS246 =
      "{\"cat\":2,\"start\":2,\"type\":\"long\"},"
      + "{\"cat\":2,\"start\":4,\"type\":\"long\"},"
      + "{\"cat\":2,\"start\":6,\"type\":\"long\"}";

  private static final String L0 =
      "{\"initialized\":[0,1],\"name\":\"L0\",\"op\":\"label\"}";
  private static final String GET =
      "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm/rts/Fiber\"}";
  private static final String A1 = "{\"op\":\"aload\",\"slot\":1}";
  private static final String LDC0 = "{\"op\":\"ldc_int\",\"value\":0}";
  private static final String LDC1 = "{\"op\":\"ldc_int\",\"value\":1}";
  private static final String LDC2 = "{\"op\":\"ldc_int\",\"value\":2}";
  private static final String LALOAD = "{\"op\":\"laload\"}";
  private static final String LASTORE = "{\"op\":\"lastore\"}";
  private static final String ST2 = "{\"op\":\"lstore\",\"slot\":2}";
  private static final String ST4 = "{\"op\":\"lstore\",\"slot\":4}";
  private static final String ST6 = "{\"op\":\"lstore\",\"slot\":6}";
  private static final String LD2 = "{\"op\":\"lload\",\"slot\":2}";
  private static final String LD4 = "{\"op\":\"lload\",\"slot\":4}";
  private static final String LD6 = "{\"op\":\"lload\",\"slot\":6}";
  // Bank read: w[bank] into slot. Dividend always lands in slot 2,
  // divisor in slot 4; the bank index selects the formal.
  private static final String READ0TO2 = A1 + "," + GET + "," + LDC0 + ","
      + LALOAD + "," + ST2;
  private static final String READ1TO2 = A1 + "," + GET + "," + LDC1 + ","
      + LALOAD + "," + ST2;
  private static final String READ0TO4 = A1 + "," + GET + "," + LDC0 + ","
      + LALOAD + "," + ST4;
  private static final String READ1TO4 = A1 + "," + GET + "," + LDC1 + ","
      + LALOAD + "," + ST4;
  private static final String EXIT6 = A1 + "," + GET + "," + LDC0 + ","
      + LD6 + "," + LASTORE + "," + LDC2 + ",{\"op\":\"ireturn\"}";
  private static final String EXIT2 = A1 + "," + GET + "," + LDC0 + ","
      + LD2 + "," + LASTORE + "," + LDC2 + ",{\"op\":\"ireturn\"}";
  private static final String SLOTS2 =
      "{\"cat\":2,\"start\":2,\"type\":\"long\"}";

  private static final String LUDIV = "{\"op\":\"ludiv\"}";
  private static final String LUREM = "{\"op\":\"lurem\"}";
  private static final String LAND = "{\"op\":\"land\"}";
  private static final String LSHL = "{\"op\":\"lshl\"}";
  private static final String LREVERSE = "{\"op\":\"lreverse\"}";

  // Exact 22-op projector template: dividend bank 0, divisor bank 1.
  private static final String BODY_DIV = L0 + "," + READ0TO2 + ","
      + READ1TO4 + "," + LD2 + "," + LD4 + "," + LUDIV + "," + ST6 + ","
      + EXIT6;
  private static final String BODY_REM = L0 + "," + READ0TO2 + ","
      + READ1TO4 + "," + LD2 + "," + LD4 + "," + LUREM + "," + ST6 + ","
      + EXIT6;
  // Reversed banks: dividend bank 1, divisor bank 0.
  private static final String BODY_DIV_REV = L0 + "," + READ1TO2 + ","
      + READ0TO4 + "," + LD2 + "," + LD4 + "," + LUDIV + "," + ST6 + ","
      + EXIT6;
  private static final String BODY_REM_REV = L0 + "," + READ1TO2 + ","
      + READ0TO4 + "," + LD2 + "," + LD4 + "," + LUREM + "," + ST6 + ","
      + EXIT6;
  // Repeated formal: both operands read bank 0.
  private static final String BODY_DIV_DUP = L0 + "," + READ0TO2 + ","
      + READ0TO4 + "," + LD2 + "," + LD4 + "," + LUDIV + "," + ST6 + ","
      + EXIT6;

  private static final String BODY_LAND = L0 + "," + READ0TO2 + ","
      + LD2 + "," + LD2 + "," + LAND + "," + ST2 + "," + EXIT2;
  private static final String BODY_LSHL = L0 + "," + READ0TO2 + ","
      + LD2 + "," + LDC2 + "," + LSHL + "," + ST2 + "," + EXIT2;

  private static final String V15_TARGET = "{\"class_entry\":\"hs/main/Main.class\","
      + "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\","
      + "\"name\":\"wplus\",\"ns\":\"v\",\"unit\":\"main\"},"
      + "\"method\":{\"name\":\"b1\",\"owner\":\"hs/main/Main\"}}";
  private static final String V15_OWN_INFO =
      "{\"op\":\"get_own_info\",\"target\":" + V15_TARGET + "}";
  private static final String V15_TAIL_BODY = L0 + "," + READ1TO4 + ","
      + LD4 + ",{\"op\":\"ldc_long\",\"value\":\"2\"},"
      + "{\"op\":\"ladd\"},{\"op\":\"lstore\",\"slot\":4},"
      + A1 + "," + GET + "," + LDC0 + ","
      + "{\"op\":\"lload\",\"slot\":4}," + LASTORE + ","
      + A1 + ",{\"op\":\"aload\",\"slot\":0}," + V15_OWN_INFO + ","
      + "{\"op\":\"put_next\"}," + LDC0 + ",{\"op\":\"ireturn\"}";

  private static final String ADMISSION = "{\"doc_sha256\":\"" + D
      + "\",\"gate\":\"native-plan-v1\",\"source_sha256\":\"" + S
      + "\",\"worker\":" + WORKER + "}";
  private static final List<String> OLD_GATES = List.of("native-plan-v1",
      "native-plan-v1.1", "native-plan-v1.2", "native-plan-v1.3",
      "native-plan-v1.4", "native-plan-v1.5", "native-plan-v1.6",
      "native-plan-v1.7", "native-plan-v1.8", "native-plan-v1.9",
      "native-plan-v1.10", "native-plan-v1.11", "native-plan-v1.12");
  // Gates whose shape phases refuse the plain body before dataflow;
  // v1.5 rides the verified tail carrier, v1.11 asserts refusal only.
  private static final List<String> TYPED_GUARD_GATES = List.of(
      "native-plan-v1", "native-plan-v1.1", "native-plan-v1.2",
      "native-plan-v1.3", "native-plan-v1.4", "native-plan-v1.6",
      "native-plan-v1.7", "native-plan-v1.8", "native-plan-v1.9",
      "native-plan-v1.10", "native-plan-v1.12");

  private static String admission(String gate) {
    return ADMISSION.replace("native-plan-v1\"", gate + "\"");
  }

  /** A verified v1.5 carrier lets typed gate refusals reach later guards. */
  private static Plan.PlanData v15TailCarrier() {
    Plan.PlanData carrier = PlanDecode.decode(
        doc(V15_TAIL_BODY, SLOTS246, "native-plan-v1.5"));
    PlanVerify.verify(carrier);
    return carrier;
  }

  private static Plan.PlanData withV15QuotRem(
      Plan.PlanData carrier, String op, String gate) {
    List<Plan.Op> code = new ArrayList<>(carrier.code());
    // After L0, READ1TO4, and lload(4) the stack holds one long; one
    // more lload(4) leaves the two longs the quot/rem op consumes.
    code.add(7, new Plan.LoadOp("lload", 4));
    code.add(8, new Plan.SimpleOp(op));
    Plan.Admission admission = new Plan.Admission(carrier.admission().worker(),
        carrier.admission().docSha256(), carrier.admission().sourceSha256(), gate);
    return new Plan.PlanData(carrier.planSchema(), carrier.worker(), carrier.method(),
        carrier.sourceSha256(), carrier.docSha256(), carrier.profile(),
        carrier.descriptor(), carrier.reserved(), carrier.slots(), code, admission,
        carrier.limits());
  }

  private static String doc(String code, String slots, String gate) {
    return "{"
        + "\"admission\":" + admission(gate) + ","
        + "\"code\":[" + code + "],"
        + "\"descriptor\":\"(Lghcjvm/rts/Fiber;)I\","
        + "\"doc_sha256\":\"" + D + "\","
        + "\"limits\":" + LIMITS + ","
        + "\"method\":" + METHOD + ","
        + "\"plan_schema\":1,"
        + "\"profile\":\"mplan-blockInt-v1\","
        + "\"regions\":[],"
        + "\"reserved\":[" + RESERVED + "],"
        + "\"slots\":[" + slots + "],"
        + "\"source_meta\":{},"
        + "\"source_sha256\":\"" + S + "\","
        + "\"worker\":" + WORKER + "}";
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
      super(PlanWordQuotRemCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static final class Loaded {
    final byte[] bytes;
    final Method method;
    final Object self;

    Loaded(byte[] bytes, Method method, Object self) {
      this.bytes = bytes;
      this.method = method;
      this.self = self;
    }
  }

  /** Decodes, verifies, replays, and loads one quot/rem worker class. */
  private static Loaded load(String json) throws Exception {
    Plan.PlanData plan = PlanDecode.decode(json);
    PlanVerify.verify(plan);
    ClassDesc owner = ClassDesc.of("planquotrem.Echo");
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
    Class<?> cls = new BytesLoader().define(bytes);
    Object self = cls.getDeclaredConstructor().newInstance();
    Method target = cls.getDeclaredMethod("b0", Fiber.class);
    target.setAccessible(true);
    return new Loaded(bytes, target, self);
  }

  private static List<CodeElement> b0Code(byte[] bytes) {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals("b0")) {
        continue;
      }
      Optional<CodeModel> code = m.code();
      if (code.isPresent()) {
        return code.get().elementStream().toList();
      }
    }
    throw new AssertionError("generated class has no b0 code");
  }

  // Deliberately independent of Long.divideUnsigned: bitwise
  // restoring division over unsigned magnitudes.
  private static long expectedQuot(long dividend, long divisor) {
    long quotient = 0;
    long remainder = 0;
    for (int bit = 63; bit >= 0; bit--) {
      remainder = (remainder << 1) | ((dividend >>> bit) & 1L);
      if (Long.compareUnsigned(remainder, divisor) >= 0) {
        remainder -= divisor;
        quotient |= (1L << bit);
      }
    }
    return quotient;
  }

  // Deliberately independent of Long.remainderUnsigned: the leftover
  // of the same restoring division.
  private static long expectedRem(long dividend, long divisor) {
    long remainder = 0;
    for (int bit = 63; bit >= 0; bit--) {
      remainder = (remainder << 1) | ((dividend >>> bit) & 1L);
      if (Long.compareUnsigned(remainder, divisor) >= 0) {
        remainder -= divisor;
      }
    }
    return remainder;
  }

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) throws Exception {
    // Frozen gate literal: the v1.13 quot/rem seam rides its own gate.
    check("gate constant is native-plan-v1.13",
        Plan.GATE_V113.equals("native-plan-v1.13"));

    // Raw decode under v1.13: one bare ludiv / lurem op each in the
    // exact 22-op bank template.
    String goodDiv = doc(BODY_DIV, SLOTS246, Plan.GATE_V113);
    Plan.PlanData typedDiv = PlanDecode.decode(goodDiv);
    check("v1.13 raw decode carries one ludiv in 22 ops",
        typedDiv.code().stream()
            .filter(op -> op instanceof Plan.SimpleOp simple
                && "ludiv".equals(simple.op()))
            .count() == 1 && typedDiv.code().size() == 22);
    String goodRem = doc(BODY_REM, SLOTS246, Plan.GATE_V113);
    Plan.PlanData typedRem = PlanDecode.decode(goodRem);
    check("v1.13 raw decode carries one lurem in 22 ops",
        typedRem.code().stream()
            .filter(op -> op instanceof Plan.SimpleOp simple
                && "lurem".equals(simple.op()))
            .count() == 1 && typedRem.code().size() == 22);

    // Typed verify: pop-two-longs/push-one-long in the bank template.
    PlanVerify.verify(typedDiv);
    check("v1.13 ludiv body verifies", true);
    PlanVerify.verify(typedRem);
    check("v1.13 lurem body verifies", true);

    // Reversed and repeated banks decode and verify too: operand
    // order is carried by the bank indices, never guessed.
    PlanVerify.verify(PlanDecode.decode(
        doc(BODY_DIV_REV, SLOTS246, Plan.GATE_V113)));
    check("v1.13 reversed-bank ludiv body verifies", true);
    PlanVerify.verify(PlanDecode.decode(
        doc(BODY_REM_REV, SLOTS246, Plan.GATE_V113)));
    check("v1.13 reversed-bank lurem body verifies", true);
    PlanVerify.verify(PlanDecode.decode(
        doc(BODY_DIV_DUP, SLOTS246, Plan.GATE_V113)));
    check("v1.13 same-bank ludiv body verifies", true);

    // Extra wire keys refuse at decode: both ops are bare.
    expectDecodeRefused("ludiv extra key refuses",
        doc(BODY_DIV.replace(LUDIV, "{\"op\":\"ludiv\",\"x\":1}"),
            SLOTS246, Plan.GATE_V113));
    expectDecodeRefused("lurem extra key refuses",
        doc(BODY_REM.replace(LUREM, "{\"op\":\"lurem\",\"x\":1}"),
            SLOTS246, Plan.GATE_V113));

    // Every pre-v1.13 gate refuses both ops at decode (early
    // returns), as does an unknown future gate carrying them.
    for (String oldGate : OLD_GATES) {
      expectDecodeRefused("decode " + oldGate + " ludiv refuses",
          doc(BODY_DIV, SLOTS246, oldGate));
      expectDecodeRefused("decode " + oldGate + " lurem refuses",
          doc(BODY_REM, SLOTS246, oldGate));
    }
    expectDecodeRefused("future gate ludiv decode refuses",
        doc(BODY_DIV, SLOTS246, "native-plan-future"));
    expectDecodeRefused("future gate lurem decode refuses",
        doc(BODY_REM, SLOTS246, "native-plan-future"));

    // Typed verify independently refuses older gates carrying the new
    // ops for manually-built plans that bypass decode. The v1.5 row
    // uses a verified terminal-tail carrier because that gate checks
    // its shape before dataflow; each case must reach the quot/rem
    // gate guard. v1.11 asserts refusal only: its shape phase may
    // fire before dataflow.
    Plan.PlanData v15Carrier = v15TailCarrier();
    check("v1.5 tail carrier verifies", true);
    for (String op : List.of("ludiv", "lurem")) {
      Plan.PlanData src = "lurem".equals(op) ? typedRem : typedDiv;
      for (String oldGate : TYPED_GUARD_GATES) {
        boolean guardRefused = false;
        try {
          Plan.PlanData oldGatePlan = new Plan.PlanData(
              src.planSchema(), src.worker(),
              src.method(), src.sourceSha256(),
              src.docSha256(), src.profile(),
              src.descriptor(), src.reserved(),
              src.slots(), src.code(),
              new Plan.Admission(src.admission().worker(),
                  src.admission().docSha256(),
                  src.admission().sourceSha256(), oldGate),
              src.limits());
          PlanVerify.verify(oldGatePlan);
        } catch (PlanRefused expected) {
          guardRefused = expected.getMessage() != null
              && expected.getMessage().contains("`" + op + "`")
              && expected.getMessage().contains(Plan.GATE_V113);
        }
        check("typed " + oldGate + " " + op + " refuses", guardRefused);
      }
      boolean v15Refused = false;
      try {
        PlanVerify.verify(withV15QuotRem(v15Carrier, op, "native-plan-v1.5"));
      } catch (PlanRefused expected) {
        v15Refused = expected.getMessage() != null
            && expected.getMessage().contains("`" + op + "`")
            && expected.getMessage().contains(Plan.GATE_V113);
      }
      check("typed native-plan-v1.5 " + op + " refuses", v15Refused);
    }
    expectRefused("typed native-plan-v1.11 ludiv refuses",
        doc(BODY_DIV, SLOTS246, "native-plan-v1.11"));

    // Inherited WORD arithmetic/bit/shift vocabulary under exact
    // v1.13: land and lshl still verify, while conversion, FP, tail,
    // frame, and lreverse stay refused.
    PlanVerify.verify(PlanDecode.decode(
        doc(BODY_LAND, SLOTS2, Plan.GATE_V113)));
    check("v1.13 land body verifies", true);
    PlanVerify.verify(PlanDecode.decode(
        doc(BODY_LSHL, SLOTS2, Plan.GATE_V113)));
    check("v1.13 lshl body verifies", true);
    expectDecodeRefused("decode v1.13 l2i refuses",
        doc(BODY_DIV.replace(LUDIV, "{\"op\":\"l2i\"}"),
            SLOTS246, Plan.GATE_V113));
    expectDecodeRefused("decode v1.13 fadd refuses",
        doc(BODY_DIV.replace(LUDIV, "{\"op\":\"fadd\"}"),
            SLOTS246, Plan.GATE_V113));
    expectDecodeRefused("decode v1.13 ddiv refuses",
        doc(BODY_DIV.replace(LUDIV, "{\"op\":\"ddiv\"}"),
            SLOTS246, Plan.GATE_V113));
    expectDecodeRefused("decode v1.13 get_own_info refuses",
        doc(BODY_DIV.replace(LUDIV,
            "{\"op\":\"get_own_info\",\"target\":" + V15_TARGET + "}"),
            SLOTS246, Plan.GATE_V113));
    expectDecodeRefused("decode v1.13 lreverse refuses",
        doc(BODY_DIV.replace(LUDIV, LREVERSE),
            SLOTS246, Plan.GATE_V113));
    // Bypass-decode defense: a manually constructed typed v1.13 plan
    // carrying lreverse (index 13 is the ludiv op of the 22-op
    // template; dropping the second load keeps the stack and bank
    // template valid) must refuse at the typed gate guard, not merely
    // at raw decode.
    List<Plan.Op> lreverseCode = new ArrayList<>(typedDiv.code());
    lreverseCode.remove(13);
    lreverseCode.set(12, new Plan.SimpleOp("lreverse"));
    Plan.PlanData lreverseTyped = new Plan.PlanData(
        typedDiv.planSchema(), typedDiv.worker(), typedDiv.method(),
        typedDiv.sourceSha256(), typedDiv.docSha256(), typedDiv.profile(),
        typedDiv.descriptor(), typedDiv.reserved(), typedDiv.slots(),
        lreverseCode, typedDiv.admission(), typedDiv.limits());
    boolean lreverseGuardRefused = false;
    try {
      PlanVerify.verify(lreverseTyped);
    } catch (PlanRefused expected) {
      lreverseGuardRefused = expected.getMessage() != null
          && expected.getMessage().contains("`lreverse`")
          && expected.getMessage().contains(Plan.GATE_V112);
    }
    check("typed v1.13 lreverse refuses on its own gate",
        lreverseGuardRefused);

    // Stack discipline: each op pops exactly two longs.
    expectRefused("ludiv int operand refuses",
        doc(L0 + "," + READ0TO2 + "," + LD2 + "," + LDC1 + "," + LUDIV + ","
            + ST6 + "," + EXIT6, SLOTS246, Plan.GATE_V113));
    expectRefused("lurem ref operand refuses",
        doc(L0 + "," + READ0TO2 + "," + LD2 + "," + A1 + "," + LUREM + ","
            + ST6 + "," + EXIT6, SLOTS246, Plan.GATE_V113));
    expectRefused("ludiv stack underflow refuses",
        doc(L0 + "," + READ0TO2 + "," + LD2 + "," + LUDIV + ","
            + ST6 + "," + EXIT6, SLOTS246, Plan.GATE_V113));
    expectRefused("lurem single-long underflow refuses",
        doc(L0 + "," + READ0TO2 + "," + LD2 + "," + LUREM + ","
            + ST6 + "," + EXIT6, SLOTS246, Plan.GATE_V113));

    // Generated-class shape plus the exact fixed calls: replay each
    // verified plan once, then inspect the emitted b0 code model.
    Loaded divWorker = load(goodDiv);
    checkFixedCall(divWorker, "divideUnsigned");
    Loaded remWorker = load(goodRem);
    checkFixedCall(remWorker, "remainderUnsigned");

    // Independent restoring-division oracle over nonzero, high-bit,
    // max-word, one, and reversed-asymmetric pairs. The loop never
    // touches Long.divideUnsigned/Long.remainderUnsigned; a separate
    // cross-check pins the oracle against them.
    long[] dividends = {0L, 1L, 2L, 3L, 100L, 127L, 128L, 255L, 256L,
        65535L, 65536L, 4294967295L, 4294967296L, Long.MAX_VALUE,
        Long.MIN_VALUE, -1L, -2L, 0x0123456789ABCDEFL,
        0xFEDCBA9876543210L, 0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL};
    long[] divisors = {1L, 2L, 3L, 7L, 100L, 127L, 128L, 255L, 256L,
        1000L, 65535L, 65536L, 4294967295L, 4294967296L, Long.MAX_VALUE,
        Long.MIN_VALUE, -1L, -2L, 0x12345678L, 0xFEDCBA9876543210L};
    int oracleDisagreements = 0;
    for (long dividend : dividends) {
      for (long divisor : divisors) {
        if (expectedQuot(dividend, divisor) != Long.divideUnsigned(dividend, divisor)
            || expectedRem(dividend, divisor) != Long.remainderUnsigned(dividend, divisor)) {
          oracleDisagreements++;
        }
      }
    }
    check("restoring-division oracle agrees over "
        + (dividends.length * divisors.length) + " pairs",
        oracleDisagreements == 0);
    int bad = 0;
    String first = null;
    for (long dividend : dividends) {
      for (long divisor : divisors) {
        Fiber fiber = new Fiber(1L << 20, 1024, false);
        fiber.w[0] = dividend;
        fiber.w[1] = divisor;
        Object divRc = divWorker.method.invoke(divWorker.self, fiber);
        long wantQuot = expectedQuot(dividend, divisor);
        if (!Integer.valueOf(2).equals(divRc) || fiber.w[0] != wantQuot) {
          if (first == null) {
            first = "div dividend=" + dividend + " divisor=" + divisor
                + " want=" + wantQuot + " got=" + fiber.w[0];
          }
          bad++;
        }
        fiber.w[0] = dividend;
        fiber.w[1] = divisor;
        Object remRc = remWorker.method.invoke(remWorker.self, fiber);
        long wantRem = expectedRem(dividend, divisor);
        if (!Integer.valueOf(2).equals(remRc) || fiber.w[0] != wantRem) {
          if (first == null) {
            first = "rem dividend=" + dividend + " divisor=" + divisor
                + " want=" + wantRem + " got=" + fiber.w[0];
          }
          bad++;
        }
      }
    }
    if (first != null) {
      System.err.println("FIRST MISMATCH " + first);
    }
    check("replay matches oracle over "
        + (2 * dividends.length * divisors.length) + " runs", bad == 0);

    // Operand order is preserved, never guessed: the forward and
    // reversed-bank templates run with the SAME bank values, so an
    // asymmetric pair yields distinct results, each matching the
    // oracle in its own bank order. Reversing both the template and
    // the inputs would cancel the reversal and prove nothing.
    long big = 0xFEDCBA9876543210L;
    long small = 0x12345678L;
    Loaded divRevWorker = load(doc(BODY_DIV_REV, SLOTS246, Plan.GATE_V113));
    Loaded remRevWorker = load(doc(BODY_REM_REV, SLOTS246, Plan.GATE_V113));
    Fiber fwd = new Fiber(1L << 20, 1024, false);
    fwd.w[0] = big;
    fwd.w[1] = small;
    divWorker.method.invoke(divWorker.self, fwd);
    Fiber rev = new Fiber(1L << 20, 1024, false);
    rev.w[0] = big;
    rev.w[1] = small;
    divRevWorker.method.invoke(divRevWorker.self, rev);
    check("swapped banks divide in swapped order",
        fwd.w[0] == expectedQuot(big, small)
            && rev.w[0] == expectedQuot(small, big)
            && fwd.w[0] != rev.w[0]);
    Fiber fwdR = new Fiber(1L << 20, 1024, false);
    fwdR.w[0] = big;
    fwdR.w[1] = small;
    remWorker.method.invoke(remWorker.self, fwdR);
    Fiber revR = new Fiber(1L << 20, 1024, false);
    revR.w[0] = big;
    revR.w[1] = small;
    remRevWorker.method.invoke(remRevWorker.self, revR);
    check("swapped banks remainder in swapped order",
        fwdR.w[0] == expectedRem(big, small)
            && revR.w[0] == expectedRem(small, big)
            && fwdR.w[0] != revR.w[0]);

    // Repeated formal: both operands read bank 0, so any nonzero
    // word divided by itself is exactly one.
    Loaded divDupWorker = load(doc(BODY_DIV_DUP, SLOTS246, Plan.GATE_V113));
    Fiber dup = new Fiber(1L << 20, 1024, false);
    dup.w[0] = 0x123456789ABCDEFL;
    dup.w[1] = 0x0BADCAFEDEADBEEL;
    Object dupRc = divDupWorker.method.invoke(divDupWorker.self, dup);
    check("same-bank division yields exactly one",
        Integer.valueOf(2).equals(dupRc) && dup.w[0] == 1L);

    // Replay of a refused plan fails too.
    boolean replayRefused = false;
    try {
      Plan.PlanData badPlan = PlanDecode.decode(
          doc(L0 + "," + READ0TO2 + "," + LD2 + "," + LDC1 + "," + LUDIV + ","
              + ST6 + "," + EXIT6, SLOTS246, Plan.GATE_V113));
      ClassDesc badOwner = ClassDesc.of("planquotrem.Bad");
      MethodTypeDesc badMt = MethodTypeDesc.of(ConstantDescs.CD_int,
          ClassDesc.of("ghcjvm.rts.Fiber"));
      ClassFile.of().build(badOwner, clb -> clb.withMethodBody("b0", badMt,
          ClassFile.ACC_PRIVATE, cb -> PlanReplay.replay(cb, badPlan)));
    } catch (PlanRefused expected) {
      replayRefused = true;
    }
    check("replay of refused plan refuses", replayRefused);

    if (failures > 0) {
      System.err.println("PLAN WORD QUOTREM CHECKS FAILED: " + failures
          + " of " + checks);
      System.exit(1);
    }
    System.out.println("ALL PLAN WORD QUOTREM CHECKS PASSED");
  }

  private static void checkFixedCall(Loaded worker, String name) {
    MethodModel parsed = ClassFile.of().parse(worker.bytes)
        .methods().stream().filter(mm -> mm.methodName().stringValue().equals("b0"))
        .findFirst().orElseThrow();
    check("replay keeps b0 descriptor for " + name,
        parsed.methodTypeSymbol().descriptorString()
            .equals("(Lghcjvm/rts/Fiber;)I"));
    List<CodeElement> elements = b0Code(worker.bytes);
    List<InvokeInstruction> invokes = new ArrayList<>();
    List<FieldInstruction> fields = new ArrayList<>();
    for (CodeElement element : elements) {
      if (element instanceof InvokeInstruction invoke) {
        invokes.add(invoke);
      } else if (element instanceof FieldInstruction field) {
        fields.add(field);
      }
    }
    check("replay emits exactly one call for " + name, invokes.size() == 1);
    InvokeInstruction only = invokes.size() == 1 ? invokes.get(0) : null;
    check("fixed call is invokestatic java/lang/Long." + name + "(JJ)J",
        only != null && only.opcode() == Opcode.INVOKESTATIC
            && only.owner().asSymbol().equals(ClassDesc.of("java.lang.Long"))
            && only.name().stringValue().equals(name)
            && only.typeSymbol().descriptorString().equals("(JJ)J"));
    check("no caller fields for " + name + ": the three bank getfields",
        fields.size() == 3 && fields.stream().allMatch(field ->
            field.opcode() == Opcode.GETFIELD
                && field.owner().asSymbol().equals(ClassDesc.of("ghcjvm.rts.Fiber"))
                && field.name().stringValue().equals("w")
                && field.typeSymbol().descriptorString().equals("[J")));
  }
}
