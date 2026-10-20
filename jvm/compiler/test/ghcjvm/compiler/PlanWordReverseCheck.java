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
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.SplittableRandom;

/**
 * Checks for the plan v1.12 reversal seam (Goal29): the Haskell
 * {@code OLReverse} op ({@code {"op":"lreverse"}}) under gate
 * {@code native-plan-v1.12} ({@link Plan#GATE_V112}).
 *
 * <p>Positive legs raw-decode {@code lreverse} under v1.12, typed-verify
 * the pop-one-{@code long}/push-one-{@code long} transition, replay the
 * single fixed {@code invokestatic java/lang/Long.reverse(J)J} call
 * (exactly one call per plan, no caller fields), and execute the
 * generated class ({@code private b0(Fiber)I}) against a live {@link
 * Fiber}: the word in {@code w[1]} reverses into {@code w[0]}, exit
 * status {@code 2}. Execution verdicts come from an independent
 * bit-scan oracle over full-64 inputs plus high-poisoned 32-bit
 * values. Negative legs refuse every pre-v1.12 gate at decode and at
 * typed verify, wrong stack types, stack underflow, and extra wire
 * keys, while the 64/65-op boundary stays enforced. Inherited
 * WORD bit/shift legs discriminate too: land/lushr decode and verify
 * under exact v1.12, older gates keep their own bit/shift sets, and
 * gates outside each set refuse at decode and at typed verify.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * -cp <rts-classes> jvm/compiler/src/ghcjvm/compiler/plan/*.java
 * jvm/compiler/test/ghcjvm/compiler/PlanWordReverseCheck.java
 * && java -cp <classes>:<rts-classes> ghcjvm.compiler.PlanWordReverseCheck}.
 */
public final class PlanWordReverseCheck {
  private PlanWordReverseCheck() {}

  private static int checks;
  private static int failures;

  private static final String D =
      "dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd";
  private static final String S =
      "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee";

  private static final String WORKER =
      "{\"module\":\"Main\",\"name\":\"wreverse\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String METHOD = "{\"name\":\"b0\",\"owner\":\"hs/main/Main\"}";
  private static final String LIMITS =
      "{\"max_instructions\":64,\"max_labels\":16,\"max_slots\":16}";
  private static final String RESERVED = "{\"cat\":1,\"role\":\"receiver\","
      + "\"slot\":0,\"type\":\"ref\"},{\"cat\":1,\"role\":\"fiber\","
      + "\"slot\":1,\"type\":\"ref\"}";
  private static final String SLOTS1 = "{\"cat\":2,\"start\":2,\"type\":\"long\"}";
  private static final String SLOTS6 = SLOTS1
      + ",{\"cat\":2,\"start\":6,\"type\":\"long\"}";
  private static final String SLOTS3 = SLOTS1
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

  private static final String LREVERSE = "{\"op\":\"lreverse\"}";
  private static final String LAND = "{\"op\":\"land\"}";
  private static final String LUSHR = "{\"op\":\"lushr\"}";

  private static final String V15_TARGET = "{\"class_entry\":\"hs/main/Main.class\","
      + "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\","
      + "\"name\":\"wplus\",\"ns\":\"v\",\"unit\":\"main\"},"
      + "\"method\":{\"name\":\"b1\",\"owner\":\"hs/main/Main\"}}";
  private static final String V15_OWN_INFO =
      "{\"op\":\"get_own_info\",\"target\":" + V15_TARGET + "}";
  private static final String V15_TAIL_BODY = L0 + "," + READ1 + ","
      + LD2 + ",{\"op\":\"ldc_long\",\"value\":\"2\"},"
      + "{\"op\":\"ladd\"},{\"op\":\"lstore\",\"slot\":4},"
      + A1 + "," + GET + "," + LDC0 + ","
      + "{\"op\":\"lload\",\"slot\":4}," + LASTORE + ","
      + A1 + ",{\"op\":\"aload\",\"slot\":0}," + V15_OWN_INFO + ","
      + "{\"op\":\"put_next\"}," + LDC0 + ",{\"op\":\"ireturn\"}";

  private static final String BODY = L0 + "," + READ1 + ","
      + LD2 + "," + LREVERSE + "," + ST2 + "," + EXIT;

  private static final String BODY_LAND = L0 + "," + READ1 + ","
      + LD2 + "," + LD2 + "," + LAND + "," + ST2 + "," + EXIT;
  private static final String BODY_LUSHR = L0 + "," + READ1 + ","
      + LD2 + "," + LDC2 + "," + LUSHR + "," + ST2 + "," + EXIT;

  private static final String ADMISSION = "{\"doc_sha256\":\"" + D
      + "\",\"gate\":\"native-plan-v1\",\"source_sha256\":\"" + S
      + "\",\"worker\":" + WORKER + "}";
  private static final List<String> OLD_GATES = List.of("native-plan-v1",
      "native-plan-v1.1", "native-plan-v1.2", "native-plan-v1.3",
      "native-plan-v1.4", "native-plan-v1.5", "native-plan-v1.6",
      "native-plan-v1.7", "native-plan-v1.8", "native-plan-v1.9",
      "native-plan-v1.10");

  private static String admission(String gate) {
    return ADMISSION.replace("native-plan-v1\"", gate + "\"");
  }

  /** A verified v1.5 carrier lets typed gate refusals reach later guards. */
  private static Plan.PlanData v15TailCarrier() {
    Plan.PlanData carrier = PlanDecode.decode(
        doc(V15_TAIL_BODY, SLOTS3, "native-plan-v1.5"));
    PlanVerify.verify(carrier);
    return carrier;
  }

  private static Plan.PlanData withV15Reverse(Plan.PlanData carrier, String gate) {
    List<Plan.Op> code = new ArrayList<>(carrier.code());
    // After L0, READ1, and lload(2), leaving a long for lreverse to consume.
    code.add(7, new Plan.SimpleOp("lreverse"));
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

  private static void expectRefusedMsg(String name, String json, String fragment) {
    boolean ok = false;
    try {
      PlanVerify.verify(PlanDecode.decode(json));
    } catch (PlanRefused expected) {
      ok = expected.getMessage() != null
          && expected.getMessage().contains(fragment);
    }
    check(name, ok);
  }

  private static final class BytesLoader extends ClassLoader {
    BytesLoader() {
      super(PlanWordReverseCheck.class.getClassLoader());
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

  /** Decodes, verifies, replays, and loads one reverse worker class. */
  private static Loaded load(String json) throws Exception {
    Plan.PlanData plan = PlanDecode.decode(json);
    PlanVerify.verify(plan);
    ClassDesc owner = ClassDesc.of("planreverse.Echo");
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

  // Deliberately independent of the Long.reverse call used by replay.
  private static long expectedReverse(long input) {
    long result = 0;
    for (int bit = 0; bit < 64; bit++) {
      result = (result << 1) | ((input >>> bit) & 1L);
    }
    return result;
  }

  private static long bigReverse(long input) {
    BigInteger value = BigInteger.valueOf(input);
    BigInteger reversed = BigInteger.ZERO;
    for (int bit = 0; bit < 64; bit++) {
      if (value.testBit(bit)) {
        reversed = reversed.setBit(63 - bit);
      }
    }
    return reversed.longValue();
  }

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) throws Exception {
    // Frozen gate literal: the v1.12 reversal seam rides its own gate.
    check("gate constant is native-plan-v1.12",
        Plan.GATE_V112.equals("native-plan-v1.12"));

    // Raw decode under v1.12: one bare lreverse op in a 16-op body.
    String good = doc(BODY, SLOTS1, Plan.GATE_V112);
    Plan.PlanData typed = PlanDecode.decode(good);
    long reverses = typed.code().stream()
        .filter(op -> op instanceof Plan.SimpleOp simple
            && "lreverse".equals(simple.op()))
        .count();
    check("v1.12 raw decode carries one lreverse",
        reverses == 1 && typed.code().size() == 16);

    // Typed verify: pop-one-long/push-one-long in the bank template.
    PlanVerify.verify(typed);
    check("v1.12 reverse body verifies", true);

    // Extra wire keys refuse at decode: lreverse is a bare op.
    expectDecodeRefused("lreverse extra key refuses",
        doc(BODY.replace(LREVERSE, "{\"op\":\"lreverse\",\"x\":1}"),
            SLOTS1, Plan.GATE_V112));

    // Every pre-v1.12 gate refuses lreverse at decode (early returns),
    // as does an unknown future gate carrying it.
    for (String oldGate : OLD_GATES) {
      expectDecodeRefused("decode " + oldGate + " lreverse refuses",
          doc(BODY, SLOTS1, oldGate));
    }
    expectDecodeRefused("future gate lreverse decode refuses",
        doc(BODY, SLOTS1, "native-plan-future"));

    // Typed verify independently refuses older gates carrying lreverse
    // for manually-built plans that bypass decode. The v1.5 row uses a
    // verified terminal-tail carrier because that gate checks its shape
    // before dataflow; each case must reach the lreverse gate guard.
    Plan.PlanData v15Carrier = v15TailCarrier();
    check("v1.5 tail carrier verifies", true);
    for (String oldGate : OLD_GATES) {
      boolean guardRefused = false;
      try {
        Plan.PlanData oldGatePlan = oldGate.equals("native-plan-v1.5")
            ? withV15Reverse(v15Carrier, oldGate)
            : new Plan.PlanData(
                typed.planSchema(), typed.worker(),
                typed.method(), typed.sourceSha256(),
                typed.docSha256(), typed.profile(),
                typed.descriptor(), typed.reserved(),
                typed.slots(), typed.code(),
                new Plan.Admission(typed.admission().worker(),
                    typed.admission().docSha256(),
                    typed.admission().sourceSha256(), oldGate),
                typed.limits());
        PlanVerify.verify(oldGatePlan);
      } catch (PlanRefused expected) {
        guardRefused = expected.getMessage() != null
            && expected.getMessage().contains("`lreverse`")
            && expected.getMessage().contains(Plan.GATE_V112);
      }
      check("typed " + oldGate + " lreverse refuses", guardRefused);
    }

    // Inherited WORD bit/shift vocabulary under exact v1.12: raw
    // decode carries one land / one lushr in a 17-op body, and both
    // typed-verify (pop-two-longs / long-plus-count transitions).
    Plan.PlanData landTyped =
        PlanDecode.decode(doc(BODY_LAND, SLOTS1, Plan.GATE_V112));
    check("v1.12 raw decode carries one land",
        landTyped.code().stream()
            .filter(op -> op instanceof Plan.SimpleOp simple
                && "land".equals(simple.op()))
            .count() == 1 && landTyped.code().size() == 17);
    PlanVerify.verify(landTyped);
    check("v1.12 land body verifies", true);
    Plan.PlanData lushrTyped =
        PlanDecode.decode(doc(BODY_LUSHR, SLOTS1, Plan.GATE_V112));
    check("v1.12 raw decode carries one lushr",
        lushrTyped.code().stream()
            .filter(op -> op instanceof Plan.SimpleOp simple
                && "lushr".equals(simple.op()))
            .count() == 1 && lushrTyped.code().size() == 17);
    PlanVerify.verify(lushrTyped);
    check("v1.12 lushr body verifies", true);

    // Older gates keep their existing inherited-op behavior: v1.1
    // still admits its own bitwise set and v1.2 still admits its own
    // shift set (both decode and typed-verify unchanged), while gates
    // outside each set still refuse at decode.
    PlanVerify.verify(
        PlanDecode.decode(doc(BODY_LAND, SLOTS1, Plan.GATE_V11)));
    check("v1.1 land body still verifies", true);
    PlanVerify.verify(
        PlanDecode.decode(doc(BODY_LUSHR, SLOTS1, Plan.GATE_V12)));
    check("v1.2 lushr body still verifies", true);
    expectDecodeRefused("decode native-plan-v1 land refuses",
        doc(BODY_LAND, SLOTS1, Plan.GATE));
    expectDecodeRefused("decode native-plan-v1.1 lushr refuses",
        doc(BODY_LUSHR, SLOTS1, Plan.GATE_V11));

    // Typed verify independently refuses inherited ops on gates
    // outside their set for manually-built plans that bypass decode.
    boolean landGuardRefused = false;
    try {
      PlanVerify.verify(new Plan.PlanData(
          landTyped.planSchema(), landTyped.worker(),
          landTyped.method(), landTyped.sourceSha256(),
          landTyped.docSha256(), landTyped.profile(),
          landTyped.descriptor(), landTyped.reserved(),
          landTyped.slots(), landTyped.code(),
          new Plan.Admission(landTyped.admission().worker(),
              landTyped.admission().docSha256(),
              landTyped.admission().sourceSha256(), Plan.GATE),
          landTyped.limits()));
    } catch (PlanRefused expected) {
      landGuardRefused = expected.getMessage() != null
          && expected.getMessage().contains("bitwise op requires gate");
    }
    check("typed native-plan-v1 land refuses", landGuardRefused);
    boolean lushrGuardRefused = false;
    try {
      PlanVerify.verify(new Plan.PlanData(
          lushrTyped.planSchema(), lushrTyped.worker(),
          lushrTyped.method(), lushrTyped.sourceSha256(),
          lushrTyped.docSha256(), lushrTyped.profile(),
          lushrTyped.descriptor(), lushrTyped.reserved(),
          lushrTyped.slots(), lushrTyped.code(),
          new Plan.Admission(lushrTyped.admission().worker(),
              lushrTyped.admission().docSha256(),
              lushrTyped.admission().sourceSha256(), Plan.GATE_V11),
          lushrTyped.limits()));
    } catch (PlanRefused expected) {
      lushrGuardRefused = expected.getMessage() != null
          && expected.getMessage().contains("shift op requires gate");
    }
    check("typed native-plan-v1.1 lushr refuses", lushrGuardRefused);

    // Stack discipline: lreverse pops exactly one long.
    expectRefused("lreverse int operand refuses",
        doc(L0 + "," + READ1 + "," + LDC1 + "," + LREVERSE + "," + ST2 + ","
            + EXIT, SLOTS1, Plan.GATE_V112));
    expectRefused("lreverse ref operand refuses",
        doc(L0 + "," + READ1 + "," + A1 + "," + LREVERSE + "," + ST2 + ","
            + EXIT, SLOTS1, Plan.GATE_V112));
    expectRefused("lreverse stack underflow refuses",
        doc(L0 + "," + READ1 + "," + LREVERSE + "," + ST2 + "," + EXIT,
            SLOTS1, Plan.GATE_V112));

    // Generated-class shape plus the exact fixed call: replay the
    // verified plan once, then inspect the emitted b0 code model.
    Loaded worker = load(good);
    MethodModel parsed = ClassFile.of().parse(worker.bytes)
        .methods().stream().filter(mm -> mm.methodName().stringValue().equals("b0"))
        .findFirst().orElseThrow();
    check("replay keeps b0 descriptor",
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
    check("replay emits exactly one call", invokes.size() == 1);
    InvokeInstruction only = invokes.size() == 1 ? invokes.get(0) : null;
    check("fixed call is invokestatic java/lang/Long.reverse(J)J",
        only != null && only.opcode() == Opcode.INVOKESTATIC
            && only.owner().asSymbol().equals(ClassDesc.of("java.lang.Long"))
            && only.name().stringValue().equals("reverse")
            && only.typeSymbol().descriptorString().equals("(J)J"));
    check("no caller fields: only the two bank getfields",
        fields.size() == 2 && fields.stream().allMatch(field ->
            field.opcode() == Opcode.GETFIELD
                && field.owner().asSymbol().equals(ClassDesc.of("ghcjvm.rts.Fiber"))
                && field.name().stringValue().equals("w")
                && field.typeSymbol().descriptorString().equals("[J")));

    // Independent bit-scan oracle: full-64 inputs plus high-poisoned
    // 32-bit values. The loop never touches Long.reverse; a separate
    // cross-check pins the oracle against Long.reverse and BigInteger.
    List<Long> corpus = new ArrayList<>(List.of(0L, 1L, 2L, 3L, 127L, 128L,
        255L, 256L, 32767L, 32768L, 65535L, 65536L, 2147483647L,
        2147483648L, 4294967295L, 4294967296L, Long.MAX_VALUE,
        Long.MIN_VALUE, -1L, -2L, -256L, -65536L, 0x0123456789ABCDEFL,
        0xFEDCBA9876543210L, 0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL));
    for (int bit = 0; bit < 64; bit++) {
      corpus.add(1L << bit);
      corpus.add(~(1L << bit));
    }
    SplittableRandom random = new SplittableRandom(0x525652533231324CL);
    for (int n = 0; n < 64; n++) {
      corpus.add(random.nextLong());
    }
    long[] lows = {0L, 1L, 0x80000000L, 0xFFFFFFFFL, 0x12345678L, 0xDEADBEEFL};
    long[] highs = {0L, 1L, 0x80000000L, 0xFFFFFFFFL, 0xA5A5A5A5L, 0xDEADBEEFL};
    for (long low : lows) {
      for (long high : highs) {
        corpus.add((high << 32) | low);
      }
    }
    int oracleDisagreements = 0;
    for (long input : corpus) {
      if (expectedReverse(input) != Long.reverse(input)
          || expectedReverse(input) != bigReverse(input)) {
        oracleDisagreements++;
      }
    }
    check("bit-scan oracle agrees over " + corpus.size() + " inputs",
        oracleDisagreements == 0);
    int bad = 0;
    String first = null;
    for (long input : corpus) {
      Fiber fiber = new Fiber(1L << 20, 1024, false);
      fiber.w[1] = input;
      Object rc = worker.method.invoke(worker.self, fiber);
      long want = expectedReverse(input);
      if (!Integer.valueOf(2).equals(rc) || fiber.w[0] != want) {
        if (first == null) {
          first = "input=" + input + " want=" + want + " got=" + fiber.w[0];
        }
        bad++;
      }
    }
    if (first != null) {
      System.err.println("FIRST MISMATCH " + first);
    }
    check("replay matches oracle over " + corpus.size() + " inputs", bad == 0);

    // Full-width pin: the high word participates, so a high-poisoned
    // zero low word reverses into the low word instead of staying zero
    // the way a narrowed 32-bit reversal would.
    Fiber wide = new Fiber(1L << 20, 1024, false);
    wide.w[1] = 0x0000000100000000L;
    Object wideRc = worker.method.invoke(worker.self, wide);
    check("high-bit poison reverses full-width into 0x80000000",
        Integer.valueOf(2).equals(wideRc) && wide.w[0] == 0x80000000L
            && wide.w[0] != (Integer.reverse(0) & 0xFFFFFFFFL));

    // 64/65-op boundary: stack-neutral ldc_long/lstore pads carry the
    // 16-op body to exactly 64 (verifies and still runs). The 65-op
    // body inserts lreverse on a zero-valued pad before its store, so
    // it remains well formed and differs only by the instruction cap.
    String prefix = L0 + "," + READ1 + "," + LD2 + ","
        + LREVERSE + "," + ST2;
    StringBuilder padded = new StringBuilder(prefix);
    for (int n = 0; n < 24; n++) {
      padded.append(",{\"op\":\"ldc_long\",\"value\":\"0\"},"
          + "{\"op\":\"lstore\",\"slot\":6}");
    }
    padded.append(",").append(EXIT);
    String body64 = padded.toString();
    String doc64 = doc(body64, SLOTS6, Plan.GATE_V112);
    Plan.PlanData plan64 = PlanDecode.decode(doc64);
    check("64-op reverse body decodes at the boundary",
        plan64.code().size() == 64);
    PlanVerify.verify(plan64);
    check("64-op reverse body verifies", true);
    Loaded worker64 = load(doc64);
    Fiber edge = new Fiber(1L << 20, 1024, false);
    edge.w[1] = 0x0123456789ABCDEFL;
    Object edgeRc = worker64.method.invoke(worker64.self, edge);
    check("64-op reverse body runs",
        Integer.valueOf(2).equals(edgeRc)
            && edge.w[0] == expectedReverse(0x0123456789ABCDEFL));
    StringBuilder body65Builder = new StringBuilder(prefix);
    for (int n = 0; n < 24; n++) {
      body65Builder.append(",{\"op\":\"ldc_long\",\"value\":\"0\"}");
      if (n == 0) {
        body65Builder.append(",").append(LREVERSE);
      }
      body65Builder.append(",{\"op\":\"lstore\",\"slot\":6}");
    }
    body65Builder.append(",").append(EXIT);
    String body65 = body65Builder.toString();
    Plan.PlanData plan65 = PlanDecode.decode(
        doc(body65, SLOTS6, Plan.GATE_V112));
    check("65-op reverse body decodes beyond the boundary",
        plan65.code().size() == 65);
    expectRefusedMsg("65-op reverse body refuses only on the limit",
        doc(body65, SLOTS6, Plan.GATE_V112), "instruction count exceeds");

    // Replay of a refused plan fails too.
    boolean replayRefused = false;
    try {
      Plan.PlanData badPlan = PlanDecode.decode(
          doc(L0 + "," + READ1 + "," + LDC1 + "," + LREVERSE + "," + ST2 + ","
              + EXIT, SLOTS1, Plan.GATE_V112));
      ClassDesc badOwner = ClassDesc.of("planreverse.Bad");
      MethodTypeDesc badMt = MethodTypeDesc.of(ConstantDescs.CD_int,
          ClassDesc.of("ghcjvm.rts.Fiber"));
      ClassFile.of().build(badOwner, clb -> clb.withMethodBody("b0", badMt,
          ClassFile.ACC_PRIVATE, cb -> PlanReplay.replay(cb, badPlan)));
    } catch (PlanRefused expected) {
      replayRefused = true;
    }
    check("replay of refused plan refuses", replayRefused);

    if (failures > 0) {
      System.err.println("PLAN WORD REVERSE CHECKS FAILED: " + failures
          + " of " + checks);
      System.exit(1);
    }
    System.out.println("ALL PLAN WORD REVERSE CHECKS PASSED");
  }
}
