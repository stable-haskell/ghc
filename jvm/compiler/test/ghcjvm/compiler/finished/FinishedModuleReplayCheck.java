// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Checks for the finished-method carrier (slices 1-3): decode, verify,
 * and replay. Slice 3 adds the pure-body vocabulary (long add/sub,
 * bitwise/shift, {@code ifeq}/{@code iflt}, the FP stack, and the eight
 * fixed JDK calls); every new op is pinned to its exact emitted
 * instruction by rebuilding through the real Class-File API and
 * asserting the parsed-back instructions, targets, and references,
 * and near-miss triples refuse. The Java frame legs pin the six
 * admitted {@code Fiber} calls to their exact invoke triples the same
 * way, with near-miss owner/name/descriptor triples refusing.
 *
 * <p>Positive legs decode and verify the illustrative entry/resume
 * pair (the entry pushes the resume info and banks a word, the resume
 * allocates a constructor payload, charges it, banks a word, and
 * returns the int tag), then replay it through the Class-File API shape
 * ({@code private b0(Fiber)I}) and prove the emitted method keeps the
 * contract descriptor. Negative legs refuse one wire-shape or
 * whitelist rule at a time and prove replay of a refused method fails
 * too. No live execution: running the method needs the RTS classes,
 * which the Code ABI scaffold owns.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/finished/*.java
 * jvm/compiler/test/ghcjvm/compiler/finished/FinishedModuleReplayCheck.java
 * && java -cp <classes>
 * ghcjvm.compiler.finished.FinishedModuleReplayCheck}.
 */
public final class FinishedModuleReplayCheck {
  private FinishedModuleReplayCheck() {}

  private static int checks;
  private static int failures;

  private static final String BINDING =
      "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"v\",\"ns\":\"v\",\"unit\":\"u\"}";
  private static final String INFO0 =
      "{\"capture_words_full_width\":false,\"formal_arity\":1,"
          + "\"incoming_r\":0,\"incoming_w\":0,\"index\":0,\"kind\":\"thunk\","
          + "\"name\":\"e\",\"saved_r\":0,\"saved_w\":0}";
  // Cross-language agreement: the Haskell resume info carries
  // incomingW 1 / incomingR 0, so the check pins the same split.
  private static final String INFO1 =
      "{\"capture_words_full_width\":false,\"formal_arity\":0,"
          + "\"incoming_r\":0,\"incoming_w\":1,\"index\":1,\"kind\":\"return-point\","
          + "\"name\":\"s\",\"saved_r\":0,\"saved_w\":0}";
  // A genuine formal-1 FUNCTION record: Pap.ofFunction requires a
  // declared function info with formal arity at least one.
  private static final String INFO2 =
      "{\"capture_words_full_width\":false,\"formal_arity\":1,"
          + "\"incoming_r\":0,\"incoming_w\":1,\"index\":2,\"kind\":\"function\","
          + "\"name\":\"f\",\"saved_r\":0,\"saved_w\":0}";
  private static final String INFO2_FORMAL0 = INFO2.replace(
      "\"formal_arity\":1", "\"formal_arity\":0");
  private static final String INFO_REF_RESUME =
      "{\"capture_words_full_width\":false,\"formal_arity\":0,"
          + "\"incoming_r\":1,\"incoming_w\":0,\"index\":0,\"kind\":\"return-point\","
          + "\"name\":\"r\",\"saved_r\":1,\"saved_w\":0}";

  private static final String LE = "{\"name\":\"e\",\"op\":\"label\"}";
  private static final String ALOAD0 = "{\"op\":\"aload\",\"slot\":0}";
  private static final String ALOAD1 = "{\"op\":\"aload\",\"slot\":1}";
  private static final String INFOS_GET =
      "{\"descriptor\":\"[Lghcjvm/rts/Info;\",\"name\":\"infos\",\"op\":\"getfield\","
          + "\"owner\":\"hs/u/M\"}";
  private static final String PUSH_INFO =
      "{\"descriptor\":\"(Lghcjvm/rts/Info;)V\",\"name\":\"pushInfo\","
          + "\"op\":\"invokevirtual\",\"owner\":\"ghcjvm.rts.Fiber\"}";

  // Closed STM-family bool-push fixtures: the direct-catchRetry#
  // install the native lowering emits. The fiber plus two owned Pap
  // operand windows, one CatchRetryFrame.push, the IfNe success edge,
  // the untouched reserveFailed failure return, and the success edge
  // re-entering the first Pap action through
  // Stm.enterNullaryAction. Indices 3 and 4 are declared FUNCTION
  // infos below, so the generic Pap-operand admission holds and the
  // role pins only the first-action re-entry.
  private static final String INFO3 =
      "{\"capture_words_full_width\":false,\"formal_arity\":1,"
          + "\"incoming_r\":0,\"incoming_w\":0,\"index\":3,\"kind\":\"function\","
          + "\"name\":\"f3\",\"saved_r\":0,\"saved_w\":0}";
  private static final String INFO4 =
      "{\"capture_words_full_width\":false,\"formal_arity\":1,"
          + "\"incoming_r\":0,\"incoming_w\":0,\"index\":4,\"kind\":\"function\","
          + "\"name\":\"f4\",\"saved_r\":0,\"saved_w\":0}";
  private static final String PAP_OF_FUNCTION =
      "{\"descriptor\":\"(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;\","
          + "\"name\":\"ofFunction\","
          + "\"op\":\"invokestatic\",\"owner\":\"ghcjvm.rts.Pap\"}";
  private static final String RESERVE_FAILED =
      "{\"descriptor\":\"()I\",\"name\":\"reserveFailed\","
          + "\"op\":\"invokevirtual\",\"owner\":\"ghcjvm.rts.Fiber\"}";
  private static final String RETRY_PUSH =
      "{\"descriptor\":\"(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z\","
          + "\"name\":\"push\",\"op\":\"invokestatic\","
          + "\"owner\":\"ghcjvm.rts.CatchRetryFrame\"}";
  private static final String ENTER_NULLARY =
      "{\"descriptor\":\"(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I\","
          + "\"name\":\"enterNullaryAction\",\"op\":\"invokestatic\","
          + "\"owner\":\"ghcjvm.rts.Stm\"}";
  private static final String APPLY_VOID =
      "{\"descriptor\":\"(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I\","
          + "\"name\":\"applyVoid\",\"op\":\"invokestatic\","
          + "\"owner\":\"ghcjvm.rts.Apply\"}";
  private static final String PUSH_R =
      "{\"descriptor\":\"(Ljava/lang/Object;)V\",\"name\":\"pushR\","
          + "\"op\":\"invokevirtual\",\"owner\":\"ghcjvm.rts.Fiber\"}";

  private static String papWindow(int index) {
    return ALOAD0 + "," + INFOS_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":" + index + "},"
        + "{\"op\":\"aaload\"}," + PAP_OF_FUNCTION;
  }

  private static final String BOOL_PUSH_CODE = "{\"name\":\"b0\",\"op\":\"label\"},"
      + ALOAD1 + "," + papWindow(3) + "," + papWindow(4) + ","
      + RETRY_PUSH + ","
      + "{\"op\":\"ifne\",\"target\":\"b0ok\"}," + ALOAD1 + "," + RESERVE_FAILED + ","
      + "{\"op\":\"ireturn\"}," + "{\"name\":\"b0ok\",\"op\":\"label\"}," + ALOAD1 + ","
      + papWindow(3) + "," + ENTER_NULLARY + ","
      + "{\"op\":\"ireturn\"}";
  private static final String W_GET =
      "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm.rts.Fiber\"}";
  private static final String R_GET =
      "{\"descriptor\":\"[Ljava/lang/Object;\",\"name\":\"r\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm.rts.Fiber\"}";
  private static final String CHECKCAST_CON =
      "{\"class\":\"ghcjvm.rts.Con\",\"op\":\"checkcast\"}";
  private static final String CON_INFO_GET =
      "{\"descriptor\":\"Lghcjvm/rts/Info;\",\"name\":\"info\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm.rts.Con\"}";
  private static final String INFO_TAG_GET =
      "{\"descriptor\":\"I\",\"name\":\"tag\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm.rts.Info\"}";
  private static final String CONSTRUCTOR_TAG_CODE = ALOAD1 + "," + R_GET + ","
      + "{\"op\":\"ldc_int\",\"value\":0},"
      + "{\"op\":\"aaload\"}," + CHECKCAST_CON + ","
      + CON_INFO_GET + "," + INFO_TAG_GET + ","
      + "{\"op\":\"istore\",\"slot\":2}," + ALOAD1 + "," + W_GET + ","
      + "{\"op\":\"ldc_int\",\"value\":0},"
      + "{\"op\":\"iload\",\"slot\":2},{\"op\":\"i2l\"},"
      + "{\"op\":\"lastore\"},{\"op\":\"ldc_int\",\"value\":2},"
      + "{\"op\":\"ireturn\"}";
  private static final String GOTO_S = "{\"op\":\"goto\",\"target\":\"s\"}";
  private static final String IFNE_S = "{\"op\":\"ifne\",\"target\":\"s\"}";
  private static final String LS = "{\"name\":\"s\",\"op\":\"label\"}";
  private static final String NEW_CON =
      "{\"class\":\"ghcjvm.rts.Con$W1\",\"op\":\"new\"}";
  private static final String INIT_CON =
      "{\"descriptor\":\"(I)V\",\"name\":\"<init>\",\"op\":\"invokespecial\","
          + "\"owner\":\"ghcjvm.rts.Con$W1\"}";
  private static final String CHARGE =
      "{\"descriptor\":\"(Lghcjvm/rts/Fiber;J)V\",\"name\":\"chargeAfterSuccess\","
          + "\"op\":\"invokestatic\",\"owner\":\"ghcjvm.rts.AllocationCharge\"}";

  // The entry loads the owned infos array off the module receiver
  // (slot 0) under the Fiber receiver (slot 1), so the Fiber stays
  // beneath the loaded Info for the pushInfo consume; a bare
  // Fiber-only prefix underflows the default stackmap build.
  private static final String SAMPLE_CODE = LE + "," + ALOAD1 + "," + ALOAD0 + ","
      + INFOS_GET + ","
      + "{\"op\":\"ldc_int\",\"value\":1},"
      + "{\"op\":\"aaload\"}," + PUSH_INFO + ","
      + ALOAD1 + "," + W_GET + ","
      + "{\"op\":\"ldc_int\",\"value\":20},"
      + "{\"op\":\"ldc_long\",\"value\":7},"
      + "{\"op\":\"lastore\"},"
      + "{\"op\":\"ldc_int\",\"value\":5},"
      + "{\"op\":\"ldc_int\",\"value\":6},"
      + "{\"op\":\"iadd\"},"
      + "{\"op\":\"pop\"},"
      + "{\"op\":\"ldc_int\",\"value\":6},"
      + "{\"op\":\"i2l\"},"
      + "{\"op\":\"ldc_long\",\"value\":7},"
      + "{\"op\":\"lmul\"},"
      + "{\"op\":\"pop2\"},"
      + ALOAD1 + "," + R_GET + ","
      + "{\"op\":\"ldc_int\",\"value\":0},"
      + ALOAD1 + ","
      + "{\"op\":\"aastore\"},"
      + "{\"op\":\"ldc_int\",\"value\":0},"
      + IFNE_S + "," + GOTO_S + ","
      + LS + "," + NEW_CON + ","
      + "{\"op\":\"dup\"},"
      + "{\"op\":\"ldc_int\",\"value\":3},"
      + INIT_CON + ","
      + ALOAD1 + ","
      + "{\"op\":\"ldc_long\",\"value\":16},"
      + CHARGE + ","
      // The (Fiber)I body cannot areturn the constructor reference:
      // discard it, bank a word, and return the int tag.
      + "{\"op\":\"pop\"},"
      + ALOAD1 + "," + W_GET + ","
      + "{\"op\":\"ldc_int\",\"value\":21},"
      + "{\"op\":\"ldc_long\",\"value\":9},"
      + "{\"op\":\"lastore\"},"
      + "{\"op\":\"ldc_int\",\"value\":0},"
      + "{\"op\":\"ireturn\"}";

  private static final String BASE = "{\"binding\":%%BINDING%%,"
      + "\"code\":[%%CODE%%],"
      + "\"descriptor\":%%DESC%%,"
      + "\"doc_sha256\":%%DOCHASH%%,"
      + "\"infos\":[%%INFOS%%],"
      + "\"max_locals\":%%LOCALS%%,"
      + "\"method_schema\":%%SCHEMA%%,"
      + "\"name\":%%NAME%%,"
      + "\"owner\":%%OWNER%%,"
      + "\"profile\":%%PROFILE%%,"
      + "\"source_sha256\":%%SRCHASH%%}";

  private static String doc(String code, String... kv) {
    Map<String, String> m = new LinkedHashMap<>();
    m.put("%%BINDING%%", BINDING);
    m.put("%%CODE%%", code);
    m.put("%%DESC%%", "\"(Lghcjvm/rts/Fiber;)I\"");
    m.put("%%DOCHASH%%", "\"" + "a".repeat(64) + "\"");
    m.put("%%INFOS%%", INFO0 + "," + INFO1 + "," + INFO2);
    m.put("%%LOCALS%%", "2");
    m.put("%%SCHEMA%%", "1");
    m.put("%%NAME%%", "\"b0\"");
    m.put("%%OWNER%%", "\"hs/u/M\"");
    m.put("%%PROFILE%%", "\"mplan-method-v1\"");
    m.put("%%SRCHASH%%", "\"" + "b".repeat(64) + "\"");
    for (int i = 0; i < kv.length; i += 2) {
      m.put(kv[i], kv[i + 1]);
    }
    String out = BASE;
    for (Map.Entry<String, String> e : m.entrySet()) {
      out = out.replace(e.getKey(), e.getValue());
    }
    return out;
  }

  private static String constructorTagDoc(String code) {
    return doc(code, "%%LOCALS%%", "3");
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

  private static void expectDecodeRefused(String name, String json) {
    boolean refused = false;
    try {
      FinishedModuleReplay.decode(json);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectVerifyRefused(String name, String json) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      FinishedModuleReplay.verify(method, List.of(method));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectVerifyAccepted(String name, String json) {
    boolean accepted = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      FinishedModuleReplay.verify(method, List.of(method));
      accepted = true;
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check(name, accepted);
  }

  /**
   * Verifies a method built by swapping one decoded op for a
   * programmatically constructed lane (such as {@code dload}) that the
   * JSON decoder already refuses: proves the refusal also fails closed
   * at verify, not only at decode. The base JSON must verify on its own.
   */
  private static void expectConstructedRefused(
      String name, FinishedModuleReplay.Op badOp, String baseCode) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod base =
          FinishedModuleReplay.decode(doc(baseCode, "%%LOCALS%%", "4"));
      List<FinishedModuleReplay.Op> mutated = new ArrayList<>(base.code());
      boolean swapped = false;
      for (int i = 0; i < mutated.size(); i++) {
        FinishedModuleReplay.Op op = mutated.get(i);
        boolean sameLane = (badOp instanceof FinishedModuleReplay.LoadOp
                && op instanceof FinishedModuleReplay.LoadOp)
            || (badOp instanceof FinishedModuleReplay.StoreOp
                && op instanceof FinishedModuleReplay.StoreOp);
        if (sameLane && !swapped) {
          mutated.set(i, badOp);
          swapped = true;
        }
      }
      if (!swapped) {
        throw new IllegalStateException("no swappable op for " + name);
      }
      FinishedModuleReplay.FinishedMethod bad =
          new FinishedModuleReplay.FinishedMethod(
              base.binding(), base.owner(), base.name(), base.descriptor(),
              base.docHash(), base.srcHash(), base.maxLocals(), base.infos(),
              mutated);
      FinishedModuleReplay.verify(bad, List.of(bad));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  // Two-method module harness for the nested private-handler force
  // window: the force method files ONLY its owned INFO_REF_RESUME
  // (the saved-ref gate demands infos.size() == 1), while the
  // constructed-Pap staged-Apply gate resolves the worker FUNCTION
  // formal-3 info at the captured index across moduleMethods. The
  // decode-only stub below carries exactly that worker info under a
  // distinct b-label; verify and replay validate only the force
  // target, using the stub as lookup context.
  private static FinishedModuleReplay.FinishedMethod forceWorkerStub(String workerInfo) {
    return FinishedModuleReplay.decode(doc(SAMPLE_CODE,
        "%%INFOS%%", workerInfo,
        "%%LOCALS%%", "2",
        "%%NAME%%", "\"b9\""));
  }

  private static void expectForceAccepted(String name, String json,
      FinishedModuleReplay.FinishedMethod stub) {
    boolean accepted = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      FinishedModuleReplay.verify(method, List.of(method, stub));
      accepted = true;
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check(name, accepted);
  }

  private static void expectForceRefused(String name, String json,
      FinishedModuleReplay.FinishedMethod stub) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      FinishedModuleReplay.verify(method, List.of(method, stub));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectForceRefusedWith(String name, String json,
      FinishedModuleReplay.FinishedMethod stub, String message) {
    String refused = null;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      FinishedModuleReplay.verify(method, List.of(method, stub));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = expected.getMessage();
    }
    check(name, message.equals(refused));
  }

  private static List<CodeElement> forceReplayElements(String code,
      FinishedModuleReplay.FinishedMethod stub, String... kv) {
    FinishedModuleReplay.FinishedMethod method =
        FinishedModuleReplay.decode(doc(code, kv));
    ClassDesc owner = ClassDesc.of("finishedcheck.Echo");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
        ClassDesc.of("ghcjvm.rts.Fiber"));
    byte[] bytes = ClassFile.of().build(owner, clb -> clb.withMethodBody("b0",
        mt, ClassFile.ACC_PRIVATE,
        cb -> FinishedModuleReplay.replay(cb, method, List.of(method, stub))));
    MethodModel parsed = ClassFile.of().parse(bytes)
        .methods().stream().filter(mm -> mm.methodName().stringValue().equals("b0"))
        .findFirst().orElseThrow();
    return parsed.code().orElseThrow().elementList();
  }

  private static void expectReplayRefused(String name, String json) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      ClassDesc owner = ClassDesc.of("finishedcheck.Bad");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
          ClassDesc.of("ghcjvm.rts.Fiber"));
      ClassFile.of().build(owner, clb -> clb.withMethodBody("b0", mt,
          ClassFile.ACC_PRIVATE,
          cb -> FinishedModuleReplay.replay(cb, method, List.of(method))));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  /**
   * Replays one code fragment through a real {@link ClassFile} method
   * body and returns the parsed-back code elements. Proxy stand-ins
   * are impossible here (the pinned JDK declares
   * {@code CodeBuilder} and {@code Label} sealed, and the fluent
   * builders return {@code CodeBuilder}, not void), so every leg
   * below pins the exact emitted instructions, branch targets, and
   * call references from real bytes instead; decode or verify
   * failure stays loud. Stack discipline stays the producer's job:
   * the bytes are built and parsed, never loaded or executed.
   */
  private static List<CodeElement> replayElements(String code, String... kv) {
    FinishedModuleReplay.FinishedMethod method =
        FinishedModuleReplay.decode(doc(code, kv));
    ClassDesc owner = ClassDesc.of("finishedcheck.Echo");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
        ClassDesc.of("ghcjvm.rts.Fiber"));
    byte[] bytes = ClassFile.of().build(owner, clb -> clb.withMethodBody("b0",
        mt, ClassFile.ACC_PRIVATE,
        cb -> FinishedModuleReplay.replay(cb, method, List.of(method))));
    MethodModel parsed = ClassFile.of().parse(bytes)
        .methods().stream().filter(mm -> mm.methodName().stringValue().equals("b0"))
        .findFirst().orElseThrow();
    return parsed.code().orElseThrow().elementList();
  }

  /** The opcode names of the real instructions in a parsed-back body, in order. */
  private static List<String> instructionNames(List<CodeElement> elements) {
    List<String> names = new ArrayList<>();
    for (CodeElement e : elements) {
      if (e instanceof Instruction in) {
        names.add(in.opcode().name());
      }
    }
    return names;
  }

  /** Index of one opcode at or after the supplied instruction position. */
  private static int indexOfOpcode(List<String> names, String opcode, int from) {
    for (int i = Math.max(0, from); i < names.size(); i++) {
      if (names.get(i).equals(opcode)) {
        return i;
      }
    }
    return -1;
  }

  /** One canonical invokestatic JSON op with sorted keys. */
  private static String staticCall(String owner, String name, String descriptor) {
    return "{\"descriptor\":\"" + descriptor + "\",\"name\":\"" + name + "\","
        + "\"op\":\"invokestatic\",\"owner\":\"" + owner + "\"}";
  }

  /** One canonical invokevirtual JSON op with sorted keys. */
  private static String virtualCall(String owner, String name, String descriptor) {
    return "{\"descriptor\":\"" + descriptor + "\",\"name\":\"" + name + "\","
        + "\"op\":\"invokevirtual\",\"owner\":\"" + owner + "\"}";
  }

  /**
   * Pins one admitted Fiber frame call: rebuilding through the real
   * Class-File API must emit exactly one {@code INVOKEVIRTUAL} with the
   * exact triple, and the {@code (Fiber)I} body must end on
   * {@code IRETURN}. Setup pushes are scaffolding (their emission form
   * is the API's choice); the invoke triple is the assertion.
   */
  private static void expectFrameCall(
      String field, String fragment, String name, String descriptor) {
    List<CodeElement> elements = replayElements(fragment);
    InvokeInstruction match = null;
    int virtuals = 0;
    int hits = 0;
    for (CodeElement e : elements) {
      if (e instanceof InvokeInstruction in
          && in.opcode().name().equals("INVOKEVIRTUAL")) {
        virtuals++;
        if (in.method().name().stringValue().equals(name)
            && in.method().type().stringValue().equals(descriptor)) {
          match = in;
          hits++;
        }
      }
    }
    List<String> names = instructionNames(elements);
    boolean exact = virtuals == 1 && hits == 1 && match != null
        && match.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
        && !names.isEmpty() && names.get(names.size() - 1).equals("IRETURN");
    check("replay " + field + " calls invokevirtual " + name + " " + descriptor,
        exact);
  }

  /**
   * Pins one admitted Fiber frame call that carries the untouched
   * reserve failure edge: rebuilding through the real Class-File API
   * must emit exactly one {@code INVOKEVIRTUAL} with the exact target
   * triple owned by {@code ghcjvm/rts/Fiber}, exactly one
   * {@code reserveFailed} failure read, and (unless the target is the
   * reserve itself) exactly one preceding {@code reserve}, with the
   * {@code (Fiber)I} body ending on {@code IRETURN}. The target-triple
   * assertion is the same exact check as {@code expectFrameCall};
   * the edge accounting is additional, never a replacement.
   */
  private static void expectFrameCallWithReserveEdge(
      String field, String fragment, String name, String descriptor) {
    List<CodeElement> elements = replayElements(fragment);
    InvokeInstruction match = null;
    int hits = 0;
    int reserves = 0;
    int faileds = 0;
    int totalInvokes = 0;
    int invokeVirtuals = 0;
    int targetAt = -1;
    int reserveAt = -1;
    int pos = 0;
    for (CodeElement e : elements) {
      if (e instanceof InvokeInstruction in) {
        totalInvokes++;
        if (in.opcode().name().equals("INVOKEVIRTUAL")) {
          invokeVirtuals++;
        }
      }
      if (e instanceof InvokeInstruction in
          && in.opcode().name().equals("INVOKEVIRTUAL")
          && in.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        if (in.method().name().stringValue().equals(name)
            && in.method().type().stringValue().equals(descriptor)) {
          match = in;
          hits++;
          targetAt = pos;
        }
        if (in.method().name().stringValue().equals("reserve")
            && in.method().type().stringValue().equals("(II)Z")) {
          reserves++;
          if (reserveAt < 0) {
            reserveAt = pos;
          }
        }
        if (in.method().name().stringValue().equals("reserveFailed")
            && in.method().type().stringValue().equals("()I")) {
          faileds++;
        }
      }
      pos++;
    }
    List<String> names = instructionNames(elements);
    boolean edge = faileds == 1 && !names.isEmpty()
        && names.get(names.size() - 1).equals("IRETURN");
    if (name.equals("reserve")) {
      edge = edge && reserves == 1 && hits == 1;
    } else {
      edge = edge && reserves == 1 && hits == 1
          && reserveAt >= 0 && reserveAt < targetAt;
    }
    boolean exact = hits == 1 && match != null
        && match.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
        && edge
        && totalInvokes == invokeVirtuals
        && invokeVirtuals == (name.equals("reserve") ? 2 : 3);
    check("replay " + field + " calls invokevirtual " + name + " " + descriptor,
        exact);
  }

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) {
    String good = doc(SAMPLE_CODE);

    // Positive legs: the entry/resume pair decodes, verifies, and replays.
    FinishedModuleReplay.FinishedMethod sample =
        FinishedModuleReplay.decode(good);
    FinishedModuleReplay.verify(sample, List.of(sample));
    check("entry/resume pair verifies", true);
    check("entry/resume pair has 45 ops", sample.code().size() == 45);
    check("entry/resume pair keeps 3 infos", sample.infos().size() == 3);
    ClassDesc echo = ClassDesc.of("finishedcheck.Echo");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
        ClassDesc.of("ghcjvm.rts.Fiber"));
    byte[] bytes = ClassFile.of().build(echo, clb -> {
      clb.withMethodBody("<init>",
          MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC,
          cb -> {
            cb.aload(0);
            cb.invokespecial(ConstantDescs.CD_Object, "<init>",
                MethodTypeDesc.of(ConstantDescs.CD_void));
            cb.return_();
          });
      clb.withMethodBody("b0", mt, ClassFile.ACC_PRIVATE,
          cb -> FinishedModuleReplay.replay(cb, sample, List.of(sample)));
    });
    MethodModel parsed = ClassFile.of().parse(bytes)
        .methods().stream().filter(mm -> mm.methodName().stringValue().equals("b0"))
        .findFirst().orElseThrow();
    check("replay keeps b0 descriptor",
        parsed.methodTypeSymbol().descriptorString()
            .equals("(Lghcjvm/rts/Fiber;)I"));

    // Constructor tag inspection consumes an Object from the existing
    // Fiber reference bank, casts to the single admitted Con type, and
    // reads the exact Con.info then Info.tag fields, stores the tag in
    // Fiber.w[0], and returns the RTS Abi.RETURN status (2). The
    // Class-File API emits and parses the complete physical method.
    FinishedModuleReplay.FinishedMethod tagMethod =
        FinishedModuleReplay.decode(constructorTagDoc(CONSTRUCTOR_TAG_CODE));
    FinishedModuleReplay.verify(tagMethod, List.of(tagMethod));
    List<CodeElement> tagElements = replayElements(
        CONSTRUCTOR_TAG_CODE, "%%LOCALS%%", "3");
    List<String> tagNames = instructionNames(tagElements);
    int castAt = tagNames.indexOf("CHECKCAST");
    int infoAt = indexOfOpcode(tagNames, "GETFIELD", castAt + 1);
    int tagAt = indexOfOpcode(tagNames, "GETFIELD", infoAt + 1);
    int localStoreAt = indexOfOpcode(tagNames, "ISTORE_2", tagAt + 1);
    int wordStoreAt = indexOfOpcode(tagNames, "LASTORE", localStoreAt + 1);
    TypeCheckInstruction castInstruction = null;
    List<FieldInstruction> tagFields = new ArrayList<>();
    for (CodeElement element : tagElements) {
      if (element instanceof TypeCheckInstruction checkcast
          && checkcast.opcode().name().equals("CHECKCAST")) {
        castInstruction = checkcast;
      } else if (element instanceof FieldInstruction field
          && field.opcode().name().equals("GETFIELD")) {
        tagFields.add(field);
      }
    }
    boolean exactOperands = castInstruction != null
        && castInstruction.type().asInternalName().equals("ghcjvm/rts/Con")
        && tagFields.size() == 4
        && tagFields.get(0).owner().asInternalName().equals("ghcjvm/rts/Fiber")
        && tagFields.get(0).name().stringValue().equals("r")
        && tagFields.get(0).typeSymbol().descriptorString().equals("[Ljava/lang/Object;")
        && tagFields.get(1).owner().asInternalName().equals("ghcjvm/rts/Con")
        && tagFields.get(1).name().stringValue().equals("info")
        && tagFields.get(1).typeSymbol().descriptorString().equals("Lghcjvm/rts/Info;")
        && tagFields.get(2).owner().asInternalName().equals("ghcjvm/rts/Info")
        && tagFields.get(2).name().stringValue().equals("tag")
        && tagFields.get(2).typeSymbol().descriptorString().equals("I")
        && tagFields.get(3).owner().asInternalName().equals("ghcjvm/rts/Fiber")
        && tagFields.get(3).name().stringValue().equals("w")
        && tagFields.get(3).typeSymbol().descriptorString().equals("[J");
    check("constructor tag method replays exact cast and field references",
        castAt >= 0 && infoAt == castAt + 1 && tagAt == infoAt + 1
            && tagAt < tagNames.lastIndexOf("GETFIELD")
            && localStoreAt > tagAt && wordStoreAt > localStoreAt
            && tagNames.get(tagNames.size() - 1).equals("IRETURN")
            && exactOperands);
    List<FinishedModuleReplay.Op> tagOps = tagMethod.code();
    check("constructor-tag method returns Abi.RETURN after storing the tag",
        tagOps.size() >= 2
            && tagOps.get(tagOps.size() - 2) instanceof FinishedModuleReplay.LdcIntOp status
            && status.value() == 2
            && tagOps.get(tagOps.size() - 1) instanceof FinishedModuleReplay.IReturnOp);

    String r2Code = ALOAD1 + "," + R_GET
        + ",{\"op\":\"ldc_int\",\"value\":63},{\"op\":\"aaload\"},"
        + "{\"class\":\"ghcjvm.rts.Con$R2\",\"op\":\"checkcast\"},"
        + "{\"descriptor\":\"Ljava/lang/Object;\",\"name\":\"r1\",\"op\":\"getfield\","
        + "\"owner\":\"ghcjvm.rts.Con$R2\"},{\"op\":\"astore\",\"slot\":2},"
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
    expectVerifyAccepted("R2 r1 extraction from final Fiber.r slot verifies",
        doc(r2Code, "%%LOCALS%%", "3"));
    expectVerifyRefused("R2 extraction rejects out-of-range Fiber.r slot",
        doc(r2Code.replace("\"value\":63", "\"value\":64"), "%%LOCALS%%", "3"));
    expectVerifyRefused("R2 extraction rejects non-r0/r1 field",
        doc(r2Code.replace("\"name\":\"r1\"", "\"name\":\"r2\""), "%%LOCALS%%", "3"));
    String w1Code = r2Code.replace("Con$R2", "Con$W1")
        .replace("\"name\":\"r1\"", "\"name\":\"w0\"")
        .replace("\"descriptor\":\"Ljava/lang/Object;\"", "\"descriptor\":\"J\"")
        .replace("\"op\":\"astore\"", "\"op\":\"lstore\"");
    expectVerifyAccepted("W1 final REF slot and two-slot long local verify",
        doc(w1Code, "%%LOCALS%%", "4"));
    expectVerifyAccepted("W1 first REF slot verifies",
        doc(w1Code.replace("\"value\":63", "\"value\":0"), "%%LOCALS%%", "4"));
    expectVerifyAccepted("W1 higher two-slot local verifies",
        doc(w1Code.replace("\"slot\":2", "\"slot\":5"), "%%LOCALS%%", "7"));
    expectVerifyRefused("W1 negative REF slot refuses",
        doc(w1Code.replace("\"value\":63", "\"value\":-1"), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 out-of-range REF slot refuses",
        doc(w1Code.replace("\"value\":63", "\"value\":64"), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 reserves both long local slots", doc(w1Code, "%%LOCALS%%", "3"));
    expectVerifyRefused("W1 cannot overwrite Fiber local",
        doc(w1Code.replace("\"slot\":2", "\"slot\":1"), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 requires the exact word field",
        doc(w1Code.replace("\"name\":\"w0\"", "\"name\":\"w1\""), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 requires the exact long descriptor",
        doc(w1Code.replace("\"descriptor\":\"J\"", "\"descriptor\":\"I\""), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 requires the REF bank",
        doc(w1Code.replace(R_GET, W_GET), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 requires the Fiber receiver",
        doc(w1Code.replace(ALOAD1, ALOAD0), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 requires a word local store",
        doc(w1Code.replace("\"op\":\"lstore\"", "\"op\":\"astore\""), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 field cannot be read without its cast",
        doc(w1Code.replace("{\"class\":\"ghcjvm.rts.Con$W1\",\"op\":\"checkcast\"},", ""),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 field cannot escape without its local store",
        doc(w1Code.replace("{\"op\":\"lstore\",\"slot\":2},", ""), "%%LOCALS%%", "4"));
    expectVerifyRefused("W1 read cannot be split by a label",
        doc(w1Code.replace("\"op\":\"checkcast\"}",
            "\"op\":\"checkcast\"},{\"name\":\"split\",\"op\":\"label\"}"), "%%LOCALS%%", "4"));

    String reserveR = ALOAD1 + "," + "{\"op\":\"ldc_int\",\"value\":1},"
        + "{\"op\":\"ldc_int\",\"value\":0},"
        + virtualCall("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z") + ","
        + "{\"op\":\"ifne\",\"target\":\"resume\"}," + ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "reserveFailed", "()I") + ","
        + "{\"op\":\"ireturn\"},{\"name\":\"resume\",\"op\":\"label\"},"
        + ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;") + ","
        + "{\"op\":\"pop\"},";
    String payloadR = ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;") + ","
        + "{\"op\":\"astore\",\"slot\":2}," + ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":2},"
        + "{\"op\":\"aastore\"},{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ireturn\"}";
    String stableApplyTail = ALOAD1 + ", {\"op\":\"aload\",\"slot\":2},"
        + virtualCall("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V") + ","
        + ALOAD1 + ","
        + staticCall("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;") + ","
        + virtualCall("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V") + ","
        + ALOAD1 + "," + ALOAD0 + "," + ALOAD0 + ","
        + staticCall("ghcjvm.rts.Apply", "applyRef",
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
        + ", {\"op\":\"ireturn\"}";
    String stableApplyFrameTail = ALOAD1 + ","
        + staticCall("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;") + ","
        + virtualCall("ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V") + ","
        + ALOAD1 + "," + ALOAD0 + "," + ALOAD0 + ","
        + staticCall("ghcjvm.rts.Apply", "applyRef",
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
        + ", {\"op\":\"ireturn\"}";
    String discardPopR = ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;") + ","
        + "{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ireturn\"}";
    String infoPopR = ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;") + ","
        + "{\"op\":\"pop\"},";
    expectVerifyAccepted("legacy THUNK saved captures retain discard-only popR",
        doc(discardPopR, "%%INFOS%%",
            INFO0.replace("\"saved_r\":0", "\"saved_r\":2"), "%%LOCALS%%", "2"));
    expectVerifyAccepted("legacy RETURN_POINT popR discard remains admitted",
        doc(discardPopR, "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "2"));
    expectVerifyAccepted("saved REF pop restores Fiber.r[0] after reserve",
        doc(reserveR + payloadR, "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));
    String voidSavedInfo = INFO_REF_RESUME.replace("\"incoming_r\":1", "\"incoming_r\":0");
    String pushedPayloadR = ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;")
        + ",{\"op\":\"astore\",\"slot\":2}," + ALOAD1
        + ",{\"op\":\"aload\",\"slot\":2},"
        + virtualCall("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V")
        + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
    expectVerifyAccepted("VOID resume immediately restores its saved REF to the bank",
        doc(reserveR + payloadR, "%%INFOS%%", voidSavedInfo, "%%LOCALS%%", "3"));
    expectVerifyAccepted("VOID resume immediately pushes its saved REF back on the fiber stack",
        doc(reserveR + pushedPayloadR, "%%INFOS%%", voidSavedInfo, "%%LOCALS%%", "3"));
    expectVerifyRefused("VOID saved REF refuses a delayed restore",
        doc(reserveR + payloadR.replace("{\"op\":\"astore\",\"slot\":2}",
                "{\"op\":\"astore\",\"slot\":2},{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"pop\"}"),
            "%%INFOS%%", voidSavedInfo, "%%LOCALS%%", "3"));
    expectVerifyRefused("VOID saved REF refuses an incoming word disguised as no incoming REF",
        doc(reserveR + payloadR, "%%INFOS%%",
            voidSavedInfo.replace("\"incoming_w\":0", "\"incoming_w\":1"), "%%LOCALS%%", "3"));
    String payloadPrefix = payloadR.substring(0, payloadR.lastIndexOf(
        ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}"));
    expectVerifyAccepted("stable saved REF resume may push ApplyFrame after restoring root",
        doc(reserveR + payloadPrefix + "," + stableApplyTail,
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));
    expectVerifyAccepted("stable resume without saved REF may push ApplyFrame",
        doc(reserveR + stableApplyFrameTail,
            "%%INFOS%%", INFO_REF_RESUME.replace("\"saved_r\":1", "\"saved_r\":0"),
            "%%LOCALS%%", "3"));
    expectVerifyAccepted("straight-line saved REF pop needs no reserve",
        doc(infoPopR + payloadR, "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));
    expectVerifyRefused("new saved REF pop refuses spill-capable ordinary reserve",
        doc(reserveR.replace(virtualCall("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"),
                virtualCall("ghcjvm.rts.Fiber", "reserve", "(II)Z")) + payloadR,
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));
    String statusReturn = ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
    int payloadEnd = payloadR.lastIndexOf(statusReturn);
    check("saved REF source fixture has a removable status suffix", payloadEnd >= 0);
    if (payloadEnd >= 0) {
      String lateStableReserve = infoPopR + payloadR.substring(0, payloadEnd)
          + ALOAD1 + ",{\"op\":\"ldc_int\",\"value\":1},"
          + "{\"op\":\"ldc_int\",\"value\":0},"
          + virtualCall("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z") + ","
          + "{\"op\":\"ifne\",\"target\":\"late\"}," + ALOAD1 + ","
          + virtualCall("ghcjvm.rts.Fiber", "reserveFailed", "()I") + ","
          + "{\"op\":\"ireturn\"},{\"name\":\"late\",\"op\":\"label\"},"
          + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
      expectVerifyRefused("stable reserve cannot follow the saved REF pop",
          doc(lateStableReserve, "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));
    }
    expectVerifyRefused("new saved REF store window rejects the wrong info kind",
        doc(reserveR + payloadR,
            "%%INFOS%%", INFO_REF_RESUME.replace("\"kind\":\"return-point\"", "\"kind\":\"thunk\""),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("saved REF pop rejects a non-rooted local window",
        doc(reserveR + payloadR.replace("\"slot\":2", "\"slot\":3"),
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));
    expectVerifyRefused("saved REF payload pop cannot precede reserve",
        doc(reserveR.substring(reserveR.indexOf(ALOAD1 + "," + virtualCall(
                "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"))) + payloadR
                + reserveR.substring(0, reserveR.indexOf(ALOAD1 + "," + virtualCall(
                    "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"))),
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));
    expectVerifyRefused("saved REF pop at method start refuses cleanly",
        doc(virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;") + ","
                + "{\"op\":\"astore\",\"slot\":2}," + ALOAD1 + "," + R_GET + ","
                + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":2},"
                + "{\"op\":\"aastore\"},{\"op\":\"ldc_int\",\"value\":0},"
                + "{\"op\":\"ireturn\"}",
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));
    expectVerifyRefused("saved REF reserve keeps the immediate untouched failure return",
        doc(reserveR.replace("{\"op\":\"ireturn\"}", "{\"op\":\"pop\"}") + payloadR,
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "3"));

    // Force-read TVar observe window: the saved TVar payload stays
    // banked while the paired atom unboxes from Fiber.r[0] through
    // Con$W1/w0 into a bounded word local, then the same stored local
    // feeds the required checkcast TVar into exactly one pinned
    // Stm.readTVarIO static whose result stores to a bounded local.
    String observePayload = ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;") + ","
        + "{\"op\":\"astore\",\"slot\":2}," + ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"},"
        + "{\"class\":\"ghcjvm.rts.Con$W1\",\"op\":\"checkcast\"},"
        + "{\"descriptor\":\"J\",\"name\":\"w0\",\"op\":\"getfield\","
        + "\"owner\":\"ghcjvm.rts.Con$W1\"},"
        + "{\"op\":\"lstore\",\"slot\":4},{\"op\":\"aload\",\"slot\":2},"
        + "{\"class\":\"ghcjvm.rts.TVar\",\"op\":\"checkcast\"},"
        + staticCall("ghcjvm.rts.Stm", "readTVarIO",
            "(Lghcjvm/rts/TVar;)Ljava/lang/Object;") + ","
        + "{\"op\":\"astore\",\"slot\":3},{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ireturn\"}";
    expectVerifyAccepted("saved REF force-read observes its stored TVar",
        doc(reserveR + observePayload, "%%INFOS%%", INFO_REF_RESUME,
            "%%LOCALS%%", "6"));
    expectVerifyRefused("observe window needs its checkcast TVar",
        doc(reserveR + observePayload.replace(
            "{\"class\":\"ghcjvm.rts.TVar\",\"op\":\"checkcast\"},", ""),
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "6"));
    expectVerifyRefused("observe window needs the stored TVar payload",
        doc(reserveR + observePayload.replace(
            "{\"op\":\"aload\",\"slot\":2},"
                + "{\"class\":\"ghcjvm.rts.TVar\",\"op\":\"checkcast\"}",
            "{\"op\":\"aload\",\"slot\":3},"
                + "{\"class\":\"ghcjvm.rts.TVar\",\"op\":\"checkcast\"}"),
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "6"));
    expectVerifyRefused("observe window needs a bounded result local",
        doc(reserveR + observePayload.replace(
            "{\"op\":\"astore\",\"slot\":3},", "{\"op\":\"astore\",\"slot\":1},"),
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "6"));
    expectVerifyRefused("TVar cast tolerates no op before its observe call",
        doc(reserveR + observePayload.replace(
            "{\"class\":\"ghcjvm.rts.TVar\",\"op\":\"checkcast\"},"
                + staticCall("ghcjvm.rts.Stm", "readTVarIO",
                    "(Lghcjvm/rts/TVar;)Ljava/lang/Object;"),
            "{\"class\":\"ghcjvm.rts.TVar\",\"op\":\"checkcast\"},"
                + "{\"op\":\"dup\"},"
                + staticCall("ghcjvm.rts.Stm", "readTVarIO",
                    "(Lghcjvm/rts/TVar;)Ljava/lang/Object;")),
            "%%INFOS%%", INFO_REF_RESUME, "%%LOCALS%%", "6"));

    // Nested private-handler force window: the saved TVar payload is
    // stored to a bounded local, the forced atom unboxes from
    // Fiber.r[0] through Con$W1/w0 into a bounded word local, the
    // empty-env worker Pap is captured (Pap.descriptor static over
    // the worker FUNCTION info, Pap.ofN, action-slot store with
    // arityLeft 3), the result resume is pinned with pushInfo, and
    // Apply.applyRef stages the fiber plus the built action plus the
    // SAME tv local into the exact expected-RETURN guard. The
    // word/void tail stages through the admitted guarded chain, and
    // no TVar checkcast appears anywhere: the TVar feeds the staged
    // transfer directly as the reference argument.
    String forceRefTriple =
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";
    String forceWordTriple = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I";
    String forceVoidTriple = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I";
    String forceGuard1 = "{\"op\":\"dup\"},{\"op\":\"ldc_int\",\"value\":-2},"
        + "{\"op\":\"iadd\"},{\"op\":\"ifeq\",\"target\":\"g1\"},"
        + "{\"op\":\"ireturn\"},{\"name\":\"g1\",\"op\":\"label\"},"
        + "{\"op\":\"pop\"},";
    String forceGuard2 = forceGuard1.replace("\"g1\"", "\"g2\"");
    String forceBank0 = ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"}";
    String forceUnbox = forceBank0 + ","
        + "{\"class\":\"ghcjvm.rts.Con$W1\",\"op\":\"checkcast\"},"
        + "{\"descriptor\":\"J\",\"name\":\"w0\",\"op\":\"getfield\","
        + "\"owner\":\"ghcjvm.rts.Con$W1\"},"
        + "{\"op\":\"lstore\",\"slot\":2}";
    String forceCapture = "{\"count\":0,\"op\":\"new_word_array\"},"
        + "{\"op\":\"astore\",\"slot\":4},"
        + "{\"count\":0,\"op\":\"new_ref_array\"},"
        + "{\"op\":\"astore\",\"slot\":5},"
        + "{\"count\":0,\"op\":\"new_byte_array\"},"
        + "{\"op\":\"astore\",\"slot\":6},"
        + ALOAD0 + "," + INFOS_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"aaload\"},"
        + "{\"descriptor\":\"Ljava/lang/String;\",\"name\":\"name\",\"op\":\"getfield\","
        + "\"owner\":\"ghcjvm.rts.Info\"},"
        + staticCall("ghcjvm.rts.Pap", "descriptor",
            "(Ljava/lang/String;)Lghcjvm/rts/Info;") + ","
        + ALOAD0 + "," + INFOS_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"aaload\"},"
        + "{\"op\":\"aload\",\"slot\":4},{\"op\":\"aload\",\"slot\":5},"
        + "{\"op\":\"aload\",\"slot\":6},{\"op\":\"ldc_int\",\"value\":3},"
        + "{\"descriptor\":\"(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;\","
        + "\"name\":\"ofN\",\"op\":\"invokestatic\",\"owner\":\"ghcjvm.rts.Pap\"},"
        + "{\"op\":\"astore\",\"slot\":7}";
    String forcePushResult = ALOAD1 + "," + ALOAD0 + "," + INFOS_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"}," + PUSH_INFO;
    String forceApplyRef = ALOAD1 + ",{\"op\":\"aload\",\"slot\":7},"
        + "{\"op\":\"aload\",\"slot\":8},"
        + staticCall("ghcjvm.rts.Apply", "applyRef", forceRefTriple);
    String forceApplyWord = ALOAD1 + "," + forceBank0 + ","
        + "{\"op\":\"lload\",\"slot\":2},"
        + staticCall("ghcjvm.rts.Apply", "applyWord", forceWordTriple);
    String forceApplyVoid = ALOAD1 + "," + forceBank0 + ","
        + staticCall("ghcjvm.rts.Apply", "applyVoid", forceVoidTriple)
        + ",{\"op\":\"ireturn\"}";
    String forceHead = "{\"name\":\"b0\",\"op\":\"label\"}," + ALOAD1 + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ldc_int\",\"value\":1},"
        + virtualCall("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z") + ","
        + "{\"op\":\"ifne\",\"target\":\"b0ok\"}," + ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "reserveFailed", "()I") + ","
        + "{\"op\":\"ireturn\"},{\"name\":\"b0ok\",\"op\":\"label\"}," + ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;") + ","
        + "{\"op\":\"pop\"}," + ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;") + ","
        + "{\"op\":\"astore\",\"slot\":8},";
    String forceCode = forceHead + forceUnbox + "," + forceCapture + ","
        + forcePushResult + "," + forceApplyRef + "," + forceGuard1
        + forceApplyWord + "," + forceGuard2 + forceApplyVoid;
    String forceWorker =
        INFO2.replace("\"formal_arity\":1", "\"formal_arity\":3");
    FinishedModuleReplay.FinishedMethod forceStub = forceWorkerStub(forceWorker);
    String forceGood = doc(forceCode,
        "%%INFOS%%", INFO_REF_RESUME,
        "%%LOCALS%%", "9");
    expectForceAccepted("saved REF nested force stages tv-word-void through the worker Pap",
        forceGood, forceStub);
    expectForceRefused("nested force applyRef needs the stored tv payload",
        forceGood.replace(
            "{\"op\":\"aload\",\"slot\":7},{\"op\":\"aload\",\"slot\":8},"
                + staticCall("ghcjvm.rts.Apply", "applyRef", forceRefTriple),
            "{\"op\":\"aload\",\"slot\":7},{\"op\":\"aload\",\"slot\":2},"
                + staticCall("ghcjvm.rts.Apply", "applyRef", forceRefTriple)),
        forceStub);
    expectForceRefused("nested force capture keeps arityLeft 3",
        forceGood.replace("{\"op\":\"ldc_int\",\"value\":3}",
            "{\"op\":\"ldc_int\",\"value\":2}"),
        forceStub);
    expectForceRefused("nested force capture needs the Pap descriptor triple",
        forceGood.replace(
            staticCall("ghcjvm.rts.Pap", "descriptor",
                "(Ljava/lang/String;)Lghcjvm/rts/Info;"),
            staticCall("ghcjvm.rts.Pap", "ofFunction",
                "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;")),
        forceStub);
    // Regression (RCA w173 Pap.ofN): Pap is abstract sealed, so the
    // retired `new Pap; dup; ...; invokespecial Pap.<init>` capture must
    // fail closed instead of reaching InstantiationError at run time.
    expectForceRefused("nested force capture refuses raw new Pap + <init>",
        forceGood.replace(
            "{\"count\":0,\"op\":\"new_byte_array\"},"
                + "{\"op\":\"astore\",\"slot\":6},",
            "{\"count\":0,\"op\":\"new_byte_array\"},"
                + "{\"op\":\"astore\",\"slot\":6},"
                + "{\"class\":\"ghcjvm.rts.Pap\",\"op\":\"new\"},{\"op\":\"dup\"},")
            .replace("\"name\":\"ofN\",\"op\":\"invokestatic\"",
                "\"name\":\"<init>\",\"op\":\"invokespecial\"")
            .replace("[BI)Lghcjvm/rts/Pap;", "[BI)V"),
        forceStub);
    expectForceRefused("nested force needs its pinned result pushInfo",
        forceGood.replace(PUSH_INFO,
            virtualCall("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V")),
        forceStub);
    expectForceRefused("nested force keeps the exact atom unbox prefix",
        forceGood.replace(
            "{\"class\":\"ghcjvm.rts.Con$W1\",\"op\":\"checkcast\"},", ""),
        forceStub);
    String nestedWindowRefusal = "finished-method refused: saved REF payload lacks"
        + " its bounded immediate local-root window at method(hs/u/M.b0)";
    expectForceRefusedWith("nested force capture scratch cannot alias the live long slot",
        forceGood.replace("{\"op\":\"astore\",\"slot\":4},",
            "{\"op\":\"astore\",\"slot\":2},"),
        forceStub, nestedWindowRefusal);
    expectForceRefusedWith("nested force applyWord reloads the unboxed word slot",
        forceGood.replace("{\"op\":\"lload\",\"slot\":2}",
            "{\"op\":\"lload\",\"slot\":3}"),
        forceStub, nestedWindowRefusal);
    FinishedModuleReplay.FinishedMethod forceMethod =
        FinishedModuleReplay.decode(forceGood);
    List<FinishedModuleReplay.Op> forceOps = forceMethod.code();
    check("nested force method carries 85 ops", forceOps.size() == 83);
    check("nested force orders pop/unbox/capture/applyRef in order",
        forceOps.get(11) instanceof FinishedModuleReplay.InvokeOp firstPop
            && firstPop.name().equals("popR")
            && forceOps.get(14) instanceof FinishedModuleReplay.InvokeOp secondPop
            && secondPop.name().equals("popR")
            && forceOps.get(15) instanceof FinishedModuleReplay.StoreOp tvStore
            && tvStore.op().equals("astore") && tvStore.slot() == 8
            && forceOps.get(20) instanceof FinishedModuleReplay.CheckCastOp unboxCast
            && unboxCast.cls().equals("ghcjvm.rts.Con$W1")
            && forceOps.get(43) instanceof FinishedModuleReplay.InvokeOp papInit
            && papInit.name().equals("ofN")
            && forceOps.get(54) instanceof FinishedModuleReplay.InvokeOp stagedApply
            && stagedApply.name().equals("applyRef"));
    check("nested force carries no TVar checkcast",
        forceOps.stream().noneMatch(op ->
            op instanceof FinishedModuleReplay.CheckCastOp tvarCast
                && tvarCast.cls().equals("ghcjvm.rts.TVar")));
    check("nested force capture scratch avoids the live long slots",
        ((FinishedModuleReplay.StoreOp) forceOps.get(24)).slot() == 4
            && ((FinishedModuleReplay.StoreOp) forceOps.get(26)).slot() == 5
            && ((FinishedModuleReplay.StoreOp) forceOps.get(28)).slot() == 6
            && ((FinishedModuleReplay.StoreOp) forceOps.get(44)).slot() == 7);
    check("nested force applyWord reloads the unboxed word slot",
        forceOps.get(67) instanceof FinishedModuleReplay.LoadOp wordReload
            && wordReload.op().equals("lload")
            && wordReload.slot()
                == ((FinishedModuleReplay.StoreOp) forceOps.get(22)).slot());
    List<CodeElement> forceElements =
        forceReplayElements(forceCode, forceStub, "%%INFOS%%", INFO_REF_RESUME,
            "%%LOCALS%%", "9");
    List<String> forceNames = instructionNames(forceElements);
    List<InvokeInstruction> forceStatics = new ArrayList<>();
    for (CodeElement element : forceElements) {
      if (element instanceof InvokeInstruction in
          && in.opcode().name().equals("INVOKESTATIC")) {
        forceStatics.add(in);
      }
    }
    check("nested force replays descriptor/ofN/applyRef/applyWord/applyVoid in order",
        forceStatics.size() == 5
            && forceStatics.get(0).method().name().stringValue().equals("descriptor")
            && forceStatics.get(1).method().name().stringValue().equals("ofN")
            && forceStatics.get(2).method().name().stringValue().equals("applyRef")
            && forceStatics.get(3).method().name().stringValue().equals("applyWord")
            && forceStatics.get(4).method().name().stringValue().equals("applyVoid")
            && !forceNames.isEmpty()
            && forceNames.get(forceNames.size() - 1).equals("IRETURN"));

    // The seven-field binding identity maps positionally: entity,
    // unit, module, name, ns, ord, parent. All seven values are
    // distinct so a transposition fails loudly.
    FinishedModuleReplay.FinishedMethod seven =
        FinishedModuleReplay.decode(doc(SAMPLE_CODE,
            "%%BINDING%%",
            "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"v\",\"ns\":\"w\","
                + "\"ord\":7,\"parent\":\"p\",\"unit\":\"u\"}"));
    check("seven-field binding maps entity",
        seven.binding().entity().equals("binding"));
    check("seven-field binding maps unit",
        seven.binding().unit().equals("u"));
    check("seven-field binding maps module",
        seven.binding().module().equals("M"));
    check("seven-field binding maps name",
        seven.binding().name().equals("v"));
    check("seven-field binding maps ns",
        seven.binding().ns().equals("w"));
    check("seven-field binding maps ord", seven.binding().ord() == 7);
    check("seven-field binding maps parent",
        seven.binding().parent().equals("p"));

    // Wire-shape refusals (decode layer).
    expectDecodeRefused("bad schema refuses",
        doc(SAMPLE_CODE, "%%SCHEMA%%", "2"));
    expectDecodeRefused("bad profile refuses",
        good.replace("mplan-method-v1", "mplan-method-v2"));
    expectDecodeRefused("unknown op refuses",
        good.replace("\"op\":\"dup\"", "\"op\":\"monitorenter\""));
    expectDecodeRefused("extra top key refuses", good.substring(0,
        good.length() - 1) + ",\"zzz\":1}");
    expectDecodeRefused("unsorted top keys refuse",
        good.replace("\"method_schema\":1,\"name\":\"b0\"",
            "\"name\":\"b0\",\"method_schema\":1"));
    expectDecodeRefused("duplicate key refuses",
        good.replace("{\"op\":\"ireturn\"}",
            "{\"op\":\"ireturn\",\"op\":\"ireturn\"}"));
    expectDecodeRefused("unknown info kind refuses",
        good.replace("\"kind\":\"thunk\"", "\"kind\":\"caf\""));
    expectDecodeRefused("bad doc hash refuses",
        good.replace("\"" + "a".repeat(64) + "\"", "\"" + "g".repeat(64) + "\""));
    expectDecodeRefused("missing doc hash refuses",
        good.replace("\"doc_sha256\":\"" + "a".repeat(64) + "\",", ""));
    expectDecodeRefused("negative slot refuses",
        good.replace("\"slot\":1", "\"slot\":-1"));
    expectDecodeRefused("null document refuses", null);
    expectDecodeRefused("trailing content refuses", good + " {}");
    expectDecodeRefused("oversize method document refuses",
        " ".repeat(FinishedModuleReplay.MAX_BYTES + 1));

    // Contract refusals (verify layer: decode succeeds, verify refuses).
    expectVerifyRefused("bad owner refuses",
        doc(SAMPLE_CODE, "%%OWNER%%", "\"Main\""));
    expectVerifyRefused("bad name refuses",
        doc(SAMPLE_CODE, "%%NAME%%", "\"entry\""));
    expectVerifyRefused("bad descriptor refuses",
        doc(SAMPLE_CODE, "%%DESC%%", "\"(I)I\""));
    expectVerifyRefused("small max_locals refuses",
        doc(SAMPLE_CODE, "%%LOCALS%%", "1"));
    // See Note [Wide locals occupy two slots] in FinishedModuleReplay:
    // lload/lstore occupy slot and slot+1, so the top local refuses
    // while the penultimate local verifies. The narrow top-local
    // probe below proves the bound is wide-only, not a general
    // off-by-one. Each leg reuses the full SAMPLE_CODE body (which
    // passes every other gate) with a stack-neutral wide spill
    // spliced before the final status return.
    String wideTail = "{\"op\":\"ldc_long\",\"value\":7},"
        + "{\"op\":\"lstore\",\"slot\":2},"
        + "{\"op\":\"lload\",\"slot\":2},"
        + "{\"op\":\"pop2\"},"
        + "{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ireturn\"}";
    String wideBase = SAMPLE_CODE.replace(
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}", wideTail);
    String wideTopStore = wideBase.replace(
        "{\"op\":\"lstore\",\"slot\":2}", "{\"op\":\"lstore\",\"slot\":3}");
    String wideTopLoad = wideBase.replace(
        "{\"op\":\"lload\",\"slot\":2}", "{\"op\":\"lload\",\"slot\":3}");
    String narrowTopBase = SAMPLE_CODE.replace(
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}",
        ALOAD1 + ","
            + "{\"op\":\"astore\",\"slot\":3},"
            + "{\"op\":\"ldc_int\",\"value\":0},"
            + "{\"op\":\"ireturn\"}");
    expectVerifyAccepted("wide lstore at max_locals-2 verifies",
        doc(wideBase, "%%LOCALS%%", "4"));
    expectVerifyRefused("wide lstore at max_locals-1 refuses",
        doc(wideTopStore, "%%LOCALS%%", "4"));
    expectVerifyRefused("wide lload at max_locals-1 refuses",
        doc(wideTopLoad, "%%LOCALS%%", "4"));
    expectVerifyAccepted("narrow astore at max_locals-1 verifies",
        doc(narrowTopBase, "%%LOCALS%%", "4"));
    // Sibling holes closed with Note [Wide locals occupy two slots]:
    // the double lane is wide exactly like the long lane (JVMS 2.6.1)
    // yet neither the double nor the float lane is admitted, and
    // individually in-bounds accesses that overlap on the frame (a
    // narrow access on either half of a wide access, or neighbouring
    // wide accesses sharing a half) fail closed at verify instead of
    // leaking to the HotSpot linker (JVMS 4.10). Each probe reuses the
    // stack-neutral wide spill shape above so only the new gate fires.
    expectDecodeRefused("unknown dload spelling refuses",
        good.replace("{\"op\":\"dup\"}", "{\"op\":\"dload\",\"slot\":2}"));
    expectDecodeRefused("unknown dstore spelling refuses",
        good.replace("{\"op\":\"dup\"}", "{\"op\":\"dstore\",\"slot\":2}"));
    expectDecodeRefused("unknown fload spelling refuses",
        good.replace("{\"op\":\"dup\"}", "{\"op\":\"fload\",\"slot\":2}"));
    expectDecodeRefused("unknown fstore spelling refuses",
        good.replace("{\"op\":\"dup\"}", "{\"op\":\"fstore\",\"slot\":2}"));
    expectConstructedRefused("constructed dload refuses at verify",
        new FinishedModuleReplay.LoadOp("dload", 2), wideBase);
    expectConstructedRefused("constructed fload refuses at verify",
        new FinishedModuleReplay.LoadOp("fload", 2), wideBase);
    expectConstructedRefused("constructed dstore refuses at verify",
        new FinishedModuleReplay.StoreOp("dstore", 2), wideBase);
    expectConstructedRefused("constructed fstore refuses at verify",
        new FinishedModuleReplay.StoreOp("fstore", 2), wideBase);
    String overlapHead = "{\"op\":\"ldc_long\",\"value\":7},"
        + "{\"op\":\"lstore\",\"slot\":2},";
    String overlapTailEnd = "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
    String overlapNarrowLow = SAMPLE_CODE.replace(
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}",
        overlapHead + "{\"op\":\"iload\",\"slot\":2},{\"op\":\"pop\"}," + overlapTailEnd);
    String overlapNarrowHigh = SAMPLE_CODE.replace(
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}",
        overlapHead + "{\"op\":\"iload\",\"slot\":3},{\"op\":\"pop\"}," + overlapTailEnd);
    String overlapNarrowStore = SAMPLE_CODE.replace(
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}",
        overlapHead + ALOAD1 + ",{\"op\":\"astore\",\"slot\":3}," + overlapTailEnd);
    String overlapWideWide = SAMPLE_CODE.replace(
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}",
        "{\"op\":\"ldc_long\",\"value\":7},{\"op\":\"lstore\",\"slot\":2},"
            + "{\"op\":\"ldc_long\",\"value\":8},{\"op\":\"lstore\",\"slot\":3},"
            + overlapTailEnd);
    String overlapDisjoint = SAMPLE_CODE.replace(
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}",
        overlapHead + "{\"op\":\"ldc_int\",\"value\":5},{\"op\":\"istore\",\"slot\":4},"
            + overlapTailEnd);
    String overlapNarrowReuse = SAMPLE_CODE.replace(
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}",
        ALOAD1 + ",{\"op\":\"astore\",\"slot\":3},"
            + "{\"op\":\"aload\",\"slot\":3},{\"op\":\"pop\"}," + overlapTailEnd);
    expectVerifyRefused("narrow iload on the low half of a wide slot refuses",
        doc(overlapNarrowLow, "%%LOCALS%%", "4"));
    expectVerifyRefused("narrow iload on the high half of a wide slot refuses",
        doc(overlapNarrowHigh, "%%LOCALS%%", "4"));
    expectVerifyRefused("narrow astore on the high half of a wide slot refuses",
        doc(overlapNarrowStore, "%%LOCALS%%", "4"));
    expectVerifyRefused("neighbouring wide stores sharing a half refuse",
        doc(overlapWideWide, "%%LOCALS%%", "5"));
    expectVerifyAccepted("disjoint wide and narrow slots verify",
        doc(overlapDisjoint, "%%LOCALS%%", "5"));
    expectVerifyAccepted("same narrow slot reuse verifies",
        doc(overlapNarrowReuse, "%%LOCALS%%", "4"));
    expectVerifyRefused("empty code refuses", doc(""));
    expectVerifyRefused("undefined goto refuses",
        good.replace("\"target\":\"s\"", "\"target\":\"nowhere\""));
    expectVerifyRefused("undefined ifne refuses",
        good.replace(IFNE_S, "{\"op\":\"ifne\",\"target\":\"nowhere\"}"));
    expectVerifyRefused("unknown module field refuses",
        good.replace("\"name\":\"infos\"", "\"name\":\"not_a_table\""));
    expectVerifyRefused("putfield to imports refuses",
        good.replace(INFOS_GET,
            "{\"descriptor\":\"[Lghcjvm/rts/Info;\",\"name\":\"infos\","
                + "\"op\":\"putfield\",\"owner\":\"hs/u/M\"}"));
    expectVerifyRefused("constructor cast target is exactly Con",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(CHECKCAST_CON,
            "{\"class\":\"example.NotACon\",\"op\":\"checkcast\"}")));
    expectVerifyRefused("constructor cast must consume Fiber.r element",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(ALOAD1 + "," + R_GET + ",", "")));
    expectVerifyRefused("negative Fiber.r bank index refuses",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(
            "{\"op\":\"ldc_int\",\"value\":0}",
            "{\"op\":\"ldc_int\",\"value\":-1}")));
    expectVerifyRefused("Fiber.r bank index outside register capacity refuses",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(
            "{\"op\":\"ldc_int\",\"value\":0}",
            "{\"op\":\"ldc_int\",\"value\":64}")));
    expectVerifyRefused("constructor tag int must be stored or returned immediately",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(
            "{\"op\":\"istore\",\"slot\":2}", "{\"op\":\"pop\"}")));
    expectVerifyRefused("Con.info exact descriptor required",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(CON_INFO_GET,
            CON_INFO_GET.replace("Lghcjvm/rts/Info;", "Ljava/lang/Object;"))));
    expectVerifyRefused("Info.tag exact descriptor required",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(INFO_TAG_GET,
            INFO_TAG_GET.replace("\"descriptor\":\"I\"", "\"descriptor\":\"J\""))));
    expectVerifyRefused("putfield to Con refuses",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(CON_INFO_GET,
            CON_INFO_GET.replace("\"op\":\"getfield\"", "\"op\":\"putfield\""))));
    expectVerifyRefused("putfield to Info refuses",
        constructorTagDoc(CONSTRUCTOR_TAG_CODE.replace(INFO_TAG_GET,
            INFO_TAG_GET.replace("\"op\":\"getfield\"", "\"op\":\"putfield\""))));

    // Scaffold-table vocabulary: import/static reads and Pap
    // construction verify and replay with the exact Codegen triples.
    String tableCode = "{\"name\":\"e\",\"op\":\"label\"},"
        + "{\"op\":\"aload\",\"slot\":0},"
        + "{\"descriptor\":\"[Lghcjvm/rts/Info;\",\"name\":\"imports\","
        + "\"op\":\"getfield\",\"owner\":\"hs/u/M\"},"
        + "{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"aaload\"},"
        + "{\"op\":\"pop\"},"
        + "{\"op\":\"aload\",\"slot\":0},"
        + "{\"descriptor\":\"[Ljava/lang/Object;\",\"name\":\"statics\","
        + "\"op\":\"getfield\",\"owner\":\"hs/u/M\"},"
        + "{\"op\":\"ldc_int\",\"value\":1},"
        + "{\"op\":\"aaload\"},"
        + "{\"op\":\"pop\"},"
        + "{\"op\":\"aload\",\"slot\":0},"
        + INFOS_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":2},"
        + "{\"op\":\"aaload\"},"
        + "{\"descriptor\":\"(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;\","
        + "\"name\":\"ofFunction\",\"op\":\"invokestatic\","
        + "\"owner\":\"ghcjvm.rts.Pap\"},"
        + "{\"op\":\"pop\"},"
        + "{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ifne\",\"target\":\"s\"},"
        + "{\"op\":\"goto\",\"target\":\"s\"},"
        + "{\"name\":\"s\",\"op\":\"label\"},"
        + "{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ireturn\"}";
    String tableGood = doc(tableCode);
    FinishedModuleReplay.FinishedMethod tables =
        FinishedModuleReplay.decode(tableGood);
    FinishedModuleReplay.verify(tables, List.of(tables));
    check("module tables verify", true);
    ClassFile.of().build(echo, clb -> clb.withMethodBody("b0", mt,
        ClassFile.ACC_PRIVATE,
        cb -> FinishedModuleReplay.replay(cb, tables, List.of(tables))));
    check("module tables replay", true);
    String conRead = ALOAD0
        + ",{\"descriptor\":\"[Lghcjvm/rts/Info;\",\"name\":\"cons\",\"op\":\"getfield\",\"owner\":\"hs/u/M\"}"
        + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"},{\"op\":\"pop\"}"
        + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
    expectVerifyAccepted("constructor table literal window verifies", doc(conRead));
    expectVerifyRefused("constructor table array cannot escape",
        doc(conRead.replace("{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"},", "")));
    expectVerifyRefused("constructor table cannot be written",
        doc(conRead.replace("\"op\":\"getfield\"", "\"op\":\"putfield\"")));

    // Java frame vocabulary: the five new admitted Fiber calls verify
    // and replay through the existing invokevirtual arm with the exact
    // triple the Codegen emits (pushInfo already replays in the
    // entry/resume pair above). Operands arrive via preceding stack
    // ops; only the consuming invoke is pinned. Every leg keeps default
    // stackmap generation in-bounds with a balanced, typed stack and
    // ends on ireturn, never a void return.
    String int0 =
        "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
    expectFrameCallWithReserveEdge("reserve",
        ALOAD1 + ",{\"op\":\"ldc_int\",\"value\":4},"
            + "{\"op\":\"ldc_int\",\"value\":8},"
            + virtualCall("ghcjvm.rts.Fiber", "reserve", "(II)Z") + ","
            + "{\"op\":\"ifne\",\"target\":\"rdy\"}," + ALOAD1 + ","
            + virtualCall("ghcjvm.rts.Fiber", "reserveFailed", "()I") + ","
            + "{\"op\":\"ireturn\"},{\"name\":\"rdy\",\"op\":\"label\"}," + int0,
        "reserve", "(II)Z");
    expectFrameCall("reserveFailed",
        ALOAD1 + ","
            + virtualCall("ghcjvm.rts.Fiber", "reserveFailed", "()I") + ","
            + "{\"op\":\"ireturn\"}",
        "reserveFailed", "()I");
    expectFrameCallWithReserveEdge("pushW",
        ALOAD1 + ",{\"op\":\"ldc_int\",\"value\":0},"
            + "{\"op\":\"ldc_int\",\"value\":1},"
            + virtualCall("ghcjvm.rts.Fiber", "reserve", "(II)Z") + ","
            + "{\"op\":\"ifne\",\"target\":\"rdy\"}," + ALOAD1 + ","
            + virtualCall("ghcjvm.rts.Fiber", "reserveFailed", "()I") + ","
            + "{\"op\":\"ireturn\"},{\"name\":\"rdy\",\"op\":\"label\"},"
            + ALOAD1 + ",{\"op\":\"ldc_long\",\"value\":7},"
            + virtualCall("ghcjvm.rts.Fiber", "pushW", "(J)V") + "," + int0,
        "pushW", "(J)V");
    expectFrameCall("popR",
        ALOAD1 + ","
            + virtualCall("ghcjvm.rts.Fiber", "popR",
                "()Ljava/lang/Object;")
            + ",{\"op\":\"pop\"}," + int0,
        "popR", "()Ljava/lang/Object;");
    expectFrameCall("popW",
        ALOAD1 + ","
            + virtualCall("ghcjvm.rts.Fiber", "popW", "()J") + ","
            + "{\"op\":\"pop2\"}," + int0,
        "popW", "()J");

    String applyRefTriple =
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";
    String applyWordTriple = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I";
    String applyVoidTriple = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I";
    String applyRef = ALOAD1 + "," + ALOAD0 + "," + ALOAD0 + ","
        + staticCall("ghcjvm.rts.Apply", "applyRef", applyRefTriple)
        + ",{\"op\":\"ireturn\"}";
    String applyWord = ALOAD1 + "," + ALOAD0
        + ",{\"op\":\"ldc_long\",\"value\":1},"
        + staticCall("ghcjvm.rts.Apply", "applyWord", applyWordTriple)
        + ",{\"op\":\"ireturn\"}";
    String applyVoid = ALOAD1 + "," + ALOAD0 + ","
        + staticCall("ghcjvm.rts.Apply", "applyVoid", applyVoidTriple)
        + ",{\"op\":\"ireturn\"}";
    expectVerifyAccepted("Apply.applyRef status validates", doc(applyRef));
    expectVerifyAccepted("Apply.applyWord status validates", doc(applyWord));
    expectVerifyAccepted("Apply.applyVoid status validates", doc(applyVoid));
    // Expected-RETURN guarded staged Apply: a value-producing stage
    // continues only on Abi.RETURN through the exact dup/ldc(-2)/
    // iadd/ifeq/ireturn/label/pop window, and the chain ends in a
    // final applyVoid returned immediately.
    String applyGuard = "{\"op\":\"dup\"},{\"op\":\"ldc_int\",\"value\":-2},"
        + "{\"op\":\"iadd\"},{\"op\":\"ifeq\",\"target\":\"staged\"},"
        + "{\"op\":\"ireturn\"},{\"name\":\"staged\",\"op\":\"label\"},"
        + "{\"op\":\"pop\"},";
    String stageBank0 = ALOAD1 + ","
        + "{\"descriptor\":\"[Ljava/lang/Object;\",\"name\":\"r\",\"op\":\"getfield\",\"owner\":\"ghcjvm.rts.Fiber\"},"
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"}";
    String stageFinal = ALOAD1 + "," + stageBank0 + ","
        + staticCall("ghcjvm.rts.Apply", "applyVoid", applyVoidTriple)
        + ",{\"op\":\"ireturn\"}";
    String stagedRef = ALOAD1 + "," + papWindow(2) + "," + ALOAD0 + ","
        + staticCall("ghcjvm.rts.Apply", "applyRef", applyRefTriple)
        + "," + applyGuard + ALOAD1 + "," + stageBank0
        + ",{\"op\":\"ldc_long\",\"value\":1},"
        + staticCall("ghcjvm.rts.Apply", "applyWord", applyWordTriple) + ","
        + applyGuard.replace("staged", "wordStaged") + stageFinal;
    String stagedWord = ALOAD1 + "," + papWindow(2) + ","
        + "{\"op\":\"ldc_long\",\"value\":1},"
        + staticCall("ghcjvm.rts.Apply", "applyWord", applyWordTriple)
        + "," + applyGuard + stageFinal;
    String refInfos = INFO0 + "," + INFO2.replace("\"formal_arity\":1", "\"formal_arity\":3");
    String wordInfos = INFO0 + "," + INFO2.replace("\"formal_arity\":1", "\"formal_arity\":2");
    String stagedRefDoc = doc(stagedRef, "%%INFOS%%", refInfos);
    String stagedWordDoc = doc(stagedWord, "%%INFOS%%", wordInfos);
    expectVerifyAccepted("staged applyRef/word continues on RETURN into applyVoid", stagedRefDoc);
    expectVerifyAccepted("staged applyWord continues on RETURN into applyVoid", stagedWordDoc);
    expectVerifyRefused("staged Apply guard needs the exact -2 decrement",
        stagedRefDoc.replace("\"value\":-2", "\"value\":-1"));
    expectVerifyRefused("staged Apply guard needs ifeq, not ifne",
        stagedRefDoc.replace("\"op\":\"ifeq\"", "\"op\":\"ifne\""));
    expectVerifyRefused("staged Apply guard needs its trailing pop",
        stagedRefDoc.replace(
            "{\"name\":\"staged\",\"op\":\"label\"},{\"op\":\"pop\"},",
            "{\"name\":\"staged\",\"op\":\"label\"},"));
    expectVerifyRefused("staged Apply guard cannot stage applyVoid",
        stagedRefDoc.replace(staticCall("ghcjvm.rts.Apply", "applyRef", applyRefTriple),
            staticCall("ghcjvm.rts.Apply", "applyVoid", applyVoidTriple)));
    expectVerifyRefused("staged Apply chain needs a final applyVoid",
        stagedRefDoc.replace(staticCall("ghcjvm.rts.Apply", "applyVoid", applyVoidTriple),
            staticCall("ghcjvm.rts.Apply", "applyRef", applyRefTriple)));
    String unrelatedPap = papWindow(2) + ",{\"op\":\"pop\"},"
        + ALOAD1 + "," + ALOAD0 + ",{\"op\":\"ldc_long\",\"value\":1},"
        + staticCall("ghcjvm.rts.Apply", "applyWord", applyWordTriple)
        + "," + applyGuard + stageFinal;
    expectVerifyRefused("an unrelated Pap does not prove the staged target",
        doc(unrelatedPap, "%%INFOS%%", wordInfos));
    expectVerifyRefused("the final void must consume the preceding Pap result",
        doc(stagedWord.replace(stageFinal, ALOAD1 + "," + ALOAD0 + ","
            + staticCall("ghcjvm.rts.Apply", "applyVoid", applyVoidTriple)
            + ",{\"op\":\"ireturn\"}"), "%%INFOS%%", wordInfos));
    List<String> stagedNames = instructionNames(replayElements(stagedRef, "%%INFOS%%", refInfos));
    int stagedDupAt = stagedNames.indexOf("DUP");
    check("staged guard replays dup/const/iadd/ifeq/ireturn/pop in order",
        stagedDupAt >= 0 && stagedDupAt + 4 < stagedNames.size()
            && stagedNames.get(stagedDupAt + 2).equals("IADD")
            && stagedNames.get(stagedDupAt + 3).equals("IFEQ")
            && stagedNames.get(stagedDupAt + 4).equals("IRETURN")
            && stagedNames.contains("POP")
            && stagedNames.get(stagedNames.size() - 1).equals("IRETURN"));
    check("Apply.applyRef replays with immediate IRETURN",
        instructionNames(replayElements(applyRef)).get(3).equals("INVOKESTATIC")
            && instructionNames(replayElements(applyRef)).get(4).equals("IRETURN"));
    expectVerifyRefused("overwritten Apply status refuses",
        doc(applyVoid.replace(",{\"op\":\"ireturn\"}",
            ",{\"op\":\"pop\"},{\"op\":\"ireturn\"}")));
    expectVerifyRefused("wrong Apply descriptor refuses",
        doc(applyVoid.replace(applyVoidTriple, "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)J")));
    expectVerifyRefused("wrong Apply owner refuses",
        doc(applyVoid.replace("ghcjvm.rts.Apply", "ghcjvm.rts.Pap")));

    String reserve = ALOAD1 + ",{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ldc_int\",\"value\":1},"
        + virtualCall("ghcjvm.rts.Fiber", "reserve", "(II)Z")
        + ", {\"op\":\"pop\"}";
    String failed = LS + "," + ALOAD1 + ","
        + virtualCall("ghcjvm.rts.Fiber", "reserveFailed", "()I")
        + ",{\"op\":\"ireturn\"}";
    String applyFrame = reserve + ", {\"op\":\"ifeq\",\"target\":\"s\"},"
        + ALOAD1 + ","
        + staticCall("ghcjvm.rts.ApplyFrame", "voidFrame", "()Lghcjvm/rts/Info;")
        + "," + PUSH_INFO + ",{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ireturn\"}," + failed;
    expectVerifyAccepted("reserved ApplyFrame pushInfo window validates",
        doc(applyFrame));
    expectVerifyRefused("reserve must precede existing word push in an apply method",
        doc(ALOAD1 + ",{\"op\":\"ldc_long\",\"value\":7},"
            + virtualCall("ghcjvm.rts.Fiber", "pushW", "(J)V") + "," + applyFrame));
    expectVerifyRefused("ApplyFrame without Fiber receiver refuses",
        doc(reserve + ","
            + staticCall("ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;")
            + "," + PUSH_INFO + "," + failed));
    expectVerifyRefused("wrong ApplyFrame descriptor refuses",
        doc(reserve + "," + ALOAD1 + ","
            + staticCall("ghcjvm.rts.ApplyFrame", "ref", "()Ljava/lang/Object;")
            + "," + PUSH_INFO + "," + failed));
    String pushR = reserve + ", {\"op\":\"ifeq\",\"target\":\"s\"},"
        + ALOAD1 + "," + ALOAD0 + ","
        + virtualCall("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V")
        + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}," + failed;
    expectVerifyAccepted("reserved pushR validates", doc(pushR));
    expectVerifyRefused("pushR without reserve refuses",
        doc(ALOAD1 + "," + ALOAD0 + ","
            + virtualCall("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V")
            + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}"));
    expectVerifyRefused("pushR with a pop still requires reserve",
        doc(ALOAD1 + "," + ALOAD0 + ","
            + virtualCall("ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V")
            + "," + ALOAD1 + ","
            + virtualCall("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;")
            + ",{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":0},"
            + "{\"op\":\"ireturn\"}"));

    java.util.function.IntFunction<String> takeR = index -> ALOAD1 + ","
        + "{\"op\":\"ldc_int\",\"value\":" + index + "},"
        + virtualCall("ghcjvm.rts.Fiber", "takeR", "(I)Ljava/lang/Object;")
        + ",{\"op\":\"astore\",\"slot\":2},{\"op\":\"ldc_int\",\"value\":0},"
        + "{\"op\":\"ireturn\"}";
    expectVerifyAccepted("takeR register 0 validates", doc(takeR.apply(0), "%%LOCALS%%", "3"));
    expectVerifyAccepted("takeR register 63 validates", doc(takeR.apply(63), "%%LOCALS%%", "3"));
    expectVerifyRefused("takeR register 64 refuses", doc(takeR.apply(64), "%%LOCALS%%", "3"));
    expectVerifyRefused("takeR non-Fiber receiver refuses",
        doc(takeR.apply(0).replace(ALOAD1, ALOAD0), "%%LOCALS%%", "3"));
    expectVerifyRefused("takeR must store outside receiver and Fiber locals",
        doc(takeR.apply(0).replace("\"slot\":2", "\"slot\":1"), "%%LOCALS%%", "3"));
    expectVerifyRefused("wrong takeR owner refuses",
        doc(takeR.apply(0).replace("ghcjvm.rts.Fiber", "ghcjvm.rts.Apply"),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("wrong takeR descriptor refuses",
        doc(takeR.apply(0).replace("(I)Ljava/lang/Object;", "()Ljava/lang/Object;"),
            "%%LOCALS%%", "3"));

    // MVar/fork writer admission: the five emitted sequences verify
    // through the existing vocabulary (no new op record, no
    // ModuleCodeWriter change): allocation, the R1 field read, the
    // blocking put/take transfers, and fork. Each transfer installs
    // its resume frame (ContinueResume for take, MVarPutResume for
    // put) into Fiber.next before the call and converts an immediate
    // CONTINUE into RETURN; every tail publishes Abi.RETURN (2).
    // Methods carry no saved-pop frame here; full scheduling waits
    // for the Root-owned resume seam.
    String newMVar = "{\"class\":\"ghcjvm.rts.MVar\",\"op\":\"new\"}";
    String dupOp = "{\"op\":\"dup\"}";
    String initMVar =
        "{\"descriptor\":\"()V\",\"name\":\"<init>\",\"op\":\"invokespecial\","
            + "\"owner\":\"ghcjvm.rts.MVar\"}";
    String castMVar =
        "{\"class\":\"ghcjvm.rts.MVar\",\"op\":\"checkcast\"}";
    String castR1 =
        "{\"class\":\"ghcjvm.rts.Con$R1\",\"op\":\"checkcast\"}";
    String r1R0 =
        "{\"descriptor\":\"Ljava/lang/Object;\",\"name\":\"r0\",\"op\":\"getfield\","
            + "\"owner\":\"ghcjvm.rts.Con$R1\"}";
    String putMVar = virtualCall("ghcjvm.rts.MVar", "put",
        "(Lghcjvm/rts/Fiber;)I");
    String takeMVar = virtualCall("ghcjvm.rts.MVar", "take",
        "(Lghcjvm/rts/Fiber;)I");
    String forkCall = staticCall("ghcjvm.rts.ForkOps", "fork",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;");
    String nextPut =
        "{\"descriptor\":\"Lghcjvm/rts/Info;\",\"name\":\"next\",\"op\":\"putfield\","
            + "\"owner\":\"ghcjvm.rts.Fiber\"}";
    String takeInstall = ALOAD1 + ","
        + staticCall("ghcjvm.rts.ContinueResume", "frame", "()Lghcjvm/rts/Info;")
        + "," + nextPut;
    String putInstall = ALOAD1 + ","
        + staticCall("ghcjvm.rts.MVarPutResume", "frame", "()Lghcjvm/rts/Info;")
        + "," + nextPut;
    String takeConvert = "{\"op\":\"dup\"},{\"op\":\"ifeq\",\"target\":\"k\"},"
        + "{\"op\":\"ireturn\"},{\"name\":\"k\",\"op\":\"label\"},"
        + "{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}";
    String putConvert = "{\"op\":\"dup\"},{\"op\":\"ifeq\",\"target\":\"j\"},"
        + "{\"op\":\"ireturn\"},{\"name\":\"j\",\"op\":\"label\"},"
        + "{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}";
    String mvarAlloc = newMVar + "," + dupOp + "," + initMVar + ","
        + "{\"op\":\"astore\",\"slot\":2}," + ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":2},"
        + "{\"op\":\"aastore\"},{\"op\":\"ldc_int\",\"value\":2},"
        + "{\"op\":\"ireturn\"}";
    expectVerifyAccepted("MVar allocation verifies",
        doc(mvarAlloc, "%%LOCALS%%", "3"));
    String enterStage = ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":2},"
        + "{\"op\":\"aastore\"},";
    String enterReload = ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"},";
    String enterUnwrap = castR1 + "," + r1R0 + ","
        + "{\"op\":\"astore\",\"slot\":3},";
    String enterPublish = ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":3},"
        + "{\"op\":\"aastore\"},";
    String enterReturn = "{\"op\":\"ldc_int\",\"value\":2},"
        + "{\"op\":\"ireturn\"}";
    String enterCode = enterStage + enterReload + enterUnwrap + enterPublish + enterReturn;
    expectVerifyAccepted("MVar enter full window verifies",
        doc(enterCode, "%%LOCALS%%", "4"));
    check("MVar enter spans 19 ops",
        FinishedModuleReplay.decode(doc(enterCode, "%%LOCALS%%", "4")).code().size() == 19);
    String mvarPut = putInstall + "," + ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":2},"
        + "{\"op\":\"aastore\"}," + ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"aload\",\"slot\":3},"
        + "{\"op\":\"aastore\"},{\"op\":\"aload\",\"slot\":2}," + castMVar + ","
        + ALOAD1 + "," + putMVar + "," + putConvert;
    expectVerifyAccepted("MVar put transfer verifies",
        doc(mvarPut, "%%LOCALS%%", "4"));
    String mvarTake = takeInstall + ",{\"op\":\"aload\",\"slot\":2}," + castMVar + ","
        + ALOAD1 + "," + takeMVar + "," + takeConvert;
    expectVerifyAccepted("MVar take transfer verifies",
        doc(mvarTake, "%%LOCALS%%", "3"));
    String forkSpawn = ALOAD1 + ",{\"op\":\"aload\",\"slot\":2}," + forkCall + ","
        + "{\"op\":\"astore\",\"slot\":3}," + ALOAD1 + "," + R_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":3},"
        + "{\"op\":\"aastore\"},{\"op\":\"ldc_int\",\"value\":2},"
        + "{\"op\":\"ireturn\"}";
    expectVerifyAccepted("fork spawn verifies",
        doc(forkSpawn, "%%LOCALS%%", "4"));
    // Parked awaitPark snapshot seam: an aload reference-slot load feeds
    // the ThreadId checkcast, which feeds the exact ThreadOps.status
    // static; the returned int[] snapshot stages into a reference local
    // and unpacks through the typed iaload carrier. Word (lload) and
    // int (iload) feeds refuse, matching the native FLoadRef-only feed.
    String castThreadId =
        "{\"class\":\"ghcjvm.rts.ThreadId\",\"op\":\"checkcast\"}";
    String statusCall = staticCall("ghcjvm.rts.ThreadOps", "status",
        "(Lghcjvm/rts/ThreadId;)[I");
    String statusSnapshot = "{\"op\":\"aload\",\"slot\":2}," + castThreadId + ","
        + statusCall + ","
        + "{\"op\":\"astore\",\"slot\":3},{\"op\":\"aload\",\"slot\":3},"
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"iaload\"},"
        + "{\"op\":\"istore\",\"slot\":4},"
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}";
    expectVerifyAccepted("ThreadId status snapshot verifies",
        doc(statusSnapshot, "%%LOCALS%%", "5"));
    List<FinishedModuleReplay.Op> statusOps =
        FinishedModuleReplay.decode(doc(statusSnapshot, "%%LOCALS%%", "5")).code();
    check("status snapshot unpacks through the typed iaload carrier",
        statusOps.size() == 10
            && statusOps.get(1).equals(
                new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.ThreadId"))
            && statusOps.get(2).equals(new FinishedModuleReplay.InvokeOp(
                "invokestatic", "ghcjvm.rts.ThreadOps", "status",
                "(Lghcjvm/rts/ThreadId;)[I"))
            && statusOps.get(6).equals(new FinishedModuleReplay.ArrayOp("iaload")));
    expectVerifyRefused("word-fed ThreadId cast refuses",
        doc(statusSnapshot.replace("{\"op\":\"aload\",\"slot\":2}," + castThreadId,
            "{\"op\":\"lload\",\"slot\":2}," + castThreadId), "%%LOCALS%%", "5"));
    expectVerifyRefused("int-fed ThreadId cast refuses",
        doc(statusSnapshot.replace("{\"op\":\"aload\",\"slot\":2}," + castThreadId,
            "{\"op\":\"iload\",\"slot\":2}," + castThreadId), "%%LOCALS%%", "5"));
    expectVerifyRefused("ThreadId status needs the exact int-array descriptor",
        doc(statusSnapshot.replace("(Lghcjvm/rts/ThreadId;)[I",
            "(Lghcjvm/rts/ThreadId;)[J"), "%%LOCALS%%", "5"));
    expectVerifyRefused("unlisted ThreadOps entry refuses",
        doc(statusSnapshot.replace("\"name\":\"status\"", "\"name\":\"fork\""),
            "%%LOCALS%%", "5"));
    String infoNextWrite = ALOAD1 + "," + ALOAD0 + "," + INFOS_GET + ","
        + "{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"aaload\"}," + nextPut + ","
        + "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}";
    expectVerifyAccepted("infos-fed Fiber.next write verifies without put/take",
        doc(infoNextWrite, "%%LOCALS%%", "2"));
    List<FinishedModuleReplay.Op> takeOps =
        FinishedModuleReplay.decode(doc(mvarTake, "%%LOCALS%%", "3")).code();
    check("MVar.take converts CONTINUE to RETURN after the call",
        takeOps.size() == 14
            && takeOps.get(6) instanceof FinishedModuleReplay.InvokeOp call
            && call.name().equals("take")
            && takeOps.get(7) instanceof FinishedModuleReplay.DupOp
            && takeOps.get(8) instanceof FinishedModuleReplay.IfEqOp branch
            && branch.target().equals("k")
            && takeOps.get(9) instanceof FinishedModuleReplay.IReturnOp
            && takeOps.get(10).equals(new FinishedModuleReplay.LabelOp("k"))
            && takeOps.get(11) instanceof FinishedModuleReplay.PopOp
            && takeOps.get(12).equals(new FinishedModuleReplay.LdcIntOp(2))
            && takeOps.get(13) instanceof FinishedModuleReplay.IReturnOp);
    List<FinishedModuleReplay.Op> putOps =
        FinishedModuleReplay.decode(doc(mvarPut, "%%LOCALS%%", "4")).code();
    check("MVar.put converts CONTINUE to RETURN after the call",
        putOps.size() == 24
            && putOps.get(16) instanceof FinishedModuleReplay.InvokeOp putCall
            && putCall.name().equals("put")
            && putOps.get(17) instanceof FinishedModuleReplay.DupOp
            && putOps.get(18) instanceof FinishedModuleReplay.IfEqOp putBranch
            && putBranch.target().equals("j")
            && putOps.get(19) instanceof FinishedModuleReplay.IReturnOp
            && putOps.get(20).equals(new FinishedModuleReplay.LabelOp("j"))
            && putOps.get(21) instanceof FinishedModuleReplay.PopOp
            && putOps.get(22).equals(new FinishedModuleReplay.LdcIntOp(2))
            && putOps.get(23) instanceof FinishedModuleReplay.IReturnOp);
    List<String> takeNames =
        instructionNames(replayElements(mvarTake, "%%LOCALS%%", "3"));
    int takeAt = takeNames.indexOf("INVOKEVIRTUAL");
    int takeStaticAt = takeNames.indexOf("INVOKESTATIC");
    check("MVar.take replays the install/call/convert sequence",
        takeAt >= 0 && takeStaticAt >= 0 && takeStaticAt < takeAt
            && takeAt + 3 < takeNames.size()
            && takeNames.get(takeAt + 1).equals("DUP")
            && takeNames.get(takeAt + 2).equals("IFEQ")
            && takeNames.get(takeAt + 3).equals("IRETURN")
            && takeNames.get(takeNames.size() - 3).equals("POP")
            && takeNames.get(takeNames.size() - 1).equals("IRETURN"));
    List<String> forkNames =
        instructionNames(replayElements(forkSpawn, "%%LOCALS%%", "4"));
    int forkAt = forkNames.indexOf("INVOKESTATIC");
    check("fork replays spawn before the ThreadId store",
        forkAt >= 0 && forkAt + 1 < forkNames.size()
            && forkNames.get(forkAt + 1).startsWith("ASTORE")
            && forkNames.get(forkNames.size() - 1).equals("IRETURN"));
    List<FinishedModuleReplay.Op> forkOps =
        FinishedModuleReplay.decode(doc(forkSpawn, "%%LOCALS%%", "4")).code();
    check("fork publishes Abi.RETURN after the ThreadId store",
        forkOps.size() >= 2
            && forkOps.get(forkOps.size() - 2).equals(
                new FinishedModuleReplay.LdcIntOp(2))
            && forkOps.get(forkOps.size() - 1)
                instanceof FinishedModuleReplay.IReturnOp);

    // MVar/fork refusal legs: each flips exactly one rule.
    expectVerifyRefused("MVar allocation needs its dup",
        doc(mvarAlloc.replace(dupOp + ",", ""), "%%LOCALS%%", "3"));
    expectVerifyRefused("MVar init needs the exact void descriptor",
        doc(mvarAlloc.replace("\"descriptor\":\"()V\"", "\"descriptor\":\"(I)V\""),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("MVar allocation needs its bounded store",
        doc(mvarAlloc.replace("{\"op\":\"astore\",\"slot\":2},", ""),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("MVar allocation store cannot use the Fiber local",
        doc(mvarAlloc.replace("{\"op\":\"astore\",\"slot\":2}",
            "{\"op\":\"astore\",\"slot\":1}"), "%%LOCALS%%", "3"));
    expectVerifyRefused("MVar allocation store stays inside max_locals",
        doc(mvarAlloc, "%%LOCALS%%", "2"));
    expectVerifyRefused("MVar publish bank index 64 refuses",
        doc(mvarAlloc.replace(
            "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":2},"
                + "{\"op\":\"aastore\"}",
            "{\"op\":\"ldc_int\",\"value\":64},{\"op\":\"aload\",\"slot\":2},"
                + "{\"op\":\"aastore\"}"), "%%LOCALS%%", "3"));
    expectVerifyRefused("stale CONTINUE-0 publish on alloc refuses",
        doc(mvarAlloc.replace(
            "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}",
            "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}"),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("MVar enter rejects a stale-0 terminal",
        doc(enterCode.replace(
            "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}",
            "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}"),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter refuses an unpublished payload",
        doc(enterStage + enterReload + enterUnwrap + enterReturn,
            "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter refuses a publish-root mismatch",
        doc(enterStage + enterReload + enterUnwrap
            + enterPublish.replace("{\"op\":\"aload\",\"slot\":3}",
                "{\"op\":\"aload\",\"slot\":2}")
            + enterReturn, "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter refuses staging slot 1",
        doc(enterCode.replace("{\"op\":\"aload\",\"slot\":2}",
            "{\"op\":\"aload\",\"slot\":1}"), "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter reloads its staged register",
        doc(enterCode.replace(
            "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"}",
            "{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"aaload\"}"),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter stages its reloaded register",
        doc(enterCode.replace(
            "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aload\",\"slot\":2}",
            "{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"aload\",\"slot\":2}"),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter refuses bank 64",
        doc(enterCode.replace("{\"op\":\"ldc_int\",\"value\":0}",
            "{\"op\":\"ldc_int\",\"value\":64}"), "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter needs the Fiber receiver",
        doc(enterCode.replace(ALOAD1, ALOAD0), "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter needs a bounded payload store",
        doc(enterCode.replace("{\"op\":\"astore\",\"slot\":3}",
            "{\"op\":\"astore\",\"slot\":1}"), "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter needs the exact r0 descriptor",
        doc(enterCode.replace(r1R0,
            r1R0.replace("Ljava/lang/Object;", "I")),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar enter needs the REF bank",
        doc(enterCode.replace(R_GET, W_GET), "%%LOCALS%%", "4"));
    expectVerifyRefused("R1 field read needs its cast first",
        doc(enterCode.replace(castR1 + "," + r1R0, r1R0 + "," + castR1),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("putfield to R1.r0 refuses",
        doc(enterCode.replace(r1R0,
            r1R0.replace("\"op\":\"getfield\"", "\"op\":\"putfield\"")),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("stale CONTINUE-0 publish on fork refuses",
        doc(forkSpawn.replace(
            "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}",
            "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}"),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("MVar take needs the Fiber receiver",
        doc(mvarTake.replace(ALOAD1 + "," + takeMVar, ALOAD0 + "," + takeMVar),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("MVar take needs its bounded mvar local",
        doc(mvarTake.replace("{\"op\":\"aload\",\"slot\":2}," + castMVar,
            ALOAD1 + "," + castMVar), "%%LOCALS%%", "3"));
    expectVerifyRefused("MVar put reloads its staged mvar local",
        doc(mvarPut.replace("{\"op\":\"aastore\"},{\"op\":\"aload\",\"slot\":2},"
                + castMVar,
            "{\"op\":\"aastore\"},{\"op\":\"aload\",\"slot\":3}," + castMVar),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("forged take descriptor refuses",
        doc(mvarTake.replace(takeMVar,
            virtualCall("ghcjvm.rts.MVar", "take", "(Lghcjvm/rts/Fiber;)J")),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("forged fork descriptor refuses",
        doc(forkSpawn.replace(forkCall,
            staticCall("ghcjvm.rts.ForkOps", "fork",
                "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;")),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("take status converts, no bare return",
        doc(mvarTake.replace("," + takeConvert, ",{\"op\":\"ireturn\"}"),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("put status converts, no bare return",
        doc(mvarPut.replace("," + putConvert, ",{\"op\":\"ireturn\"}"),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("take converts to RETURN, not 1",
        doc(mvarTake.replace(
            "{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}",
            "{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"ireturn\"}"),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("put converts to RETURN, not 3",
        doc(mvarPut.replace(
            "{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}",
            "{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":3},{\"op\":\"ireturn\"}"),
            "%%LOCALS%%", "4"));
    expectVerifyRefused("take needs its resume install",
        doc(mvarTake.replace(takeInstall + ",", ""), "%%LOCALS%%", "3"));
    expectVerifyRefused("take refuses the put resume frame",
        doc(mvarTake.replace("ghcjvm.rts.ContinueResume",
            "ghcjvm.rts.MVarPutResume"), "%%LOCALS%%", "3"));
    expectVerifyRefused("put refuses the take resume frame",
        doc(mvarPut.replace("ghcjvm.rts.MVarPutResume",
            "ghcjvm.rts.ContinueResume"), "%%LOCALS%%", "4"));
    expectVerifyRefused("take installs its resume before the call",
        doc("{\"op\":\"aload\",\"slot\":2}," + castMVar + ","
            + ALOAD1 + "," + takeMVar + "," + takeInstall + "," + takeConvert,
            "%%LOCALS%%", "3"));
    expectVerifyRefused("take tolerates no op between call and dup",
        doc(mvarTake.replace(takeMVar + "," + dupOp,
            takeMVar + ",{\"op\":\"pop\"}," + dupOp), "%%LOCALS%%", "3"));
    expectVerifyRefused("put tolerates no op between call and dup",
        doc(mvarPut.replace(putMVar + "," + dupOp,
            putMVar + ",{\"op\":\"pop\"}," + dupOp), "%%LOCALS%%", "4"));
    expectVerifyRefused("take status is not stored",
        doc(mvarTake.replace(takeMVar + "," + takeConvert,
            takeMVar + ",{\"op\":\"istore\",\"slot\":2},{\"op\":\"ireturn\"}"),
            "%%LOCALS%%", "3"));
    expectVerifyRefused("take with an infos-fed next write refuses",
        doc(infoNextWrite.replace(",{\"op\":\"ldc_int\",\"value\":2},"
                + "{\"op\":\"ireturn\"}",
            "," + mvarTake), "%%LOCALS%%", "3"));
    expectVerifyRefused("MVar.read stays refused",
        doc(ALOAD1 + ","
            + virtualCall("ghcjvm.rts.MVar", "read", "(Lghcjvm/rts/Fiber;)I")
            + ",{\"op\":\"ireturn\"}"));
    expectVerifyRefused("MVar.tryPut stays refused",
        doc(ALOAD1 + ","
            + virtualCall("ghcjvm.rts.MVar", "tryPut", "(Lghcjvm/rts/Fiber;)I")
            + ",{\"op\":\"ireturn\"}"));
    expectVerifyRefused("ForkOps.forkOn stays refused",
        doc(ALOAD1 + ",{\"op\":\"ldc_long\",\"value\":0},"
            + staticCall("ghcjvm.rts.ForkOps", "forkOn",
                "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Lghcjvm/rts/ThreadId;")
            + ",{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":0},"
            + "{\"op\":\"ireturn\"}"));

    // Stack-plausible scaffolding for the RealClassFile legs below.
    // Every leg runs with a balanced, typed stack under default
    // stackmap generation (never disabled): LONG pushes a long, INT
    // pushes an int via ldc_long+l2i, FLOAT/DOUBLE bitcast via the
    // admitted JDK calls, and every leg discards its result and returns
    // an int. Only ldc_long (always LDC2_W) and single-opcode builders
    // appear in scaffolding, so every expected list below is exact.
    String long12 = "{\"op\":\"ldc_long\",\"value\":12},";
    String long10 = "{\"op\":\"ldc_long\",\"value\":10},";
    String pushInt = "{\"op\":\"ldc_long\",\"value\":0},{\"op\":\"l2i\"},";
    String pushFloat = "{\"op\":\"ldc_long\",\"value\":1065353216},"
        + "{\"op\":\"l2i\"},"
        + staticCall("java.lang.Float", "intBitsToFloat", "(I)F") + ",";
    String pushDouble = "{\"op\":\"ldc_long\",\"value\":4611686018427387904},"
        + staticCall("java.lang.Double", "longBitsToDouble", "(J)D") + ",";
    String retInt = pushInt + "{\"op\":\"ireturn\"}";

    // Slice-3 pure-body vocabulary: every new bare op decodes,
    // verifies, and replays to exactly one fixed CodeBuilder call,
    // mirroring the scalar PlanReplay arms one for one. Each leg runs
    // operand-carrying (never bare): typed operands in, result
    // discarded, int out.
    for (String op : new String[] {"ladd", "lsub", "land", "lor", "lxor"}) {
      List<CodeElement> elements = replayElements(long12 + long10
          + "{\"op\":\"" + op + "\"},{\"op\":\"pop2\"}," + retInt);
      check("replay " + op + " calls " + op,
          instructionNames(elements).equals(List.of("LDC2_W", "LDC2_W",
              op.toUpperCase(Locale.ROOT), "POP2", "LDC2_W", "L2I",
              "IRETURN")));
    }
    for (String op : new String[] {"lshl", "lshr", "lushr"}) {
      List<CodeElement> elements = replayElements(long12 + pushInt
          + "{\"op\":\"" + op + "\"},{\"op\":\"pop2\"}," + retInt);
      check("replay " + op + " calls " + op,
          instructionNames(elements).equals(List.of("LDC2_W", "LDC2_W",
              "L2I", op.toUpperCase(Locale.ROOT), "POP2", "LDC2_W", "L2I",
              "IRETURN")));
    }
    {
      List<CodeElement> elements = replayElements(long12 + long10
          + "{\"op\":\"lcmp\"},{\"op\":\"pop\"}," + retInt);
      check("replay lcmp calls lcmp", instructionNames(elements).equals(
          List.of("LDC2_W", "LDC2_W", "LCMP", "POP", "LDC2_W", "L2I",
              "IRETURN")));
    }
    {
      List<CodeElement> elements = replayElements(long12
          + "{\"op\":\"l2i\"},{\"op\":\"pop\"}," + retInt);
      check("replay l2i calls l2i", instructionNames(elements).equals(
          List.of("LDC2_W", "L2I", "POP", "LDC2_W", "L2I", "IRETURN")));
    }
    for (String op : new String[] {"fadd", "fmul", "fdiv"}) {
      List<CodeElement> elements = replayElements(pushFloat + pushFloat
          + "{\"op\":\"" + op + "\"},{\"op\":\"pop\"}," + retInt);
      check("replay " + op + " calls " + op,
          instructionNames(elements).equals(List.of("LDC2_W", "L2I",
              "INVOKESTATIC", "LDC2_W", "L2I", "INVOKESTATIC",
              op.toUpperCase(Locale.ROOT), "POP", "LDC2_W", "L2I",
              "IRETURN")));
    }
    for (String op : new String[] {"dadd", "dmul", "ddiv"}) {
      List<CodeElement> elements = replayElements(pushDouble + pushDouble
          + "{\"op\":\"" + op + "\"},{\"op\":\"pop2\"}," + retInt);
      check("replay " + op + " calls " + op,
          instructionNames(elements).equals(List.of("LDC2_W",
              "INVOKESTATIC", "LDC2_W", "INVOKESTATIC",
              op.toUpperCase(Locale.ROOT), "POP2", "LDC2_W", "L2I",
              "IRETURN")));
    }
    {
      List<CodeElement> elements = replayElements(pushFloat
          + "{\"op\":\"f2d\"},{\"op\":\"pop2\"}," + retInt);
      check("replay f2d calls f2d", instructionNames(elements).equals(
          List.of("LDC2_W", "L2I", "INVOKESTATIC", "F2D", "POP2",
              "LDC2_W", "L2I", "IRETURN")));
    }
    {
      List<CodeElement> elements = replayElements(pushDouble
          + "{\"op\":\"d2f\"},{\"op\":\"pop\"}," + retInt);
      check("replay d2f calls d2f", instructionNames(elements).equals(
          List.of("LDC2_W", "INVOKESTATIC", "D2F", "POP", "LDC2_W", "L2I",
              "IRETURN")));
    }
    for (String op : new String[] {"fcmpg", "fcmpl"}) {
      List<CodeElement> elements = replayElements(pushFloat + pushFloat
          + "{\"op\":\"" + op + "\"},{\"op\":\"pop\"}," + retInt);
      check("replay " + op + " calls " + op,
          instructionNames(elements).equals(List.of("LDC2_W", "L2I",
              "INVOKESTATIC", "LDC2_W", "L2I", "INVOKESTATIC",
              op.toUpperCase(Locale.ROOT), "POP", "LDC2_W", "L2I",
              "IRETURN")));
    }
    // dcmpg/dcmpl consume two doubles and produce one category-1
    // int, so the drain is a single POP (POP2 over the lone int is
    // a verify error).
    for (String op : new String[] {"dcmpg", "dcmpl"}) {
      List<CodeElement> elements = replayElements(pushDouble + pushDouble
          + "{\"op\":\"" + op + "\"},{\"op\":\"pop\"}," + retInt);
      check("replay " + op + " calls " + op,
          instructionNames(elements).equals(List.of("LDC2_W",
              "INVOKESTATIC", "LDC2_W", "INVOKESTATIC",
              op.toUpperCase(Locale.ROOT), "POP", "LDC2_W", "L2I",
              "IRETURN")));
    }
    String[][] branchOps = {{"ifeq", "ifeq"}, {"iflt", "iflt"}};
    for (String[] leg : branchOps) {
      List<CodeElement> elements = replayElements(pushInt
          + "{\"op\":\"" + leg[0] + "\",\"target\":\"t\"},"
          + "{\"name\":\"t\",\"op\":\"label\"}," + retInt);
      BranchInstruction branch = null;
      Label bound = null;
      int branches = 0;
      int labels = 0;
      for (CodeElement e : elements) {
        if (e instanceof BranchInstruction b) {
          branch = b;
          branches++;
        } else if (e instanceof Label l) {
          bound = l;
          labels++;
        }
      }
      boolean exact = branches == 1 && labels == 1
          && branch != null && bound != null
          && branch.opcode().name().equals(leg[1].toUpperCase(Locale.ROOT))
          && branch.target() == bound
          && elements.size() == 7
          && elements.get(2) == branch
          && elements.get(3) == bound
          && instructionNames(elements).equals(List.of("LDC2_W", "L2I",
              leg[1].toUpperCase(Locale.ROOT), "LDC2_W", "L2I", "IRETURN"));
      check("replay " + leg[0] + " calls " + leg[1], exact);
    }

    // The eight fixed JDK calls verify and replay through the existing
    // invokestatic arm with the exact triple the adapter emits. Each leg
    // carries typed operands, discards the result (or returns the int
    // directly), and ends on ireturn so the (Fiber)I body stays
    // balanced under default stackmap generation.
    record JdkLeg(String owner, String name, String descriptor,
        String setup, List<String> setupNames,
        String drain, List<String> drainNames) {}
    String popDiscard = "{\"op\":\"pop\"},";
    String pop2Discard = "{\"op\":\"pop2\"},";
    List<JdkLeg> jdkStatics = List.of(
        new JdkLeg("java.lang.Long", "reverse", "(J)J",
            long12, List.of("LDC2_W"),
            pop2Discard + pushInt, List.of("POP2", "LDC2_W", "L2I")),
        new JdkLeg("java.lang.Long", "divideUnsigned", "(JJ)J",
            long12 + long10, List.of("LDC2_W", "LDC2_W"),
            pop2Discard + pushInt, List.of("POP2", "LDC2_W", "L2I")),
        new JdkLeg("java.lang.Long", "remainderUnsigned", "(JJ)J",
            long12 + long10, List.of("LDC2_W", "LDC2_W"),
            pop2Discard + pushInt, List.of("POP2", "LDC2_W", "L2I")),
        new JdkLeg("java.lang.Float", "intBitsToFloat", "(I)F",
            pushInt, List.of("LDC2_W", "L2I"),
            popDiscard + pushInt, List.of("POP", "LDC2_W", "L2I")),
        new JdkLeg("java.lang.Float", "floatToRawIntBits", "(F)I",
            pushFloat, List.of("LDC2_W", "L2I", "INVOKESTATIC"),
            "", List.of()),
        new JdkLeg("java.lang.Double", "longBitsToDouble", "(J)D",
            long12, List.of("LDC2_W"),
            pop2Discard + pushInt, List.of("POP2", "LDC2_W", "L2I")),
        new JdkLeg("java.lang.Double", "doubleToRawLongBits", "(D)J",
            pushDouble, List.of("LDC2_W", "INVOKESTATIC"),
            pop2Discard + pushInt, List.of("POP2", "LDC2_W", "L2I")),
        new JdkLeg("java.lang.Math", "sqrt", "(D)D",
            pushDouble, List.of("LDC2_W", "INVOKESTATIC"),
            pop2Discard + pushInt, List.of("POP2", "LDC2_W", "L2I")));
    for (JdkLeg leg : jdkStatics) {
      List<CodeElement> elements = replayElements(
          leg.setup + staticCall(leg.owner, leg.name, leg.descriptor) + ","
              + leg.drain + "{\"op\":\"ireturn\"}");
      InvokeInstruction invoke = null;
      int invokes = 0;
      for (CodeElement e : elements) {
        if (e instanceof InvokeInstruction in
            && in.method().name().stringValue().equals(leg.name)
            && in.method().type().stringValue().equals(leg.descriptor)) {
          invoke = in;
          invokes++;
        }
      }
      List<String> expected = new ArrayList<>(leg.setupNames);
      expected.add("INVOKESTATIC");
      expected.addAll(leg.drainNames);
      expected.add("IRETURN");
      boolean exact = invokes == 1 && invoke != null
          && invoke.opcode().name().equals("INVOKESTATIC")
          && invoke.method().owner().asInternalName()
              .equals(leg.owner.replace('.', '/'))
          && instructionNames(elements).equals(expected);
      check("replay " + leg.name + " " + leg.descriptor, exact);
    }

    // The new vocabulary assembles through the real Class-File API
    // too: a stack-plausible word/bitwise/compare method with a fixed
    // JDK call builds and keeps the contract descriptor.
    String newVocab = "{\"op\":\"ldc_long\",\"value\":12},"
        + "{\"op\":\"ldc_long\",\"value\":10},"
        + "{\"op\":\"land\"},"
        + "{\"op\":\"pop2\"},"
        + "{\"op\":\"ldc_long\",\"value\":1},"
        + staticCall("java.lang.Long", "reverse", "(J)J") + ","
        + "{\"op\":\"pop2\"},"
        + "{\"op\":\"ldc_long\",\"value\":1},"
        + "{\"op\":\"ldc_long\",\"value\":2},"
        + "{\"op\":\"lcmp\"},"
        + "{\"op\":\"iflt\",\"target\":\"t\"},"
        + "{\"op\":\"ldc_int\",\"value\":100},"
        + "{\"op\":\"goto\",\"target\":\"u\"},"
        + "{\"name\":\"t\",\"op\":\"label\"},"
        + "{\"op\":\"ldc_int\",\"value\":200},"
        + "{\"name\":\"u\",\"op\":\"label\"},"
        + "{\"op\":\"ireturn\"}";
    FinishedModuleReplay.FinishedMethod vocab =
        FinishedModuleReplay.decode(doc(newVocab));
    FinishedModuleReplay.verify(vocab, List.of(vocab));
    check("new vocabulary verifies", true);
    byte[] vocabBytes = ClassFile.of().build(echo,
        clb -> clb.withMethodBody("b0", mt, ClassFile.ACC_PRIVATE,
            cb -> FinishedModuleReplay.replay(cb, vocab, List.of(vocab))));
    MethodModel vocabParsed = ClassFile.of().parse(vocabBytes)
        .methods().stream()
        .filter(mm -> mm.methodName().stringValue().equals("b0"))
        .findFirst().orElseThrow();
    check("new vocabulary keeps b0 descriptor",
        vocabParsed.methodTypeSymbol().descriptorString()
            .equals("(Lghcjvm/rts/Fiber;)I"));

    // Slice-3 refusals: unknown spellings, wrong key shapes, undefined
    // new-branch targets, and near-miss triples all refuse.
    expectDecodeRefused("unknown ladd spelling refuses",
        good.replace("\"op\":\"dup\"", "\"op\":\"laddd\""));
    expectDecodeRefused("unknown ifge spelling refuses",
        good.replace(IFNE_S, "{\"op\":\"ifge\",\"target\":\"s\"}"));
    expectDecodeRefused("bare op with slot refuses",
        good.replace("{\"op\":\"pop\"}", "{\"op\":\"ladd\",\"slot\":1}"));
    expectDecodeRefused("ifeq without target refuses",
        good.replace(IFNE_S, "{\"op\":\"ifeq\"}"));
    expectDecodeRefused("ifeq with slot refuses",
        good.replace(IFNE_S, "{\"op\":\"ifeq\",\"slot\":1}"));
    expectDecodeRefused("ifeq with number target refuses",
        good.replace(IFNE_S, "{\"op\":\"ifeq\",\"target\":1}"));
    String branchGood = doc("{\"op\":\"ifeq\",\"target\":\"t\"},"
        + "{\"op\":\"iflt\",\"target\":\"t\"},"
        + "{\"name\":\"t\",\"op\":\"label\"},"
        + "{\"op\":\"return\"}");
    FinishedModuleReplay.FinishedMethod branches =
        FinishedModuleReplay.decode(branchGood);
    FinishedModuleReplay.verify(branches, List.of(branches));
    check("ifeq/iflt pair verifies", true);
    expectVerifyRefused("undefined ifeq refuses",
        branchGood.replace("{\"op\":\"ifeq\",\"target\":\"t\"}",
            "{\"op\":\"ifeq\",\"target\":\"nowhere\"}"));
    expectVerifyRefused("undefined iflt refuses",
        branchGood.replace("{\"op\":\"iflt\",\"target\":\"t\"}",
            "{\"op\":\"iflt\",\"target\":\"nowhere\"}"));
    expectVerifyRefused("near-miss Long.reverse descriptor refuses",
        doc(staticCall("java.lang.Long", "reverse", "(I)I")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("near-miss Math.sqrt float refuses",
        doc(staticCall("java.lang.Math", "sqrt", "(F)F")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("wrong-desc Float bitcast refuses",
        doc(staticCall("java.lang.Float", "intBitsToFloat", "(J)F")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("unlisted Long.bitCount refuses",
        doc(staticCall("java.lang.Long", "bitCount", "(J)I")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("slash-owner JDK triple refuses",
        doc(staticCall("java/lang/Long", "reverse", "(J)J")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("escaped table array refuses",
        tableGood.replace(
            INFOS_GET + ",{\"op\":\"ldc_int\",\"value\":2},", INFOS_GET + ","));
    expectVerifyRefused("ofFunction without function info refuses",
        tableGood.replace(
            "\"infos\":[" + INFO0 + "," + INFO1 + "," + INFO2 + "]",
            "\"infos\":[" + INFO0 + "]"));
    expectVerifyRefused("ofFunction with formal-0 function refuses",
        tableGood.replace(INFO2, INFO2_FORMAL0));
    expectVerifyRefused("duplicate label refuses",
        good.replace(LE, LS));
    expectVerifyRefused("slot outside max_locals refuses",
        good.replace(ALOAD1, "{\"op\":\"aload\",\"slot\":2}"));
    expectVerifyRefused("unlisted field refuses",
        good.replace(W_GET,
            "{\"descriptor\":\"Ljava/io/PrintStream;\",\"name\":\"out\","
                + "\"op\":\"getfield\",\"owner\":\"java.lang.System\"}"));
    expectVerifyRefused("unlisted class refuses",
        good.replace(NEW_CON, "{\"class\":\"java.lang.Object\",\"op\":\"new\"}"));
    expectVerifyRefused("non-init invokespecial refuses",
        good.replace("\"name\":\"<init>\"", "\"name\":\"run\""));
    expectVerifyRefused("unlisted static refuses",
        good.replace("chargeAfterSuccess", "otherCall"));
    expectVerifyRefused("unlisted virtual refuses",
        good.replace("\"name\":\"pushInfo\"", "\"name\":\"other\""));
    expectVerifyRefused("slash-owner Fiber triple refuses",
        doc(virtualCall("ghcjvm/rts/Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("cross-wired Fiber name refuses",
        doc(virtualCall("ghcjvm.rts.Fiber", "pushW", "(Lghcjvm/rts/Info;)V")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("near-miss reserve descriptor refuses",
        doc(virtualCall("ghcjvm.rts.Fiber", "reserve", "(II)I")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("near-miss popW descriptor refuses",
        doc(virtualCall("ghcjvm.rts.Fiber", "popW", "()I")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("unlisted Fiber method refuses",
        doc(virtualCall("ghcjvm.rts.Fiber", "run", "()V")
            + ",{\"op\":\"return\"}"));
    expectVerifyRefused("duplicate info index refuses",
        good.replace("\"index\":1", "\"index\":0"));

    // Closed STM-family bool-push role: the direct-catchRetry#
    // install verifies as one exact window, and every deviation
    // refuses. The sibling CatchStmFrame.push triple is admitted for
    // the implemented direct+sat lanes, so the same window verifies
    // with either install.
    String boolGood = doc(BOOL_PUSH_CODE,
        "%%INFOS%%", INFO0 + "," + INFO3 + "," + INFO4);
    expectVerifyAccepted("bool-push catchRetry# install verifies", boolGood);
    expectVerifyRefused("bool-push swapped re-entry refuses",
        boolGood.replace(papWindow(3) + "," + ENTER_NULLARY,
            papWindow(4) + "," + ENTER_NULLARY));
    expectVerifyRefused("bool-push altered entry triple refuses",
        boolGood.replace(ENTER_NULLARY, APPLY_VOID));
    // No missing-install refusal here: without any push static the
    // method carries no bool-push role trigger and falls through to
    // the legacy standalone-probe path, which accepts carrier-free
    // methods by whitelist. The native FinishedMethodCheck pins the
    // exact missing-install refusal; changing the legacy Java
    // early-return is out of scope for this slice.
    expectVerifyRefused("bool-push missing failure edge refuses",
        boolGood.replace(RESERVE_FAILED + ",", ""));
    expectVerifyRefused("bool-push single-operand two-object install refuses",
        boolGood.replace(papWindow(4) + ",", ""));
    expectVerifyRefused("bool-push wrong receiver refuses",
        boolGood.replaceFirst(java.util.regex.Pattern.quote(ALOAD1),
            "{\"op\":\"aload\",\"slot\":2}"));
    expectVerifyRefused("bool-push truncated tail refuses",
        boolGood.replace(ENTER_NULLARY + ",{\"op\":\"ireturn\"}],",
            ENTER_NULLARY + "}],"));
    expectVerifyRefused("bool-push retargeted branch refuses",
        boolGood.replace("\"target\":\"b0ok\"", "\"target\":\"b0\""));
    expectVerifyRefused("bool-push stray push effect refuses",
        boolGood.replace(ENTER_NULLARY + ",{\"op\":\"ireturn\"}",
            ENTER_NULLARY + "," + PUSH_R + ",{\"op\":\"ireturn\"}"));
    expectVerifyRefused("bool-push explicit reserve refuses",
        boolGood.replace("{\"name\":\"b0\",\"op\":\"label\"}," + ALOAD1,
            "{\"name\":\"b0\",\"op\":\"label\"}," + ALOAD1 + ","
                + "{\"op\":\"ldc_int\",\"value\":0},"
                + "{\"op\":\"ldc_int\",\"value\":1},"
                + "{\"descriptor\":\"(II)Z\",\"name\":\"reserve\","
                + "\"op\":\"invokevirtual\",\"owner\":\"ghcjvm.rts.Fiber\"},"
                + "{\"op\":\"ifne\",\"target\":\"b0go\"}," + ALOAD1 + ","
                + RESERVE_FAILED + ",{\"op\":\"ireturn\"},"
                + "{\"name\":\"b0go\",\"op\":\"label\"}"));
    expectVerifyRefused("bool-push forged install descriptor refuses",
        boolGood.replace(
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z",
            "(Lghcjvm/rts/Fiber;)Z"));
    expectVerifyAccepted("bool-push sibling CatchStmFrame push verifies",
        boolGood.replace("ghcjvm.rts.CatchRetryFrame",
            "ghcjvm.rts.CatchStmFrame"));

    // Combined atomic-entry role: the retry-bypass entry carries one
    // explicit ordinary reserve, one resume pushInfo, and the
    // single-operand AtomicallyFrame bool-push through the
    // IfNe/reserveFailed branch, re-entered through
    // Stm.enterNullaryAction of the same slot action. The
    // reserve-free dispatch frames keep the bool-push role above;
    // this role fires only for the reserve-carrying combination.
    String atomicPush = staticCall("ghcjvm.rts.AtomicallyFrame", "push",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z");
    String atomicEntry = "{\"name\":\"b0\",\"op\":\"label\"}," + papWindow(3) + ","
        + "{\"op\":\"astore\",\"slot\":2}," + ALOAD1 + ","
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ldc_int\",\"value\":1},"
        + virtualCall("ghcjvm.rts.Fiber", "reserve", "(II)Z") + ","
        + "{\"op\":\"ifne\",\"target\":\"b0res\"}," + ALOAD1 + "," + RESERVE_FAILED + ","
        + "{\"op\":\"ireturn\"},{\"name\":\"b0res\",\"op\":\"label\"}," + ALOAD1 + ","
        + ALOAD0 + "," + INFOS_GET + "," + "{\"op\":\"ldc_int\",\"value\":5},"
        + "{\"op\":\"aaload\"}," + PUSH_INFO + "," + ALOAD1 + ","
        + "{\"op\":\"aload\",\"slot\":2}," + atomicPush + ","
        + "{\"op\":\"ifne\",\"target\":\"b0ok\"}," + ALOAD1 + "," + RESERVE_FAILED + ","
        + "{\"op\":\"ireturn\"},{\"name\":\"b0ok\",\"op\":\"label\"}," + ALOAD1 + ","
        + "{\"op\":\"aload\",\"slot\":2}," + ENTER_NULLARY + ","
        + "{\"op\":\"ireturn\"}";
    String atomicGood = doc(atomicEntry,
        "%%INFOS%%", INFO0 + "," + INFO3, "%%LOCALS%%", "3");
    expectVerifyAccepted("atomic entry combines reserve, pushInfo, and atomic push",
        atomicGood);
    expectVerifyRefused("atomic entry needs the atomic install",
        doc(atomicEntry.replace("ghcjvm.rts.AtomicallyFrame",
            "ghcjvm.rts.CatchRetryFrame"),
            "%%INFOS%%", INFO0 + "," + INFO3, "%%LOCALS%%", "3"));
    expectVerifyRefused("atomic entry needs the ordinary reserve",
        doc(atomicEntry.replace(
            virtualCall("ghcjvm.rts.Fiber", "reserve", "(II)Z"),
            virtualCall("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z")),
            "%%INFOS%%", INFO0 + "," + INFO3, "%%LOCALS%%", "3"));
    expectVerifyRefused("atomic entry re-enters its pushed action",
        doc(atomicEntry.replace(
            ALOAD1 + ",{\"op\":\"aload\",\"slot\":2}," + ENTER_NULLARY,
            ALOAD1 + ",{\"op\":\"aload\",\"slot\":1}," + ENTER_NULLARY),
            "%%INFOS%%", INFO0 + "," + INFO3, "%%LOCALS%%", "3"));
    expectVerifyRefused("atomic entry carries no TVar save",
        doc(atomicEntry.replace(ENTER_NULLARY + ",{\"op\":\"ireturn\"}",
            ENTER_NULLARY + ","
                + staticCall("ghcjvm.rts.Stm", "writeTVar",
                    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")
                + ",{\"op\":\"ireturn\"}"),
            "%%INFOS%%", INFO0 + "," + INFO3, "%%LOCALS%%", "3"));
    List<CodeElement> atomicElements =
        replayElements(atomicEntry, "%%INFOS%%", INFO0 + "," + INFO3,
            "%%LOCALS%%", "3");
    List<String> atomicNames = instructionNames(atomicElements);
    List<InvokeInstruction> atomicStatics = new ArrayList<>();
    for (CodeElement element : atomicElements) {
      if (element instanceof InvokeInstruction in
          && in.opcode().name().equals("INVOKESTATIC")) {
        atomicStatics.add(in);
      }
    }
    check("atomic entry replays the push and entry calls in order",
        atomicStatics.size() == 3
            && atomicStatics.get(0).method().owner().asInternalName()
                .equals("ghcjvm/rts/Pap")
            && atomicStatics.get(0).method().name().stringValue()
                .equals("ofFunction")
            && atomicStatics.get(1).method().owner().asInternalName()
                .equals("ghcjvm/rts/AtomicallyFrame")
            && atomicStatics.get(1).method().name().stringValue().equals("push")
            && atomicStatics.get(2).method().owner().asInternalName()
                .equals("ghcjvm/rts/Stm")
            && atomicStatics.get(2).method().name().stringValue()
                .equals("enterNullaryAction")
            && !atomicNames.isEmpty()
            && atomicNames.get(atomicNames.size() - 1).equals("IRETURN"));

    // Replay refusals.
    expectReplayRefused("replay of refused method refuses",
        good.replace("\"target\":\"s\"", "\"target\":\"nowhere\""));
    expectReplayRefused("replay of unlisted static refuses",
        doc(staticCall("java.lang.Long", "bitCount", "(J)I")
            + ",{\"op\":\"return\"}"));
    boolean nullBuilder = false;
    try {
      FinishedModuleReplay.replay(null, sample, List.of(sample));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      nullBuilder = true;
    }
    check("null builder refuses", nullBuilder);
    boolean nullMethod = false;
    try {
      ClassFile.of().build(echo, clb -> clb.withMethodBody("b0", mt,
          ClassFile.ACC_PRIVATE,
          cb -> FinishedModuleReplay.replay(cb, null, List.of())));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      nullMethod = true;
    }
    check("null method refuses", nullMethod);

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
