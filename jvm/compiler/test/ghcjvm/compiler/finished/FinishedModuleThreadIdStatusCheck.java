// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Focused checks for the parked awaitPark snapshot seam: an
 * {@code aload} reference-slot load feeds the {@code ThreadId}
 * checkcast, which feeds the exact {@code ThreadOps.status} static,
 * and the returned {@code int[]} snapshot unpacks through the typed
 * {@code iaload} carrier. The resumed first-resume half restores the
 * exact {@code int[]} across the reference-bank erasure: the bank
 * yields {@code Object}, so a {@code checkcast [I} must precede the
 * indexed {@code iaload} lanes, or the JVM verifier rejects the load.
 * Decode round-trips to the exact typed records, verify admits both
 * windows through their bounded checks, and replay through the real
 * Class-File API pins the exact
 * {@code CHECKCAST}/{@code INVOKESTATIC}/{@code IALOAD} references in
 * order. Word ({@code lload}) and int ({@code iload}) feeds refuse at
 * verify and at replay, matching the native {@code FLoadRef}-only
 * feed, and forged status descriptors or unlisted ThreadOps entries
 * refuse. The bank-fed restore pins its own negatives: a forged array
 * target, a non-bank feed, an out-of-capacity bank index, and a cast
 * that does not feed an indexed lane all refuse; only the exact
 * {@code [I} target admits, replayed through the mechanical
 * descriptor path. The sibling parked legs
 * ({@code FdWaitOps.waitRead}, {@code FdWrite.write},
 * {@code ErrorBelchOps.errorBelch2}) keep their exact admitted
 * triples untouched; their transfer windows belong to the
 * parked-input lane, not this seam.
 *
 * <p>No live execution: the bytes are built and parsed, never loaded
 * or run.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/finished/*.java
 * jvm/compiler/test/ghcjvm/compiler/finished/FinishedModuleThreadIdStatusCheck.java
 * && java -cp <classes>
 * ghcjvm.compiler.finished.FinishedModuleThreadIdStatusCheck}.
 */
public final class FinishedModuleThreadIdStatusCheck {
  private FinishedModuleThreadIdStatusCheck() {}

  private static int checks;
  private static int failures;

  private static final String BINDING =
      "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"v\",\"ns\":\"v\",\"unit\":\"u\"}";
  private static final String INFO0 =
      "{\"capture_words_full_width\":false,\"formal_arity\":1,"
          + "\"incoming_r\":0,\"incoming_w\":0,\"index\":0,\"kind\":\"thunk\","
          + "\"name\":\"e\",\"saved_r\":0,\"saved_w\":0}";

  private static final String CAST_THREAD_ID =
      "{\"class\":\"ghcjvm.rts.ThreadId\",\"op\":\"checkcast\"}";
  private static final String CAST_INT_ARRAY =
      "{\"class\":\"[I\",\"op\":\"checkcast\"}";
  private static final String BANK_LOAD =
      "{\"op\":\"aload\",\"slot\":1},"
          + "{\"descriptor\":\"[Ljava/lang/Object;\",\"name\":\"r\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm.rts.Fiber\"},"
          + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"aaload\"}";
  private static final String STATUS_CALL =
      "{\"descriptor\":\"(Lghcjvm/rts/ThreadId;)[I\",\"name\":\"status\","
          + "\"op\":\"invokestatic\",\"owner\":\"ghcjvm.rts.ThreadOps\"}";
  /**
   * Note [ThreadIdStatus resumed max_locals]
   *
   * <p>The resumed window stores its three {@code i2l} lanes with
   * {@code lstore 9}, {@code lstore 11} and {@code lstore 13}. JVMS
   * 2.6.1 gives a long two local slots, so {@code lstore 13} occupies
   * slots 13 and 14 and requires {@code max_locals >= 15}. A document
   * declaring {@code "14"} is refused by the wide-slot bound in
   * {@code FinishedModuleReplay} (which stays strict); the fixtures
   * therefore declare {@code "15"}, and the refusal legs then reach
   * their intended cast/feed/index refusal rather than failing early
   * on the slot bound.
   */
  private static final String RESUMED_LOCALS = "15";
  private static final String IRETURN = "{\"op\":\"ireturn\"}";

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

  private static String doc(String code, String locals) {
    Map<String, String> m = new LinkedHashMap<>();
    m.put("%%BINDING%%", BINDING);
    m.put("%%CODE%%", code);
    m.put("%%DESC%%", "\"(Lghcjvm/rts/Fiber;)I\"");
    m.put("%%DOCHASH%%", "\"" + "a".repeat(64) + "\"");
    m.put("%%INFOS%%", INFO0);
    m.put("%%LOCALS%%", locals);
    m.put("%%SCHEMA%%", "1");
    m.put("%%NAME%%", "\"b0\"");
    m.put("%%OWNER%%", "\"hs/u/M\"");
    m.put("%%PROFILE%%", "\"mplan-method-v1\"");
    m.put("%%SRCHASH%%", "\"" + "b".repeat(64) + "\"");
    String out = BASE;
    for (Map.Entry<String, String> e : m.entrySet()) {
      out = out.replace(e.getKey(), e.getValue());
    }
    return out;
  }

  /** The snapshot window with a caller-supplied ThreadId feed op. */
  private static String snapshot(String feed) {
    return feed + "," + CAST_THREAD_ID + "," + STATUS_CALL + ","
        + "{\"op\":\"astore\",\"slot\":3},{\"op\":\"aload\",\"slot\":3},"
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"iaload\"},"
        + "{\"op\":\"istore\",\"slot\":4},"
        + "{\"op\":\"ldc_int\",\"value\":0}," + IRETURN;
  }

  /**
   * The resumed first-resume window: the reference bank erases the
   * snapshot to {@code Object}, so the exact {@code [I} cast restores
   * it before the three indexed {@code iaload}/{@code i2l} lanes into
   * the width-aware word locals.
   */
  private static String resumed() {
    return BANK_LOAD + "," + CAST_INT_ARRAY + ","
        + "{\"op\":\"dup\"},{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"iaload\"},"
        + "{\"op\":\"i2l\"},{\"op\":\"lstore\",\"slot\":9},"
        + "{\"op\":\"dup\"},{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"iaload\"},"
        + "{\"op\":\"i2l\"},{\"op\":\"lstore\",\"slot\":11},"
        + "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"iaload\"},"
        + "{\"op\":\"i2l\"},{\"op\":\"lstore\",\"slot\":13},"
        + "{\"op\":\"ldc_int\",\"value\":0}," + IRETURN;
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

  private static void expectVerifyAccepted(String name, String document) {
    boolean ok = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      FinishedModuleReplay.verify(method, List.of(method));
      ok = true;
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check(name, ok);
  }

  private static void expectVerifyRefused(String name, String document) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      FinishedModuleReplay.verify(method, List.of(method));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectDecodeRefused(String name, String opJson) {
    boolean refused = false;
    try {
      FinishedModuleReplay.decode(doc(opJson + "," + IRETURN, "2"));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectReplayRefused(String name, String document) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      ClassDesc owner = ClassDesc.of("finishedcheck.ThreadIdStatusBad");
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
   * Verifies then replays a document through a real {@link ClassFile}
   * method body and returns the parsed-back code elements. Stack
   * discipline stays the producer's job: the bytes are built and
   * parsed, never loaded or executed.
   */
  private static List<CodeElement> replayElements(String document) {
    FinishedModuleReplay.FinishedMethod method =
        FinishedModuleReplay.decode(document);
    FinishedModuleReplay.verify(method, List.of(method));
    ClassDesc owner = ClassDesc.of("finishedcheck.ThreadIdStatusEcho");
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

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) {
    String good = doc(snapshot("{\"op\":\"aload\",\"slot\":2}"), "5");

    // Decode legs: the window decodes to the exact typed records.
    FinishedModuleReplay.FinishedMethod method =
        FinishedModuleReplay.decode(good);
    List<FinishedModuleReplay.Op> ops = method.code();
    check("snapshot decodes to 10 ops", ops.size() == 10);
    check("ThreadId cast decodes to the exact record",
        ops.get(1).equals(new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.ThreadId")));
    check("status decodes to the exact invokestatic triple",
        ops.get(2).equals(new FinishedModuleReplay.InvokeOp("invokestatic",
            "ghcjvm.rts.ThreadOps", "status", "(Lghcjvm/rts/ThreadId;)[I")));
    check("snapshot unpack decodes to the typed iaload carrier",
        ops.get(6).equals(new FinishedModuleReplay.ArrayOp("iaload")));

    // Verify legs: the aload-fed window admits through both ThreadId
    // checks; any other feed or any forged triple refuses.
    expectVerifyAccepted("aload-fed ThreadId status snapshot verifies", good);
    String lloadFed =
        doc(snapshot("{\"op\":\"lload\",\"slot\":2}"), "5");
    String iloadFed =
        doc(snapshot("{\"op\":\"iload\",\"slot\":2}"), "5");
    expectVerifyRefused("word-fed ThreadId cast refuses", lloadFed);
    expectVerifyRefused("int-fed ThreadId cast refuses", iloadFed);
    expectVerifyRefused("ThreadId status needs the exact int-array descriptor",
        doc(snapshot("{\"op\":\"aload\",\"slot\":2}")
            .replace(STATUS_CALL, STATUS_CALL.replace(
                "(Lghcjvm/rts/ThreadId;)[I", "(Lghcjvm/rts/ThreadId;)[J")), "5"));
    expectVerifyRefused("unlisted ThreadOps entry refuses",
        doc(snapshot("{\"op\":\"aload\",\"slot\":2}")
            .replace("\"name\":\"status\"", "\"name\":\"fork\""), "5"));

    // Replay legs: the exact cast, call, and load references emit in
    // order with the int terminal, and a refused feed fails replay too
    // (replay verifies first).
    List<CodeElement> elements = replayElements(good);
    List<String> names = instructionNames(elements);
    int castAt = names.indexOf("CHECKCAST");
    int callAt = names.indexOf("INVOKESTATIC");
    int loadAt = names.indexOf("IALOAD");
    TypeCheckInstruction cast = null;
    InvokeInstruction call = null;
    for (CodeElement e : elements) {
      if (e instanceof TypeCheckInstruction tc
          && tc.opcode().name().equals("CHECKCAST")) {
        cast = tc;
      } else if (e instanceof InvokeInstruction in
          && in.opcode().name().equals("INVOKESTATIC")) {
        call = in;
      }
    }
    check("replay orders checkcast/status/iaload before ireturn",
        castAt >= 0 && callAt == castAt + 1 && loadAt > callAt
            && !names.isEmpty() && names.get(names.size() - 1).equals("IRETURN")
            && cast != null
            && cast.type().asInternalName().equals("ghcjvm/rts/ThreadId")
            && call != null
            && call.method().owner().asInternalName().equals("ghcjvm/rts/ThreadOps")
            && call.method().name().stringValue().equals("status")
            && call.method().type().stringValue().equals("(Lghcjvm/rts/ThreadId;)[I"));
    expectReplayRefused("word-fed ThreadId cast fails replay", lloadFed);
    expectReplayRefused("int-fed ThreadId cast fails replay", iloadFed);

    // Wire-shape legs: the operand-free array carrier takes no keys.
    expectDecodeRefused("iaload with an operand key refuses",
        "{\"op\":\"iaload\",\"slot\":0}");

    // Resumed legs: the bank-fed int-array restore admits exactly the
    // Object-bank load, the [I cast, and the indexed iaload lanes. The
    // direct status-on-stack positive above never exercises this
    // erasure: only this window proves the cast is present.
    String resumedDoc = doc(resumed(), RESUMED_LOCALS);
    FinishedModuleReplay.FinishedMethod resumedMethod =
        FinishedModuleReplay.decode(resumedDoc);
    List<FinishedModuleReplay.Op> resumedOps = resumedMethod.code();
    check("resumed window decodes to 21 ops", resumedOps.size() == 21);
    check("resumed cast decodes to the exact int-array record",
        resumedOps.get(4).equals(new FinishedModuleReplay.CheckCastOp("[I")));
    check("resumed lanes decode to the typed iaload carrier",
        resumedOps.get(7).equals(new FinishedModuleReplay.ArrayOp("iaload"))
            && resumedOps.get(12).equals(new FinishedModuleReplay.ArrayOp("iaload"))
            && resumedOps.get(16).equals(new FinishedModuleReplay.ArrayOp("iaload")));
    expectVerifyAccepted("bank-fed int-array restore verifies", resumedDoc);
    expectVerifyRefused("resumed lstore 13 with max_locals 14 refuses",
        doc(resumed(), "14"));
    check("resumed with max_locals 15 replays",
        !instructionNames(replayElements(resumedDoc)).isEmpty());
    expectVerifyRefused("forged long-array cast refuses",
        doc(resumed().replace(CAST_INT_ARRAY,
            "{\"class\":\"[J\",\"op\":\"checkcast\"}"), RESUMED_LOCALS));
    expectVerifyRefused("int-array cast without the bank feed refuses",
        doc("{\"op\":\"aload\",\"slot\":3}," + CAST_INT_ARRAY + ","
            + resumed().substring(resumed().indexOf(CAST_INT_ARRAY)
                + CAST_INT_ARRAY.length() + 1),
            RESUMED_LOCALS));
    expectVerifyRefused("int-array cast without an indexed iaload use refuses",
        doc(BANK_LOAD + "," + CAST_INT_ARRAY + ","
            + "{\"op\":\"pop\"},{\"op\":\"ldc_int\",\"value\":0}," + IRETURN, RESUMED_LOCALS));
    expectVerifyRefused("int-array cast from an out-of-capacity bank index refuses",
        doc(resumed().replace("{\"op\":\"ldc_int\",\"value\":0}",
            "{\"op\":\"ldc_int\",\"value\":64}"),
            RESUMED_LOCALS));

    // Resumed replay legs: the real bytes order the int-array
    // CHECKCAST before the three IALOAD lanes (the first lane's DUP
    // plus its index sit between the cast and its IALOAD), proving
    // the mechanical descriptor path emits the restore the verifier
    // needs.
    List<CodeElement> resumedElements = replayElements(resumedDoc);
    List<String> resumedNames = instructionNames(resumedElements);
    int resumedCastAt = resumedNames.indexOf("CHECKCAST");
    int resumedFirstLoadAt = resumedNames.indexOf("IALOAD");
    TypeCheckInstruction resumedCast = null;
    for (CodeElement e : resumedElements) {
      if (e instanceof TypeCheckInstruction tc
          && tc.opcode().name().equals("CHECKCAST")) {
        resumedCast = tc;
      }
    }
    check("replay orders int-array checkcast before indexed iaload",
        resumedCastAt >= 0 && resumedFirstLoadAt == resumedCastAt + 3
            && resumedNames.stream().filter(n -> n.equals("IALOAD")).count() == 3
            && resumedCast != null
            && resumedCast.type().asSymbol().descriptorString().equals("[I"));

    // Changed-stream legs: the first-lane assertion above pins the
    // DUP/index/IALOAD triple. A lone trailing lane without DUP
    // verifies and replays with its IALOAD immediately after its
    // index, while a DUP lane with no index or no IALOAD refuses.
    String singleLane = BANK_LOAD + "," + CAST_INT_ARRAY + ","
        + "{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"iaload\"},"
        + "{\"op\":\"istore\",\"slot\":5},"
        + "{\"op\":\"ldc_int\",\"value\":0}," + IRETURN;
    String singleDoc = doc(singleLane, "6");
    expectVerifyAccepted("single no-dup int-array lane verifies", singleDoc);
    List<CodeElement> singleElements = replayElements(singleDoc);
    List<String> singleNames = instructionNames(singleElements);
    int singleCastAt = singleNames.indexOf("CHECKCAST");
    int singleLoadAt = singleNames.indexOf("IALOAD");
    check("replay orders int-array checkcast before single indexed iaload",
        singleCastAt >= 0 && singleLoadAt == singleCastAt + 2
            && singleNames.stream().filter(n -> n.equals("IALOAD")).count() == 1);
    expectVerifyRefused("dup int-array lane without an index refuses",
        doc(BANK_LOAD + "," + CAST_INT_ARRAY + ","
            + "{\"op\":\"dup\"},{\"op\":\"iaload\"},"
            + "{\"op\":\"istore\",\"slot\":5},"
            + "{\"op\":\"ldc_int\",\"value\":0}," + IRETURN, "6"));
    expectVerifyRefused("dup int-array lane without its iaload refuses",
        doc(BANK_LOAD + "," + CAST_INT_ARRAY + ","
            + "{\"op\":\"dup\"},{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"pop\"},"
            + "{\"op\":\"ldc_int\",\"value\":0}," + IRETURN, "6"));

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
