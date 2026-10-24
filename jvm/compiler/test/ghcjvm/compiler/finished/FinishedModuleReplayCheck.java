// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Checks for the finished-method carrier (slice 1): decode, verify,
 * and replay.
 *
 * <p>Positive legs decode and verify the illustrative entry/resume
 * pair (the entry pushes the resume info and banks a word, the resume
 * allocates a constructor payload, charges it, and returns the
 * reference), then replay it through the Class-File API shape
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

  private static final String LE = "{\"name\":\"e\",\"op\":\"label\"}";
  private static final String ALOAD1 = "{\"op\":\"aload\",\"slot\":1}";
  private static final String INFOS_GET =
      "{\"descriptor\":\"[Lghcjvm/rts/Info;\",\"name\":\"infos\",\"op\":\"getfield\","
          + "\"owner\":\"hs/u/M\"}";
  private static final String PUSH_INFO =
      "{\"descriptor\":\"(Lghcjvm/rts/Info;)V\",\"name\":\"pushInfo\","
          + "\"op\":\"invokevirtual\",\"owner\":\"ghcjvm.rts.Fiber\"}";
  private static final String W_GET =
      "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm.rts.Fiber\"}";
  private static final String R_GET =
      "{\"descriptor\":\"[Ljava/lang/Object;\",\"name\":\"r\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm.rts.Fiber\"}";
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

  private static final String SAMPLE_CODE = LE + "," + ALOAD1 + "," + INFOS_GET + ","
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
      + "{\"op\":\"areturn\"}";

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

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) {
    String good = doc(SAMPLE_CODE);

    // Positive legs: the entry/resume pair decodes, verifies, and replays.
    FinishedModuleReplay.FinishedMethod sample =
        FinishedModuleReplay.decode(good);
    FinishedModuleReplay.verify(sample, List.of(sample));
    check("entry/resume pair verifies", true);
    check("entry/resume pair has 37 ops", sample.code().size() == 37);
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
        good.replace("{\"op\":\"areturn\"}",
            "{\"op\":\"areturn\",\"op\":\"areturn\"}"));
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

    // Contract refusals (verify layer: decode succeeds, verify refuses).
    expectVerifyRefused("bad owner refuses",
        doc(SAMPLE_CODE, "%%OWNER%%", "\"Main\""));
    expectVerifyRefused("bad name refuses",
        doc(SAMPLE_CODE, "%%NAME%%", "\"entry\""));
    expectVerifyRefused("bad descriptor refuses",
        doc(SAMPLE_CODE, "%%DESC%%", "\"(I)I\""));
    expectVerifyRefused("small max_locals refuses",
        doc(SAMPLE_CODE, "%%LOCALS%%", "1"));
    expectVerifyRefused("empty code refuses", doc(""));
    expectVerifyRefused("undefined goto refuses",
        good.replace("\"target\":\"s\"", "\"target\":\"nowhere\""));
    expectVerifyRefused("undefined ifne refuses",
        good.replace(IFNE_S, "{\"op\":\"ifne\",\"target\":\"nowhere\"}"));
    expectVerifyRefused("unknown module field refuses",
        good.replace("\"name\":\"infos\"", "\"name\":\"cons\""));
    expectVerifyRefused("putfield to imports refuses",
        good.replace(INFOS_GET,
            "{\"descriptor\":\"[Lghcjvm/rts/Info;\",\"name\":\"infos\","
                + "\"op\":\"putfield\",\"owner\":\"hs/u/M\"}"));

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
    expectVerifyRefused("duplicate info index refuses",
        good.replace("\"index\":1", "\"index\":0"));

    // Replay refusals.
    expectReplayRefused("replay of refused method refuses",
        good.replace("\"target\":\"s\"", "\"target\":\"nowhere\""));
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
