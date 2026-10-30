// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Focused checks for the bounded guest-array vocabulary
 * ({@code new_word_array}, {@code new_ref_array},
 * {@code new_byte_array}): decode at counts 0 and 64 for each op,
 * refusal of negative/65+/non-integer/missing/extra/duplicate keys and
 * of a non-{@code Object[]} reference element class, and Class-File API
 * replay pins (one {@code NEWARRAY}/{@code ANEWARRAY} sized by the
 * decoded count, reference body returned).
 *
 * <p>The reference kind is {@code Object[]} only: the wire carries no
 * element class, so any {@code class} key on {@code new_ref_array} is an
 * extra key and refuses at decode; no dynamic length or
 * multidimensional shape is expressible either.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/finished/*.java
 * jvm/compiler/test/ghcjvm/compiler/finished/FinishedModuleArrayCheck.java
 * && java -cp <classes>
 * ghcjvm.compiler.finished.FinishedModuleArrayCheck}.
 */
public final class FinishedModuleArrayCheck {
  private FinishedModuleArrayCheck() {}

  private static int checks;
  private static int failures;

  private static final String BINDING =
      "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"v\",\"ns\":\"v\",\"unit\":\"u\"}";
  private static final String INFO0 =
      "{\"capture_words_full_width\":false,\"formal_arity\":1,"
          + "\"incoming_r\":0,\"incoming_w\":0,\"index\":0,\"kind\":\"thunk\","
          + "\"name\":\"e\",\"saved_r\":0,\"saved_w\":0}";

  private static final String ARETURN = "{\"op\":\"areturn\"}";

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

  private static String doc(String code) {
    Map<String, String> m = new LinkedHashMap<>();
    m.put("%%BINDING%%", BINDING);
    m.put("%%CODE%%", code);
    m.put("%%DESC%%", "\"(Lghcjvm/rts/Fiber;)I\"");
    m.put("%%DOCHASH%%", "\"" + "a".repeat(64) + "\"");
    m.put("%%INFOS%%", INFO0);
    m.put("%%LOCALS%%", "2");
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

  private static String wordOp(int count) {
    return "{\"count\":" + count + ",\"op\":\"new_word_array\"}";
  }

  private static String refOp(int count) {
    return "{\"count\":" + count + ",\"op\":\"new_ref_array\"}";
  }

  private static String byteOp(int count) {
    return "{\"count\":" + count + ",\"op\":\"new_byte_array\"}";
  }

  private static String ldc(int value) {
    return "{\"op\":\"ldc_int\",\"value\":" + value + "}";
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

  private static void expectDecodeRefused(String name, String opJson) {
    boolean refused = false;
    try {
      FinishedModuleReplay.decode(doc(opJson + "," + ARETURN));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  /** Decodes one array op and proves the exact record shape and count. */
  private static void expectDecodeRoundtrip(
      String field, String opJson, FinishedModuleReplay.Op want) {
    boolean ok = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(doc(opJson + "," + ARETURN));
      FinishedModuleReplay.verify(method, List.of(method));
      ok = method.code().size() == 2 && method.code().get(0).equals(want);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check("decode " + field + " roundtrips to " + want, ok);
  }

  /**
   * Replays one array op through a real {@link ClassFile} method body
   * and pins the exact emitted allocation: exactly one
   * {@code arrayOpcode} whose size operand is the decoded count ldc,
   * with the reference body returned. Stack discipline stays the
   * producer's job: the bytes are built and parsed, never executed.
   */
  private static List<CodeElement> replayElements(String code) {
    FinishedModuleReplay.FinishedMethod method =
        FinishedModuleReplay.decode(doc(code));
    ClassDesc owner = ClassDesc.of("finishedcheck.ArrayEcho");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_Object,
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

  private static void expectArrayReplay(
      String field, String opJson, int count, Opcode arrayOpcode) {
    boolean ok = false;
    try {
      List<CodeElement> elements = replayElements(opJson + "," + ARETURN);
      int at = -1;
      int hits = 0;
      for (int i = 0; i < elements.size(); i++) {
        if (elements.get(i) instanceof Instruction in
            && in.opcode() == arrayOpcode) {
          at = i;
          hits++;
        }
      }
      boolean sized = at > 0
          && elements.get(at - 1) instanceof ConstantInstruction ldc
          && Integer.valueOf(count).equals(ldc.constantValue());
      List<String> names = instructionNames(elements);
      ok = hits == 1 && sized
          && !names.isEmpty() && names.get(names.size() - 1).equals("ARETURN");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check("replay " + field + " emits one " + arrayOpcode.name()
        + " sized " + count + " then areturn", ok);
  }

  /**
   * Pins a store op with its operand stack: exactly one {@code opcode}
   * with the reference body returned. Used for {@code bastore}, the sat
   * Pap tag store, whose array, index and value ride the stack.
   */
  private static void expectStoreReplay(String field, String bodyJson, Opcode opcode) {
    boolean ok = false;
    try {
      List<CodeElement> elements = replayElements(bodyJson + "," + ARETURN);
      long hits = elements.stream().filter(e -> e instanceof Instruction in
          && in.opcode() == opcode).count();
      List<String> names = instructionNames(elements);
      ok = hits == 1 && !names.isEmpty() && names.get(names.size() - 1).equals("ARETURN");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check("replay " + field + " emits one " + opcode.name() + " then areturn", ok);
  }

  private static FinishedModuleReplay.FinishedMethod methodOf(
      FinishedModuleReplay.Op op) {
    FinishedModuleReplay.Binding binding = new FinishedModuleReplay.Binding(
        "binding", "u", "M", "v", "v", null, null);
    FinishedModuleReplay.MethodInfo info = new FinishedModuleReplay.MethodInfo(
        0, FinishedModuleReplay.InfoKind.THUNK, "e", 1, 0, 0, 0, 0, false);
    return new FinishedModuleReplay.FinishedMethod(binding, "hs/u/M", "b0",
        "(Lghcjvm/rts/Fiber;)I", "a".repeat(64), "b".repeat(64), 2,
        List.of(info), List.of(op, new FinishedModuleReplay.AReturnOp()));
  }

  private static void expectVerifyRefused(String name, FinishedModuleReplay.Op op) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method = methodOf(op);
      FinishedModuleReplay.verify(method, List.of(method));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectReplayRefused(String name, FinishedModuleReplay.Op op) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method = methodOf(op);
      ClassDesc owner = ClassDesc.of("finishedcheck.ArrayBad");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_Object,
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
    // Positive legs: each op roundtrips at the 0 and 64 bounds.
    expectDecodeRoundtrip(
        "new_word_array/0", wordOp(0), new FinishedModuleReplay.NewWordArrayOp(0));
    expectDecodeRoundtrip(
        "new_word_array/64", wordOp(64), new FinishedModuleReplay.NewWordArrayOp(64));
    expectDecodeRoundtrip(
        "new_ref_array/0", refOp(0), new FinishedModuleReplay.NewRefArrayOp(0));
    expectDecodeRoundtrip(
        "new_ref_array/64", refOp(64), new FinishedModuleReplay.NewRefArrayOp(64));
    expectDecodeRoundtrip(
        "new_byte_array/0", byteOp(0), new FinishedModuleReplay.NewByteArrayOp(0));
    expectDecodeRoundtrip(
        "new_byte_array/64", byteOp(64), new FinishedModuleReplay.NewByteArrayOp(64));

    // Replay legs: primitive kinds emit NEWARRAY, the Object kind ANEWARRAY.
    expectArrayReplay("new_word_array/0", wordOp(0), 0, Opcode.NEWARRAY);
    expectArrayReplay("new_word_array/64", wordOp(64), 64, Opcode.NEWARRAY);
    expectArrayReplay("new_ref_array/0", refOp(0), 0, Opcode.ANEWARRAY);
    expectArrayReplay("new_ref_array/64", refOp(64), 64, Opcode.ANEWARRAY);
    expectArrayReplay("new_byte_array/0", byteOp(0), 0, Opcode.NEWARRAY);
    expectArrayReplay("new_byte_array/64", byteOp(64), 64, Opcode.NEWARRAY);

    // Sat Pap tag store: decode round-trips and replay emits BASTORE
    // off a real operand stack (array, index, value).
    expectDecodeRoundtrip(
        "bastore", "{\"op\":\"bastore\"}", new FinishedModuleReplay.ArrayOp("bastore"));
    expectStoreReplay("bastore",
        byteOp(1) + ",{\"op\":\"dup\"}," + ldc(0) + "," + ldc(2) + ",{\"op\":\"bastore\"}",
        Opcode.BASTORE);

    // Bound refusals.
    expectDecodeRefused("new_word_array/-1 refuses", wordOp(-1));
    expectDecodeRefused("new_word_array/65 refuses", wordOp(65));
    expectDecodeRefused("new_ref_array/-1 refuses", refOp(-1));
    expectDecodeRefused("new_ref_array/65 refuses", refOp(65));
    expectDecodeRefused("new_byte_array/-1 refuses", byteOp(-1));
    expectDecodeRefused("new_byte_array/65 refuses", byteOp(65));

    // Non-integer counts refuse: float, string, and boolean payloads.
    expectDecodeRefused("new_word_array/1.5 refuses",
        "{\"count\":1.5,\"op\":\"new_word_array\"}");
    expectDecodeRefused("new_word_array/\"3\" refuses",
        "{\"count\":\"3\",\"op\":\"new_word_array\"}");
    expectDecodeRefused("new_ref_array/true refuses",
        "{\"count\":true,\"op\":\"new_ref_array\"}");

    // Missing, extra, unsorted, and duplicate keys refuse.
    expectDecodeRefused("new_word_array without count refuses",
        "{\"op\":\"new_word_array\"}");
    expectDecodeRefused("new_word_array with extra key refuses",
        "{\"count\":1,\"extra\":0,\"op\":\"new_word_array\"}");
    expectDecodeRefused("new_ref_array with element class refuses",
        "{\"class\":\"java.lang.String\",\"count\":1,\"op\":\"new_ref_array\"}");
    expectDecodeRefused("new_word_array with unsorted keys refuses",
        "{\"op\":\"new_word_array\",\"count\":1}");
    expectDecodeRefused("new_word_array with duplicate count refuses",
        "{\"count\":1,\"count\":2,\"op\":\"new_word_array\"}");

    // Programmatic out-of-bound counts refuse at verify and replay.
    expectVerifyRefused("verify new_word_array/65 refuses",
        new FinishedModuleReplay.NewWordArrayOp(65));
    expectVerifyRefused("verify new_ref_array/65 refuses",
        new FinishedModuleReplay.NewRefArrayOp(65));
    expectVerifyRefused("verify new_byte_array/-1 refuses",
        new FinishedModuleReplay.NewByteArrayOp(-1));
    expectReplayRefused("replay new_word_array/65 refuses",
        new FinishedModuleReplay.NewWordArrayOp(65));

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
