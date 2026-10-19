// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.plan;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;

/** Pure decoder/immutability controls; no replay, source admission or JVM program claim. */
public final class PlanCollectionCheck {
  private PlanCollectionCheck() {}

  private static int checks;
  private static int failures;
  private static final String D = "a".repeat(64);
  private static final String S = "b".repeat(64);

  // Fixed wire, independently written from the Haskell check's 15-op copy
  // plan. No production renderer is used to create or repair test inputs.
  private static String plan(String nameJson, String label) {
    String worker = "{\"module\":\"Main\",\"name\":" + nameJson
        + ",\"ns\":\"v\",\"unit\":\"main\"}";
    return "{\"admission\":{\"doc_sha256\":\"" + D
        + "\",\"gate\":\"native-plan-v1\",\"source_sha256\":\"" + S
        + "\",\"worker\":" + worker + "},\"code\":["
        + "{\"initialized\":[0,1],\"name\":\"entry\",\"op\":\"label\"},"
        + "{\"op\":\"aload\",\"slot\":1},"
        + "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\",\"owner\":\"ghcjvm/rts/Fiber\"},"
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"laload\"},"
        + "{\"op\":\"lstore\",\"slot\":2},{\"op\":\"lload\",\"slot\":2},"
        + "{\"op\":\"lstore\",\"slot\":4},{\"op\":\"aload\",\"slot\":1},"
        + "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\",\"owner\":\"ghcjvm/rts/Fiber\"},"
        + "{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"lload\",\"slot\":4},"
        + "{\"op\":\"lastore\"},{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}],"
        + "\"descriptor\":\"(Lghcjvm/rts/Fiber;)I\",\"doc_sha256\":\"" + D
        + "\",\"limits\":{\"max_instructions\":64,\"max_labels\":16,\"max_slots\":16},"
        + "\"method\":{\"name\":\"" + label + "\",\"owner\":\"hs/main/Main\"},"
        + "\"plan_schema\":1,\"profile\":\"mplan-blockInt-v1\",\"regions\":[],"
        + "\"reserved\":[{\"cat\":1,\"role\":\"receiver\",\"slot\":0,\"type\":\"ref\"},"
        + "{\"cat\":1,\"role\":\"fiber\",\"slot\":1,\"type\":\"ref\"}],"
        + "\"slots\":[{\"cat\":2,\"start\":2,\"type\":\"long\"},"
        + "{\"cat\":2,\"start\":4,\"type\":\"long\"}],\"source_meta\":{},"
        + "\"source_sha256\":\"" + S + "\",\"worker\":" + worker + "}";
  }

  private static final String FIRST = plan("\"first\"", "b2");
  private static final String SECOND = plan("\"second\"", "b10");

  // Members are already JSON text. These substitutions encode that text as
  // one JSON string; the fixed inner vectors specify their own exact escapes.
  private static String string(String text) {
    return "\"" + text.replace("\\", "\\\\").replace("\"", "\\\"")
        .replace("\b", "\\b").replace("\f", "\\f").replace("\n", "\\n")
        .replace("\r", "\\r").replace("\t", "\\t") + "\"";
  }

  private static String wrapper(String... members) {
    StringBuilder out = new StringBuilder("{\"method_plan_collection_schema\":1,\"plans\":[");
    for (int i = 0; i < members.length; i++) {
      if (i != 0) out.append(',');
      out.append(string(members[i]));
    }
    return out.append("]}").toString();
  }

  private static byte[] bytes(String text) {
    return text.getBytes(StandardCharsets.UTF_8);
  }

  private static boolean refuses(byte[] input) {
    try {
      PlanCollection.decode(input);
      return false;
    } catch (PlanRefused expected) {
      return true;
    }
  }

  private static boolean refuses(String text) { return refuses(bytes(text)); }

  private static boolean singleAccepts(String text) {
    PlanVerify.verify(PlanDecode.decode(text));
    return true;
  }

  private static boolean exactMembers(String first, String second) {
    byte[] wire = bytes(wrapper(first, second));
    PlanCollection.Pair pair = PlanCollection.decode(wire);
    return Arrays.equals(pair.collectionBytes(), wire)
        && Arrays.equals(pair.planBytes().get(0), bytes(first))
        && Arrays.equals(pair.planBytes().get(1), bytes(second));
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) failures++;
    System.out.println((ok ? "PASS " : "FAIL ") + name);
  }

  private static void immutableChecks() {
    byte[] input = bytes(wrapper(FIRST, SECOND));
    byte[] original = input.clone();
    PlanCollection.Pair pair = PlanCollection.decode(input);
    input[0] = 0;
    check("input bytes copied", Arrays.equals(original, pair.collectionBytes()));
    byte[] copy = pair.collectionBytes();
    copy[0] = 0;
    check("collection getter copied", Arrays.equals(original, pair.collectionBytes()));
    List<byte[]> members = pair.planBytes();
    members.get(0)[0] = 0;
    check("member getter copied", Arrays.equals(bytes(FIRST), pair.planBytes().get(0)));
    check("member getters distinct", pair.planBytes().get(0) != pair.planBytes().get(0));
    boolean listImmutable = false;
    try { members.clear(); } catch (UnsupportedOperationException expected) { listImmutable = true; }
    check("member list immutable", listImmutable);
    boolean plansImmutable = false;
    try { pair.plans().clear(); } catch (UnsupportedOperationException expected) { plansImmutable = true; }
    check("plan list immutable", plansImmutable);
    boolean codeImmutable = false;
    try { pair.plans().get(0).code().clear(); }
    catch (UnsupportedOperationException expected) { codeImmutable = true; }
    check("nested code list immutable", codeImmutable);
    boolean initImmutable = false;
    Plan.LabelOp entry = (Plan.LabelOp) pair.plans().get(0).code().get(0);
    try { entry.initialized().clear(); }
    catch (UnsupportedOperationException expected) { initImmutable = true; }
    check("nested initialized list immutable", initImmutable);
  }

  private static String tailMember() {
    String target = "{\"class_entry\":\"hs/main/Main.class\",\"identity\":{"
        + "\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\","
        + "\"ns\":\"v\",\"unit\":\"main\"},\"method\":{\"name\":\"b99\","
        + "\"owner\":\"hs/main/Main\"}}";
    return FIRST.replace(Plan.GATE, Plan.GATE_V15).replace(
        "{\"op\":\"ldc_int\",\"value\":2},{\"op\":\"ireturn\"}",
        "{\"op\":\"aload\",\"slot\":1},{\"op\":\"aload\",\"slot\":0},"
            + "{\"op\":\"get_own_info\",\"target\":" + target + "},"
            + "{\"op\":\"put_next\"},{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"ireturn\"}");
  }

  private static String constantMember(String literal) {
    return FIRST.replace("{\"op\":\"lload\",\"slot\":2}",
        "{\"op\":\"ldc_long\",\"value\":" + string(literal) + "}");
  }

  private static void spellingChecks() {
    for (String schema : List.of("4294967297", "-4294967295")) {
      String changed = FIRST.replace("\"plan_schema\":1", "\"plan_schema\":" + schema);
      check("legacy schema cast witness " + schema, singleAccepts(changed));
      check("collection refuses schema cast " + schema, refuses(wrapper(changed, SECOND)));
    }
    for (String schema : List.of("2147483647", "2147483648", "-2147483648", "-2147483649")) {
      check("schema Int32 boundary " + schema, refuses(wrapper(FIRST.replace(
          "\"plan_schema\":1", "\"plan_schema\":" + schema), SECOND)));
    }
    for (String literal : List.of("-9223372036854775808", "-1", "0", "1", "9223372036854775807")) {
      check("canonical Int64 constant " + literal, exactMembers(constantMember(literal), SECOND));
    }
    for (String literal : List.of("-0", "+0", "+1", "00", "-00", "０", "١", "1２",
        "9223372036854775808", "-9223372036854775809")) {
      check("noncanonical Int64 constant " + literal, refuses(wrapper(constantMember(literal), SECOND)));
    }
    for (String literal : List.of("-0", "０", "١", "1２")) {
      check("legacy long spelling witness " + literal, singleAccepts(constantMember(literal)));
      check("worker string is not a numeric field " + literal,
          exactMembers(plan(string(literal), "b2"), SECOND));
    }
    check("ASCII uppercase hashes", exactMembers(FIRST.replace(D, D.toUpperCase())
        .replace(S, S.toUpperCase()), SECOND.replace(D, D.toUpperCase()).replace(S, S.toUpperCase())));
    for (String hash : List.of(D, S)) {
      String changed = FIRST.replace(hash, "０".repeat(64));
      check("legacy Unicode hex witness", singleAccepts(changed));
      check("collection hash spelling is ASCII",
          refuses(wrapper(changed, SECOND.replace(hash, "０".repeat(64)))));
    }
  }

  /** Run only under the caller's admitted bounded native/JVM test controller. */
  public static void main(String[] args) {
    check("fixed ASCII member bytes", exactMembers(FIRST, SECOND));
    PlanCollection.Pair pair = PlanCollection.decode(bytes(wrapper(FIRST, SECOND)));
    check("numeric b2 before b10", pair.plans().get(0).method().name().equals("b2")
        && pair.plans().get(1).method().name().equals("b10"));
    check("fixed op/worker evidence", pair.plans().get(0).code().size() == 15
        && pair.plans().get(0).worker().name().equals("first"));
    check("non-BMP original UTF-8", exactMembers(plan("\"λ😀/\"", "b2"), SECOND));
    check("minimal controls and quote escapes", exactMembers(
        plan("\"\\\"\\\\/\\b\\f\\n\\r\\t\\u0000\\u001f\"", "b2"), SECOND));
    check("raw DEL scalar", exactMembers(plan("\"" + (char) 127 + "\"", "b2"), SECOND));
    check("maximum canonical label", exactMembers(FIRST, plan("\"second\"", "b2147483647")));
    check("zero canonical label", exactMembers(plan("\"first\"", "b0"), SECOND));
    for (String gate : List.of(Plan.GATE, Plan.GATE_V11, Plan.GATE_V12,
        Plan.GATE_V13, Plan.GATE_V14, Plan.GATE_V16, Plan.GATE_V17, Plan.GATE_V18,
        Plan.GATE_V19, Plan.GATE_V110)) {
      check("return-only gate " + gate, exactMembers(FIRST.replace(Plan.GATE, gate), SECOND));
    }
    for (String changed : List.of(" \n" + FIRST, FIRST + "\t", FIRST.replace("{\"admission\"", "{ \"admission\""),
        FIRST.replace("hs/main/Main", "hs\\/main\\/Main"),
        FIRST.replace("\"first\"", "\"\\u0066irst\""),
        FIRST.replace("\"value\":0", "\"value\":-0"))) {
      check("legacy single form remains valid", singleAccepts(changed));
      check("collection refuses noncanonical member", refuses(wrapper(changed, SECOND)));
    }
    for (String name : List.of("\"\\u03bb\"", "\"\\ud83d\\ude00\"", "\"\\u000a\"",
        "\"\\u001F\"", "\"\\ud800\"", "\"\\udfff\"")) {
      check("alternate escape or surrogate " + name, refuses(wrapper(plan(name, "b2"), SECOND)));
    }
    for (String label : List.of("b", "b00", "b01", "b-1", "b+1", "b٢", "b2147483648", "b99999999999")) {
      check("invalid bounded label " + label, refuses(wrapper(plan("\"first\"", label), SECOND)));
    }
    check("reverse numeric order", refuses(wrapper(SECOND, FIRST)));
    check("duplicate method", refuses(wrapper(FIRST, plan("\"second\"", "b2"))));
    check("duplicate full worker", refuses(wrapper(FIRST, plan("\"first\"", "b10"))));
    check("same name different full ID", exactMembers(FIRST,
        plan("\"first\"", "b10").replace("\"ns\":\"v\"", "\"ns\":\"default\"")));
    check("changed unit with unchanged owner refused", refuses(wrapper(FIRST,
        plan("\"first\"", "b10").replace("\"unit\":\"main\"", "\"unit\":\"other\""))));
    check("valid dotted module owner", exactMembers(
        FIRST.replace("\"module\":\"Main\"", "\"module\":\"Main.Nested\"")
            .replace("hs/main/Main", "hs/main/Main/Nested"),
        SECOND.replace("\"module\":\"Main\"", "\"module\":\"Main.Nested\"")
            .replace("hs/main/Main", "hs/main/Main/Nested")));
    check("owner mismatch", refuses(wrapper(FIRST, SECOND.replace("hs/main/Main", "hs/other/Main"))));
    check("doc mismatch", refuses(wrapper(FIRST, SECOND.replace(D, "c".repeat(64)))));
    check("source mismatch", refuses(wrapper(FIRST, SECOND.replace(S, "c".repeat(64)))));
    check("unknown gate", refuses(wrapper(FIRST.replace(Plan.GATE, "native-plan-v99"), SECOND)));
    check("valid v1.5 member stays valid singly", singleAccepts(tailMember()));
    check("v1.5 member outside collection", refuses(wrapper(tailMember(), SECOND)));
    check("wrong RETURN constant", refuses(wrapper(FIRST.replace(
        "\"value\":2},{\"op\":\"ireturn\"", "\"value\":0},{\"op\":\"ireturn\""), SECOND)));
    check("missing member", refuses(wrapper(FIRST)));
    check("zero members", refuses(wrapper()));
    check("three members", refuses(wrapper(FIRST, SECOND, plan("\"third\"", "b11"))));
    check("members must be strings", refuses("{\"method_plan_collection_schema\":1,\"plans\":[{},{}]}"));
    String wire = wrapper(FIRST, SECOND);
    check("wrapper whitespace", refuses(" " + wire));
    check("wrapper trailing whitespace", refuses(wire + "\n"));
    check("wrapper alternate escape", refuses(wire.replace("method_plan_collection_schema", "method_plan_collection_\\u0073chema")));
    check("wrapper wrong key order", refuses("{\"plans\":" + wire.substring(wire.indexOf('['), wire.length() - 1)
        + ",\"method_plan_collection_schema\":1}"));
    check("duplicate wrapper key", refuses(wire.replace("\"plans\":", "\"plans\":[],\"plans\":")));
    check("extra wrapper key", refuses(wire.replace("\"plans\":", "\"other\":0,\"plans\":")));
    for (String version : List.of("0", "2", "1.0", "+1", "01", "\"1\"", "null")) {
      check("invalid wrapper version " + version, refuses(wire.replace("schema\":1", "schema\":" + version)));
    }
    check("BOM", refuses("\ufeff" + wire));
    check("null bytes", refuses((byte[]) null));
    for (byte[] bad : List.of(new byte[] {(byte) 0xc0,(byte) 0xaf},
        new byte[] {(byte) 0xed,(byte) 0xa0,(byte) 0x80},
        new byte[] {(byte) 0xf0,(byte) 0x9f}, new byte[] {(byte) 0xff})) {
      check("malformed UTF-8", refuses(bad));
    }
    check("empty input", refuses(new byte[0]));
    check("total byte cap before parse", refuses(new byte[PlanDecode.MAX_BYTES + 1]));
    spellingChecks();
    boundaryChecks();
    immutableChecks();
    if (failures != 0) throw new AssertionError(failures + " of " + checks + " collection checks failed");
    System.out.println("PlanCollectionCheck: " + checks + " checks passed");
  }

  private static void boundaryChecks() {
    String second = SECOND;
    int baseline = bytes(wrapper(plan("\"x\"", "b2"), second)).length;
    if ((baseline & 1) != 0) {
      second = plan("\"second\"", "b100");
      baseline = bytes(wrapper(plan("\"x\"", "b2"), second)).length;
    }
    int length = 1 + (PlanDecode.MAX_BYTES - baseline) / 2;
    String at = wrapper(plan("\"" + "x".repeat(length) + "\"", "b2"), second);
    check("exact 1MiB total wrapper", bytes(at).length == PlanDecode.MAX_BYTES
        && PlanCollection.decode(bytes(at)).plans().size() == 2);
    check("two bytes beyond cap", refuses(wrapper(plan("\"" + "x".repeat(length + 1) + "\"", "b2"), second)));
    String large = plan("\"" + "\\\\".repeat(90000) + "\"", "b2");
    String largeSecond = plan("\"" + "\\\\".repeat(90000) + "x\"", "b10");
    check("escaped aggregate bound", bytes(large).length < PlanDecode.MAX_BYTES
        && bytes(largeSecond).length < PlanDecode.MAX_BYTES
        && bytes(wrapper(large, largeSecond)).length > PlanDecode.MAX_BYTES
        && refuses(wrapper(large, largeSecond)));
    String unicode = plan("\"" + "😀".repeat(70000) + "\"", "b2");
    String unicodeSecond = plan("\"" + "😀".repeat(70000) + "x\"", "b10");
    String unicodeWire = wrapper(unicode, unicodeSecond);
    check("UTF-8 bytes not UTF-16 length", unicodeWire.length() < PlanDecode.MAX_BYTES
        && bytes(unicode).length < PlanDecode.MAX_BYTES && bytes(unicodeSecond).length < PlanDecode.MAX_BYTES
        && bytes(unicodeWire).length > PlanDecode.MAX_BYTES && refuses(unicodeWire));
  }
}
