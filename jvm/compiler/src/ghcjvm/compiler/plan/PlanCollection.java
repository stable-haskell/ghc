// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.plan;

import java.nio.ByteBuffer;
import java.nio.CharBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * Bounded, canonical two-method transport (ADR 0026 additive collection).
 * This helper does no I/O, hashing, source admission or target resolution.
 * Document/full-ordinal identity and archive checks remain caller obligations.
 */
public final class PlanCollection {
  private PlanCollection() {}

  private static final Set<String> KEYS =
      Set.of("method_plan_collection_schema", "plans");
  // The gate check shares Plan.ALL_GATE_SET (the same admission every
  // other lane enforces); the return-only profile below still refuses
  // non-return shapes such as the v1.5 tail transfer.
  private static final Set<String> RETURN_GATES = Plan.ALL_GATE_SET;

  /** Immutable decoded pair, retaining exact original member/wrapper bytes. */
  public static final class Pair {
    private final List<Plan.PlanData> plans;
    private final List<byte[]> members;
    private final byte[] collection;

    private Pair(List<Plan.PlanData> plans, byte[] first, byte[] second, byte[] collection) {
      this.plans = List.copyOf(plans);
      this.members = List.of(first.clone(), second.clone());
      this.collection = collection.clone();
    }

    /** Existing Plan records recursively copy their list-valued fields. */
    public List<Plan.PlanData> plans() { return plans; }

    /** A fresh immutable list of fresh arrays on every call. */
    public List<byte[]> planBytes() {
      return List.of(members.get(0).clone(), members.get(1).clone());
    }

    /** A fresh copy, never an alias of input or stored evidence. */
    public byte[] collectionBytes() { return collection.clone(); }
  }

  /** Decode only exact canonical, strictly UTF-8, ascending two-member wire. */
  public static Pair decode(byte[] exactUtf8) throws PlanRefused {
    if (exactUtf8 == null || exactUtf8.length > PlanDecode.MAX_BYTES) {
      throw new PlanRefused("collection missing or exceeds total 1MiB byte bound");
    }
    byte[] original = exactUtf8.clone();
    try {
      String text = utf8(original);
      Object value = PlanJson.parse(text);
      if (!(value instanceof Map<?, ?> root) || !root.keySet().equals(KEYS)
          || !(root.get("method_plan_collection_schema") instanceof Long version)
          || version.longValue() != 1
          || !(root.get("plans") instanceof List<?> members) || members.size() != 2
          || !(members.get(0) instanceof String first)
          || !(members.get(1) instanceof String second)) {
        throw new PlanRefused("collection requires schema 1 and exactly two plan strings");
      }
      requireCanonical(value, original);
      byte[] firstBytes = utf8(first);
      byte[] secondBytes = utf8(second);
      Plan.PlanData left = member(first, firstBytes);
      Plan.PlanData right = member(second, secondBytes);
      if (!left.method().owner().equals(right.method().owner())
          || !left.docSha256().equals(right.docSha256())
          || !left.sourceSha256().equals(right.sourceSha256())) {
        throw new PlanRefused("collection owner or document/source hashes differ");
      }
      if (left.worker().equals(right.worker())) {
        throw new PlanRefused("collection four-field worker is duplicated");
      }
      if (label(left.method().name()) >= label(right.method().name())) {
        throw new PlanRefused("collection targets are duplicated or not in numeric order");
      }
      return new Pair(List.of(left, right), firstBytes, secondBytes, original);
    } catch (PlanRefused refusal) {
      throw refusal;
    } catch (RuntimeException failure) {
      throw new PlanRefused("collection unreadable: " + failure.getClass().getSimpleName());
    }
  }

  private static Plan.PlanData member(String text, byte[] original) {
    requireCanonical(PlanJson.parse(text), original);
    Plan.PlanData plan = PlanDecode.decode(text);
    PlanVerify.verify(plan);
    List<Plan.Op> code = plan.code();
    int size = code.size();
    if (!RETURN_GATES.contains(plan.admission().gate()) || size < 2
        || !(code.get(size - 2) instanceof Plan.LdcIntOp status)
        || status.value() != Plan.RETURN_STATUS
        || !(code.get(size - 1) instanceof Plan.IreturnOp)) {
      throw new PlanRefused("collection member is not in the return-only profile");
    }
    // Verification already rejects tail ops on all permitted gates.
    label(plan.method().name());
    return plan;
  }

  private static int label(String name) {
    if (name.length() < 2 || name.length() > 11 || name.charAt(0) != 'b'
        || (name.length() > 2 && name.charAt(1) == '0')) {
      throw new PlanRefused("collection method is not canonical b<label>");
    }
    long value = 0;
    for (int i = 1; i < name.length(); i++) {
      char c = name.charAt(i);
      if (c < '0' || c > '9') {
        throw new PlanRefused("collection label is not ASCII decimal");
      }
      value = value * 10 + c - '0';
    }
    if (value > Integer.MAX_VALUE) {
      throw new PlanRefused("collection label exceeds bounded int");
    }
    return (int) value;
  }

  private static String utf8(byte[] bytes) {
    try {
      return StandardCharsets.UTF_8.newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .decode(ByteBuffer.wrap(bytes)).toString();
    } catch (CharacterCodingException failure) {
      throw new PlanRefused("collection is not strict UTF-8");
    }
  }

  private static byte[] utf8(String text) {
    try {
      ByteBuffer encoded = StandardCharsets.UTF_8.newEncoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .encode(CharBuffer.wrap(text));
      byte[] bytes = new byte[encoded.remaining()];
      encoded.get(bytes);
      return bytes;
    } catch (CharacterCodingException failure) {
      throw new PlanRefused("collection string contains an unpaired surrogate");
    }
  }

  // Collection-only lexical guard. Existing single-plan parsing stays lax
  // where historically accepted. Compare ORIGINAL bytes; never return a
  // normalized member. Sorted keys/minimal escapes match PlanModel encoding.
  private static void requireCanonical(Object value, byte[] original) {
    StringBuilder canonical = new StringBuilder();
    render(value, canonical);
    if (!Arrays.equals(original, utf8(canonical.toString()))) {
      throw new PlanRefused("collection/member JSON is not exact canonical encoding");
    }
  }

  private static void render(Object value, StringBuilder out) {
    if (value instanceof String string) {
      quote(string, out);
    } else if (value instanceof Long integer) {
      // Every numeric JSON field in PlanModel is an Int32. Int64 constants
      // are decimal STRINGS. Do not let old decoder casts change the value.
      if (integer.longValue() < Integer.MIN_VALUE || integer.longValue() > Integer.MAX_VALUE) {
        throw new PlanRefused("collection JSON integer exceeds the plan Int32 encoding");
      }
      out.append(integer.longValue());
    } else if (value instanceof Boolean bool) {
      out.append(bool.booleanValue());
    } else if (value == null) {
      out.append("null");
    } else if (value instanceof List<?> list) {
      out.append('[');
      for (int i = 0; i < list.size(); i++) {
        if (i != 0) out.append(',');
        render(list.get(i), out);
      }
      out.append(']');
    } else if (value instanceof Map<?, ?> map) {
      requirePlanSpellings(map);
      Map<String, Object> sorted = new TreeMap<>();
      for (Map.Entry<?, ?> entry : map.entrySet()) {
        if (!(entry.getKey() instanceof String key)) {
          throw new PlanRefused("collection object key is not a string");
        }
        sorted.put(key, entry.getValue());
      }
      out.append('{');
      boolean comma = false;
      for (Map.Entry<String, Object> entry : sorted.entrySet()) {
        if (comma) out.append(',');
        comma = true;
        quote(entry.getKey(), out);
        out.append(':');
        render(entry.getValue(), out);
      }
      out.append('}');
    } else {
      throw new PlanRefused("collection JSON number/type is not canonical");
    }
  }

  // Guard typed spellings before the legacy decoder can coerce them. Other
  // strings (including worker names) have no numeric or ASCII restriction.
  private static void requirePlanSpellings(Map<?, ?> map) {
    if ("ldc_long".equals(map.get("op"))) {
      if (!(map.get("value") instanceof String literal)) {
        throw new PlanRefused("collection ldc_long requires a decimal string");
      }
      try {
        if (!Long.toString(Long.parseLong(literal)).equals(literal)) {
          throw new PlanRefused("collection ldc_long spelling is not canonical Int64");
        }
      } catch (NumberFormatException failure) {
        throw new PlanRefused("collection ldc_long is outside canonical Int64");
      }
    }
    for (String key : List.of("doc_sha256", "source_sha256")) {
      if (!map.containsKey(key)) continue;
      if (!(map.get(key) instanceof String hash) || hash.length() != 64) {
        throw new PlanRefused("collection hash requires 64 ASCII hex characters");
      }
      for (int i = 0; i < hash.length(); i++) {
        char c = hash.charAt(i);
        if (!(c >= '0' && c <= '9' || c >= 'a' && c <= 'f' || c >= 'A' && c <= 'F')) {
          throw new PlanRefused("collection hash is not ASCII hex");
        }
      }
    }
  }

  private static void quote(String text, StringBuilder out) {
    String hex = "0123456789abcdef";
    out.append('"');
    for (int i = 0; i < text.length(); i++) {
      char c = text.charAt(i);
      switch (c) {
        case '"' -> out.append("\\\"");
        case '\\' -> out.append("\\\\");
        case '\b' -> out.append("\\b");
        case '\f' -> out.append("\\f");
        case '\n' -> out.append("\\n");
        case '\r' -> out.append("\\r");
        case '\t' -> out.append("\\t");
        default -> {
          if (c < 32) {
            out.append("\\u00").append(hex.charAt(c >>> 4)).append(hex.charAt(c & 15));
          } else if (Character.isHighSurrogate(c)) {
            if (i + 1 >= text.length() || !Character.isLowSurrogate(text.charAt(i + 1))) {
              throw new PlanRefused("collection string has an unpaired high surrogate");
            }
            out.append(c).append(text.charAt(++i));
          } else if (Character.isLowSurrogate(c)) {
            throw new PlanRefused("collection string has an unpaired low surrogate");
          } else {
            out.append(c);
          }
        }
      }
    }
    out.append('"');
  }
}
