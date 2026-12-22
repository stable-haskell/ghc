// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Focused triad for recording the forwarded-marker fact during
 * {@code Linker.indexManifest} instead of re-scanning every binding row
 * in {@code forwardedExpected} (cold JFR origins: {@code
 * Linker.forwardedExpected} 58 Temurin / 141 Graal samples,
 * {@code Linker.indexManifest} 92/100, {@code Linker.unitName} 116
 * sampled allocations on the measured cold link).
 *
 * <p>Regression: on the base code the {@code forwardedKnown} field does
 * not exist, so this check fails immediately; after the change indexed
 * modules answer from the recorded fact while unindexed modules keep
 * the original scan. The recorded-fact and scan paths share the single
 * {@code forwardedDigest} witness helper (digest plus missing-bytes
 * refusal); before that simplification the helper does not exist.</p>
 *
 * <p>Positive: a plain module answers null and records {@code false}; a
 * forwarded module answers exactly {@code SHA-256(manifest bytes)} and
 * records {@code true}; clearing the record restores the scan fallback
 * with the identical digest (marked) or null (unmarked, even with its
 * manifest bytes removed — unmarked modules need no witness); an absent
 * module answers null uncached.</p>
 *
 * <p>Negative: malformed forwarded markers still refuse at index time
 * ({@code false} value, {@code result_reps} present, non-function kind),
 * and a forwarded module whose manifest bytes are missing refuses in
 * {@code forwardedExpected} with the original message on both the
 * recorded-fact and scan paths, without poisoning the payload cache.</p>
 */
public final class LinkerColdForwardedIndexCheck {
  private LinkerColdForwardedIndexCheck() {}

  public static void main(String[] args) throws Exception {
    // Regression probe: the recorded-fact surface itself.
    Field knownField = field("forwardedKnown");
    // Regression probe: the single shared witness helper itself.
    Method digestHelper;
    try {
      digestHelper = Linker.class.getDeclaredMethod("forwardedDigest", String.class);
    } catch (NoSuchMethodException missing) {
      throw new AssertionError(
          "regression: Linker.forwardedDigest absent (pre-simplification code)", missing);
    }
    check("regression single forwardedDigest helper exists",
        digestHelper.getReturnType() == byte[].class, String.valueOf(digestHelper));

    Linker plain = new Linker(jar("p1", "Plain", plainBinding("p1", "Plain", "f")));
    String plainId = "Plain\u0000p1";
    check("positive plain records false",
        Boolean.FALSE.equals(known(plain, plainId)), String.valueOf(known(plain, plainId)));
    check("positive plain expected is null", forwardedExpected(plain, plainId) == null, "non-null");
    check("positive plain payload cached",
        payloads(plain).containsKey(plainId) && payloads(plain).get(plainId) == null, "uncached");

    byte[] forwardedBytes = manifestBytes("p1", "Fwd", List.of(forwardedBinding("p1", "Fwd", "g")));
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/p1/Fwd.link.json", forwardedBytes);
    Linker fwd = new Linker(jar);
    String fwdId = "Fwd\u0000p1";
    check("positive forwarded records true",
        Boolean.TRUE.equals(known(fwd, fwdId)), String.valueOf(known(fwd, fwdId)));
    byte[] expected = WiredImage.sha256(forwardedBytes);
    byte[] got = forwardedExpected(fwd, fwdId);
    check("positive forwarded digest exact", Arrays.equals(expected, got), "digest mismatch");
    check("positive forwarded repeat cached identical",
        Arrays.equals(expected, forwardedExpected(fwd, fwdId)), "second call differs");

    // Fallback: with the record (and payload cache) cleared, the
    // original binding-row scan must produce the identical digest.
    known(fwd).clear();
    payloads(fwd).clear();
    check("positive scan fallback digest identical",
        Arrays.equals(expected, forwardedExpected(fwd, fwdId)), "fallback differs");

    // Fallback for an unmarked module: the scan answers null and caches
    // it, and removing its manifest bytes changes nothing (only a marked
    // module needs the forwardedDigest witness).
    known(plain).clear();
    payloads(plain).clear();
    check("positive plain scan fallback is null", forwardedExpected(plain, plainId) == null,
        "non-null");
    check("positive plain scan fallback cached",
        payloads(plain).containsKey(plainId) && payloads(plain).get(plainId) == null, "uncached");
    payloads(plain).clear();
    linkJsonByModule(plain).remove(plainId);
    check("positive plain without manifest bytes is null",
        forwardedExpected(plain, plainId) == null, "non-null");

    // Absent module: null, and never cached (a later ingest must see it).
    String absentId = "Absent\u0000p1";
    check("positive absent module is null", forwardedExpected(fwd, absentId) == null, "non-null");
    check("positive absent module stays uncached",
        !payloads(fwd).containsKey(absentId), "poisoned cache");

    // Negative: malformed forwarded markers refuse during indexing.
    checkRefused("negative forwarded false refused",
        jar("p1", "Bad", badForwarded("p1", "Bad", "f", Boolean.FALSE, "function", false)),
        "\"forwarded\" must be Boolean true");
    checkRefused("negative forwarded with result_reps refused",
        jar("p1", "Bad", badForwarded("p1", "Bad", "f", Boolean.TRUE, "function", true)),
        "forbids \"result_reps\"");
    checkRefused("negative forwarded on non-function refused",
        jar("p1", "Bad", badForwarded("p1", "Bad", "f", Boolean.TRUE, "constant", false)),
        "only permitted on a \"function\" binding");

    // Negative: forwarded module stripped of its manifest bytes refuses
    // in forwardedExpected with the original message (digest coverage).
    Linker stripped = new Linker(jarOf(forwardedBytes, "hs/p1/Fwd.link.json"));
    payloads(stripped).clear();
    linkJsonByModule(stripped).remove(fwdId);
    try {
      forwardedExpected(stripped, fwdId);
      throw new AssertionError("negative missing manifest bytes unexpectedly accepted");
    } catch (Linker.Refused refused) {
      check("negative missing manifest bytes refused",
          refused.getMessage().contains("missing manifest bytes for GhcForwarders"),
          refused.getMessage());
    }

    // Negative via the scan fallback: clearing the recorded fact must
    // refuse identically (same single helper), cache nothing, and a
    // restored manifest must then answer the exact digest.
    Linker strippedScan = new Linker(jarOf(forwardedBytes, "hs/p1/Fwd.link.json"));
    known(strippedScan).clear();
    payloads(strippedScan).clear();
    linkJsonByModule(strippedScan).remove(fwdId);
    try {
      forwardedExpected(strippedScan, fwdId);
      throw new AssertionError("negative scan missing manifest bytes unexpectedly accepted");
    } catch (Linker.Refused refused) {
      check("negative scan missing manifest bytes refused",
          refused.getMessage().contains("missing manifest bytes for GhcForwarders"),
          refused.getMessage());
    }
    check("negative scan refusal caches nothing",
        !payloads(strippedScan).containsKey(fwdId), "poisoned cache");
    linkJsonByModule(strippedScan).put(fwdId, forwardedBytes);
    check("positive scan digest after bytes restored",
        Arrays.equals(expected, forwardedExpected(strippedScan, fwdId)), "digest mismatch");
    System.out.println("ok linker cold forwarded-index triad");
  }

  // ------------------------------------------------------------ fixtures

  private static Map<String, Object> id(String unit, String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v", "unit", unit);
  }

  private static Map<String, Object> plainBinding(String unit, String module, String name) {
    return Map.of("id", id(unit, module, name), "refs", List.of(), "kind", "function", "label", 0,
        "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int"));
  }

  private static Map<String, Object> forwardedBinding(String unit, String module, String name) {
    Map<String, Object> row = new HashMap<>();
    row.put("id", id(unit, module, name));
    row.put("refs", List.of());
    row.put("kind", "function");
    row.put("label", 0);
    row.put("arity", 1);
    row.put("arg_reps", List.of("int"));
    row.put("forwarded", Boolean.TRUE);
    return row;
  }

  private static Map<String, Object> badForwarded(String unit, String module, String name,
      Object forwarded, String kind, boolean withResultReps) {
    Map<String, Object> row = new HashMap<>(forwardedBinding(unit, module, name));
    row.put("forwarded", forwarded);
    row.put("kind", kind);
    if (withResultReps) {
      row.put("result_reps", List.of("int"));
    }
    return row;
  }

  private static byte[] manifestBytes(String unit, String module, List<Object> bindings) {
    return Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3), Map.entry("rts_abi", Abi.RTS_ABI),
        Map.entry("unit", unit), Map.entry("module", module), Map.entry("class", "hs/" + unit + "/" + module),
        Map.entry("bindings", bindings), Map.entry("imports", List.of()),
        Map.entry("statics", List.of()), Map.entry("constructors", List.of()),
        Map.entry("static_defs", List.of()))).getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, byte[]> jar(String unit, String module, Map<String, Object> binding) {
    return jarOf(manifestBytes(unit, module, List.of(binding)), "hs/" + unit + "/" + module + ".link.json");
  }

  private static Map<String, byte[]> jarOf(byte[] bytes, String name) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put(name, bytes);
    return jar;
  }

  // ------------------------------------------------------------ reflection

  private static Field field(String name) throws Exception {
    try {
      Field field = Linker.class.getDeclaredField(name);
      field.setAccessible(true);
      return field;
    } catch (NoSuchFieldException missing) {
      throw new AssertionError("regression: Linker." + name + " absent (pre-fix code)", missing);
    }
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Boolean> known(Linker linker) throws Exception {
    return (Map<String, Boolean>) field("forwardedKnown").get(linker);
  }

  private static Boolean known(Linker linker, String module) throws Exception {
    return known(linker).get(module);
  }

  @SuppressWarnings("unchecked")
  private static Map<String, byte[]> payloads(Linker linker) throws Exception {
    Field field = Linker.class.getDeclaredField("forwardedPayloads");
    field.setAccessible(true);
    return (Map<String, byte[]>) field.get(linker);
  }

  @SuppressWarnings("unchecked")
  private static Map<String, byte[]> linkJsonByModule(Linker linker) throws Exception {
    Field field = Linker.class.getDeclaredField("linkJsonByModule");
    field.setAccessible(true);
    return (Map<String, byte[]>) field.get(linker);
  }

  private static byte[] forwardedExpected(Linker linker, String module) throws Exception {
    Method method = Linker.class.getDeclaredMethod("forwardedExpected", String.class);
    method.setAccessible(true);
    try {
      return (byte[]) method.invoke(linker, module);
    } catch (InvocationTargetException wrapped) {
      if (wrapped.getCause() instanceof Linker.Refused refused) {
        throw refused;
      }
      throw wrapped;
    }
  }

  private static void checkRefused(String label, Map<String, byte[]> jar, String needle) {
    try {
      new Linker(jar);
      throw new AssertionError(label + ": unexpectedly accepted");
    } catch (Linker.Refused refused) {
      check(label, refused.getMessage().contains(needle), refused.getMessage());
    } catch (Json.Refused refused) {
      throw new AssertionError(label + ": wrong refusal type: " + refused.getMessage(), refused);
    }
  }

  private static void check(String label, boolean condition, String detail) {
    if (!condition) {
      throw new AssertionError(label + ": " + detail);
    }
    System.out.println("ok " + label);
  }
}
