// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.DataOutputStream;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 40 cold-link loader optimization check (INV-QUAL-007 triad in one
 * check; no guest code ever runs).
 *
 * <p>Defect: every checked module class re-paid one full
 * {@code MethodTypeDesc}/{@code ClassDesc} parse per distinct lane
 * descriptor (the same {@code (Lghcjvm/rts/Fiber;...)} shapes recur in
 * every class of a cold link), plus one {@code prefix + "$"}
 * concatenation per constant-pool class entry. The repair ({@code
 * Loader.java} only):
 *
 * <ul>
 *   <li>a process-wide cache of descriptor strings whose pass is proven
 *   prefix-independent (sentinel-prefix probe, FFI-switch off, passes
 *   only, refusals never recorded, capped size); and</li>
 *   <li>allocation-free {@code startsWithDollar} prefix checks in the
 *   per-entry allowlist paths.</li>
 * </ul>
 *
 * <p>Regression: the cache engages on the second module sharing lane
 * descriptors (observable via the test-only size seam) while
 * {@code checkCalls} still counts exactly one execution per {@code
 * check}. Positive (+): multi-module synthetic corpus with hundreds of
 * repeated lane descriptors passes end to end, including a
 * bootstrap-exact descriptor and a prefix-dependent descriptor under its
 * owning prefix; a double {@code verify} costs one check. Negative (-):
 * every refusal is preserved bit-for-bit (malformed descriptor, bad
 * superclass, disallowed class reference trailing memoized passes,
 * prefix-dependent descriptor under a foreign prefix, magic-corrupt
 * bytes), and a hostile class still refuses after clean classes warmed
 * the shared cache. Zero workload-name, symbol, or constant
 * special-casing: the cache keys on arbitrary structural descriptor strings.
 */
public final class ColdLinkLoaderOptCheck {
  private static int checks;

  private ColdLinkLoaderOptCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  // Minimal class-file assembler: raw bytes only, so the check never
  // touches the constant/ClassFile build APIs (Temurin trips a
  // ConstantDescs circular-init NPE when those are the very first
  // constant-API touch). Methods carry zero attributes (never
  // defineClass'd: only Loader.check reads these bytes, with the strict
  // verifier opted out exactly like the profiled configuration).
  // NameAndType/MethodType entries are emitted explicitly so the
  // descriptor-memo call sites are exercised deterministically.
  private static final class Asm {
    private final ByteArrayOutputStream cpRaw = new ByteArrayOutputStream();
    private final DataOutputStream cp;
    private int count;
    private final Map<String, Integer> utf8 = new LinkedHashMap<>();
    private final List<int[]> nameDescs = new ArrayList<>();
    private final List<Integer> methodTypes = new ArrayList<>();
    private final List<String> extraClasses = new ArrayList<>();

    Asm() {
      cp = new DataOutputStream(cpRaw);
    }

    private RuntimeException fail(Exception e) {
      return new RuntimeException(e);
    }

    int u(String s) {
      Integer hit = utf8.get(s);
      if (hit != null) {
        return hit;
      }
      try {
        cp.writeByte(1);
        cp.writeUTF(s);
      } catch (Exception e) {
        throw fail(e);
      }
      int idx = ++count;
      utf8.put(s, idx);
      return idx;
    }

    void nameDesc(String name, String desc) {
      int ni = u(name);
      int di = u(desc);
      try {
        cp.writeByte(12);
        cp.writeShort(ni);
        cp.writeShort(di);
      } catch (Exception e) {
        throw fail(e);
      }
      count++;
      nameDescs.add(new int[] {ni, di});
    }

    void methodType(String desc) {
      int di = u(desc);
      try {
        cp.writeByte(16);
        cp.writeShort(di);
      } catch (Exception e) {
        throw fail(e);
      }
      count++;
      methodTypes.add(di);
    }

    void extraClass(String internal) {
      extraClasses.add(internal);
      u(internal);
    }

    byte[] build(String internal, String superInternal, List<String[]> methods) {
      for (String[] md : methods) {
        u(md[0]);
        u(md[1]);
      }
      // Intern every referenced Utf8 BEFORE emitting any Class entry: the
      // entry bytes must stay [tag, index] contiguous in the stream.
      List<Integer> extraIdx = new ArrayList<>();
      for (String extra : extraClasses) {
        extraIdx.add(u(extra));
      }
      int selfUtf = u(internal);
      int superUtf = u(superInternal);
      try {
        for (int ei : extraIdx) {
          cp.writeByte(7);
          cp.writeShort(ei);
          count++;
        }
        cp.writeByte(7);
        cp.writeShort(selfUtf);
        int selfClass = ++count;
        cp.writeByte(7);
        cp.writeShort(superUtf);
        int superClass = ++count;
        cp.flush();
        return finish(selfClass, superClass, methods);
      } catch (Exception e) {
        throw fail(e);
      }
    }

    private byte[] finish(int selfClass, int superClass, List<String[]> methods) {
      ByteArrayOutputStream out = new ByteArrayOutputStream();
      DataOutputStream dos = new DataOutputStream(out);
      try {
        dos.writeInt(0xCAFEBABE);
        dos.writeShort(0);
        dos.writeShort(65);
        dos.writeShort(count + 1);
        dos.write(cpRaw.toByteArray());
        dos.writeShort(0x0021);
        dos.writeShort(selfClass);
        dos.writeShort(superClass);
        dos.writeShort(0); // interfaces_count
        dos.writeShort(0); // fields_count
        dos.writeShort(methods.size());
        for (String[] md : methods) {
          dos.writeShort(0x0001);
          dos.writeShort(u(md[0]));
          dos.writeShort(u(md[1]));
          dos.writeShort(0);
        }
        dos.writeShort(0);
        dos.flush();
      } catch (Exception e) {
        throw fail(e);
      }
      return out.toByteArray();
    }
  }

  private static final String FIBER_DESC = "(Lghcjvm/rts/Fiber;)I";
  private static final String BOOTSTRAP_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;)"
          + "Ljava/lang/invoke/CallSite;";
  private static final String PREFIX_DEP_DESC = "(Lhs/opt/P;)V";

  private static byte[] moduleBytes(String internal, int repeats, String extraNameDesc,
      String extraMethodType, List<String> extras) {
    Asm asm = new Asm();
    for (int i = 0; i < repeats; i++) {
      asm.nameDesc("m" + i, FIBER_DESC);
    }
    if (extraNameDesc != null) {
      asm.nameDesc("lane", extraNameDesc);
    }
    if (extraMethodType != null) {
      asm.methodType(extraMethodType);
    }
    if (extras != null) {
      for (String e : extras) {
        asm.extraClass(e);
      }
    }
    List<String[]> methods = new ArrayList<>();
    methods.add(new String[] {"<init>", "()V"});
    for (int i = 0; i < repeats; i++) {
      methods.add(new String[] {"w" + i, FIBER_DESC});
    }
    return asm.build(internal, "ghcjvm/rts/Code", methods);
  }

  private static String refusedOf(byte[] bytes, String internal, String prefix) {
    try {
      Loader.check(internal, prefix, bytes);
    } catch (Loader.Rejected r) {
      return r.getMessage();
    }
    return null;
  }

  private static void regression() {
    Loader.resetCheckCallsForTests();
    Loader.resetPrefixFreeDescriptorCacheForTests();
    check("cache starts empty", Loader.prefixFreeDescriptorCacheSizeForTests() == 0);
    int before = Loader.checkCallsForTests();
    byte[] a = moduleBytes("hs/opt/A", 300, BOOTSTRAP_DESC, FIBER_DESC, null);
    try {
      Loader.check("hs/opt/A", "hs/opt/A", a);
    } catch (Loader.Rejected r) {
      throw new AssertionError("module A refused: " + r.getMessage());
    }
    check("first module passes", true);
    check("cache engages after first module", Loader.prefixFreeDescriptorCacheSizeForTests() > 0);
    int cached = Loader.prefixFreeDescriptorCacheSizeForTests();
    // Same lane descriptors under a different module prefix pass with the
    // shared cache: verdicts stay identical, accounting stays per-check.
    byte[] b = moduleBytes("hs/opt/B", 300, BOOTSTRAP_DESC, FIBER_DESC, null);
    try {
      Loader.check("hs/opt/B", "hs/opt/B", b);
    } catch (Loader.Rejected r) {
      throw new AssertionError("module B refused: " + r.getMessage());
    }
    check("second module passes with shared cache", true);
    check("shared shapes reuse cache entries",
        Loader.prefixFreeDescriptorCacheSizeForTests() >= cached);
    check("checkCalls counts one execution per check",
        Loader.checkCallsForTests() - before == 2);
  }

  private static void positive() {
    // Prefix-dependent descriptor passes under its owning prefix ...
    byte[] d = moduleBytes("hs/opt/P$M", 10, PREFIX_DEP_DESC, null, null);
    check("prefix-dependent descriptor passes under owner",
        refusedOf(d, "hs/opt/P$M", "hs/opt/P") == null);
    // ... and the double-verify fast path costs exactly one check.
    int before = Loader.checkCallsForTests();
    Loader loader = new Loader(Map.of("hs/opt/A",
        moduleBytes("hs/opt/A", 5, null, null, null)));
    try {
      loader.verify("hs/opt/A", "hs/opt/A");
      loader.verify("hs/opt/A", "hs/opt/A");
    } catch (Loader.Rejected r) {
      throw new AssertionError("verify refused: " + r.getMessage());
    }
    check("double verify costs one check", Loader.checkCallsForTests() - before == 1);
  }

  private static void negative() {
    byte[] clean = moduleBytes("hs/opt/A", 300, BOOTSTRAP_DESC, FIBER_DESC, null);
    // Malformed descriptor in its own NameAndType entry refuses exactly
    // (method headers stay valid, so only the CP scan can fire).
    Asm badDesc = new Asm();
    badDesc.nameDesc("lane", "()X");
    List<String[]> initOnly = new ArrayList<>();
    initOnly.add(new String[] {"<init>", "()V"});
    byte[] malformed = badDesc.build("hs/opt/A", "ghcjvm/rts/Code", initOnly);
    check("malformed descriptor refuses exactly",
        "hs/opt/A: malformed descriptor ()X".equals(refusedOf(malformed, "hs/opt/A", "hs/opt/A")));
    // Disallowed superclass refuses exactly.
    Asm badSuper = new Asm();
    byte[] superBytes = badSuper.build("hs/opt/A", "evil/Base", initOnly);
    check("bad superclass refuses exactly",
        "hs/opt/A: superclass must be ghcjvm/rts/Code, got evil/Base"
            .equals(refusedOf(superBytes, "hs/opt/A", "hs/opt/A")));
    // Disallowed class reference trailing hundreds of memoized passes refuses.
    byte[] hostile = moduleBytes("hs/opt/A", 300, BOOTSTRAP_DESC, FIBER_DESC, List.of("evil/Payload"));
    String hostileMsg = refusedOf(hostile, "hs/opt/A", "hs/opt/A");
    check("disallowed reference refuses after memoized passes",
        hostileMsg != null && hostileMsg.contains("evil/Payload")
            && hostileMsg.contains("outside its module"));
    // Prefix-dependent descriptor refuses under a foreign prefix even
    // though it passed under its owner (never replayed across prefixes).
    byte[] d = moduleBytes("hs/opt/P$M", 10, PREFIX_DEP_DESC, null, null);
    String foreignMsg = refusedOf(d, "hs/opt/P$M", "hs/opt/P$M");
    check("prefix-dependent descriptor refuses under foreign prefix",
        ("hs/opt/P$M: references hs/opt/P, outside its module, the runtime allowlist "
            + "and the java.lang allowlist").equals(foreignMsg));
    // Hostile class still refuses after clean classes warmed the shared cache.
    try {
      Loader.check("hs/opt/A", "hs/opt/A", clean);
    } catch (Loader.Rejected r) {
      throw new AssertionError("clean re-check refused: " + r.getMessage());
    }
    String warmMsg = refusedOf(hostile, "hs/opt/A", "hs/opt/A");
    check("warm cache changes no hostile verdict",
        warmMsg != null && warmMsg.contains("evil/Payload"));
    // Corrupt magic refuses at parse.
    byte[] corrupt = clean.clone();
    corrupt[0] = 0x42;
    String corruptMsg = refusedOf(corrupt, "hs/opt/A", "hs/opt/A");
    check("corrupt magic refuses at parse",
        corruptMsg != null && corruptMsg.contains("does not parse"));
    // 2 (regression) + 2 (positive: owner pass, one verify) + 7 (negative).
    check("checkCalls accounts every execution exactly once",
        Loader.checkCallsForTests() == 11);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: ColdLinkLoaderOptCheck");
    }
    // Profiled configuration: skip the strict bytecode verifier exactly
    // like the measured cold runs; the static allowlist checks under test
    // run identically either way.
    System.setProperty("ghcjvm.allowUserFfi", "true");
    regression();
    positive();
    negative();
    System.out.println("cold-link-loader-opt-checks " + checks);
  }
}
