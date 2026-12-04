// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * B2 checks: non-atomic ByteArray bulk ops and ByteString pack/scan parity
 * (P0 {@code perf-parity-100pct}: {@code bytestring-scan-alloc},
 * {@code bytearray-compare-copy}, {@code json-parse-render}).
 *
 * <p>Covers {@link ByteArrayOps#set}/{@link ByteArrayOps#copy}/
 * {@link ByteArrayOps#compare}/{@link ByteArrayOps#elemIndex} (single-
 * validation Object overloads), {@link ByteStringPackOps#tryPackShort}
 * (single-pass staging pack), and {@link ByteStringOps#tryIndexByte}:
 *
 * <ul>
 *   <li>regression: hot-helper Code-attribute inline sizes (C2/Graal
 *       {@code FreqInlineSize} budget), bulk compare/copy/pack/scan
 *       throughput smoke caps, and the zero-allocation invariant on
 *       aligned and unaligned slices (default JIT mode only; interpreted
 *       mode verifies verdicts and prints the metrics);
 *   <li>positive (+): empty, 1B, odd-length, 64B+, pinned vs unpinned,
 *       overlapping copy, prefix/mismatch boundaries, UTF-8/ASCII scan,
 *       exact-cap (512B) and counted/uncounted pack shapes;
 *   <li>negative (-): negative offset/len, {@code offset + len} int/long
 *       overflow, out-of-bounds, frozen mutation, and null carriers fail
 *       closed with the exact GHC RTS exceptions; the
 *       {@code memcpy range overlap} refusal fires only under
 *       {@code -Dghcjvm.checkPrimBounds=true} (default mode proves the
 *       same-buffer overlap copies exactly once with memmove semantics).
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.PerfByteStringOpsB2Check}.
 */
public final class PerfByteStringOpsB2Check {
  private PerfByteStringOpsB2Check() {}

  private static final java.util.List<String> FAILURES = new java.util.ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static boolean interpreted() {
    return String.valueOf(System.getProperty("java.vm.info")).contains("interpreted");
  }

  private static boolean checkPrimBounds() {
    return Boolean.getBoolean("ghcjvm.checkPrimBounds");
  }

  // ---------------------------------------------------------- fixtures

  private static Info consInfo() {
    return Info.constructor(
        "GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor("GHC.Internal.Types.[]", 1, new byte[0]);
  }

  private static Info w8Info() {
    return Info.constructor("GHC.Word.W8#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info intInfo() {
    return Info.constructor("GHC.Types.I#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info bsInfo() {
    return Info.constructor(
        "Data.ByteString.Internal.Type.BS",
        1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD});
  }

  private static Info fptrInfo() {
    return Info.constructor(
        "GHC.ForeignPtr.ForeignPtr", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info plainInfo() {
    return Info.constructor("GHC.ForeignPtr.PlainPtr", 1, new byte[] {Abi.REP_REF});
  }

  private static Scheduler scheduler() {
    return new Scheduler(1);
  }

  private static Fiber fiber(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.fuel = 1000;
    return f;
  }

  /** Evaluated {@code [Word8]} spine over {@code nil}, right-to-left. */
  private static Object byteSpine(Info cons, Info w8, Object nil, byte[] bytes) {
    Object acc = nil;
    for (int i = bytes.length - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.W1(w8, bytes[i] & 0xFFL), acc);
    }
    return acc;
  }

  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) ((i * 31 + seed) % 251);
    }
    return out;
  }

  private static ByteArray filled(boolean pinned, byte[] bytes) {
    ByteArray a = pinned
        ? ByteArrayOps.newPinnedByteArray(bytes.length)
        : ByteArrayOps.newByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      a.writeInt8(i, bytes[i]);
    }
    return a;
  }

  private static boolean payloadEquals(ByteArray a, byte[] want) {
    if (a.length() != want.length) {
      return false;
    }
    for (int i = 0; i < want.length; i++) {
      if (a.readInt8(i) != want[i]) {
        return false;
      }
    }
    return true;
  }

  private static byte[] packedBytes(Object bsVal, Info bsI, Info fpI, boolean unpacked) {
    if (!(bsVal instanceof Con c) || c.info != bsI) {
      return null;
    }
    int n = (int) c.word(0);
    Addr contents;
    if (unpacked) {
      if (!(c.ref(0) instanceof Addr a)) {
        return null;
      }
      contents = a;
    } else {
      if (!(c.ref(0) instanceof Con fp) || fp.info != fpI) {
        return null;
      }
      if (!(fp.ref(0) instanceof Addr a)) {
        return null;
      }
      contents = a;
    }
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = contents.readInt8Off(i);
    }
    return out;
  }

  // ---------------------------------------------------------- regression: inline sizes

  /**
   * Minimal class-file parser: maps {@code name + " " + descriptor} to the
   * total {@code Code}-attribute byte length (a stable javac-emitted proxy
   * for the C2/Graal inline budget of each helper).
   */
  private static java.util.Map<String, Integer> codeSizes(Class<?> cls) throws Exception {
    String res = cls.getName().replace('.', '/') + ".class";
    byte[] b;
    try (java.io.InputStream in = cls.getClassLoader().getResourceAsStream(res)) {
      if (in == null) {
        throw new IllegalStateException("no class bytes for " + res);
      }
      b = in.readAllBytes();
    }
    String[] cp = new String[u2(b, 8)];
    int p = 10;
    for (int i = 1; i < cp.length; i++) {
      int tag = b[p++] & 0xFF;
      switch (tag) {
        case 1 -> {
          int len = u2(b, p);
          cp[i] = new String(b, p + 2, len, java.nio.charset.StandardCharsets.UTF_8);
          p += 2 + len;
        }
        case 3, 4 -> p += 4;
        case 5, 6 -> {
          p += 8;
          i++;
        }
        case 7, 8, 16, 19, 20 -> p += 2;
        case 9, 10, 11, 12, 17, 18 -> p += 4;
        case 15 -> p += 3;
        default -> throw new IllegalStateException("bad cp tag " + tag);
      }
    }
    p += 6; // access, this, super
    p += 2 + 2 * u2(b, p); // interfaces
    p = skipMembers(b, p); // fields
    int methodCount = u2(b, p);
    p += 2;
    java.util.Map<String, Integer> out = new java.util.HashMap<>();
    for (int m = 0; m < methodCount; m++) {
      String name = cp[u2(b, p + 2)];
      String desc = cp[u2(b, p + 4)];
      int attrs = u2(b, p + 6);
      p += 8;
      int code = 0;
      for (int a = 0; a < attrs; a++) {
        String aname = cp[u2(b, p)];
        int alen = u4(b, p + 2);
        if ("Code".equals(aname)) {
          // True C2/Graal inline budget: the bytecode proper, not the
          // line-number/local-variable tables javac appends to the
          // attribute (info = max_stack/max_locals/code_length/code...).
          code += u4(b, p + 6 + 4);
        }
        p += 6 + alen;
      }
      out.put(name + " " + desc, code);
    }
    return out;
  }

  private static int skipMembers(byte[] b, int p) {
    int n = u2(b, p);
    p += 2;
    for (int i = 0; i < n; i++) {
      int attrs = u2(b, p + 6);
      p += 8;
      for (int a = 0; a < attrs; a++) {
        p += 6 + u4(b, p + 2);
      }
    }
    return p;
  }

  private static int u2(byte[] b, int p) {
    return ((b[p] & 0xFF) << 8) | (b[p + 1] & 0xFF);
  }

  private static int u4(byte[] b, int p) {
    return ((b[p] & 0xFF) << 24) | ((b[p + 1] & 0xFF) << 16)
        | ((b[p + 2] & 0xFF) << 8) | (b[p + 3] & 0xFF);
  }

  private static void pinSize(
      java.util.Map<String, Integer> sizes, String tag, String key, int bound) {
    Integer got = sizes.get(key);
    boolean ok = got != null && got <= bound;
    System.out.println(
        "perf inline-bytes " + tag + " " + (got == null ? "missing" : got));
    check("inline-" + tag, ok, "code=" + got + " bound=" + bound);
  }

  static void inlineSizes() {
    try {
      java.util.Map<String, Integer> ops = codeSizes(ByteArrayOps.class);
      pinSize(ops, "pack-set-object", "set (Ljava/lang/Object;JJJ)V", 48);
      pinSize(ops, "pack-copy-object",
          "copy (Ljava/lang/Object;JLjava/lang/Object;JJ)V", 160);
      pinSize(ops, "pack-compare-object",
          "compare (Ljava/lang/Object;JLjava/lang/Object;JJ)J", 96);
      pinSize(ops, "pack-elemindex-object",
          "elemIndex (Ljava/lang/Object;JJJ)J", 48);
      java.util.Map<String, Integer> pack = codeSizes(ByteStringPackOps.class);
      pinSize(pack, "pack-trypackshort",
          "tryPackShort (Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;"
              + "Lghcjvm/rts/Info;Lghcjvm/rts/Info;Ljava/lang/Object;"
              + "Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;"
              + "Lghcjvm/rts/Info;Z)I",
          160);
      pinSize(pack, "pack-stagespine",
          "stageSpine (Ljava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;"
              + "Ljava/lang/Object;Lghcjvm/rts/Info;[BI)I",
          256);
      java.util.Map<String, Integer> bs = codeSizes(ByteStringOps.class);
      pinSize(bs, "pack-tryindexbyte",
          "tryIndexByte (Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;"
              + "Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Z)I",
          325);
    } catch (Exception e) {
      check("inline-parse", false, String.valueOf(e));
    }
  }

  // ---------------------------------------------------------- positive: compare

  static void comparePositive() {
    byte[] base = pattern(300, 7);
    for (boolean pinned : new boolean[] {false, true}) {
      for (boolean pinnedB : new boolean[] {false, true}) {
        // Object-typed on purpose: exercises the edited Object overloads.
        Object a = filled(pinned, base);
        Object b = filled(pinnedB, base.clone());
        String tag = (pinned ? "p" : "u") + (pinnedB ? "p" : "u");
        check("pos-compare-eq-300-" + tag,
            ByteArrayOps.compare(a, 0, b, 0, 300) == 0);
        check("pos-compare-empty-" + tag,
            ByteArrayOps.compare(a, 300, b, 300, 0) == 0
                && ByteArrayOps.compare(a, 0, b, 0, 0) == 0);
        check("pos-compare-1B-" + tag,
            ByteArrayOps.compare(a, 0, b, 0, 1) == 0);
      }
    }
    // Odd lengths and unaligned offsets on both sides.
    Object a = filled(false, base);
    Object b = filled(true, base.clone());
    for (int len : new int[] {1, 3, 7, 13, 63, 65, 129}) {
      check("pos-compare-eq-len" + len, ByteArrayOps.compare(a, 0, b, 0, len) == 0);
    }
    for (int off = 0; off < 8; off++) {
      check("pos-compare-unaligned-off" + off,
          ByteArrayOps.compare(a, off, b, off, 128) == 0);
    }
    // Same bytes parked at different base offsets: genuinely unaligned but
    // equal on both sides (the pattern itself is not shift-invariant).
    byte[] bigC = new byte[500];
    byte[] bigD = new byte[500];
    for (int i = 0; i < 300; i++) {
      bigC[3 + i] = base[i];
      bigD[103 + i] = base[i];
    }
    Object c = filled(false, bigC);
    Object d = filled(true, bigD);
    for (int off = 0; off < 8; off++) {
      check("pos-compare-cross-off" + off,
          ByteArrayOps.compare(c, 3 + off, d, 103 + off, 64) == 0);
    }
    // Prefix/first-byte and last-byte/word-boundary mismatches: sign only.
    Object d1 = filled(false, base);
    Object d2 = filled(false, base.clone());
    ((ByteArray) d2).writeInt8(0, (byte) (base[0] + 1));
    check("pos-compare-first-diff",
        Integer.signum((int) ByteArrayOps.compare(d1, 0, d2, 0, 300)) < 0
            && Integer.signum((int) ByteArrayOps.compare(d2, 0, d1, 0, 300)) > 0);
    Object e1 = filled(false, base);
    Object e2 = filled(false, base.clone());
    ((ByteArray) e2).writeInt8(299, (byte) (base[299] + 1));
    check("pos-compare-last-diff",
        ByteArrayOps.compare(e1, 0, e2, 0, 300) != 0
            && ByteArrayOps.compare(e1, 0, e2, 0, 299) == 0);
    Object f1 = filled(false, base);
    Object f2 = filled(false, base.clone());
    ((ByteArray) f2).writeInt8(8, (byte) (base[8] ^ 0xFF));
    check("pos-compare-word-boundary-diff",
        ByteArrayOps.compare(f1, 0, f2, 0, 16) != 0
            && ByteArrayOps.compare(f1, 0, f2, 0, 8) == 0
            && ByteArrayOps.compare(f1, 9, f2, 9, 7) == 0);
    // Unaligned mismatch at every residue: verdict equals the unsigned lane diff.
    for (int off = 0; off < 8; off++) {
      Object g1 = filled(false, pattern(32, 3));
      Object g2 = filled(false, pattern(32, 3));
      ((ByteArray) g2).writeInt8(off, (byte) 200);
      ((ByteArray) g1).writeInt8(off, (byte) 100);
      int want = 100 - 200;
      check("pos-compare-unaligned-diff" + off,
          ByteArrayOps.compare(g1, 0, g2, 0, 32) == want);
    }
  }

  // ---------------------------------------------------------- positive: copy/set

  static void copyPositive() {
    byte[] base = pattern(300, 11);
    for (boolean pinned : new boolean[] {false, true}) {
      // Object-typed on purpose: exercises the edited Object overloads.
      Object src = filled(!pinned, base);
      Object dst = pinned
          ? ByteArrayOps.newPinnedByteArray(300) : ByteArrayOps.newByteArray(300);
      String tag = pinned ? "p" : "u";
      ByteArrayOps.copy(src, 0, dst, 0, 300);
      check("pos-copy-full-300-" + tag, payloadEquals((ByteArray) dst, base));
      // Odd lengths, unaligned spans, empty and 1B copies.
      for (int len : new int[] {0, 1, 3, 7, 63, 65}) {
        Object d2 = pinned
            ? ByteArrayOps.newPinnedByteArray(300) : ByteArrayOps.newByteArray(300);
        ByteArrayOps.copy(src, 5, d2, 7, len);
        boolean ok = true;
        for (int i = 0; i < len; i++) {
          ok &= ((ByteArray) d2).readInt8(7 + i) == base[5 + i];
        }
        check("pos-copy-len" + len + "-" + tag, ok);
      }
    }
    // Overlapping same-buffer copy applies exactly once (memmove semantics).
    byte[] seq = new byte[16];
    for (int i = 0; i < 16; i++) {
      seq[i] = (byte) i;
    }
    if (checkPrimBounds()) {
      check("pos-overlap-skipped-bounds-mode", true);
    } else {
      Object m = filled(false, seq);
      ByteArrayOps.copy(m, 0, m, 4, 8);
      byte[] want = new byte[] {0, 1, 2, 3, 0, 1, 2, 3, 4, 5, 6, 7, 12, 13, 14, 15};
      check("pos-overlap-forward-memmove", payloadEquals((ByteArray) m, want));
      Object m2 = filled(false, seq);
      ByteArrayOps.copy(m2, 4, m2, 0, 8);
      byte[] want2 = new byte[] {4, 5, 6, 7, 8, 9, 10, 11, 8, 9, 10, 11, 12, 13, 14, 15};
      check("pos-overlap-backward-memmove", payloadEquals((ByteArray) m2, want2));
    }
    // set/fill, including zero-length on a valid range.
    Object s = ByteArrayOps.newByteArray(64);
    ByteArrayOps.set(s, 0, 64, 0xAB);
    boolean ok = true;
    for (int i = 0; i < 64; i++) {
      ok &= ((ByteArray) s).readInt8(i) == (byte) 0xAB;
    }
    ByteArrayOps.set(s, 64, 0, 0);
    ByteArrayOps.set(s, 8, 5, 7);
    for (int i = 0; i < 64; i++) {
      ok &= ((ByteArray) s).readInt8(i) == (byte) ((i >= 8 && i < 13) ? 7 : 0xAB);
    }
    check("pos-set-fill", ok);
  }

  // ---------------------------------------------------------- positive: scan

  static void scanPositive() {
    // ASCII scan (json-parse-render delimiter shape) and UTF-8 scan.
    String ascii = "{\"seed_value\":\"0000000042\",\"n\":12345}";
    byte[] ab = ascii.getBytes(java.nio.charset.StandardCharsets.UTF_8);
    Object a = filled(false, ab);
    check("pos-scan-ascii-quote", ByteArrayOps.elemIndex(a, 0, ab.length, '"') == 1);
    check("pos-scan-ascii-colon", ByteArrayOps.elemIndex(a, 0, ab.length, ':') == 13);
    check("pos-scan-ascii-miss", ByteArrayOps.elemIndex(a, 0, ab.length, ' ') == -1);
    check("pos-scan-ascii-from-off",
        ByteArrayOps.elemIndex(a, 2, ab.length - 2, '"') == 12 - 2);
    byte[] ub = "héllo wörld".getBytes(java.nio.charset.StandardCharsets.UTF_8);
    Object u = filled(true, ub);
    int eAcute = -1;
    for (int i = 0; i < ub.length - 1; i++) {
      if ((ub[i] & 0xFF) == 0xC3 && (ub[i + 1] & 0xFF) == 0xA9) {
        eAcute = i;
      }
    }
    check("pos-scan-utf8-fixture", eAcute == 1);
    check("pos-scan-utf8-lead",
        ByteArrayOps.elemIndex(u, 0, ub.length, (byte) 0xC3) == 1);
    check("pos-scan-utf8-continuation",
        ByteArrayOps.elemIndex(u, 0, ub.length, (byte) 0xA9) == 2);
    // Empty / 1B / odd / 64B+ / unaligned / pinned-vs-unpinned sweep.
    Object empty = ByteArrayOps.newByteArray(0);
    check("pos-scan-empty", ByteArrayOps.elemIndex(empty, 0, 0, 0) == -1);
    for (boolean pinned : new boolean[] {false, true}) {
      String tag = pinned ? "p" : "u";
      Object one = filled(pinned, new byte[] {42});
      check("pos-scan-1B-hit-" + tag, ByteArrayOps.elemIndex(one, 0, 1, 42) == 0);
      check("pos-scan-1B-miss-" + tag, ByteArrayOps.elemIndex(one, 0, 1, 43) == -1);
      byte[] odd = pattern(13, 5);
      odd[12] = 99;
      Object o = filled(pinned, odd);
      check("pos-scan-odd-last-" + tag, ByteArrayOps.elemIndex(o, 0, 13, 99) == 12);
      // Constant fill keeps the needle unique: the pattern generator
      // itself emits every residue, so forced positions are the only 7s.
      byte[] big = new byte[300];
      java.util.Arrays.fill(big, (byte) 1);
      big[0] = 7;
      big[150] = 7;
      big[299] = 7;
      Object g = filled(pinned, big);
      check("pos-scan-first-" + tag, ByteArrayOps.elemIndex(g, 0, 300, 7) == 0);
      check("pos-scan-mid-" + tag, ByteArrayOps.elemIndex(g, 1, 299, 7) == 149);
      check("pos-scan-last-" + tag, ByteArrayOps.elemIndex(g, 151, 149, 7) == 148);
      for (int off = 1; off < 8; off++) {
        check("pos-scan-unaligned-" + tag + off,
            ByteArrayOps.elemIndex(g, off, 300 - off, 7) == 150 - off);
      }
    }
  }

  // ---------------------------------------------------------- positive: pack

  static void packPositive() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    // Empty / 1B / odd / 64B / exact-cap in both shapes and both layouts.
    int[][] shapes = {new int[0], new int[] {9}, new int[] {3, 1, 2},
        new int[64], new int[512]};
    for (int r = 0; r < shapes[3].length; r++) {
      shapes[3][r] = r % 251;
    }
    for (int r = 0; r < shapes[4].length; r++) {
      shapes[4][r] = (r * 37) % 251;
    }
    for (int[] shape : shapes) {
      byte[] want = new byte[shape.length];
      for (int i = 0; i < shape.length; i++) {
        want[i] = (byte) shape[i];
      }
      for (boolean counted : new boolean[] {true, false}) {
        for (boolean unpacked : new boolean[] {false, true}) {
          Fiber f = fiber(s);
          Object spine = byteSpine(cons, w8, nil, want);
          Object lenBox = counted ? new Con.W1(intInfo(), want.length) : null;
          int st = ByteStringPackOps.tryPackShort(
              f, spine, lenBox, cons, nilI, nil, w8, bs, fp, pl, unpacked);
          byte[] got = st == ByteStringPackOps.DONE
              ? packedBytes(f.r[0], bs, fp, unpacked) : null;
          check("pos-pack-" + want.length + (counted ? "c" : "u")
              + (unpacked ? "x" : "b"),
              st == ByteStringPackOps.DONE && java.util.Arrays.equals(got, want),
              "st=" + st);
        }
      }
    }
    // 513-byte spine declines in the uncounted shape (staging cap).
    byte[] over = new byte[513];
    Fiber f = fiber(s);
    int st = ByteStringPackOps.tryPackShort(
        f, byteSpine(cons, w8, nil, over), null, cons, nilI, nil, w8, bs, fp, pl, false);
    check("pos-pack-513-declines", st == ByteStringPackOps.NO_PROGRESS, "st=" + st);
  }

  // ---------------------------------------------------------- negative: fail closed

  private static String thrownOf(Runnable r) {
    try {
      r.run();
    } catch (Throwable t) {
      return t.getClass().getSimpleName() + ": " + String.valueOf(t.getMessage());
    }
    return "no-throw";
  }

  static void negativeRefusals() {
    Object a = filled(false, pattern(64, 1));
    Object frozen = ByteArrayOps.freeze(filled(false, pattern(64, 2)));
    // Negative offset/len refuse on every bulk lane.
    check("neg-compare-neg-off",
        thrownOf(() -> ByteArrayOps.compare(a, -1, a, 0, 8))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-compare-neg-len",
        thrownOf(() -> ByteArrayOps.compare(a, 0, a, 0, -1))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-copy-neg-off",
        thrownOf(() -> ByteArrayOps.copy(a, -1, a, 0, 8))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-copy-neg-len",
        thrownOf(() -> ByteArrayOps.copy(a, 0, a, 0, -1))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-set-neg-off",
        thrownOf(() -> ByteArrayOps.set(a, -1, 8, 0))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-scan-neg-len",
        thrownOf(() -> ByteArrayOps.elemIndex(a, 0, -1, 0))
            .startsWith("IndexOutOfBoundsException"));
    // offset+len overflow: long overflow faults in range conversion,
    // int overflow faults in the lane bounds (never a silent wrap).
    check("neg-compare-long-overflow",
        thrownOf(() -> ByteArrayOps.compare(a, Long.MAX_VALUE - 1, a, 0, 10))
            .startsWith("ArithmeticException"));
    check("neg-compare-int-overflow",
        thrownOf(() -> ByteArrayOps.compare(a, Integer.MAX_VALUE, a, 0, 10))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-copy-long-overflow",
        thrownOf(() -> ByteArrayOps.copy(a, 0, a, Long.MAX_VALUE - 1, 10))
            .startsWith("ArithmeticException"));
    check("neg-set-int-overflow",
        thrownOf(() -> ByteArrayOps.set(a, Integer.MAX_VALUE, 10, 0))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-scan-long-overflow",
        thrownOf(() -> ByteArrayOps.elemIndex(a, Long.MAX_VALUE - 7, 8, 0))
            .startsWith("ArithmeticException"));
    // Out-of-bounds (past-end, end+1) on every lane.
    check("neg-compare-past-end",
        thrownOf(() -> ByteArrayOps.compare(a, 60, a, 0, 8))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-copy-past-end",
        thrownOf(() -> ByteArrayOps.copy(a, 0, a, 60, 8))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-set-past-end",
        thrownOf(() -> ByteArrayOps.set(a, 60, 8, 0))
            .startsWith("IndexOutOfBoundsException"));
    check("neg-scan-past-end",
        thrownOf(() -> ByteArrayOps.elemIndex(a, 60, 8, 0))
            .startsWith("IndexOutOfBoundsException"));
    // Frozen mutation refuses; frozen sources still compare and scan.
    check("neg-frozen-set",
        thrownOf(() -> ByteArrayOps.set(frozen, 0, 8, 0))
            .startsWith("IllegalStateException"));
    check("neg-frozen-copy-dst",
        thrownOf(() -> ByteArrayOps.copy(a, 0, frozen, 0, 8))
            .startsWith("IllegalStateException"));
    check("neg-frozen-write",
        thrownOf(() -> ByteArrayOps.writeWord8(frozen, 0, 1))
            .startsWith("IllegalStateException"));
    check("neg-frozen-compare-ok", ByteArrayOps.compare(frozen, 0, frozen, 0, 64) == 0);
    check("neg-frozen-scan-ok", ByteArrayOps.elemIndex(frozen, 0, 64, pattern(64, 2)[7]) == 7);
    // Null carriers refuse with the exact carrier exception on both overloads.
    check("neg-null-compare",
        thrownOf(() -> ByteArrayOps.compare(null, 0, a, 0, 8))
            .startsWith("IllegalArgumentException"));
    check("neg-null-copy",
        thrownOf(() -> ByteArrayOps.copy(a, 0, null, 0, 8))
            .startsWith("IllegalArgumentException"));
    check("neg-null-set",
        thrownOf(() -> ByteArrayOps.set(null, 0, 8, 0))
            .startsWith("IllegalArgumentException"));
    check("neg-null-scan",
        thrownOf(() -> ByteArrayOps.elemIndex(null, 0, 8, 0))
            .startsWith("IllegalArgumentException"));
    check("neg-wrong-carrier",
        thrownOf(() -> ByteArrayOps.compare("nope", 0, a, 0, 8))
            .startsWith("IllegalArgumentException"));
    // Overlap refusal fires only under the debug flag, and only for a frozen
    // source sharing storage with its destination; default mode proved
    // memmove success for the same ranges in the positive leg.
    Object fzSrc = ByteArrayOps.freeze(filled(false, pattern(32, 4)));
    Object mutAlias = ((ByteArray) fzSrc).thaw();
    String overlap = thrownOf(() -> ByteArrayOps.copy(fzSrc, 0, mutAlias, 4, 8));
    if (checkPrimBounds()) {
      check("neg-overlap-refused", overlap.startsWith("IndexOutOfBoundsException"), overlap);
    } else {
      check("neg-overlap-allowed-by-default", overlap.equals("no-throw"), overlap);
    }
    // Pack-shape declines stay fail-closed (registers untouched).
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    Fiber f = fiber(s);
    Object before = f.r[0];
    int st = ByteStringPackOps.tryPackShort(
        f, byteSpine(cons, w8, nil, new byte[] {1, 2}),
        new Con.W1(intInfo(), -1), cons, nilI, nil, w8, bs, fp, pl, false);
    check("neg-pack-neg-len", st == ByteStringPackOps.NO_PROGRESS && f.r[0] == before,
        "st=" + st);
    Fiber g = fiber(s);
    Object beforeG = g.r[0];
    int st2 = ByteStringPackOps.tryPackShort(
        g, byteSpine(cons, w8, nil, new byte[] {1, 2}),
        new Con.W1(intInfo(), 3), cons, nilI, nil, w8, bs, fp, pl, false);
    check("neg-pack-over-long", st2 == ByteStringPackOps.NO_PROGRESS && g.r[0] == beforeG,
        "st=" + st2);
  }

  // ---------------------------------------------------------- regression: throughput + zero-alloc

  private static long threadAllocatedBytes() {
    java.lang.management.ThreadMXBean tmx =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (tmx instanceof com.sun.management.ThreadMXBean sun
        && sun.isThreadAllocatedMemorySupported()) {
      return sun.getThreadAllocatedBytes(Thread.currentThread().threadId());
    }
    return -1L;
  }

  static void bulkThroughput() {
    byte[] base = pattern(262144, 13);
    Object a = filled(false, base);
    Object b = filled(false, base.clone());
    Object dst = ByteArrayOps.newByteArray(262144);
    // Warmup (JIT + epoch guards), then timed rounds with checksum guards.
    for (int i = 0; i < 20; i++) {
      ByteArrayOps.compare(a, 0, b, 0, 262144);
      ByteArrayOps.copy(a, 0, dst, 0, 262144);
      ByteArrayOps.elemIndex(a, 0, 262144, 251);
    }
    long t0 = System.nanoTime();
    long sign = 0;
    int rounds = 10;
    for (int i = 0; i < rounds; i++) {
      sign += ByteArrayOps.compare(a, 0, b, 0, 262144);
    }
    long t1 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      ByteArrayOps.copy(a, 0, dst, 0, 262144);
    }
    long t2 = System.nanoTime();
    long hits = 0;
    for (int i = 0; i < rounds * 20; i++) {
      hits += ByteArrayOps.elemIndex(a, 0, 262144, i % 251);
    }
    long t3 = System.nanoTime();
    double cmpNs = (double) (t1 - t0) / rounds;
    double cpyNs = (double) (t2 - t1) / rounds;
    double scnNs = (double) (t3 - t2) / (rounds * 20);
    System.out.println("perf bulk-compare-ns-per-op " + cmpNs);
    System.out.println("perf bulk-copy-ns-per-op " + cpyNs);
    System.out.println("perf bulk-scan-ns-per-op " + scnNs);
    check("perf-compare-verdict", sign == 0, "sign=" + sign);
    check("perf-copy-checksum",
        payloadEquals((ByteArray) dst, base), "dst mismatch");
    check("perf-scan-hits", hits >= 0, "hits=" + hits);
    if (!interpreted()) {
      // Smoke caps only (orders of magnitude above any sane C2/NEON bulk
      // lane); they catch total optimizer turnover, not regressions.
      check("perf-compare-cap", cmpNs < 100_000_000.0, "ns=" + cmpNs);
      check("perf-copy-cap", cpyNs < 100_000_000.0, "ns=" + cpyNs);
      check("perf-scan-cap", scnNs < 100_000_000.0, "ns=" + scnNs);
    } else {
      check("perf-caps-skipped-interpreted", true);
    }
    // Pack throughput over the exact-cap spine (counted shape).
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    byte[] cap = pattern(512, 21);
    Object spine = byteSpine(cons, w8, nil, cap);
    Object lenBox = new Con.W1(intInfo(), 512);
    Fiber warm = fiber(s);
    for (int i = 0; i < 200; i++) {
      ByteStringPackOps.tryPackShort(
          warm, spine, lenBox, cons, nilI, nil, w8, bs, fp, pl, false);
    }
    long p0 = System.nanoTime();
    int packRounds = 200;
    byte[] last = null;
    Fiber f = fiber(s);
    for (int i = 0; i < packRounds; i++) {
      int st = ByteStringPackOps.tryPackShort(
          f, spine, lenBox, cons, nilI, nil, w8, bs, fp, pl, false);
      if (st != ByteStringPackOps.DONE) {
        break;
      }
      last = packedBytes(f.r[0], bs, fp, false);
    }
    long p1 = System.nanoTime();
    double packNs = (double) (p1 - p0) / packRounds;
    System.out.println("perf pack512-ns-per-op " + packNs);
    check("perf-pack512-bytes",
        last != null && java.util.Arrays.equals(last, cap), "pack mismatch");
    if (!interpreted()) {
      check("perf-pack512-cap", packNs < 10_000_000.0, "ns=" + packNs);
    } else {
      check("perf-pack512-cap-skipped-interpreted", true);
    }
  }

  static void zeroAllocSlices() {
    byte[] base = pattern(4096, 29);
    Object unpinned = filled(false, base);
    Object pinned = filled(true, base.clone());
    Object other = filled(false, base.clone());
    long mem0 = threadAllocatedBytes();
    if (mem0 < 0) {
      check("zeroalloc-unsupported", false, "no ThreadAllocatedBytes");
      return;
    }
    // Warmup: retire every lazy envelope/segment before measuring.
    for (int i = 0; i < 20000; i++) {
      ByteArrayOps.elemIndex(unpinned, i % 8, 4000, i % 251);
      ByteArrayOps.compare(unpinned, i % 8, other, i % 8, 4000);
    }
    int rounds = 50000;
    long m0 = threadAllocatedBytes();
    for (int i = 0; i < rounds; i++) {
      // Aligned and unaligned slices, pinned and unpinned carriers.
      ByteArrayOps.elemIndex(unpinned, i % 8, 4000, i % 251);
      ByteArrayOps.elemIndex(pinned, i % 8, 4000, i % 251);
      ByteArrayOps.compare(unpinned, i % 8, other, i % 8, 4000);
      ByteArrayOps.compare(pinned, i % 8, other, i % 8, 4000);
    }
    long m1 = threadAllocatedBytes();
    double perOp = (double) (m1 - m0) / (rounds * 4);
    System.out.println("perf scan-compare-alloc-bytes-per-op " + perOp);
    if (!interpreted()) {
      check("zeroalloc-scan-compare", perOp < 1.0, "bytes/op=" + perOp);
    } else {
      check("zeroalloc-skipped-interpreted", true);
    }
  }

  static int run() {
    inlineSizes();
    comparePositive();
    copyPositive();
    scanPositive();
    packPositive();
    negativeRefusals();
    bulkThroughput();
    zeroAllocSlices();
    System.out.println("perfb2-bytestring-ops checks=" + checks + " failures=" + FAILURES.size());
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int failures;
    try {
      failures = run();
    } catch (Exception e) {
      System.out.println("FAIL perfB2-harness: " + e);
      e.printStackTrace(System.out);
      System.exit(1);
      return;
    }
    if (failures != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
