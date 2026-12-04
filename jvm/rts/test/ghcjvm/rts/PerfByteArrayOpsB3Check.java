// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * P0 perf-parity B3 triad for bulk/pointer/memmove RTS ops (Goal 0005
 * perf-parity-100pct): {@code copyByteArray#}, {@code compareByteArrays#},
 * {@code setByteArray#}, {@code copyByteArrayToAddr#}, {@code
 * copyAddrToByteArray#}, {@code copyAddrToAddr#} (+NonOverlapping),
 * {@code indexAddrArray#}/{@code readAddrArray#}/{@code writeAddrArray#},
 * {@code indexWord8ArrayAsAddr#}/{@code readWord8ArrayAsAddr#}/{@code
 * writeWord8ArrayAsAddr#}, and the lease-protected {@code memmove} entry.
 *
 * <p>Covers the B3-BULK slice: single-validation typed {@code copy} in
 * {@code ByteArrayOps}, the shared {@code elementLoad} body in {@code
 * ByteArrayPointerOps} (one validation, one flag read, typed raw decodes),
 * same-operation {@code segmentOpen} folds in {@code AddrCopyOps} and {@code
 * ByteArrayAddrCopyOps#toAddr}, and the cold {@code fromPure}/{@code
 * fromStatic} outlines that bring {@code fromAddr} inside the {@code <=325B}
 * C2 inline budget. Every lane they lower to is exercised here, so any
 * emission or helper regression fails loudly.
 *
 * <p>Legs (INV-QUAL-007):
 * <ul>
 *   <li>{@code inline}: self-measured {@code Code}-attribute sizes from the
 *       real class bytes against the {@code <=325B} budget pins.</li>
 *   <li>{@code copy}: exact bulk copies (object + typed overloads, empty,
 *       1B, unaligned, pinned/unpinned, full 300B), forward/backward memmove
 *       overlap in both modes, frozen-alias overlap refused under
 *       {@code checkPrimBounds} and memmove-correct by default.</li>
 *   <li>{@code compare}: eq/lt/gt, length-300, prefix/mismatch boundaries,
 *       unaligned offsets, frozen sources.</li>
 *   <li>{@code set}: fill patterns, zero-length end-exact, typed/Object
 *       overloads.</li>
 *   <li>{@code pointer}: registered F-A2 cells via the trusted installer
 *       (mutable + frozen carriers, element + Word8As lanes, zero-cell
 *       null), raw-word round-trips under a saved/restored
 *       {@code allowUserFfi} toggle, and every alignment/carrier refusal.
 *   </li>
 *   <li>{@code addrcopy}: native round-trips both directions, STATIC
 *       payload plus NUL terminator, zero-length pure/static probes,
 *       cross-owner copies, closed/past-end/profile refusals.</li>
 *   <li>{@code memmove}: overlap both directions, STATIC NUL, zero-length
 *       end-exact, unsigned-length refusal, lease release on every path.
 *   </li>
 *   <li>{@code negative}: negative/overflowing/past-end ranges, frozen
 *       mutation, null/wrong carriers, pure/managed/closed/static
 *       profiles, unaligned cells, null Addr values.</li>
 *   <li>{@code perf/alloc}: bulk throughput smoke caps and the zero-alloc
 *       invariant on bulk copy/compare.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts-classes>:<test-classes>
 * ghcjvm.rts.PerfByteArrayOpsB3Check} under default flags, {@code -Xint
 * -Xverify:all}, {@code -XX:TieredStopAtLevel=1}, {@code
 * -XX:+UseCompactObjectHeaders}, and {@code -Dghcjvm.allowUserFfi=true}
 * (alone and with {@code -Xint}). Exit nonzero (AssertionError) on failure.
 *
 * <p>Hermetic flag discipline: the F-A2 pointer legs and every refusal below
 * are defined for {@code allowUserFfi=false}, so {@link #run} pins the flag
 * off (saved/restored) around all legs. The raw-word lane keeps its own
 * explicit save/set/restore toggle inside {@link #pointerPositive}, so both
 * disciplines are exercised in every ambient mode instead of the ambient
 * flag silently flipping strict verdicts (job-1226: 6 admitted/pure flips
 * under ambient {@code allowUserFfi=true}).
 */
public final class PerfByteArrayOpsB3Check {
  private PerfByteArrayOpsB3Check() {}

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

  private static void expect(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t)) {
        check(name, true);
        return;
      }
      check(name, false, "expected " + type.getSimpleName() + " got "
          + t.getClass().getSimpleName() + ": " + t.getMessage());
      return;
    }
    check(name, false, "admitted");
  }

  private static boolean interpreted() {
    return String.valueOf(System.getProperty("java.vm.info")).contains("interpreted");
  }

  private static boolean checkPrimBounds() {
    return Boolean.getBoolean("ghcjvm.checkPrimBounds");
  }

  // ---------------------------------------------------------- fixtures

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

  private static byte[] copyOfRange(byte[] src, int off, int len) {
    byte[] out = new byte[len];
    System.arraycopy(src, off, out, 0, len);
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
      pinSize(ops, "b3-set-object",
          "set (Ljava/lang/Object;JJJ)V", 96);
      pinSize(ops, "b3-copy-object",
          "copy (Ljava/lang/Object;JLjava/lang/Object;JJ)V", 160);
      pinSize(ops, "b3-copy-typed",
          "copy (Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V", 160);
      pinSize(ops, "b3-compare-object",
          "compare (Ljava/lang/Object;JLjava/lang/Object;JJ)J", 96);
      java.util.Map<String, Integer> ptr = codeSizes(ByteArrayPointerOps.class);
      pinSize(ptr, "b3-elementload",
          "elementLoad (Ljava/lang/Object;JLjava/lang/String;Z)Lghcjvm/rts/Addr;", 256);
      pinSize(ptr, "b3-indexaddr",
          "indexAddrArray (Ljava/lang/Object;J)Lghcjvm/rts/Addr;", 64);
      pinSize(ptr, "b3-readat",
          "readAt (Lghcjvm/rts/Addr;JLjava/lang/String;)Lghcjvm/rts/Addr;", 96);
      java.util.Map<String, Integer> bac = codeSizes(ByteArrayAddrCopyOps.class);
      pinSize(bac, "b3-toaddr",
          "toAddr (Ljava/lang/Object;JLjava/lang/Object;J)V", 256);
      pinSize(bac, "b3-fromaddr",
          "fromAddr (Ljava/lang/Object;Ljava/lang/Object;JJ)V", 325);
      pinSize(bac, "b3-fromstatic",
          "fromStatic (Lghcjvm/rts/Addr;Lghcjvm/rts/ByteArray;II)V", 256);
      pinSize(bac, "b3-frompure",
          "fromPure (Lghcjvm/rts/Addr;Lghcjvm/rts/ByteArray;II)V", 96);
      java.util.Map<String, Integer> ac = codeSizes(AddrCopyOps.class);
      pinSize(ac, "b3-copyimpl",
          "copyImpl (Ljava/lang/String;Ljava/lang/Object;Ljava/lang/Object;J)V", 256);
      pinSize(ac, "b3-validatedsrc",
          "validatedSrcSegment (Ljava/lang/String;Lghcjvm/rts/Addr;I)Ljava/lang/foreign/MemorySegment;",
          256);
      java.util.Map<String, Integer> mm = codeSizes(MemMoveOps.class);
      pinSize(mm, "b3-move",
          "move (Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;", 160);
    } catch (Exception e) {
      check("inline-parse", false, String.valueOf(e));
    }
  }

  // ---------------------------------------------------------- positive: copy

  static void copyPositive() {
    byte[] base = pattern(300, 7);
    ByteArray src = filled(false, base);
    // Full copy via both overloads.
    ByteArray dst = ByteArrayOps.newByteArray(300);
    ByteArrayOps.copy((Object) src, 0, (Object) dst, 0, 300);
    check("pos-copy-full-300-o", payloadEquals(dst, base));
    ByteArray dst2 = ByteArrayOps.newByteArray(300);
    ByteArrayOps.copy(src, 0, dst2, 0, 300);
    check("pos-copy-full-300-t", payloadEquals(dst2, base));
    // Empty, 1B, unaligned slices.
    ByteArrayOps.copy(src, 0, dst, 0, 0);
    check("pos-copy-empty", payloadEquals(dst, base));
    ByteArrayOps.copy(src, 7, dst, 9, 1);
    check("pos-copy-1b", dst.readInt8(9) == base[7]);
    ByteArrayOps.copy(src, 3, dst, 5, 64);
    check("pos-copy-unaligned-64",
        java.util.Arrays.equals(copyOfRange(base, 3, 64), rangeBytes(dst, 5, 64)));
    // Pinned carriers both directions.
    ByteArray psrc = filled(true, base);
    ByteArray pdst = ByteArrayOps.newPinnedByteArray(300);
    ByteArrayOps.copy(psrc, 11, pdst, 13, 100);
    check("pos-copy-pinned-100",
        java.util.Arrays.equals(copyOfRange(base, 11, 100), rangeBytes(pdst, 13, 100)));
    // Frozen source copies identically.
    ByteArray frozen = psrc.freeze();
    ByteArrayOps.copy(frozen, 0, dst, 0, 300);
    check("pos-copy-frozen-src", payloadEquals(dst, base));
    // Self overlap is memmove-correct in every mode (mutable: the
    // checkPrimBounds probe only fires on frozen shared storage).
    ByteArray over = filled(false, pattern(64, 3));
    ByteArrayOps.copy(over, 0, over, 8, 32);
    byte[] wantFwd = pattern(64, 3);
    System.arraycopy(wantFwd, 0, wantFwd, 8, 32);
    check("pos-overlap-forward-memmove", payloadEquals(over, wantFwd));
    ByteArray over2 = filled(false, pattern(64, 3));
    ByteArrayOps.copy(over2, 8, over2, 0, 32);
    byte[] wantBwd = pattern(64, 3);
    System.arraycopy(wantBwd, 8, wantBwd, 0, 32);
    check("pos-overlap-backward-memmove", payloadEquals(over2, wantBwd));
    // Frozen-alias overlap: refused under checkPrimBounds, memmove by default.
    ByteArray mut = filled(false, pattern(48, 5));
    ByteArray aliased = mut.freeze();
    if (checkPrimBounds()) {
      byte[] before = rangeBytes(mut, 0, 48);
      expect("neg-overlap-refused", IndexOutOfBoundsException.class,
          () -> ByteArrayOps.copy(aliased, 0, mut, 4, 16));
      check("neg-overlap-dst-unchanged",
          java.util.Arrays.equals(before, rangeBytes(mut, 0, 48)));
      check("pos-overlap-skipped-bounds-mode", true);
    } else {
      ByteArrayOps.copy(aliased, 0, mut, 4, 16);
      byte[] want = pattern(48, 5);
      System.arraycopy(want, 0, want, 4, 16);
      check("pos-overlap-aliased-default", payloadEquals(mut, want));
      check("neg-overlap-allowed-by-default", true);
    }
  }

  private static byte[] rangeBytes(ByteArray a, int off, int len) {
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = a.readInt8(off + i);
    }
    return out;
  }

  // ---------------------------------------------------------- positive: compare

  static void comparePositive() {
    byte[] base = pattern(300, 11);
    ByteArray a = filled(false, base);
    ByteArray b = filled(false, base.clone());
    check("pos-compare-eq-300",
        ByteArrayOps.compare((Object) a, 0, (Object) b, 0, 300) == 0);
    check("pos-compare-eq-300-t", ByteArrayOps.compare(a, 0, b, 0, 300) == 0);
    check("pos-compare-empty", ByteArrayOps.compare(a, 0, b, 0, 0) == 0);
    // Mismatch at the last byte: sign follows the unsigned lane oracle.
    b.writeInt8(299, (byte) (base[299] + 1));
    long tail = ByteArrayOps.compare(a, 0, b, 0, 300);
    check("pos-compare-tail-diff", tail != 0
        && Long.signum(tail) == Long.signum((base[299] & 0xFF) - ((base[299] + 1) & 0xFF)));
    // First-byte mismatch dominates.
    ByteArray c = filled(false, base.clone());
    c.writeInt8(0, (byte) (base[0] ^ 0x80));
    check("pos-compare-head-diff", ByteArrayOps.compare(a, 0, c, 0, 300) != 0);
    // Unaligned slices and pinned carriers agree with the oracle.
    ByteArray pa = filled(true, base);
    ByteArray pb = filled(true, base.clone());
    check("pos-compare-unaligned-pinned",
        ByteArrayOps.compare(pa, 7, pb, 7, 200) == 0);
    // Frozen sources compare identically (b still differs at byte 299).
    check("pos-compare-frozen",
        ByteArrayOps.compare(a.freeze(), 0, b.freeze(), 0, 300) != 0
            && ByteArrayOps.compare(a.freeze(), 0, b.freeze(), 0, 0) == 0);
  }

  // ---------------------------------------------------------- positive: set

  static void setPositive() {
    ByteArray a = ByteArrayOps.newByteArray(128);
    ByteArrayOps.set((Object) a, 0, 128, 0xAB);
    boolean all = true;
    for (int i = 0; i < 128; i++) {
      all &= a.readInt8(i) == (byte) 0xAB;
    }
    check("pos-set-fill-128", all);
    ByteArrayOps.set(a, 8, 0, 0xCD);
    check("pos-set-empty-end-exact", a.readInt8(7) == (byte) 0xAB);
    ByteArrayOps.set(a, 16, 32, 0x00);
    boolean cleared = true;
    for (int i = 16; i < 48; i++) {
      cleared &= a.readInt8(i) == 0;
    }
    cleared &= a.readInt8(15) == (byte) 0xAB && a.readInt8(48) == (byte) 0xAB;
    check("pos-set-range-32", cleared);
    ByteArray p = ByteArrayOps.newPinnedByteArray(64);
    ByteArrayOps.set(p, 0, 64, 0x7F);
    check("pos-set-pinned", p.readInt8(63) == (byte) 0x7F);
  }

  // ---------------------------------------------------------- positive: pointer lanes

  static void pointerPositive() {
    try (NativeSegment target = new NativeSegment(16)) {
      target.setLong(4, 0x0A0B0C0D0E0F1011L);
      // Mutable carrier with one registered F-A2 cell.
      ByteArray carrier = new ByteArray(32, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      src.setLong(8, target.baseAddress() + 4);
      Addr.installPointerCells(src, Map.of(8L, new Addr.PointerTarget(target, 4)));
      Addr viaElem = ByteArrayPointerOps.readAddrArray(carrier, 1);
      check("pos-ptr-elem-profile",
          viaElem.profile() == Addr.Profile.NATIVE && viaElem.token == 4 && viaElem.owner == target);
      check("pos-ptr-elem-bytes", viaElem.readInt64OffAt(0) == 0x0A0B0C0D0E0F1011L);
      Addr viaAt = ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8);
      check("pos-ptr-at-matches-elem",
          viaAt.profile() == Addr.Profile.NATIVE && viaAt.token == 4 && viaAt.owner == target);
      check("pos-ptr-zero-null",
          ByteArrayPointerOps.readAddrArray(carrier, 2).eq(Addr.nullAddr()));
      // Frozen carrier: the index pair over its own table.
      ByteArray frozen = new ByteArray(32, true).freeze();
      NativeSegment fsrc = (NativeSegment) frozen.immutableContents().owner;
      fsrc.setLong(0, target.baseAddress());
      Addr.installPointerCells(fsrc, Map.of(0L, new Addr.PointerTarget(target, 0)));
      Addr viaIndex = ByteArrayPointerOps.indexAddrArray(frozen, 0);
      check("pos-ptr-index-profile", viaIndex.profile() == Addr.Profile.NATIVE
          && viaIndex.token == 0 && viaIndex.owner == target);
      Addr viaIndexAt = ByteArrayPointerOps.indexWord8ArrayAsAddr(frozen, 0);
      check("pos-ptr-indexat-matches", viaIndexAt.profile() == Addr.Profile.NATIVE
          && viaIndexAt.token == 0 && viaIndexAt.owner == target);
      // Store through the indexed lane, load back through the F-A2 cell.
      ByteArrayPointerOps.writeAddrArray(carrier, 1, target.addr(4));
      check("pos-ptr-write-read",
          ByteArrayPointerOps.readAddrArray(carrier, 1).token == 4);
    }
    // Raw-word round-trips under a saved/restored allowUserFfi toggle
    // (live flag reads stay dynamic; no cached copy is consulted).
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      ByteArray u = new ByteArray(16, false);
      ByteArrayOps.writeInt64(u, 0, 0x1122334455667788L);
      Addr got = ByteArrayPointerOps.indexAddrArray(u, 0);
      check("pos-ptr-raw-index", got.eq(Addr.pure(0x1122334455667788L)));
      ByteArrayPointerOps.writeAddrArray(u, 1, Addr.pure(0x0102030405060708L));
      check("pos-ptr-raw-write",
          ByteArrayOps.indexInt64(u, 1) == 0x0102030405060708L);
      ByteArrayPointerOps.writeWord8ArrayAsAddr(u, 8, Addr.pure(0x7FL));
      Addr gotAt = ByteArrayPointerOps.readWord8ArrayAsAddr(u, 8);
      check("pos-ptr-raw-word8", gotAt.eq(Addr.pure(0x7FL)));
      // Pinned mutable carrier under the raw flag consults the (empty)
      // table, misses, and decodes the raw word.
      ByteArray pinned = new ByteArray(16, true);
      pinned.mutableContents();
      ByteArrayOps.writeInt64(pinned, 0, 0x5555555555555555L);
      check("pos-ptr-raw-pinned",
          ByteArrayPointerOps.readAddrArray(pinned, 0).eq(Addr.pure(0x5555555555555555L)));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // ---------------------------------------------------------- positive: addr copies

  static void addrCopyPositive() {
    byte[] base = pattern(96, 17);
    // toAddr: ByteArray -> native.
    try (NativeSegment dst = new NativeSegment(96)) {
      ByteArray src = filled(false, base);
      ByteArrayAddrCopyOps.toAddr(src, 8, dst.addr(16), 32);
      boolean ok = true;
      for (int i = 0; i < 32; i++) {
        ok &= dst.getByte(16 + i) == base[8 + i];
      }
      check("pos-toaddr-native-32", ok);
      // Zero-length end-exact passes, touching nothing.
      ByteArrayAddrCopyOps.toAddr(src, 96, dst.addr(96), 0);
      check("pos-toaddr-empty-end-exact", true);
      // fromAddr: native -> ByteArray.
      ByteArray back = ByteArrayOps.newByteArray(96);
      ByteArrayAddrCopyOps.fromAddr(dst.addr(16), back, 8, 32);
      check("pos-fromaddr-native-32",
          java.util.Arrays.equals(copyOfRange(base, 8, 32), rangeBytes(back, 8, 32)));
      // STATIC source: payload plus the NUL terminator.
      Addr lit = Addr.staticBytes(new byte[] {9, 8, 7});
      ByteArray litDst = ByteArrayOps.newByteArray(8);
      ByteArrayAddrCopyOps.fromAddr(lit, litDst, 2, 4);
      check("pos-fromaddr-static-nul",
          litDst.readInt8(2) == 9 && litDst.readInt8(3) == 8
              && litDst.readInt8(4) == 7 && litDst.readInt8(5) == 0);
      // Zero-length pure-token probe validates the destination only.
      ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), litDst, 8, 0);
      check("pos-fromaddr-pure-probe", true);
      // Cross-owner copy.
      try (NativeSegment other = new NativeSegment(96)) {
        AddrCopyOps.copy(dst.addr(16), other.addr(0), 32);
        boolean cross = true;
        for (int i = 0; i < 32; i++) {
          cross &= other.getByte(i) == base[8 + i];
        }
        check("pos-addrcopy-cross-owner", cross);
        // Non-overlapping row agrees.
        AddrCopyOps.copyNonOverlapping(dst.addr(16), other.addr(32), 32);
        boolean non = true;
        for (int i = 0; i < 32; i++) {
          non &= other.getByte(32 + i) == base[8 + i];
        }
        check("pos-addrcopy-nonoverlapping", non);
        // Same-owner overlap is memmove-correct on both rows.
        AddrCopyOps.copy(dst.addr(16), dst.addr(20), 16);
        boolean fwd = true;
        for (int i = 0; i < 16; i++) {
          fwd &= dst.getByte(20 + i) == base[8 + i];
        }
        check("pos-addrcopy-overlap-fwd", fwd);
        AddrCopyOps.copyNonOverlapping(dst.addr(20), dst.addr(16), 16);
        boolean bwd = true;
        for (int i = 0; i < 16; i++) {
          bwd &= dst.getByte(16 + i) == base[8 + i];
        }
        check("pos-addrcopy-overlap-bwd", bwd);
        // STATIC source through AddrCopyOps carries the NUL terminator.
        AddrCopyOps.copy(Addr.staticBytes(new byte[] {41, 42}), other.addr(80), 3);
        check("pos-addrcopy-static-nul",
            other.getByte(80) == 41 && other.getByte(81) == 42 && other.getByte(82) == 0);
      }
    }
  }

  // ---------------------------------------------------------- positive: memmove

  static void memmovePositive() {
    try (NativeSegment owner = new NativeSegment(12)) {
      put(owner, 0, 1, 2, 3, 4, 5, 6, 7, 8);
      Addr original = owner.addr(2);
      check("pos-memmove-right",
          MemMoveOps.move(original, owner.addr(0), 6) == original
              && segBytes(owner, 0, 8,
                  new byte[] {1, 2, 1, 2, 3, 4, 5, 6}));
      check("pos-memmove-self",
          MemMoveOps.move(original, original, 3) == original);
      MemMoveOps.move(owner.addr(0), owner.addr(2), 6);
      check("pos-memmove-left",
          segBytes(owner, 0, 8, new byte[] {1, 2, 3, 4, 5, 6, 5, 6}));
      check("pos-memmove-leases-released", NativeOpLease.leasedCount(owner) == 0);
    }
    try (NativeSegment a = new NativeSegment(8); NativeSegment b = new NativeSegment(8)) {
      put(a, 0, 9, 8, 7, 6);
      Addr cross = b.addr(2);
      check("pos-memmove-cross-owner",
          MemMoveOps.move(cross, a.addr(0), 4) == cross
              && segBytes(b, 2, 4, new byte[] {9, 8, 7, 6}));
      check("pos-memmove-leases-released-cross",
          NativeOpLease.leasedCount(a) == 0 && NativeOpLease.leasedCount(b) == 0);
    }
    try (NativeSegment dst = new NativeSegment(8)) {
      Addr d = dst.addr(0);
      check("pos-memmove-static-nul",
          MemMoveOps.move(d, Addr.staticBytes(new byte[] {65, 66}), 3) == d
              && segBytes(dst, 0, 3, new byte[] {65, 66, 0}));
      Addr end = dst.addr(8);
      check("pos-memmove-zero-end-exact",
          MemMoveOps.move(end, end, 0) == end
              && NativeOpLease.leasedCount(dst) == 0);
    }
  }

  private static void put(NativeSegment seg, int off, int... vs) {
    for (int i = 0; i < vs.length; i++) {
      seg.setByte(off + i, (byte) vs[i]);
    }
  }

  private static boolean segBytes(NativeSegment seg, int off, int len, byte[] want) {
    for (int i = 0; i < len; i++) {
      if (seg.getByte(off + i) != want[i]) {
        return false;
      }
    }
    return true;
  }

  // ---------------------------------------------------------- negative refusals

  static void negativeRefusals() {
    ByteArray a = filled(false, pattern(64, 23));
    ByteArray frozenDst = filled(false, pattern(64, 23)).freeze();
    // copy: negative / overflowing / past-end ranges.
    expect("neg-copy-neg-len", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.copy(a, 0, a, 0, -1));
    expect("neg-copy-neg-src", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.copy(a, -1, a, 0, 8));
    expect("neg-copy-neg-dst", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.copy(a, 0, a, -1, 8));
    expect("neg-copy-long-overflow", ArithmeticException.class,
        () -> ByteArrayOps.copy(a, Long.MAX_VALUE - 1, a, 0, 8));
    expect("neg-copy-int-overflow", ArithmeticException.class,
        () -> ByteArrayOps.copy(a, (long) Integer.MAX_VALUE + 1, a, 0, 0));
    expect("neg-copy-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.copy(a, 60, a, 0, 8));
    expect("neg-copy-frozen-dst", IllegalStateException.class,
        () -> ByteArrayOps.copy(a, 0, frozenDst, 0, 8));
    expect("neg-copy-null-src", IllegalArgumentException.class,
        () -> ByteArrayOps.copy(null, 0, a, 0, 8));
    expect("neg-copy-wrong-carrier", IllegalArgumentException.class,
        () -> ByteArrayOps.copy("nope", 0, a, 0, 8));
    // compare: same range discipline.
    expect("neg-compare-neg-off", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.compare(a, -2, a, 0, 8));
    expect("neg-compare-neg-len", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.compare(a, 0, a, 0, -3));
    expect("neg-compare-long-overflow", ArithmeticException.class,
        () -> ByteArrayOps.compare(a, Long.MAX_VALUE - 1, a, 0, 8));
    expect("neg-compare-int-overflow", ArithmeticException.class,
        () -> ByteArrayOps.compare(a, 0, a, (long) Integer.MAX_VALUE + 1, 0));
    expect("neg-compare-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.compare(a, 0, a, 60, 8));
    expect("neg-compare-null", IllegalArgumentException.class,
        () -> ByteArrayOps.compare(null, 0, a, 0, 8));
    // set: same range discipline plus frozen refusal.
    expect("neg-set-neg-off", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.set(a, -1, 4, 0));
    expect("neg-set-neg-len", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.set(a, 0, -4, 0));
    expect("neg-set-int-overflow", ArithmeticException.class,
        () -> ByteArrayOps.set(a, (long) Integer.MAX_VALUE + 1, 0, 0));
    expect("neg-set-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.set(a, 63, 4, 0));
    expect("neg-frozen-set", IllegalStateException.class,
        () -> ByteArrayOps.set(frozenDst, 0, 4, 0));
    expect("neg-set-null", IllegalArgumentException.class,
        () -> ByteArrayOps.set(null, 0, 4, 0));
    // pointer lanes: carriers, alignment, values.
    expect("neg-ptr-index-null", IllegalStateException.class,
        () -> ByteArrayPointerOps.indexAddrArray(null, 0));
    expect("neg-ptr-read-wrong", IllegalArgumentException.class,
        () -> ByteArrayPointerOps.readAddrArray("nope", 0));
    expect("neg-ptr-index-unpinned", IllegalStateException.class,
        () -> ByteArrayPointerOps.indexAddrArray(new ByteArray(16, false), 0));
    expect("neg-ptr-read-frozen", IllegalStateException.class,
        () -> ByteArrayPointerOps.readAddrArray(filled(false, pattern(16, 1)).freeze(), 0));
    expect("neg-ptr-write-null-value", IllegalStateException.class,
        () -> ByteArrayPointerOps.writeAddrArray(a, 0, null));
    expect("neg-ptr-writeat-null-value", IllegalStateException.class,
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(a, 0, null));
    ByteArray fp = new ByteArray(32, true).freeze();
    fp.immutableContents();
    expect("neg-ptr-indexat-unaligned", IllegalStateException.class,
        () -> ByteArrayPointerOps.indexWord8ArrayAsAddr(fp, 3));
    expect("neg-ptr-readat-unaligned", IllegalStateException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(fp, 5));
    expect("neg-ptr-index-overflow", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.indexAddrArray(fp, Long.MAX_VALUE / 8 + 1));
    // addr copies: profiles, bounds, carriers.
    try (NativeSegment seg = new NativeSegment(16)) {
      ByteArray dst = ByteArrayOps.newByteArray(16);
      expect("neg-toaddr-pure", IllegalStateException.class,
          () -> ByteArrayAddrCopyOps.toAddr(a, 0, Addr.pure(1), 1));
      expect("neg-toaddr-static-dst", IllegalStateException.class,
          () -> ByteArrayAddrCopyOps.toAddr(a, 0, Addr.staticBytes(new byte[] {1}), 1));
      expect("neg-toaddr-past-end", IndexOutOfBoundsException.class,
          () -> ByteArrayAddrCopyOps.toAddr(a, 0, seg.addr(15), 2));
      expect("neg-toaddr-negative", IndexOutOfBoundsException.class,
          () -> ByteArrayAddrCopyOps.toAddr(a, 0, seg.addr(0), -1));
      expect("neg-toaddr-null", IllegalArgumentException.class,
          () -> ByteArrayAddrCopyOps.toAddr(null, 0, seg.addr(0), 1));
      expect("neg-fromaddr-pure", IllegalStateException.class,
          () -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(9), dst, 0, 1));
      expect("neg-fromaddr-managed", IllegalStateException.class,
          () -> ByteArrayAddrCopyOps.fromAddr(Addr.managedAddr(new Object()), dst, 0, 0));
      expect("neg-fromaddr-static-overrun", IndexOutOfBoundsException.class,
          () -> ByteArrayAddrCopyOps.fromAddr(Addr.staticBytes(new byte[] {1, 2}), dst, 0, 4));
      expect("neg-fromaddr-frozen-dst", IllegalStateException.class,
          () -> ByteArrayAddrCopyOps.fromAddr(seg.addr(0), frozenDst, 0, 4));
      expect("neg-fromaddr-null", IllegalArgumentException.class,
          () -> ByteArrayAddrCopyOps.fromAddr(seg.addr(0), null, 0, 1));
      expect("neg-addrcopy-pure-src", IllegalStateException.class,
          () -> AddrCopyOps.copy(Addr.pure(0), seg.addr(0), 0));
      expect("neg-addrcopy-static-dst", IllegalStateException.class,
          () -> AddrCopyOps.copy(seg.addr(0), Addr.staticBytes(new byte[] {0}), 1));
      expect("neg-addrcopy-negative", IndexOutOfBoundsException.class,
          () -> AddrCopyOps.copy(seg.addr(0), seg.addr(0), -2));
      expect("neg-addrcopy-past-end", IndexOutOfBoundsException.class,
          () -> AddrCopyOps.copy(seg.addr(15), seg.addr(0), 2));
    }
    NativeSegment closed = new NativeSegment(8);
    Addr doomed = closed.addr(0);
    closed.close();
    expect("neg-addrcopy-closed-src", IllegalStateException.class,
        () -> AddrCopyOps.copy(doomed, Addr.pure(0), 0));
    // memmove: unsigned lengths, past-end zero, profile refusals.
    try (NativeSegment dst = new NativeSegment(8)) {
      Addr d = dst.addr(0);
      expect("neg-memmove-unsigned-huge", IndexOutOfBoundsException.class,
          () -> MemMoveOps.move(d, d, Long.MIN_VALUE));
      expect("neg-memmove-unsigned-max", IndexOutOfBoundsException.class,
          () -> MemMoveOps.move(d, d, -1L));
      expect("neg-memmove-past-end-zero", IllegalStateException.class,
          () -> MemMoveOps.move(dst.addr(9), d, 0));
      expect("neg-memmove-pure-src", IllegalStateException.class,
          () -> MemMoveOps.move(d, Addr.pure(0), 0));
      expect("neg-memmove-static-dst", IllegalStateException.class,
          () -> MemMoveOps.move(Addr.staticBytes(new byte[] {0}), d, 0));
      expect("neg-memmove-null", IllegalArgumentException.class,
          () -> MemMoveOps.move(d, null, 1));
      check("neg-memmove-leases-released-on-refusal",
          NativeOpLease.leasedCount(dst) == 0);
    }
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
      ByteArrayOps.set(dst, 0, 262144, i);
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
    for (int i = 0; i < rounds; i++) {
      ByteArrayOps.set(dst, 0, 262144, i);
    }
    long t3 = System.nanoTime();
    double cmpNs = (double) (t1 - t0) / rounds;
    double cpyNs = (double) (t2 - t1) / rounds;
    double setNs = (double) (t3 - t2) / rounds;
    System.out.println("perf bulk-compare-ns-per-op " + cmpNs);
    System.out.println("perf bulk-copy-ns-per-op " + cpyNs);
    System.out.println("perf bulk-set-ns-per-op " + setNs);
    check("perf-compare-verdict", sign == 0, "sign=" + sign);
    // The set loop ran after the copy loop, so dst now holds the final
    // fill byte, not the copied base.
    boolean setFill = true;
    for (int i = 0; i < 262144; i++) {
      setFill &= ((ByteArray) dst).readInt8(i) == (byte) (rounds - 1);
    }
    check("perf-copy-then-set-checksum", setFill, "dst mismatch");
    if (!interpreted()) {
      // Smoke caps only (orders of magnitude above any sane bulk lane);
      // they catch total optimizer turnover, not regressions.
      check("perf-compare-cap", cmpNs < 100_000_000.0, "ns=" + cmpNs);
      check("perf-copy-cap", cpyNs < 100_000_000.0, "ns=" + cpyNs);
      check("perf-set-cap", setNs < 100_000_000.0, "ns=" + setNs);
    } else {
      check("perf-caps-skipped-interpreted", true);
    }
    // Addr-copy throughput over native segments with a checksum guard.
    try (NativeSegment seg = new NativeSegment(262144)) {
      ByteArray src = filled(false, base);
      Addr at = seg.addr(0);
      for (int i = 0; i < 5; i++) {
        ByteArrayAddrCopyOps.toAddr(src, 0, at, 262144);
      }
      long u0 = System.nanoTime();
      for (int i = 0; i < rounds; i++) {
        ByteArrayAddrCopyOps.toAddr(src, 0, at, 262144);
      }
      long u1 = System.nanoTime();
      ByteArray back = ByteArrayOps.newByteArray(262144);
      for (int i = 0; i < rounds; i++) {
        ByteArrayAddrCopyOps.fromAddr(at, back, 0, 262144);
      }
      long u2 = System.nanoTime();
      double toNs = (double) (u1 - u0) / rounds;
      double fromNs = (double) (u2 - u1) / rounds;
      System.out.println("perf toaddr-ns-per-op " + toNs);
      System.out.println("perf fromaddr-ns-per-op " + fromNs);
      check("perf-addrcopy-checksum", payloadEquals(back, base), "round-trip mismatch");
      if (!interpreted()) {
        check("perf-toaddr-cap", toNs < 100_000_000.0, "ns=" + toNs);
        check("perf-fromaddr-cap", fromNs < 100_000_000.0, "ns=" + fromNs);
      } else {
        check("perf-addrcopy-caps-skipped-interpreted", true);
      }
    }
  }

  static void zeroAllocSlices() {
    byte[] base = pattern(4096, 29);
    Object unpinned = filled(false, base);
    Object pinned = filled(true, base.clone());
    Object other = filled(false, base.clone());
    Object dst = ByteArrayOps.newByteArray(4096);
    long mem0 = threadAllocatedBytes();
    if (mem0 < 0) {
      check("zeroalloc-unsupported", false, "no ThreadAllocatedBytes");
      return;
    }
    // Warmup: retire every lazy envelope/segment before measuring.
    for (int i = 0; i < 20000; i++) {
      ByteArrayOps.compare(unpinned, i % 8, other, i % 8, 4000);
      ByteArrayOps.copy(unpinned, i % 8, dst, i % 8, 4000);
    }
    int rounds = 50000;
    long m0 = threadAllocatedBytes();
    for (int i = 0; i < rounds; i++) {
      // Aligned and unaligned slices, pinned and unpinned carriers.
      ByteArrayOps.compare(unpinned, i % 8, other, i % 8, 4000);
      ByteArrayOps.compare(pinned, i % 8, other, i % 8, 4000);
      ByteArrayOps.copy(unpinned, i % 8, dst, i % 8, 4000);
      ByteArrayOps.copy(pinned, i % 8, dst, i % 8, 4000);
    }
    long m1 = threadAllocatedBytes();
    double perOp = (double) (m1 - m0) / (rounds * 4);
    System.out.println("perf copy-compare-alloc-bytes-per-op " + perOp);
    if (!interpreted()) {
      check("zeroalloc-copy-compare", perOp < 1.0, "bytes/op=" + perOp);
    } else {
      check("zeroalloc-skipped-interpreted", true);
    }
  }

  static int run() {
    // Hermetic strict legs (job-1226): pin allowUserFfi off for the whole
    // run, saved/restored so ambient -Dghcjvm.allowUserFfi=true launches
    // still exercise the raw lane through pointerPositive's own toggle.
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "false");
    try {
      inlineSizes();
      copyPositive();
      comparePositive();
      setPositive();
      pointerPositive();
      addrCopyPositive();
      memmovePositive();
      negativeRefusals();
      bulkThroughput();
      zeroAllocSlices();
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
    System.out.println("perfb3-bytearray-ops checks=" + checks + " failures=" + FAILURES.size());
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int failures;
    try {
      failures = run();
    } catch (Exception e) {
      System.out.println("FAIL perfB3-harness: " + e);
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
