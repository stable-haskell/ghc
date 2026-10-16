// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.VecIntDivSelectBridge;
import java.io.IOException;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.BitSet;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * INTDIV dense transport proof: drives the real compiled {@code
 * VecIntDivDenseSelect.denseSelectedEntry} ({@code Int# -> Int#}) over every
 * committed dense selector and compares each observed scalar against the
 * unchanged dense TSV bytes (the {@code (q, r)} columns are {@code
 * expectQuotRem} over {@code inputRows}, produced by the committed {@code
 * VecIntDivDriver}).
 *
 * <p>Status: runnable against the retained dense bindings (DenseSelect-O0
 * 485378B + DenseSelect-O1 461065B + Dense.tsv 64379B, 1680 rows). O0
 * (with Vector-O0 83545B) and O1 (with Vector-O1 83970B) both PASS
 * (rowsets=96 selectors=3360 rows=1680). The earlier STAGED
 * blocked-on-producer-adoption note predated those captures.
 *
 * <p>Entry ABI (mirrors {@code VecIntDivDenseSelect}; the argument is masked
 * to 31 bits, then {@code lane = n mod 64}, {@code op = (n div 64) mod 2}
 * (0 quot, 1 rem), {@code base = (n div 128) mod 4}, {@code kind = (n div
 * 512) mod 32}, bits 14-30 reserved zero):
 * {@code selector = lane | op<<6 | base<<7 | kind<<9}.
 *
 * <p>Observed scalars are normalized with the exact {@code canonical} mirror
 * (unsigned lanes reinterpret bit-for-bit, so a raw {@code -1} long is
 * {@code 2^64-1} for {@code Word64}) before comparison against the TSV
 * {@code q}/{@code r} columns. Target-defined policy is preserved exactly:
 * zero divisors never appear in this TSV (every row asserts {@code y !=
 * 0}); the frozen refusal shape ({@code REFUSE / ArithmeticException}) is
 * edge-corpus-owned (INTDIV-EDGE-001), so any refusal-shaped row here fails
 * LOUD, and signed {@code MIN/-1} wraps per {@code canonical} with no
 * special case.
 *
 * <p>Coverage pinned by this consumer: all 24 kinds, all 4 committed base
 * pairs, both ops, every lane (96 row-sets, 1680 rows, 3360 selectors).
 * Out of scope: edge probes ({@code VecIntDivSelectCheck}-owned), refusal
 * probes (INTDIV-EDGE-001), and base indices beyond the committed 4
 * (ABI-encodable but oracle-unpinned).
 */
public final class VecIntDivDenseHaskellCheck {
  private VecIntDivDenseHaskellCheck() {}

  private record Kind(String name, int width, boolean signed, int lanes) {}

  /** Frozen {@code kinds} order shared with the entry dispatch. */
  private static final List<Kind> KINDS = List.of(
      new Kind("Int8X16", 8, true, 16), new Kind("Int8X32", 8, true, 32),
      new Kind("Int8X64", 8, true, 64), new Kind("Int16X8", 16, true, 8),
      new Kind("Int16X16", 16, true, 16), new Kind("Int16X32", 16, true, 32),
      new Kind("Int32X4", 32, true, 4), new Kind("Int32X8", 32, true, 8),
      new Kind("Int32X16", 32, true, 16), new Kind("Int64X2", 64, true, 2),
      new Kind("Int64X4", 64, true, 4), new Kind("Int64X8", 64, true, 8),
      new Kind("Word8X16", 8, false, 16), new Kind("Word8X32", 8, false, 32),
      new Kind("Word8X64", 8, false, 64), new Kind("Word16X8", 16, false, 8),
      new Kind("Word16X16", 16, false, 16), new Kind("Word16X32", 16, false, 32),
      new Kind("Word32X4", 32, false, 4), new Kind("Word32X8", 32, false, 8),
      new Kind("Word32X16", 32, false, 16), new Kind("Word64X2", 64, false, 2),
      new Kind("Word64X4", 64, false, 4), new Kind("Word64X8", 64, false, 8));

  private static final Map<String, Integer> KIND_INDEX = indexKinds();

  /** Exactly the committed {@code basePairs} indices; anything else fails LOUD. */
  private static final Set<Integer> COMMITTED_BASES = Set.of(0, 1, 2, 3);

  private static final String HEADER =
      "kind\twidth\tsigned\tlanes\tbase\tlane\tx\ty\tq\tr";

  private static Map<String, Integer> indexKinds() {
    Map<String, Integer> index = new HashMap<>();
    for (int i = 0; i < KINDS.size(); i++) {
      require(index.putIfAbsent(KINDS.get(i).name(), i) == null, "duplicate kind");
    }
    return Map.copyOf(index);
  }

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError("FAIL " + message);
    }
  }

  private static int parseInt(String value, String where) {
    try {
      return Integer.parseInt(value);
    } catch (NumberFormatException bad) {
      throw new AssertionError("FAIL " + where + " bad int: " + value + " (" + bad + ")");
    }
  }

  private static BigInteger parseBig(String value, String where) {
    try {
      return new BigInteger(value);
    } catch (NumberFormatException bad) {
      throw new AssertionError("FAIL " + where + " bad integer: " + value + " (" + bad + ")");
    }
  }

  /** Selector encoder mirroring the entry {@code quotInt#}/{@code remInt#} split. */
  private static long encode(int kind, int base, int op, int lane) {
    return (long) lane | ((long) op << 6) | ((long) base << 7) | ((long) kind << 9);
  }

  /**
   * Width-normalization boundary: the exact {@code canonical} /
   * {@code normalizeJvmLane} mirror. The observed signed long is reduced
   * {@code mod 2^w} into canonical lane range before comparison.
   */
  private static BigInteger canonical(Kind kind, long observed) {
    BigInteger modulus = BigInteger.ONE.shiftLeft(kind.width());
    BigInteger reduced = BigInteger.valueOf(observed).mod(modulus);
    if (kind.signed()
        && reduced.compareTo(BigInteger.ONE.shiftLeft(kind.width() - 1)) >= 0) {
      return reduced.subtract(modulus);
    }
    return reduced;
  }

  private static Map<String, byte[]> jarEntries(Path path) throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(path.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.isDirectory()) {
          continue;
        }
        try (var input = jar.getInputStream(entry)) {
          require(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
              "duplicate jar entry " + entry.getName());
        }
      }
    }
    return files;
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link("VecIntDivDenseSelect", "denseSelectedEntry", 1,
        List.of("int"), List.of("int"));
  }

  private static int checkLane(VecIntDivSelectBridge bridge, Info entry, int kindIdx,
      Kind kind, int base, int op, int lane, BigInteger x, BigInteger y,
      BigInteger want, String where) {
    long selector = encode(kindIdx, base, op, lane);
    long observed = bridge.run(entry, selector);
    BigInteger normalized = canonical(kind, observed);
    require(normalized.equals(want),
        where + " " + (op == 0 ? "quot" : "rem") + " kind=" + kind.name()
            + " base=" + base + " lane=" + lane + " x=" + x + " y=" + y
            + " selector=" + selector + " want=" + want + " observed=" + observed
            + " normalized=" + normalized);
    return 1;
  }

  private static final class Rowset {
    final String key;
    final int lanes;
    final BitSet seen;
    boolean reported;

    Rowset(String key, int lanes) {
      this.key = key;
      this.lanes = lanes;
      this.seen = new BitSet(lanes);
    }
  }

  private static void sweep(Info entry, Path oracle) throws Exception {
    List<String> lines = Files.readAllLines(oracle);
    require(!lines.isEmpty(), "empty oracle " + oracle);
    require(lines.get(0).equals(HEADER), "oracle header: " + lines.get(0));
    Map<String, Rowset> rowsets = new HashMap<>();
    List<String> order = new ArrayList<>();
    Set<Integer> kindsSeen = new HashSet<>();
    Set<Integer> basesSeen = new HashSet<>();
    int rows = 0;
    int selectors = 0;
    try (VecIntDivSelectBridge bridge = new VecIntDivSelectBridge()) {
      for (int n = 1; n < lines.size(); n++) {
        String where = oracle + " line " + (n + 1);
        String[] cols = lines.get(n).split("\t", -1);
        require(cols.length == 10, where + " columns " + cols.length);
        require(!cols[8].equals("REFUSE") && !cols[9].equals("ArithmeticException"),
            where + " refusal-shaped row in dense TSV"
                + " (refusals are edge-corpus-owned INTDIV-EDGE-001)");
        Integer kindIdx = KIND_INDEX.get(cols[0]);
        require(kindIdx != null, where + " unknown kind: " + cols[0]);
        Kind kind = KINDS.get(kindIdx);
        require(parseInt(cols[1], where) == kind.width()
            && cols[2].equals(kind.signed() ? "True" : "False")
            && parseInt(cols[3], where) == kind.lanes(),
            where + " kind columns mismatch");
        int base = parseInt(cols[4], where);
        require(COMMITTED_BASES.contains(base),
            where + " base outside committed oracle: " + base);
        int lane = parseInt(cols[5], where);
        require(0 <= lane && lane < kind.lanes(), where + " lane out of range: " + lane);
        BigInteger x = parseBig(cols[6], where);
        BigInteger y = parseBig(cols[7], where);
        require(!y.equals(BigInteger.ZERO),
            where + " zero divisor in dense TSV (INTDIV-EDGE-001 refusal shape changed?)");
        selectors += checkLane(bridge, entry, kindIdx, kind, base, 0, lane, x, y,
            parseBig(cols[8], where), where);
        selectors += checkLane(bridge, entry, kindIdx, kind, base, 1, lane, x, y,
            parseBig(cols[9], where), where);
        rows++;
        String key = kind.name() + "/base " + base;
        Rowset rowset = rowsets.get(key);
        if (rowset == null) {
          rowset = new Rowset(key, kind.lanes());
          rowsets.put(key, rowset);
          order.add(key);
        }
        require(!rowset.seen.get(lane), where + " duplicate lane for " + key);
        rowset.seen.set(lane);
        kindsSeen.add(kindIdx);
        basesSeen.add(base);
        if (!rowset.reported && rowset.seen.cardinality() == rowset.lanes) {
          rowset.reported = true;
          System.out.println("ok " + key + ": " + (2 * rowset.lanes) + " selectors agree");
        }
      }
    }
    // Committed oracle pins: 96 row-sets (4 bases x 24 kinds),
    // 1680 rows (4 x lane-sum 420), 3360 selectors (2 ops x rows).
    require(rowsets.size() == 96, "row-sets " + rowsets.size() + " != committed 96");
    require(order.size() == 96 && rowsets.values().stream().allMatch(r -> r.reported),
        "incomplete row-set coverage");
    require(rows == 1680, "data rows " + rows + " != committed 1680");
    require(selectors == 3360, "selectors " + selectors + " != committed 3360");
    require(kindsSeen.size() == 24, "kinds covered " + kindsSeen.size() + " != 24");
    require(basesSeen.equals(COMMITTED_BASES), "bases covered " + basesSeen);
    System.out.println("vecintdiv-dense PASS rowsets=" + rowsets.size()
        + " selectors=" + selectors + " rows=" + rows);
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    Path oracle;
    if (args.length >= 3 && args[0].equals("--jstg")) {
      // The entry reaches the NOINLINE Vector probes, so every module
      // document (DENSESELECT plus its Vector dependency) must be compiled
      // together; the oracle is always the last argument.
      List<Path> docs = new ArrayList<>();
      for (int i = 1; i < args.length - 1; i++) {
        docs.add(Path.of(args[i]));
      }
      files = Main.compile(List.copyOf(docs));
      oracle = Path.of(args[args.length - 1]);
    } else if (args.length == 3 && args[0].equals("--haskell")) {
      files = jarEntries(Path.of(args[1]));
      oracle = Path.of(args[2]);
    } else {
      System.err.println("usage: VecIntDivDenseHaskellCheck"
          + " --jstg DENSESELECT.jstg.json [VECTOR.jstg.json ...] DENSE.tsv"
          + " | --haskell PROGRAM.jar DENSE.tsv");
      System.exit(2);
      return;
    }
    sweep(link(files), oracle);
  }
}
