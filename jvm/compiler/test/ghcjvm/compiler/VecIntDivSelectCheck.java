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
 * Runnable INTDIV transport proof: drives the real compiled {@code
 * VecIntDivSelect.selectedEntry} ({@code Int# -> Int#}) over every committed
 * edge selector and compares each observed scalar against the unchanged edge
 * TSV bytes (the {@code (q, r)} columns are {@code expectQuotRem} over {@code
 * edgeRows}, produced by the committed {@code VecIntDivEdgeDriver}).
 *
 * <p>Entry ABI (mirrors {@code VecIntDivSelect}; the argument is masked to 31
 * bits, then {@code lane = n mod 64}, {@code op = (n div 64) mod 2} (0 quot, 1
 * rem), {@code set = (n div 128) mod 4}, {@code kind = (n div 512) mod 32},
 * {@code salt = n div 16384}):
 * {@code selector = lane | op<<6 | set<<7 | kind<<9 | salt<<14}.
 *
 * <p>Observed scalars are normalized with the exact {@code canonical} /
 * {@code normalizeJvmLane} mirror (unsigned lanes reinterpret bit-for-bit, so
 * a raw {@code -1} long is {@code 2^64-1} for {@code Word64}) before
 * comparison against the TSV {@code q}/{@code r} columns. Target-defined
 * policy is preserved exactly: zero divisors never appear in this TSV (every
 * row asserts {@code y != 0}; the zero edge is INTDIV-EDGE-001 refusal rows,
 * skipped here), and signed {@code MIN/-1} wraps per {@code canonical} with
 * no special case.
 *
 * <p>Coverage pinned by this consumer: all 24 kinds, all 4 edge sets, exactly
 * the committed salts {@code {0, 5}}, both ops, every lane (192 row-sets,
 * 3360 rows, 6720 selectors). Out of scope: dense {@code VecIntDivVector}
 * base-pair transport (coordinator-owned), refusal probes (INTDIV-EDGE-001),
 * and salts beyond the committed pair (ABI-encodable but oracle-unpinned).
 */
public final class VecIntDivSelectCheck {
  private VecIntDivSelectCheck() {}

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

  private static final Map<String, Integer> SET_INDEX =
      Map.of("minm1", 0, "trunc", 1, "laneiso", 2, "singleton", 3);

  /** Exactly the committed {@code edgeSalts}; anything else fails LOUD. */
  private static final Set<Long> COMMITTED_SALTS = Set.of(0L, 5L);

  private static final String HEADER =
      "set\tkind\twidth\tsigned\tlanes\tsalt\tlane\tx\ty\tq\tr\tnote";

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

  private static long parseLong(String value, String where) {
    try {
      return Long.parseLong(value);
    } catch (NumberFormatException bad) {
      throw new AssertionError("FAIL " + where + " bad long: " + value + " (" + bad + ")");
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
  private static long encode(int kind, int set, long salt, int op, int lane) {
    return (long) lane | ((long) op << 6) | ((long) set << 7) | ((long) kind << 9)
        | (salt << 14);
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
    return new Linker(files).link("VecIntDivSelect", "selectedEntry", 1,
        List.of("int"), List.of("int"));
  }

  private static int checkLane(VecIntDivSelectBridge bridge, Info entry, int kindIdx,
      Kind kind, int set, long salt, int op, int lane, BigInteger x, BigInteger y,
      BigInteger want, String where) {
    long selector = encode(kindIdx, set, salt, op, lane);
    long observed = bridge.run(entry, selector);
    BigInteger normalized = canonical(kind, observed);
    require(normalized.equals(want),
        where + " " + (op == 0 ? "quot" : "rem") + " kind=" + kind.name()
            + " set=" + set + " salt=" + salt + " lane=" + lane + " x=" + x + " y=" + y
            + " selector=" + selector + " want=" + want + " observed=" + observed
            + " normalized=" + normalized);
    return 1;
  }

  /** INTDIV-EDGE-001 rows are out of scope here: validate shape, then skip. */
  private static void checkRefusal(String[] cols, String where) {
    Integer kindIdx = KIND_INDEX.get(cols[1]);
    require(kindIdx != null, where + " unknown refusal kind: " + cols[1]);
    Kind kind = KINDS.get(kindIdx);
    require(parseInt(cols[2], where) == kind.width()
        && cols[3].equals(kind.signed() ? "True" : "False")
        && parseInt(cols[4], where) == kind.lanes(),
        where + " refusal kind columns mismatch");
    require(cols[5].equals("0"), where + " refusal salt: " + cols[5]);
    int lane = parseInt(cols[6], where);
    require(lane == -1 || (0 <= lane && lane < kind.lanes()),
        where + " refusal lane: " + lane);
    require(cols[8].equals("0"), where + " refusal divisor: " + cols[8]);
    require(cols[9].equals("REFUSE") && cols[10].equals("ArithmeticException"),
        where + " refusal shape: " + cols[9] + "/" + cols[10]);
    require(!cols[11].isEmpty(), where + " refusal note empty");
  }

  /** Mirrors {@code refusalProbes}: 4 probes per kind, 3 when {@code N == 2}. */
  private static int expectedRefusals() {
    int total = 0;
    for (Kind kind : KINDS) {
      total += kind.lanes() > 2 ? 4 : 3;
    }
    return total;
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
    Set<Integer> setsSeen = new HashSet<>();
    Set<Long> saltsSeen = new HashSet<>();
    int rows = 0;
    int selectors = 0;
    int refusals = 0;
    try (VecIntDivSelectBridge bridge = new VecIntDivSelectBridge()) {
      for (int n = 1; n < lines.size(); n++) {
        String where = oracle + " line " + (n + 1);
        String[] cols = lines.get(n).split("\t", -1);
        require(cols.length == 12, where + " columns " + cols.length);
        if (cols[0].equals("refusal")) {
          checkRefusal(cols, where);
          refusals++;
          continue;
        }
        Integer setIdx = SET_INDEX.get(cols[0]);
        require(setIdx != null, where + " unknown set: " + cols[0]);
        Integer kindIdx = KIND_INDEX.get(cols[1]);
        require(kindIdx != null, where + " unknown kind: " + cols[1]);
        Kind kind = KINDS.get(kindIdx);
        require(parseInt(cols[2], where) == kind.width()
            && cols[3].equals(kind.signed() ? "True" : "False")
            && parseInt(cols[4], where) == kind.lanes(),
            where + " kind columns mismatch");
        long salt = parseLong(cols[5], where);
        require(COMMITTED_SALTS.contains(salt),
            where + " salt outside committed oracle: " + salt);
        int lane = parseInt(cols[6], where);
        require(0 <= lane && lane < kind.lanes(), where + " lane out of range: " + lane);
        BigInteger x = parseBig(cols[7], where);
        BigInteger y = parseBig(cols[8], where);
        require(!y.equals(BigInteger.ZERO),
            where + " zero divisor in edge TSV (INTDIV-EDGE-001 refusal shape changed?)");
        selectors += checkLane(bridge, entry, kindIdx, kind, setIdx, salt, 0, lane, x, y,
            parseBig(cols[9], where), where);
        selectors += checkLane(bridge, entry, kindIdx, kind, setIdx, salt, 1, lane, x, y,
            parseBig(cols[10], where), where);
        rows++;
        String key = cols[0] + "/" + kind.name() + "/salt " + salt;
        Rowset rowset = rowsets.get(key);
        if (rowset == null) {
          rowset = new Rowset(key, kind.lanes());
          rowsets.put(key, rowset);
          order.add(key);
        }
        require(!rowset.seen.get(lane), where + " duplicate lane for " + key);
        rowset.seen.set(lane);
        kindsSeen.add(kindIdx);
        setsSeen.add(setIdx);
        saltsSeen.add(salt);
        if (!rowset.reported && rowset.seen.cardinality() == rowset.lanes) {
          rowset.reported = true;
          System.out.println("ok " + key + ": " + (2 * rowset.lanes) + " selectors agree");
        }
      }
    }
    // Committed oracle pins: 192 row-sets (4 sets x 24 kinds x 2 salts),
    // 3360 rows (8 x lane-sum 420), 6720 selectors (2 ops x rows).
    require(rowsets.size() == 192, "row-sets " + rowsets.size() + " != committed 192");
    require(order.size() == 192 && rowsets.values().stream().allMatch(r -> r.reported),
        "incomplete row-set coverage");
    require(rows == 3360, "data rows " + rows + " != committed 3360");
    require(selectors == 6720, "selectors " + selectors + " != committed 6720");
    require(kindsSeen.size() == 24, "kinds covered " + kindsSeen.size() + " != 24");
    require(setsSeen.size() == 4, "sets covered " + setsSeen.size() + " != 4");
    require(saltsSeen.equals(COMMITTED_SALTS), "salts covered " + saltsSeen);
    require(refusals == expectedRefusals(),
        "refusals skipped " + refusals + " != " + expectedRefusals());
    System.out.println("vecintdiv-select PASS rowsets=" + rowsets.size()
        + " selectors=" + selectors + " rows=" + rows + " refusals-skipped=" + refusals);
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    Path oracle;
    if (args.length >= 3 && args[0].equals("--jstg")) {
      // The entry reaches the NOINLINE EdgeVector probes, so every module
      // document (SELECT plus its EdgeVector dependency) must be compiled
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
      System.err.println("usage: VecIntDivSelectCheck"
          + " --jstg SELECT.jstg.json [EDGEVECTOR.jstg.json ...] EDGE.tsv"
          + " | --haskell PROGRAM.jar EDGE.tsv");
      System.exit(2);
      return;
    }
    sweep(link(files), oracle);
  }
}
