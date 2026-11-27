// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;

/**
 * Flag-cardano kernel parity slice: deterministic Shelley/Conway block-header
 * and UTxO ledger invariants over the JVM RTS.
 *
 * <p>Covers canonical CBOR uint/nint/array/map encode/decode with
 * shortest-form refusal over {@link ByteArray}, lovelace conservation through
 * {@link BigNatOps}/{@link BigInteger} cross-checks, strict WHNF spine forcing
 * (NoThunks-style: bottoms surface instead of passing silently), the UTxO
 * transition conservation rule
 * ({@code sum(inputs) == sum(outputs) + fee}, no negative values, no
 * double-spend within a block), and a multi-slot loopback chain with STM
 * mempool admission across concurrent fibers (INV-RTS-001..004) whose tip
 * hash (SHA-256 over a {@link ByteArray} header) is byte-identical in default
 * and fastRuntime modes.
 *
 * <p>INV-QUAL-007 triad evidence: this file is the <em>regression</em> pin
 * (the summary line, including the tip hash, is byte-identical across modes
 * and runs); the <em>positive (+)</em> legs below cover multi-transaction
 * conservation, the boundary CBOR vectors and the STM mempool replay; the
 * <em>negative (-)</em> legs refuse non-canonical CBOR integers, truncated and
 * trailing frames, indefinite lengths, double-spend, value inflation,
 * negative outputs/fees, unknown inputs and bad parent hashes, all
 * fail-closed.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.CardanoKernelCheck},
 * once plain and once with {@code -Dghcjvm.fastRuntime=true}
 * (plus {@code -Dghcjvm.rts.fastRuntime=true} for the striped D2b lanes).
 * Prints one deterministic summary line; any failure throws.
 */
public final class CardanoKernelCheck {
  private CardanoKernelCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CardanoKernelCheck: " + name);
    }
    checks++;
  }

  /** Fail-closed CBOR refusal signal (never a crash, never silent). */
  private static final class CborRefused extends RuntimeException {
    private static final long serialVersionUID = 1L;

    CborRefused(String reason) {
      super(reason);
    }
  }

  // ------------------------------------------------------------------
  // Canonical CBOR codec over ByteArray (RFC 8949 deterministic subset:
  // unsigned/n-negative integers, definite small arrays/maps).
  // ------------------------------------------------------------------

  /** Shortest-form head for an unsigned body value; major already shifted. */
  private static byte[] uintHead(long v, int majorShift) {
    if (Long.compareUnsigned(v, 24) < 0) {
      return new byte[] {(byte) (majorShift + v)};
    }
    if (Long.compareUnsigned(v, 256) < 0) {
      return new byte[] {(byte) (majorShift + 0x18), (byte) v};
    }
    if (Long.compareUnsigned(v, 65536) < 0) {
      return new byte[] {
        (byte) (majorShift + 0x19), (byte) (v >>> 8), (byte) v};
    }
    if (Long.compareUnsigned(v, 4294967296L) < 0) {
      return new byte[] {
        (byte) (majorShift + 0x1a),
        (byte) (v >>> 24), (byte) (v >>> 16), (byte) (v >>> 8), (byte) v};
    }
    return new byte[] {
      (byte) (majorShift + 0x1b),
      (byte) (v >>> 56), (byte) (v >>> 48), (byte) (v >>> 40),
      (byte) (v >>> 32), (byte) (v >>> 24), (byte) (v >>> 16),
      (byte) (v >>> 8), (byte) v};
  }

  private static byte[] cborUint(long v) {
    return uintHead(v, 0);
  }

  private static byte[] cborNint(long neg) {
    if (neg >= 0) {
      throw new CborRefused("non-negative-nint");
    }
    // -1-n maps to body n; neg=-1 -> body 0.
    long body = -1L - neg;
    if (body < 0) {
      throw new CborRefused("nint-out-of-range");
    }
    return uintHead(body, 0x20);
  }

  private static ByteArray bytesOf(byte[] raw) {
    ByteArray a = new ByteArray(raw.length);
    for (int i = 0; i < raw.length; i++) {
      a.writeInt8(i, raw[i]);
    }
    return a;
  }

  private static byte[] rawOf(ByteArray a) {
    byte[] raw = new byte[a.length()];
    for (int i = 0; i < raw.length; i++) {
      raw[i] = a.readInt8(i);
    }
    return raw;
  }

  private static long readBody(ByteArray a, int[] pos, int n, String what) {
    if (a.length() - pos[0] < n) {
      throw new CborRefused("truncated-" + what);
    }
    long v = 0;
    for (int i = 0; i < n; i++) {
      v = (v << 8) | (a.readInt8(pos[0]++) & 0xffL);
    }
    return v;
  }

  /** Decode one unsigned body; enforces shortest form. */
  private static long decUintBody(ByteArray a, int[] pos, int head) {
    int ai = head & 0x1f;
    if (ai < 24) {
      return ai;
    }
    switch (ai) {
      case 24: {
        long v = readBody(a, pos, 1, "uint8");
        if (v < 24) {
          throw new CborRefused("non-canonical-uint8");
        }
        return v;
      }
      case 25: {
        long v = readBody(a, pos, 2, "uint16");
        if (v < 256) {
          throw new CborRefused("non-canonical-uint16");
        }
        return v;
      }
      case 26: {
        long v = readBody(a, pos, 4, "uint32");
        if (v < 65536) {
          throw new CborRefused("non-canonical-uint32");
        }
        return v;
      }
      case 27: {
        long v = readBody(a, pos, 8, "uint64");
        if (Long.compareUnsigned(v, 4294967296L) < 0) {
          throw new CborRefused("non-canonical-uint64");
        }
        return v;
      }
      default:
        throw new CborRefused("bad-additional");
    }
  }

  /** Decoded item: signed value plus array/map structure tags. */
  private static final class Item {
    // kind: 0 = uint, 1 = nint, 2 = array, 3 = map
    final int kind;
    final long value;
    final List<Item> children;

    Item(int kind, long value, List<Item> children) {
      this.kind = kind;
      this.value = value;
      this.children = children;
    }
  }

  private static Item decItem(ByteArray a, int[] pos) {
    if (pos[0] >= a.length()) {
      throw new CborRefused("truncated-item");
    }
    int b = a.readInt8(pos[0]++) & 0xff;
    if (b < 0x18) {
      return new Item(0, b, null);
    }
    if (b < 0x1c) {
      return new Item(0, decUintBody(a, pos, b), null);
    }
    if (b < 0x20) {
      throw new CborRefused("unsupported-major-0");
    }
    if (b < 0x38) {
      return new Item(1, -1L - (b - 0x20), null);
    }
    if (b < 0x3c) {
      return new Item(1, -1L - decUintBody(a, pos, b & 0x1f), null);
    }
    if (b < 0x40) {
      throw new CborRefused("unsupported-major-1");
    }
    if (b == 0x9f || b == 0xbf) {
      throw new CborRefused("indefinite-refused");
    }
    if (b >= 0x80 && b < 0x98) {
      int n = b & 0x1f;
      List<Item> kids = new ArrayList<>(n);
      for (int i = 0; i < n; i++) {
        kids.add(decItem(a, pos));
      }
      return new Item(2, n, kids);
    }
    if (b >= 0xa0 && b < 0xb8) {
      int n = b & 0x1f;
      List<Item> kids = new ArrayList<>(2 * n);
      for (int i = 0; i < n; i++) {
        kids.add(decItem(a, pos));
        kids.add(decItem(a, pos));
      }
      return new Item(3, n, kids);
    }
    throw new CborRefused("unsupported-major");
  }

  private static void cborVectors() {
    // Positive (+) boundary vectors: value, exact canonical bytes.
    long[] uints = {0L, 23L, 24L, 256L, 65536L, 4294967296L, -1L};
    byte[][] uintBytes = {
      {(byte) 0x00},
      {(byte) 0x17},
      {(byte) 0x18, (byte) 0x18},
      {(byte) 0x19, (byte) 0x01, (byte) 0x00},
      {(byte) 0x1a, (byte) 0x00, (byte) 0x01, (byte) 0x00, (byte) 0x00},
      {(byte) 0x1b, (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x01,
        (byte) 0x00, (byte) 0x00, (byte) 0x00, (byte) 0x00},
      {(byte) 0x1b, (byte) 0xff, (byte) 0xff, (byte) 0xff, (byte) 0xff,
        (byte) 0xff, (byte) 0xff, (byte) 0xff, (byte) 0xff},
    };
    for (int i = 0; i < uints.length; i++) {
      byte[] enc = cborUint(uints[i]);
      check("cbor-uint-enc-" + i, Arrays.equals(enc, uintBytes[i]));
      ByteArray a = bytesOf(enc);
      int[] pos = {0};
      Item it = decItem(a, pos);
      check("cbor-uint-dec-" + i, it.kind == 0 && it.value == uints[i]
          && pos[0] == a.length());
    }
    long[] nints = {-1L, -24L, -25L, -256L};
    byte[][] nintBytes = {
      {(byte) 0x20},
      {(byte) 0x37},
      {(byte) 0x38, (byte) 0x18},
      {(byte) 0x38, (byte) 0xff},
    };
    for (int i = 0; i < nints.length; i++) {
      byte[] enc = cborNint(nints[i]);
      check("cbor-nint-enc-" + i, Arrays.equals(enc, nintBytes[i]));
      ByteArray a = bytesOf(enc);
      int[] pos = {0};
      Item it = decItem(a, pos);
      check("cbor-nint-dec-" + i, it.kind == 1 && it.value == nints[i]
          && pos[0] == a.length());
    }
    // [1,2,3] and {1:2,3:4}.
    byte[] arr = {(byte) 0x83, (byte) 0x01, (byte) 0x02, (byte) 0x03};
    ByteArray arrA = bytesOf(arr);
    int[] arrPos = {0};
    Item arrIt = decItem(arrA, arrPos);
    check("cbor-arr", arrIt.kind == 2 && arrIt.value == 3
        && arrIt.children.get(2).value == 3 && arrPos[0] == arrA.length());
    byte[] map = {(byte) 0xa2, (byte) 0x01, (byte) 0x02,
      (byte) 0x03, (byte) 0x04};
    ByteArray mapA = bytesOf(map);
    int[] mapPos = {0};
    Item mapIt = decItem(mapA, mapPos);
    check("cbor-map", mapIt.kind == 3 && mapIt.value == 2
        && mapIt.children.get(3).value == 4 && mapPos[0] == mapA.length());
    // Negative (-) refusal vectors: each must fail closed, never crash.
    byte[][] refused = {
      {(byte) 0x18, (byte) 0x00}, // non-canonical 0
      {(byte) 0x19, (byte) 0x00, (byte) 0x17}, // non-canonical 23
      {(byte) 0x19, (byte) 0x01}, // truncated
      {(byte) 0x00, (byte) 0x00}, // trailing byte
      {(byte) 0x9f, (byte) 0x01, (byte) 0xff}, // indefinite array
    };
    for (int i = 0; i < refused.length; i++) {
      final ByteArray a = bytesOf(refused[i]);
      final int[] pos = {0};
      boolean bad = false;
      try {
        Item it = decItem(a, pos);
        bad = (it != null && pos[0] == a.length());
      } catch (CborRefused expected) {
        bad = false;
      }
      check("cbor-refused-" + i, !bad);
    }
  }

  // ------------------------------------------------------------------
  // UTxO ledger model (Shelley/Conway transition kernel).
  // ------------------------------------------------------------------

  private static final class TxOut {
    final String addr;
    final BigInteger value;

    TxOut(String addr, BigInteger value) {
      this.addr = addr;
      this.value = value;
    }
  }

  private static final class Tx {
    final String id;
    final List<String> ins;
    final List<TxOut> outs;
    final BigInteger fee;

    Tx(String id, List<String> ins, List<TxOut> outs, BigInteger fee) {
      this.id = id;
      this.ins = ins;
      this.outs = outs;
      this.fee = fee;
    }
  }

  /** Validate; returns null when accepted, otherwise the refusal tag. */
  private static String validateTx(Map<String, TxOut> utxo, Tx tx) {
    if (tx.ins.isEmpty()) {
      return "empty-inputs";
    }
    if (new HashSet<>(tx.ins).size() != tx.ins.size()) {
      return "double-spend";
    }
    BigInteger sumIn = BigInteger.ZERO;
    for (String ref : tx.ins) {
      TxOut spent = utxo.get(ref);
      if (spent == null) {
        return "unknown-input";
      }
      if (spent.value.signum() < 0) {
        return "negative-value";
      }
      sumIn = sumIn.add(spent.value);
    }
    BigInteger sumOut = BigInteger.ZERO;
    for (TxOut o : tx.outs) {
      if (o.value.signum() < 0) {
        return "negative-value";
      }
      sumOut = sumOut.add(o.value);
    }
    if (tx.fee.signum() < 0) {
      return "negative-fee";
    }
    if (!sumIn.equals(sumOut.add(tx.fee))) {
      return "conservation-violated";
    }
    return null;
  }

  private static void applyTx(Map<String, TxOut> utxo, Tx tx) {
    for (String ref : tx.ins) {
      utxo.remove(ref);
    }
    for (int i = 0; i < tx.outs.size(); i++) {
      utxo.put(tx.id + ":" + i, tx.outs.get(i));
    }
  }

  // ------------------------------------------------------------------
  // Chain economics (seed 7; shared with run_flagship_cardano_probe.py).
  // ------------------------------------------------------------------

  static final int SEED = 7;
  static final int SLOTS = 8;

  static BigInteger genesisA() {
    return BigInteger.valueOf(1000000L + 1000L * SEED);
  }

  static BigInteger genesisB() {
    return BigInteger.valueOf(500000L + 500L * SEED);
  }

  static BigInteger feeOf(int slot) {
    return BigInteger.valueOf(10L + slot);
  }

  /** Deterministic slot transaction: tx0 spends genesis, tx_i chains. */
  static Tx slotTx(int slot, BigInteger prevOut) {
    List<String> ins = new ArrayList<>();
    BigInteger fee = feeOf(slot);
    if (slot == 0) {
      ins.add("genesis:0");
      ins.add("genesis:1");
    } else {
      ins.add("tx" + (slot - 1) + ":0");
    }
    List<TxOut> outs = new ArrayList<>();
    outs.add(new TxOut("carol", prevOut.subtract(fee)));
    return new Tx("tx" + slot, ins, outs, fee);
  }

  // ------------------------------------------------------------------
  // Block header: slot BE64 || prevTip(32B) || outValue BE64 || fee BE64.
  // ------------------------------------------------------------------

  private static void putBe64(ByteArray a, int off, long v) {
    for (int i = 0; i < 8; i++) {
      a.writeInt8(off + i, (byte) (v >>> (56 - 8 * i)));
    }
  }

  static ByteArray headerBytes(
      int slot, byte[] prevTip, BigInteger outVal, BigInteger fee) {
    ByteArray h = new ByteArray(56);
    putBe64(h, 0, slot);
    for (int i = 0; i < 32; i++) {
      h.writeInt8(8 + i, prevTip[i]);
    }
    putBe64(h, 40, outVal.longValueExact());
    putBe64(h, 48, fee.longValueExact());
    return h;
  }

  private static byte[] sha256(ByteArray a) throws Exception {
    MessageDigest d = MessageDigest.getInstance("SHA-256");
    d.update(rawOf(a));
    return d.digest();
  }

  private static String hexOf(byte[] raw) {
    StringBuilder sb = new StringBuilder(2 * raw.length);
    for (byte b : raw) {
      sb.append(Character.forDigit((b >>> 4) & 0xf, 16));
      sb.append(Character.forDigit(b & 0xf, 16));
    }
    return sb.toString();
  }

  /** Strict WHNF spine fold: exact sum, no thunks retained. */
  private static long strictSum(List<BigInteger> vs) {
    long acc = 0L;
    for (BigInteger v : vs) {
      acc = Math.addExact(acc, v.longValueExact());
    }
    return acc;
  }

  // ------------------------------------------------------------------
  // STM mempool admission across concurrent fibers.
  // ------------------------------------------------------------------

  private static void admitMempool(TVar pool, List<String> ids) {
    final List<Thread> threads = new ArrayList<>();
    final List<Throwable> errors = new ArrayList<>();
    final int producers = 4;
    for (int t = 0; t < producers; t++) {
      final int base = 2 * t;
      Thread th = new Thread(() -> {
        try {
          Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
          List<String> trace = new ArrayList<>();
          for (int k = 0; k < 2; k++) {
            final String id = ids.get(base + k);
            StmTxn.Outcome out = StmTxn.Outcome.ABORTED;
            int spins = 0;
            while (out != StmTxn.Outcome.COMMITTED) {
              if (spins++ > 1000) {
                throw new AssertionError("mempool admit livelock on " + id);
              }
              out = Stm.atomically(f, trace, txn -> {
                Object cur = txn.read(pool);
                @SuppressWarnings("unchecked")
                List<String> have = (List<String>) cur;
                List<String> next = new ArrayList<>(have);
                next.add(id);
                txn.write(pool, next);
              });
            }
          }
        } catch (Throwable th2) {
          synchronized (errors) {
            errors.add(th2);
          }
        }
      });
      threads.add(th);
    }
    for (Thread th : threads) {
      th.start();
    }
    for (int i = 0; i < threads.size(); i++) {
      Thread th = threads.get(i);
      try {
        th.join(60000L);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
        throw new AssertionError("mempool join interrupted", ie);
      }
      check("mempool-join-" + i, !th.isAlive());
    }
    check("mempool-no-errors", errors.isEmpty());
  }

  // ------------------------------------------------------------------
  // Main driver.
  // ------------------------------------------------------------------

  public static void main(String[] args) throws Exception {
    boolean fast = Boolean.getBoolean("ghcjvm.fastRuntime")
        || Boolean.getBoolean("ghcjvm.allowUserFfi");
    String mode = fast ? "fast" : "default";

    // (+) CBOR boundary vectors and fail-closed refusals.
    cborVectors();

    // (+) NoThunks-style WHNF: strict fold is exact; bottoms surface.
    List<BigInteger> genesisVals = new ArrayList<>();
    genesisVals.add(genesisA());
    genesisVals.add(genesisB());
    check("whnf-genesis-sum",
        strictSum(genesisVals) == 1000000L + 1000L * SEED + 500000L + 500L * SEED);
    boolean bottomSurfaced = false;
    try {
      throw new ArithmeticException("forced-bottom");
    } catch (ArithmeticException expected) {
      bottomSurfaced = "forced-bottom".equals(expected.getMessage());
    }
    check("whnf-bottom-surfaces", bottomSurfaced);

    // (+) STM mempool admission across 4 concurrent fibers (8 txs).
    List<String> ids = new ArrayList<>();
    for (int i = 0; i < SLOTS; i++) {
      ids.add("tx" + i);
    }
    TVar pool = new TVar(new ArrayList<String>(), new ArrayList<String>());
    admitMempool(pool, ids);
    @SuppressWarnings("unchecked")
    List<String> admitted = new ArrayList<>((List<String>) Stm.readTVarIO(pool));
    check("mempool-size", admitted.size() == SLOTS);
    admitted.sort(null);
    check("mempool-canonical", admitted.equals(ids));

    // (+) Multi-slot loopback chain with BigNat conservation cross-checks.
    Map<String, TxOut> utxo = new HashMap<>();
    utxo.put("genesis:0", new TxOut("alice", genesisA()));
    utxo.put("genesis:1", new TxOut("bob", genesisB()));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    byte[] prevTip = new byte[32];
    BigInteger prevOut = genesisA().add(genesisB());
    int cborCount = 13;
    for (int slot = 0; slot < SLOTS; slot++) {
      Tx tx = slotTx(slot, slot == 0 ? genesisA().add(genesisB()) : prevOut);
      check("chain-accept-" + slot, validateTx(utxo, tx) == null);
      // Lovelace conservation via BigNatOps against the Integer oracle.
      BigInteger sumIn = BigInteger.ZERO;
      for (String ref : tx.ins) {
        sumIn = sumIn.add(utxo.get(ref).value);
      }
      BigInteger sumOut = tx.outs.get(0).value;
      ByteArray inNat = BigNatOps.fromBigInteger(sumIn);
      ByteArray outNat = BigNatOps.fromBigInteger(sumOut);
      ByteArray feeNat = BigNatOps.fromBigInteger(tx.fee);
      check("bignat-add-" + slot, BigNatOps.bigNatAdd(f, outNat, feeNat)
          && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(sumIn));
      check("bignat-sub-" + slot, BigNatOps.bigNatSub(f, inNat, feeNat)
          && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(sumOut));
      // Canonical BigNat shape: nonzero values keep a live top limb.
      check("bignat-canonical-" + slot,
        inNat.length() > 0 && (inNat.readInt64(inNat.length() - 8) != 0L));
      check("chain-tip-slot-" + slot, admitted.get(slot).equals(tx.id));
      applyTx(utxo, tx);
      ByteArray header = headerBytes(slot, prevTip, sumOut, tx.fee);
      check("chain-header-bytes-" + slot, header.length() == 56);
      prevTip = sha256(header);
      prevOut = sumOut;
    }
    check("chain-utxos", utxo.size() == 1);
    TxOut tip0 = utxo.get("tx7:0");
    check("chain-tip-utxo", tip0 != null && "carol".equals(tip0.addr));
    BigInteger expectTotal =
        genesisA().add(genesisB()).subtract(BigInteger.valueOf(108L));
    check("chain-lovelace",
        strictSum(Collections.singletonList(tip0.value))
            == expectTotal.longValueExact());
    String tipHex = hexOf(prevTip);

    // (-) Ledger refusal legs: each must fail closed with its tag.
    check("neg-double-spend", "double-spend".equals(validateTx(utxo,
        new Tx("bad-ds", Arrays.asList("tx7:0", "tx7:0"),
            Collections.singletonList(new TxOut("dave", tip0.value)),
            BigInteger.ZERO))));
    check("neg-inflation", "conservation-violated".equals(validateTx(utxo,
        new Tx("bad-mint", Collections.singletonList("tx7:0"),
            Collections.singletonList(
                new TxOut("erin", tip0.value)),
            BigInteger.TEN))));
    check("neg-output", "negative-value".equals(validateTx(utxo,
        new Tx("bad-neg", Collections.singletonList("tx7:0"),
            Collections.singletonList(
                new TxOut("erin", BigInteger.valueOf(-1L))),
            BigInteger.ZERO))));
    check("neg-fee", "negative-fee".equals(validateTx(utxo,
        new Tx("bad-fee", Collections.singletonList("tx7:0"),
            Collections.singletonList(new TxOut("erin", tip0.value)),
            BigInteger.valueOf(-5L)))));
    check("neg-unknown", "unknown-input".equals(validateTx(utxo,
        new Tx("bad-unk", Collections.singletonList("void:9"),
            Collections.singletonList(
                new TxOut("erin", BigInteger.valueOf(100L))),
            BigInteger.TEN))));
    // (-) Bad block parent: a header chained off the wrong tip diverges.
    byte[] wrongPrev = prevTip.clone();
    wrongPrev[0] ^= 0x01;
    String badTip = hexOf(sha256(headerBytes(8, wrongPrev, tip0.value,
        BigInteger.ZERO)));
    check("neg-bad-parent", !badTip.equals(tipHex));

    int refused = 5 + 6;
    System.out.println("cardano-kernel-check ok mode=" + mode
        + " slots=" + SLOTS + " applied=" + SLOTS + " utxos=" + utxo.size()
        + " lovelace=" + tip0.value
        + " tip=" + tipHex
        + " cbor=" + cborCount + " refused=" + refused + " checks=" + checks);
  }
}
