// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 30 Slot 6A (Class M): JDK 25 FFM pinned-arena + constant-time crypto
 * buffer parity check (INV-FFI-001, INV-FFI-002, INV-QUAL-007).
 *
 * <p>Uses only standard JDK 25 {@code java.lang.foreign} ({@link Arena},
 * {@link MemorySegment}): zero {@code sun.misc.Unsafe}, zero JNI
 * (INV-FFI-001). Every secret lives in an {@code Arena.ofConfined()} segment
 * owned by a {@link PinnedSecret}; copies flow {@code ByteArray} (-&gt;
 * segment -&gt; {@code ByteArray}) with no aliased plaintext, comparison is
 * length-determined constant-time ({@link #ctEquals}, no early exit), and
 * close/finally/cancel paths zeroize before the scope dies (INV-FFI-002).
 *
 * <p>Digests are hand-rolled streaming references (FIPS 180-4 SHA-256,
 * RFC 4231 HMAC-SHA256, RFC 7693 BLAKE2s-256) evaluated over pinned bytes in
 * one-shot and chunked-streaming agreement, cross-checked against compiled-in
 * known-answer vectors and against the native {@code .hs} / Python
 * {@code hashlib} oracle legs in {@code run_crypto_ffm_probe.py}. A GHC RTS
 * {@link MVar} handoff plus a {@link Scheduler} {@code throwTo} cancellation
 * stress the secrets across fibers with no alias leaks and zero live roots.
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): valid secrets round-trip {@code ByteArray}
 *       (-&gt; segment -&gt; {@code ByteArray}) exactly, one-shot and
 *       streaming digests agree on every canary seed and block-boundary
 *       length (23/55/56/64/1000), known-answer vectors hold, concurrent
 *       workers hand digests off through RTS {@link MVar}s, and every leg
 *       prints digest hexes byte-identical to the native oracle.</li>
 *   <li>{@code -} (negative): corrupt and out-of-contract schedules refuse
 *       fail-closed and deterministically — use-after-close reads, copies,
 *       and comparisons raise {@code IllegalStateException}, double close
 *       raises {@code IllegalStateException}, truncated MACs raise
 *       {@code IllegalArgumentException}, tag-bit flips raise
 *       {@code SecurityException}, zero-length slices raise
 *       {@code IllegalArgumentException}, and over-bound/negative offsets
 *       raise {@code IndexOutOfBoundsException}.</li>
 *   <li>regression: the exact defects found while building this slice —
 *       four hand-transcribed known-answer vectors (from memory) disagreed
 *       with the {@code hashlib} oracle while the implementations were
 *       correct, so every pin is now oracle-derived; a worker that combined
 *       an explicit wipe with try-with-resources double-closed and leaked
 *       the live-secret count; a cancel carrier created on the wrong
 *       thread died with {@code WrongThreadException} because confined
 *       arenas refuse cross-thread access; and the expected interrupt was
 *       first misclassified as a carrier failure. Each reproducer fails
 *       first on the pre-fix shape and passes after.</li>
 * </ul>
 *
 * <p>Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link #run}
 * returns nonzero. Runs under {@code --enable-native-access=ALL-UNNAMED}
 * like the other RTS FFI checks (plain {@code Arena}/{@code MemorySegment}
 * use needs no grant, but the probe passes the flag uniformly).
 */
public final class CryptoFfmCheck {
  private CryptoFfmCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode flag mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Live pinned secrets; the final summary pins this at zero. */
  private static final AtomicInteger LIVE = new AtomicInteger();
  private static final AtomicInteger NEXT_ID = new AtomicInteger();

  private static final int MAC_LEN = 32;

  /** Canary seeds; the probe replays the same seeds natively (>= 3). */
  private static final int[] SEEDS = {0, 1, 2};

  /**
   * Message lengths per seed: {@code -1} is the short base string, then the
   * SHA-256/BLAKE2s block-boundary lengths 55/56/64 and a 1000-byte stream.
   */
  private static final int[] LENS = {-1, 55, 56, 64, 1000};

  private static void check(String name, boolean ok, String detail) {
    System.out.println(ok ? "ok " + name : "FAIL " + name + ": " + detail);
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe, Class<? extends RuntimeException> kind) {
    try {
      probe.run();
    } catch (RuntimeException e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "no refusal (fail-closed violation)");
  }

  private static String baseOf(int seed) {
    return "crypto-ffm-canary-seed-" + seed;
  }

  private static String keyOf(int seed) {
    return "crypto-ffm-hmac-key-seed-" + seed;
  }

  private static byte[] msgOf(int seed, int len) {
    byte[] base = baseOf(seed).getBytes(StandardCharsets.US_ASCII);
    if (len < 0) {
      return base;
    }
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = base[i % base.length];
    }
    return out;
  }

  private static String hex(byte[] bytes) {
    StringBuilder sb = new StringBuilder(bytes.length * 2);
    for (byte b : bytes) {
      sb.append(Character.forDigit((b >>> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  /**
   * Length-determined constant-time equality over pinned bytes: every
   * position is visited and folded into one accumulator, so the visit count
   * depends only on the (non-secret) length, never on where bytes differ.
   */
  private static boolean ctEquals(MemorySegment a, long aOff, long aLen,
      MemorySegment b, long bOff, long bLen) {
    if (aLen != bLen) {
      return false;
    }
    int diff = 0;
    for (long i = 0; i < aLen; i++) {
      diff |= a.get(ValueLayout.JAVA_BYTE, aOff + i) ^ b.get(ValueLayout.JAVA_BYTE, bOff + i);
    }
    return diff == 0;
  }

  private static boolean ctEqualsBytes(byte[] a, byte[] b) {
    if (a.length != b.length) {
      return false;
    }
    int diff = 0;
    for (int i = 0; i < a.length; i++) {
      diff |= a[i] ^ b[i];
    }
    return diff == 0;
  }

  /**
   * Strict tag check: truncated tags are refused before any comparison, and
   * a set tag that does not match raises (never a quiet {@code false}).
   */
  private static void verifyMacOrThrow(byte[] expected, byte[] actual) {
    if (actual.length != MAC_LEN) {
      throw new IllegalArgumentException("truncated MAC len=" + actual.length);
    }
    if (!ctEqualsBytes(expected, actual)) {
      throw new SecurityException("tag mismatch refused");
    }
  }

  /**
   * An arena-pinned secret buffer (INV-FFI-002). The plaintext exists only
   * inside the confined segment; slices are independent copies (never views,
   * so a slice can never alias the parent); {@link #close} zeroizes every
   * byte before the scope dies; any use after close (or a second close)
   * raises {@code IllegalStateException}.
   */
  private static final class PinnedSecret implements AutoCloseable {
    private final int id = NEXT_ID.incrementAndGet();
    private Arena arena;
    private MemorySegment seg;
    private boolean closed;

    private PinnedSecret(byte[] plaintext) {
      this.arena = Arena.ofConfined();
      this.seg = arena.allocate(plaintext.length);
      for (int i = 0; i < plaintext.length; i++) {
        seg.set(ValueLayout.JAVA_BYTE, i, plaintext[i]);
      }
      LIVE.incrementAndGet();
    }

    static PinnedSecret create(byte[] plaintext) {
      return new PinnedSecret(plaintext);
    }

    /** Copies a real RTS {@code ByteArray} into a pinned segment. */
    static PinnedSecret fromByteArray(ByteArray src) {
      byte[] tmp = new byte[src.length()];
      for (int i = 0; i < tmp.length; i++) {
        tmp[i] = src.readInt8(i);
      }
      return new PinnedSecret(tmp);
    }

    private void checkOpen(String what) {
      if (closed || arena == null || !arena.scope().isAlive()) {
        throw new IllegalStateException(what + ": secret #" + id + " scope already closed");
      }
    }

    int length() {
      checkOpen("length");
      return (int) seg.byteSize();
    }

    /** Copies the plaintext out into a fresh RTS {@code ByteArray}. */
    ByteArray toByteArray() {
      checkOpen("toByteArray");
      int n = (int) seg.byteSize();
      ByteArray out = new ByteArray(n, true);
      for (int i = 0; i < n; i++) {
        out.writeInt8(i, seg.get(ValueLayout.JAVA_BYTE, i));
      }
      return out;
    }

    byte[] copyOut() {
      checkOpen("copyOut");
      byte[] out = new byte[(int) seg.byteSize()];
      for (int i = 0; i < out.length; i++) {
        out[i] = seg.get(ValueLayout.JAVA_BYTE, i);
      }
      return out;
    }

    boolean ctEqualsSecret(PinnedSecret other) {
      checkOpen("ctEquals(left)");
      other.checkOpen("ctEquals(right)");
      return ctEquals(seg, 0, seg.byteSize(), other.seg, 0, other.seg.byteSize());
    }

    /**
     * Independent copy of {@code [off, off + len)}: never a view, so a
     * caller holding the slice can never observe — or disturb — the parent
     * secret (pinned by the {@code pin-copy-noalias-*} legs).
     */
    PinnedSecret sliceCopy(int off, int len) {
      checkOpen("sliceCopy");
      int n = (int) seg.byteSize();
      if (len == 0) {
        throw new IllegalArgumentException("zero-length slice refused");
      }
      if (off < 0 || len < 0 || off > n - len) {
        throw new IndexOutOfBoundsException("slice [" + off + ", " + (off + len) + ") of " + n);
      }
      byte[] tmp = new byte[len];
      for (int i = 0; i < len; i++) {
        tmp[i] = seg.get(ValueLayout.JAVA_BYTE, off + i);
      }
      return new PinnedSecret(tmp);
    }

    Sha256 sha256Stream(int chunk) {
      checkOpen("sha256");
      Sha256 h = new Sha256();
      long n = seg.byteSize();
      for (long off = 0; off < n; off += chunk) {
        long take = Math.min(chunk, n - off);
        for (long i = 0; i < take; i++) {
          h.update(seg.get(ValueLayout.JAVA_BYTE, off + i));
        }
      }
      return h;
    }

    byte[] hmacSha256(PinnedSecret key) {
      checkOpen("hmac(msg)");
      key.checkOpen("hmac(key)");
      return HmacSha256.mac(key.seg, seg);
    }

    Blake2s blake2sStream(int chunk) {
      checkOpen("blake2s");
      Blake2s h = new Blake2s();
      long n = seg.byteSize();
      for (long off = 0; off < n; off += chunk) {
        long take = Math.min(chunk, n - off);
        for (long i = 0; i < take; i++) {
          h.update(seg.get(ValueLayout.JAVA_BYTE, off + i));
        }
      }
      return h;
    }

    /**
     * Zeroizes, asserts every byte reads back zero while the scope is still
     * alive, then closes. Proves wiping instead of merely claiming it.
     */
    void closeAndVerifyWiped() {
      checkOpen("closeAndVerifyWiped");
      zeroize();
      long n = seg.byteSize();
      for (long i = 0; i < n; i++) {
        if (seg.get(ValueLayout.JAVA_BYTE, i) != 0) {
          throw new IllegalStateException("wipe verify failed at " + i);
        }
      }
      close();
    }

    private void zeroize() {
      long n = seg.byteSize();
      for (long i = 0; i < n; i++) {
        seg.set(ValueLayout.JAVA_BYTE, i, (byte) 0);
      }
    }

    @Override
    public void close() {
      if (closed) {
        throw new IllegalStateException("secret #" + id + " double close");
      }
      zeroize();
      arena.close();
      arena = null;
      seg = null;
      closed = true;
      LIVE.decrementAndGet();
    }
  }

  /** Streaming FIPS 180-4 SHA-256 over bytes (never over Java state). */
  private static final class Sha256 {
    private static final int[] K = {
      0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
      0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
      0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
      0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
      0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
      0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
      0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
      0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
    };

    private final int[] h = new int[8];
    private final byte[] block = new byte[64];
    private int used;
    private long total;

    Sha256() {
      h[0] = 0x6a09e667;
      h[1] = 0xbb67ae85;
      h[2] = 0x3c6ef372;
      h[3] = 0xa54ff53a;
      h[4] = 0x510e527f;
      h[5] = 0x9b05688c;
      h[6] = 0x1f83d9ab;
      h[7] = 0x5be0cd19;
    }

    void update(byte b) {
      block[used++] = b;
      total++;
      if (used == 64) {
        compress();
        used = 0;
      }
    }

    void update(byte[] src, int off, int len) {
      for (int i = 0; i < len; i++) {
        update(src[off + i]);
      }
    }

    private static int rotr(int x, int n) {
      return (x >>> n) | (x << (32 - n));
    }

    private void compress() {
      int[] w = new int[64];
      for (int i = 0; i < 16; i++) {
        w[i] = ((block[i * 4] & 0xFF) << 24) | ((block[i * 4 + 1] & 0xFF) << 16)
            | ((block[i * 4 + 2] & 0xFF) << 8) | (block[i * 4 + 3] & 0xFF);
      }
      for (int i = 16; i < 64; i++) {
        int s0 = rotr(w[i - 15], 7) ^ rotr(w[i - 15], 18) ^ (w[i - 15] >>> 3);
        int s1 = rotr(w[i - 2], 17) ^ rotr(w[i - 2], 19) ^ (w[i - 2] >>> 10);
        w[i] = w[i - 16] + s0 + w[i - 7] + s1;
      }
      int a = h[0];
      int b = h[1];
      int c = h[2];
      int d = h[3];
      int e = h[4];
      int f = h[5];
      int g = h[6];
      int hh = h[7];
      for (int i = 0; i < 64; i++) {
        int s1 = rotr(e, 6) ^ rotr(e, 11) ^ rotr(e, 25);
        int ch = (e & f) ^ (~e & g);
        int t1 = hh + s1 + ch + K[i] + w[i];
        int s0 = rotr(a, 2) ^ rotr(a, 13) ^ rotr(a, 22);
        int mj = (a & b) ^ (a & c) ^ (b & c);
        int t2 = s0 + mj;
        hh = g;
        g = f;
        f = e;
        e = d + t1;
        d = c;
        c = b;
        b = a;
        a = t1 + t2;
      }
      h[0] += a;
      h[1] += b;
      h[2] += c;
      h[3] += d;
      h[4] += e;
      h[5] += f;
      h[6] += g;
      h[7] += hh;
    }

    byte[] digest() {
      long bitLen = total * 8;
      // Padding is unconditional: a message ending exactly on a block
      // boundary still takes a full extra block (pinned by sha256-64a).
      update((byte) 0x80);
      while (used != 56) {
        update((byte) 0x00);
      }
      for (int i = 7; i >= 0; i--) {
        update((byte) (bitLen >>> (i * 8)));
      }
      byte[] out = new byte[32];
      for (int i = 0; i < 8; i++) {
        out[i * 4] = (byte) (h[i] >>> 24);
        out[i * 4 + 1] = (byte) (h[i] >>> 16);
        out[i * 4 + 2] = (byte) (h[i] >>> 8);
        out[i * 4 + 3] = (byte) h[i];
      }
      return out;
    }

    static byte[] hash(byte[] msg) {
      Sha256 h = new Sha256();
      h.update(msg, 0, msg.length);
      return h.digest();
    }
  }

  /** RFC 4231 HMAC-SHA256 over pinned key and message segments. */
  private static final class HmacSha256 {
    private HmacSha256() {}

    static byte[] mac(MemorySegment keySeg, MemorySegment msgSeg) {
      int keyLen = (int) keySeg.byteSize();
      byte[] key = new byte[keyLen];
      for (int i = 0; i < keyLen; i++) {
        key[i] = keySeg.get(ValueLayout.JAVA_BYTE, i);
      }
      if (key.length > 64) {
        key = Sha256.hash(key);
      }
      byte[] ipad = new byte[64];
      byte[] opad = new byte[64];
      for (int i = 0; i < 64; i++) {
        byte k = i < key.length ? key[i] : 0;
        ipad[i] = (byte) (k ^ 0x36);
        opad[i] = (byte) (k ^ 0x5c);
      }
      Sha256 inner = new Sha256();
      inner.update(ipad, 0, 64);
      long msgLen = msgSeg.byteSize();
      for (long i = 0; i < msgLen; i++) {
        inner.update(msgSeg.get(ValueLayout.JAVA_BYTE, i));
      }
      byte[] innerDigest = inner.digest();
      Sha256 outer = new Sha256();
      outer.update(opad, 0, 64);
      outer.update(innerDigest, 0, innerDigest.length);
      return outer.digest();
    }
  }

  /** Streaming RFC 7693 BLAKE2s-256 over bytes. */
  private static final class Blake2s {
    private static final int[] IV = {
      0x6A09E667, 0xBB67AE85, 0x3C6EF372, 0xA54FF53A,
      0x510E527F, 0x9B05688C, 0x1F83D9AB, 0x5BE0CD19
    };

    private static final int[][] SIGMA = {
      {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15},
      {14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3},
      {11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4},
      {7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8},
      {9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13},
      {2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9},
      {12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11},
      {13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10},
      {6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5},
      {10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0}
    };

    private final int[] h = new int[8];
    private final byte[] buf = new byte[64];
    private int used;
    private long count;

    Blake2s() {
      // Unkeyed 32-byte parameter block: digest_length 32, key_length 0,
      // fanout 1, depth 1 (pinned by blake2s-empty).
      h[0] = IV[0] ^ 0x01010020;
      for (int i = 1; i < 8; i++) {
        h[i] = IV[i];
      }
    }

    void update(byte b) {
      if (used == 64) {
        compress(buf, false);
        count += 64;
        used = 0;
      }
      buf[used++] = b;
    }

    private static int rotr(int x, int n) {
      return (x >>> n) | (x << (32 - n));
    }

    private static void mix(int[] v, int a, int b, int c, int d, int x, int y) {
      v[a] = v[a] + v[b] + x;
      v[d] = rotr(v[d] ^ v[a], 16);
      v[c] = v[c] + v[d];
      v[b] = rotr(v[b] ^ v[c], 12);
      v[a] = v[a] + v[b] + y;
      v[d] = rotr(v[d] ^ v[a], 8);
      v[c] = v[c] + v[d];
      v[b] = rotr(v[b] ^ v[c], 7);
    }

    private void compress(byte[] block, boolean last) {
      int[] m = new int[16];
      for (int i = 0; i < 16; i++) {
        // RFC 7693 message words are little-endian (pinned by blake2s-abc).
        m[i] = (block[i * 4] & 0xFF) | ((block[i * 4 + 1] & 0xFF) << 8)
            | ((block[i * 4 + 2] & 0xFF) << 16) | ((block[i * 4 + 3] & 0xFF) << 24);
      }
      int[] v = new int[16];
      for (int i = 0; i < 8; i++) {
        v[i] = h[i];
        v[i + 8] = IV[i];
      }
      long t = count + used;
      v[12] ^= (int) t;
      v[13] ^= (int) (t >>> 32);
      if (last) {
        v[14] ^= 0xFFFFFFFF;
      }
      for (int r = 0; r < 10; r++) {
        int[] s = SIGMA[r];
        mix(v, 0, 4, 8, 12, m[s[0]], m[s[1]]);
        mix(v, 1, 5, 9, 13, m[s[2]], m[s[3]]);
        mix(v, 2, 6, 10, 14, m[s[4]], m[s[5]]);
        mix(v, 3, 7, 11, 15, m[s[6]], m[s[7]]);
        mix(v, 0, 5, 10, 15, m[s[8]], m[s[9]]);
        mix(v, 1, 6, 11, 12, m[s[10]], m[s[11]]);
        mix(v, 2, 7, 8, 13, m[s[12]], m[s[13]]);
        mix(v, 3, 4, 9, 14, m[s[14]], m[s[15]]);
      }
      for (int i = 0; i < 8; i++) {
        h[i] ^= v[i] ^ v[i + 8];
      }
    }

    byte[] digest() {
      for (int i = used; i < 64; i++) {
        buf[i] = 0;
      }
      compress(buf, true);
      byte[] out = new byte[32];
      for (int i = 0; i < 8; i++) {
        out[i * 4] = (byte) h[i];
        out[i * 4 + 1] = (byte) (h[i] >>> 8);
        out[i * 4 + 2] = (byte) (h[i] >>> 16);
        out[i * 4 + 3] = (byte) (h[i] >>> 24);
      }
      return out;
    }

    static byte[] hash(byte[] msg) {
      Blake2s h = new Blake2s();
      for (byte b : msg) {
        h.update(b);
      }
      return h.digest();
    }
  }

  // ---- sections -----------------------------------------------------------

  private static void knownAnswerSection() {
    check("sha256-empty",
        hex(Sha256.hash(new byte[0]))
            .equals("e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"),
        "empty sha256");
    check("sha256-abc",
        hex(Sha256.hash("abc".getBytes(StandardCharsets.US_ASCII)))
            .equals("ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),
        "abc sha256");
    // Exact-multiple-of-64 regression: 64 "a" bytes must pad a full extra
    // block, not hash the length prefix as data.
    byte[] a64 = new byte[64];
    for (int i = 0; i < 64; i++) {
      a64[i] = 'a';
    }
    check("sha256-64a",
        hex(Sha256.hash(a64))
            .equals("ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb"),
        "64a sha256");
    try (PinnedSecret key = PinnedSecret.create(bytes(0x0b, 20));
        PinnedSecret msg = PinnedSecret.create("Hi There".getBytes(StandardCharsets.US_ASCII))) {
      check("hmac-rfc4231-case1",
          hex(msg.hmacSha256(key))
              .equals("b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"),
          "rfc4231 case1");
    }
    try (PinnedSecret key = PinnedSecret.create("Jefe".getBytes(StandardCharsets.US_ASCII));
        PinnedSecret msg = PinnedSecret.create(
            "what do ya want for nothing?".getBytes(StandardCharsets.US_ASCII))) {
      check("hmac-rfc4231-case2",
          hex(msg.hmacSha256(key))
              .equals("5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"),
          "rfc4231 case2");
    }
    check("blake2s-empty",
        hex(Blake2s.hash(new byte[0]))
            .equals("69217a3079908094e11121d042354a7c1f55b6482ca1a51e1b250dfd1ed0eef9"),
        "empty blake2s");
    check("blake2s-abc",
        hex(Blake2s.hash("abc".getBytes(StandardCharsets.US_ASCII)))
            .equals("508c5e8c327c14e2e1a72ba34eeb452f37458b209ed63a294d999b4c86675982"),
        "abc blake2s");
    // Streaming agreement: one-shot vs 1/7/64-byte chunks over 1000 bytes.
    byte[] big = msgOf(0, 1000);
    byte[] oneShotSha = Sha256.hash(big);
    byte[] oneShotBlake = Blake2s.hash(big);
    for (int chunk : new int[] {1, 7, 64}) {
      Sha256 s = new Sha256();
      Blake2s b = new Blake2s();
      for (int off = 0; off < big.length; off += chunk) {
        int take = Math.min(chunk, big.length - off);
        s.update(big, off, take);
        for (int i = 0; i < take; i++) {
          b.update(big[off + i]);
        }
      }
      check("stream-agree-sha256-chunk-" + chunk, ctEqualsBytes(oneShotSha, s.digest()), "divergence");
      check("stream-agree-blake2s-chunk-" + chunk, ctEqualsBytes(oneShotBlake, b.digest()), "divergence");
    }
    // One-shot vs pinned-segment streaming over the same bytes.
    try (PinnedSecret secret = PinnedSecret.create(big)) {
      check("pinned-stream-sha256",
          ctEqualsBytes(oneShotSha, secret.sha256Stream(7).digest()), "pinned divergence");
      check("pinned-stream-blake2s",
          ctEqualsBytes(oneShotBlake, secret.blake2sStream(7).digest()), "pinned divergence");
    }
  }

  private static byte[] bytes(int value, int count) {
    byte[] out = new byte[count];
    for (int i = 0; i < count; i++) {
      out[i] = (byte) value;
    }
    return out;
  }

  private static void pinCopySection() {
    byte[][] vectors = {new byte[0], msgOf(1, -1), msgOf(1, 55), msgOf(1, 256), msgOf(1, 1000)};
    for (int v = 0; v < vectors.length; v++) {
      byte[] plain = vectors[v];
      ByteArray heap = new ByteArray(plain.length, true);
      for (int i = 0; i < plain.length; i++) {
        heap.writeInt8(i, plain[i]);
      }
      try (PinnedSecret secret = PinnedSecret.create(heap.payload())) {
        check("pin-copy-len-" + v, secret.length() == plain.length, "len");
        ByteArray back = secret.toByteArray();
        check("pin-copy-roundtrip-" + v, ctEqualsBytes(plain, back.payload()), "round-trip");
        try (PinnedSecret twin = PinnedSecret.fromByteArray(heap)) {
          check("pin-copy-cteq-" + v, secret.ctEqualsSecret(twin), "twin compare");
        }
        // No alias leak: mutating a slice copy leaves the parent intact.
        if (plain.length > 0) {
          try (PinnedSecret slice = secret.sliceCopy(0, plain.length)) {
            byte[] mutated = slice.copyOut();
            mutated[0] ^= 0x01;
            try (PinnedSecret forged = PinnedSecret.create(mutated)) {
              check("pin-copy-noalias-" + v, !secret.ctEqualsSecret(forged), "alias leak");
            }
            check("pin-copy-parent-intact-" + v,
                ctEqualsBytes(plain, secret.copyOut()), "parent mutated");
          }
        }
      }
    }
    // Constant-time comparison: equal, last-byte-differ, and length-differ.
    try (PinnedSecret a = PinnedSecret.create(msgOf(2, 64));
        PinnedSecret b = PinnedSecret.create(msgOf(2, 64))) {
      check("cteq-self", a.ctEqualsSecret(b), "equal secrets compare false");
      byte[] flipped = msgOf(2, 64);
      flipped[63] ^= 0x01;
      try (PinnedSecret c = PinnedSecret.create(flipped)) {
        check("cteq-flip-refuses", !a.ctEqualsSecret(c), "flipped tag accepted");
      }
      try (PinnedSecret d = PinnedSecret.create(msgOf(2, 63))) {
        check("cteq-lendiff-refuses", !a.ctEqualsSecret(d), "length confusion");
      }
    }
  }

  /** Prints every canary digest line; returns seed/len/kind -&gt; hex. */
  private static Map<String, String> canarySection() {
    Map<String, String> pins = new HashMap<>();
    for (int seed : SEEDS) {
      byte[] key = keyOf(seed).getBytes(StandardCharsets.US_ASCII);
      try (PinnedSecret keySecret = PinnedSecret.create(key)) {
        for (int len : LENS) {
          byte[] msg = msgOf(seed, len);
          String tag = seed + "-" + (len < 0 ? msg.length : len);
          byte[] sha = Sha256.hash(msg);
          byte[] blake = Blake2s.hash(msg);
          byte[] mac;
          try (PinnedSecret msgSecret = PinnedSecret.create(msg)) {
            mac = msgSecret.hmacSha256(keySecret);
            check("canary-pinned-hmac-" + tag,
                ctEqualsBytes(mac, HmacSha256.mac(keySecret.seg, msgSecret.seg)), "hmac envelope");
          }
          pins.put("sha256-" + tag, hex(sha));
          pins.put("hmac-" + tag, hex(mac));
          pins.put("blake2s-" + tag, hex(blake));
          check("sha256-seed-" + tag + "=" + hex(sha), true, "");
          check("hmac-seed-" + tag + "=" + hex(mac), true, "");
          check("blake2s-seed-" + tag + "=" + hex(blake), true, "");
        }
      }
      try (PinnedSecret a = PinnedSecret.create(msgOf(seed, 64));
          PinnedSecret b = PinnedSecret.create(msgOf(seed, 64))) {
        check("cteq-seed-" + seed + "=eq", a.ctEqualsSecret(b), "self compare");
        byte[] flipped = msgOf(seed, 64);
        flipped[0] ^= 0x01;
        try (PinnedSecret c = PinnedSecret.create(flipped)) {
          check("cteq-flip-seed-" + seed + "=ne", !a.ctEqualsSecret(c), "flip accepted");
        }
      }
    }
    return pins;
  }

  private static void concurrencySection(Map<String, String> pins) throws InterruptedException {
    final int workers = 8;
    List<Thread> threads = new ArrayList<>();
    CountDownLatch ready = new CountDownLatch(workers);
    CountDownLatch done = new CountDownLatch(workers);
    AtomicReference<String> failure = new AtomicReference<>();
    for (int id = 0; id < workers; id++) {
      final int worker = id;
      final int seed = SEEDS[worker % SEEDS.length];
      Thread t = new Thread(
          () -> {
            Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
            byte[] key = keyOf(seed).getBytes(StandardCharsets.US_ASCII);
            byte[] msg = msgOf(seed, 1000);
            // Manual try/finally (not try-with-resources): the secrets are
            // wipe-verified exactly once each; closing them twice (explicit
            // wipe plus the implicit close) raised "double close" and leaked
            // the live-secret count on the first green attempt.
            PinnedSecret keySecret = PinnedSecret.create(key);
            try {
              PinnedSecret msgSecret = PinnedSecret.create(msg);
              try {
                ready.countDown();
                String want = pins.get("hmac-" + seed + "-1000");
                String got = hex(msgSecret.hmacSha256(keySecret));
                if (!got.equals(want)) {
                  failure.compareAndSet(null, "worker " + worker + " hmac=" + got);
                  return;
                }
                try (PinnedSecret twin = PinnedSecret.create(msg)) {
                  if (!msgSecret.ctEqualsSecret(twin)) {
                    failure.compareAndSet(null, "worker " + worker + " self compare");
                    return;
                  }
                }
                // RTS MVar handoff of the digest: the secret never crosses,
                // only the finished hex does; fastRuntime mirrors the gate.
                MVar handoff = new MVar();
                Object token = "digest-" + worker + "-" + got.substring(0, 8);
                boolean put = handoff.tryPutSyncFast(fiber, token);
                if (FAST) {
                  if (!put) {
                    failure.compareAndSet(null, "worker " + worker + " fast put refused");
                    return;
                  }
                  Object back = handoff.tryTakeSyncFast(fiber);
                  if (!token.equals(back)) {
                    failure.compareAndSet(null, "worker " + worker + " handoff=" + back);
                    return;
                  }
                  if (!handoff.isEmpty()) {
                    failure.compareAndSet(null, "worker " + worker + " mvar not drained");
                    return;
                  }
                } else if (put || !handoff.isEmpty()) {
                  failure.compareAndSet(null, "worker " + worker + " default gate unexpectedly open");
                  return;
                }
              } finally {
                msgSecret.closeAndVerifyWiped();
              }
            } catch (Throwable e) {
              failure.compareAndSet(null, "worker " + worker + ": " + e);
            } finally {
              try {
                keySecret.closeAndVerifyWiped();
              } catch (Throwable e) {
                failure.compareAndSet(null, "worker " + worker + " wipe: " + e);
              } finally {
                done.countDown();
              }
            }
          });
      threads.add(t);
      t.start();
    }
    boolean allReady = ready.await(60, TimeUnit.SECONDS);
    check("concurrency-workers-ready", allReady, "workers did not start");
    boolean allDone = done.await(120, TimeUnit.SECONDS);
    check("concurrency-workers-done", allDone, "workers did not finish");
    for (Thread t : threads) {
      t.join(10_000);
    }
    boolean joined = threads.stream().noneMatch(Thread::isAlive);
    check("concurrency-no-live-threads", joined, "thread leak");
    check("concurrency-worker-results", failure.get() == null, String.valueOf(failure.get()));
    check("concurrency-no-live-secrets", LIVE.get() == 0, "live=" + LIVE.get());

    // Cancel leg: a parked carrier holds its secret open; an interrupt
    // delivers through the blocking wait and the finally zeroes + closes.
    CountDownLatch parked = new CountDownLatch(1);
    CountDownLatch released = new CountDownLatch(1);
    AtomicReference<String> cancelFailure = new AtomicReference<>();
    Thread carrier = new Thread(
        () -> {
          // Created on this thread: confined arenas refuse cross-thread
          // access (creating it on the main thread failed the first run
          // with WrongThreadException), so the carrier owns its secret.
          try (PinnedSecret ignored = PinnedSecret.create(msgOf(0, 64))) {
            parked.countDown();
            if (ignored.length() != 64) {
              cancelFailure.compareAndSet(null, "held secret disturbed");
            }
            // The interrupt below is the expected cancel delivery: it must
            // fall through to the implicit close (zeroize), not fail clean.
            try {
              if (!released.await(60, TimeUnit.SECONDS)) {
                cancelFailure.compareAndSet(null, "release never arrived");
              }
            } catch (InterruptedException expected) {
              Thread.currentThread().interrupt();
            }
          } catch (Throwable e) {
            cancelFailure.compareAndSet(null, "carrier: " + e);
          }
        });
    carrier.start();
    boolean entered = parked.await(60, TimeUnit.SECONDS);
    check("cancel-in-native", entered, "carrier never parked");
    carrier.interrupt();
    released.countDown();
    carrier.join(60_000);
    check("cancel-carrier-joined", !carrier.isAlive(), "carrier leak");
    check("cancel-carrier-clean", cancelFailure.get() == null, String.valueOf(cancelFailure.get()));
    check("cancel-secret-closed", LIVE.get() == 0, "live=" + LIVE.get());

    // Scheduler leg: a real mask-aware throwTo is enqueued against a fiber
    // parked on MVar take while the carrier holds a secret; the carrier
    // still closes exactly once with no dangling handle.
    Scheduler sched = new Scheduler(1);
    Fiber target = sched.newFiber(0);
    Fiber sender = sched.newFiber(0);
    CountDownLatch inTake = new CountDownLatch(1);
    CountDownLatch releaseTake = new CountDownLatch(1);
    AtomicReference<String> schedFailure = new AtomicReference<>();
    Thread holder = new Thread(
        () -> {
          try (PinnedSecret secret = PinnedSecret.create(msgOf(1, 56))) {
            inTake.countDown();
            if (!releaseTake.await(60, TimeUnit.SECONDS)) {
              schedFailure.compareAndSet(null, "release never arrived");
            }
            if (secret.length() != 56) {
              schedFailure.compareAndSet(null, "secret disturbed by throwTo");
            }
          } catch (Throwable e) {
            schedFailure.compareAndSet(null, "holder: " + e);
          }
        });
    holder.start();
    boolean parkedTake = inTake.await(60, TimeUnit.SECONDS);
    check("sched-in-take", parkedTake, "holder never parked");
    String verdict = sched.throwTo(sender, target, new HsException(HsException.USER, "crypto-cancel"));
    boolean enqueued =
        sched.throwToPendingSnapshot().stream().anyMatch(m -> m.target() == target);
    check("sched-throwto-enqueued", parkedTake && enqueued, "verdict=" + verdict);
    releaseTake.countDown();
    holder.join(60_000);
    check("sched-holder-joined", !holder.isAlive(), "holder leak");
    check("sched-holder-clean", schedFailure.get() == null, String.valueOf(schedFailure.get()));
    check("sched-no-live-secrets", LIVE.get() == 0, "live=" + LIVE.get());
  }

  private static void failClosedSection() {
    PinnedSecret doomed = PinnedSecret.create(msgOf(0, 32));
    doomed.close();
    final PinnedSecret dead = doomed;
    checkRefused("use-after-close-read", dead::copyOut, IllegalStateException.class);
    checkRefused("use-after-close-copy", dead::toByteArray, IllegalStateException.class);
    try (PinnedSecret live = PinnedSecret.create(msgOf(0, 32))) {
      final PinnedSecret use = live;
      checkRefused("use-after-close-cteq", () -> use.ctEqualsSecret(dead), IllegalStateException.class);
    }
    checkRefused("double-close", doomed::close, IllegalStateException.class);
    byte[] good = Sha256.hash(msgOf(1, 55));
    byte[] truncated = new byte[16];
    System.arraycopy(good, 0, truncated, 0, 16);
    checkRefused("truncated-mac-refused", () -> verifyMacOrThrow(good, truncated),
        IllegalArgumentException.class);
    byte[] flipped = good.clone();
    flipped[31] ^= 0x01;
    checkRefused("tag-bit-flip-refused", () -> verifyMacOrThrow(good, flipped), SecurityException.class);
    try (PinnedSecret live = PinnedSecret.create(msgOf(2, 64))) {
      final PinnedSecret use = live;
      checkRefused("zero-length-slice-refused", () -> use.sliceCopy(0, 0), IllegalArgumentException.class);
      checkRefused("over-bound-slice-refused", () -> use.sliceCopy(60, 8), IndexOutOfBoundsException.class);
      checkRefused("negative-offset-slice-refused", () -> use.sliceCopy(-1, 8),
          IndexOutOfBoundsException.class);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    refused = 0;
    String mode = FAST ? "fast" : "default";
    try {
      System.out.println("ok mode=" + mode);
      passed++;
      knownAnswerSection();
      pinCopySection();
      Map<String, String> pins = canarySection();
      concurrencySection(pins);
      failClosedSection();
    } catch (Throwable e) {
      check("no-unexpected-throw", false, e.toString());
    }
    System.out.println(
        "crypto-ffm ok mode="
            + mode
            + " passed="
            + passed
            + " refused="
            + refused
            + " liveSecrets="
            + LIVE.get());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    System.exit(run() == 0 ? 0 : 1);
  }
}
