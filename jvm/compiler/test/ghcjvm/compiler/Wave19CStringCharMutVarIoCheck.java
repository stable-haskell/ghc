// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.CharPredTables;
import ghcjvm.rts.Con;
import ghcjvm.rts.CStringOps;
import ghcjvm.rts.DeviceErrno;
import ghcjvm.rts.DeviceWrite;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.PosixFdOps;
import ghcjvm.rts.Thunk;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 19-2 gate: fused {@code unpackCString#} family intrinsics, 256-entry
 * Latin-1 {@code Data.Char} predicate tables, contended
 * {@code MutVar.modify2}, and 64 KiB buffered-fd-1 stdout.
 *
 * <p>Sections (each prints {@code ok:} lines; any failure prints {@code
 * FAIL:} and the process exits 1):
 * <ol>
 *   <li>RTS {@link CStringOps} parity: ASCII, 2/3/4-byte UTF-8, modified
 *   UTF-8 {@code 0xC0 0x80} NUL, append tails, exact-{@code n} reads, foldr
 *   driver shape, every miss leg, and the exact guest-logical allocation
 *   charge.</li>
 *   <li>{@link CharPredTables} against the embedded pinned-GHC-9.14 oracle
 *   goldens (all 256 Latin-1 codepoints plus above-255 samples).</li>
 *   <li>{@code MutVar.modify2} install shape plus a contended
 *   install storm proving every call wins exactly once with fresh
 *   captures and no lost installs.</li>
 *   <li>{@code DeviceWrite} stdout coalescing: in-process contracts plus
 *   forked probes proving byte-exact output past 256 KiB, stdout/stderr
 *   flush ordering on one merged stream, exception-exit drain, and
 *   small-write throughput.</li>
 *   <li>Compiler emission: the wave19-cstring fixture lowers every
 *   supported call to the fused entry with the reference call as the
 *   miss target, and links.</li>
 * </ol>
 */
public final class Wave19CStringCharMutVarIoCheck {
  static int failures = 0;

  static void check(String label, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok: " + label);
    } else {
      failures++;
      System.out.println("FAIL: " + label + " :: " + detail);
    }
  }

  static final String[] ORACLE_LATIN1 = {
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "100000001",
      "100000001",
      "100000001",
      "100000001",
      "100000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "100000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "011101001",
      "011101001",
      "011101001",
      "011101001",
      "011101001",
      "011101001",
      "011101001",
      "011101001",
      "010101001",
      "010101001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000111101",
      "000111101",
      "000111101",
      "000111101",
      "000111101",
      "000111101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000011101",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000111011",
      "000111011",
      "000111011",
      "000111011",
      "000111011",
      "000111011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000011011",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000001",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "100000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000011000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000000000",
      "000001000",
      "000001000",
      "000000000",
      "000011010",
      "000000000",
      "000000000",
      "000000000",
      "000001000",
      "000011000",
      "000000000",
      "000001000",
      "000001000",
      "000001000",
      "000000000",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000000000",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011100",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000000000",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010",
      "000011010"
  };

  static final String[] ORACLE_SAMPLES = {
      "256:000011100",
      "887:000011010",
      "888:000000000",
      "901:000000000",
      "902:000011100",
      "903:000000000",
      "945:000011010",
      "953:000011010",
      "1024:000011100",
      "1025:000011100",
      "1040:000011100",
      "1071:000011100",
      "1072:000011010",
      "1103:000011010",
      "1104:000011010",
      "956:000011010",
      "376:000011100",
      "453:000011100",
      "4096:000011000",
      "5760:100000000",
      "8192:100000000",
      "8197:100000000",
      "8202:100000000",
      "8203:000000000",
      "8232:000000000",
      "8233:000000000",
      "8239:100000000",
      "8287:100000000",
      "8450:000011100",
      "8544:000001000",
      "8551:000001000",
      "8563:000001000",
      "8592:000000000",
      "9312:000001000",
      "9398:000000000",
      "9424:000000000",
      "688:000011000",
      "12288:100000000",
      "12353:000011000",
      "12449:000011000",
      "19968:000011000",
      "65281:000000000",
      "65296:000001000",
      "65345:000011010",
      "65350:000011010",
      "65361:000011010",
      "65382:000011000",
      "66352:000011000",
      "66560:000011100",
      "119808:000011100",
      "120782:000001000",
      "128512:000000000",
      "1114111:000000000",
      "55295:000000000",
      "57344:000000000",
      "178:000001000",
      "185:000001000",
      "188:000001000",
      "170:000011000",
      "186:000011000",
      "181:000011010",
      "223:000011010",
      "215:000000000",
      "247:000000000",
      "133:000000000",
      "8204:000000000",
      "65279:000000000",
      "173:000000000",
      "888:000000000",
      "889:000000000"
  };

  public static void main(String[] args) throws Exception {
    cstringParity();
    charPredTables();
    mutVarStress();
    deviceWrite();
    compilerEmission();
    DeviceWrite.flushStdout();
    if (failures != 0) {
      System.out.println("wave19-cstring-char-mutvar-io FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("wave19-cstring-char-mutvar-io green");
  }

  // ---------------------------------------------------------- RTS CString

  static final Info CONS =
      Info.constructor("Wave19:GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  static final Info CHAR =
      Info.constructor("Wave19:GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD});
  static final Info NILINFO =
      Info.constructor("Wave19:GHC.Internal.Types.[]", 1, new byte[0]);
  static final Object NIL = new Con.C0(NILINFO);

  static Fiber fiber(boolean checking) {
    return new Fiber(Abi.DEFAULT_FUEL, 64, checking);
  }

  static Fiber fiber(long fuel) {
    return new Fiber(fuel, 64, false);
  }

  /** Walk a bulk spine; bulk spines hold no thunks (fully evaluated). */
  static List<Long> spine(Object list, String label) {
    List<Long> out = new ArrayList<>();
    Object cur = list;
    int depth = 0;
    while (true) {
      if (cur == NIL) {
        return out;
      }
      if (!(cur instanceof Con.R2 cell)) {
        check(label + " spine holds only cons cells", false, "node=" + cur);
        return out;
      }
      Object head = cell.ref(0);
      if (!(head instanceof Con.W1 w)) {
        check(label + " spine holds no thunks", false, "head=" + head);
        return out;
      }
      out.add(w.word(0));
      cur = cell.ref(1);
      if (++depth > 100000) {
        check(label + " spine terminates", false, "depth=" + depth);
        return out;
      }
    }
  }

  static void cstringParity() {
    check("cstring chargeBytes are 24/16", CONS.chargeBytes == 24 && CHAR.chargeBytes == 16,
        "cons=" + CONS.chargeBytes + " char=" + CHAR.chargeBytes);

    // ASCII with an in-span NUL terminator and trailing garbage.
    {
      Fiber f = fiber(false);
      Addr a = Addr.staticBytes(new byte[] {'h', 'e', 'l', 'l', 'o', 0, 'X'});
      long before = f.allocCounter.get();
      Object r = CStringOps.tryUnpackCString(f, a, CONS, CHAR, NIL);
      check("unpack ascii terminates at NUL", spine(r, "ascii").equals(List.of(104L, 101L, 108L, 108L, 111L)),
          "got=" + spine(r, "ascii"));
      check("unpack ascii charges 5*40", before - f.allocCounter.get() == 5L * 40L,
          "delta=" + (before - f.allocCounter.get()));
      // CHARLIKE sharing: small boxes are the cached identity.
      Object cur = r;
      boolean shared = true;
      while (cur != NIL) {
        Con.R2 cell = (Con.R2) cur;
        long cp = ((Con.W1) cell.ref(0)).word(0);
        if (cell.ref(0) != Con.boxChar(CHAR, cp)) {
          shared = false;
        }
        cur = cell.ref(1);
      }
      check("unpack ascii uses the CHARLIKE cache", shared, "fresh boxes observed");
    }

    // Empty and virtual-NUL termination.
    {
      Fiber f = fiber(false);
      Object r0 = CStringOps.tryUnpackCString(f, Addr.staticBytes(new byte[] {0}), CONS, CHAR, NIL);
      check("unpack empty answers nil", r0 == NIL, "got=" + r0);
      Object r1 = CStringOps.tryUnpackCString(f, Addr.staticBytes(new byte[] {'a', 'b'}), CONS, CHAR, NIL);
      check("unpack ends at the virtual NUL", spine(r1, "virtual").equals(List.of(97L, 98L)),
          "got=" + spine(r1, "virtual"));
    }

    // Shifted STATIC token (the plusAddr(1) shape disappears, no allocation).
    {
      Fiber f = fiber(false);
      Addr a = Addr.staticBytes(new byte[] {'x', 'x', 'h', 'i', 0});
      Object r = CStringOps.tryUnpackCString(f, a.plus(2), CONS, CHAR, NIL);
      check("unpack shifted token reads the suffix", spine(r, "shifted").equals(List.of(104L, 105L)),
          "got=" + spine(r, "shifted"));
    }

    // Modified UTF-8: 2/3/4-byte forms plus the C0 80 NUL element.
    {
      Fiber f = fiber(false);
      long before = f.allocCounter.get();
      byte[] payload = new byte[] {
        0x41, (byte) 0xC3, (byte) 0xA9, (byte) 0xE2, (byte) 0x82, (byte) 0xAC,
        (byte) 0xF0, (byte) 0x90, (byte) 0x8D, (byte) 0x88, 0x00};
      Object r = CStringOps.tryUnpackCStringUtf8(f, Addr.staticBytes(payload), CONS, CHAR, NIL);
      check("unpackUtf8 decodes 1/2/3/4-byte forms",
          spine(r, "utf8").equals(List.of(0x41L, 0xE9L, 0x20ACL, 0x10348L)),
          "got=" + spine(r, "utf8"));
      check("unpackUtf8 charges 4*40", before - f.allocCounter.get() == 4L * 40L,
          "delta=" + (before - f.allocCounter.get()));
    }
    {
      Fiber f = fiber(false);
      long before = f.allocCounter.get();
      byte[] payload = new byte[] {0x41, (byte) 0xC0, (byte) 0x80, 0x42, 0x00};
      Object r = CStringOps.tryUnpackCStringUtf8(f, Addr.staticBytes(payload), CONS, CHAR, NIL);
      check("unpackUtf8 keeps the C0 80 NUL element",
          spine(r, "mutf8").equals(List.of(0x41L, 0L, 0x42L)), "got=" + spine(r, "mutf8"));
      check("unpackUtf8 charges 3*40", before - f.allocCounter.get() == 3L * 40L,
          "delta=" + (before - f.allocCounter.get()));
    }

    // Append passes the tail through untouched.
    {
      Fiber f = fiber(false);
      Object rest = new Con.R2(CONS, Con.boxChar(CHAR, 'X'), NIL);
      Object r = CStringOps.tryUnpackAppendCString(f, Addr.staticBytes(new byte[] {'a', 0}), rest, CONS, CHAR);
      Object cur = r;
      boolean ok = cur instanceof Con.R2 c1
          && ((Con.W1) c1.ref(0)).word(0) == 97L
          && c1.ref(1) == rest;
      check("unpackAppendCString prepends onto the tail by identity", ok, "got=" + r);
      Object ru = CStringOps.tryUnpackAppendCStringUtf8(
          f, Addr.staticBytes(new byte[] {(byte) 0xC3, (byte) 0xA9, 0}), rest, CONS, CHAR);
      boolean oku = ru instanceof Con.R2 c2
          && ((Con.W1) c2.ref(0)).word(0) == 0xE9L
          && c2.ref(1) == rest;
      check("unpackAppendCStringUtf8 prepends onto the tail by identity", oku, "got=" + ru);
    }

    // Exact-n reads: NUL bytes are elements, negatives answer nil.
    {
      Fiber f = fiber(false);
      Object r = CStringOps.tryUnpackNBytes(
          f, Addr.staticBytes(new byte[] {0x41, 0x00, 0x42}), 3L, CONS, CHAR, NIL);
      check("unpackNBytes reads NUL as an element",
          spine(r, "nbytes").equals(List.of(0x41L, 0L, 0x42L)), "got=" + spine(r, "nbytes"));
      check("unpackNBytes zero answers nil",
          CStringOps.tryUnpackNBytes(f, Addr.staticBytes(new byte[] {0x41}), 0L, CONS, CHAR, NIL) == NIL, "not nil");
      check("unpackNBytes negative answers nil",
          CStringOps.tryUnpackNBytes(f, Addr.staticBytes(new byte[] {0x41}), -3L, CONS, CHAR, NIL) == NIL,
          "not nil");
      Object rv = CStringOps.tryUnpackNBytes(
          f, Addr.staticBytes(new byte[] {0x41, 0x42}), 3L, CONS, CHAR, NIL);
      check("unpackNBytes consumes the virtual NUL as an element",
          spine(rv, "nbytes-v").equals(List.of(0x41L, 0x42L, 0L)), "got=" + spine(rv, "nbytes-v"));
      check("unpackNBytes past the virtual NUL misses",
          CStringOps.tryUnpackNBytes(f, Addr.staticBytes(new byte[] {0x41, 0x42}), 4L, CONS, CHAR, NIL)
              == CStringOps.UNPACK_MISS,
          "no miss");
      check("unpackNBytes over 4096 misses",
          CStringOps.tryUnpackNBytes(f, Addr.staticBytes(new byte[] {0x41}), 5000L, CONS, CHAR, NIL)
              == CStringOps.UNPACK_MISS,
          "no miss");
    }

    // Foldr driver: right-nested application spine over an int index.
    {
      Fiber f = fiber(false);
      Object z = new Con.R2(CONS, Con.boxChar(CHAR, 'Z'), NIL);
      Object fn = new Object();
      long before = f.allocCounter.get();
      Object r = CStringOps.tryFoldrCString(f, Addr.staticBytes(new byte[] {'a', 'b', 0}), fn, z, CHAR);
      boolean ok = r instanceof Thunk t0
          && t0.refs().length == 3
          && t0.refs()[0] == fn
          && ((Con.W1) t0.refs()[1]).word(0) == 97L
          && t0.refs()[2] instanceof Thunk t1
          && t1.refs().length == 3
          && t1.refs()[0] == fn
          && ((Con.W1) t1.refs()[1]).word(0) == 98L
          && t1.refs()[2] == z;
      check("foldr driver builds the right-nested spine without Addr steps", ok, "got=" + r);
      check("foldr driver charges 2*16 (boxes only; thunks are uncharged)", before - f.allocCounter.get() == 2L * 16L,
          "delta=" + (before - f.allocCounter.get()));
      check("foldr driver debits 2 fuel", f.fuel == Abi.DEFAULT_FUEL - 2, "fuel=" + f.fuel);
      Object ru = CStringOps.tryFoldrCStringUtf8(
          fiber(false), Addr.staticBytes(new byte[] {(byte) 0xC3, (byte) 0xA9, 0}), fn, z, CHAR);
      boolean oku = ru instanceof Thunk u0
          && ((Con.W1) u0.refs()[1]).word(0) == 0xE9L
          && u0.refs()[2] == z;
      check("foldrUtf8 driver decodes one step", oku, "got=" + ru);
      check("foldr on a pure Addr misses",
          CStringOps.tryFoldrCString(fiber(false), Addr.pure(7L), fn, z, CHAR) == CStringOps.UNPACK_MISS,
          "no miss");
    }

    // Every miss leg returns the sentinel (never throws, never partial).
    {
      check("unpack on a pure Addr misses",
          CStringOps.tryUnpackCString(fiber(false), Addr.pure(7L), CONS, CHAR, NIL) == CStringOps.UNPACK_MISS,
          "no miss");
      check("unpack on a checking fiber misses",
          CStringOps.tryUnpackCString(fiber(true), Addr.staticBytes(new byte[] {'a', 0}), CONS, CHAR, NIL)
              == CStringOps.UNPACK_MISS,
          "no miss");
      byte[] huge = new byte[5000];
      huge[4999] = 0;
      check("unpack over 4096 bytes misses",
          CStringOps.tryUnpackCString(fiber(false), Addr.staticBytes(huge), CONS, CHAR, NIL)
              == CStringOps.UNPACK_MISS,
          "no miss");
      check("unpackUtf8 with a truncated tail misses",
          CStringOps.tryUnpackCStringUtf8(fiber(false), Addr.staticBytes(new byte[] {(byte) 0xC3}), CONS, CHAR, NIL)
              == CStringOps.UNPACK_MISS,
          "no miss");
      check("unpackUtf8 with a truncated 4-byte tail misses",
          CStringOps.tryUnpackCStringUtf8(
                  fiber(false), Addr.staticBytes(new byte[] {(byte) 0xF0, (byte) 0x90, 0}), CONS, CHAR, NIL)
              == CStringOps.UNPACK_MISS,
          "no miss");
      Fiber low = fiber(5L);
      check("unpack with low fuel misses without debiting",
          CStringOps.tryUnpackCString(low, Addr.staticBytes(new byte[] {'a', 'b', 'c', 'd', 'e', 'f', 0}), CONS, CHAR,
                  NIL)
                  == CStringOps.UNPACK_MISS
              && low.fuel == 5L,
          "fuel=" + low.fuel);
      Addr a = Addr.staticBytes(new byte[] {'a', 0});
      check("unpack past the payload misses",
          CStringOps.tryUnpackCString(fiber(false), a.plus(10), CONS, CHAR, NIL) == CStringOps.UNPACK_MISS,
          "no miss");
    }
  }

  // ---------------------------------------------------------- Char predicates

  static boolean[] predRow(int cp) {
    return new boolean[] {
      CharPredTables.isSpace(cp),
      CharPredTables.isDigit(cp),
      CharPredTables.isOctDigit(cp),
      CharPredTables.isHexDigit(cp),
      CharPredTables.isAlpha(cp),
      CharPredTables.isAlphaNum(cp),
      CharPredTables.isUpper(cp),
      CharPredTables.isLower(cp),
      CharPredTables.isAscii(cp)};
  }

  static void charPredTables() {
    for (int cp = 0; cp < 256; cp++) {
      String want = ORACLE_LATIN1[cp];
      boolean[] got = predRow(cp);
      for (int j = 0; j < 9; j++) {
        if ((want.charAt(j) == '1') != got[j]) {
          check("charpred latin-1 parity", false,
              "cp=" + cp + " pred=" + j + " want=" + want.charAt(j) + " got=" + got[j]);
          return;
        }
      }
    }
    check("charpred all 256 latin-1 codepoints match the GHC oracle", true, "");
    for (String sample : ORACLE_SAMPLES) {
      int colon = sample.indexOf(':');
      int cp = Integer.parseInt(sample.substring(0, colon));
      String want = sample.substring(colon + 1);
      boolean[] got = predRow(cp);
      for (int j = 0; j < 9; j++) {
        if ((want.charAt(j) == '1') != got[j]) {
          check("charpred sample parity", false,
              "cp=" + cp + " pred=" + j + " want=" + want.charAt(j) + " got=" + got[j]);
          return;
        }
      }
    }
    check("charpred " + ORACLE_SAMPLES.length + " above-255 samples match the GHC oracle", true, "");
    boolean neg = true;
    for (int cp : new int[] {-1, -256, Integer.MIN_VALUE}) {
      for (boolean b : predRow(cp)) {
        neg &= !b;
      }
    }
    check("charpred negative inputs answer false", neg, "true observed");
    check("charpred spot checks",
        CharPredTables.isSpace(0x85) == false
            && CharPredTables.isSpace(0xA0)
            && CharPredTables.isUpper(0xD7) == false
            && CharPredTables.isLower(0xB5)
            && CharPredTables.isAlpha(0xAA)
            && CharPredTables.isAlpha(0xB2) == false
            && CharPredTables.isAlphaNum(0xB2)
            && CharPredTables.isAscii(127)
            && CharPredTables.isAscii(128) == false,
        "spot mismatch");
  }

  // ---------------------------------------------------------- MutVar storm

  static void mutVarStress() {
    // Sequential install shape (cross-package view: kinds, arities, refs).
    Con ten = new Con.W1(Info.constructor("Wave19:I#", 1, new byte[] {Abi.REP_WORD}), 10L);
    MutVar mv = new MutVar(ten);
    Object fn = new Object();
    Object[] res = MutVar.modify2(mv, fn);
    check("modify2 returns a fresh 2-slot pair", res != null && res.length == 2, "res=" + res);
    check("modify2 returns the raw old by identity", res[0] == ten, "old=" + res[0]);
    boolean zShape = res[1] instanceof Thunk z
        && z.info.kind == Abi.THUNK
        && z.info.refArgs == 2
        && z.refs().length == 2
        && z.refs()[0] == fn
        && z.refs()[1] == ten
        && z.stateAcquire() == Thunk.UNEVALUATED;
    check("modify2 z captures [function, old] unevaluated", zShape, "z=" + res[1]);
    Object installed = mv.read();
    boolean yShape = installed instanceof Thunk y
        && y.info.kind == Abi.THUNK
        && y.info.refArgs == 1
        && y.refs().length == 1
        && y.refs()[0] == res[1]
        && y.stateAcquire() == Thunk.UNEVALUATED;
    check("modify2 installs a selector over the same z", yShape, "installed=" + installed);

    // Contended storm: every call wins exactly once, captures stay fresh,
    // the final cell is one of the installed selectors (no lost installs).
    int threads = 8;
    int perThread = 2000;
    MutVar shared = new MutVar(ten);
    Set<Object> allZ = Collections.newSetFromMap(new IdentityHashMap<>());
    AtomicReference<Throwable> error = new AtomicReference<>();
    CountDownLatch start = new CountDownLatch(1);
    ExecutorService pool = Executors.newFixedThreadPool(threads);
    for (int t = 0; t < threads; t++) {
      pool.submit(() -> {
        try {
          start.await();
          Set<Object> mine = Collections.newSetFromMap(new IdentityHashMap<>());
          for (int i = 0; i < perThread; i++) {
            Object[] r = MutVar.modify2(shared, fn);
            if (r == null || r.length != 2 || !(r[1] instanceof Thunk)) {
              throw new IllegalStateException("bad modify2 result: " + r);
            }
            mine.add(r[1]);
          }
          synchronized (allZ) {
            allZ.addAll(mine);
          }
        } catch (Throwable th) {
          error.compareAndSet(null, th);
        }
        return null;
      });
    }
    start.countDown();
    pool.shutdown();
    boolean done = false;
    try {
      done = pool.awaitTermination(120, TimeUnit.SECONDS);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check("modify2 storm terminates", done && error.get() == null,
        "done=" + done + " error=" + error.get());
    synchronized (allZ) {
      check("modify2 storm installs fresh captures per call", allZ.size() == threads * perThread,
          "distinct=" + allZ.size());
    }
    Object fin = shared.read();
    boolean finShape = fin instanceof Thunk yf
        && yf.refs().length == 1
        && allZ.contains(yf.refs()[0]);
    check("modify2 final cell is an installed selector (no lost update)", finShape, "final=" + fin);

    // Best-effort per-call allocation bound (uncontended; skips when the
    // platform does not expose thread allocation counters).
    try {
      com.sun.management.ThreadMXBean mx =
          (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();
      if (mx.isThreadAllocatedMemorySupported() && mx.isThreadAllocatedMemoryEnabled()) {
        MutVar probe = new MutVar(ten);
        int n = 5000;
        long b0 = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
        for (int i = 0; i < n; i++) {
          MutVar.modify2(probe, fn);
        }
        long b1 = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
        long perCall = (b1 - b0) / n;
        System.out.println("info: modify2 bytes/call=" + perCall);
        check("modify2 allocates O(1) per uncontended call", perCall < 2048, "bytes/call=" + perCall);
      } else {
        System.out.println("info: thread allocated memory unsupported; alloc probe skipped");
      }
    } catch (Throwable t) {
      System.out.println("info: alloc probe unavailable: " + t);
    }
  }

  // ---------------------------------------------------------- DeviceWrite

  /** Forked probe: exercises the real fd-1 path with a captured stdout. */
  public static final class StdoutProbe {
    public static void main(String[] args) throws Exception {
      // Select the native profile exactly like Main startup does, so the
      // raw-fd path (libc write) is bound. The entry is package-private;
      // reflection stays inside the unnamed module (classpath code).
      java.lang.reflect.Method select =
          PosixFdOps.class.getDeclaredMethod("selectNativeProfile");
      select.setAccessible(true);
      select.invoke(null);
      String verb = args[0];
      ghcjvm.rts.NativeSegment seg = new ghcjvm.rts.NativeSegment(128L);
      try {
        Addr base = seg.addr(0L);
        switch (verb) {
          case "bulk" -> {
            // 3000 x 100B patterned writes (300000 bytes total) through
            // the raw-fd path (unbuffered would be one syscall each).
            for (int i = 0; i < 3000; i++) {
              byte[] chunk = pattern(i, 100);
              fill(base, chunk);
              long w = PosixFdOps.write(1L, base, chunk.length);
              if (w != chunk.length) {
                throw new IllegalStateException("short write: " + w);
              }
            }
          }
          case "interleave" -> {
            // Alternating stdout/stderr markers on purpose: every stderr
            // write must flush the coalesced stdout prefix first.
            for (int i = 0; i < 1000; i++) {
              byte[] s = String.format("S%04d\n", i).getBytes(StandardCharsets.UTF_8);
              fill(base, s);
              long w = PosixFdOps.write(1L, base, s.length);
              if (w != s.length) {
                throw new IllegalStateException("short stdout write: " + w);
              }
              byte[] e = String.format("E%04d\n", i).getBytes(StandardCharsets.UTF_8);
              long w2 = DeviceWrite.write(2L, Addr.staticBytes(e), e.length);
              if (w2 != e.length) {
                throw new IllegalStateException("short stderr write: " + w2);
              }
            }
          }
          case "exitexit" -> {
            for (int i = 0; i < 500; i++) {
              byte[] chunk = pattern(i, 100);
              fill(base, chunk);
              long w = PosixFdOps.write(1L, base, chunk.length);
              if (w != chunk.length) {
                throw new IllegalStateException("short write: " + w);
              }
            }
            throw new RuntimeException("boom-after-50000");
          }
          case "speed" -> {
            // One fixed chunk outside the timed regions (patterns would
            // dominate both phases equally); 400000 x 100B = 40MB per
            // phase. The gate counts channel writes (deterministic);
            // timings ride along as information only.
            int iters = 400000;
            byte[] chunk = pattern(7, 100);
            Addr one = Addr.staticBytes(chunk);
            DeviceWrite.resetStdoutForTests();
            DeviceWrite.setStdoutBufferForTests(true);
            long t0 = System.nanoTime();
            for (int i = 0; i < iters; i++) {
              DeviceWrite.write(1L, one, chunk.length);
            }
            DeviceWrite.flushStdout();
            long t1 = System.nanoTime();
            long bufferedWrites = DeviceWrite.directWriteCountForTests();
            DeviceWrite.resetStdoutForTests();
            DeviceWrite.setStdoutBufferForTests(false);
            long t2 = System.nanoTime();
            for (int i = 0; i < iters; i++) {
              DeviceWrite.write(1L, one, chunk.length);
            }
            long t3 = System.nanoTime();
            long directWrites = DeviceWrite.directWriteCountForTests();
            System.err.println("bufferedWrites=" + bufferedWrites + " directWrites=" + directWrites
                + " bufferedMs=" + ((t1 - t0) / 1000000) + " directMs=" + ((t3 - t2) / 1000000));
          }
          default -> throw new IllegalArgumentException("verb: " + verb);
        }
      } finally {
        seg.close();
      }
    }

    static void fill(Addr base, byte[] bytes) {
      for (int i = 0; i < bytes.length; i++) {
        base.writeInt8Off(i, bytes[i]);
      }
    }

    static byte[] pattern(int i, int size) {
      byte[] chunk = new byte[size];
      byte[] head = String.format("W19:%06d:", i).getBytes(StandardCharsets.UTF_8);
      System.arraycopy(head, 0, chunk, 0, head.length);
      for (int j = head.length; j < size; j++) {
        chunk[j] = (byte) ('a' + ((i + j) % 26));
      }
      return chunk;
    }
  }

  static String javaBin() {
    return System.getProperty("java.home") + "/bin/java";
  }

  static String testClasspath() {
    return System.getProperty("java.class.path");
  }

  static final class ProcResult {
    int exit;
    byte[] out;
    byte[] err;
  }

  static ProcResult runProbe(List<String> verbArgs, boolean mergeErr, Path outFile) throws Exception {
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin());
    cmd.add("--enable-native-access=ALL-UNNAMED");
    cmd.add("-cp");
    cmd.add(testClasspath());
    cmd.add(StdoutProbe.class.getName());
    cmd.addAll(verbArgs);
    ProcessBuilder pb = new ProcessBuilder(cmd);
    if (outFile != null) {
      // Throughput verb: stdout to a file (no pipe dynamics), stderr
      // captured for the timing report.
      pb.redirectOutput(outFile.toFile());
    } else if (mergeErr) {
      pb.redirectErrorStream(true);
    }
    Process p = pb.start();
    byte[] out;
    byte[] err;
    if (outFile != null) {
      try (InputStream ein = p.getErrorStream()) {
        err = ein.readAllBytes();
      }
      int exit = p.waitFor();
      ProcResult r = new ProcResult();
      r.exit = exit;
      r.out = new byte[0];
      r.err = err;
      return r;
    }
    if (mergeErr) {
      try (InputStream in = p.getInputStream()) {
        out = in.readAllBytes();
      }
      err = new byte[0];
    } else {
      try (InputStream in = p.getInputStream()) {
        out = in.readAllBytes();
      }
      try (InputStream ein = p.getErrorStream()) {
        err = ein.readAllBytes();
      }
    }
    int exit = p.waitFor();
    ProcResult r = new ProcResult();
    r.exit = exit;
    r.out = out;
    r.err = err;
    return r;
  }

  static void deviceWrite() throws Exception {
    // In-process contracts (buffering forced only inside this window).
    // EBADF is pinned by a real refusal (DeviceErrno.set is package-only).
    DeviceWrite.resetStdoutForTests();
    check("devicewrite bad fd refuses",
        DeviceWrite.write(99L, Addr.staticBytes(new byte[0]), 1L) == -1L
            && DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());
    try {
      DeviceWrite.write(1L, Addr.pure(7L), 0L);
      check("devicewrite pure Addr still throws", false, "no throw");
    } catch (IllegalStateException e) {
      check("devicewrite pure Addr still throws", true, "");
    }
    DeviceWrite.write(99L, Addr.staticBytes(new byte[0]), 1L);
    DeviceWrite.setStdoutBufferForTests(true);
    try {
      check("devicewrite forced buffering engages", DeviceWrite.isBufferingStdoutForTests(), "off");
      check("devicewrite zero write returns 0 with errno preserved",
          DeviceWrite.write(1L, Addr.staticBytes(new byte[] {'x'}), 0L) == 0L
              && DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      byte[] small = new byte[] {'a', 'b', 'c'};
      check("devicewrite small write is accepted",
          DeviceWrite.write(1L, Addr.staticBytes(small), small.length) == 3L
              && DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      DeviceWrite.flushStdout();
    } finally {
      DeviceWrite.setStdoutBufferForTests(false);
      DeviceWrite.resetStdoutForTests();
    }

    // Forked bulk: 300000 bytes byte-exact past the 64 KiB buffer.
    {
      ProcResult r = runProbe(List.of("bulk"), false, null);
      byte[] want = new byte[300000];
      for (int i = 0; i < 3000; i++) {
        System.arraycopy(StdoutProbe.pattern(i, 100), 0, want, i * 100, 100);
      }
      check("devicewrite 300KB stdout is byte-exact",
          r.exit == 0 && java.util.Arrays.equals(r.out, want),
          "exit=" + r.exit + " bytes=" + r.out.length);
    }

    // Forked interleave on one merged stream: every stdout marker must
    // precede its stderr marker (flush-before-stderr).
    {
      ProcResult r = runProbe(List.of("interleave"), true, null);
      StringBuilder sb = new StringBuilder();
      for (int i = 0; i < 1000; i++) {
        sb.append(String.format("S%04d\n", i));
        sb.append(String.format("E%04d\n", i));
      }
      byte[] want = sb.toString().getBytes(StandardCharsets.UTF_8);
      check("devicewrite merged stdout/stderr keeps flush order",
          r.exit == 0 && java.util.Arrays.equals(r.out, want),
          "exit=" + r.exit + " bytes=" + r.out.length);
    }

    // Forked exception exit: buffered bytes still drain via the exit hook.
    {
      ProcResult r = runProbe(List.of("exitexit"), false, null);
      byte[] want = new byte[50000];
      for (int i = 0; i < 500; i++) {
        System.arraycopy(StdoutProbe.pattern(i, 100), 0, want, i * 100, 100);
      }
      check("devicewrite exception exit still drains stdout",
          r.exit != 0 && java.util.Arrays.equals(r.out, want),
          "exit=" + r.exit + " bytes=" + r.out.length);
    }

    // Forked throughput: coalesced small writes beat per-chunk syscalls.
    {
      Path tmp = Files.createTempFile("wave19-speed-", ".out");
      try {
        ProcResult r = runProbe(List.of("speed"), false, tmp);
        long size = Files.size(tmp);
        String err = new String(r.err == null ? new byte[0] : r.err, StandardCharsets.UTF_8);
        long bufferedWrites = -1;
        long directWrites = -1;
        java.util.regex.Matcher bw =
            java.util.regex.Pattern.compile("bufferedWrites=(\\d+)").matcher(err);
        java.util.regex.Matcher dw =
            java.util.regex.Pattern.compile("directWrites=(\\d+)").matcher(err);
        if (bw.find()) {
          bufferedWrites = Long.parseLong(bw.group(1));
        }
        if (dw.find()) {
          directWrites = Long.parseLong(dw.group(1));
        }
        System.out.println("info: speed " + err.trim().replaceAll("\\s+", " ") + " bytes=" + size);
        // Deterministic: 40MB in 100B calls coalesces to ~625 channel
        // writes; unbuffered issues one per call. The 100x bar leaves two
        // orders of magnitude of headroom either way.
        check("devicewrite small writes coalesce into bulk channel writes",
            r.exit == 0 && size == 2L * 400000L * 100L && bufferedWrites >= 0 && directWrites == 400000L
                && bufferedWrites * 100 < directWrites,
            "exit=" + r.exit + " bufferedWrites=" + bufferedWrites + " directWrites=" + directWrites
                + " bytes=" + size);
      } finally {
        Files.deleteIfExists(tmp);
      }
    }
    DeviceWrite.resetStdoutForTests();
  }

  // ---------------------------------------------------------- compiler hook

  static Path fixture(String name) {
    Path p = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/wave19-cstring/" + name);
    if (!Files.exists(p)) {
      p = Path.of("/private/tmp/wt-w19-2/jvm/compiler/test/ghcjvm/compiler/fixtures/wave19-cstring/" + name);
    }
    return p;
  }

  static Path bootDocsDir() {
    String prop = System.getProperty("ghcjvm.bootDocsDir");
    if (prop != null && Files.isDirectory(Path.of(prop))) {
      return Path.of(prop);
    }
    String env = System.getenv("GHC_JVM_BOOT_DOCS");
    if (env != null && Files.isDirectory(Path.of(env))) {
      return Path.of(env);
    }
    Path rel = Path.of(".build/boot-archive/docs");
    if (Files.isDirectory(rel)) {
      return rel;
    }
    Path abs = Path.of("/private/tmp/wt-w19-2/.build/boot-archive/docs");
    if (Files.isDirectory(abs)) {
      return abs;
    }
    return null;
  }

  static Map<String, byte[]> readJar(Path jar) throws Exception {
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        java.util.jar.JarEntry e = en.nextElement();
        if (!e.isDirectory()) {
          try (InputStream in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return jarFiles;
  }

  static void compilerEmission() throws Exception {
    Path docsDir = bootDocsDir();
    check("cstring hook boot docs resolve", docsDir != null,
        "no .build/boot-archive/docs (property ghcjvm.bootDocsDir, GHC_JVM_BOOT_DOCS, or repo .build)");
    if (docsDir == null) {
      return;
    }
    Path dir = Files.createTempDirectory("wave19-cstring-");
    Path jstg = dir.resolve("Wave19CString.jstg.json");
    Files.copy(fixture("Wave19CString.jstg.json"), jstg);
    // Production-faithful: the fixture compiles against the real pinned
    // boot program (real callee arities/reps), exactly like user modules.
    Path jar = dir.resolve("out.jar");
    int rc = Main.run(new String[] {
      "--jar", jar.toString(), "--boot-docs", docsDir.toString(), jstg.toString()});
    check("cstring hook fixture compiles against the boot program", rc == 0, "rc=" + rc);
    if (rc != 0) {
      return;
    }
    Map<String, byte[]> jarFiles = readJar(jar);
    // Link against the real boot archive so the fallback targets resolve.
    Path bootJar = docsDir.getParent().resolve("boot-archive.jar");
    if (Files.exists(bootJar)) {
      jarFiles.putAll(readJar(bootJar));
    }
    byte[] code = jarFiles.get("hs/main/Wave19CString.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    String unpackDesc =
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Ljava/lang/Object;)Ljava/lang/Object;";
    check("cstring hook lowers unpackCString# to the fused entry",
        blob.contains("ghcjvm/rts/CStringOps") && blob.contains("tryUnpackCString") && blob.contains(unpackDesc),
        "missing fused unpack target");
    check("cstring hook lowers unpackCStringUtf8#",
        blob.contains("tryUnpackCStringUtf8"), "missing utf8 unpack target");
    check("cstring hook lowers unpackAppendCString#",
        blob.contains("tryUnpackAppendCString"), "missing append target");
    check("cstring hook lowers unpackNBytes#",
        blob.contains("tryUnpackNBytes"), "missing nbytes target");
    check("cstring hook lowers unpackFoldrCString#",
        blob.contains("tryFoldrCString"), "missing foldr target");
    check("charpred hook lowers isSpace/isDigit to the tables",
        blob.contains("ghcjvm/rts/CharPredTables")
            && blob.contains("isSpace")
            && blob.contains("isDigit")
            && blob.contains("(I)Z"),
        "missing table target");
    Object e1 = new Linker(jarFiles).link("Wave19CString", "entryUnpack", 1, List.of("addr"), List.of("lifted"));
    check("cstring hook output links (unpack)", e1 != null, "entry is null");
    Object e2 = new Linker(jarFiles).link("Wave19CString", "entryFoldr", 3,
        List.of("addr", "lifted", "lifted"), List.of("lifted"));
    check("cstring hook output links (foldr)", e2 != null, "entry is null");
    Object e3 = new Linker(jarFiles).link("Wave19CString", "entryIsSpace", 1, List.of("lifted"), List.of("lifted"));
    check("charpred hook output links (isSpace)", e3 != null, "entry is null");
  }
}
