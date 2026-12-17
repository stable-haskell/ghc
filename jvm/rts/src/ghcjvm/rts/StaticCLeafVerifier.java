// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Static binary verifier granting {@code Linker.Option.critical(false)} leaf
 * downcalls without {@code captureCallState("errno")} (ADR 0005 amendment, W16-1).
 *
 * <p>A {@code critical(false)} downcall runs without a JVM safepoint
 * transition, so the target must be a bounded straight-line leaf: it must
 * never block, loop unboundedly, invoke an upcall, trap to the kernel, or
 * touch {@code errno}. Arbitrary user C functions cannot receive {@code
 * critical(false)} blindly (HotSpot would starve GC safepoints on an
 * unbounded loop or crash on an upcall, and the handle could not combine
 * with {@code captureCallState("errno")}).
 *
 * <p>The sound mechanical rule: a Mach-O 64 ({@code arm64}/{@code x86_64})
 * or ELF 64 ({@code aarch64}/{@code x86_64}) companion binary is parsed and
 * the resolved C symbol's machine code is scanned. {@code critical(false)}
 * (with {@code CAPTURE_ERRNO} omitted and {@code checkPostCall} elided) is
 * granted <strong>only</strong> when every gate below passes; any doubt
 * falls back cleanly to {@code false} (standard {@code unsafe} + {@code
 * CAPTURE_ERRNO}):
 *
 * <ul>
 *   <li>Symbol resolves to a defined local/global code range inside {@code
 *       __TEXT,__text} (Mach-O) or {@code .text} (ELF) with bounded size
 *       ({@code 1 <= insnCount <= 128} instructions, {@code <= 512} bytes).
 *       Mach-O {@code nlist_64} carries no {@code st_size}, so the upper
 *       bound is derived from the next sorted symbol address in the same
 *       section, capped at the section end.</li>
 *   <li>Zero syscalls ({@code svc}, {@code brk}, {@code hlt} on ARM64;
 *       {@code syscall}, {@code sysenter}, {@code int} on x86_64).</li>
 *   <li>Zero direct or indirect calls/tail-calls ({@code bl}, {@code blr},
 *       {@code br} except {@code ret} {@code 0xd65f03c0} on ARM64; {@code
 *       call}, {@code ret imm16}, indirect {@code jmp} on x86_64). Only
 *       {@code ret} ({@code 0xc3}) and forward in-function short/near
 *       conditional/unconditional branches within {@code [symStart,
 *       symEnd)} targeting a decoded instruction boundary.</li>
 *   <li>Every reachable path ends at a {@code ret} inside {@code [symStart,
 *       symEnd)}: execution can never fall off the symbol end into the next
 *       symbol. Trailing architectural {@code nop} padding after the final
 *       {@code ret} (real {@code cc -O2} alignment) stays accepted; on
 *       x86_64 any other unreachable instruction fails closed, and a
 *       conditional branch to the final instruction may only skip nops.</li>
 *   <li>Zero backward branches (strictly forward branches inside {@code
 *       [symStart, symEnd)}: provably terminating in {@code <= 128}
 *       instructions).</li>
 *   <li>Zero relocations or PC-relative page loads overlapping {@code
 *       [symStart, symEnd)}. On ARM64 {@code adrp}/{@code adr} and literal
 *       loads are rejected altogether (pure register/immediate/pointer-arg
 *       memory leaf); on x86_64 RIP-relative operands and {@code
 *       %fs:}/{@code %gs:} segment prefixes are rejected, plus any
 *       relocation overlapping the range. An in-range relocation also
 *       subsumes the {@code ___error}/{@code __error}/{@code
 *       __errno_location}/{@code errno}/TLS reference rule: any such
 *       reference needs a relocation or a GOT/TLS access, both rejected.</li>
 * </ul>
 *
 * <p>Pure Java, no native access: the image is parsed from a {@code byte[]}
 * with explicit bounds checks; any malformed/truncated/unsupported input
 * returns {@code false}. Results for {@link #isVerifiedErrnoFreeLeaf} are
 * cached per {@code (Path, symbolName)} in a bounded map.
 */
public final class StaticCLeafVerifier {
  private StaticCLeafVerifier() {}

  /** Maximum verified instructions per function (task contract). */
  static final int MAX_INSN_COUNT = 128;
  /** Maximum verified code bytes per function (task contract). */
  static final int MAX_CODE_BYTES = 512;
  /** Images larger than this are refused without parsing. */
  static final int MAX_IMAGE_BYTES = 64 << 20;
  /** Bound on the {@code (Path, symbol)} result cache. */
  static final int MAX_CACHE_ENTRIES = 1024;

  // Mach-O constants.
  private static final int MH_MAGIC_64 = 0xfeedfacf;
  private static final int CPU_TYPE_ARM64 = 0x0100000C;
  private static final int CPU_TYPE_X86_64 = 0x01000007;
  private static final int LC_SEGMENT_64 = 0x19;
  private static final int LC_SYMTAB = 0x2;
  private static final int N_TYPE_MASK = 0x0e;
  private static final int N_SECT = 0x0e;
  private static final int N_STAB_MASK = 0xe0;

  // ELF constants.
  private static final int EM_AARCH64 = 183;
  private static final int EM_X86_64 = 62;
  private static final int SHT_SYMTAB = 2;
  private static final int SHT_DYNSYM = 11;
  private static final int SHT_RELA = 4;
  private static final int SHT_REL = 9;
  private static final int STT_FUNC = 2;

  /**
   * C errno-accessor spellings that can never name a verified leaf. A Mach-O
   * query strips one leading {@code _}; both spellings are covered.
   */
  private static final java.util.Set<String> ERRNO_NAMES =
      java.util.Set.of("___error", "__error", "__errno_location", "errno");

  /** Bounded cache of path-verification results, keyed by path + symbol. */
  private static final java.util.concurrent.ConcurrentHashMap<String, Boolean> CACHE =
      new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * Whether {@code symbolName} in the binary at {@code libPath} is a
   * mechanically verified bounded straight-line errno-free leaf. Reads the
   * file (refusing images over {@link #MAX_IMAGE_BYTES}), parses Mach-O 64
   * or ELF 64, and scans the symbol's machine code. Any I/O error,
   * unsupported format, or failed gate returns {@code false}.
   */
  public static boolean isVerifiedErrnoFreeLeaf(
      java.nio.file.Path libPath, String symbolName) {
    if (libPath == null || symbolName == null || symbolName.isEmpty()) {
      return false;
    }
    // B3: the cache-key rendering lives in the cold builder below so the hot
    // entry carries zero invokedynamic string concats. A null key (path
    // rendering failed) refuses exactly as the inline arm did.
    String key = leafKey(libPath, symbolName);
    if (key == null) {
      return false;
    }
    Boolean hit = CACHE.get(key);
    if (hit != null) {
      return hit.booleanValue();
    }
    boolean verdict = false;
    try {
      long size = java.nio.file.Files.size(libPath);
      if (size > 0 && size <= MAX_IMAGE_BYTES) {
        verdict = isVerifiedErrnoFreeLeafImage(
            java.nio.file.Files.readAllBytes(libPath), symbolName);
      }
    } catch (RuntimeException | java.io.IOException | OutOfMemoryError e) {
      verdict = false;
    }
    if (CACHE.size() >= MAX_CACHE_ENTRIES) {
      CACHE.clear();
    }
    CACHE.putIfAbsent(key, verdict);
    return verdict;
  }

  /**
   * Cold cache-key builder for {@link #isVerifiedErrnoFreeLeaf} (see B3 note
   * at the call site): the exact pre-B3 rendering, or null when path
   * rendering fails. Never on the hot lookup path.
   */
  private static String leafKey(java.nio.file.Path libPath, String symbolName) {
    try {
      String base = libPath.toAbsolutePath().normalize().toString() + "\0" + symbolName;
      // The verdict is about the bytes at the path, so the key must name
      // those bytes: a rebuilt/replaced binary at the same path (same
      // (path, symbol)) must never inherit a stale leaf verdict. File
      // identity + size + mtime are the cheap stat-level fingerprint; an
      // absent file keys distinctly so a later-created file re-verifies.
      try {
        java.nio.file.attribute.BasicFileAttributes attrs =
            java.nio.file.Files.readAttributes(
                libPath, java.nio.file.attribute.BasicFileAttributes.class);
        return base
            + "\0"
            + attrs.fileKey()
            + "\0"
            + attrs.size()
            + "\0"
            + attrs.lastModifiedTime();
      } catch (java.io.IOException e) {
        return base + "\0absent";
      }
    } catch (RuntimeException e) {
      return null;
    }
  }

  /**
   * Package-visible image variant (embedded libraries whose temp files are
   * already unlinked, plus synthetic test images). Same fail-closed
   * contract as {@link #isVerifiedErrnoFreeLeaf} without the path cache.
   */
  static boolean isVerifiedErrnoFreeLeafImage(byte[] image, String symbolName) {
    if (image == null || symbolName == null || symbolName.isEmpty()) {
      return false;
    }
    if (ERRNO_NAMES.contains(symbolName)) {
      return false;
    }
    if (image.length < 64 || image.length > MAX_IMAGE_BYTES) {
      return false;
    }
    try {
      if (i32(image, 0) == MH_MAGIC_64) {
        return verifyMachO(image, symbolName);
      }
      if (image[0] == 0x7f
          && image[1] == 'E'
          && image[2] == 'L'
          && image[3] == 'F') {
        return verifyElf(image, symbolName);
      }
      return false;
    } catch (Refused e) {
      return false;
    }
  }

  /** Internal malformed/truncated signal: every throw site fails closed. */
  private static final class Refused extends RuntimeException {
    private static final long serialVersionUID = 1L;
  }

  private static Refused bad() {
    return new Refused();
  }

  // ---------------------------------------------------------- byte cursors

  private static int u8(byte[] img, long off) {
    if (off < 0 || off >= img.length) {
      throw bad();
    }
    return img[(int) off] & 0xFF;
  }

  private static void bounds(byte[] img, long off, long len) {
    if (off < 0 || len < 0 || off > img.length - len) {
      throw bad();
    }
  }

  private static int i32(byte[] img, long off) {
    bounds(img, off, 4);
    int o = (int) off;
    return (img[o] & 0xFF)
        | ((img[o + 1] & 0xFF) << 8)
        | ((img[o + 2] & 0xFF) << 16)
        | ((img[o + 3] & 0xFF) << 24);
  }

  private static long u32(byte[] img, long off) {
    return ((long) i32(img, off)) & 0xFFFFFFFFL;
  }

  private static int u16(byte[] img, long off) {
    bounds(img, off, 2);
    int o = (int) off;
    return (img[o] & 0xFF) | ((img[o + 1] & 0xFF) << 8);
  }

  private static int u8at(byte[] img, long off) {
    return u8(img, off);
  }

  private static long i64(byte[] img, long off) {
    bounds(img, off, 8);
    int o = (int) off;
    return (img[o] & 0xFFL)
        | ((img[o + 1] & 0xFFL) << 8)
        | ((img[o + 2] & 0xFFL) << 16)
        | ((img[o + 3] & 0xFFL) << 24)
        | ((img[o + 4] & 0xFFL) << 32)
        | ((img[o + 5] & 0xFFL) << 40)
        | ((img[o + 6] & 0xFFL) << 48)
        | ((img[o + 7] & 0xFFL) << 56);
  }

  /** Fixed-width NUL-padded ASCII field (Mach-O names). */
  private static String fixedStr(byte[] img, long off, int width) {
    bounds(img, off, width);
    int o = (int) off;
    int end = o;
    while (end < o + width && img[end] != 0) {
      end++;
    }
    return new String(img, o, end - o, java.nio.charset.StandardCharsets.US_ASCII);
  }

  /** NUL-terminated string within {@code [off, limit)}; {@code null} if none. */
  private static String cstr(byte[] img, long off, long limit) {
    if (off < 0 || off >= limit) {
      return null;
    }
    bounds(img, off, 1);
    long end = off;
    while (end < limit) {
      bounds(img, end, 1);
      if (img[(int) end] == 0) {
        break;
      }
      end++;
      if (end - off > 4096) {
        return null;
      }
    }
    if (end >= limit) {
      return null;
    }
    int len = (int) (end - off);
    return new String(img, (int) off, len, java.nio.charset.StandardCharsets.US_ASCII);
  }

  // ---------------------------------------------------------- Mach-O 64

  private static final class MachoText {
    long addr;
    long size;
    long fileOff;
    long reloff;
    long nreloc;
    int index; // 1-based section number across all segments in command order
  }

  private static boolean verifyMachO(byte[] img, String symbolName) {
    int cputype = i32(img, 4);
    final boolean arm64;
    if (cputype == CPU_TYPE_ARM64) {
      arm64 = true;
    } else if (cputype == CPU_TYPE_X86_64) {
      arm64 = false;
    } else {
      return false;
    }
    long ncmds = u32(img, 16);
    if (ncmds > 256) {
      return false;
    }
    long off = 32;
    MachoText text = null;
    int sectionIndex = 0;
    long symoff = -1;
    long nsyms = 0;
    long stroff = -1;
    long strsize = 0;
    for (long c = 0; c < ncmds; c++) {
      bounds(img, off, 8);
      int cmd = i32(img, off);
      long cmdsize = u32(img, off + 4);
      if (cmdsize < 8 || off + cmdsize > img.length || off + cmdsize < off) {
        throw bad();
      }
      if (cmd == LC_SEGMENT_64) {
        if (cmdsize < 72) {
          throw bad();
        }
        long nsects = u32(img, off + 64);
        if (nsects > 256) {
          throw bad();
        }
        long soff = off + 72;
        for (long s = 0; s < nsects; s++) {
          bounds(img, soff, 80);
          sectionIndex++;
          String sectname = fixedStr(img, soff, 16);
          String segname = fixedStr(img, soff + 16, 16);
          if ("__text".equals(sectname) && "__TEXT".equals(segname)) {
            MachoText t = new MachoText();
            t.addr = i64(img, soff + 32);
            t.size = i64(img, soff + 40);
            t.fileOff = u32(img, soff + 48);
            t.reloff = u32(img, soff + 56);
            t.nreloc = u32(img, soff + 60);
            t.index = sectionIndex;
            if (t.size < 0 || t.fileOff < 0 || t.reloff < 0 || t.nreloc < 0) {
              throw bad();
            }
            if (text == null) {
              text = t;
            }
          }
          soff += 80;
        }
      } else if (cmd == LC_SYMTAB) {
        if (cmdsize < 24) {
          throw bad();
        }
        symoff = u32(img, off + 8);
        nsyms = u32(img, off + 12);
        stroff = u32(img, off + 16);
        strsize = u32(img, off + 20);
      }
      off += cmdsize;
    }
    if (text == null || symoff < 0 || stroff < 0 || nsyms <= 0 || nsyms > (1 << 20)) {
      return false;
    }
    bounds(img, stroff, strsize);
    long strEnd = stroff + strsize;
    // Collect defined __text symbols for the next-symbol upper bound.
    java.util.ArrayList<long[]> defs = new java.util.ArrayList<>();
    java.util.ArrayList<String> defNames = new java.util.ArrayList<>();
    for (long i = 0; i < nsyms; i++) {
      long base = symoff + i * 16;
      bounds(img, base, 16);
      long strx = u32(img, base);
      int nType = u8at(img, base + 4);
      int nSect = u8at(img, base + 5);
      long nValue = i64(img, base + 8);
      if ((nType & N_STAB_MASK) != 0) {
        continue;
      }
      if ((nType & N_TYPE_MASK) != N_SECT || nSect != text.index) {
        continue;
      }
      if (Long.compareUnsigned(nValue - text.addr, text.size) >= 0) {
        continue;
      }
      String raw = cstr(img, stroff + strx, strEnd);
      if (raw == null || !raw.startsWith("_")) {
        continue;
      }
      String stripped = raw.substring(1);
      defs.add(new long[] {nValue});
      defNames.add(stripped);
    }
    if (defs.isEmpty()) {
      return false;
    }
    Integer[] order =
        java.util.stream.IntStream.range(0, defs.size()).boxed().toArray(Integer[]::new);
    java.util.Arrays.sort(
        order, (a, b) -> Long.compareUnsigned(defs.get(a)[0], defs.get(b)[0]));
    long symValue = -1;
    long symUpper = text.addr + text.size;
    for (int k = 0; k < order.length; k++) {
      int idx = order[k];
      if (defNames.get(idx).equals(symbolName)) {
        symValue = defs.get(idx)[0];
        if (k + 1 < order.length) {
          symUpper = defs.get(order[k + 1])[0];
        }
        break;
      }
    }
    if (symValue < 0) {
      return false;
    }
    if (Long.compareUnsigned(symUpper, symValue) <= 0) {
      return false;
    }
    long symSize = symUpper - symValue;
    if (symSize > MAX_CODE_BYTES || symSize <= 0) {
      return false;
    }
    if (ERRNO_NAMES.contains(symbolName)) {
      return false;
    }
    long symOffInSect = symValue - text.addr;
    long codeOff = text.fileOff + symOffInSect;
    bounds(img, codeOff, symSize);
    // Any relocation overlapping the symbol range refuses (covers GOT/TLS/
    // errno-accessor references: those all need an in-range relocation).
    if (text.nreloc > (1 << 20)) {
      throw bad();
    }
    for (long r = 0; r < text.nreloc; r++) {
      long ro = text.reloff + r * 8;
      bounds(img, ro, 8);
      int rAddress = i32(img, ro);
      if (rAddress < 0) {
        // Scattered entries never occur in 64-bit objects: fail closed.
        return false;
      }
      long ra = ((long) rAddress) & 0xFFFFFFFFL;
      if (ra >= symOffInSect && ra < symOffInSect + symSize) {
        return false;
      }
    }
    byte[] code = java.util.Arrays.copyOfRange(img, (int) codeOff, (int) (codeOff + symSize));
    return arm64
        ? scanArm64(code, symValue, symValue + symSize)
        : scanX86(code, symValue, symValue + symSize);
  }

  // ---------------------------------------------------------- ELF 64

  private static final class ElfText {
    long addr;
    long size;
    long fileOff;
    int index;
  }

  private static boolean verifyElf(byte[] img, String symbolName) {
    if (u8at(img, 4) != 2 || u8at(img, 5) != 1 || u8at(img, 6) != 1) {
      return false; // not 64-bit little-endian version-1
    }
    int machine = u16(img, 18);
    final boolean arm64;
    if (machine == EM_AARCH64) {
      arm64 = true;
    } else if (machine == EM_X86_64) {
      arm64 = false;
    } else {
      return false;
    }
    long shoff = i64(img, 40);
    int shentsize = u16(img, 58);
    int shnum = u16(img, 60);
    int shstrndx = u16(img, 62);
    if (shentsize < 64 || shnum <= 0 || shnum > 512 || shoff <= 0) {
      return false;
    }
    if (shstrndx >= shnum) {
      return false;
    }
    bounds(img, shoff, (long) shnum * shentsize);
    long strTabOff = shOff(img, shoff, shstrndx, shentsize, 24);
    long strTabSize = shSize(img, shoff, shstrndx, shentsize);
    bounds(img, strTabOff, strTabSize);
    long strTabEnd = strTabOff + strTabSize;
    ElfText text = null;
    java.util.ArrayList<Integer> symtabs = new java.util.ArrayList<>();
    java.util.ArrayList<long[]> relSecs = new java.util.ArrayList<>();
    for (int i = 0; i < shnum; i++) {
      long base = shoff + (long) i * shentsize;
      int type = i32(img, base + 4);
      long link = u32(img, base + 40);
      if (type == SHT_SYMTAB || type == SHT_DYNSYM) {
        long entsize = i64(img, base + 56);
        if (entsize == 24) {
          // Prefer the static table: check SHT_SYMTAB sections first.
          symtabs.add(i);
        }
      } else if (type == SHT_RELA || type == SHT_REL) {
        long entsize = i64(img, base + 56);
        long secOff = i64(img, base + 24);
        long secSize = i64(img, base + 32);
        if (entsize != (type == SHT_RELA ? 24 : 16)) {
          return false;
        }
        relSecs.add(new long[] {type, secOff, secSize});
      }
      if (type == 1) { // SHT_PROGBITS
        long flags = i64(img, base + 8);
        String name = cstr(img, strTabOff + u32(img, base), strTabEnd);
        if (".text".equals(name) && (flags & 4L) != 0 && text == null) {
          ElfText t = new ElfText();
          t.addr = i64(img, base + 16);
          t.size = i64(img, base + 32);
          t.fileOff = i64(img, base + 24);
          t.index = i;
          if (t.size < 0 || t.fileOff < 0) {
            throw bad();
          }
          text = t;
        }
      }
      if (link != 0 && link >= (long) shnum) {
        throw bad();
      }
    }
    if (text == null) {
      return false;
    }
    // Static table before dynamic table: same code either way.
    symtabs.sort(
        (a, b) ->
            Integer.compare(
                i32(img, shoff + (long) a * shentsize + 4),
                i32(img, shoff + (long) b * shentsize + 4)));
    for (int symtab : symtabs) {
      long base = shoff + (long) symtab * shentsize;
      long tabOff = i64(img, base + 24);
      long tabSize = i64(img, base + 32);
      long link = u32(img, base + 40);
      bounds(img, tabOff, tabSize);
      long strOff = shOff(img, shoff, (int) link, shentsize, 24);
      long strSize = shSize(img, shoff, (int) link, shentsize);
      bounds(img, strOff, strSize);
      long strEnd = strOff + strSize;
      long count = tabSize / 24;
      if (count > (1 << 20)) {
        throw bad();
      }
      for (long i = 0; i < count; i++) {
        long e = tabOff + i * 24;
        int stName = i32(img, e);
        int stInfo = u8at(img, e + 4);
        int stShndx = u16(img, e + 6);
        long stValue = i64(img, e + 8);
        long stSize = i64(img, e + 16);
        if ((stInfo & 0x0F) != STT_FUNC) {
          continue;
        }
        if (stShndx != text.index) {
          continue;
        }
        String name = cstr(img, strOff + (stName & 0xFFFFFFFFL), strEnd);
        if (!symbolName.equals(name)) {
          continue;
        }
        if (ERRNO_NAMES.contains(name)) {
          return false;
        }
        if (stSize <= 0 || stSize > MAX_CODE_BYTES) {
          continue;
        }
        if (Long.compareUnsigned(stValue - text.addr, text.size) >= 0
            || Long.compareUnsigned(stValue - text.addr + stSize, text.size) > 0) {
          continue;
        }
        long codeOff = text.fileOff + (stValue - text.addr);
        bounds(img, codeOff, stSize);
        // Any relocation entry inside the symbol range refuses (subsumes
        // GOT/TLS/errno-accessor references: those need an in-range entry).
        for (long[] rs : relSecs) {
          long rType = rs[0];
          bounds(img, rs[1], rs[2]);
          long rCount = rs[2] / (rType == SHT_RELA ? 24 : 16);
          if (rCount > (1 << 20)) {
            throw bad();
          }
          for (long r = 0; r < rCount; r++) {
            long rOff = i64(img, rs[1] + r * (rType == SHT_RELA ? 24 : 16));
            if (Long.compareUnsigned(rOff - stValue, stSize) < 0) {
              return false;
            }
          }
        }
        byte[] code =
            java.util.Arrays.copyOfRange(img, (int) codeOff, (int) (codeOff + stSize));
        return arm64
            ? scanArm64(code, stValue, stValue + stSize)
            : scanX86(code, stValue, stValue + stSize);
      }
    }
    return false;
  }

  private static long shOff(byte[] img, long shoff, int idx, int shentsize, long field) {
    return i64(img, shoff + (long) idx * shentsize + field);
  }

  private static long shSize(byte[] img, long shoff, int idx, int shentsize) {
    return i64(img, shoff + (long) idx * shentsize + 32);
  }

  // ---------------------------------------------------------- ARM64 scan

  /**
   * Fail-closed ARM64 (AArch64) straight-line leaf scan over exactly the
   * symbol's bytes ({@code code.length == symEnd - symStart}).
   *
   * <p>Allowed: arithmetic/logical/shift/bitfield/move/compare/csel
   * (immediate and shifted/extended-register forms, carry and conditional
   * forms, 1/2/3-source pure ALU), FP-scalar ({@code 0x1E}), SIMD-scalar
   * ({@code 0x5E}/{@code 0x7E}), pointer-register {@code ldr}/{@code str}/
   * {@code ldp}/{@code stp} immediate/unscaled/pre-post-index/register-offset
   * forms plus {@code ldpsw} (never literal, never PC-relative), the three branch-protection
   * {@code hint} nops Apple Clang emits ({@code nop}, {@code pacibsp},
   * {@code autibsp}, all semantically nops on aur non-PAC CPUs), exact
   * {@code ret} {@code 0xd65f03c0}, and strictly forward in-range branches
   * ({@code b}, {@code b.cond} with {@code cond != NV}, {@code cbz}/{@code
   * cbnz}, {@code tbz}/{@code tbnz}) targeting an instruction boundary
   * inside {@code [symStart, symEnd)}. Every reachable path must end at a
   * {@code ret} inside the range (no fall off {@code symEnd}); {@code nop}
   * padding after the final {@code ret} stays accepted.
   *
   * <p>Rejected: {@code bl}/{@code blr}/{@code br} (except exact {@code
   * ret}), {@code svc}/{@code hvc}/{@code smc}/{@code brk}/{@code hlt} and
   * every other {@code 0xD4} exception op, {@code msr}/{@code mrs} and every
   * other {@code 0xD5} system op (except the three hints above), {@code
   * adr}/{@code adrp}, literal loads (including SIMD and {@code prfm}
   * literal), anything exclusive/atomic/ordered, and every unknown encoding.
   */
  static boolean scanArm64(byte[] code, long symStart, long symEnd) {
    int len = code.length;
    if (len <= 0 || len > MAX_CODE_BYTES || symEnd - symStart != len) {
      return false;
    }
    int count = 0;
    int off = 0;
    // Forward-branch targets seen so far. All branches are strictly forward,
    // so isBranchTarget[curRel] is final by the time the scan reaches it.
    boolean[] isBranchTarget = new boolean[len];
    // True once an unconditional ret (or an unconditional forward branch past
    // straight-line code) ends every reachable path decoded so far; reset to
    // false whenever the scan reaches a reachable instruction (entry or a
    // recorded branch target). Required true at symEnd: otherwise a reachable
    // path falls off the symbol end into the adjacent symbol.
    boolean terminated = false;
    while (off + 4 <= len) {
      if (++count > MAX_INSN_COUNT) {
        return false;
      }
      int o = off;
      if (o == 0 || isBranchTarget[o]) {
        terminated = false; // reachable: entry or a forward-branch target
      }
      int op =
          (code[o] & 0xFF)
              | ((code[o + 1] & 0xFF) << 8)
              | ((code[o + 2] & 0xFF) << 16)
              | ((code[o + 3] & 0xFF) << 24);
      off += 4;
      long pc = symStart + o;
      if (op == 0xD65F03C0) {
        terminated = true; // ret
        continue;
      }
      int top = op >>> 24;
      // --- forward branches (strictly forward, in-range, aligned) ---
      if ((op & 0xFC000000) == 0x14000000) { // b
        long delta = ((long) (op << 6)) >> 4;
        if (delta <= 0 || !inRangeArm(pc + delta, symStart, symEnd)) {
          return false;
        }
        isBranchTarget[(int) (pc + delta - symStart)] = true;
        terminated = true; // unconditional forward branch
        continue;
      }
      if ((op & 0xFF000010) == 0x54000000) { // b.cond
        if ((op & 0xF) == 0xF) {
          return false; // NV: unpredictable, treat as unknown
        }
        long delta = (((long) ((op >>> 5) & 0x7FFFF)) << 45) >> 43;
        if (delta <= 0 || !inRangeArm(pc + delta, symStart, symEnd)) {
          return false;
        }
        isBranchTarget[(int) (pc + delta - symStart)] = true;
        continue;
      }
      if ((op & 0x7F000000) == 0x34000000 || (op & 0x7F000000) == 0x35000000) {
        long delta = (((long) ((op >>> 5) & 0x7FFFF)) << 45) >> 43;
        if (delta <= 0 || !inRangeArm(pc + delta, symStart, symEnd)) {
          return false;
        }
        isBranchTarget[(int) (pc + delta - symStart)] = true;
        continue;
      }
      if ((op & 0x7F000000) == 0x36000000 || (op & 0x7F000000) == 0x37000000) {
        long delta = (((long) ((op >>> 5) & 0x3FFF)) << 50) >> 48;
        if (delta <= 0 || !inRangeArm(pc + delta, symStart, symEnd)) {
          return false;
        }
        isBranchTarget[(int) (pc + delta - symStart)] = true;
        continue;
      }
      // --- hard rejects: calls, traps, system, PC-relative, literals ---
      if ((op & 0xFC000000) == 0x94000000) {
        return false; // bl
      }
      if ((op & 0xFFFFFC1F) == 0xD61F0000 || (op & 0xFFFFFC1F) == 0xD63F0000) {
        return false; // br / blr (ret handled above)
      }
      if (top == 0xD4) {
        return false; // svc/hvc/smc/brk/hlt/dcps
      }
      if (top == 0xD5
          && op != 0xD503201F
          && op != 0xD503231F
          && op != 0xD503241F) {
        return false; // msr/mrs/sys + every other system hint
      }
      if (op == 0xD503201F || op == 0xD503231F || op == 0xD503241F) {
        continue; // nop/pacibsp/autibsp: semantically nops on aur non-PAC CPUs
      }
      if (top == 0x10 || top == 0x90) {
        return false; // adr / adrp
      }
      if (top == 0x18 || top == 0x1C || top == 0x98 || top == 0xD8) {
        return false; // literal loads (GP/SIMD/ldrsw/prfm)
      }
      // --- pure-ALU immediate and register groups ---
      int aluTop = op & 0x1F000000;
      if (aluTop == 0x11000000
          || aluTop == 0x91000000
          || aluTop == 0x12000000
          || aluTop == 0x92000000
          || aluTop == 0x13000000
          || aluTop == 0x93000000
          || aluTop == 0x0A000000
          || aluTop == 0x8A000000
          || aluTop == 0x0B000000
          || aluTop == 0x8B000000
          || aluTop == 0x1A000000
          || aluTop == 0x9A000000
          || aluTop == 0x1B000000
          || aluTop == 0x9B000000) {
        continue;
      }
      if (top == 0x1E || top == 0x5E || top == 0x7E) {
        continue; // FP-scalar + SIMD-scalar
      }
      // --- register/immediate loads and stores (never literal) ---
      if (top == 0x39
          || top == 0x79
          || top == 0xB9
          || top == 0xF9
          || top == 0x3D
          || top == 0x7D
          || top == 0xBD
          || top == 0xFD
          || top == 0x38
          || top == 0x78
          || top == 0xB8
          || top == 0xF8
          || top == 0x3C
          || top == 0x7C
          || top == 0xBC
          || top == 0xFC
          || top == 0x28
          || top == 0x29
          || top == 0x2C
          || top == 0x2D
          || top == 0x68
          || top == 0x69
          || top == 0x6C
          || top == 0x6D
          || top == 0xA8
          || top == 0xA9
          || top == 0xAC
          || top == 0xAD) {
        // Load/store register pairs: 32/64-bit GP (0x28/0x29, 0xA8/0xA9),
        // SIMD S/D/Q (0x2C/0x2D, 0x6C/0x6D, 0xAC/0xAD), LDPSW (0x68/0x69).
        // Atomics live at 0x08/0x48/0x88/0xC8 and never match these tops.
        continue;
      }
      return false;
    }
    if (!terminated) {
      return false; // a reachable path falls off symEnd into the next symbol
    }
    return off == len && count >= 1;
  }

  private static boolean inRangeArm(long target, long symStart, long symEnd) {
    return target >= symStart && target < symEnd && (target & 3L) == 0L;
  }

  // ---------------------------------------------------------- x86_64 scan

  /**
   * Fail-closed x86_64 straight-line leaf scan over exactly the symbol's
   * bytes. Decodes REX + a conservative set of common straight-line leaf
   * encodings: {@code mov}/{@code lea}/{@code movsxd}/{@code movzx}/{@code
   * movsx}/{@code add}/{@code sub}/{@code imul}/{@code xor}/{@code and}/
   * {@code or}/{@code shl}/{@code shr}/{@code sar}/{@code cmp}/{@code
   * test}/{@code cmovcc}/{@code setcc}/{@code push}/{@code pop}/{@code nop}
   * /{@code endbr64}, forward in-range {@code jcc}/{@code jmp} rel8/rel32
   * targeting a decoded instruction boundary, and {@code ret} ({@code 0xc3}).
   *
   * <p>Every reachable path must end at a {@code ret} inside the range (no
   * fall off {@code symEnd}); {@code nop} padding after the final {@code
   * ret} stays accepted. Bytes skipped by an unconditional jump that no
   * branch targets never execute, and their linear decode is not canonical
   * under variable-length encoding, so only architectural nops may be
   * unreachable. A conditional forward branch landing on the final
   * instruction may likewise only skip architectural nops.
   *
   * <p>Rejected: {@code lock}/{@code rep} prefixes (unbounded string ops),
   * all segment prefixes (including {@code %fs:}/{@code %gs:} TLS),
   * address-size prefix, VEX/EVEX, RIP-relative operands ({@code mod == 00
   * && rm == 101}, including SIB {@code base == 101}), {@code call}
   * (direct, far, and {@code /2 /3} group forms), {@code ret imm16} (not a
   * SysV C ABI return), indirect {@code jmp},
   * {@code syscall}/{@code sysenter}/{@code int}/{@code hlt}/{@code
   * cli}/{@code sti}, port I/O, string ops, {@code loop}/{@code jcxz},
   * {@code div}/{@code idiv} (faulting), atomic/adc/sbb (carry-chain), any
   * backward, out-of-range, or mid-instruction branch target, and every
   * unknown opcode.
   */
  static boolean scanX86(byte[] code, long symStart, long symEnd) {
    int len = code.length;
    if (len <= 0 || len > MAX_CODE_BYTES || symEnd - symStart != len) {
      return false;
    }
    int count = 0;
    int ip = 0;
    // Decoded instruction starts. All forward-branch targets must land on
    // one: otherwise the runtime decodes a different (possibly privileged)
    // instruction stream than the linear scan validated.
    boolean[] isInsnStart = new boolean[len];
    // Forward-branch targets seen so far. All branches are strictly forward,
    // so isBranchTarget[curRel] is final by the time the scan reaches it.
    boolean[] isBranchTarget = new boolean[len];
    // Per-start edge records for the post-pass reachability check: 0 plain
    // fall-through, 1 conditional branch, 2 unconditional branch, 3 ret.
    byte[] kind = new byte[len];
    int[] branchTarget = new int[len];
    // Architectural nops (0x90, endbr64): the only instructions allowed to
    // be unreachable (real cc -O2 post-ret alignment padding).
    boolean[] nopLike = new boolean[len];
    // True once an unconditional ret (or an unconditional forward branch past
    // straight-line code) ends every reachable path decoded so far; reset to
    // false whenever the scan reaches a reachable instruction (entry or a
    // recorded branch target). Required true at symEnd: otherwise a reachable
    // path falls off the symbol end into the adjacent symbol.
    boolean terminated = false;
    while (ip < len) {
      if (++count > MAX_INSN_COUNT) {
        return false;
      }
      int insnStart = ip;
      isInsnStart[insnStart] = true;
      if (insnStart == 0 || isBranchTarget[insnStart]) {
        terminated = false; // reachable: entry or a forward-branch target
      }
      long pcStart = symStart + insnStart;
      // endbr64 (the one F3-prefixed instruction we allow).
      if (ip + 4 <= len
          && u(code, ip) == 0xF3
          && u(code, ip + 1) == 0x0F
          && u(code, ip + 2) == 0x1E
          && u(code, ip + 3) == 0xFA) {
        ip += 4;
        nopLike[insnStart] = true;
        continue;
      }
      boolean rexW = false;
      boolean rexR = false;
      boolean opsz = false;
      boolean prefix = true;
      while (prefix && ip < len) {
        int b = u(code, ip);
        if (b >= 0x40 && b <= 0x4F) {
          rexW = (b & 8) != 0;
          rexR = (b & 4) != 0;
          ip++;
        } else if (b == 0x66) {
          opsz = true;
          ip++;
        } else if (b == 0x2E
            || b == 0x36
            || b == 0x3E
            || b == 0x26
            || b == 0x64
            || b == 0x65
            || b == 0xF0
            || b == 0xF2
            || b == 0xF3
            || b == 0x67) {
          return false;
        } else {
          prefix = false;
        }
      }
      if (ip >= len) {
        return false;
      }
      int op = u(code, ip++);
      switch (op) {
        case 0xC3 -> { // ret
          kind[insnStart] = 3;
          terminated = true;
          continue;
        }
        case 0xC2 -> {
          return false; // ret imm16 is not a SysV C ABI return
        }
        case 0x50, 0x51, 0x52, 0x53, 0x54, 0x55, 0x56, 0x57,
            0x58, 0x59, 0x5A, 0x5B, 0x5C, 0x5D, 0x5E, 0x5F,
            0x90, 0x91, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97 -> {
          if (op == 0x90) {
            nopLike[insnStart] = true;
          }
          continue; // push/pop reg, nop + xchg-eax nops
        }
        case 0x6A -> { // push imm8
          if (!skip(code, len, ip, 1)) {
            return false;
          }
          ip += 1;
          continue;
        }
        case 0x68 -> { // push imm16/32
          int n = opsz ? 2 : 4;
          if (!skip(code, len, ip, n)) {
            return false;
          }
          ip += n;
          continue;
        }
        case 0xB0, 0xB1, 0xB2, 0xB3, 0xB4, 0xB5, 0xB6, 0xB7 -> {
          if (!skip(code, len, ip, 1)) {
            return false;
          }
          ip += 1;
          continue;
        }
        case 0xB8, 0xB9, 0xBA, 0xBB, 0xBC, 0xBD, 0xBE, 0xBF -> {
          int n = rexW ? 8 : (opsz ? 2 : 4);
          if (!skip(code, len, ip, n)) {
            return false;
          }
          ip += n;
          continue;
        }
        case 0x70, 0x71, 0x72, 0x73, 0x74, 0x75, 0x76, 0x77,
            0x78, 0x79, 0x7A, 0x7B, 0x7C, 0x7D, 0x7E, 0x7F,
            0xEB -> { // jcc rel8 / jmp rel8
          if (!skip(code, len, ip, 1)) {
            return false;
          }
          long rel = (byte) u(code, ip);
          ip += 1;
          if (!fwdOk(symStart, symEnd, symStart + ip, rel)) {
            return false;
          }
          int target = (int) (ip + rel);
          isBranchTarget[target] = true;
          branchTarget[insnStart] = target;
          if (op == 0xEB) {
            kind[insnStart] = 2;
            terminated = true; // unconditional forward branch
          } else {
            kind[insnStart] = 1;
          }
          continue;
        }
        case 0xE9 -> { // jmp rel32
          if (!skip(code, len, ip, 4)) {
            return false;
          }
          long rel = (long) i32(code, ip);
          ip += 4;
          if (!fwdOk(symStart, symEnd, symStart + ip, rel)) {
            return false;
          }
          int target = (int) (ip + rel);
          isBranchTarget[target] = true;
          branchTarget[insnStart] = target;
          kind[insnStart] = 2;
          terminated = true; // unconditional forward branch
          continue;
        }
        case 0x0F -> {
          if (ip >= len) {
            return false;
          }
          int ext = u(code, ip++);
          if (ext >= 0x80 && ext <= 0x8F) { // jcc rel32
            if (!skip(code, len, ip, 4)) {
              return false;
            }
            long rel = (long) i32(code, ip);
            ip += 4;
            if (!fwdOk(symStart, symEnd, symStart + ip, rel)) {
              return false;
            }
            int target = (int) (ip + rel);
            isBranchTarget[target] = true;
            branchTarget[insnStart] = target;
            kind[insnStart] = 1;
            continue;
          }
          if ((ext >= 0x40 && ext <= 0x4F)
              || ext == 0xAF
              || ext == 0xB6
              || ext == 0xB7
              || ext == 0xBE
              || ext == 0xBF
              || (ext >= 0x90 && ext <= 0x9F)) {
            ip = modRm(code, len, ip, ext, rexR, false, 0);
            if (ip < 0) {
              return false;
            }
            continue;
          }
          return false; // syscall/sysenter/int/hlt/sse/...
        }
        case 0xA8 -> { // test al, imm8
          if (!skip(code, len, ip, 1)) {
            return false;
          }
          ip += 1;
          continue;
        }
        case 0xA9 -> { // test eax, imm16/32
          int n = opsz ? 2 : 4;
          if (!skip(code, len, ip, n)) {
            return false;
          }
          ip += n;
          continue;
        }
        case 0x04, 0x0C, 0x14, 0x1C, 0x24, 0x2C, 0x34, 0x3C -> {
          if (!skip(code, len, ip, 1)) {
            return false;
          }
          ip += 1;
          continue;
        }
        case 0x05, 0x0D, 0x15, 0x1D, 0x25, 0x2D, 0x35, 0x3D -> {
          int n = opsz ? 2 : 4;
          if (!skip(code, len, ip, n)) {
            return false;
          }
          ip += n;
          continue;
        }
        case 0x00, 0x01, 0x02, 0x03, 0x08, 0x09, 0x0A, 0x0B,
            0x20, 0x21, 0x22, 0x23, 0x28, 0x29, 0x2A, 0x2B,
            0x30, 0x31, 0x32, 0x33, 0x38, 0x39, 0x3A, 0x3B,
            0x63, 0x69, 0x84, 0x85, 0x88, 0x89, 0x8A, 0x8B, 0x8D -> {
          int imm = op == 0x69 ? (opsz ? 2 : 4) : (op == 0x6B ? 1 : 0);
          ip = modRm(code, len, ip, op, rexR, false, imm);
          if (ip < 0) {
            return false;
          }
          continue;
        }
        case 0x6B -> {
          ip = modRm(code, len, ip, op, rexR, false, 1);
          if (ip < 0) {
            return false;
          }
          continue;
        }
        case 0x80, 0x83 -> {
          ip = modRmGroup(code, len, ip, rexR, 1);
          if (ip < 0) {
            return false;
          }
          continue;
        }
        case 0x81 -> {
          ip = modRmGroup(code, len, ip, rexR, opsz ? 2 : 4);
          if (ip < 0) {
            return false;
          }
          continue;
        }
        case 0xC0, 0xC1 -> {
          ip = modRmShift(code, len, ip, rexR, 1);
          if (ip < 0) {
            return false;
          }
          continue;
        }
        case 0xD0, 0xD1, 0xD2, 0xD3 -> {
          ip = modRmShift(code, len, ip, rexR, 0);
          if (ip < 0) {
            return false;
          }
          continue;
        }
        case 0xC6, 0xC7 -> {
          ip = modRmMovImm(code, len, ip, rexR, op == 0xC6 ? 1 : (opsz ? 2 : 4));
          if (ip < 0) {
            return false;
          }
          continue;
        }
        case 0xF6, 0xF7 -> {
          ip = modRmTest(code, len, ip, rexR, op == 0xF6 ? 1 : (opsz ? 2 : 4));
          if (ip < 0) {
            return false;
          }
          continue;
        }
        default -> {
          return false; // call/div/atomic/io/string/sys + unknown
        }
      }
    }
    // Gate 1 (finding 1): every forward-branch target must be a decoded
    // instruction boundary. A target in the middle of an instruction (e.g.
    // inside an imm32) would execute a different instruction stream than the
    // linear scan validated.
    for (int s = 0; s < len; s++) {
      if (isBranchTarget[s] && !isInsnStart[s]) {
        return false;
      }
    }
    // Gate 2 (finding 2): a reachable path must never fall off symEnd into
    // the adjacent symbol: every reachable path ends at ret inside the range.
    if (!terminated) {
      return false;
    }
    // Gate 3: instruction ends are derived from the decoded starts, then
    // reachability is walked from the entry over the decoded edges.
    int[] insnEnd = new int[len];
    int prev = -1;
    for (int s = 0; s <= len; s++) {
      if (s == len || isInsnStart[s]) {
        if (prev >= 0) {
          insnEnd[prev] = s;
        }
        prev = s;
      }
    }
    boolean[] reachable = new boolean[len];
    java.util.ArrayDeque<Integer> work = new java.util.ArrayDeque<>();
    reachable[0] = true;
    work.add(0);
    while (!work.isEmpty()) {
      int s = work.removeFirst();
      int e = insnEnd[s];
      if (kind[s] == 3) {
        continue; // ret: no successor
      }
      if (kind[s] == 1 || kind[s] == 2) {
        int t = branchTarget[s];
        if (t >= 0 && t < len && isInsnStart[t] && !reachable[t]) {
          reachable[t] = true;
          work.add(t);
        }
        if (kind[s] == 2) {
          continue; // unconditional branch: no fall-through successor
        }
      }
      if (e < len && !reachable[e]) {
        reachable[e] = true;
        work.add(e);
      }
    }
    // Bytes skipped by an unconditional jump (or trailing after ret) that no
    // branch targets never execute, and their linear decode is not canonical
    // under variable-length encoding: only architectural nops (real cc -O2
    // post-ret alignment padding) may be unreachable.
    for (int s = 0; s < len; s++) {
      if (isInsnStart[s] && !reachable[s] && !nopLike[s]) {
        return false;
      }
    }
    // Gate 4 (conservative canonical shape, beyond the soundness induction):
    // a conditional forward branch landing on the final instruction may only
    // skip architectural nops. Branch-over-immediate-to-epilogue shapes are
    // rejected even when both paths would terminate on validated
    // instructions; this trades completeness (some safe if-without-else
    // joins to a shared ret are declined) for a canonical accepted subset.
    int lastStart = -1;
    for (int s = 0; s < len; s++) {
      if (isInsnStart[s]) {
        lastStart = s;
      }
    }
    for (int s = 0; s < len; s++) {
      if (isInsnStart[s] && kind[s] == 1 && branchTarget[s] == lastStart) {
        for (int t = insnEnd[s]; t < lastStart; t = insnEnd[t]) {
          if (!nopLike[t]) {
            return false;
          }
        }
      }
    }
    return count >= 1 && count <= MAX_INSN_COUNT;
  }

  private static int u(byte[] code, int i) {
    return code[i] & 0xFF;
  }

  private static int i32(byte[] code, int i) {
    return (code[i] & 0xFF)
        | ((code[i + 1] & 0xFF) << 8)
        | ((code[i + 2] & 0xFF) << 16)
        | ((code[i + 3] & 0xFF) << 24);
  }

  private static boolean skip(byte[] code, int len, int ip, int n) {
    return n >= 0 && ip + n <= len;
  }

  /** Forward in-range branch gate: strictly forward, inside the symbol. */
  private static boolean fwdOk(long symStart, long symEnd, long nextPc, long rel) {
    if (rel < 0) {
      return false;
    }
    long target = nextPc + rel;
    return target >= nextPc && target >= symStart && target < symEnd;
  }

  /**
   * Skip a ModR/M (+SIB+disp) operand; {@code imm} trailing immediate bytes
   * are consumed after addressing. Returns the new offset or {@code -1} on
   * truncation, RIP-relative addressing, or (for group forms) a disallowed
   * {@code /reg} with the REX.R extension folded in.
   */
  private static int modRm(
      byte[] code, int len, int ip, int op, boolean rexR, boolean group, int imm) {
    if (ip >= len) {
      return -1;
    }
    int m = u(code, ip++);
    int mod = (m >>> 6) & 3;
    int reg = (m >>> 3) & 7;
    int rm = m & 7;
    int actualReg = reg + (rexR ? 8 : 0);
    if (group) {
      if (actualReg == 2 || actualReg == 3) {
        return -1; // adc/sbb read the carry chain: not a plain leaf op
      }
    }
    if (mod == 3) {
      return skip(code, len, ip, imm) ? ip + imm : -1;
    }
    if (rm == 4) {
      if (ip >= len) {
        return -1;
      }
      int sib = u(code, ip++);
      if (mod == 0 && (sib & 7) == 5) {
        return -1; // SIB base=101 with mod=00: RIP-relative disp32
      }
    } else if (mod == 0 && rm == 5) {
      return -1; // RIP-relative disp32
    }
    int disp = mod == 1 ? 1 : (mod == 2 ? 4 : 0);
    if (!skip(code, len, ip, disp + imm)) {
      return -1;
    }
    return ip + disp + imm;
  }

  /** Group 1 (0x80/0x81/0x83): plain ALU immediates only, no adc/sbb. */
  private static int modRmGroup(byte[] code, int len, int ip, boolean rexR, int imm) {
    return modRm(code, len, ip, 0x81, rexR, true, imm);
  }

  /** Group 2 shifts: only shl/shr/sar ({@code /4 /5 /7}), no rol/ror/rcl/rcr. */
  private static int modRmShift(byte[] code, int len, int ip, boolean rexR, int imm) {
    if (ip >= len) {
      return -1;
    }
    int reg = (u(code, ip) >>> 3) & 7;
    int actual = reg + (rexR ? 8 : 0);
    if (actual != 4 && actual != 5 && actual != 7) {
      return -1;
    }
    return modRm(code, len, ip, 0xC1, false, false, imm);
  }

  /** Group 0 moves (0xC6/0xC7): only {@code /0}. */
  private static int modRmMovImm(byte[] code, int len, int ip, boolean rexR, int imm) {
    if (ip >= len) {
      return -1;
    }
    int actual = ((u(code, ip) >>> 3) & 7) + (rexR ? 8 : 0);
    if (actual != 0) {
      return -1;
    }
    return modRm(code, len, ip, 0xC7, false, false, imm);
  }

  /** Group 3 (0xF6/0xF7): only {@code test} ({@code /0 /1}); div/idiv fault. */
  private static int modRmTest(byte[] code, int len, int ip, boolean rexR, int imm) {
    if (ip >= len) {
      return -1;
    }
    int actual = ((u(code, ip) >>> 3) & 7) + (rexR ? 8 : 0);
    if (actual != 0 && actual != 1) {
      return -1;
    }
    return modRm(code, len, ip, 0xF7, false, false, imm);
  }
}
