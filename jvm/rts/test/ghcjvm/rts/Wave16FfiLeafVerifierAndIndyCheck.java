// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Wave 16 track W16-1: static binary-verified {@code critical(false)} FFI
 * leaf downcalls (ADR 0005 amendment, INV-FFI-001/002), {@code
 * FfiDowncallBootstrap} {@code ConstantCallSite} linkage (ADR 0012 §1b),
 * and the owner-relative {@code memchrOffset} intrinsic (TODO line 71).
 *
 * <p>Sections: real host-compiled C ({@code cc -O2}) positives/negatives
 * loaded through {@code ghcjvm.user.libs}; synthetic Mach-O
 * ({@code arm64}/{@code x86_64}) and ELF ({@code aarch64}/{@code x86_64})
 * byte images exercising both binary parsers and both instruction scanners
 * on every host; {@code FfiDowncallBootstrap} direct/adapter parity plus
 * {@code Loader} acceptance/rejection of the new bootstrap; {@code
 * memchrOffset} across {@code ByteArray} (unpinned & pinned), {@code Addr}
 * ({@code STATIC} & {@code NATIVE}), {@code NativeSegment}, and {@code
 * byte[]}; and a warm ns/op comparison of the standard {@code
 * CAPTURE_ERRNO} downcall against the verified {@code critical(false)}
 * {@code ConstantCallSite} downcall.
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and {@link
 * #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class Wave16FfiLeafVerifierAndIndyCheck {
  private Wave16FfiLeafVerifierAndIndyCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println(
        (ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    String lib = null;
    try {
      lib = compileRealLeafLib();
      check("w16-cc-compiled", lib != null, "no compiler?");
    } catch (Throwable t) {
      check("w16-cc-compiled", false, String.valueOf(t));
    }
    if (lib != null) {
      try {
        realLibrary(lib);
      } catch (Throwable t) {
        check("w16-real-ran", false, String.valueOf(t));
      }
      try {
        bootstrapAndLoader(lib);
      } catch (Throwable t) {
        check("w16-indy-ran", false, String.valueOf(t));
      }
      try {
        perf(lib);
      } catch (Throwable t) {
        check("w16-perf-ran", false, String.valueOf(t));
      }
    }
    try {
      syntheticImages();
    } catch (Throwable t) {
      check("w16-synth-ran", false, String.valueOf(t));
    }
    try {
      memchr();
    } catch (Throwable t) {
      check("w16-memchr-ran", false, String.valueOf(t));
    }
    try {
      carrierStripe();
    } catch (Throwable t) {
      check("w16-stripe-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- real C library

  private static final String C_SOURCE = """
      #include <stdint.h>
      #include <errno.h>
      long w16_add_i64(long a, long b) { return a + b; }
      uint32_t w16_load_u32(const uint32_t *p) { return *p; }
      long w16_clamp_i64(long x, long lo, long hi) { return x < lo ? lo : (x > hi ? hi : x); }
      long w16_touch_errno(long x) { errno = EINVAL; return x + 1; }
      long w16_loop_sum(long n) { long s = 0; for (volatile long i = 0; i < n; i++) s += i; return s; }
      __attribute__((noinline)) static long w16_helper(long x) { return x * 3 + 1; }
      long w16_call_other(long x) { return w16_helper(x) - 1; }
      __thread long w16_tls_cell;
      long w16_tls_probe(void) { return w16_tls_cell + 1; }
      #ifdef W16_TRAP_SYSCALL
      long w16_trap_probe(long x) { long r = x + 1; __asm__ volatile("syscall" : "+a" (r) : : "rcx", "r11", "memory"); return r; }
      #else
      long w16_trap_probe(long x) { long r = x + 1; __asm__ volatile("svc #0" : "+r" (r) : : "memory"); return r; }
      #endif
      """;

  /** Compile the probe C file to a user shared library; returns its path. */
  private static String compileRealLeafLib() throws Exception {
    String cc = findCompiler();
    check("w16-cc-found", cc != null, "need cc/clang/gcc on PATH");
    if (cc == null) {
      throw new IllegalStateException("no C compiler on PATH");
    }
    boolean darwin = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac");
    boolean aarch64 = System.getProperty("os.arch", "").equals("aarch64");
    java.nio.file.Path dir =
        java.nio.file.Files.createTempDirectory("w16leaf-");
    java.nio.file.Path src = dir.resolve("w16leaf.c");
    java.nio.file.Files.writeString(src, C_SOURCE);
    String libName = darwin ? "libw16leaf.dylib" : "libw16leaf.so";
    java.nio.file.Path lib = dir.resolve(libName);
    List<String> cmd = new ArrayList<>();
    cmd.add(cc);
    if (darwin) {
      cmd.addAll(List.of("-dynamiclib", "-O2", "-o", lib.toString(), src.toString()));
    } else {
      cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", lib.toString(), src.toString()));
    }
    if (!aarch64) {
      cmd.add("-DW16_TRAP_SYSCALL");
    }
    Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes());
    int rc = p.waitFor();
    check("w16-cc-rc", rc == 0, "rc=" + rc + " out=" + out);
    if (rc != 0) {
      throw new IllegalStateException("C compile failed: " + out);
    }
    check("w16-cc-output", java.nio.file.Files.size(lib) > 0, "empty lib");
    return lib.toString();
  }

  private static String findCompiler() {
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      for (String dir : System.getenv("PATH").split(java.io.File.pathSeparator)) {
        java.nio.file.Path p = java.nio.file.Path.of(dir, cand);
        if (java.nio.file.Files.isExecutable(p)) {
          return p.toString();
        }
      }
    }
    return null;
  }

  /** Real-dylib assertions: verifier verdicts, plans, calls, errno. */
  private static void realLibrary(String lib) throws Exception {
    System.setProperty("ghcjvm.user.libs", lib);
    java.nio.file.Path path = java.nio.file.Path.of(lib);
    byte[] image = java.nio.file.Files.readAllBytes(path);

    // Verifier verdicts on the real binary.
    check("w16-real-add", StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_add_i64"), "add rejected");
    check("w16-real-load", StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_load_u32"), "load rejected");
    check("w16-real-clamp", StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_clamp_i64"), "clamp rejected");
    check("w16-real-helper", StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_helper"), "helper rejected");
    check("w16-real-errno-neg", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_touch_errno"), "errno fn verified?!");
    check("w16-real-loop-neg", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_loop_sum"), "loop verified?!");
    check("w16-real-call-neg", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_call_other"), "call verified?!");
    check("w16-real-trap-neg", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_trap_probe"), "trap verified?!");
    check("w16-real-tls-neg", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_tls_probe"), "tls verified?!");
    check("w16-real-missing", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(path, "w16_no_such_fn"), "missing verified?!");
    check("w16-real-image-add", StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(image, "w16_add_i64"), "image add rejected");
    check("w16-real-image-neg", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(image, "w16_touch_errno"), "image errno verified?!");

    // Downcall plans: leaf flag set only for verified leaves.
    Object addPlan = MallocOps.resolveDowncallPlan("w16_add_i64", "int64,int64->int64");
    check("w16-plan-add", addPlan != null && MallocOps.planIsVerifiedLeaf(addPlan), "add plan not leaf");
    check("w16-plan-add-critical", addPlan != null && MallocOps.planIsCritical(addPlan), "add plan not critical");
    Object clampPlan = MallocOps.resolveDowncallPlan("w16_clamp_i64", "int64,int64,int64->int64");
    check("w16-plan-clamp", clampPlan != null && MallocOps.planIsVerifiedLeaf(clampPlan), "clamp plan not leaf");
    Object loadPlan = MallocOps.resolveDowncallPlan("w16_load_u32", "addr->word32");
    check("w16-plan-load", loadPlan != null && MallocOps.planIsVerifiedLeaf(loadPlan), "load plan not leaf");
    Object errnoPlan = MallocOps.resolveDowncallPlan("w16_touch_errno", "int64->int64");
    check("w16-plan-errno", errnoPlan != null && !MallocOps.planIsVerifiedLeaf(errnoPlan), "errno plan leaf?!");
    check("w16-plan-errno-nocrit", errnoPlan != null && !MallocOps.planIsCritical(errnoPlan), "errno plan critical?!");
    Object loopPlan = MallocOps.resolveDowncallPlan("w16_loop_sum", "int64->int64");
    check("w16-plan-loop", loopPlan != null && !MallocOps.planIsVerifiedLeaf(loopPlan), "loop plan leaf?!");

    // Functional parity through every path: boxed, unboxed, direct handle.
    Object boxed = MallocOps.invokeForeign(
        "w16_add_i64", "int64,int64->int64", new Object[] {40L, 2L});
    check("w16-call-boxed", boxed instanceof Number && ((Number) boxed).longValue() == 42L, "boxed=" + boxed);
    long unboxed = MallocOps.invokeForeignPlan2L(addPlan, "w16_add_i64", "int64,int64->int64", 40L, 2L);
    check("w16-call-unboxed", unboxed == 42L, "unboxed=" + unboxed);
    long c0 = MallocOps.invokeForeignPlan0L(
        MallocOps.resolveDowncallPlan("w16_tls_probe", "->int64"), "w16_tls_probe", "->int64");
    check("w16-call-tls", c0 == 1L, "tls=" + c0);
    long clampHi = MallocOps.invokeForeignPlan3L(clampPlan, "w16_clamp_i64", "int64,int64,int64->int64", 15L, 0L, 10L);
    long clampLo = MallocOps.invokeForeignPlan3L(clampPlan, "w16_clamp_i64", "int64,int64,int64->int64", -5L, 0L, 10L);
    check("w16-call-clamp", clampHi == 10L && clampLo == 0L, "hi=" + clampHi + " lo=" + clampLo);
    // Pointer-arg leaf through the generic (segSlots 0) executePlan path.
    NativeSegment cell = new NativeSegment(8);
    try {
      cell.setLong(0, 0xAABBCCDDL);
      Addr cellAddr = cell.addr(0);
      Object loaded = MallocOps.invokeForeign(
          "w16_load_u32", "addr->word32", new Object[] {cellAddr});
      check("w16-call-load", loaded instanceof Number && ((Number) loaded).longValue() == 0xAABBCCDDL,
          "loaded=" + loaded);
    } finally {
      cell.close();
    }

    // errno contract: the errno function still captures; leaves preserve.
    DeviceErrno.set(DeviceErrno.EBADF);
    Object er = MallocOps.invokeForeign(
        "w16_touch_errno", "int64->int64", new Object[] {41L});
    check("w16-errno-rc", er instanceof Number && ((Number) er).longValue() == 42L, "rc=" + er);
    check("w16-errno-captured", DeviceErrno.get() == 22, "errno=" + DeviceErrno.get());
    DeviceErrno.set(DeviceErrno.EBADF);
    long leaf = MallocOps.invokeForeignPlan2L(addPlan, "w16_add_i64", "int64,int64->int64", 1L, 2L);
    check("w16-errno-leaf-keeps", leaf == 3L && DeviceErrno.get() == DeviceErrno.EBADF,
        "leaf=" + leaf + " errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
  }

  // ---------------------------------------------------------- synthetic images

  /** Tiny little-endian image writer for synthetic Mach-O/ELF fixtures. */
  private static final class Img {
    final java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();

    int pos() {
      return out.size();
    }

    void u8(int v) {
      out.write(v & 0xFF);
    }

    void u16(int v) {
      out.write(v & 0xFF);
      out.write((v >>> 8) & 0xFF);
    }

    void u32(long v) {
      for (int i = 0; i < 4; i++) {
        out.write((int) (v >>> (8 * i)) & 0xFF);
      }
    }

    void u64(long v) {
      for (int i = 0; i < 8; i++) {
        out.write((int) (v >>> (8 * i)) & 0xFF);
      }
    }

    void bytes(byte[] b) {
      out.write(b, 0, b.length);
    }

    void ascii(String s) {
      for (int i = 0; i < s.length(); i++) {
        out.write(s.charAt(i) & 0x7F);
      }
      out.write(0);
    }

    byte[] toArray() {
      return out.toByteArray();
    }
  }

  /** ARM64 words (little-endian) used by the synthetic fixtures. */
  private static byte[] arm(int... words) {
    Img img = new Img();
    for (int w : words) {
      img.u32(w & 0xFFFFFFFFL);
    }
    return img.toArray();
  }

  /**
   * Minimal 64-bit Mach-O with one {@code __TEXT,__text} section, the given
   * code bytes, a two-symbol table ({@code name} at 0 plus {@code next} right
   * after the code, bounding {@code name}'s size), and optional section
   * relocations at {@code relAddrs} (section offsets).
   */
  private static byte[] macho64(
      boolean arm64, byte[] code, String name, String next, int[] relAddrs) {
    Img str = new Img();
    str.u8(0);
    int nameOff = str.pos();
    str.ascii(name);
    int nextOff = str.pos();
    str.ascii(next);
    byte[] strtab = str.toArray();

    int textOff = 32 + (72 + 80) + 24;
    int symoff = textOff + code.length;
    int nsyms = 2;
    int stroff = symoff + nsyms * 16;
    int reloff = stroff + strtab.length;

    Img img = new Img();
    img.u32(0xfeedfacfL);
    img.u32(arm64 ? 0x0100000CL : 0x01000007L);
    img.u32(arm64 ? 0L : 3L); // cpusubtype
    img.u32(2); // filetype EXECUTE
    img.u32(2); // ncmds
    img.u32((72 + 80) + 24); // sizeofcmds
    img.u32(0); // flags
    img.u32(0); // reserved
    // LC_SEGMENT_64.
    img.u32(0x19);
    img.u32(72 + 80);
    for (int i = 0; i < 16; i++) {
      img.u8(i < 6 ? "__TEXT".charAt(i) : 0);
    }
    img.u64(0x1000L); // vmaddr
    img.u64(code.length); // vmsize
    img.u64(textOff); // fileoff
    img.u64(code.length); // filesize
    img.u32(5); // maxprot
    img.u32(5); // initprot
    img.u32(1); // nsects
    img.u32(0); // flags
    // section_64 __text.
    for (int i = 0; i < 16; i++) {
      img.u8(i < 6 ? "__text".charAt(i) : 0);
    }
    for (int i = 0; i < 16; i++) {
      img.u8(i < 6 ? "__TEXT".charAt(i) : 0);
    }
    img.u64(0x1000L); // addr
    img.u64(code.length); // size
    img.u32(textOff); // offset
    img.u32(2); // align
    img.u32(reloff); // reloff
    img.u32(relAddrs.length); // nreloc
    img.u32(0x80000400L); // flags S_ATTR_PURE_INSTRUCTIONS
    img.u32(0);
    img.u32(0);
    img.u32(0);
    // LC_SYMTAB.
    img.u32(0x2);
    img.u32(24);
    img.u32(symoff);
    img.u32(nsyms);
    img.u32(stroff);
    img.u32(strtab.length);
    // Code, symtab, strtab, relocs.
    img.bytes(code);
    // nlist_64 name @0x1000, next @0x1000+len.
    img.u32(nameOff);
    img.u8(0x0E);
    img.u8(1);
    img.u16(0);
    img.u64(0x1000L);
    img.u32(nextOff);
    img.u8(0x0E);
    img.u8(1);
    img.u16(0);
    img.u64(0x1000L + code.length);
    img.bytes(strtab);
    for (int r : relAddrs) {
      img.u32(r & 0xFFFFFFFFL);
      img.u32(0);
    }
    return img.toArray();
  }

  /**
   * Minimal 64-bit ELF relocatable object with {@code .text}, {@code
   * .symtab}, {@code .strtab}, {@code .shstrtab}, and an optional {@code
   * .rela.text} holding one entry per {@code relOffs} virtual address.
   */
  private static byte[] elf64(
      boolean arm64, byte[] code, String name, long size, long[] relOffs) {
    byte[] shstr =
        new byte[] {0, '.', 't', 'e', 'x', 't', 0, '.', 's', 'y', 'm', 't', 'a', 'b', 0,
            '.', 's', 't', 'r', 't', 'a', 'b', 0, '.', 's', 'h', 's', 't', 'r', 't', 'a', 'b', 0,
            '.', 'r', 'e', 'l', 'a', '.', 't', 'e', 'x', 't', 0};
    int textName = 1;
    int symtabName = 7;
    int strtabName = 15;
    int shstrtabName = 23;
    int relaName = 33;
    boolean rela = relOffs != null;
    int shnum = rela ? 6 : 5;
    int textIdx = 1;
    int symtabIdx = 2;
    int strtabIdx = 3;
    int shstrtabIdx = 4;
    int relaIdx = 5;

    Img str = new Img();
    str.u8(0);
    int nameOff = str.pos();
    str.ascii(name);
    byte[] strtab = str.toArray();

    int textOff = 64;
    int symoff = textOff + code.length;
    int nsyms = 2;
    int stroff = symoff + nsyms * 24;
    int shstroff = stroff + strtab.length;
    int relaoff = shstroff + shstr.length;
    int shoff = relaoff + (rela ? relOffs.length * 24 : 0);

    Img img = new Img();
    img.u8(0x7F);
    img.u8('E');
    img.u8('L');
    img.u8('F');
    img.u8(2); // 64-bit
    img.u8(1); // little-endian
    img.u8(1); // version
    img.u8(0); // abi
    for (int i = 0; i < 8; i++) {
      img.u8(0); // pad (e_ident[8..15])
    }
    img.u16(1); // ET_REL
    img.u16(arm64 ? 183 : 62);
    img.u32(1);
    img.u64(0); // entry
    img.u64(0); // phoff
    img.u64(shoff);
    img.u32(0); // flags
    img.u16(64); // ehsize
    img.u16(0); // phentsize
    img.u16(0); // phnum
    img.u16(64); // shentsize
    img.u16(shnum);
    img.u16(shstrtabIdx);
    img.bytes(code);
    // null sym + func sym.
    for (int i = 0; i < 24; i++) {
      img.u8(0);
    }
    img.u32(nameOff);
    img.u8(0x12); // GLOBAL | FUNC
    img.u8(0);
    img.u16(textIdx);
    img.u64(0); // value: offset 0 in .text
    img.u64(size);
    img.bytes(strtab);
    img.bytes(shstr);
    if (rela) {
      for (long r : relOffs) {
        img.u64(r);
        img.u64(1); // R_*_64 ABS64
        img.u64(0); // addend
      }
    }
    // Section headers: NULL, .text, .symtab, .strtab, .shstrtab [, .rela.text].
    for (int i = 0; i < 64; i++) {
      img.u8(0);
    }
    // .text: PROGBITS, ALLOC|EXECINSTR.
    img.u32(textName);
    img.u32(1);
    img.u64(6);
    img.u64(0); // addr 0 in ET_REL
    img.u64(textOff);
    img.u64(code.length);
    img.u32(0);
    img.u32(0);
    img.u64(16);
    img.u64(0);
    // .symtab.
    img.u32(symtabName);
    img.u32(2);
    img.u64(0);
    img.u64(0);
    img.u64(symoff);
    img.u64(nsyms * 24);
    img.u32(strtabIdx);
    img.u32(1);
    img.u64(8);
    img.u64(24);
    // .strtab.
    img.u32(strtabName);
    img.u32(3);
    img.u64(0);
    img.u64(0);
    img.u64(stroff);
    img.u64(strtab.length);
    img.u32(0);
    img.u32(0);
    img.u64(1);
    img.u64(0);
    // .shstrtab.
    img.u32(shstrtabName);
    img.u32(3);
    img.u64(0);
    img.u64(0);
    img.u64(shstroff);
    img.u64(shstr.length);
    img.u32(0);
    img.u32(0);
    img.u64(1);
    img.u64(0);
    if (rela) {
      img.u32(relaName);
      img.u32(4); // RELA
      img.u64(0);
      img.u64(0);
      img.u64(relaoff);
      img.u64(relOffs.length * 24);
      img.u32(symtabIdx);
      img.u32(textIdx);
      img.u64(8);
      img.u64(24);
    }
    return img.toArray();
  }

  /** Synthetic Mach-O + ELF verdicts for both scanners and both parsers. */
  private static void syntheticImages() {
    byte[] armAdd = arm(0x8B010000, 0xD65F03C0);
    byte[] armLdr = arm(0xB9400000, 0xD65F03C0);
    byte[] armFwd = arm(0x14000002, 0xAA0003E0, 0xD65F03C0);
    byte[] armFrame = arm(0xA9BF7BFD, 0x910003FD, 0x8B010000, 0xA8C17BFD, 0xD65F03C0);
    byte[] armHint = arm(0xD503231F, 0xD503241F, 0x8B010000, 0xD65F03C0);
    byte[] armSvc = arm(0xD4000001, 0xD65F03C0);
    byte[] armBl = arm(0x94000004, 0xD65F03C0);
    byte[] armAdrp = arm(0x90000000, 0xD65F03C0);
    byte[] armBack = arm(0x14000002, 0x17FFFFFD, 0xD65F03C0);
    byte[] x86Add = new byte[] {0x48, 0x01, (byte) 0xD8, (byte) 0xC3};
    byte[] x86Fwd = new byte[] {0x74, 0x02, (byte) 0x90, (byte) 0x90, (byte) 0xC3};
    byte[] x86Rip = new byte[] {0x48, (byte) 0x8B, 0x05, 0, 0, 0, 0, (byte) 0xC3};
    byte[] x86Call = new byte[] {(byte) 0xE8, 0, 0, 0, 0, (byte) 0xC3};
    byte[] x86Sys = new byte[] {0x0F, 0x05, (byte) 0xC3};
    byte[] x86Back = new byte[] {(byte) 0xEB, (byte) 0xFD, (byte) 0xC3};

    // Mach-O arm64 positives + negatives.
    check("w16-macho-arm-add",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armAdd, "_w16_add", "_w16_next", new int[0]), "w16_add"), "rejected");
    check("w16-macho-arm-ldr",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armLdr, "_w16_ldr", "_w16_next", new int[0]), "w16_ldr"), "rejected");
    check("w16-macho-arm-fwd",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armFwd, "_w16_fwd", "_w16_next", new int[0]), "w16_fwd"), "rejected");
    check("w16-macho-arm-frame",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armFrame, "_w16_frame", "_w16_next", new int[0]), "w16_frame"), "rejected");
    check("w16-macho-arm-hint",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armHint, "_w16_hint", "_w16_next", new int[0]), "w16_hint"), "rejected");
    check("w16-macho-arm-svc",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armSvc, "_w16_svc", "_w16_next", new int[0]), "w16_svc"), "svc verified?!");
    check("w16-macho-arm-bl",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armBl, "_w16_bl", "_w16_next", new int[0]), "w16_bl"), "bl verified?!");
    check("w16-macho-arm-adrp",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armAdrp, "_w16_adrp", "_w16_next", new int[0]), "w16_adrp"), "adrp verified?!");
    check("w16-macho-arm-back",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armBack, "_w16_back", "_w16_next", new int[0]), "w16_back"), "backward verified?!");
    check("w16-macho-arm-reloc",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armAdd, "_w16_rl", "_w16_next", new int[] {0}), "w16_rl"), "reloc verified?!");
    check("w16-macho-arm-missing",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armAdd, "_w16_add", "_w16_next", new int[0]), "w16_absent"), "missing verified?!");

    // Mach-O x86_64 positives + negatives.
    check("w16-macho-x86-add",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86Add, "_w16_add", "_w16_next", new int[0]), "w16_add"), "rejected");
    check("w16-macho-x86-fwd",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86Fwd, "_w16_fwd", "_w16_next", new int[0]), "w16_fwd"), "rejected");
    check("w16-macho-x86-rip",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86Rip, "_w16_rip", "_w16_next", new int[0]), "w16_rip"), "rip verified?!");
    check("w16-macho-x86-call",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86Call, "_w16_call", "_w16_next", new int[0]), "w16_call"), "call verified?!");
    check("w16-macho-x86-sys",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86Sys, "_w16_sys", "_w16_next", new int[0]), "w16_sys"), "syscall verified?!");
    check("w16-macho-x86-back",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86Back, "_w16_back", "_w16_next", new int[0]), "w16_back"), "backward verified?!");

    // ELF aarch64 positives + negatives (name has no underscore).
    check("w16-elf-arm-add",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armAdd, "w16_add", armAdd.length, null), "w16_add"), "rejected");
    check("w16-elf-arm-fwd",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armFwd, "w16_fwd", armFwd.length, null), "w16_fwd"), "rejected");
    check("w16-elf-arm-hint",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armHint, "w16_hint", armHint.length, null), "w16_hint"), "rejected");
    check("w16-elf-arm-svc",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armSvc, "w16_svc", armSvc.length, null), "w16_svc"), "svc verified?!");
    check("w16-elf-arm-bl",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armBl, "w16_bl", armBl.length, null), "w16_bl"), "bl verified?!");
    check("w16-elf-arm-rela",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armAdd, "w16_rl", armAdd.length, new long[] {0}), "w16_rl"), "rela verified?!");
    // Oversize ELF symbol fails the size gate without scanning.
    byte[] big = new byte[600];
    check("w16-elf-arm-big",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, big, "w16_big", 600, null), "w16_big"), "oversize verified?!");

    // ELF x86_64 positives + negatives.
    check("w16-elf-x86-add",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86Add, "w16_add", x86Add.length, null), "w16_add"), "rejected");
    check("w16-elf-x86-fwd",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86Fwd, "w16_fwd", x86Fwd.length, null), "w16_fwd"), "rejected");
    check("w16-elf-x86-rip",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86Rip, "w16_rip", x86Rip.length, null), "w16_rip"), "rip verified?!");
    check("w16-elf-x86-call",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86Call, "w16_call", x86Call.length, null), "w16_call"), "call verified?!");
    check("w16-elf-x86-sys",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86Sys, "w16_sys", x86Sys.length, null), "w16_sys"), "syscall verified?!");

    // Regression: mid-immediate jump smuggling MUST be rejected. The linear
    // scan decodes `jmp; mov eax, imm32; ret` as benign, but an unconditional
    // jump over never-targeted bytes hides whatever the runtime decodes there.
    byte[] x86SmuggleJmp = new byte[] {
      (byte) 0xEB, 0x05, (byte) 0xB8, 0x05, 0x0F, 0x00, 0x00, (byte) 0xC3};
    // True mid-immediate landings: rel +2 targets offset 4, the 0x0F 0x05
    // bytes inside the mov imm32, so the taken path executes syscall while
    // the linear scan only ever sees mov+ret.
    byte[] x86SmuggleMidJmp = new byte[] {
      (byte) 0xEB, 0x02, (byte) 0xB8, (byte) 0xAA, 0x0F, 0x05, (byte) 0xBB,
      (byte) 0xC3, (byte) 0xC3};
    byte[] x86SmuggleMidJcc = new byte[] {
      0x74, 0x02, (byte) 0xB8, (byte) 0xAA, 0x0F, 0x05, (byte) 0xBB, (byte) 0xC3};
    // Safe boundary, stays accepted: `74 05` targets the final ret (a decoded
    // boundary) and the fall-through still reaches the mov, so both paths
    // terminate at ret on validated instructions. Same shape as the je-over-
    // nops positive above; only truly mid-immediate targets are rejected.
    byte[] x86LiveFallthru = new byte[] {
      0x74, 0x05, (byte) 0xB8, 0x05, 0x0F, 0x00, 0x00, (byte) 0xC3};
    check("w16-macho-x86-smuggle-jmp",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86SmuggleJmp, "_w16_smj", "_w16_next", new int[0]), "w16_smj"), "smuggled jmp verified?!");
    check("w16-elf-x86-smuggle-jmp",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86SmuggleJmp, "w16_smj", x86SmuggleJmp.length, null), "w16_smj"), "smuggled jmp verified?!");
    check("w16-macho-x86-smuggle-midjmp",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86SmuggleMidJmp, "_w16_smm", "_w16_next", new int[0]), "w16_smm"), "mid-imm jmp verified?!");
    check("w16-elf-x86-smuggle-midjmp",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86SmuggleMidJmp, "w16_smm", x86SmuggleMidJmp.length, null), "w16_smm"), "mid-imm jmp verified?!");
    check("w16-macho-x86-smuggle-midjcc",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86SmuggleMidJcc, "_w16_smc", "_w16_next", new int[0]), "w16_smc"), "mid-imm jcc verified?!");
    check("w16-elf-x86-smuggle-midjcc",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86SmuggleMidJcc, "w16_smc", x86SmuggleMidJcc.length, null), "w16_smc"), "mid-imm jcc verified?!");
    check("w16-macho-x86-livefallthru",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86LiveFallthru, "_w16_lft", "_w16_next", new int[0]), "w16_lft"), "live fall-through rejected");
    check("w16-elf-x86-livefallthru",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86LiveFallthru, "w16_lft", x86LiveFallthru.length, null), "w16_lft"), "live fall-through rejected");

    // Regression: falling off symEnd into the adjacent symbol MUST be
    // rejected, even when another path still hits ret.
    byte[] x86FallNop = new byte[] {(byte) 0x90};
    // je taken lands on the last (non-ret) nop and falls off the end.
    byte[] x86FallJcc = new byte[] {
      (byte) 0x90, 0x74, 0x01, (byte) 0xC3, (byte) 0x90};
    byte[] armFallNop = arm(0xD503201F);
    // cbz taken lands on the last (non-ret) nop and falls off the end.
    byte[] armFallCbz = arm(0x34000040, 0xD65F03C0, 0xD503201F);
    check("w16-macho-x86-fall-nop",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86FallNop, "_w16_fnp", "_w16_next", new int[0]), "w16_fnp"), "fall-through verified?!");
    check("w16-elf-x86-fall-nop",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86FallNop, "w16_fnp", x86FallNop.length, null), "w16_fnp"), "fall-through verified?!");
    check("w16-macho-x86-fall-jcc",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86FallJcc, "_w16_fjc", "_w16_next", new int[0]), "w16_fjc"), "fall-through verified?!");
    check("w16-elf-x86-fall-jcc",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86FallJcc, "w16_fjc", x86FallJcc.length, null), "w16_fjc"), "fall-through verified?!");
    check("w16-macho-arm-fall-nop",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armFallNop, "_w16_fnp", "_w16_next", new int[0]), "w16_fnp"), "fall-through verified?!");
    check("w16-elf-arm-fall-nop",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armFallNop, "w16_fnp", armFallNop.length, null), "w16_fnp"), "fall-through verified?!");
    check("w16-macho-arm-fall-cbz",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armFallCbz, "_w16_fcb", "_w16_next", new int[0]), "w16_fcb"), "fall-through verified?!");
    check("w16-elf-arm-fall-cbz",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armFallCbz, "w16_fcb", armFallCbz.length, null), "w16_fcb"), "fall-through verified?!");

    // Trailing nop alignment padding after the final ret (real cc -O2
    // Mach-O/ELF output) MUST stay accepted.
    byte[] armPad = arm(0x8B010000, 0xD65F03C0, 0xD503201F, 0xD503201F);
    byte[] x86Pad = new byte[] {
      0x48, 0x01, (byte) 0xD8, (byte) 0xC3, (byte) 0x90, (byte) 0x90};
    check("w16-macho-arm-pad",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(true, armPad, "_w16_pad", "_w16_next", new int[0]), "w16_pad"), "padded ret rejected");
    check("w16-elf-arm-pad",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armPad, "w16_pad", armPad.length, null), "w16_pad"), "padded ret rejected");
    check("w16-macho-x86-pad",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(macho64(false, x86Pad, "_w16_pad", "_w16_next", new int[0]), "w16_pad"), "padded ret rejected");
    check("w16-elf-x86-pad",
        StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(false, x86Pad, "w16_pad", x86Pad.length, null), "w16_pad"), "padded ret rejected");

    // Malformed inputs fail closed.
    check("w16-bad-tiny", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(new byte[64], "w16_add"), "tiny verified?!");
    check("w16-bad-empty", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(new byte[0], "w16_add"), "empty verified?!");
    check("w16-bad-null", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(null, "w16_add"), "null verified?!");
    check("w16-bad-magic", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(new byte[128], "w16_add"), "bad magic verified?!");
    byte[] truncated = macho64(true, armAdd, "_w16_add", "_w16_next", new int[0]);
    check("w16-bad-trunc",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(java.util.Arrays.copyOf(truncated, 40), "w16_add"), "truncated verified?!");
    byte[] badCpu = macho64(true, armAdd, "_w16_add", "_w16_next", new int[0]).clone();
    badCpu[4] = 0x07;
    badCpu[5] = 0x00;
    badCpu[6] = 0x00;
    badCpu[7] = 0x00;
    check("w16-bad-cpu", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(badCpu, "w16_add"), "bad cpu verified?!");
    check("w16-bad-errno-name",
        !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(elf64(true, armAdd, "errno", armAdd.length, null), "errno"), "errno verified?!");
  }

  // ---------------------------------------------------------- bootstrap + loader

  /** {@code FfiDowncallBootstrap} parity plus {@code Loader} allowlisting. */
  private static void bootstrapAndLoader(String lib) throws Throwable {
    System.setProperty("ghcjvm.user.libs", lib);
    Object addPlan = MallocOps.resolveDowncallPlan("w16_add_i64", "int64,int64->int64");
    check("w16-indy-plan", addPlan != null && MallocOps.planIsVerifiedLeaf(addPlan), "no leaf plan");

    // Direct ConstantCallSite binding on the verified leaf.
    java.lang.invoke.MethodHandles.Lookup lookup = java.lang.invoke.MethodHandles.lookup();
    java.lang.invoke.MethodType directType =
        java.lang.invoke.MethodType.methodType(long.class, long.class, long.class);
    java.lang.invoke.CallSite direct = FfiDowncallBootstrap.bootstrapPlan2(
        lookup, "w16_add_i64", directType, "int64,int64->int64");
    check("w16-indy-direct", direct instanceof java.lang.invoke.ConstantCallSite,
        "not constant: " + direct.getClass());
    check("w16-indy-direct-type", direct.getTarget().type().equals(directType),
        "type=" + direct.getTarget().type());
    long d = (long) direct.getTarget().invokeExact(40L, 2L);
    long boxed = MallocOps.invokeForeignPlan2L(addPlan, "w16_add_i64", "int64,int64->int64", 40L, 2L);
    check("w16-indy-parity", d == 42L && d == boxed, "direct=" + d + " boxed=" + boxed);

    // Mismatched call-site type falls back to the boxed adapter (same result).
    java.lang.invoke.MethodType boxedType =
        java.lang.invoke.MethodType.methodType(Object.class, Object.class, Object.class);
    java.lang.invoke.CallSite adapted = FfiDowncallBootstrap.bootstrapPlan2(
        lookup, "w16_add_i64", boxedType, "int64,int64->int64");
    Object ad = adapted.getTarget().invoke(40L, 2L);
    check("w16-indy-adapter", ad instanceof Number && ((Number) ad).longValue() == 42L, "adapted=" + ad);

    // Unverifiable symbol links the adapter, which refuses loudly at call time.
    java.lang.invoke.CallSite missing = FfiDowncallBootstrap.bootstrapPlan1(
        lookup, "w16_no_such_fn", java.lang.invoke.MethodType.methodType(long.class, long.class),
        "int64->int64");
    boolean refused = false;
    try {
      long ignored = (long) missing.getTarget().invokeExact(1L);
      refused = false;
    } catch (IllegalStateException e) {
      refused = String.valueOf(e).contains("REFUSED");
    }
    check("w16-indy-missing", refused, "missing symbol did not refuse");

    // Loader: the FFI bootstrap shape passes; forgeries are refused.
    byte[] good = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan2",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;",
        "w16_add_i64", "(JJ)J", List.of("int64,int64->int64"));
    try {
      Loader.check("hs/w16/T", "hs/w16/T", good);
      check("w16-loader-accept", true, null);
    } catch (Loader.Rejected e) {
      check("w16-loader-accept", false, String.valueOf(e));
    }
    byte[] forgedOwner = indyClass("hs/w16/T", "evil",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;",
        "w16_add_i64", "(JJ)J", List.of("int64,int64->int64"));
    check("w16-loader-forged-owner", refuses(forgedOwner), "forged owner accepted");
    byte[] forgedArg = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan2",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;",
        "w16_add_i64", "(JJ)J", List.of(7));
    check("w16-loader-forged-arg", refuses(forgedArg), "integer bootstrap arg accepted");
    byte[] forgedHandle = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "bootstrapPlan2",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;",
        "w16_add_i64", "(JJ)J",
        List.of(java.lang.constant.MethodHandleDesc.ofMethod(
            java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
            java.lang.constant.ClassDesc.of("hs.w16.T"), "evil",
            java.lang.constant.MethodTypeDesc.ofDescriptor(
                "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;)Ljava/lang/invoke/CallSite;"))));
    check("w16-loader-forged-handle", refuses(forgedHandle), "handle bootstrap arg accepted");
    byte[] forgedApply = indyClass("ghcjvm/rts/ApplyBootstrap", "bootstrapInt2",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;I)Ljava/lang/invoke/CallSite;",
        "20010", "(JJ)J", List.of("not-an-int"));
    check("w16-loader-forged-apply", refuses(forgedApply), "string apply arg accepted");
    byte[] forgedName = indyClass("ghcjvm/rts/FfiDowncallBootstrap", "nope",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;",
        "w16_add_i64", "(JJ)J", List.of("int64,int64->int64"));
    check("w16-loader-forged-name", refuses(forgedName), "unknown bootstrap accepted");
  }

  private static boolean refuses(byte[] bytes) {
    try {
      Loader.check("hs/w16/T", "hs/w16/T", bytes);
    } catch (Loader.Rejected e) {
      return true;
    }
    return false;
  }

  /** Minimal {@code Code} subclass carrying one {@code invokedynamic} site. */
  private static byte[] indyClass(
      String bsmOwner, String bsmName, String bsmDesc, String callName, String callDesc,
      List<? extends java.lang.constant.ConstantDesc> bsmArgs) {
    // Warm the constant API in dependency order first: on a fresh JVM whose
    // first constant-API act is MethodTypeDesc.ofDescriptor, Temurin 25
    // dies in a nested class-init hazard (ExceptionInInitializerError in
    // ConstantDescs.<clinit> via PrimitiveClassDescImpl.<clinit>). Touching
    // a pre-initialized constant first avoids it; production Loader JVMs
    // never hit this because Codegen/FFM use the constant API far earlier.
    Object warm = java.lang.constant.ConstantDescs.CD_void;
    if (warm == null) {
      throw new AssertionError("unreachable");
    }
    java.lang.constant.ClassDesc ownerDesc =
        java.lang.constant.ClassDesc.of(bsmOwner.replace('/', '.'));
    java.lang.constant.MethodTypeDesc bsmType =
        java.lang.constant.MethodTypeDesc.ofDescriptor(bsmDesc);
    java.lang.constant.DirectMethodHandleDesc bsm =
        java.lang.constant.MethodHandleDesc.ofMethod(
            java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
            ownerDesc, bsmName, bsmType);
    java.lang.constant.DynamicCallSiteDesc dcsd =
        java.lang.constant.DynamicCallSiteDesc.of(
            bsm, callName, java.lang.constant.MethodTypeDesc.ofDescriptor(callDesc),
            bsmArgs.toArray(new java.lang.constant.ConstantDesc[0]));
    return java.lang.classfile.ClassFile.of()
        .build(java.lang.constant.ClassDesc.of("hs.w16.T"), clb -> {
          clb.withSuperclass(java.lang.constant.ClassDesc.of("ghcjvm.rts.Code"));
          clb.withFlags(java.lang.classfile.ClassFile.ACC_PUBLIC | java.lang.classfile.ClassFile.ACC_FINAL);
          clb.withMethodBody("run",
              java.lang.constant.MethodTypeDesc.ofDescriptor(callDesc),
              java.lang.classfile.ClassFile.ACC_PUBLIC | java.lang.classfile.ClassFile.ACC_STATIC,
              cob -> {
                // Long lanes only (the test only builds (JJ)J sites).
                cob.lload(0);
                cob.lload(2);
                cob.invokedynamic(dcsd);
                cob.lreturn();
              });
        });
  }

  // ---------------------------------------------------------- memchrOffset

  /** {@code memchrOffset} across owners, alignments, and needle positions. */
  private static void memchr() {
    byte[] pattern = new byte[256];
    for (int i = 0; i < pattern.length; i++) {
      // Odd bytes only: the even needle 0x5A never occurs except at plants.
      pattern[i] = (byte) ((i * 2 + 1) & 0xFF);
    }
    // Needle 0x5A planted at several positions (pattern avoids it elsewhere).
    int[] plants = {0, 1, 7, 8, 63, 64, 127, 200, 255};
    for (int p : plants) {
      pattern[p] = (byte) 0x5A;
    }
    check("w16-memchr-pattern", pattern[3] != (byte) 0x5A, "fixture collision");

    ByteArray unpinned = new ByteArray(256);
    for (int i = 0; i < 256; i++) {
      unpinned.writeInt8(i, pattern[i]);
    }
    ByteArray pinned = new ByteArray(256, true);
    for (int i = 0; i < 256; i++) {
      pinned.writeInt8(i, pattern[i]);
    }
    NativeSegment seg = new NativeSegment(256);
    for (int i = 0; i < 256; i++) {
      seg.setByte(i, pattern[i]);
    }
    try {
      Addr staticAddr = Addr.staticBytes(pattern);
      Addr nativeAddr = seg.addr(0);
      byte[] raw = pattern.clone();

      // First/middle/last/absent, full span.
      check("w16-memchr-first", MallocOps.memchrOffset(unpinned, 0, 0x5A, 256) == 0L, "first");
      check("w16-memchr-last", MallocOps.memchrOffset(unpinned, 250, 0x5A, 6) == 5L, "at 255");
      check("w16-memchr-lastpos", MallocOps.memchrOffset(unpinned, 200, 0x5A, 56) == 0L, "at 200");
      check("w16-memchr-absent", MallocOps.memchrOffset(unpinned, 2, 0x5A, 5) == -1L, "absent");
      check("w16-memchr-zero", MallocOps.memchrOffset(unpinned, 0, 0x5A, 0) == -1L, "zero");

      // Every base alignment 0..64: offset must equal the naive scan.
      for (int base = 0; base <= 64; base++) {
        long expect = naive(pattern, base, 0x5A, 256 - base);
        long u = MallocOps.memchrOffset(unpinned, base, 0x5A, 256 - base);
        long pp = MallocOps.memchrOffset(pinned, base, 0x5A, 256 - base);
        long s = MallocOps.memchrOffset(seg, base, 0x5A, 256 - base);
        long st = MallocOps.memchrOffset(staticAddr, base, 0x5A, 256 - base);
        long na = MallocOps.memchrOffset(nativeAddr, base, 0x5A, 256 - base);
        long bb = MallocOps.memchrOffset(raw, base, 0x5A, 256 - base);
        if (u != expect || pp != expect || s != expect || st != expect || na != expect || bb != expect) {
          check("w16-memchr-align" + base, false,
              "base=" + base + " expect=" + expect + " u=" + u + " p=" + pp + " s=" + s + " st=" + st
                  + " na=" + na + " bb=" + bb);
          return;
        }
      }
      check("w16-memchr-align", true, null);

      // Interior Addr offsets: base relative to the token.
      Addr mid = seg.addr(100);
      check("w16-memchr-mid", MallocOps.memchrOffset(mid, 0, 0x5A, 100) == 27L, "mid");
      Addr statMid = Addr.staticBytes(java.util.Arrays.copyOfRange(pattern, 50, 150));
      check("w16-memchr-statmid", MallocOps.memchrOffset(statMid, 0, 0x5A, 100) == 13L, "statmid");

      // PURE Addr over live native memory (address arithmetic, no owner).
      Addr pure = Addr.pure(seg.baseAddress() + 64);
      check("w16-memchr-pure", MallocOps.memchrOffset(pure, 0, 0x5A, 64) == 0L, "pure");
      check("w16-memchr-pure-absent", MallocOps.memchrOffset(pure, 1, 0x5A, 10) == -1L, "pure absent");

      // Refusals: over-range, negative, null, managed, closed.
      check("w16-memchr-over", refusesMemchr(unpinned, 250, 10), "over-range passed");
      check("w16-memchr-neg", refusesMemchr(unpinned, -1, 10), "negative passed");
      check("w16-memchr-needle-mask",
          MallocOps.memchrOffset(unpinned, 0, 0x15A, 256) == 0L, "mask!=0x5A");
      check("w16-memchr-null", refusesMemchr(null, 0, 10), "null passed");
      check("w16-memchr-managed",
          refusesMemchr(Addr.managedAddr(new Object()), 0, 10), "managed passed");
    } finally {
      seg.close();
    }
    check("w16-memchr-closed", refusesMemchr(seg, 0, 10), "closed passed");
  }

  private static long naive(byte[] pattern, long base, int needle, long len) {
    for (long i = 0; i < len; i++) {
      if ((pattern[(int) (base + i)] & 0xFF) == (needle & 0xFF)) {
        return i;
      }
    }
    return -1L;
  }

  private static boolean refusesMemchr(Object owner, long base, long len) {
    try {
      MallocOps.memchrOffset(owner, base, 0x5A, len);
    } catch (IllegalStateException e) {
      return String.valueOf(e).contains("REFUSED");
    }
    return false;
  }

  // ---------------------------------------------------------- stripe + perf

  /** The thread stripe cache hits on the owning thread. */
  private static void carrierStripe() {
    Object s1 = MallocOps.fastCarrierState();
    Object s2 = MallocOps.fastCarrierState();
    check("w16-stripe-hit", s1 != null && s1 == s2, "stripe miss on owner thread");
  }

  /** Warm ns/op: standard capture vs verified leaf (boxed, unboxed, direct). */
  private static void perf(String lib) throws Throwable {
    System.setProperty("ghcjvm.user.libs", lib);
    Object addPlan = MallocOps.resolveDowncallPlan("w16_add_i64", "int64,int64->int64");
    Object errnoPlan = MallocOps.resolveDowncallPlan("w16_touch_errno", "int64->int64");
    java.lang.invoke.MethodHandles.Lookup lookup = java.lang.invoke.MethodHandles.lookup();
    java.lang.invoke.CallSite direct = FfiDowncallBootstrap.bootstrapPlan2(
        lookup, "w16_add_i64",
        java.lang.invoke.MethodType.methodType(long.class, long.class, long.class),
        "int64,int64->int64");
    java.lang.invoke.MethodHandle dh = direct.getTarget();
    final int warm = 200_000;
    final int n = 500_000;
    long sink = 0;
    for (int i = 0; i < warm; i++) {
      sink += (long) dh.invokeExact(40L, 2L);
    }
    long t0 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      sink += (long) dh.invokeExact(40L, 2L);
    }
    double directNs = (double) (System.nanoTime() - t0) / n;
    for (int i = 0; i < warm; i++) {
      sink += MallocOps.invokeForeignPlan2L(addPlan, "w16_add_i64", "int64,int64->int64", 40L, 2L);
    }
    t0 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      sink += MallocOps.invokeForeignPlan2L(addPlan, "w16_add_i64", "int64,int64->int64", 40L, 2L);
    }
    double leafNs = (double) (System.nanoTime() - t0) / n;
    for (int i = 0; i < warm; i++) {
      sink += MallocOps.invokeForeignPlan1L(errnoPlan, "w16_touch_errno", "int64->int64", 41L);
    }
    t0 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      sink += MallocOps.invokeForeignPlan1L(errnoPlan, "w16_touch_errno", "int64->int64", 41L);
    }
    double captureNs = (double) (System.nanoTime() - t0) / n;
    System.out.println("w16-perf: capture=" + String.format("%.1f", captureNs) + "ns leaf-plan="
        + String.format("%.1f", leafNs) + "ns leaf-direct=" + String.format("%.1f", directNs) + "ns sink=" + sink);
    check("w16-perf-ran", directNs > 0 && leafNs > 0 && captureNs > 0, "non-positive timing");
  }
}
