// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * C {@code malloc/free} pairing over host-managed native segments (INV-HEAP-001).
 *
 * <p>{@code malloc(bytes)} answers {@code ccall unsafe (word64,void#)->addr} with a fresh
 * zero-offset {@link Addr} over {@code new NativeSegment(bytes)} (shared arena, owner-rooted:
 * the segment stays alive exactly while the {@code Addr} is reachable). This is
 * deliberately NOT libc malloc: unfreed memory is reclaimed by the host instead of leaking,
 * which is unobservable except through RSS. A negative {@code bytes} (a huge C {@code
 * size_t} that cannot be represented) is refused loudly, never wrapped. {@code malloc(0)}
 * yields a legal empty segment (target-defined; C leaves it implementation-defined).
 *
 * <p>{@code free(ptr)} answers {@code ccall unsafe (addr,void#)->[]} by closing the owner
 * segment, so use-after-free throws instead of corrupting memory. Faithful C edges: {@code
 * free(NULL)} (Java {@code null} or {@link Addr#nullAddr()}) is a silent no-op. Target-defined
 * leniency: double-free is a silent no-op through the idempotent close (C calls it
 * undefined behavior; this target never makes it memory-unsafe). Freeing a borrowed or
 * non-native {@code Addr} keeps the owner's loud refusal (fail closed on non-malloc
 * pointers). In-flight safe-io leases keep the existing {@link NativeSegment#close} refusal.
 *
 * <p>No errno: neither leg touches {@link DeviceErrno}. No FFM table rows: allocation rides
 * the existing {@link NativeSegment} constructor.
 */
@SuppressWarnings("restricted")
public final class MallocOps {
  private MallocOps() {}

  /**
   * {@code malloc}: a fresh owner-rooted native {@link Addr} over {@code bytes} bytes. See
   * the class note for the negative-size refusal and the {@code malloc(0)} rule.
   */
  public static Addr malloc(long bytes) {
    if (bytes < 0) {
      throw new IllegalStateException("REFUSED: malloc of negative size " + bytes);
    }
    return new NativeSegment(bytes).addr(0);
  }

  /**
   * {@code free}: closes the owner segment of {@code ptr}; {@code null}/{@code nullAddr()}
   * is a silent no-op. See the class note for double-free and non-malloc behavior.
   */
  public static void free(Addr ptr) {
    if (ptr == null || (ptr.profile == Addr.Profile.PURE && ptr.token == 0L)) {
      return;
    }
    if (!(ptr.owner instanceof NativeSegment seg)) {
      throw new IllegalStateException("REFUSED: free of non-native Addr");
    }
    if (seg.isExternalBorrow() && Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      if (seg.isClosed()) {
        return;
      }
      java.lang.foreign.MemorySegment rawSeg = seg.segment();
      if (seg.markClosedExternal() && LIBC_FREE_ADDR != 0L) {
        try {
          java.lang.invoke.MethodHandle mh =
              java.lang.foreign.Linker.nativeLinker()
                  .downcallHandle(
                      java.lang.foreign.MemorySegment.ofAddress(LIBC_FREE_ADDR),
                      java.lang.foreign.FunctionDescriptor.ofVoid(
                          java.lang.foreign.ValueLayout.ADDRESS));
          java.lang.foreign.MemorySegment toFree =
              ptr.token == 0L
                  ? rawSeg
                  : java.lang.foreign.MemorySegment.ofAddress(rawSeg.address() + ptr.token);
          mh.invokeExact(toFree);
        } catch (Throwable t) {
          throw new IllegalStateException("FFI free failed: " + t, t);
        }
      }
      return;
    }
    seg.close();
  }

  private static final java.util.List<java.lang.foreign.SymbolLookup> EMBEDDED_LOOKUPS =
      new java.util.concurrent.CopyOnWriteArrayList<>();
  private static volatile java.util.List<java.lang.foreign.SymbolLookup> cachedUserLookups;

  static void registerEmbeddedLibrary(String entryName, byte[] bytes) {
    if (bytes == null || bytes.length == 0) {
      return;
    }
    String suffix = ".dylib";
    int dot = entryName.lastIndexOf('.');
    if (dot >= 0) {
      suffix = entryName.substring(dot);
    }
    try {
      java.nio.file.Path tmp =
          java.nio.file.Files.createTempFile("ghcjvm-user-cbits-", suffix);
      try {
        java.nio.file.Files.write(tmp, bytes);
        EMBEDDED_LOOKUPS.add(
            java.lang.foreign.SymbolLookup.libraryLookup(
                tmp, java.lang.foreign.Arena.global()));
        cachedUserLookups = null;
      } finally {
        java.nio.file.Files.deleteIfExists(tmp);
      }
    } catch (Throwable t) {
      throw new IllegalStateException(
          "failed to load embedded native library " + entryName + ": " + t, t);
    }
  }
  private static final java.lang.invoke.MethodHandle MH_FFLUSH = initFflush();
  private static final long LIBC_FREE_ADDR = initLibcFreeAddr();

  private static java.lang.invoke.MethodHandle initFflush() {
    try {
      java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          linker.defaultLookup().find("fflush");
      if (sym.isPresent()) {
        return linker.downcallHandle(
            sym.get(),
            java.lang.foreign.FunctionDescriptor.of(
                java.lang.foreign.ValueLayout.JAVA_INT,
                java.lang.foreign.ValueLayout.ADDRESS));
      }
    } catch (Throwable ignored) {
    }
    return null;
  }

  private static long initLibcFreeAddr() {
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("free");
      if (sym.isPresent()) {
        return sym.get().address();
      }
    } catch (Throwable ignored) {
    }
    return 0L;
  }

  private static void flushCStdio() {
    if (MH_FFLUSH != null) {
      try {
        int unused = (int) MH_FFLUSH.invokeExact(java.lang.foreign.MemorySegment.NULL);
      } catch (Throwable ignored) {
      }
    }
  }

  private static java.util.List<java.lang.foreign.SymbolLookup> userLookups() {
    java.util.List<java.lang.foreign.SymbolLookup> cur = cachedUserLookups;
    if (cur != null) {
      return cur;
    }
    synchronized (MallocOps.class) {
      if (cachedUserLookups != null) {
        return cachedUserLookups;
      }
      java.util.List<java.lang.foreign.SymbolLookup> list =
          new java.util.ArrayList<>(EMBEDDED_LOOKUPS);
      String prop = System.getProperty("ghcjvm.user.libs", "");
      if (!prop.isEmpty()) {
        for (String part : prop.split(java.io.File.pathSeparator)) {
          String trimmed = part.trim();
          if (!trimmed.isEmpty()) {
            list.add(
                java.lang.foreign.SymbolLookup.libraryLookup(
                    java.nio.file.Path.of(trimmed), java.lang.foreign.Arena.global()));
          }
        }
      }
      list.add(java.lang.foreign.Linker.nativeLinker().defaultLookup());
      cachedUserLookups = java.util.List.copyOf(list);
      return cachedUserLookups;
    }
  }

  private static String cleanSymbolName(String symbol) {
    String clean = symbol == null ? "" : symbol.trim();
    int sp = clean.lastIndexOf(' ');
    if (sp >= 0) {
      clean = clean.substring(sp + 1).trim();
    }
    if (clean.startsWith("&")) {
      clean = clean.substring(1).trim();
    }
    return clean;
  }

  private static boolean hasDirectSymbol(String symbol) {
    String clean = cleanSymbolName(symbol);
    for (java.lang.foreign.SymbolLookup lookup : userLookups()) {
      if (lookup.find(clean).isPresent()) {
        return true;
      }
    }
    return false;
  }

  private static java.util.Optional<java.lang.foreign.MemorySegment> findSymbolOpt(String symbol) {
    String clean = cleanSymbolName(symbol);
    for (java.lang.foreign.SymbolLookup lookup : userLookups()) {
      java.util.Optional<java.lang.foreign.MemorySegment> found = lookup.find(clean);
      if (found.isPresent()) {
        return found;
      }
    }
    if (clean.startsWith("ghczuwrapperZC")) {
      int lastZc = clean.lastIndexOf("ZC");
      if (lastZc >= 0 && lastZc + 2 < clean.length()) {
        String unwrapped = clean.substring(lastZc + 2).replace("zu", "_");
        for (java.lang.foreign.SymbolLookup lookup : userLookups()) {
          java.util.Optional<java.lang.foreign.MemorySegment> found = lookup.find(unwrapped);
          if (found.isPresent()) {
            return found;
          }
        }
      }
    }
    return java.util.Optional.empty();
  }

  private static java.lang.foreign.MemorySegment findSymbol(String symbol) {
    String clean = cleanSymbolName(symbol);
    return findSymbolOpt(clean)
        .orElseThrow(() -> new IllegalStateException("REFUSED: unresolved C symbol " + clean));
  }

  private static final java.util.concurrent.ConcurrentHashMap<String, Addr> RESOLVED_LABELS =
      new java.util.concurrent.ConcurrentHashMap<>();

  private static final java.util.concurrent.ConcurrentHashMap<String, java.lang.invoke.MethodHandle>
      DOWNCALL_HANDLES = new java.util.concurrent.ConcurrentHashMap<>();

  private static final java.util.concurrent.ConcurrentHashMap<String, Object> FOREIGN_EXPORTS =
      new java.util.concurrent.ConcurrentHashMap<>();

  private record AdjustorEntry(
      Object hptr, String typeDesc, java.lang.foreign.Arena arena, Addr stubAddr) {}

  private static final java.util.concurrent.ConcurrentHashMap<Long, AdjustorEntry> ADJUSTOR_MAP =
      new java.util.concurrent.ConcurrentHashMap<>();

  private static final Info BOXED_WORD_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Types.I#(d)",
          1,
          new byte[] {Abi.REP_WORD},
          new String[] {"int"});

  private static final Info BOXED_PTR_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Ptr.Ptr(d)",
          1,
          new byte[] {Abi.REP_REF},
          new String[] {"addr"});

  private static final ThreadLocal<Scheduler> UPCALL_SCHEDULER =
      ThreadLocal.withInitial(
          () -> {
            Scheduler s = new Scheduler(2);
            try {
              StartupEvents.attach(s);
            } catch (java.io.IOException ignored) {
            }
            return s;
          });

  private static final ThreadLocal<Boolean> IN_C_FINALIZER =
      ThreadLocal.withInitial(() -> Boolean.FALSE);

  private static final java.lang.invoke.MethodHandle MH_HANDLE_UPCALL = initHandleUpcall();

  private static java.lang.invoke.MethodHandle initHandleUpcall() {
    try {
      return java.lang.invoke.MethodHandles.lookup()
          .findStatic(
              MallocOps.class,
              "handleUpcall",
              java.lang.invoke.MethodType.methodType(
                  Object.class, Object.class, boolean.class, String.class, Object[].class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  static void clearForeignExports() {
    FOREIGN_EXPORTS.clear();
    RESOLVED_LABELS.clear();
  }

  static void registerForeignExport(String rawName, Object closure) {
    if (rawName == null || closure == null) {
      return;
    }
    FOREIGN_EXPORTS.put(rawName, closure);
    int lastZc = rawName.lastIndexOf("ZC");
    if (lastZc >= 0 && lastZc + 2 < rawName.length()) {
      String zSuffix = rawName.substring(lastZc + 2);
      FOREIGN_EXPORTS.put(zSuffix, closure);
      String decoded = zDecode(zSuffix);
      FOREIGN_EXPORTS.put(decoded, closure);
      if (decoded.indexOf('\'') >= 0) {
        FOREIGN_EXPORTS.put(decoded.replace('\'', '_'), closure);
      }
    }
  }

  private static String zDecode(String s) {
    StringBuilder out = new StringBuilder(s.length());
    int n = s.length();
    int i = 0;
    while (i < n) {
      char c = s.charAt(i);
      if (c == 'z' && i + 1 < n) {
        char next = s.charAt(i + 1);
        char rep =
            switch (next) {
              case 'z' -> 'z';
              case 'a' -> '&';
              case 'b' -> '|';
              case 'c' -> '^';
              case 'd' -> '$';
              case 'e' -> '=';
              case 'g' -> '>';
              case 'h' -> '#';
              case 'i' -> '.';
              case 'l' -> '<';
              case 'm' -> '-';
              case 'n' -> '!';
              case 'p' -> '+';
              case 'q' -> '\'';
              case 'r' -> '\\';
              case 's' -> '/';
              case 't' -> '*';
              case 'u' -> '_';
              case 'v' -> '%';
              default -> 0;
            };
        if (rep != 0) {
          out.append(rep);
          i += 2;
          continue;
        }
      } else if (c == 'Z' && i + 1 < n) {
        char next = s.charAt(i + 1);
        char rep =
            switch (next) {
              case 'Z' -> 'Z';
              case 'L' -> '(';
              case 'R' -> ')';
              case 'M' -> '[';
              case 'N' -> ']';
              case 'C' -> ':';
              default -> 0;
            };
        if (rep != 0) {
          out.append(rep);
          i += 2;
          continue;
        }
      }
      out.append(c);
      i++;
    }
    return out.toString();
  }

  private static Object lookupForeignExport(String cleanSym) {
    return FOREIGN_EXPORTS.get(cleanSym);
  }

  public static int checkPostCall(Fiber f) {
    if (f != null) {
      if (f.raised != null) {
        return Abi.RAISE;
      }
      if (f.scheduler != null && f.scheduler.exitRequest != null) {
        return Abi.EXIT_REQUEST;
      }
    }
    return 0;
  }

  /**
   * Resolve a C function/data label ({@code foreign import ccall "&sym"}) to a
   * native {@link Addr}.
   */
  public static Addr resolveLabel(String symbol) {
    return RESOLVED_LABELS.computeIfAbsent(
        symbol,
        s -> {
          String clean = cleanSymbolName(s);
          java.util.Optional<java.lang.foreign.MemorySegment> opt = findSymbolOpt(clean);
          if (opt.isPresent()) {
            java.lang.foreign.MemorySegment seg = opt.get().reinterpret(Long.MAX_VALUE);
            return NativeSegment.borrowExternal(seg).addr(0);
          }
          if ("freeHaskellFunctionPtr".equals(clean)) {
            return freeHaskellFunctionPtrStub();
          }
          if (lookupForeignExport(clean) != null) {
            throw new IllegalStateException(
                "REFUSED: foreign label &"
                    + clean
                    + " names a Haskell foreign export without a compiled C stub ABI");
          }
          if (clean.startsWith("zd")) {
            return Addr.nullAddr();
          }
          java.lang.foreign.MemorySegment seg = findSymbol(s).reinterpret(Long.MAX_VALUE);
          return NativeSegment.borrowExternal(seg).addr(0);
        });
  }

  private static volatile Addr cachedFreeHaskellFunctionPtrStub;

  private static Addr freeHaskellFunctionPtrStub() {
    Addr stub = cachedFreeHaskellFunctionPtrStub;
    if (stub != null) {
      return stub;
    }
    synchronized (MallocOps.class) {
      stub = cachedFreeHaskellFunctionPtrStub;
      if (stub != null) {
        return stub;
      }
      try {
        java.lang.invoke.MethodHandle mh =
            java.lang.invoke.MethodHandles.lookup()
                .findStatic(
                    MallocOps.class,
                    "freeAdjustorRawAddr",
                    java.lang.invoke.MethodType.methodType(void.class, long.class));
        java.lang.foreign.FunctionDescriptor desc =
            java.lang.foreign.FunctionDescriptor.ofVoid(
                java.lang.foreign.ValueLayout.JAVA_LONG);
        java.lang.foreign.MemorySegment seg =
            java.lang.foreign.Linker.nativeLinker()
                .upcallStub(mh, desc, java.lang.foreign.Arena.global());
        stub = NativeSegment.borrowExternal(seg.reinterpret(Long.MAX_VALUE)).addr(0);
        cachedFreeHaskellFunctionPtrStub = stub;
        return stub;
      } catch (ReflectiveOperationException e) {
        throw new IllegalStateException(e);
      }
    }
  }

  private static java.lang.foreign.MemorySegment toNativeAddress(Object arg) {
    if (arg == null) {
      return java.lang.foreign.MemorySegment.NULL;
    }
    if (arg instanceof Addr a) {
      if (a.profile == Addr.Profile.PURE) {
        if (a.token == 0L) {
          return java.lang.foreign.MemorySegment.NULL;
        }
        return java.lang.foreign.MemorySegment.ofAddress(a.token);
      }
      if (a.profile == Addr.Profile.STATIC && a.owner instanceof byte[] bytes) {
        NativeSegment copy = NativeSegment.readOnlyCString(bytes);
        return copy.segment().asSlice(a.token);
      }
      if (a.owner instanceof NativeSegment ns) {
        java.lang.foreign.MemorySegment base = ns.segment();
        return a.token == 0L
            ? base
            : java.lang.foreign.MemorySegment.ofAddress(base.address() + a.token);
      }
      throw new IllegalStateException("REFUSED: unsupported Addr carrier for FFI");
    }
    if (arg instanceof ByteArray ba) {
      java.nio.ByteBuffer buf = ba.pin();
      return java.lang.foreign.MemorySegment.ofBuffer(buf);
    }
    if (arg instanceof HsArray arr) {
      int n = arr.length();
      java.lang.foreign.MemorySegment seg =
          java.lang.foreign.Arena.ofAuto().allocate(Math.max(8L, (long) n * 8L), 8L);
      Object first = n > 0 ? arr.read(0) : null;
      for (int i = 0; i < n; i++) {
        Object elem = arr.read(i);
        long word;
        if (elem == null) {
          word = 0L;
        } else if (elem == first) {
          word = 0x1000_0000L | (System.identityHashCode(first) & 0xffff_ffffL);
        } else {
          word = ((long) (i + 2) << 32) | (System.identityHashCode(elem) & 0xffff_ffffL);
        }
        seg.set(java.lang.foreign.ValueLayout.JAVA_LONG, (long) i * 8L, word);
      }
      return seg;
    }
    throw new IllegalStateException("REFUSED: unsupported pointer argument for FFI: " + arg);
  }

  private static String readCStringArg(Object arg) {
    if (arg instanceof Addr a) {
      if (a.profile == Addr.Profile.STATIC && a.owner instanceof byte[] bytes) {
        int start = (int) a.token;
        int end = start;
        while (end < bytes.length && bytes[end] != 0) {
          end++;
        }
        return new String(bytes, start, end - start, java.nio.charset.StandardCharsets.UTF_8);
      }
      if (a.owner instanceof NativeSegment ns) {
        java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
        long off = a.token;
        long max = ns.byteSize();
        while (off < max) {
          byte b = ns.getByte(off++);
          if (b == 0) {
            break;
          }
          out.write(b);
        }
        return out.toString(java.nio.charset.StandardCharsets.UTF_8);
      }
    }
    return "";
  }

  /**
   * Invoke a C finalizer registered via {@code addCFinalizerToWeak#} when user
   * FFI is enabled (`-Dghcjvm.allowUserFfi=true`).
   */
  static void invokeCFinalizer(Addr fp, Addr ptr, long flag, Addr env) {
    java.lang.foreign.MemorySegment fnSeg = toNativeAddress(fp);
    if (fnSeg.equals(java.lang.foreign.MemorySegment.NULL)) {
      return;
    }
    if (LIBC_FREE_ADDR != 0L && fnSeg.address() == LIBC_FREE_ADDR) {
      if (ptr == null || (ptr.profile == Addr.Profile.PURE && ptr.token == 0L)) {
        return;
      }
      if (ptr.owner instanceof NativeSegment seg && seg.segment().address() + ptr.token == 0L) {
        return;
      }
      try {
        free(ptr);
        return;
      } catch (RuntimeException ignored) {
        // Fall through to native free if not an arena-owned segment.
      }
    }
    java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
    Boolean prevInCFinalizer = IN_C_FINALIZER.get();
    IN_C_FINALIZER.set(Boolean.TRUE);
    try {
      if (flag == 0L) {
        java.lang.invoke.MethodHandle mh =
            linker.downcallHandle(
                fnSeg,
                java.lang.foreign.FunctionDescriptor.ofVoid(
                    java.lang.foreign.ValueLayout.ADDRESS));
        mh.invokeExact(toNativeAddress(ptr));
      } else {
        java.lang.invoke.MethodHandle mh =
            linker.downcallHandle(
                fnSeg,
                java.lang.foreign.FunctionDescriptor.ofVoid(
                    java.lang.foreign.ValueLayout.ADDRESS,
                    java.lang.foreign.ValueLayout.ADDRESS));
        mh.invokeExact(toNativeAddress(env), toNativeAddress(ptr));
      }
      flushCStdio();
    } catch (Throwable t) {
      throw new IllegalStateException("FFI C finalizer failed: " + t, t);
    } finally {
      IN_C_FINALIZER.set(prevInCFinalizer);
    }
  }

  private static java.lang.foreign.MemoryLayout layoutForRep(String rep, int gpIndex) {
    return switch (rep) {
      case "int", "word", "int64", "word64" -> java.lang.foreign.ValueLayout.JAVA_LONG;
      case "int32", "word32" -> java.lang.foreign.ValueLayout.JAVA_INT;
      case "int16" -> java.lang.foreign.ValueLayout.JAVA_SHORT;
      case "word16" -> java.lang.foreign.ValueLayout.JAVA_CHAR;
      case "int8" -> java.lang.foreign.ValueLayout.JAVA_BYTE;
      case "word8" ->
          gpIndex >= 0 && gpIndex < 8
              ? java.lang.foreign.ValueLayout.JAVA_CHAR
              : java.lang.foreign.ValueLayout.JAVA_BYTE;
      case "float" -> java.lang.foreign.ValueLayout.JAVA_FLOAT;
      case "double" -> java.lang.foreign.ValueLayout.JAVA_DOUBLE;
      case "addr", "unlifted" -> java.lang.foreign.ValueLayout.ADDRESS;
      default -> throw new IllegalStateException("REFUSED: unsupported FFI rep " + rep);
    };
  }

  private static Object convertArgForRep(
      String rep, int gpIndex, Object raw, java.util.List<ByteArray> pinnedTemp) {
    return switch (rep) {
      case "int", "word", "int64", "word64" -> ((Number) raw).longValue();
      case "int32", "word32" -> (int) ((Number) raw).longValue();
      case "int16" -> (short) ((Number) raw).longValue();
      case "word16" -> (char) (((Number) raw).longValue() & 0xffffL);
      case "int8" -> (byte) ((Number) raw).longValue();
      case "word8" -> {
        if (gpIndex >= 0 && gpIndex < 8) {
          yield Character.valueOf((char) (((Number) raw).longValue() & 0xffL));
        } else {
          yield Byte.valueOf((byte) ((Number) raw).longValue());
        }
      }
      case "float" -> Float.intBitsToFloat((int) ((Number) raw).longValue());
      case "double" -> Double.longBitsToDouble(((Number) raw).longValue());
      case "addr", "unlifted" -> {
        if (raw instanceof ByteArray ba && !ba.isFrozen() && !ba.isPinned()) {
          pinnedTemp.add(ba);
        }
        yield toNativeAddress(raw);
      }
      default -> throw new IllegalStateException("REFUSED: unsupported FFI arg rep " + rep);
    };
  }

  private static Object convertResultForRep(String rep, Object res) {
    return switch (rep) {
      case "void" -> null;
      case "int", "word", "int64", "word64" -> ((Number) res).longValue();
      case "int32" -> (long) ((Number) res).intValue();
      case "word32" -> Integer.toUnsignedLong(((Number) res).intValue());
      case "int16" -> (long) ((Number) res).shortValue();
      case "word16" ->
          res instanceof Character ch
              ? (long) ch.charValue()
              : (long) (((Number) res).shortValue() & 0xffff);
      case "int8" -> (long) ((Number) res).byteValue();
      case "word8" ->
          res instanceof Character ch
              ? (long) (ch.charValue() & 0xff)
              : (long) (((Number) res).byteValue() & 0xff);
      case "float" -> (long) Float.floatToRawIntBits(((Number) res).floatValue()) & 0xffffffffL;
      case "double" -> Double.doubleToRawLongBits(((Number) res).doubleValue());
      case "addr" -> {
        java.lang.foreign.MemorySegment seg = (java.lang.foreign.MemorySegment) res;
        if (seg == null || seg.equals(java.lang.foreign.MemorySegment.NULL)) {
          yield Addr.nullAddr();
        }
        yield NativeSegment.borrowExternal(seg.reinterpret(Long.MAX_VALUE)).addr(0);
      }
      default -> throw new IllegalStateException("REFUSED: unsupported FFI result rep " + rep);
    };
  }

  /**
   * Generic FFM downcall entrypoint for opt-in user C FFI (`-Dghcjvm.allowUserFfi=true`).
   * {@code sig} has the form {@code "arg1,arg2->res"} (e.g. {@code "double->double"} or
   * {@code "addr,int32->void"}).
   */
  public static Object invokeForeign(String symbol, String sig, Object[] args) {
    String cleanSym = cleanSymbolName(symbol);
    switch (cleanSym) {
      case "rts_getThreadId" -> {
        if (args.length >= 1 && args[0] instanceof ThreadId tid) {
          return tid.id;
        }
        if (args.length >= 1 && args[0] instanceof Fiber f) {
          return (long) f.id;
        }
        return 0L;
      }
      case "cmp_thread" -> {
        long a =
            args.length >= 1 && args[0] instanceof ThreadId ta
                ? ta.id
                : (args.length >= 1 && args[0] instanceof Fiber fa ? (long) fa.id : 0L);
        long b =
            args.length >= 2 && args[1] instanceof ThreadId tb
                ? tb.id
                : (args.length >= 2 && args[1] instanceof Fiber fb ? (long) fb.id : 0L);
        return (long) Long.compare(a, b);
      }
      case "eq_thread" -> {
        long a =
            args.length >= 1 && args[0] instanceof ThreadId ta
                ? ta.id
                : (args.length >= 1 && args[0] instanceof Fiber fa ? (long) fa.id : 0L);
        long b =
            args.length >= 2 && args[1] instanceof ThreadId tb
                ? tb.id
                : (args.length >= 2 && args[1] instanceof Fiber fb ? (long) fb.id : 0L);
        return a == b ? 1L : 0L;
      }
      case "rts_enableThreadAllocationLimit" -> {
        if (args.length >= 1 && args[0] instanceof ThreadId tid) {
          tid.fiber.allocLimitEnabled = true;
        } else if (args.length >= 1 && args[0] instanceof Fiber f) {
          f.allocLimitEnabled = true;
        }
        return null;
      }
      case "rts_disableThreadAllocationLimit" -> {
        if (args.length >= 1 && args[0] instanceof ThreadId tid) {
          tid.fiber.allocLimitEnabled = false;
        } else if (args.length >= 1 && args[0] instanceof Fiber f) {
          f.allocLimitEnabled = false;
        }
        return null;
      }
      case "getNumberOfProcessors" -> {
        return 1L;
      }
      case "setNumCapabilities" -> {
        return null;
      }
      case "lockFile" -> {
        return 0L;
      }
      case "unlockFile" -> {
        return 0L;
      }
      case "__hscore_bufsiz" -> {
        return 1024L;
      }
      case "__hscore_f_getfl" -> {
        return 3L;
      }
      case "__hscore_f_setfl" -> {
        return 4L;
      }
      case "__hscore_f_setfd" -> {
        return 2L;
      }
      case "__hscore_fd_cloexec" -> {
        return 1L;
      }
      case "__hscore_sizeof_stat" -> {
        return 144L;
      }
      case "__hscore_st_dev" -> {
        return (long)
            toNativeAddress(args[0])
                .reinterpret(144)
                .get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0);
      }
      case "__hscore_st_mode" -> {
        return (long)
            (toNativeAddress(args[0])
                    .reinterpret(144)
                    .get(java.lang.foreign.ValueLayout.JAVA_SHORT_UNALIGNED, 4)
                & 0xffff);
      }
      case "__hscore_st_ino" -> {
        return toNativeAddress(args[0])
            .reinterpret(144)
            .get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 8);
      }
      case "__hscore_st_mtime" -> {
        return toNativeAddress(args[0])
            .reinterpret(144)
            .get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 48);
      }
      case "__hscore_st_size" -> {
        return toNativeAddress(args[0])
            .reinterpret(144)
            .get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 96);
      }
      case "__hscore_get_errno" -> {
        Object errPtr = invokeForeign("__error", "-> addr", new Object[0]);
        return (long)
            toNativeAddress(errPtr)
                .reinterpret(4)
                .get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0);
      }
      case "__hscore_set_errno" -> {
        Object errPtr = invokeForeign("__error", "-> addr", new Object[0]);
        toNativeAddress(errPtr)
            .reinterpret(4)
            .set(
                java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED,
                0,
                (int) ((Number) args[0]).longValue());
        return null;
      }
      case "__hscore_open" -> symbol = cleanSym = "open";
      case "__hscore_fstat" -> symbol = cleanSym = "fstat";
      case "__hscore_stat" -> symbol = cleanSym = "stat";
      case "__hscore_lstat" -> symbol = cleanSym = "lstat";
      case "__hscore_ftruncate" -> symbol = cleanSym = "ftruncate";
      case "__hscore_o_nonblock" -> {
        return 4L;
      }
      case "__hscore_o_rdonly" -> {
        return 0L;
      }
      case "__hscore_o_wronly" -> {
        return 1L;
      }
      case "__hscore_o_rdwr" -> {
        return 2L;
      }
      case "__hscore_o_append" -> {
        return 8L;
      }
      case "__hscore_o_creat" -> {
        return 0x200L;
      }
      case "__hscore_o_trunc" -> {
        return 0x400L;
      }
      case "__hscore_o_excl" -> {
        return 0x800L;
      }
      case "__hscore_o_noctty" -> {
        return 0x20000L;
      }
      case "__hscore_o_binary" -> {
        return 0L;
      }
      case "rts_isThreaded" -> {
        return 1L;
      }
      case "rintDouble" -> {
        double v = Double.longBitsToDouble(((Number) args[0]).longValue());
        return Double.doubleToRawLongBits(Math.rint(v));
      }
      case "rintFloat" -> {
        float v = Float.intBitsToFloat((int) ((Number) args[0]).longValue());
        return (long) Float.floatToRawIntBits((float) Math.rint(v)) & 0xffffffffL;
      }
      case "debugBelch2" -> {
        if (args.length >= 2) {
          String fmt = readCStringArg(args[0]);
          String msg = readCStringArg(args[1]);
          String out = fmt.contains("%s") ? fmt.replace("%s", msg) : msg;
          System.err.print(out);
          System.err.flush();
        }
        return null;
      }
      case "createAdjustor" -> {
        Object hptr = args.length >= 4 ? args[1] : args[0];
        Object typeStrArg = args.length >= 4 ? args[3] : args[2];
        return createAdjustorStub(hptr, typeStrArg);
      }
      case "freeHaskellFunctionPtr" -> {
        if (args.length >= 1 && args[0] instanceof Addr fp) {
          freeAdjustorStub(fp);
        }
        return null;
      }
      default -> {}
    }
    int arrow = sig.indexOf("->");
    if (arrow < 0) {
      throw new IllegalStateException("REFUSED: malformed FFI signature " + sig);
    }
    String argPart = sig.substring(0, arrow).trim();
    String resRep = sig.substring(arrow + 2).trim();
    String[] rawArgReps = argPart.isEmpty() ? new String[0] : argPart.split(",");
    boolean isDynamic = "<dynamic>".equals(symbol);
    int startIdx = isDynamic ? 1 : 0;
    int arity = rawArgReps.length - startIdx;
    java.lang.foreign.MemorySegment targetSeg;
    if (isDynamic) {
      targetSeg = toNativeAddress(args[0]);
      AdjustorEntry adj = ADJUSTOR_MAP.get(targetSeg.address());
      if (adj != null) {
        return invokeForeignExport(
            StablePtrOps.deRef(adj.hptr()), rawArgReps, startIdx, resRep, args);
      }
    } else {
      java.util.Optional<java.lang.foreign.MemorySegment> opt = findSymbolOpt(cleanSym);
      if (opt.isPresent()) {
        targetSeg = opt.get();
      } else {
        Object exportClosure = lookupForeignExport(cleanSym);
        if (exportClosure != null) {
          return invokeForeignExport(exportClosure, rawArgReps, startIdx, resRep, args);
        }
        throw new IllegalStateException("REFUSED: unresolved C symbol " + cleanSym);
      }
    }
    boolean isCapiPrintf =
        !isDynamic
            && ((symbol.startsWith("ghczuwrapperZC")
                    && !hasDirectSymbol(symbol)
                    && (symbol.endsWith("ZCprintf")
                        || symbol.endsWith("ZCwprintf")
                        || symbol.endsWith("ZCfprintf")
                        || symbol.endsWith("ZCsprintf")
                        || symbol.endsWith("ZCsnprintf")
                        || symbol.endsWith("ZCfcntl"))
                    && arity >= 1)
                || (("open".equals(symbol) || "fcntl".equals(symbol)) && arity >= 3));
    final int varargStart =
        (symbol.endsWith("ZCfprintf")
                    || symbol.endsWith("ZCsprintf")
                    || symbol.endsWith("ZCfcntl")
                    || "open".equals(symbol)
                    || "fcntl".equals(symbol))
                && arity >= 2
            ? 2
            : (symbol.endsWith("ZCsnprintf") && arity >= 3 ? 3 : 1);
    java.lang.foreign.MemoryLayout[] paramLayouts = new java.lang.foreign.MemoryLayout[arity];
    int[] gpIndices = new int[arity];
    int gpCount = 0;
    for (int i = 0; i < arity; i++) {
      String rep = rawArgReps[startIdx + i];
      if (isCapiPrintf && i >= varargStart) {
        rep =
            switch (rep) {
              case "int8", "word8", "int16", "word16" -> "int32";
              case "float" -> "double";
              default -> rep;
            };
      }
      boolean isFp = "float".equals(rep) || "double".equals(rep);
      gpIndices[i] = isFp ? -1 : gpCount++;
      paramLayouts[i] = layoutForRep(rep, gpIndices[i]);
    }
    java.lang.foreign.FunctionDescriptor desc =
        "void".equals(resRep)
            ? java.lang.foreign.FunctionDescriptor.ofVoid(paramLayouts)
            : java.lang.foreign.FunctionDescriptor.of(layoutForRep(resRep, -1), paramLayouts);
    java.lang.invoke.MethodHandle mh;
    if (isDynamic) {
      mh = java.lang.foreign.Linker.nativeLinker().downcallHandle(targetSeg, desc);
    } else {
      mh =
          DOWNCALL_HANDLES.computeIfAbsent(
              symbol + ":" + sig,
              k ->
                  isCapiPrintf
                      ? java.lang.foreign.Linker.nativeLinker()
                          .downcallHandle(
                              targetSeg,
                              desc,
                              java.lang.foreign.Linker.Option.firstVariadicArg(varargStart))
                      : java.lang.foreign.Linker.nativeLinker().downcallHandle(targetSeg, desc));
    }
    java.util.List<ByteArray> pinnedTemp = new java.util.ArrayList<>();
    Object[] callArgs = new Object[arity];
    for (int i = 0; i < arity; i++) {
      String rep = rawArgReps[startIdx + i];
      if (isCapiPrintf && i >= varargStart) {
        callArgs[i] =
            switch (rep) {
              case "int8" -> Integer.valueOf((byte) ((Number) args[startIdx + i]).longValue());
              case "word8" ->
                  Integer.valueOf((int) (((Number) args[startIdx + i]).longValue() & 0xffL));
              case "int16" -> Integer.valueOf((short) ((Number) args[startIdx + i]).longValue());
              case "word16" ->
                  Integer.valueOf((int) (((Number) args[startIdx + i]).longValue() & 0xffffL));
              case "float" ->
                  Double.valueOf(
                      Float.intBitsToFloat((int) ((Number) args[startIdx + i]).longValue()));
              default ->
                  convertArgForRep(rep, gpIndices[i], args[startIdx + i], pinnedTemp);
            };
      } else {
        callArgs[i] =
            convertArgForRep(rep, gpIndices[i], args[startIdx + i], pinnedTemp);
      }
    }
    try {
      Object res = mh.invokeWithArguments(callArgs);
      flushCStdio();
      Object conv = convertResultForRep(resRep, res);
      Fiber curFiber = DeviceErrno.BOUND.get();
      if (curFiber != null
          && (curFiber.raised != null
              || (curFiber.scheduler != null && curFiber.scheduler.exitRequest != null))) {
        return conv;
      }
      if (conv instanceof Long lv && lv == -1L) {
        Object errPtr = invokeForeign("__error", "-> addr", new Object[0]);
        int err =
            toNativeAddress(errPtr)
                .reinterpret(4)
                .get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0);
        if (err != 0) {
          DeviceErrno.set(err);
        }
      } else if (!"__error".equals(symbol)
          && "addr".equals(resRep)
          && conv instanceof Addr a
          && a.profile == Addr.Profile.PURE
          && a.token == 0L) {
        Object errPtr = invokeForeign("__error", "-> addr", new Object[0]);
        int err =
            toNativeAddress(errPtr)
                .reinterpret(4)
                .get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0);
        if (err != 0) {
          DeviceErrno.set(err);
        }
      }
      return conv;
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    } finally {
      for (ByteArray ba : pinnedTemp) {
        try {
          ba.unpin();
        } catch (RuntimeException ignored) {
        }
      }
    }
  }

  private static Addr createAdjustorStub(Object hptr, Object typeStrArg) {
    String typeDesc = readCStringArg(typeStrArg);
    if (typeDesc == null || typeDesc.isEmpty()) {
      typeDesc = "v";
    }
    java.lang.foreign.Arena arena = java.lang.foreign.Arena.ofShared();
    Addr stubAddr = allocateUpcallStubInArena(hptr, true, typeDesc, arena);
    long rawAddr = toNativeAddress(stubAddr).address();
    if (rawAddr != 0L) {
      ADJUSTOR_MAP.put(rawAddr, new AdjustorEntry(hptr, typeDesc, arena, stubAddr));
    }
    return stubAddr;
  }

  private static void freeAdjustorStub(Addr fp) {
    freeAdjustorRawAddr(toNativeAddress(fp).address());
  }

  @SuppressWarnings("unused")
  private static void freeAdjustorRawAddr(long rawAddr) {
    if (rawAddr == 0L) {
      return;
    }
    AdjustorEntry entry = ADJUSTOR_MAP.remove(rawAddr);
    if (entry != null) {
      try {
        StablePtrOps.free(entry.hptr());
      } catch (RuntimeException ignored) {
      }
      try {
        entry.arena().close();
      } catch (RuntimeException ignored) {
      }
    }
  }

  private static Addr allocateUpcallStub(
      Object closureOrHptr, boolean isStablePtr, String typeDesc) {
    return allocateUpcallStubInArena(
        closureOrHptr, isStablePtr, typeDesc, java.lang.foreign.Arena.global());
  }

  private static java.lang.foreign.MemoryLayout layoutForTypeChar(char c) {
    return switch (c) {
      case 'L', 'l', 'p' -> java.lang.foreign.ValueLayout.JAVA_LONG;
      case 'W', 'w' -> java.lang.foreign.ValueLayout.JAVA_INT;
      case 'S' -> java.lang.foreign.ValueLayout.JAVA_SHORT;
      case 's' -> java.lang.foreign.ValueLayout.JAVA_CHAR;
      case 'B', 'b' -> java.lang.foreign.ValueLayout.JAVA_BYTE;
      case 'f' -> java.lang.foreign.ValueLayout.JAVA_FLOAT;
      case 'd' -> java.lang.foreign.ValueLayout.JAVA_DOUBLE;
      default -> java.lang.foreign.ValueLayout.JAVA_LONG;
    };
  }

  private static Addr allocateUpcallStubInArena(
      Object closureOrHptr,
      boolean isStablePtr,
      String typeDesc,
      java.lang.foreign.Arena arena) {
    char retChar = typeDesc.isEmpty() ? 'v' : typeDesc.charAt(0);
    String argChars = typeDesc.length() > 1 ? typeDesc.substring(1) : "";
    int arity = argChars.length();
    java.lang.foreign.MemoryLayout[] paramLayouts = new java.lang.foreign.MemoryLayout[arity];
    for (int i = 0; i < arity; i++) {
      paramLayouts[i] = layoutForTypeChar(argChars.charAt(i));
    }
    java.lang.foreign.FunctionDescriptor desc =
        retChar == 'v'
            ? java.lang.foreign.FunctionDescriptor.ofVoid(paramLayouts)
            : java.lang.foreign.FunctionDescriptor.of(layoutForTypeChar(retChar), paramLayouts);
    java.lang.invoke.MethodHandle bound =
        java.lang.invoke.MethodHandles.insertArguments(
            MH_HANDLE_UPCALL, 0, closureOrHptr, isStablePtr, typeDesc);
    java.lang.invoke.MethodHandle target =
        bound.asCollector(Object[].class, arity).asType(desc.toMethodType());
    java.lang.foreign.MemorySegment stub =
        java.lang.foreign.Linker.nativeLinker().upcallStub(target, desc, arena);
    return NativeSegment.borrowExternal(stub.reinterpret(Long.MAX_VALUE)).addr(0);
  }

  @SuppressWarnings("unused")
  private static Object handleUpcall(
      Object closureOrHptr, boolean isStablePtr, String typeDesc, Object[] rawArgs) {
    Object closure = isStablePtr ? StablePtrOps.deRef(closureOrHptr) : closureOrHptr;
    char retChar = typeDesc.isEmpty() ? 'v' : typeDesc.charAt(0);
    String argChars = typeDesc.length() > 1 ? typeDesc.substring(1) : "";
    int arity = Math.min(argChars.length(), rawArgs == null ? 0 : rawArgs.length);
    Object[] boxedArgs = new Object[arity];
    for (int i = 0; i < arity; i++) {
      char c = argChars.charAt(i);
      Object raw = rawArgs[i];
      if (c == 'p') {
        long addrBits = ((Number) raw).longValue();
        Addr ptrAddr =
            addrBits == 0L
                ? Addr.nullAddr()
                : NativeSegment.borrowExternal(
                        java.lang.foreign.MemorySegment.ofAddress(addrBits)
                            .reinterpret(Long.MAX_VALUE))
                    .addr(0);
        boxedArgs[i] = new Con.R1(BOXED_PTR_INFO, ptrAddr);
      } else {
        long wordBits =
            switch (c) {
              case 'L', 'l' -> ((Number) raw).longValue();
              case 'W' -> (long) ((Number) raw).intValue();
              case 'w' -> Integer.toUnsignedLong(((Number) raw).intValue());
              case 'S' -> (long) ((Number) raw).shortValue();
              case 's' ->
                  raw instanceof Character ch
                      ? (long) ch.charValue()
                      : (long) (((Number) raw).shortValue() & 0xffff);
              case 'B' -> (long) ((Number) raw).byteValue();
              case 'b' -> (long) (((Number) raw).byteValue() & 0xff);
              case 'f' ->
                  (long) Float.floatToRawIntBits(((Number) raw).floatValue()) & 0xffff_ffffL;
              case 'd' -> Double.doubleToRawLongBits(((Number) raw).doubleValue());
              default -> ((Number) raw).longValue();
            };
        boxedArgs[i] = new Con.W1(BOXED_WORD_INFO, wordBits);
      }
    }
    Object resClosure = evalUpcallClosure(closure, boxedArgs);
    long outBits = unboxUpcallWord(resClosure);
    return switch (retChar) {
      case 'v' -> null;
      case 'L', 'l', 'p' -> Long.valueOf(outBits);
      case 'W', 'w' -> Integer.valueOf((int) outBits);
      case 'S' -> Short.valueOf((short) outBits);
      case 's' -> Character.valueOf((char) outBits);
      case 'B', 'b' -> Byte.valueOf((byte) outBits);
      case 'f' -> Float.valueOf(Float.intBitsToFloat((int) outBits));
      case 'd' -> Double.valueOf(Double.longBitsToDouble(outBits));
      default -> Long.valueOf(outBits);
    };
  }

  private static Object invokeForeignExport(
      Object exportClosure, String[] rawArgReps, int startIdx, String resRep, Object[] args) {
    int arity = rawArgReps.length - startIdx;
    Object[] boxedArgs = new Object[arity];
    for (int i = 0; i < arity; i++) {
      String rep = rawArgReps[startIdx + i].trim();
      Object raw = args[startIdx + i];
      if ("addr".equals(rep) || "unlifted".equals(rep)) {
        Addr ptrAddr = raw instanceof Addr a ? a : Addr.nullAddr();
        boxedArgs[i] = new Con.R1(BOXED_PTR_INFO, ptrAddr);
      } else {
        long wordBits = raw instanceof Number num ? num.longValue() : 0L;
        boxedArgs[i] = new Con.W1(BOXED_WORD_INFO, wordBits);
      }
    }
    Object resClosure = evalUpcallClosure(exportClosure, boxedArgs);
    flushCStdio();
    if ("void".equals(resRep)) {
      return null;
    }
    if ("addr".equals(resRep)) {
      if (resClosure instanceof Con.R1 r1) {
        if (r1.r0 instanceof Addr a) {
          return a;
        }
        if (r1.r0 instanceof StableTable.StablePtr sp) {
          return Addr.pure(sp.id);
        }
      }
      long bits = unboxUpcallWord(resClosure);
      return bits == 0L
          ? Addr.nullAddr()
          : NativeSegment.borrowExternal(
                  java.lang.foreign.MemorySegment.ofAddress(bits).reinterpret(Long.MAX_VALUE))
              .addr(0);
    }
    return Long.valueOf(unboxUpcallWord(resClosure));
  }

  private static long unboxUpcallWord(Object resClosure) {
    if (resClosure instanceof Con.W1 w1) {
      return w1.w0;
    }
    if (resClosure instanceof Con.R1 r1) {
      if (r1.r0 instanceof Addr a) {
        return toNativeAddress(a).address();
      }
      if (r1.r0 instanceof StableTable.StablePtr sp) {
        return sp.id;
      }
    }
    if (resClosure instanceof Con.C0 c0 && c0.info != null && c0.info.tag >= 1) {
      return (long) (c0.info.tag - 1);
    }
    return 0L;
  }

  /**
   * Evaluate a foreign callback ({@code foreign import "wrapper"} adjustor or
   * {@code foreign export ccall}) under the {@code INV-FFI-002} contract:
   * <ul>
   *   <li><b>Root &amp; lifetime registration:</b> {@code wrapper} adjustors hold a
   *       registered {@code StablePtr} in {@link #ADJUSTOR_MAP} backed by an
   *       explicit {@link java.lang.foreign.Arena} until {@code freeHaskellFunPtr};
   *       {@code foreign export} closures are registered in {@link #FOREIGN_EXPORTS}
   *       from link-time CAF roots.</li>
   *   <li><b>Bound-thread &amp; masking contract:</b> the callback fiber starts
   *       {@link Abi#UNMASKED} (matching GHC {@code rts_evalIO} /
   *       {@code createIOThread}), is bound to the calling OS carrier thread via
   *       {@link DeviceErrno#bindFiber(Fiber)} for the duration of the upcall,
   *       and restores the enclosing bound fiber and removes the completed
   *       upcall fiber from the scheduler registry in {@code finally}.</li>
   * </ul>
   */
  private static Object evalUpcallClosure(Object closure, Object[] boxedArgs) {
    Fiber callingFiber = DeviceErrno.BOUND.get();
    Scheduler subSched = UPCALL_SCHEDULER.get();
    if (callingFiber != null && callingFiber.scheduler != null) {
      subSched.programName = callingFiber.scheduler.programName;
    } else if (subSched.programName == null) {
      subSched.programName = Main.activeProgramName != null ? Main.activeProgramName : "ghc-jvm";
    }
    if (Boolean.TRUE.equals(IN_C_FINALIZER.get())) {
      String prog = subSched.programName != null ? subSched.programName : "ghc-jvm";
      flushCStdio();
      System.out.flush();
      System.err.println(
          prog
              + ": error: a C finalizer called back into Haskell.\n"
              + "   This was previously allowed, but is disallowed in GHC 6.10.2 and later.\n"
              + "   To create finalizers that may call back into Haskell, use\n"
              + "   Foreign.Concurrent.newForeignPtr instead of Foreign.newForeignPtr.");
      System.err.flush();
      System.exit(1);
    }
    Fiber sub = subSched.newUpcallFiber();
    Fiber prevBound = DeviceErrno.bindFiber(sub);
    try {
      Object val = closure;
      if (val instanceof Info info && info.kind == Abi.FUNCTION) {
        val = Pap.ofFunction(info);
      }
      if (val instanceof Thunk || val instanceof ApStack) {
        int rc = forceThunk(sub, subSched, val);
        if (rc != Abi.DONE) {
          propagateSubAbort(sub, subSched, callingFiber);
          return null;
        }
        val = sub.r[0];
      }
      for (Object arg : boxedArgs) {
        if (val instanceof Info info && info.kind == Abi.FUNCTION) {
          val = Pap.ofFunction(info);
        }
        sub.pushInfo(Stop.frame(0, 1));
        int st = Apply.applyRef(sub, val, arg);
        int rc = runApplyStatus(sub, subSched, st);
        if (rc != Abi.DONE) {
          propagateSubAbort(sub, subSched, callingFiber);
          return null;
        }
        val = sub.r[0];
      }
      if (val instanceof Thunk || val instanceof ApStack) {
        int rc = forceThunk(sub, subSched, val);
        if (rc != Abi.DONE) {
          propagateSubAbort(sub, subSched, callingFiber);
          return null;
        }
        val = sub.r[0];
      }
      if (val instanceof Info info && info.kind == Abi.FUNCTION) {
        val = Pap.ofFunction(info);
      }
      if (val instanceof Pap) {
        sub.pushInfo(Stop.frame(0, 1));
        int st = Apply.applyVoid(sub, val);
        int rc = runApplyStatus(sub, subSched, st);
        if (rc != Abi.DONE) {
          propagateSubAbort(sub, subSched, callingFiber);
          return null;
        }
        val = sub.r[0];
        if (val instanceof Thunk || val instanceof ApStack) {
          int rc2 = forceThunk(sub, subSched, val);
          if (rc2 != Abi.DONE) {
            propagateSubAbort(sub, subSched, callingFiber);
            return null;
          }
          val = sub.r[0];
        }
      }
      return val;
    } finally {
      DeviceErrno.unbindFiber(prevBound);
      subSched.finishUpcallFiber(sub);
    }
  }

  private static void propagateSubAbort(Fiber sub, Scheduler subSched, Fiber callingFiber) {
    if (callingFiber != null) {
      if (sub.raised != null) {
        callingFiber.raised = sub.raised;
      }
      if (subSched.exitRequest != null && callingFiber.scheduler != null) {
        callingFiber.scheduler.exitRequest = subSched.exitRequest;
        subSched.exitRequest = null;
      }
    }
  }

  private static int forceThunk(Fiber sub, Scheduler subSched, Object val) {
    if (!(val instanceof Thunk) && !(val instanceof ApStack)) {
      sub.r[0] = val;
      return Abi.DONE;
    }
    sub.pushInfo(Stop.frame(0, 1));
    sub.r[0] = val;
    sub.next = ReEnter.frame();
    return driveSubFiber(sub, subSched);
  }

  private static int runApplyStatus(Fiber sub, Scheduler subSched, int applyStatus) {
    if (applyStatus == Abi.RETURN) {
      sub.popR();
      return Abi.DONE;
    }
    if (applyStatus == Abi.ENTER) {
      sub.next = ReEnter.frame();
    }
    return driveSubFiber(sub, subSched);
  }

  private static int driveSubFiber(Fiber sub, Scheduler subSched) {
    for (;;) {
      int rc = Dispatcher.run(sub);
      if (rc != Abi.BLOCK) {
        return rc;
      }
      Capability cap0 = subSched.caps.get(0);
      while (sub.state == FiberState.BLOCKED) {
        boolean stepped = subSched.step();
        if (sub.state != FiberState.BLOCKED) {
          break;
        }
        subSched.bindCarrier(0);
        try {
          subSched.drainOwnerInbox(cap0);
        } finally {
          subSched.unbindCarrier(0);
        }
        if (sub.state != FiberState.BLOCKED) {
          break;
        }
        if (!stepped) {
          Thread.onSpinWait();
          java.util.concurrent.locks.LockSupport.parkNanos(100_000L);
        }
      }
      synchronized (RtsLock.LOCK) {
        cap0.runq.remove(sub);
        if (sub.state == FiberState.READY) {
          sub.state = FiberState.RUNNING;
        }
      }
      if (sub.state == FiberState.DONE) {
        return sub.raised != null ? Abi.RAISE : Abi.DONE;
      }
    }
  }
}
