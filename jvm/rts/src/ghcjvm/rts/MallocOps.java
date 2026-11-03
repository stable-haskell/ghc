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
    seg.close();
  }

  private static volatile java.util.List<java.lang.foreign.SymbolLookup> cachedUserLookups;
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
      java.util.List<java.lang.foreign.SymbolLookup> list = new java.util.ArrayList<>();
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

  /**
   * Resolve a C function/data label ({@code foreign import ccall "&sym"}) to a
   * native {@link Addr}.
   */
  public static Addr resolveLabel(String symbol) {
    return RESOLVED_LABELS.computeIfAbsent(
        symbol,
        s -> {
          java.lang.foreign.MemorySegment seg = findSymbol(s).reinterpret(Long.MAX_VALUE);
          return NativeSegment.borrowExternal(seg).addr(0);
        });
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
    int arrow = sig.indexOf("->");
    if (arrow < 0) {
      throw new IllegalStateException("REFUSED: malformed FFI signature " + sig);
    }
    String argPart = sig.substring(0, arrow).trim();
    String resRep = sig.substring(arrow + 2).trim();
    String[] rawArgReps = argPart.isEmpty() ? new String[0] : argPart.split(",");
    boolean isDynamic = "<dynamic>".equals(symbol);
    int startIdx = isDynamic ? 1 : 0;
    java.lang.foreign.MemorySegment targetSeg =
        isDynamic ? toNativeAddress(args[0]) : findSymbol(symbol);
    int arity = rawArgReps.length - startIdx;
    java.lang.foreign.MemoryLayout[] paramLayouts = new java.lang.foreign.MemoryLayout[arity];
    int[] gpIndices = new int[arity];
    int gpCount = 0;
    for (int i = 0; i < arity; i++) {
      String rep = rawArgReps[startIdx + i];
      boolean isFp = "float".equals(rep) || "double".equals(rep);
      gpIndices[i] = isFp ? -1 : gpCount++;
      paramLayouts[i] = layoutForRep(rep, gpIndices[i]);
    }
    java.lang.foreign.FunctionDescriptor desc =
        "void".equals(resRep)
            ? java.lang.foreign.FunctionDescriptor.ofVoid(paramLayouts)
            : java.lang.foreign.FunctionDescriptor.of(layoutForRep(resRep, -1), paramLayouts);
    boolean isCapiPrintf =
        !isDynamic
            && symbol.startsWith("ghczuwrapperZC")
            && (symbol.endsWith("ZCprintf")
                || symbol.endsWith("ZCwprintf")
                || symbol.endsWith("ZCfprintf")
                || symbol.endsWith("ZCsprintf")
                || symbol.endsWith("ZCsnprintf"))
            && arity >= 1;
    java.lang.invoke.MethodHandle mh;
    if (isDynamic) {
      mh = java.lang.foreign.Linker.nativeLinker().downcallHandle(targetSeg, desc);
    } else {
      final int varargStart =
          (symbol.endsWith("ZCfprintf") || symbol.endsWith("ZCsprintf")) && arity >= 2
              ? 2
              : (symbol.endsWith("ZCsnprintf") && arity >= 3 ? 3 : 1);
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
      callArgs[i] =
          convertArgForRep(rawArgReps[startIdx + i], gpIndices[i], args[startIdx + i], pinnedTemp);
    }
    try {
      Object res = mh.invokeWithArguments(callArgs);
      flushCStdio();
      return convertResultForRep(resRep, res);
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
}
