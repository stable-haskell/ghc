// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;

/**
 * WT-1B: pre-bound {@link MethodHandle} fast path for C FFI downcalls.
 *
 * <p>Every {@code MallocOps.invokeForeign} call used to strip symbol prefixes,
 * run a long chain of string comparisons, resolve the native symbol, build a
 * {@link FunctionDescriptor}, and create a fresh downcall handle — on every
 * call. A {@code FfiCallSite} does all of that ONCE per {@code (symbol,
 * resultRep, argReps)} key at construction time and stores the outcome in
 * {@code final} fields, so the hot path is a map probe plus the downcall
 * itself (INV-FFI-001/002 stay intact: roots, lifetimes, and errno capture
 * follow the exact {@code MallocOps} protocol below).
 *
 * <p>Rep codes reuse the {@link Abi} values where they overlap
 * ({@code ADDR == REF}, {@code INT}, {@code WORD}, {@code INT8/16/32},
 * {@code WORD8/16/32}, {@code FLOAT}, {@code DOUBLE}); {@code INT64},
 * {@code WORD64}, {@code VOID}, and {@code UNLIFTED} extend the range.
 */
@SuppressWarnings("restricted")
public final class FfiCallSite {
  /** Pre-classified at construction; selects the invoke protocol, not behavior. */
  public enum SpecialKind {
    NONE,
    MALLOC,
    CALLOC,
    REALLOC,
    FREE,
    STRERROR,
    REALPATH,
    OPEN,
    CLOSE,
    READ,
    WRITE,
    LSEEK,
    DUP,
    DUP2,
    ISATTY,
    UNLINK,
    ACCESS,
    CHMOD,
    GETPID,
    UMASK,
    STAT_MTIME,
    LOCK_FILE,
    UNLOCK_FILE,
    CREATE_ADJUSTOR,
    FREE_ADJUSTOR,
    RTS_SHIM,
  }

  public static final int REP_ADDR = Abi.REP_REF;
  public static final int REP_INT = Abi.REP_INT;
  public static final int REP_WORD = Abi.REP_WORD;
  public static final int REP_INT8 = Abi.REP_INT8;
  public static final int REP_INT16 = Abi.REP_INT16;
  public static final int REP_INT32 = Abi.REP_INT32;
  public static final int REP_WORD8 = Abi.REP_WORD8;
  public static final int REP_WORD16 = Abi.REP_WORD16;
  public static final int REP_WORD32 = Abi.REP_WORD32;
  public static final int REP_FLOAT = Abi.REP_FLOAT;
  public static final int REP_DOUBLE = Abi.REP_DOUBLE;
  public static final int REP_INT64 = 11;
  public static final int REP_WORD64 = 12;
  public static final int REP_VOID = 13;
  public static final int REP_UNLIFTED = 14;

  /** Map an int rep code to the canonical {@code MallocOps} rep name. */
  public static String repName(int rep) {
    return switch (rep) {
      case REP_ADDR -> "addr";
      case REP_INT -> "int";
      case REP_WORD -> "word";
      case REP_INT8 -> "int8";
      case REP_INT16 -> "int16";
      case REP_INT32 -> "int32";
      case REP_WORD8 -> "word8";
      case REP_WORD16 -> "word16";
      case REP_WORD32 -> "word32";
      case REP_FLOAT -> "float";
      case REP_DOUBLE -> "double";
      case REP_INT64 -> "int64";
      case REP_WORD64 -> "word64";
      case REP_VOID -> "void";
      case REP_UNLIFTED -> "unlifted";
      default -> throw new IllegalStateException("REFUSED: unsupported FFI rep code " + rep);
    };
  }

  /** Map a canonical rep name to its int rep code. */
  public static int repCode(String rep) {
    return switch (rep) {
      case "addr" -> REP_ADDR;
      case "int" -> REP_INT;
      case "word" -> REP_WORD;
      case "int8" -> REP_INT8;
      case "int16" -> REP_INT16;
      case "int32" -> REP_INT32;
      case "word8" -> REP_WORD8;
      case "word16" -> REP_WORD16;
      case "word32" -> REP_WORD32;
      case "float" -> REP_FLOAT;
      case "double" -> REP_DOUBLE;
      case "int64" -> REP_INT64;
      case "word64" -> REP_WORD64;
      case "void" -> REP_VOID;
      case "unlifted" -> REP_UNLIFTED;
      default -> throw new IllegalStateException("REFUSED: unsupported FFI rep " + rep);
    };
  }

  /**
   * Pre-classify a cleaned symbol ONCE per call site. The libc rows stay on
   * the generic pre-bound downcall path (they only skip repeat string
   * comparisons); the RTS rows delegate to {@code MallocOps.invokeForeign},
   * which owns their exact semantics.
   */
  static SpecialKind classify(String clean) {
    return switch (clean) {
      case "malloc" -> SpecialKind.MALLOC;
      case "calloc" -> SpecialKind.CALLOC;
      case "realloc" -> SpecialKind.REALLOC;
      case "free" -> SpecialKind.FREE;
      case "strerror" -> SpecialKind.STRERROR;
      case "realpath" -> SpecialKind.REALPATH;
      case "open" -> SpecialKind.OPEN;
      case "close" -> SpecialKind.CLOSE;
      case "read" -> SpecialKind.READ;
      case "write" -> SpecialKind.WRITE;
      case "lseek" -> SpecialKind.LSEEK;
      case "dup" -> SpecialKind.DUP;
      case "dup2" -> SpecialKind.DUP2;
      case "isatty" -> SpecialKind.ISATTY;
      case "unlink" -> SpecialKind.UNLINK;
      case "access" -> SpecialKind.ACCESS;
      case "chmod" -> SpecialKind.CHMOD;
      case "getpid" -> SpecialKind.GETPID;
      case "umask" -> SpecialKind.UMASK;
      case "__hscore_st_mtime" -> SpecialKind.STAT_MTIME;
      case "lockFile" -> SpecialKind.LOCK_FILE;
      case "unlockFile" -> SpecialKind.UNLOCK_FILE;
      case "createAdjustor" -> SpecialKind.CREATE_ADJUSTOR;
      case "freeHaskellFunctionPtr" -> SpecialKind.FREE_ADJUSTOR;
      case "rts_getThreadId", "cmp_thread", "eq_thread",
          "rts_enableThreadAllocationLimit", "rts_disableThreadAllocationLimit",
          "getNumberOfProcessors", "setNumCapabilities",
          "__hscore_bufsiz", "__hscore_f_getfl", "__hscore_f_setfl",
          "__hscore_f_setfd", "__hscore_fd_cloexec", "__hscore_sizeof_stat",
          "__hscore_st_dev", "__hscore_st_mode", "__hscore_st_ino",
          "__hscore_st_size", "__hscore_get_errno", "__hscore_set_errno",
          "__hscore_o_nonblock", "__hscore_o_rdonly", "__hscore_o_wronly",
          "__hscore_o_rdwr", "__hscore_o_append", "__hscore_o_creat",
          "__hscore_o_trunc", "__hscore_o_excl", "__hscore_o_noctty",
          "__hscore_o_binary", "rts_isThreaded", "rintDouble", "rintFloat",
          "debugBelch2", "hs_spt_lookup", "hs_spt_key_count", "hs_spt_keys",
          "hs_try_putmvar" -> SpecialKind.RTS_SHIM;
      default -> SpecialKind.NONE;
    };
  }

  /**
   * Mirror the {@code MallocOps.invokeForeign} fall-through renames
   * ({@code __hscore_open} to {@code open}, etc.) so int-coded callers get
   * the same target the string path resolves.
   */
  static String normalizeRename(String clean) {
    return switch (clean) {
      case "__hscore_open" -> "open";
      case "__hscore_fstat" -> "fstat";
      case "__hscore_stat" -> "stat";
      case "__hscore_lstat" -> "lstat";
      case "__hscore_ftruncate" -> "ftruncate";
      default -> clean;
    };
  }

  private static boolean isShimKind(SpecialKind kind) {
    return switch (kind) {
      case RTS_SHIM, LOCK_FILE, UNLOCK_FILE,
          CREATE_ADJUSTOR, FREE_ADJUSTOR, STAT_MTIME -> true;
      default -> false;
    };
  }

  /** Cache key: (normalized symbol, result rep, arg reps). */
  private static final class CallKey {
    final String clean;
    final int res;
    final int[] args;
    final int hash;

    CallKey(String clean, int res, int[] args) {
      this.clean = clean;
      this.res = res;
      this.args = args;
      this.hash = clean.hashCode() * 31 * 31 + res * 31 + Arrays.hashCode(args);
    }

    @Override
    public boolean equals(Object o) {
      if (!(o instanceof CallKey k)) {
        return false;
      }
      return res == k.res && clean.equals(k.clean) && Arrays.equals(args, k.args);
    }

    @Override
    public int hashCode() {
      return hash;
    }
  }

  private static final ConcurrentHashMap<CallKey, FfiCallSite> CACHE =
      new ConcurrentHashMap<>();

  private static final Linker DOWN_LINKER = Linker.nativeLinker();

  /** Drop every cached plan (library set changed; mirrors the old plan cache). */
  public static void clearCache() {
    CACHE.clear();
  }

  /**
   * Look up (or construct and cache) the call site for {@code (symbol,
   * resultRep, argReps)}. The {@code SpecialKind}, symbol address,
   * descriptor, and handles are fixed at construction.
   *
   * <p>Dynamic ({@code "<dynamic>"}) sites take the function-pointer rep
   * first, mirroring the string signature (which the site skips like the
   * legacy {@code startIdx}).
   */
  public static FfiCallSite lookup(String symbol, int resultRep, int[] argReps) {
    MallocOps.ensureUserStubsPublished();
    String clean = normalizeRename(MallocOps.cleanSymbolName(symbol));
    int[] argsCopy = argReps == null ? new int[0] : argReps.clone();
    CallKey key = new CallKey(clean, resultRep, argsCopy);
    FfiCallSite hit = CACHE.get(key);
    if (hit != null) {
      return hit;
    }
    FfiCallSite fresh = new FfiCallSite(symbol, clean, resultRep, argsCopy);
    FfiCallSite raced = CACHE.putIfAbsent(key, fresh);
    return raced != null ? raced : fresh;
  }

  /** Parse {@code "arg1,arg2->res"} exactly like the legacy plan probe, then look up. */
  public static FfiCallSite lookupSig(String symbol, String sig) {
    int arrow = sig.indexOf("->");
    if (arrow < 0) {
      throw new IllegalStateException("REFUSED: malformed FFI signature " + sig);
    }
    String argPart = sig.substring(0, arrow).trim();
    String resRep = sig.substring(arrow + 2).trim();
    String[] raw = argPart.isEmpty() ? new String[0] : argPart.split(",");
    int[] codes = new int[raw.length];
    for (int i = 0; i < raw.length; i++) {
      codes[i] = repCode(raw[i]);
    }
    return lookup(symbol, repCode(resRep), codes);
  }

  /** Build without touching the cache (benchmarks the old per-call cost). */
  static FfiCallSite fresh(String symbol, int resultRep, int[] argReps) {
    String clean = normalizeRename(MallocOps.cleanSymbolName(symbol));
    return new FfiCallSite(
        symbol, clean, resultRep, argReps == null ? new int[0] : argReps.clone());
  }

  /** Raw symbol as passed (drives shim delegation and the wrapper-prefix checks). */
  private final String symbol;

  /** Normalized symbol (cleaned plus the legacy fall-through renames). */
  private final String cleanSym;

  private final SpecialKind kind;
  private final int resultRep;
  private final int[] argRepCodes;
  private final String resRep;
  private final String[] rawNames;
  private final String[] effNames;
  private final int arity;
  private final boolean isDynamic;
  private final boolean isCapiPrintf;
  private final int varargStart;
  private final int[] gpIndices;
  private final String sigString;
  private final boolean exportFallback;

  /** Pre-bound native target; null for shim, dynamic, and export-fallback sites. */
  public final MemorySegment symbolAddr;

  /** Pre-built descriptor; null for shim sites (they never downcall here). */
  public final FunctionDescriptor desc;

  /** Pre-bound errno-capturing downcall handle; null unless pre-bound. */
  public final MethodHandle mh;

  private final MethodHandle spreader;
  private final MethodHandle longMH;
  private final MethodHandle voidMH;
  private final boolean exactLong;
  private final boolean exactVoid;

  /** True when any (effective) rep is float/double: the long fast path refuses. */
  public final boolean hasAnyDoubleOrFloat;

  /** True for pure 64-bit word/int calls that can use the adapted exact handle. */
  public final boolean isAll64BitIntegralOrVoid;

  public SpecialKind kind() {
    return kind;
  }

  public int arity() {
    return arity;
  }

  public String symbol() {
    return symbol;
  }

  public String cleanSymbol() {
    return cleanSym;
  }

  public String signature() {
    return sigString;
  }

  private FfiCallSite(String symbol, String clean, int resultRep, int[] argCodes) {
    this.symbol = symbol;
    this.cleanSym = clean;
    this.kind = classify(clean);
    this.resultRep = resultRep;
    this.argRepCodes = argCodes;
    this.resRep = repName(resultRep);
    this.isDynamic = "<dynamic>".equals(symbol);
    // Dynamic sigs carry the function-pointer rep first (legacy startIdx=1
    // skips it); the cached plan covers the real arguments only.
    int first = isDynamic ? 1 : 0;
    if (isDynamic && argCodes.length < 1) {
      throw new IllegalStateException("REFUSED: malformed dynamic FFI signature");
    }
    this.arity = argCodes.length - first;
    this.rawNames = new String[arity];
    for (int i = 0; i < arity; i++) {
      rawNames[i] = repName(argCodes[first + i]);
    }
    if (isShimKind(kind)) {
      this.effNames = rawNames.clone();
      this.isCapiPrintf = false;
      this.varargStart = 1;
      this.gpIndices = new int[arity];
      this.sigString = buildSig(rawNames, resRep);
      this.exportFallback = false;
      this.symbolAddr = null;
      this.desc = null;
      this.mh = null;
      this.spreader = null;
      this.longMH = null;
      this.voidMH = null;
      this.exactLong = false;
      this.exactVoid = false;
      this.hasAnyDoubleOrFloat = false;
      this.isAll64BitIntegralOrVoid = false;
      return;
    }
    // Legacy-exact wrapper symbol: the raw symbol, except the five
    // fall-through renames (which reassign symbol before these checks).
    String capiSym = normalizeRename(clean).equals(clean) ? symbol : normalizeRename(clean);
    this.isCapiPrintf =
        !isDynamic
            && ((capiSym.startsWith("ghczuwrapperZC")
                    && !MallocOps.hasDirectSymbol(capiSym)
                    && (capiSym.endsWith("ZCprintf")
                        || capiSym.endsWith("ZCwprintf")
                        || capiSym.endsWith("ZCfprintf")
                        || capiSym.endsWith("ZCsprintf")
                        || capiSym.endsWith("ZCsnprintf")
                        || capiSym.endsWith("ZCfcntl"))
                    && arity >= 1)
                || (("open".equals(capiSym) || "fcntl".equals(capiSym)) && arity >= 3));
    this.varargStart =
        (capiSym.endsWith("ZCfprintf")
                    || capiSym.endsWith("ZCsprintf")
                    || capiSym.endsWith("ZCfcntl")
                    || "open".equals(capiSym)
                    || "fcntl".equals(capiSym))
                && arity >= 2
            ? 2
            : (capiSym.endsWith("ZCsnprintf") && arity >= 3 ? 3 : 1);
    String[] eff = new String[arity];
    int[] gp = new int[arity];
    {
      int gpCount = 0;
      for (int i = 0; i < arity; i++) {
        String rep = rawNames[i];
        if (isCapiPrintf && i >= varargStart) {
          rep =
              switch (rep) {
                case "int8", "word8", "int16", "word16" -> "int32";
                case "float" -> "double";
                default -> rep;
              };
        }
        eff[i] = rep;
        boolean isFp = "float".equals(rep) || "double".equals(rep);
        gp[i] = isFp ? -1 : gpCount++;
      }
    }
    this.effNames = eff;
    this.gpIndices = gp;
    this.sigString = buildSig(rawNames, resRep);
    boolean anyFp = "float".equals(resRep) || "double".equals(resRep);
    boolean hasAddr = false;
    boolean all64 = is64BitWord(resRep);
    for (String rep : eff) {
      if ("float".equals(rep) || "double".equals(rep)) {
        anyFp = true;
      }
      if ("addr".equals(rep) || "unlifted".equals(rep)) {
        hasAddr = true;
      }
      if (!is64BitWord(rep)) {
        all64 = false;
      }
    }
    boolean resVoid = "void".equals(resRep);
    boolean resAddr = "addr".equals(resRep) || "unlifted".equals(resRep);
    this.hasAnyDoubleOrFloat = anyFp;
    this.isAll64BitIntegralOrVoid = !anyFp && (resVoid || all64) && allParams64(eff);
    MemorySegment target = null;
    boolean export = false;
    if (!isDynamic) {
      Optional<MemorySegment> opt = MallocOps.findSymbolOpt(clean);
      if (opt.isPresent()) {
        target = opt.get();
      } else if (MallocOps.lookupForeignExport(clean) != null) {
        export = true;
      } else {
        throw new IllegalStateException("REFUSED: unresolved C symbol " + clean);
      }
    }
    this.exportFallback = export;
    this.symbolAddr = target;
    if (isDynamic || export || target == null) {
      this.desc = buildDescriptor(eff, gp, resRep);
      this.mh = null;
      this.spreader = null;
      this.longMH = null;
      this.voidMH = null;
      this.exactLong = false;
      this.exactVoid = false;
      return;
    }
    FunctionDescriptor built = buildDescriptor(eff, gp, resRep);
    this.desc = built;
    MethodHandle bound =
        isCapiPrintf
            ? DOWN_LINKER.downcallHandle(
                target, built, Linker.Option.firstVariadicArg(varargStart), MallocOps.CAPTURE_ERRNO)
            : DOWN_LINKER.downcallHandle(target, built, MallocOps.CAPTURE_ERRNO);
    this.mh = bound;
    this.spreader = bound.asSpreader(Object[].class, arity);
    boolean pure =
        !anyFp && !hasAddr && !resAddr && (resVoid || isIntegralWord(resRep));
    if (pure && !resVoid) {
      this.longMH = adaptLong(bound, arity, false);
      this.voidMH = null;
      this.exactLong = true;
      this.exactVoid = false;
    } else if (pure) {
      this.longMH = null;
      this.voidMH = adaptLong(bound, arity, true);
      this.exactLong = false;
      this.exactVoid = true;
    } else {
      this.longMH = null;
      this.voidMH = null;
      this.exactLong = false;
      this.exactVoid = false;
    }
  }

  private static boolean is64BitWord(String rep) {
    return "int".equals(rep)
        || "word".equals(rep)
        || "int64".equals(rep)
        || "word64".equals(rep);
  }

  private static boolean isIntegralWord(String rep) {
    return is64BitWord(rep)
        || "int32".equals(rep)
        || "word32".equals(rep)
        || "int16".equals(rep)
        || "word16".equals(rep)
        || "int8".equals(rep)
        || "word8".equals(rep);
  }

  private static boolean allParams64(String[] eff) {
    for (String rep : eff) {
      if (!is64BitWord(rep)) {
        return false;
      }
    }
    return true;
  }

  private static String buildSig(String[] args, String res) {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < args.length; i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(args[i]);
    }
    sb.append("->").append(res);
    return sb.toString();
  }

  private static FunctionDescriptor buildDescriptor(String[] eff, int[] gp, String resRep) {
    MemoryLayout[] params = new MemoryLayout[eff.length];
    for (int i = 0; i < eff.length; i++) {
      params[i] = MallocOps.layoutForRep(eff[i], gp[i]);
    }
    return "void".equals(resRep)
        ? FunctionDescriptor.ofVoid(params)
        : FunctionDescriptor.of(MallocOps.layoutForRep(resRep, -1), params);
  }

  /**
   * Adapt a pre-bound handle to the canonical exact-long shape
   * {@code (MemorySegment, long, ...) -> long|void} via explicit casts, so
   * the fast path invokes with zero boxing.
   */
  private static MethodHandle adaptLong(MethodHandle bound, int arity, boolean toVoid) {
    Class<?>[] params = new Class<?>[arity + 1];
    params[0] = MemorySegment.class;
    Arrays.fill(params, 1, params.length, long.class);
    MethodType target =
        toVoid ? MethodType.methodType(void.class, params) : MethodType.methodType(long.class, params);
    if (bound.type().equals(target)) {
      return bound;
    }
    return MethodHandles.explicitCastArguments(bound, target);
  }

  // ---------------------------------------------------------- boxed path

  /**
   * Boxed downcall: identical conversion, errno, wrap, and result protocol
   * to the legacy {@code MallocOps.invokeForeign} tail, but every plan input
   * (kind, descriptor inputs, handle) is precomputed in {@code final} fields.
   */
  public Object invoke(Object[] args) {
    if (isShimKind(kind)) {
      return MallocOps.invokeForeign(symbol, sigString, args);
    }
    if (isDynamic) {
      return invokeDynamic(args);
    }
    if (exportFallback) {
      Object closure = MallocOps.lookupForeignExport(cleanSym);
      if (closure == null) {
        throw new IllegalStateException("REFUSED: unresolved C symbol " + cleanSym);
      }
      return MallocOps.invokeForeignExport(closure, rawNames, 0, resRep, args);
    }
    List<ByteArray> pinnedTemp = new ArrayList<>();
    List<Object> keepAlive = new ArrayList<>();
    IdentityHashMap<Object, MemorySegment> aliases = new IdentityHashMap<>();
    Object[] callArgs = new Object[arity];
    for (int i = 0; i < arity; i++) {
      String rep = rawNames[i];
      if (isCapiPrintf && i >= varargStart) {
        callArgs[i] =
            switch (rep) {
              case "int8" -> Integer.valueOf((byte) ((Number) args[i]).longValue());
              case "word8" ->
                  Integer.valueOf((int) (((Number) args[i]).longValue() & 0xffL));
              case "int16" -> Integer.valueOf((short) ((Number) args[i]).longValue());
              case "word16" ->
                  Integer.valueOf((int) (((Number) args[i]).longValue() & 0xffffL));
              case "float" ->
                  Double.valueOf(
                      Float.intBitsToFloat((int) ((Number) args[i]).longValue()));
              default ->
                  MallocOps.convertArgForRep(
                      rep, gpIndices[i], args[i], pinnedTemp, keepAlive, aliases);
            };
      } else {
        callArgs[i] =
            MallocOps.convertArgForRep(rep, gpIndices[i], args[i], pinnedTemp, keepAlive, aliases);
      }
    }
    try {
      int preErrno = DeviceErrno.get();
      MemorySegment errnoState = MallocOps.CAPTURE_STATE_SEGMENT.get();
      MallocOps.setNativeErrno(preErrno);
      // invoke (not invokeExact): the spread handle's return layout varies
      // (MemorySegment for addr results), so the exact call shape cannot be
      // shared; the boxes are already exactly typed, so no conversion fires.
      Object res = spreader.invoke(errnoState, callArgs);
      int postErrno = (int) MallocOps.CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
      DeviceErrno.set(postErrno);
      MallocOps.flushCStdio();
      MallocOps.setNativeErrno(postErrno);
      Object libcHeap = MallocOps.wrapLibcHeapResult(cleanSym, resRep, res, args, 0);
      return libcHeap != null ? libcHeap : MallocOps.convertResultForRep(resRep, res);
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    } finally {
      for (ByteArray ba : pinnedTemp) {
        try {
          ba.unpin();
        } catch (RuntimeException ignored) {
        }
      }
      java.lang.ref.Reference.reachabilityFence(keepAlive);
    }
  }

  /** Dynamic (function-pointer) downcall: per-call target, cached descriptor inputs. */
  private Object invokeDynamic(Object[] args) {
    List<ByteArray> pinnedTemp = new ArrayList<>();
    List<Object> keepAlive = new ArrayList<>();
    IdentityHashMap<Object, MemorySegment> aliases = new IdentityHashMap<>();
    MemorySegment targetSeg = MallocOps.toNativeAddress(args[0]);
    Object adj = MallocOps.tryDynamicAdjustor(targetSeg.address(), rawNames, 1, resRep, args);
    if (adj != MallocOps.NO_ADJUSTOR) {
      return adj;
    }
    Object[] callArgs = new Object[arity];
    for (int i = 0; i < arity; i++) {
      callArgs[i] =
          MallocOps.convertArgForRep(
              rawNames[i], gpIndices[i], args[1 + i], pinnedTemp, keepAlive, aliases);
    }
    try {
      int preErrno = DeviceErrno.get();
      MemorySegment errnoState = MallocOps.CAPTURE_STATE_SEGMENT.get();
      MallocOps.setNativeErrno(preErrno);
      MethodHandle handle = DOWN_LINKER.downcallHandle(targetSeg, desc, MallocOps.CAPTURE_ERRNO);
      Object[] captured = new Object[callArgs.length + 1];
      captured[0] = errnoState;
      System.arraycopy(callArgs, 0, captured, 1, callArgs.length);
      Object res = handle.invokeWithArguments(captured);
      int postErrno = (int) MallocOps.CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
      DeviceErrno.set(postErrno);
      MallocOps.flushCStdio();
      MallocOps.setNativeErrno(postErrno);
      Object libcHeap = MallocOps.wrapLibcHeapResult(cleanSym, resRep, res, args, 1);
      return libcHeap != null ? libcHeap : MallocOps.convertResultForRep(resRep, res);
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    } finally {
      for (ByteArray ba : pinnedTemp) {
        try {
          ba.unpin();
        } catch (RuntimeException ignored) {
        }
      }
      java.lang.ref.Reference.reachabilityFence(keepAlive);
    }
  }

  // ---------------------------------------------------------- long fast path

  private void checkLongArity(int want) {
    if (arity != want) {
      throw new IllegalStateException(
          "REFUSED: arity mismatch for " + symbol + ": site takes " + arity + ", got " + want);
    }
  }

  private void checkLongResult(boolean wantVoid) {
    boolean isVoid = "void".equals(resRep);
    if (isVoid != wantVoid) {
      throw new IllegalStateException(
          "REFUSED: result mismatch for " + symbol + ": site returns " + resRep);
    }
  }

  /**
   * Box one raw long argument exactly like the boxed path (narrowing where
   * the legacy conversion narrows), or materialize an address argument from
   * raw bits ({@code 0} is NULL).
   */
  private Object boxLong(int i, long v) {
    if (isCapiPrintf && i >= varargStart) {
      // Narrow exactly like the boxed capi-printf branch (byte/short first).
      switch (rawNames[i]) {
        case "int8" -> {
          return Integer.valueOf((byte) v);
        }
        case "word8" -> {
          return Integer.valueOf((int) (v & 0xffL));
        }
        case "int16" -> {
          return Integer.valueOf((short) v);
        }
        case "word16" -> {
          return Integer.valueOf((int) (v & 0xffffL));
        }
        case "float", "double" -> {
          throw new IllegalStateException(
              "REFUSED: float/double vararg needs the boxed FFI path for " + symbol);
        }
        default -> {}
      }
    }
    return switch (effNames[i]) {
      case "int", "word", "int64", "word64" -> Long.valueOf(v);
      case "int32", "word32" -> Integer.valueOf((int) v);
      case "int16" -> Short.valueOf((short) v);
      case "word16" -> Character.valueOf((char) v);
      case "int8" -> Byte.valueOf((byte) v);
      case "word8" ->
          gpIndices[i] >= 0 && gpIndices[i] < 8
              ? Character.valueOf((char) (v & 0xffL))
              : Byte.valueOf((byte) v);
      case "addr", "unlifted" ->
          v == 0L ? MemorySegment.NULL : MemorySegment.ofAddress(v);
      default ->
          throw new IllegalStateException(
              "REFUSED: float/double FFI argument needs the boxed path for " + symbol);
    };
  }

  private void invokeSpreadRaw(Object[] boxes) {
    try {
      int preErrno = DeviceErrno.get();
      MemorySegment errnoState = MallocOps.CAPTURE_STATE_SEGMENT.get();
      MallocOps.setNativeErrno(preErrno);
      // invoke (not invokeExact): see the boxed path; the exact
      // zero-boxing shape lives on longMH/voidMH instead.
      spreader.invoke(errnoState, boxes);
      int postErrno = (int) MallocOps.CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
      DeviceErrno.set(postErrno);
      MallocOps.flushCStdio();
      MallocOps.setNativeErrno(postErrno);
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    }
  }

  private Object invokeSpread(Object[] boxes) {
    try {
      int preErrno = DeviceErrno.get();
      MemorySegment errnoState = MallocOps.CAPTURE_STATE_SEGMENT.get();
      MallocOps.setNativeErrno(preErrno);
      // invoke (not invokeExact): see the boxed path; the exact
      // zero-boxing shape lives on longMH/voidMH instead.
      Object res = spreader.invoke(errnoState, boxes);
      int postErrno = (int) MallocOps.CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
      DeviceErrno.set(postErrno);
      MallocOps.flushCStdio();
      MallocOps.setNativeErrno(postErrno);
      if ("addr".equals(resRep) || "unlifted".equals(resRep)) {
        MemorySegment seg = (MemorySegment) res;
        return seg == null || seg.equals(MemorySegment.NULL) ? 0L : seg.address();
      }
      return ((Number) res).longValue();
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    }
  }

  private long spreadLong(long[] words) {
    checkLongResult(false);
    if (hasAnyDoubleOrFloat) {
      throw new IllegalStateException(
          "REFUSED: float/double FFI result needs the boxed path for " + symbol);
    }
    Object[] boxes = new Object[words.length];
    for (int i = 0; i < words.length; i++) {
      boxes[i] = boxLong(i, words[i]);
    }
    return ((Number) invokeSpread(boxes)).longValue();
  }

  /** Exact (zero-boxing) long downcall through the pre-adapted handle. */
  private long exactLong(long[] words) {
    checkLongResult(false);
    try {
      int preErrno = DeviceErrno.get();
      MemorySegment errnoState = MallocOps.CAPTURE_STATE_SEGMENT.get();
      MallocOps.setNativeErrno(preErrno);
      long r =
          switch (words.length) {
            case 0 -> (long) longMH.invokeExact(errnoState);
            case 1 -> (long) longMH.invokeExact(errnoState, words[0]);
            case 2 -> (long) longMH.invokeExact(errnoState, words[0], words[1]);
            case 3 -> (long) longMH.invokeExact(errnoState, words[0], words[1], words[2]);
            default -> throw new IllegalStateException("REFUSED: arity " + words.length);
          };
      int postErrno = (int) MallocOps.CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
      DeviceErrno.set(postErrno);
      MallocOps.flushCStdio();
      MallocOps.setNativeErrno(postErrno);
      return r;
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    }
  }

  /** Exact (zero-boxing) void downcall through the pre-adapted handle. */
  private void exactVoid(long[] words) {
    checkLongResult(true);
    try {
      int preErrno = DeviceErrno.get();
      MemorySegment errnoState = MallocOps.CAPTURE_STATE_SEGMENT.get();
      MallocOps.setNativeErrno(preErrno);
      switch (words.length) {
        case 1 -> voidMH.invokeExact(errnoState, words[0]);
        case 2 -> voidMH.invokeExact(errnoState, words[0], words[1]);
        default -> throw new IllegalStateException("REFUSED: arity " + words.length);
      }
      int postErrno = (int) MallocOps.CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
      DeviceErrno.set(postErrno);
      MallocOps.flushCStdio();
      MallocOps.setNativeErrno(postErrno);
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    }
  }

  private void spreadVoid(long[] words) {
    checkLongResult(true);
    if (hasAnyDoubleOrFloat) {
      throw new IllegalStateException(
          "REFUSED: float/double FFI result needs the boxed path for " + symbol);
    }
    Object[] boxes = new Object[words.length];
    for (int i = 0; i < words.length; i++) {
      boxes[i] = boxLong(i, words[i]);
    }
    // A void handle answers null: run the raw spread and ignore the result.
    invokeSpreadRaw(boxes);
  }

  /** Route one long call: shim delegation, exact, or single-array spreader. */
  private long runLong(long[] words) {
    checkLongArity(words.length);
    checkLongResult(false);
    if (isShimKind(kind)) {
      Object[] boxes = new Object[words.length];
      for (int i = 0; i < words.length; i++) {
        boxes[i] = Long.valueOf(words[i]);
      }
      Object out = MallocOps.invokeForeign(symbol, sigString, boxes);
      if (out instanceof Number n) {
        return n.longValue();
      }
      throw new IllegalStateException(
          "REFUSED: result mismatch for " + symbol + ": site returns " + resRep);
    }
    if (isDynamic || exportFallback || mh == null) {
      throw new IllegalStateException(
          "REFUSED: dynamic/export FFI needs the boxed path for " + symbol);
    }
    if (exactLong) {
      return exactLong(words);
    }
    return spreadLong(words);
  }

  private void runVoid(long[] words) {
    checkLongArity(words.length);
    checkLongResult(true);
    if (isShimKind(kind)) {
      Object[] boxes = new Object[words.length];
      for (int i = 0; i < words.length; i++) {
        boxes[i] = Long.valueOf(words[i]);
      }
      MallocOps.invokeForeign(symbol, sigString, boxes);
      return;
    }
    if (isDynamic || exportFallback || mh == null) {
      throw new IllegalStateException(
          "REFUSED: dynamic/export FFI needs the boxed path for " + symbol);
    }
    if (exactVoid) {
      exactVoid(words);
      return;
    }
    spreadVoid(words);
  }

  public long invokeLong0() {
    return runLong(new long[0]);
  }

  public long invokeLong1(long a0) {
    return runLong(new long[] {a0});
  }

  public long invokeLong2(long a0, long a1) {
    return runLong(new long[] {a0, a1});
  }

  public long invokeLong3(long a0, long a1, long a2) {
    return runLong(new long[] {a0, a1, a2});
  }

  public void invokeVoid1(long a0) {
    runVoid(new long[] {a0});
  }

  public void invokeVoid2(long a0, long a1) {
    runVoid(new long[] {a0, a1});
  }

  // ---------------------------------------------------------- static entrypoints

  public static long invokeForeignLong0(String symbol, int resultRep) {
    return lookup(symbol, resultRep, new int[0]).invokeLong0();
  }

  public static long invokeForeignLong1(String symbol, int resultRep, int arg0Rep, long a0) {
    return lookup(symbol, resultRep, new int[] {arg0Rep}).invokeLong1(a0);
  }

  public static long invokeForeignLong2(
      String symbol, int resultRep, int arg0Rep, int arg1Rep, long a0, long a1) {
    return lookup(symbol, resultRep, new int[] {arg0Rep, arg1Rep}).invokeLong2(a0, a1);
  }

  public static long invokeForeignLong3(
      String symbol,
      int resultRep,
      int arg0Rep,
      int arg1Rep,
      int arg2Rep,
      long a0,
      long a1,
      long a2) {
    return lookup(symbol, resultRep, new int[] {arg0Rep, arg1Rep, arg2Rep})
        .invokeLong3(a0, a1, a2);
  }

  public static void invokeForeignVoid1(String symbol, int arg0Rep, long a0) {
    lookup(symbol, REP_VOID, new int[] {arg0Rep}).invokeVoid1(a0);
  }

  public static void invokeForeignVoid2(String symbol, int arg0Rep, int arg1Rep, long a0, long a1) {
    lookup(symbol, REP_VOID, new int[] {arg0Rep, arg1Rep}).invokeVoid2(a0, a1);
  }

  /**
   * Address bits for a downcall argument ({@code 0} for NULL), preserving
   * the boxed path's owner protocol (D-109/D-125/D-137): C may write through
   * the carrier, so the touch is recorded before the bits escape.
   */
  public static long addressBits(Addr addr) {
    return MallocOps.toNativeAddress(addr).address();
  }
}