// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Wave 19-2 call-site fast paths for the fused {@code GHC.Internal.CString}
 * unpack family and for {@code Data.Char} Latin-1 predicates.
 *
 * <p>Wired through one minimal {@code Codegen.app} hook (next to the W11-1
 * arithmetic hook): when this method returns {@code true} it has emitted
 * the fast path plus the normal call as the miss target; otherwise the
 * caller emits the normal call unchanged. Every shape surprise (arity,
 * reps, missing constructor descriptors, own-module calls) returns
 * {@code false}, so the reference Haskell body runs.
 *
 * <p>Unpack fast paths delegate per byte to {@code ghcjvm.rts.CStringOps}
 * (already on the Loader RTS allowlist): the call evaluates the address,
 * tries the fused bulk build or foldr driver, and falls back to the normal
 * saturated call on {@code UNPACK_MISS}. The predicate fast paths consult
 * {@code ghcjvm.rts.CharPredTables} for proven {@code C#} boxes with
 * codepoints under 256 and fall back otherwise (thunks, out-of-range
 * payloads, non-{@code C#} boxes all run the reference body).
 */
public final class CStringIntrinsic {
  private CStringIntrinsic() {}

  static final ClassDesc CD_CSTRINGOPS = ClassDesc.of("ghcjvm.rts.CStringOps");
  static final ClassDesc CD_CHARPRED = ClassDesc.of("ghcjvm.rts.CharPredTables");
  static final ClassDesc CD_W1 = Codegen.shapeClass(Con.Shape.W1);

  private static final MethodTypeDesc MT_TRY_UNPACK =
      MethodTypeDesc.of(CD_Object, Codegen.CD_FIBER, CD_Object, Codegen.CD_INFO,
          Codegen.CD_INFO, CD_Object);
  private static final MethodTypeDesc MT_TRY_APPEND =
      MethodTypeDesc.of(CD_Object, Codegen.CD_FIBER, CD_Object, CD_Object, Codegen.CD_INFO,
          Codegen.CD_INFO);
  private static final MethodTypeDesc MT_TRY_NBYTES =
      MethodTypeDesc.of(CD_Object, Codegen.CD_FIBER, CD_Object, CD_long, Codegen.CD_INFO,
          Codegen.CD_INFO, CD_Object);
  private static final MethodTypeDesc MT_TRY_FOLDR =
      MethodTypeDesc.of(CD_Object, Codegen.CD_FIBER, CD_Object, CD_Object, CD_Object,
          Codegen.CD_INFO);
  private static final MethodTypeDesc MT_PRED = MethodTypeDesc.of(CD_boolean, CD_int);

  /*
   * Note [W288-e13 CString SWAR Length + UTF-8 Span Scans]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The unpack drivers delegate per byte to CStringOps; the compiler-side
   * window contracts they mirror are now pinned word-at-a-time here:
   * indexOfNul is the cstring-length scan (classic zero-byte SWAR over
   * little-endian packed words, scalar tail), asciiSpan stops at the
   * first word with any high bit set (bytes >= 0x80 lanes share the
   * 0x8080.. mask, so one AND classifies eight bytes), and utf8Span
   * walks lead/continuation structure with overlong, surrogate, and
   * > U+10FFFF refusals — a truncated or invalid sequence ends the span
   * before it, never inside it. Every scan answers {@code -2} on a
   * refused window (null carrier, negative/escaping off/len,
   * overflow-safe) so refusal never aliases an empty/absent span; the
   * emitted intrinsic paths above are unchanged.
   */
  private static final long SWAR_ONES = 0x0101010101010101L;
  private static final long SWAR_HIGHS = 0x8080808080808080L;

  /** Pack 8 bytes at {@code off} little-endian; caller proved the window. */
  private static long packLE8(byte[] data, int off) {
    return (data[off] & 0xFFL)
        | ((data[off + 1] & 0xFFL) << 8)
        | ((data[off + 2] & 0xFFL) << 16)
        | ((data[off + 3] & 0xFFL) << 24)
        | ((data[off + 4] & 0xFFL) << 32)
        | ((data[off + 5] & 0xFFL) << 40)
        | ((data[off + 6] & 0xFFL) << 48)
        | ((data[off + 7] & 0xFFL) << 56);
  }

  /** True when the window escapes the carrier (overflow-safe). */
  private static boolean windowRefused(byte[] data, int off, int len) {
    return data == null || off < 0 || len < 0 || off > data.length - len;
  }

  /** SWAR first zero-byte index in one word (LE), or -1 when absent. */
  static int firstNulInWord(long word) {
    long hit = (word - SWAR_ONES) & ~word & SWAR_HIGHS;
    return hit == 0L ? -1 : Long.numberOfTrailingZeros(hit) >> 3;
  }

  /**
   * Relative index of the first NUL in {@code data[off, off+len)} (the
   * cstring length), SWAR over full words with a scalar tail. -1 absent,
   * -2 refused window. See Note [W288-e13 CString SWAR Length + UTF-8
   * Span Scans].
   */
  static int indexOfNul(byte[] data, int off, int len) {
    if (windowRefused(data, off, len)) {
      return -2;
    }
    int i = 0;
    while (len - i >= 8) {
      int hit = firstNulInWord(packLE8(data, off + i));
      if (hit >= 0) {
        return i + hit;
      }
      i += 8;
    }
    while (i < len) {
      if (data[off + i] == 0) {
        return i;
      }
      i++;
    }
    return -1;
  }

  /**
   * Length of the leading ASCII run (bytes {@code < 0x80}) of the window:
   * one high-bit AND classifies a full packed word. -2 refused window.
   * See Note [W288-e13 CString SWAR Length + UTF-8 Span Scans].
   */
  static int asciiSpan(byte[] data, int off, int len) {
    if (windowRefused(data, off, len)) {
      return -2;
    }
    int i = 0;
    while (len - i >= 8) {
      long hit = packLE8(data, off + i) & SWAR_HIGHS;
      if (hit != 0L) {
        return i + (Long.numberOfTrailingZeros(hit) >> 3);
      }
      i += 8;
    }
    while (i < len && (data[off + i] & 0x80) == 0) {
      i++;
    }
    return i;
  }

  /** Continuation byte {@code 10xxxxxx} at absolute index {@code at}. */
  private static boolean isCont(byte[] data, int off, int at, int len) {
    return at < len && (data[off + at] & 0xC0) == 0x80;
  }

  /**
   * Length of the leading structurally-valid UTF-8 span of the window:
   * ASCII fast lane, then 2/3/4-byte sequences with continuation checks
   * and overlong/surrogate/range refusals ending the span *before* the
   * offending sequence. -2 refused window. See Note [W288-e13 CString
   * SWAR Length + UTF-8 Span Scans].
   */
  static int utf8Span(byte[] data, int off, int len) {
    if (windowRefused(data, off, len)) {
      return -2;
    }
    int i = 0;
    while (i < len) {
      int b0 = data[off + i] & 0xFF;
      if (b0 < 0x80) {
        i++;
      } else if ((b0 & 0xE0) == 0xC0) {
        if (!isCont(data, off, i + 1, len)) {
          break;
        }
        int cp = ((b0 & 0x1F) << 6) | (data[off + i + 1] & 0x3F);
        if (cp < 0x80) {
          break;
        }
        i += 2;
      } else if ((b0 & 0xF0) == 0xE0) {
        if (!isCont(data, off, i + 1, len) || !isCont(data, off, i + 2, len)) {
          break;
        }
        int cp = ((b0 & 0x0F) << 12) | ((data[off + i + 1] & 0x3F) << 6)
            | (data[off + i + 2] & 0x3F);
        if (cp < 0x800 || (cp >= 0xD800 && cp <= 0xDFFF)) {
          break;
        }
        i += 3;
      } else if ((b0 & 0xF8) == 0xF0) {
        if (!isCont(data, off, i + 1, len) || !isCont(data, off, i + 2, len)
            || !isCont(data, off, i + 3, len)) {
          break;
        }
        int cp = ((b0 & 0x07) << 18) | ((data[off + i + 1] & 0x3F) << 12)
            | ((data[off + i + 2] & 0x3F) << 6) | (data[off + i + 3] & 0x3F);
        if (cp < 0x10000 || cp > 0x10FFFF) {
          break;
        }
        i += 4;
      } else {
        break;
      }
    }
    return i;
  }

  /**
   * B3: hoisted constructor identity keys. Each is a pure function of
   * constants, so interning them once per class-load removes the per-attempt
   * {@link java.util.LinkedHashMap} plus {@code Json.render} inside {@link
   * ConcSyncIntrinsic#conKey}. Values are byte-identical to per-attempt calls.
   */
  private static final String K_CHAR =
      ConcSyncIntrinsic.conKey("ghc-internal", "GHC.Internal.Types", "C#");
  private static final String K_CONS =
      ConcSyncIntrinsic.conKey("ghc-internal", "GHC.Internal.Types", ":");
  private static final String K_NIL =
      ConcSyncIntrinsic.conKey("ghc-internal", "GHC.Internal.Types", "[]");
  private static final String K_TRUE =
      ConcSyncIntrinsic.conKey("ghc-internal", "GHC.Internal.Types", "True");
  private static final String K_FALSE =
      ConcSyncIntrinsic.conKey("ghc-internal", "GHC.Internal.Types", "False");

  /**
   * B3: live (non-void) result reps without a per-attempt {@code ArrayList}
   * regrow: one pre-sized list plus a single pass.
   *
   * <p>B3-2: indexed loop — the enhanced-for allocated an {@code Iterator}
   * on every call-site attempt.
   *
   * <p>W194-02: or null when any rep is null — a null rep is malformed,
   * so the caller refuses instead of dereferencing it.
   */
  private static List<Rep> liveReps(List<Rep> typeReps) {
    if (typeReps == null) {
      return new ArrayList<>(0);
    }
    List<Rep> live = new ArrayList<>(typeReps.size());
    for (int i = 0, n = typeReps.size(); i < n; i++) {
      Rep r = typeReps.get(i);
      if (r == null) {
        return null;
      }
      if (!r.isVoid()) {
        live.add(r);
      }
    }
    return live;
  }

  /** B3: cold refusal construction, out of the hot dispatcher. */
  private static Codegen.Failure failEmission(Throwable t) {
    return new Codegen.Failure("cstring intrinsic emission failed: " + t);
  }

  /** B3: cold refusal construction, out of the hot dispatcher. */
  private static Codegen.Failure failImportLoad(Throwable t) {
    return new Codegen.Failure("cstring intrinsic importLoad: " + t);
  }

  /** B3: cold refusal construction, out of the hot dispatcher. */
  private static Codegen.Failure failDeliver(Throwable t) {
    return new Codegen.Failure("cstring intrinsic deliver: " + t);
  }

  /** B3: cold refusal construction, out of the hot dispatcher. */
  private static Codegen.Failure failFallback(Throwable t) {
    return new Codegen.Failure("cstring intrinsic fallback: " + t);
  }

  /**
   * Readers for the private {@code Codegen.doc} / {@code thisClass} fields
   * and the private delivery/call helpers (same pattern as {@link
   * ConcSyncIntrinsic}): the hook itself stays a few lines while all
   * emission lives here.
   */
  private static final MethodHandle DOC;
  private static final MethodHandle THIS_CLASS;
  private static final MethodHandle DELIVER;
  private static final MethodHandle CALL;
  private static final MethodHandle WRITE_ARGS;
  private static final MethodHandle SET_NEXT;
  private static final MethodHandle IMPORT_LOAD;

  static {
    try {
      MethodHandles.Lookup priv =
          MethodHandles.privateLookupIn(Codegen.class, MethodHandles.lookup());
      DOC = priv.findGetter(Codegen.class, "doc", Jstg.Doc.class);
      THIS_CLASS = priv.findGetter(Codegen.class, "thisClass", ClassDesc.class);
      DELIVER = priv.findVirtual(Codegen.class, "deliver",
          MethodType.methodType(void.class, List.class, Codegen.Cont.class, Codegen.Method.class));
      CALL = priv.findVirtual(Codegen.class, "call",
          MethodType.methodType(void.class, List.class, Consumer.class, Codegen.Cont.class,
              Codegen.Method.class));
      WRITE_ARGS = priv.findVirtual(Codegen.class, "writeArgs",
          MethodType.methodType(void.class, List.class, Codegen.Method.class));
      SET_NEXT = priv.findVirtual(Codegen.class, "setNext",
          MethodType.methodType(void.class, Consumer.class, Codegen.Method.class));
      IMPORT_LOAD = priv.findVirtual(Codegen.class, "importLoad",
          MethodType.methodType(Consumer.class, Ident.class, Closure.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /*
   * Note [W194-02 CString Call-Site Null Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The call-site hook below indexes shape fields directly (top arity,
   * f unit/module/name, vals positions, callee reps, doc constructors),
   * so a null carrier/AST node used to surface as the JVM's own
   * NullPointerException with no intrinsic attribution, a null
   * entry name as the switch's own NullPointerException, an empty vals
   * list in the predicate lane as the JVM's own
   * IndexOutOfBoundsException, and an unknown own-module side as the
   * equals receiver's NullPointerException. Every entry therefore
   * refuses fail-closed (returns false: the reference Haskell body
   * runs) on any null hook/AST/binder/builder input, on a null entry
   * name, on null vals elements, and on a vals shape the lane cannot
   * index; the arity and negative-count gates behind keep their exact
   * reference-body routing. Valid shapes emit byte-identical bodies.
   * NUL-terminator semantics stay explicit per lane (UNPACK/APPEND/FOLDR
   * terminate at the first in-span NUL; NBYTES is NUL-transparent and
   * answers the shared nil for count <= 0 without dereferencing); the
   * statically-known negative NBYTES count keeps the reference body.
   */
  private enum UnpackKind {
    UNPACK,
    UNPACK_UTF8,
    APPEND,
    APPEND_UTF8,
    NBYTES,
    FOLDR,
    FOLDR_UTF8;

    static UnpackKind match(String name) {
      if (name == null) {
        return null;
      }
      return switch (name) {
        case "unpackCString#" -> UNPACK;
        case "unpackCStringUtf8#" -> UNPACK_UTF8;
        case "unpackAppendCString#" -> APPEND;
        case "unpackAppendCStringUtf8#" -> APPEND_UTF8;
        case "unpackNBytes#" -> NBYTES;
        case "unpackFoldrCString#" -> FOLDR;
        case "unpackFoldrCStringUtf8#" -> FOLDR_UTF8;
        default -> null;
      };
    }

    int arity() {
      return switch (this) {
        case UNPACK, UNPACK_UTF8 -> 1;
        case APPEND, APPEND_UTF8, NBYTES -> 2;
        case FOLDR, FOLDR_UTF8 -> 3;
      };
    }
  }

  private enum PredKind {
    IS_SPACE("isSpace"),
    IS_DIGIT("isDigit"),
    IS_OCT_DIGIT("isOctDigit"),
    IS_HEX_DIGIT("isHexDigit"),
    IS_ALPHA("isAlpha"),
    IS_ALPHA_NUM("isAlphaNum"),
    IS_UPPER("isUpper"),
    IS_LOWER("isLower"),
    IS_ASCII("isAscii");

    final String method;

    PredKind(String method) {
      this.method = method;
    }

    /**
     * B3-2: name switch dispatch. The previous linear scan over {@code
     * values()} allocated the values array and ran a string-equals chain
     * on every call-site attempt; the switch keeps the identical
     * classification with a single hash dispatch.
     *
     * <p>B3-2 follow-up: length-stratified dispatch. The nine names take
     * only two lengths (7 for the 5-letter suffixes, 10 for the 8-letter
     * ones), so a length gate plus two small switches keeps this hot
     * dispatcher under C2's {@code FreqInlineSize} with identical
     * fail-closed classification.
     */
    static PredKind match(String unit, String module, String name) {
      boolean unicode =
          "ghc-internal".equals(unit) && "GHC.Internal.Unicode".equals(module);
      boolean dataChar =
          ("base".equals(unit) || (unit != null && unit.startsWith("base-")))
              && "Data.Char".equals(module);
      if (!unicode && !dataChar) {
        return null;
      }
      if (name == null) {
        return null;
      }
      return switch (name.length()) {
        case 7 -> match5(name);
        case 10 -> match8(name);
        default -> null;
      };
    }

    /** Predicates spelled {@code is} plus five letters. */
    private static PredKind match5(String name) {
      return switch (name) {
        case "isSpace" -> IS_SPACE;
        case "isDigit" -> IS_DIGIT;
        case "isAlpha" -> IS_ALPHA;
        case "isUpper" -> IS_UPPER;
        case "isLower" -> IS_LOWER;
        case "isAscii" -> IS_ASCII;
        default -> null;
      };
    }

    /** Predicates spelled {@code is} plus eight letters. */
    private static PredKind match8(String name) {
      return switch (name) {
        case "isOctDigit" -> IS_OCT_DIGIT;
        case "isHexDigit" -> IS_HEX_DIGIT;
        case "isAlphaNum" -> IS_ALPHA_NUM;
        default -> null;
      };
    }
  }

  /**
   * Emit the fused call-site fast path when the callee is a supported
   * unpack worker or Latin-1 predicate.
   *
   * @return {@code true} when the fast path plus the normal call fallback
   *     was emitted (caller returns); {@code false} otherwise
   */
  public static boolean emitCallSiteIfApplicable(
      Codegen cg, Ident f, Admission.Top top, Closure callee, List<Codegen.Val> vals,
      Codegen.Cont k, Codegen.Method m) throws Codegen.Failure {
    // See Note [W194-02 CString Call-Site Null Guards]: any null
    // hook/AST/binder/builder input keeps the reference body.
    if (cg == null || f == null || top == null || callee == null || vals == null
        || k == null || m == null) {
      return false;
    }
    if (top.kind() != Admission.TopKind.FUNCTION) {
      return false;
    }
    UnpackKind kind = null;
    PredKind pred = null;
    if ("ghc-internal".equals(f.unit()) && "GHC.Internal.CString".equals(f.module())) {
      kind = UnpackKind.match(f.name());
    }
    if (kind == null) {
      pred = PredKind.match(f.unit(), f.module(), f.name());
    }
    if (kind == null && pred == null) {
      return false;
    }
    final Jstg.Doc doc;
    final ClassDesc thisClass;
    try {
      doc = (Jstg.Doc) DOC.invoke(cg);
      thisClass = (ClassDesc) THIS_CLASS.invoke(cg);
    } catch (Throwable t) {
      return false;
    }
    if (doc == null || thisClass == null || doc.constructors() == null) {
      return false;
    }
    // Own-module calls keep the reference body (as does any module that
    // happens to share the callee's module name). An unknown side keeps
    // the reference body too: without both names the call cannot be
    // proven cross-module.
    if (f.module() == null || doc.module() == null || f.module().equals(doc.module())) {
      return false;
    }
    int want = kind != null ? kind.arity() : 1;
    if (top.arity() != want || vals.size() != want) {
      return false;
    }
    // The result is a lifted box on every supported shape ([Char], a
    // lifted fold result, Bool); anything else keeps the reference body.
    List<Rep> typeReps = callee.typeReps();
    if (typeReps != null) {
      List<Rep> live = liveReps(typeReps);
      if (live == null || live.size() != 1 || live.get(0).kind() != Rep.Kind.LIFTED) {
        return false;
      }
    }
    Map<String, Jstg.Constructor> ctors = doc.constructors();
    // B3 hoisted key (byte-identical to the per-attempt conKey call).
    String kChar = K_CHAR;
    if (!ctors.containsKey(kChar)) {
      return false;
    }
    try {
      if (kind != null) {
        return emitUnpack(cg, f, callee, vals, k, m, doc, thisClass, ctors, kChar, kind);
      }
      return emitPred(cg, f, callee, vals, k, m, doc, thisClass, ctors, kChar, pred);
    } catch (Codegen.Failure e) {
      throw e;
    } catch (Throwable t) {
      throw failEmission(t);
    }
  }

  private static boolean emitUnpack(
      Codegen cg, Ident f, Closure callee, List<Codegen.Val> vals,
      Codegen.Cont k, Codegen.Method m, Jstg.Doc doc, ClassDesc thisClass,
      Map<String, Jstg.Constructor> ctors, String kChar, UnpackKind kind)
      throws Throwable {
    // w188-06: fail closed on call-site arity surprise. The dispatcher
    // above already gates `top.arity()`/`vals.size()`, but this emitter
    // indexes `vals.get(1)`/`vals.get(2)` by kind, so it re-checks the
    // exact arity instead of surfacing an unattributed
    // `IndexOutOfBoundsException` on any malformed shape.
    if (vals.size() != kind.arity()) {
      return false;
    }
    // See Note [W194-02 CString Call-Site Null Guards]: a null vals
    // element keeps the reference body instead of dereferencing it.
    for (int i = 0, n = vals.size(); i < n; i++) {
      if (vals.get(i) == null) {
        return false;
      }
    }
    // B3 hoisted keys (byte-identical to the per-attempt conKey calls).
    String kCons = K_CONS;
    String kNil = K_NIL;
    if (!ctors.containsKey(kCons) || !ctors.containsKey(kNil)) {
      return false;
    }
    Codegen.Val addr = vals.get(0);
    if (!addr.ref() || addr.local() == null) {
      return false;
    }
    Codegen.Val second = kind.arity() >= 2 ? vals.get(1) : null;
    if (second != null && kind != UnpackKind.NBYTES) {
      if (!second.ref() || second.local() == null) {
        return false;
      }
    }
    if (kind == UnpackKind.NBYTES) {
      if (second.local() == null && second.word() == null) {
        return false;
      }
      if (second.local() != null && second.ref()) {
        return false;
      }
      // w188-06: a statically-known negative `unpackNBytes#` count keeps
      // the reference body. The fused `tryUnpackNBytes` entry answers the
      // shared nil for `count <= 0`, but the reference equations own the
      // degenerate answer (nil without touching the buffer or fuel);
      // declining routes it through the exact reference path. A negative
      // `Int#` constant can only arrive from a buggy caller or a `Word#`
      // bit pattern, so the fast path must not claim it.
      if (second.word() != null && second.word() < 0L) {
        return false;
      }
    }
    if ((kind == UnpackKind.FOLDR || kind == UnpackKind.FOLDR_UTF8)) {
      Codegen.Val fn = vals.get(1);
      Codegen.Val z = vals.get(2);
      if (!fn.ref() || fn.local() == null || !z.ref() || z.local() == null) {
        return false;
      }
    }
    int ciCons = cg.cons.computeIfAbsent(kCons, x -> cg.cons.size());
    int ciChar = cg.cons.computeIfAbsent(kChar, x -> cg.cons.size());
    int siNil = -1;
    if (kind == UnpackKind.UNPACK || kind == UnpackKind.UNPACK_UTF8
        || kind == UnpackKind.NBYTES) {
      siNil = ConcSyncIntrinsic.registerNullary(cg, kNil, ctors);
    }
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(addr.local().slot());
    String runtimeMethod;
    MethodTypeDesc runtimeMt;
    switch (kind) {
      case UNPACK, UNPACK_UTF8 -> {
        ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciCons);
        ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciChar);
        ConcSyncIntrinsic.loadStatic(cb, thisClass, siNil);
        boolean utf8 = kind == UnpackKind.UNPACK_UTF8;
        runtimeMethod = utf8 ? "tryUnpackCStringUtf8" : "tryUnpackCString";
        runtimeMt = MT_TRY_UNPACK;
      }
      case APPEND, APPEND_UTF8 -> {
        cb.aload(second.local().slot());
        ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciCons);
        ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciChar);
        boolean utf8 = kind == UnpackKind.APPEND_UTF8;
        runtimeMethod = utf8 ? "tryUnpackAppendCStringUtf8" : "tryUnpackAppendCString";
        runtimeMt = MT_TRY_APPEND;
      }
      case NBYTES -> {
        loadWord(second, cb);
        ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciCons);
        ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciChar);
        ConcSyncIntrinsic.loadStatic(cb, thisClass, siNil);
        runtimeMethod = "tryUnpackNBytes";
        runtimeMt = MT_TRY_NBYTES;
      }
      // w188-06: explicit NUL-scan routing — every `UnpackKind` names its
      // exact runtime entry. The `UNPACK`/`APPEND`/`FOLDR` drivers are
      // NUL-terminating (first in-span NUL or the virtual terminator ends
      // the spine); `tryUnpackNBytes` is NUL-transparent (NUL bytes,
      // including the virtual terminator, decode as elements). The
      // residual `default` arm declines: a future kind keeps the
      // reference body until its NUL semantics are routed explicitly
      // above, instead of silently riding the foldr driver with the
      // wrong stack shape and NUL contract.
      case FOLDR, FOLDR_UTF8 -> {
        Codegen.Val fn = vals.get(1);
        Codegen.Val z = vals.get(2);
        cb.aload(fn.local().slot());
        cb.aload(z.local().slot());
        ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciChar);
        boolean utf8 = kind == UnpackKind.FOLDR_UTF8;
        runtimeMethod = utf8 ? "tryFoldrCStringUtf8" : "tryFoldrCString";
        runtimeMt = MT_TRY_FOLDR;
      }
      default -> {
        return false;
      }
    }
    cb.invokestatic(CD_CSTRINGOPS, runtimeMethod, runtimeMt);
    // Miss reference: the single unique sentinel answers by identity.
    Label hit = cb.newLabel();
    cb.dup();
    cb.getstatic(CD_CSTRINGOPS, "UNPACK_MISS", CD_Object);
    cb.if_acmpne(hit);
    cb.pop();
    emitFallback(cg, f, callee, vals, k, m, cb);
    cb.labelBinding(hit);
    Codegen.Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(cg, List.of(new Codegen.Val(out, null)), k, m);
    return true;
  }

  private static boolean emitPred(
      Codegen cg, Ident f, Closure callee, List<Codegen.Val> vals,
      Codegen.Cont k, Codegen.Method m, Jstg.Doc doc, ClassDesc thisClass,
      Map<String, Jstg.Constructor> ctors, String kChar, PredKind pred)
      throws Throwable {
    // See Note [W194-02 CString Call-Site Null Guards]: the predicate
    // lane takes exactly one value; anything else (including a null
    // element) keeps the reference body instead of indexing blindly.
    if (vals.size() != 1 || vals.get(0) == null) {
      return false;
    }
    Codegen.Val arg = vals.get(0);
    if (!arg.ref() || arg.local() == null) {
      return false;
    }
    // B3 hoisted keys (byte-identical to the per-attempt conKey calls).
    String kTrue = K_TRUE;
    String kFalse = K_FALSE;
    if (!ctors.containsKey(kTrue) || !ctors.containsKey(kFalse)) {
      return false;
    }
    int ciChar = cg.cons.computeIfAbsent(kChar, x -> cg.cons.size());
    int siTrue = ConcSyncIntrinsic.registerNullary(cg, kTrue, ctors);
    int siFalse = ConcSyncIntrinsic.registerNullary(cg, kFalse, ctors);
    CodeBuilder cb = m.cb;
    Codegen.Local infoChar = m.alloc(true);
    cb.aload(0);
    cb.getfield(thisClass, "cons", Codegen.CD_INFO_ARR);
    cb.ldc(ciChar);
    cb.aaload();
    cb.astore(infoChar.slot());
    Label miss = cb.newLabel();
    cb.aload(arg.local().slot());
    cb.instanceOf(CD_W1);
    cb.ifeq(miss);
    cb.aload(arg.local().slot());
    cb.checkcast(CD_W1);
    cb.getfield(CD_W1, "info", Codegen.CD_INFO);
    cb.aload(infoChar.slot());
    cb.if_acmpne(miss);
    cb.aload(arg.local().slot());
    cb.checkcast(CD_W1);
    cb.getfield(CD_W1, "w0", CD_long);
    cb.l2i();
    // Range checks must reach the miss target with an empty stack (the
    // verifier merges all miss entries with the empty-stack fallback),
    // so each failing check pops its leftover before going to miss.
    Label nonNeg = cb.newLabel();
    cb.dup();
    cb.ifge(nonNeg);
    cb.pop();
    cb.goto_(miss);
    cb.labelBinding(nonNeg);
    Label inRange = cb.newLabel();
    cb.dup();
    cb.ldc(256);
    cb.if_icmplt(inRange);
    cb.pop();
    cb.goto_(miss);
    cb.labelBinding(inRange);
    cb.invokestatic(CD_CHARPRED, pred.method, MT_PRED);
    Label isFalse = cb.newLabel();
    Label done = cb.newLabel();
    cb.ifeq(isFalse);
    ConcSyncIntrinsic.loadStatic(cb, thisClass, siTrue);
    cb.goto_(done);
    cb.labelBinding(isFalse);
    ConcSyncIntrinsic.loadStatic(cb, thisClass, siFalse);
    cb.labelBinding(done);
    Codegen.Local out = m.alloc(true);
    cb.astore(out.slot());
    deliver(cg, List.of(new Codegen.Val(out, null)), k, m);
    cb.labelBinding(miss);
    emitFallback(cg, f, callee, vals, k, m, cb);
    return true;
  }

  /** Load one word-lane value: a constant or a long local. */
  private static void loadWord(Codegen.Val v, CodeBuilder cb) {
    if (v.local() == null) {
      cb.ldc(v.word().longValue());
    } else {
      cb.lload(v.local().slot());
    }
  }

  @SuppressWarnings("unchecked")
  private static java.util.function.Consumer<CodeBuilder> importLoad(
      Codegen cg, Ident f, Closure callee) throws Throwable {
    try {
      return (java.util.function.Consumer<CodeBuilder>) IMPORT_LOAD.invoke(cg, f, callee);
    } catch (Codegen.Failure e) {
      throw e;
    } catch (Throwable t) {
      throw failImportLoad(t);
    }
  }

  private static void deliver(
      Codegen cg, List<Codegen.Val> vals, Codegen.Cont k, Codegen.Method m)
      throws Codegen.Failure {
    try {
      DELIVER.invoke(cg, vals, k, m);
    } catch (Codegen.Failure e) {
      throw e;
    } catch (Throwable t) {
      throw failDeliver(t);
    }
  }

  private static void emitFallback(
      Codegen cg, Ident f, Closure callee, List<Codegen.Val> vals,
      Codegen.Cont k, Codegen.Method m, CodeBuilder cb) throws Codegen.Failure {
    try {
      if (k instanceof Codegen.Tail) {
        WRITE_ARGS.invoke(cg, vals, m);
        SET_NEXT.invoke(cg, importLoad(cg, f, callee), m);
        cb.ldc(Abi.CONTINUE);
        cb.ireturn();
      } else {
        CALL.invoke(cg, vals, importLoad(cg, f, callee), k, m);
      }
    } catch (Codegen.Failure e) {
      throw e;
    } catch (Throwable t) {
      throw failFallback(t);
    }
  }
}
