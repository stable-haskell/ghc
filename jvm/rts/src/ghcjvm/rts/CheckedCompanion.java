// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFileAttributes;
import java.nio.file.attribute.PosixFilePermission;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Explicit C-only checked companion invocation (user-approved path): at
 * invocation only, validate an independently pinned immutable Nix manifest
 * and its sibling image, then downcall one allowlisted export (signed
 * integral parameters, or the canonical nullary {@code void->void})
 * through a strict matching FFM descriptor.
 *
 * <p>The manifest is named solely by the {@code GHC_JVM_TEST_C_INDEX}
 * environment variable and must have the exact pinned form {@code
 * /nix/store/<32 nixhash>-ghc-jvm-pixel-c-companions/manifest.json}. The
 * requested image SHA-256 selects exactly one manifest library; that
 * library must declare the requested symbol with exactly its signature
 * (every declared symbol is validated, selected or not), the sibling
 * image must be a regular read-only non-symlink file whose digest
 * equals the selected SHA-256, and every
 * argument must fit its signed width. The export is then resolved only
 * from that exact image: there is no process/default lookup, no embedded
 * library registration and no fallback of any kind. Manifest, its
 * directory and the image must additionally be root-owned: a lookalike
 * pinned-form path owned by an unprivileged user is an unowned spoof and
 * refuses. The manifest bytes are canonical JSON only (see {@link
 * #parseManifest}): sorted keys at every level, compact, no trailing
 * bytes, integer {@code version} 1.
 *
 * <p>Loading this class does not read the environment, the manifest or the
 * image and loads no library; all validation and loading happen inside
 * {@link #invoke}. Every refusal is a deterministic {@link
 * IllegalStateException} whose message starts {@code REFUSED:}. The errno
 * discipline mirrors the generic downcall session: the pre-call {@link
 * DeviceErrno} value is published into the capture segment, the captured
 * post-call errno becomes the Haskell errno on success, and a failed
 * downcall restores the pre-call value. C stdio is marked dirty before and
 * after the call, exactly as for every other downcall.
 *
 * <p>Supported signature grammar (the whole contract): either the
 * canonical nullary {@code void->void} (zero parameters), or 1..8
 * parameters, each one of {@code int8}, {@code int16}, {@code int32},
 * {@code int64}, {@code intptr}, {@code uintptr}, and a {@code void}
 * result (the pointer-sized tokens are full-width integer values on
 * this lane only, never value-lane positions; the text is {@code
 * p1,...,pn->void} with no spaces. Nothing else is ever accepted there:
 * in particular {@code ->void}, a {@code void} token mixed with any other
 * parameter, and any non-{@code void} result always refuse on the void
 * lane. The safe-scheduling doors narrow this further, exactly:
 * {@link #invokeNullaryVoid} admits only {@code void->void}, and {@link
 * #invokeSignedVoid} admits only the nonempty 1..8 signed-parameter
 * shapes; neither admits the other's shape.
 *
 * <p>The separate, distinct value grammar (only {@link #invokeValue})
 * accepts 1..10 parameters each drawn from {@code int8}, {@code int16},
 * {@code int32}, {@code int64}, {@code uint8}, {@code uint16},
 * {@code uint32} and a single result drawn from the same seven tokens,
 * or exactly the canonical nullary {@code void->int64} (zero parameters
 * carried by an empty argument array, an {@code int64} result; no other
 * nullary expansion);
 * {@code uintN} denotes the GHC {@code wordN} lane. Signed arguments
 * must lie in their signed range and signed results sign-extend
 * ({@code int64} admits the full {@code long} range and returns it
 * unchanged); unsigned arguments must lie in {@code 0..2^N-1} and
 * unsigned results zero-extend. No {@code uint64} lane is admitted.
 * {@link #invoke}
 * denies every non-{@code void} result shape and {@link #invokeValue}
 * denies every {@code void} result shape, both before any manifest or
 * image is touched. No other shape is ever accepted on either lane.
 *
 * <p>The third, distinct lane ({@link #invokeByteArrayValue}, reached
 * only through the synchronous {@code MallocOps} door) admits exactly
 * the one pinned text {@code uint8*->uint8} and nothing else: one
 * {@code uint8_t*} parameter and a {@code uint8} result. Its carrier is
 * not a {@code long}: the caller passes the actual guest {@link
 * ByteArray} object at offset {@code 0}, and this class pins it for
 * exactly the duration of the downcall, exposes a bounded native
 * segment over the pinned view at logical offset {@code 0} to C, and
 * unpins (copying any C writes back) in a {@code finally} when this
 * call took the pin. No {@code Addr}, closure, array table or other
 * carrier is accepted, no segment or address ever escapes this class,
 * and the result rides back as a zero-extended {@code long}
 * ({@code 0..255}). The {@code long[]} lanes and every safe scheduling
 * lane refuse this shape outright: a pin lifetime cannot span a park
 * or a worker queue, so there is deliberately no safe door for it.
 *
 * <p>The fourth, distinct lane ({@link #invokePointerIdentityValue},
 * reached through the same synchronous carrier entry) admits exactly
 * the one pinned text {@code void**->uint8} and nothing else: one
 * anonymous {@code void**} array parameter and a {@code uint8} result,
 * for a pinned C definition that only compares {@code arr[0]} with
 * {@code arr[1]} for pointer equality and never dereferences, stores
 * or escapes either slot. Its carrier is the actual guest {@link
 * HsArray} object (the {@code MutableArrayArray#} /
 * {@code MutableArray#} / {@code SmallMutableArray#} value, erased
 * newtypes included -- the identical object arrives) with a logical
 * length of at least two. No guest reference ever crosses to C: this
 * class copies two private anonymous identity tokens into a
 * call-confined native segment and hands C only that segment -- equal
 * guest objects (raw {@code ==}, no link-holder dereference) map to
 * the same token and distinct objects to distinct tokens, so C's own
 * comparison observes exactly guest pointer identity while no real
 * heap address, pinned payload address or {@code Addr} token escapes
 * (INV-FFI-001/002/005). The segment is closed on return, the carrier
 * and its first two slots stay rooted in locals through the downcall,
 * and the result rides back zero-extended ({@code 0..255}). The
 * {@code long[]} lanes and every safe scheduling lane refuse this
 * shape outright, exactly as for {@code uint8*}: the token segment
 * lifetime cannot span a park or a worker queue, so there is
 * deliberately no safe door for it.
 */
@SuppressWarnings("restricted")
final class CheckedCompanion {

  private CheckedCompanion() {}

  private static final String INDEX_ENV = "GHC_JVM_TEST_C_INDEX";
  private static final String STORE_DIR_NAME_SUFFIX = "-ghc-jvm-pixel-c-companions";
  private static final String MANIFEST_NAME = "manifest.json";
  private static final String NIX_BASE32 = "0123456789abcdfghijklmnpqrsvwxyz";
  private static final long MAX_MANIFEST_BYTES = 1L << 20;
  private static final int MAX_LIBRARIES = 128;
  private static final int MAX_SOURCES = 64;
  private static final int MAX_SYMBOLS = 8;
  private static final int MAX_JSON_DEPTH = 16;

  private static final java.lang.foreign.StructLayout CAPTURE_STATE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();
  private static final java.lang.invoke.VarHandle CAPTURED_ERRNO =
      CAPTURE_STATE_LAYOUT.varHandle(
          java.lang.foreign.MemoryLayout.PathElement.groupElement("errno"));

  record SelectedLibrary(
      String image, String sha256, String symbol, List<String> reps, String result) {
    SelectedLibrary(String image, String sha256, String symbol, List<String> reps) {
      this(image, sha256, symbol, reps, "void");
    }
  }

  private record ParsedSignature(List<String> params, String result) {}

  /**
   * Validate the request and the pinned manifest/image, then invoke the
   * single allowlisted export. {@code args[i]} is carried in a {@code long}
   * and must lie in the signed range of parameter {@code i}.
   */
  static void invoke(String sha256, String symbol, String signature, long[] args) {
    ParsedSignature parsed = requireWellFormedRequest(sha256, symbol, signature, args);
    if (parsed.params().contains("uint8*")) {
      throw refuse(
          "void checked companion invocation rejects the uint8* pointer shape"
              + " (synchronous ByteArray carrier door only): "
              + signature);
    }
    if (parsed.params().contains("void**")) {
      throw refuse(
          "void checked companion invocation rejects the void** pointer-identity shape"
              + " (synchronous HsArray carrier door only): "
              + signature);
    }
    if (!parsed.result().equals("void")) {
      throw refuse(
          "void checked companion invocation rejects non-void result signature: " + signature);
    }
    invokeVoidValidated(sha256, symbol, signature, args);
  }

  /**
   * The canonical nullary {@code void->void} request, validated exactly:
   * well-formed sha256/symbol/signature/args, then the parsed shape must
   * be zero parameters with a {@code void} result and the signature text
   * must be exactly {@code "void->void"}. Every other void-grammar shape
   * (1..8 signed parameters) and every value-grammar shape refuses here
   * before any manifest or image is touched. Shared by the fiber
   * submission boundary and the safe worker before lookup.
   */
  static void checkNullaryVoidRequest(String sha256, String symbol, String signature, long[] args) {
    ParsedSignature parsed = requireWellFormedRequest(sha256, symbol, signature, args);
    if (!parsed.result().equals("void") || !parsed.params().isEmpty()
        || !"void->void".equals(signature)) {
      throw refuse(
          "nullary void checked companion invocation requires exactly void->void: "
              + signature);
    }
  }

  /**
   * Validate exactly the canonical nullary {@code void->void} request
   * (see {@link #checkNullaryVoidRequest}), then invoke the void export
   * on the calling (worker) thread. This is the worker leg of the safe
   * door only; the synchronous {@link #invoke} door is unchanged and
   * still admits the wider void grammar. The errno session is the
   * shared downcall session: the pre-call value is published into the
   * capture segment, a failed downcall restores it and refuses, and on
   * success the captured post-call errno is published on this thread's
   * device cell (the safe lane's completion protocol decides whether
   * that cell is ever delivered; see {@code MallocOps}).
   */
  static void invokeNullaryVoid(String sha256, String symbol, String signature, long[] args) {
    checkNullaryVoidRequest(sha256, symbol, signature, args);
    invokeVoidValidated(sha256, symbol, signature, args);
  }

  /**
   * The nonempty signed-void request, validated exactly: well-formed
   * sha256/symbol/signature/args (including per-lane ranges, via {@link
   * #requireWellFormedRequest}), then the parsed shape must be a {@code
   * void} result with 1..8 parameters, every one a signed {@code int8},
   * {@code int16}, {@code int32} or {@code int64} lane, or a
   * pointer-sized {@code intptr}/{@code uintptr} integer value (full
   * {@code long} range, params-only here). The canonical
   * nullary {@code void->void} shape (zero parameters) refuses here --
   * it has its own door ({@link #checkNullaryVoidRequest}) -- as do
   * every value result, every unsigned or pointer lane, and any arity
   * outside 1..8, all before any manifest or image is touched. Shared
   * by the fiber submission boundary and the safe worker before lookup.
   */
  static void checkSignedVoidRequest(String sha256, String symbol, String signature, long[] args) {
    ParsedSignature parsed = requireWellFormedRequest(sha256, symbol, signature, args);
    if (!parsed.result().equals("void")
        || parsed.params().isEmpty()
        || parsed.params().size() > 8) {
      throw refuse(
          "signed void checked companion invocation requires 1..8 signed parameters and a"
              + " void result: "
              + signature);
    }
    for (String param : parsed.params()) {
      switch (param) {
        case "int8", "int16", "int32", "int64", "intptr", "uintptr" -> {}
        default ->
            throw refuse(
                "signed void checked companion invocation requires signed scalar or"
                    + " pointer-sized integer parameters"
                    + " only, got '"
                    + param
                    + "': "
                    + signature);
      }
    }
  }

  /**
   * Validate exactly the nonempty signed-void request (see {@link
   * #checkSignedVoidRequest}), then invoke the void export on the
   * calling (worker) thread. This is the worker leg of the safe door
   * only; the synchronous {@link #invoke} door is unchanged and still
   * admits the nullary shape as well, and the safe-nullary door still
   * admits only {@code void->void}. The errno session is the shared
   * downcall session (see {@link #invokeNullaryVoid}).
   */
  static void invokeSignedVoid(String sha256, String symbol, String signature, long[] args) {
    checkSignedVoidRequest(sha256, symbol, signature, args);
    invokeVoidValidated(sha256, symbol, signature, args);
  }

  /** Manifest/image validation and the void downcall, request already checked. */
  private static void invokeVoidValidated(
      String sha256, String symbol, String signature, long[] args) {
    Path manifest = pinnedManifestPath();
    requireRegularReadOnly(manifest, "pinned manifest", false);
    requireRegularReadOnly(manifest.getParent(), "manifest directory", true);
    SelectedLibrary selected =
        parseManifest(readManifestBytes(manifest), sha256, symbol, signature);
    Path image = manifest.getParent().resolve(selected.image());
    requireRegularReadOnly(image, "companion image", false);
    requireImageDigest(image, selected.sha256());

    downcall(image, selected, args);
  }

  /**
   * Validate the request and the pinned manifest/image, then invoke the
   * single allowlisted export on the calling (worker) thread and return
   * its integral result. {@code args[i]} is carried in a {@code long} and
   * must lie in the range of parameter {@code i}: signed widths require
   * their signed range, {@code uint8}/{@code uint16}/{@code uint32}
   * require {@code 0..2^N-1}. The returned value sign-extends signed
   * widths and zero-extends unsigned widths. Every {@code void} result
   * shape refuses before the manifest or image is touched; use {@link
   * #invoke} for those.
   */
  static long invokeValue(String sha256, String symbol, String signature, long[] args) {
    checkValueRequest(sha256, symbol, signature, args);
    Path manifest = pinnedManifestPath();
    requireRegularReadOnly(manifest, "pinned manifest", false);
    requireRegularReadOnly(manifest.getParent(), "manifest directory", true);
    SelectedLibrary selected =
        parseManifest(readManifestBytes(manifest), sha256, symbol, signature);
    Path image = manifest.getParent().resolve(selected.image());
    requireRegularReadOnly(image, "companion image", false);
    requireImageDigest(image, selected.sha256());

    return downcallValue(image, selected, args);
  }

  /** Shared by the fiber submission boundary and the worker before lookup. */
  static void checkValueRequest(String sha256, String symbol, String signature, long[] args) {
    ParsedSignature parsed = requireWellFormedRequest(sha256, symbol, signature, args);
    if (parsed.params().contains("uint8*")) {
      // The pointer shape has no long[] carrier and no safe door: a
      // ByteArray pin is valid only inside one synchronous call, never
      // across a park or a safe-io queue. Refuse here, at the boundary,
      // before any park, lease or worker leg (and in invokeValue before
      // any manifest or image is touched).
      throw refuse(
          "value checked companion invocation rejects the uint8* pointer shape"
              + " (synchronous ByteArray carrier door only, no safe lane): "
              + signature);
    }
    if (parsed.params().contains("void**")) {
      // No long[] carrier and no safe door either: the identity tokens
      // live in a call-confined segment that exists only inside one
      // synchronous downcall, never across a park or a safe-io queue.
      // Refuse here, at the boundary, before any park, lease or worker
      // leg (and in invokeValue before any manifest or image is touched).
      throw refuse(
          "value checked companion invocation rejects the void** pointer-identity shape"
              + " (synchronous HsArray carrier door only, no safe lane): "
              + signature);
    }
    if (parsed.result().equals("void")) {
      throw refuse(
          "value checked companion invocation rejects void result signature: " + signature);
    }
  }

  /**
   * Synchronous checked pointer calls. The exact {@code void**->uint8}
   * signature at offset zero delegates to {@link #invokePointerIdentityValue}.
   * The remainder of this contract covers only the ByteArray path.
   *
   * <p>The signature for a ByteArray is exactly
   * {@code "uint8*->uint8"}; {@code offset} is exactly {@code 0} (the
   * byte C reads is logical byte {@code 0}); {@code carrier} is the
   * actual guest {@link ByteArray} object (the {@code unlifted}
   * {@code MutableByteArray#} value, erased newtypes included -- the
   * identical object arrives) with a non-empty logical payload, not
   * concurrently shrunk, resized, unpinned or written by any other
   * thread for the duration of the call. A frozen carrier is admitted
   * only when already pinned (canonical native storage); a frozen
   * unpinned carrier would expose only a detached ephemeral snapshot
   * whose C writes could never reach guest storage, so it refuses.
   * The call is {@code ccall unsafe} only: it runs inline, never
   * parks, never queues on the safe-io lane, and registers no
   * callback or upcall.
   *
   * <p>Lifetime and visibility: no pin is taken until manifest and
   * image provenance have passed, so a provenance refusal leaves the
   * carrier bit-for-bit untouched. That manifest/image filesystem
   * work runs outside the carrier's pin monitor; the carrier state
   * (non-empty, frozen-only-when-pinned) is then rechecked under the
   * monitor, so a racing unpin during the I/O window refuses instead
   * of exposing the detached ephemeral snapshot {@code pin()} returns
   * for a frozen unpinned alias. The pin (or the borrow of an
   * existing pin, both marked native-touched exactly as the generic
   * FFI carrier path does) happens under the carrier's pin monitor,
   * which is the same monitor that serializes {@code pin()}/
   * {@code unpin()}/{@code shrink()}/{@code resize()} and drains the
   * fast-store epoch before the heap-to-native copy in {@code pin()}:
   * the segment C reads therefore reflects every Haskell write that
   * happened-before this call, the segment length is the logical
   * length at pin time re-read under that monitor, and the monitor
   * is held through the downcall itself (this shape registers no
   * upcall, so holding it cannot deadlock on a callback), so no
   * alias can shrink, resize or unpin mid-call and orphan the view
   * C is reading or writing. The owned pin is released in a
   * {@code finally} <em>inside the same monitor hold</em> (see {@link
   * #loanByteArrayForCall}), so no second borrower can pin in the gap
   * between the downcall returning and the copy-back unpin, and that
   * monitor-held copy-back makes every C write happen-before any
   * later Haskell read. The bounded direct segment (length =
   * logical payload length, base = logical offset {@code 0}) and the
   * carrier and buffer behind it are held in locals and fenced after
   * the downcall returns; neither the segment nor its address is
   * returned, stored, or otherwise allowed to escape, and C receives
   * only a machine address valid for this one call.
   *
   * <p>Every refusal is a deterministic {@code REFUSED:}
   * {@link IllegalStateException} before any downcall: wrong signature
   * text, non-zero offset, a null carrier, any carrier that is not a
   * {@link ByteArray} (in particular any {@code Addr} or closure), an
   * empty logical payload, a frozen unpinned carrier, or any
   * manifest/image provenance failure inherited unchanged from the
   * value lane. The result is the C {@code uint8_t} zero-extended to
   * {@code 0..255} (a {@code 0xFF} payload byte returns {@code 255},
   * never {@code -1}).
   */
  static long invokeByteArrayValue(
      String sha256, String symbol, String signature, Object carrier, long offset) {
    requireSha256(sha256, "requested image sha256");
    requireCIdentifier(symbol, "symbol");
    // The synchronous carrier entry dispatches by exact signature text
    // to exactly one of the two pinned pointer lanes: the ByteArray
    // lane below, or the pointer-identity lane (offset exactly 0 there
    // too). The entry name is the historical ByteArray door; dispatch
    // is by exact text only, never by carrier probing.
    if ("void**->uint8".equals(signature)) {
      if (offset != 0L) {
        throw refuse(
            "pointer-identity checked companion invocation admits only offset 0, got "
                + offset);
      }
      return invokePointerIdentityValue(sha256, symbol, signature, carrier);
    }
    // Exact-text admission; parseCheckedSignature additionally proves
    // the text is the sole pointer shape in the grammar.
    if (!"uint8*->uint8".equals(signature)) {
      throw refuse(
          "ByteArray checked companion invocation requires exactly uint8*->uint8: "
              + signature);
    }
    parseCheckedSignature(signature);
    if (offset != 0L) {
      throw refuse(
          "ByteArray checked companion invocation admits only offset 0, got " + offset);
    }
    if (!(carrier instanceof ByteArray ba)) {
      throw refuse(
          "ByteArray checked companion carrier is not a ByteArray: "
              + (carrier == null ? "null" : carrier.getClass().getName()));
    }
    // Fail-fast carrier state under the pin monitor (the same monitor
    // pin/unpin/shrink serialize on; pinMonitor() is ensurePin()).
    // The authoritative length is re-read under the monitor at pin
    // time below, after provenance has passed.
    synchronized (ba.pinMonitor()) {
      if (ba.length() <= 0) {
        throw refuse("ByteArray checked companion carrier has an empty logical payload");
      }
      if (ba.isFrozen() && !ba.isPinned()) {
        throw refuse(
            "ByteArray checked companion carrier is frozen and unpinned"
                + " (no canonical native storage to expose)");
      }
    }

    Path manifest = pinnedManifestPath();
    requireRegularReadOnly(manifest, "pinned manifest", false);
    requireRegularReadOnly(manifest.getParent(), "manifest directory", true);
    SelectedLibrary selected =
        parseManifest(readManifestBytes(manifest), sha256, symbol, signature);
    Path image = manifest.getParent().resolve(selected.image());
    requireRegularReadOnly(image, "companion image", false);
    requireImageDigest(image, selected.sha256());

    java.lang.foreign.FunctionDescriptor descriptor =
        java.lang.foreign.FunctionDescriptor.of(
            layoutFor(selected.result()), java.lang.foreign.ValueLayout.ADDRESS);
    // The whole loan interval below (recheck, pin/borrow, mark,
    // downcall, owned unpin) is the one package-private primitive
    // loanByteArrayForCall: manifest I/O above ran outside the pin
    // monitor, and the loan rechecks the carrier state inside it.
    // The segment is handed only to the downcall inside the body;
    // it is never returned or stored, so no capability escapes.
    return loanByteArrayForCall(
        ba,
        seg ->
            convertResult(
                selected.result(),
                invokeDowncall(image, selected, descriptor, new Object[] {seg})));
  }

  /**
   * The pointer-identity door for the exact pinned shape: validate
   * ({@code sha256}, {@code symbol}, {@code signature}) against the
   * pinned manifest/image exactly as {@link #invokeByteArrayValue}
   * does, then downcall {@code void ** -> uint8_t} once,
   * synchronously, on the calling thread.
   *
   * <p>Caller contract (the whole of it): {@code signature} is exactly
   * {@code "void**->uint8"}; {@code carrier} is the actual guest
   * {@link HsArray} object ({@code MutableArrayArray#},
   * {@code MutableArray#} or {@code SmallMutableArray#}, erased
   * newtypes included -- the identical object arrives) with a logical
   * length of at least two, not concurrently shrunk, resized or
   * written by any other thread for the duration of the call. The
   * call is {@code ccall unsafe} only: it runs inline, never parks,
   * never queues on the safe-io lane, and registers no callback or
   * upcall.
   *
   * <p>Token discipline (the whole point of this lane): the pinned C
   * ({@code return (arr[0] == arr[1]);}, proved against the pinned
   * pinned pointer-identity companion sources)
   * compares two slot values for equality and returns the boolean; it
   * never dereferences, stores or escapes either slot. No guest
   * reference therefore crosses to C. This method reads slots 0 and 1
   * through the carrier's own VarHandle/frozen accessors (raw
   * references, exactly the guest pointer identity C would observe;
   * no link-holder dereference, which is a CAS matching rule, not
   * pointer identity), then copies two private anonymous identity
   * tokens into a call-confined segment: slot 0's token is the address
   * of a scratch word inside that segment, and slot 1's token is the
   * same address when the two guest objects are raw-identical
   * ({@code ==}) and the neighbouring scratch word otherwise. Equal
   * guest refs thus map to the same token and distinct refs to
   * distinct tokens -- for the only two slots C reads, that mapping is
   * a function of guest identity alone, so C's comparison observes
   * exactly {@code arr[0] == arr[1]} on guest identity, with null
   * slots comparing equal only to null. The tokens are addresses of
   * segment scratch, never a heap address, pinned payload address or
   * {@code Addr} token, so nothing usable escapes even if C misbehaved
   * and retained them; the segment (and with it both tokens) is closed
   * when the call returns.
   *
   * <p>Roots and lifetime: no segment is allocated until manifest and
   * image provenance have passed, so a provenance refusal leaves the
   * carrier bit-for-bit untouched. The carrier state (logical length
   * at least two) is checked fail-fast before provenance and
   * rechecked after it, immediately before the two slot reads. Callers
   * must keep the array quiescent throughout the call. An observed
   * shrink below two elements causes refusal. These length and slot
   * reads give no atomic snapshot under concurrent mutation. The
   * carrier and both slot objects are held in locals and fenced after
   * the downcall returns, so they stay GC-rooted for exactly the call
   * (INV-FFI-002, INV-HEAP-002/005); {@code HsArray} has no pin in the
   * {@code ByteArray} sense because C never touches guest storage --
   * the temporary confined copy is the whole native surface. Neither
   * the segment nor any token is returned, stored or otherwise
   * allowed to escape this class.
   *
   * <p>Every refusal is a deterministic {@code REFUSED:}
   * {@link IllegalStateException} before any downcall: wrong signature
   * text, a null carrier, any carrier that is not an {@link HsArray}
   * (in particular any {@code ByteArray}, {@code Addr} or closure), a
   * logical length below two, or any manifest/image provenance failure
   * inherited unchanged from the value lane. The result is the C
   * {@code uint8_t} zero-extended to {@code 0..255}.
   */
  static long invokePointerIdentityValue(
      String sha256, String symbol, String signature, Object carrier) {
    requireSha256(sha256, "requested image sha256");
    requireCIdentifier(symbol, "symbol");
    // Exact-text admission; parseCheckedSignature additionally proves
    // the text is the sole pointer-identity shape in the grammar.
    if (!"void**->uint8".equals(signature)) {
      throw refuse(
          "pointer-identity checked companion invocation requires exactly void**->uint8: "
              + signature);
    }
    parseCheckedSignature(signature);
    if (!(carrier instanceof HsArray arr)) {
      throw refuse(
          "pointer-identity checked companion carrier is not an HsArray: "
              + (carrier == null ? "null" : carrier.getClass().getName()));
    }
    // Fail-fast carrier state (authoritative recheck after provenance
    // below, immediately before the slot reads).
    if (arr.length() < 2) {
      throw refuse(
          "pointer-identity checked companion carrier logical length "
              + arr.length()
              + " is below the required 2");
    }

    Path manifest = pinnedManifestPath();
    requireRegularReadOnly(manifest, "pinned manifest", false);
    requireRegularReadOnly(manifest.getParent(), "manifest directory", true);
    SelectedLibrary selected =
        parseManifest(readManifestBytes(manifest), sha256, symbol, signature);
    Path image = manifest.getParent().resolve(selected.image());
    requireRegularReadOnly(image, "companion image", false);
    requireImageDigest(image, selected.sha256());

    java.lang.foreign.FunctionDescriptor descriptor =
        java.lang.foreign.FunctionDescriptor.of(
            layoutFor(selected.result()), java.lang.foreign.ValueLayout.ADDRESS);
    // Call-confined temporary copy: two ADDRESS words at offsets 0/8
    // (the void** C reads), scratch token words at offsets 16/24.
    // Closed on every exit; no token or segment escapes.
    try (java.lang.foreign.Arena arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment seg = arena.allocate(32L, 8L);
      if (arr.length() < 2) {
        throw refuse(
            "pointer-identity checked companion carrier logical length "
                + arr.length()
                + " is below the required 2");
      }
      Object elem0;
      Object elem1;
      try {
        elem0 = arr.read(0);
        elem1 = arr.read(1);
      } catch (IndexOutOfBoundsException racing) {
        throw refuse(
            "pointer-identity checked companion carrier shrank below 2 during the call",
            racing);
      }
      long token0 = seg.address() + 16L;
      long token1 = elem0 == elem1 ? token0 : seg.address() + 24L;
      seg.set(java.lang.foreign.ValueLayout.JAVA_LONG, 0L, token0);
      seg.set(java.lang.foreign.ValueLayout.JAVA_LONG, 8L, token1);
      long result =
          convertResult(
              selected.result(),
              invokeDowncall(image, selected, descriptor, new Object[] {seg}));
      java.lang.ref.Reference.reachabilityFence(arr);
      java.lang.ref.Reference.reachabilityFence(elem0);
      java.lang.ref.Reference.reachabilityFence(elem1);
      java.lang.ref.Reference.reachabilityFence(seg);
      return result;
    }
  }

  /**
   * The body of one synchronous ByteArray loan: runs on the loaning
   * thread with the bounded pinned segment valid for exactly that
   * synchronous apply. The segment must not be stored or used after
   * {@code apply} returns; production bodies only hand it to the one
   * downcall.
   */
  interface ByteArrayLoanBody {
    long apply(java.lang.foreign.MemorySegment segment);
  }

  /**
   * The actual synchronous loan interval for the ByteArray carrier
   * door, factored out of {@link #invokeByteArrayValue} so the
   * production manifest-bound read path and the deterministic checks
   * exercise exactly the same code. Package-private: no public
   * surface, and neither the segment nor its address escapes (the
   * result is the body's {@code long} only).
   *
   * <p>Under the carrier's pin monitor, in order: recheck the
   * non-empty and frozen-only-when-pinned state (the authoritative
   * recheck after any manifest I/O window, which callers run outside
   * the monitor); borrow an existing pin or take the pin, marking
   * native-touched on both branches before the body can run; require
   * a direct pinned view and a segment span matching the logical
   * payload re-read under the monitor; then run the body with the
   * monitor held, so alias shrink/resize/unpin serialize behind the
   * whole loan. An owned pin is released in a {@code finally} inside
   * the same monitor hold: copy-back and the pinned-flag clear are
   * atomic against a second borrower, so no pin can slip into a gap
   * between the body returning and the unpin. A borrowed pin is
   * never released here. Any body failure still runs that finally,
   * so an owned pin is cleaned up on the error path too.
   */
  static long loanByteArrayForCall(ByteArray ba, ByteArrayLoanBody body) {
    java.nio.ByteBuffer buf = null;
    java.lang.foreign.MemorySegment seg = null;
    boolean ownedPin = false;
    synchronized (ba.pinMonitor()) {
      boolean wasPinned = ba.isPinned();
      // Recheck under the monitor after the manifest/digest I/O
      // window in the caller (which deliberately runs outside it):
      // a racing unpin/shrink on a mutable alias during that window
      // must refuse here, coherently with the pin below, instead of
      // letting pin() hand back a detached ephemeral snapshot for a
      // now frozen-unpinned carrier whose C writes would be lost.
      if (ba.length() <= 0) {
        throw refuse("ByteArray checked companion carrier has an empty logical payload");
      }
      if (ba.isFrozen() && !wasPinned) {
        throw refuse(
            "ByteArray checked companion carrier is frozen and unpinned"
                + " (no canonical native storage to expose)");
      }
      if (wasPinned) {
        ba.markNativeTouched();
      }
      buf = ba.pin();
      ownedPin = !wasPinned && !ba.isFrozen();
      try {
        if (!wasPinned) {
          // Fresh-pin branch: pin() has just set the shared pinned
          // flag and materialized the native view, so marking now
          // installs/marks the canonical owner (or arms the sticky
          // flag) before the body can run, exactly as the
          // borrowed-pin branch above. Requires the pin monitor.
          ba.markNativeTouched();
        }
        if (!buf.isDirect()) {
          throw refuse("ByteArray checked companion pinned view is not native storage");
        }
        seg = java.lang.foreign.MemorySegment.ofBuffer(buf);
        int pinnedLength = ba.length();
        if (pinnedLength <= 0 || seg.byteSize() != pinnedLength) {
          throw refuse(
              "ByteArray checked companion pinned span "
                  + seg.byteSize()
                  + " does not match the non-empty logical payload "
                  + pinnedLength);
        }
        // Hold the pin monitor through the body: shrink/resize/
        // unpin on any alias serialize on this same monitor, so the
        // bounded segment and its length stay coherent for the whole
        // loan. Callers register no upcall into the carrier, so the
        // monitor is reentrant-only here (pin/mark above already
        // re-enter it) and cannot deadlock on a callback.
        return body.apply(seg);
      } finally {
        java.lang.ref.Reference.reachabilityFence(ba);
        java.lang.ref.Reference.reachabilityFence(buf);
        java.lang.ref.Reference.reachabilityFence(seg);
        if (ownedPin) {
          // Inside the same monitor hold: the copy-back unpin is
          // atomic against a second borrower taking the pin before
          // the owned release lands.
          ba.unpin();
        }
      }
    }
  }

  private static ParsedSignature requireWellFormedRequest(
      String sha256, String symbol, String signature, long[] args) {
    requireSha256(sha256, "requested image sha256");
    requireCIdentifier(symbol, "symbol");
    ParsedSignature parsed = parseCheckedSignature(signature);
    if (args == null) {
      throw refuse("null argument array for checked companion call");
    }
    if (args.length != parsed.params().size()) {
      throw refuse(
          "argument count "
              + args.length
              + " does not match signature arity "
              + parsed.params().size());
    }
    for (int i = 0; i < parsed.params().size(); i++) {
      // The sole pointer tokens carry no long at all; their carriers
      // and lifetimes are validated by invokeByteArrayValue /
      // invokePointerIdentityValue. The long[] lanes refuse them by
      // name above, before any range question.
      if (!parsed.params().get(i).equals("uint8*")
          && !parsed.params().get(i).equals("void**")) {
        requireInRange(parsed.params().get(i), args[i], i);
      }
    }
    return parsed;
  }

  private static IllegalStateException refuse(String detail) {
    return new IllegalStateException("REFUSED: checked companion: " + detail);
  }

  private static IllegalStateException refuse(String detail, Throwable cause) {
    IllegalStateException e = refuse(detail);
    e.initCause(cause);
    return e;
  }

  private static boolean isLowerHex64(String s) {
    if (s == null || s.length() != 64) {
      return false;
    }
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      if (!((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))) {
        return false;
      }
    }
    return true;
  }

  private static void requireSha256(String sha256, String what) {
    if (!isLowerHex64(sha256)) {
      throw refuse(what + " is not 64 lowercase hex characters");
    }
  }

  private static void requireCIdentifier(String symbol, String what) {
    if (symbol == null || symbol.isEmpty() || symbol.length() > 255) {
      throw refuse(what + " is not a non-empty ASCII C identifier");
    }
    char first = symbol.charAt(0);
    if (!isAsciiLetter(first) && first != '_') {
      throw refuse(what + " is not an ASCII C identifier: " + symbol);
    }
    for (int i = 1; i < symbol.length(); i++) {
      char c = symbol.charAt(i);
      if (!isAsciiLetter(c) && !(c >= '0' && c <= '9') && c != '_') {
        throw refuse(what + " is not an ASCII C identifier: " + symbol);
      }
    }
  }

  private static boolean isAsciiLetter(char c) {
    return (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z');
  }

  private static boolean isValueToken(String token) {
    return switch (token) {
      case "int8", "int16", "int32", "int64", "uint8", "uint16", "uint32" -> true;
      default -> false;
    };
  }

  /**
   * The whole supported grammar, parsed independently for the request
   * and for every manifest symbol, so a request only ever selects a
   * manifest symbol declared in exactly the same canonical text:
   *
   * <ul>
   *   <li>void lane: the sole token {@code void} before {@code ->void}
   *       (zero parameters), or
   *       {@code int8|int16|int32|int64|intptr|uintptr} repeated 1..8
   *       times comma-separated, then {@code ->void};</li>
   *   <li>value lane: {@code int8|int16|int32|int64|uint8|uint16|uint32}
   *       repeated 1..10 times comma-separated, then {@code ->} and one
   *       result token drawn from the same seven, or the exact text
   *       {@code void->int64} alone (zero parameters, {@code int64}
   *       result); no other nullary value spelling exists.</li>
   *   <li>ByteArray lane: the exact text {@code uint8*->uint8} alone
   *       (one {@code uint8_t*} parameter, {@code uint8} result); no
   *       other single-pointer token exists in this grammar.</li>
   *   <li>Pointer-identity lane: the exact text {@code void**->uint8}
   *       alone (one anonymous {@code void**} array parameter,
   *       {@code uint8} result); no other double-pointer token exists
   *       in this grammar.</li>
   * </ul>
   *
   * No spaces anywhere. {@code ->void} (empty params) and any {@code
   * void} token mixed into a parameter list always refuse. Which lane a
   * parsed shape may use is decided by the caller ({@link #invoke}
   * denies non-{@code void} results, {@link #invokeValue} denies {@code
   * void} results), never here.
   */
  private static ParsedSignature parseCheckedSignature(String signature) {
    if (signature == null || signature.isEmpty()) {
      throw refuse("signature is empty");
    }
    for (int i = 0; i < signature.length(); i++) {
      if (signature.charAt(i) <= ' ') {
        throw refuse("signature contains whitespace: " + signature);
      }
    }
    int arrow = signature.indexOf("->");
    if (arrow < 0 || arrow != signature.lastIndexOf("->")) {
      throw refuse("signature has no single '->' separator: " + signature);
    }
    String result = signature.substring(arrow + 2);
    String params = signature.substring(0, arrow);
    if (signature.equals("void->int64")) {
      // The one pinned nullary value shape, admitted as an exact string
      // only (mirroring the manifest validators): zero parameters
      // carried by an empty argument array (no fake argument and no
      // void parameter lane), one int64 result (e.g. upstream ffi018
      // HsInt64 f(void)). Every other nullary spelling or result
      // refuses below.
      return new ParsedSignature(List.of(), "int64");
    }
    if (signature.equals("uint8*->uint8")) {
      // The one pinned pointer shape, admitted as an exact string only
      // (mirroring the manifest validators): one uint8_t* parameter
      // carried by a pinned ByteArray, one uint8 result. Every other
      // pointer spelling, position, arity or result refuses below.
      return new ParsedSignature(List.of("uint8*"), "uint8");
    }
    if (signature.equals("void**->uint8")) {
      // The second pinned pointer shape, admitted as an exact string
      // only (mirroring the manifest validators): one anonymous void**
      // array parameter carried by an HsArray identity-token copy, one
      // uint8 result. Every other double-pointer spelling, position,
      // arity or result refuses below.
      return new ParsedSignature(List.of("void**"), "uint8");
    }
    if (result.equals("void")) {
      if (params.equals("void")) {
        // Canonical nullary form: the sole "void" token denotes zero
        // parameters (empty reps, zero-layout descriptor, no call args).
        // "->void" (empty params) and any "void" mixed into a parameter
        // list below remain refusals.
        return new ParsedSignature(List.of(), "void");
      }
      if (params.isEmpty()) {
        throw refuse("signature declares no parameters: " + signature);
      }
      String[] parts = params.split(",", -1);
      if (parts.length < 1 || parts.length > 8) {
        throw refuse("signature arity " + parts.length + " is outside 1..8: " + signature);
      }
      List<String> reps = new ArrayList<>(parts.length);
      for (String part : parts) {
        switch (part) {
          case "int8", "int16", "int32", "int64", "intptr", "uintptr" -> reps.add(part);
          default ->
              throw refuse(
                  "unsupported parameter type '" + part + "' in signature: " + signature);
        }
      }
      return new ParsedSignature(List.copyOf(reps), "void");
    }
    if (!isValueToken(result)) {
      throw refuse(
          "signature result '"
              + result
              + "' is not void or a supported value result: "
              + signature);
    }
    if (params.isEmpty()) {
      throw refuse("signature declares no parameters: " + signature);
    }
    String[] parts = params.split(",", -1);
    if (parts.length < 1 || parts.length > 10) {
      throw refuse("signature arity " + parts.length + " is outside 1..10: " + signature);
    }
    List<String> reps = new ArrayList<>(parts.length);
    for (String part : parts) {
      if (!isValueToken(part)) {
        throw refuse("unsupported parameter type '" + part + "' in signature: " + signature);
      }
      reps.add(part);
    }
    return new ParsedSignature(List.copyOf(reps), result);
  }

  private static List<String> parseSignature(String signature) {
    return parseCheckedSignature(signature).params();
  }

  private static void requireInRange(String rep, long value, int index) {
    boolean ok =
        switch (rep) {
          case "int8" -> value >= Byte.MIN_VALUE && value <= Byte.MAX_VALUE;
          case "int16" -> value >= Short.MIN_VALUE && value <= Short.MAX_VALUE;
          case "int32" -> value >= Integer.MIN_VALUE && value <= Integer.MAX_VALUE;
          case "int64", "intptr", "uintptr" -> true;
          case "uint8" -> value >= 0 && value <= 255L;
          case "uint16" -> value >= 0 && value <= 65535L;
          case "uint32" -> value >= 0 && value <= 4294967295L;
          default -> throw refuse("unsupported parameter type '" + rep + "'");
        };
    if (!ok) {
      throw refuse("argument " + index + " value " + value + " is outside the " + rep + " range");
    }
  }

  /**
   * The one pinned index form: {@code
   * /nix/store/<32 nixhash>-ghc-jvm-pixel-c-companions/manifest.json}, an
   * already-normalized absolute path with exactly those components. Any
   * other value (relative, temp, user-writable tree, extra components)
   * refuses before anything is read.
   */
  private static Path pinnedManifestPath() {
    String raw = System.getenv(INDEX_ENV);
    if (raw == null || raw.isEmpty()) {
      throw refuse(INDEX_ENV + " is not set");
    }
    Path path = Path.of(raw);
    if (!path.isAbsolute() || !path.normalize().equals(path)) {
      throw refuse(INDEX_ENV + " is not a normalized absolute path: " + raw);
    }
    List<Path> parts = new ArrayList<>();
    for (Path part : path) {
      parts.add(part);
    }
    if (parts.size() != 4
        || !parts.get(0).toString().equals("nix")
        || !parts.get(1).toString().equals("store")
        || !parts.get(3).toString().equals(MANIFEST_NAME)) {
      throw refuse(
          INDEX_ENV
              + " is not the pinned /nix/store/<hash>"
              + STORE_DIR_NAME_SUFFIX
              + "/manifest.json form: "
              + raw);
    }
    String dirName = parts.get(2).toString();
    if (!dirName.endsWith(STORE_DIR_NAME_SUFFIX)) {
      throw refuse("store directory name lacks the pinned suffix: " + dirName);
    }
    String hash = dirName.substring(0, dirName.length() - STORE_DIR_NAME_SUFFIX.length());
    if (hash.length() != 32) {
      throw refuse("store directory hash is not 32 characters: " + dirName);
    }
    for (int i = 0; i < hash.length(); i++) {
      if (NIX_BASE32.indexOf(hash.charAt(i)) < 0) {
        throw refuse("store directory hash is not Nix base32: " + dirName);
      }
    }
    return path;
  }

  /**
   * A pinned store entry must be a root-owned non-symlink with no write
   * permission bit for anyone: a regular file for manifest/image, a
   * directory for their shared parent. Checked with {@code
   * NOFOLLOW_LINKS} so a substituted symlink refuses instead of being
   * followed; the root-owner requirement refuses a lookalike pinned-form
   * tree created by an unprivileged user.
   */
  private static void requireRegularReadOnly(Path path, String what, boolean directory) {
    if (Files.isSymbolicLink(path)) {
      throw refuse(what + " is a symbolic link: " + path);
    }
    boolean ok =
        directory
            ? Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS)
            : Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS);
    if (!ok) {
      throw refuse(
          what + " is not a regular " + (directory ? "directory" : "file") + ": " + path);
    }
    Set<PosixFilePermission> perms;
    try {
      perms = Files.getPosixFilePermissions(path, LinkOption.NOFOLLOW_LINKS);
    } catch (IOException | UnsupportedOperationException e) {
      throw refuse(what + " permissions cannot be inspected: " + path, e);
    }
    if (perms.contains(PosixFilePermission.OWNER_WRITE)
        || perms.contains(PosixFilePermission.GROUP_WRITE)
        || perms.contains(PosixFilePermission.OTHERS_WRITE)) {
      throw refuse(what + " is writable and therefore not immutable/read-only: " + path);
    }
    String owner;
    try {
      owner =
          Files.readAttributes(path, PosixFileAttributes.class, LinkOption.NOFOLLOW_LINKS)
              .owner()
              .getName();
    } catch (IOException | UnsupportedOperationException | SecurityException e) {
      throw refuse(what + " owner cannot be inspected: " + path, e);
    }
    if (!owner.equals("root")) {
      throw refuse(
          what + " is owned by '" + owner + "', not root, so it may be an unowned spoof: " + path);
    }
  }

  private static void requireImageDigest(Path image, String expectedSha256) {
    MessageDigest digest;
    try {
      digest = MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw refuse("SHA-256 is unavailable", e);
    }
    try (InputStream in = Files.newInputStream(image, LinkOption.NOFOLLOW_LINKS)) {
      byte[] buffer = new byte[8192];
      int n;
      while ((n = in.read(buffer)) >= 0) {
        if (n > 0) {
          digest.update(buffer, 0, n);
        }
      }
    } catch (IOException e) {
      throw refuse("companion image cannot be read: " + image, e);
    }
    String actual = HexFormat.of().formatHex(digest.digest());
    if (!actual.equals(expectedSha256)) {
      throw refuse(
          "companion image digest "
              + actual
              + " does not match pinned sha256 "
              + expectedSha256);
    }
  }

  /**
   * Read the pinned manifest with the 1 MiB bound applied twice: the
   * advertised size before allocating, and the actual length after
   * {@code readAllBytes} (which loops to EOF, so no short read can hide
   * truncated input; a file that grows or shrinks mid-read is caught by
   * the post-read bound or by the strict parse below).
   */
  private static byte[] readManifestBytes(Path manifest) {
    long size;
    try {
      size = Files.size(manifest);
    } catch (IOException e) {
      throw refuse("pinned manifest cannot be inspected: " + manifest, e);
    }
    if (size < 0 || size > MAX_MANIFEST_BYTES) {
      throw refuse("pinned manifest size " + size + " exceeds the 1 MiB bound: " + manifest);
    }
    byte[] bytes;
    try {
      bytes = Files.readAllBytes(manifest);
    } catch (IOException e) {
      throw refuse("pinned manifest cannot be read: " + manifest, e);
    }
    if (bytes.length > MAX_MANIFEST_BYTES) {
      throw refuse("pinned manifest exceeds the 1 MiB bound: " + manifest);
    }
    return bytes;
  }

  /**
   * Parse canonical manifest bytes and select the one library they name.
   * Delegates tokenising to the RTS canonical parser ({@link
   * Json#parse(byte[], int)} at depth {@value #MAX_JSON_DEPTH}): sorted
   * keys are required at every level, so duplicate and unsorted keys
   * refuse; whitespace, trailing bytes (including a final newline),
   * fractions/negative numbers, non-canonical escapes and truncation all
   * refuse there. The schema walk in {@link #selectLibrary} then applies
   * the exact key sets and the integer {@code version} 1.
   */
  static SelectedLibrary parseManifest(
      byte[] bytes, String sha256, String symbol, String signature) {
    if (bytes == null) {
      throw refuse("pinned manifest bytes are null");
    }
    if (bytes.length > MAX_MANIFEST_BYTES) {
      throw refuse("pinned manifest exceeds the 1 MiB bound");
    }
    Object document;
    try {
      document = Json.parse(bytes, MAX_JSON_DEPTH);
    } catch (Json.Refused e) {
      throw refuse("pinned manifest is not canonical JSON: " + e.getMessage(), e);
    }
    return selectLibrary(document, sha256, symbol, signature);
  }

  /**
   * Strict schema walk: exact key sets at every level, {@code version}
   * exactly the integer {@code 1}, one {@code .c} plus zero or more {@code
   * .h} sources with lowercase-hex digests, a plain-basename platform image
   * name, 1..{@value #MAX_SYMBOLS} distinct symbols (unique per label;
   * duplicate JSON keys already refuse in the canonical parser), every
   * one of whose signatures parses under the same grammar as the request
   * -- validating every symbol, not only the selected one, so a malformed
   * sibling refuses the whole selection -- and no duplicate library
   * SHA-256 (which would make selection by digest ambiguous). Returns
   * the single library the requested digest/symbol/signature select, or
   * refuses (a requested symbol the selected library does not declare is
   * a loud miss, never a silent substitution).
   */
  private static SelectedLibrary selectLibrary(
      Object document, String sha256, String symbol, String signature) {
    Map<String, Object> top = asObject(document, "manifest top level");
    requireExactKeys(top, Set.of("version", "libraries"), "manifest top level");
    Object version = top.get("version");
    if (!(version instanceof Integer n) || n.intValue() != 1) {
      throw refuse("manifest version is not the integer 1");
    }
    List<Object> libraries = asArray(top.get("libraries"), "manifest libraries");
    if (libraries.isEmpty() || libraries.size() > MAX_LIBRARIES) {
      throw refuse(
          "manifest library count " + libraries.size() + " is outside 1.." + MAX_LIBRARIES);
    }
    ValidatedLibrary found = null;
    boolean shaSeen = false;
    for (Object entry : libraries) {
      ValidatedLibrary lib = validateLibrary(asObject(entry, "manifest library"));
      if (lib.sha256().equals(sha256)) {
        if (shaSeen) {
          throw refuse("manifest lists the requested sha256 more than once: " + sha256);
        }
        shaSeen = true;
        found = lib;
      }
    }
    if (found == null) {
      throw refuse("no manifest library has sha256 " + sha256);
    }
    ParsedSignature declared = found.symbols().get(symbol);
    if (declared == null) {
      throw refuse(
          "manifest library for sha256 "
              + sha256
              + " does not export the requested symbol '"
              + symbol
              + "' (exports "
              + found.symbols().keySet()
              + ")");
    }
    // Both signatures already parsed under the identical grammar, so the
    // parsed repetitions, result lane and the canonical texts must agree
    // exactly.
    ParsedSignature requested = parseCheckedSignature(signature);
    if (!requested.params().equals(declared.params())
        || !requested.result().equals(declared.result())) {
      throw refuse(
          "requested signature "
              + signature
              + " does not match the manifest signature for '"
              + symbol
              + "'");
    }
    return new SelectedLibrary(
        found.image(), found.sha256(), symbol, declared.params(), declared.result());
  }

  /** One fully validated manifest library: image, digest and every declared symbol. */
  private record ValidatedLibrary(
      String image, String sha256, Map<String, ParsedSignature> symbols) {}

  private static ValidatedLibrary validateLibrary(Map<String, Object> lib) {
    requireExactKeys(lib, Set.of("sources", "image", "sha256", "symbols"), "manifest library");
    validateSources(asObject(lib.get("sources"), "library sources"));
    String image = asString(lib.get("image"), "library image");
    requirePlainBasename(image, "library image");
    String suffix = platformImageSuffix();
    if (!image.endsWith(suffix) || image.length() <= suffix.length()) {
      throw refuse("library image is not a plain *." + suffix + " basename: " + image);
    }
    String sha = asString(lib.get("sha256"), "library sha256");
    requireSha256(sha, "library sha256");
    Map<String, Object> symbols = asObject(lib.get("symbols"), "library symbols");
    if (symbols.isEmpty() || symbols.size() > MAX_SYMBOLS) {
      throw refuse(
          "library symbol count "
              + symbols.size()
              + " is outside 1.."
              + MAX_SYMBOLS);
    }
    Map<String, ParsedSignature> parsed = new java.util.LinkedHashMap<>();
    for (Map.Entry<String, Object> e : symbols.entrySet()) {
      requireCIdentifier(e.getKey(), "manifest symbol");
      String sigText = asString(e.getValue(), "manifest symbol signature");
      parsed.put(e.getKey(), parseCheckedSignature(sigText));
    }
    return new ValidatedLibrary(image, sha, Map.copyOf(parsed));
  }

  private static void validateSources(Map<String, Object> sources) {
    if (sources.isEmpty() || sources.size() > MAX_SOURCES) {
      throw refuse("library source count " + sources.size() + " is outside 1.." + MAX_SOURCES);
    }
    int cCount = 0;
    for (Map.Entry<String, Object> e : sources.entrySet()) {
      requirePlainBasename(e.getKey(), "source name");
      if (e.getKey().endsWith(".c")) {
        cCount++;
      } else if (!e.getKey().endsWith(".h")) {
        throw refuse("source is neither a .c nor a .h name: " + e.getKey());
      }
      requireSha256(asString(e.getValue(), "source sha256"), "source sha256 for " + e.getKey());
    }
    if (cCount != 1) {
      throw refuse("library must declare exactly one .c source, found " + cCount);
    }
  }

  private static void requirePlainBasename(String name, String what) {
    // Mirrors the Haskell isPlainName / Python plain-name schema exactly:
    // 1..255 chars, alphanumeric first character, then [A-Za-z0-9_.-] only.
    // (Previously any spelling without '/', '\\' or NUL passed, including
    // '-x.c', ' x.c', '.x.c' and unbounded lengths the other readers refuse.)
    if (name == null || name.isEmpty() || name.length() > 255) {
      throw refuse(what + " is not a plain basename: " + name);
    }
    char first = name.charAt(0);
    if (!isAsciiLetter(first) && !(first >= '0' && first <= '9')) {
      throw refuse(what + " is not a plain basename: " + name);
    }
    for (int i = 1; i < name.length(); i++) {
      char c = name.charAt(i);
      if (!isAsciiLetter(c) && !(c >= '0' && c <= '9') && c != '_' && c != '-' && c != '.') {
        throw refuse(what + " is not a plain basename: " + name);
      }
    }
  }

  private static String platformImageSuffix() {
    String os = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT);
    return (os.contains("mac") || os.contains("darwin")) ? ".dylib" : ".so";
  }

  private static void requireExactKeys(Map<String, Object> obj, Set<String> expected, String what) {
    if (!obj.keySet().equals(expected)) {
      throw refuse(what + " keys " + obj.keySet() + " are not exactly " + expected);
    }
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> asObject(Object value, String what) {
    if (!(value instanceof Map)) {
      throw refuse(what + " is not a JSON object");
    }
    return (Map<String, Object>) value;
  }

  @SuppressWarnings("unchecked")
  private static List<Object> asArray(Object value, String what) {
    if (!(value instanceof List)) {
      throw refuse(what + " is not a JSON array");
    }
    return (List<Object>) value;
  }

  private static String asString(Object value, String what) {
    if (!(value instanceof String s)) {
      throw refuse(what + " is not a JSON string");
    }
    return s;
  }

  private static java.lang.foreign.MemoryLayout layoutFor(String rep) {
    return switch (rep) {
      case "int8", "uint8" -> java.lang.foreign.ValueLayout.JAVA_BYTE;
      case "int16", "uint16" -> java.lang.foreign.ValueLayout.JAVA_SHORT;
      case "int32", "uint32" -> java.lang.foreign.ValueLayout.JAVA_INT;
      case "int64", "intptr", "uintptr" -> java.lang.foreign.ValueLayout.JAVA_LONG;
      default -> throw refuse("unsupported parameter type '" + rep + "'");
    };
  }

  private static Object boxArgument(String rep, long value) {
    return switch (rep) {
      case "int8", "uint8" -> Byte.valueOf((byte) value);
      case "int16", "uint16" -> Short.valueOf((short) value);
      case "int32", "uint32" -> Integer.valueOf((int) value);
      case "int64", "intptr", "uintptr" -> Long.valueOf(value);
      default -> throw refuse("unsupported parameter type '" + rep + "'");
    };
  }

  private static long convertResult(String rep, Object raw) {
    return switch (rep) {
      case "int8" -> {
        if (!(raw instanceof Byte b)) {
          throw refuse("checked companion returned a non-int8 result: " + raw);
        }
        yield b.longValue();
      }
      case "uint8" -> {
        if (!(raw instanceof Byte b)) {
          throw refuse("checked companion returned a non-uint8 result: " + raw);
        }
        yield Byte.toUnsignedLong(b.byteValue());
      }
      case "int16" -> {
        if (!(raw instanceof Short s)) {
          throw refuse("checked companion returned a non-int16 result: " + raw);
        }
        yield s.longValue();
      }
      case "uint16" -> {
        if (!(raw instanceof Short s)) {
          throw refuse("checked companion returned a non-uint16 result: " + raw);
        }
        yield Short.toUnsignedLong(s.shortValue());
      }
      case "int32" -> {
        if (!(raw instanceof Integer n)) {
          throw refuse("checked companion returned a non-int32 result: " + raw);
        }
        yield n.longValue();
      }
      case "uint32" -> {
        if (!(raw instanceof Integer n)) {
          throw refuse("checked companion returned a non-uint32 result: " + raw);
        }
        yield Integer.toUnsignedLong(n.intValue());
      }
      case "int64" -> {
        if (!(raw instanceof Long n)) {
          throw refuse("checked companion returned a non-int64 result: " + raw);
        }
        yield n.longValue();
      }
      default -> throw refuse("unsupported result type '" + rep + "'");
    };
  }

  /**
   * Resolve the symbol only from the exact pinned image (never the process
   * or default lookup), build the strict descriptor the validated
   * signature denotes, and invoke it under the errno-capture session.
   * Returns the raw downcall result ({@code null} on the void lane).
   */
  private static Object invokeDowncall(
      Path image,
      SelectedLibrary selected,
      long[] args,
      java.lang.foreign.FunctionDescriptor descriptor) {
    Object[] boxed = new Object[args.length];
    for (int i = 0; i < args.length; i++) {
      boxed[i] = boxArgument(selected.reps().get(i), args[i]);
    }
    Object raw = invokeDowncall(image, selected, descriptor, boxed);
    java.lang.ref.Reference.reachabilityFence(args);
    return raw;
  }

  private static Object invokeDowncall(
      Path image,
      SelectedLibrary selected,
      java.lang.foreign.FunctionDescriptor descriptor,
      Object[] boxedArgs) {
    java.lang.foreign.SymbolLookup lookup;
    try {
      lookup =
          java.lang.foreign.SymbolLookup.libraryLookup(
              image, java.lang.foreign.Arena.global());
    } catch (RuntimeException | LinkageError e) {
      throw refuse("pinned companion image cannot be loaded: " + image, e);
    }
    java.lang.foreign.MemorySegment target =
        lookup
            .find(selected.symbol())
            .orElseThrow(
                () ->
                    refuse(
                        "pinned companion image exports no '"
                            + selected.symbol()
                            + "': "
                            + image));
    java.lang.invoke.MethodHandle handle;
    try {
      handle =
          java.lang.foreign.Linker.nativeLinker()
              .downcallHandle(
                  target,
                  descriptor,
                  java.lang.foreign.Linker.Option.captureCallState("errno"));
    } catch (RuntimeException | LinkageError e) {
      throw refuse("cannot link checked companion downcall for '" + selected.symbol() + "'", e);
    }
    Object[] callArgs = new Object[boxedArgs.length + 1];
    java.lang.foreign.MemorySegment capture =
        java.lang.foreign.Arena.ofAuto().allocate(CAPTURE_STATE_LAYOUT);
    int preErrno = DeviceErrno.get();
    CAPTURED_ERRNO.set(capture, 0L, preErrno);
    callArgs[0] = capture;
    for (int i = 0; i < boxedArgs.length; i++) {
      callArgs[i + 1] = boxedArgs[i];
    }
    MallocOps.markCStdioDirty();
    Object raw;
    try {
      raw = handle.invokeWithArguments(callArgs);
    } catch (Throwable t) {
      DeviceErrno.set(preErrno);
      MallocOps.markCStdioDirty();
      throw refuse("checked companion downcall to '" + selected.symbol() + "' failed", t);
    }
    int postErrno = (int) CAPTURED_ERRNO.get(capture, 0L);
    DeviceErrno.set(postErrno);
    MallocOps.markCStdioDirty();
    java.lang.ref.Reference.reachabilityFence(boxedArgs);
    return raw;
  }

  private static java.lang.foreign.MemoryLayout[] parameterLayouts(SelectedLibrary selected) {
    java.lang.foreign.MemoryLayout[] layouts =
        new java.lang.foreign.MemoryLayout[selected.reps().size()];
    for (int i = 0; i < layouts.length; i++) {
      layouts[i] = layoutFor(selected.reps().get(i));
    }
    return layouts;
  }

  private static void downcall(Path image, SelectedLibrary selected, long[] args) {
    invokeDowncall(
        image, selected, args, java.lang.foreign.FunctionDescriptor.ofVoid(parameterLayouts(selected)));
  }

  private static long downcallValue(Path image, SelectedLibrary selected, long[] args) {
    java.lang.foreign.FunctionDescriptor descriptor =
        java.lang.foreign.FunctionDescriptor.of(
            layoutFor(selected.result()), parameterLayouts(selected));
    Object raw = invokeDowncall(image, selected, args, descriptor);
    return convertResult(selected.result(), raw);
  }
}
