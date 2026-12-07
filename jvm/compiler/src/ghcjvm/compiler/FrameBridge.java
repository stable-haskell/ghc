// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.plan.Plan;
import ghcjvm.compiler.plan.PlanFrame111;
import ghcjvm.compiler.plan.PlanRefused;
import java.io.IOException;
import java.io.InputStream;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;

/**
 * Non-tail frame bridge selection: per-module Haskell-planned
 * single-word non-tail substitution (frozen v1.11 seam, gate
 * {@code native-plan-v1.11}, kind {@code non-tail-call-frame-v1}).
 *
 * <p>A module takes the frame lane only when a valid frame sidecar
 * selects it. The sidecar is a sibling of the input document: the
 * document file name with a trailing {@code .jstg.json} replaced by
 * {@code .frame.json}, otherwise the document name plus {@code
 * .frame.json}. Its bytes ARE the exact Haskell-encoded sidecar the
 * assembler embeds under {@link #FRAME_PATH}. Absent sidecar: the
 * reference route lowers every binding (no behavior change).
 * Present-but-invalid sidecar: fail closed (the module fails loudly;
 * never silent reference fallback).
 *
 * <p>Guards (all before emission): the sidecar decodes (exact
 * 5-key wire shape) and verifies (every frozen v1.11 contract rule,
 * including both Haskell-owned Info descriptors); both bodies carry
 * the same {@code doc_sha256}, which equals the actual input bytes
 * (stale sidecars refuse); {@code source_sha256} is 64 hex,
 * producer-attested over the compiled Haskell source bytes and
 * transcribed verbatim into the receipt (the compiler never observes
 * the source, same discipline as the worker sidecar); AND the
 * admitted document bytes independently carry exactly one top-level
 * binding entry with the frame caller (entry worker) full identity.
 * The exact entry-label resolution ({@code b<label>} against the
 * admitted binding's block) and the final callee resolution happen
 * in {@link Codegen#entryFrame}, which owns the label allocation.
 * This class never interprets JSTG, never chooses opcodes or slots,
 * and never invents a worker from a name or a hash.
 */
public final class FrameBridge {
  /** Assembly resource carrying the admitted frame sidecar bytes. */
  public static final String FRAME_PATH = "META-INF/ghcjvm/non-tail-frame-plan.json";
  /** Assembly resource carrying the frame replay receipt. */
  public static final String FRAME_RECEIPT_PATH = "META-INF/ghcjvm/non-tail-frame-plan-receipt.json";

  /** A validated frame selection for one module. */
  public record Selected(PlanFrame111.FramePair pair, Plan.Worker caller, byte[] frameBytes,
      String docSha256, String sourceSha256, byte[] docBytes) {}

  private FrameBridge() {}

  /*
   * Note [B3 Outlined Cold Refusals]
   *
   * <p>Sidecar validation fails closed; every refusal below is cold (a
   * failed module, never the success path). The message construction
   * (string formatting plus the {@code Failure} object) lives in
   * {@link #refused} so the selection and validation bodies stay small.
   * No message text changes; only the construction site moves.
   */

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * invariant lookup tables and descriptors are hoisted to shared
   * static finals (the sidecar suffixes below), scans use indexed
   * loops, cold refusal formatting stays outlined in
   * {@link #refused} so the success path stays small, and no
   * per-module allocation is added. Refusal identities, messages,
   * and verdicts are unchanged.
   */
  private static final String JSTG_SUFFIX = ".jstg.json";
  private static final String FRAME_SUFFIX = ".frame.json";

  /** B3: outlined cold sidecar refusal (see Note [B3 Outlined Cold Refusals]). */
  private static Codegen.Failure refused(Path side, String reason) {
    return new Codegen.Failure("frame sidecar " + side + " refused: " + reason);
  }

  /** Sidecar path for an input document path. */
  public static Path sidecarFor(Path doc) {
    if (doc == null) {
      throw new IllegalArgumentException("frame sidecar requires a document path");
    }
    String file = String.valueOf(doc.getFileName());
    String side;
    if (file.endsWith(JSTG_SUFFIX)) {
      side = file.substring(0, file.length() - JSTG_SUFFIX.length()) + FRAME_SUFFIX;
    } else {
      side = file + FRAME_SUFFIX;
    }
    Path parent = doc.toAbsolutePath().getParent();
    return parent == null ? Path.of(side) : parent.resolve(side);
  }

  /**
   * Loads and validates the frame sidecar for an input document.
   * Returns {@code null} when no sidecar file exists. Throws {@link
   * Codegen.Failure} when a sidecar exists but is invalid.
   */
  public static Selected select(Path docPath, byte[] docBytes) throws Codegen.Failure {
    if (docPath == null || docBytes == null) {
      throw new Codegen.Failure("frame selection requires a document path and bytes");
    }
    Path side = sidecarFor(docPath);
    // Presence is explicit: only a confirmed ENOENT takes the
    // ordinary reference route. A present directory, a symlink
    // (never followed here), or an indeterminate/read-error state
    // never counts as absence; each fails the module loudly.
    try {
      java.nio.file.attribute.BasicFileAttributes attrs = Files.readAttributes(
          side, java.nio.file.attribute.BasicFileAttributes.class,
          LinkOption.NOFOLLOW_LINKS);
      if (!attrs.isRegularFile()) {
        throw refused(side, "not a regular file");
      }
    } catch (java.nio.file.NoSuchFileException e) {
      return null;
    } catch (IOException e) {
      throw refused(side, "unreadable (" + e.getMessage() + ")");
    }
    // Bounded read BEFORE any decode: at most MAX_BYTES + 1 so an
    // oversized sidecar refuses without allocating it whole. The
    // handle opens with NOFOLLOW_LINKS and closes via
    // try-with-resources; the pre-check above stays fail-closed for
    // directories/symlinks.
    byte[] raw;
    try (InputStream in = Files.newInputStream(side, LinkOption.NOFOLLOW_LINKS)) {
      raw = readBounded(side, in, PlanFrame111.MAX_BYTES);
    } catch (java.nio.file.NoSuchFileException e) {
      throw refused(side, "unreadable (vanished)");
    } catch (IOException e) {
      throw refused(side, "unreadable (" + e.getMessage() + ")");
    }
    return validateBytes(side, raw, docBytes);
  }

  /** Bounded read: at most {@code maxBytes + 1}; refuses when exceeded. */
  static byte[] readBounded(Path side, InputStream in, int maxBytes) throws IOException {
    return readBounded("frame sidecar", side, in, maxBytes);
  }

  /**
   * Shared bounded read behind every bridge open: at most
   * {@code maxBytes + 1} bytes, refusing without allocating an
   * oversized sidecar whole. The caller opens with
   * {@code NOFOLLOW_LINKS}; ownership of {@code in} stays its own.
   */
  static byte[] readBounded(String kind, Path side, InputStream in, int maxBytes)
      throws IOException {
    try (java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream()) {
      byte[] buf = new byte[8192];
      int total = 0;
      while (true) {
        // Long arithmetic before the increment: (long)(maxBytes + 1) would
        // overflow the int addition for limits near 2^31 - 1 and turn the
        // read length negative (fail-open IndexOutOfBoundsException).
        int n = in.read(buf, 0, (int) Math.min(buf.length, (long) maxBytes + 1 - total));
        if (n < 0) {
          break;
        }
        out.write(buf, 0, n);
        total += n;
        if (total > maxBytes) {
          throw new IOException(kind + " " + side + " refused: exceeds " + maxBytes + " bytes");
        }
      }
      return out.toByteArray();
    }
  }

  /** The same single-module validation, also used by boundary checks. */
  static Selected validateBytes(Path side, byte[] raw, byte[] docBytes) throws Codegen.Failure {
    if (side == null || raw == null || docBytes == null) {
      throw new Codegen.Failure(
          "frame validation requires a sidecar path, bytes, and document bytes");
    }
    PlanFrame111.FramePair pair;
    try {
      pair = PlanFrame111.decode(decodeStrict(side, raw));
      PlanFrame111.verify(pair);
    } catch (PlanRefused e) {
      throw refused(side, e.getMessage());
    }
    String docSha = pair.entry().docSha256();
    String sourceSha = pair.entry().sourceSha256();
    if (!pair.entry().admission().docSha256().equals(docSha)
        || !pair.entry().admission().sourceSha256().equals(sourceSha)) {
      throw refused(side, "admission bindings differ");
    }
    if (!isHex64(sourceSha)) {
      throw refused(side, "source hash is not 64 hex");
    }
    String actual;
    try {
      actual = WorkerBridge.sha256Hex(docBytes);
    } catch (Codegen.Failure e) {
      throw refused(side, e.getMessage());
    }
    if (!actual.equals(docSha)) {
      throw refused(side, "doc hash mismatch (stale sidecar)");
    }
    PlanBridge.requireOneBinding(docBytes, pair.entry().worker(), side);
    String methodName = pair.entry().method().name();
    if (methodName.length() < 2 || methodName.charAt(0) != 'b') {
      throw refused(side, "method name must be `b<label>`");
    }
    for (int i = 1; i < methodName.length(); i++) {
      if (!Character.isDigit(methodName.charAt(i))) {
        throw refused(side, "method name must be `b<label>`");
      }
    }
    return new Selected(pair, pair.entry().worker(), raw, docSha, sourceSha, docBytes);
  }

  /** Strict UTF-8 decode: malformed bytes refuse, never replaced. */
  static String decodeStrict(Path side, byte[] raw) throws Codegen.Failure {
    if (side == null || raw == null) {
      throw new Codegen.Failure("frame decode requires a sidecar path and bytes");
    }
    try {
      return StandardCharsets.UTF_8
          .newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .decode(ByteBuffer.wrap(raw))
          .toString();
    } catch (CharacterCodingException e) {
      throw refused(side, "malformed UTF-8");
    }
  }

  /** True when the frame selects this binding identity (all four caller fields). */
  public static boolean matches(Selected sel, Jstg.Ident id) {
    return sel != null
        && sel.caller() != null
        && id != null
        && sel.caller().unit().equals(id.unit())
        && sel.caller().module().equals(id.module())
        && sel.caller().name().equals(id.name())
        && sel.caller().ns().equals(id.ns());
  }

  // Lowercase only, matching WorkerBridge.isHex64 and the lowercase
  // alphabet WorkerBridge.sha256Hex emits.
  private static boolean isHex64(String value) {
    if (value == null || value.length() != 64) {
      return false;
    }
    for (int i = 0; i < 64; i++) {
      char c = value.charAt(i);
      if (!(c >= '0' && c <= '9') && !(c >= 'a' && c <= 'f')) {
        return false;
      }
    }
    return true;
  }
}
