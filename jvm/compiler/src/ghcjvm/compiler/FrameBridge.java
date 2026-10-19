// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.plan.Plan;
import ghcjvm.compiler.plan.PlanFrame111;
import ghcjvm.compiler.plan.PlanRefused;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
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

  /** Sidecar path for an input document path. */
  public static Path sidecarFor(Path doc) {
    String file = String.valueOf(doc.getFileName());
    String side;
    if (file.endsWith(".jstg.json")) {
      side = file.substring(0, file.length() - ".jstg.json".length()) + ".frame.json";
    } else {
      side = file + ".frame.json";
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
    Path side = sidecarFor(docPath);
    // Presence is explicit: only a confirmed ENOENT takes the
    // ordinary reference route. A present directory, a symlink
    // (never followed here), or an indeterminate/read-error state
    // never counts as absence; each fails the module loudly.
    try {
      java.nio.file.attribute.BasicFileAttributes attrs = Files.readAttributes(
          side, java.nio.file.attribute.BasicFileAttributes.class,
          java.nio.file.LinkOption.NOFOLLOW_LINKS);
      if (!attrs.isRegularFile()) {
        throw new Codegen.Failure("frame sidecar " + side + " refused: not a regular file");
      }
    } catch (java.nio.file.NoSuchFileException e) {
      return null;
    } catch (java.io.IOException e) {
      throw new Codegen.Failure("frame sidecar " + side + " refused: unreadable (" + e.getMessage() + ")");
    }
    byte[] raw;
    try {
      raw = Files.readAllBytes(side);
    } catch (java.io.IOException e) {
      throw new Codegen.Failure("frame sidecar " + side + " refused: unreadable (" + e.getMessage() + ")");
    }
    return validateBytes(side, raw, docBytes);
  }

  /** The same single-module validation, also used by boundary checks. */
  static Selected validateBytes(Path side, byte[] raw, byte[] docBytes) throws Codegen.Failure {
    PlanFrame111.FramePair pair;
    try {
      pair = PlanFrame111.decode(new String(raw, StandardCharsets.UTF_8));
      PlanFrame111.verify(pair);
    } catch (PlanRefused e) {
      throw new Codegen.Failure("frame sidecar " + side + " refused: " + e.getMessage());
    }
    String docSha = pair.entry().docSha256();
    String sourceSha = pair.entry().sourceSha256();
    if (!pair.entry().admission().docSha256().equals(docSha)
        || !pair.entry().admission().sourceSha256().equals(sourceSha)) {
      throw new Codegen.Failure("frame sidecar " + side + " refused: admission bindings differ");
    }
    if (!isHex64(sourceSha)) {
      throw new Codegen.Failure("frame sidecar " + side + " refused: source hash is not 64 hex");
    }
    String actual;
    try {
      actual = WorkerBridge.sha256Hex(docBytes);
    } catch (Codegen.Failure e) {
      throw new Codegen.Failure("frame sidecar " + side + " refused: " + e.getMessage());
    }
    if (!actual.equals(docSha)) {
      throw new Codegen.Failure("frame sidecar " + side + " refused: doc hash mismatch (stale sidecar)");
    }
    PlanBridge.requireOneBinding(docBytes, pair.entry().worker(), side);
    String methodName = pair.entry().method().name();
    if (methodName.length() < 2 || methodName.charAt(0) != 'b') {
      throw new Codegen.Failure("frame sidecar " + side + " refused: method name must be `b<label>`");
    }
    for (int i = 1; i < methodName.length(); i++) {
      if (!Character.isDigit(methodName.charAt(i))) {
        throw new Codegen.Failure("frame sidecar " + side + " refused: method name must be `b<label>`");
      }
    }
    return new Selected(pair, pair.entry().worker(), raw, docSha, sourceSha, docBytes);
  }

  /** True when the frame selects this binding identity (all four caller fields). */
  public static boolean matches(Selected sel, Jstg.Ident id) {
    return sel != null
        && sel.caller().unit().equals(id.unit())
        && sel.caller().module().equals(id.module())
        && sel.caller().name().equals(id.name())
        && sel.caller().ns().equals(id.ns());
  }

  private static boolean isHex64(String value) {
    if (value == null || value.length() != 64) {
      return false;
    }
    for (int i = 0; i < 64; i++) {
      char c = value.charAt(i);
      if (!(c >= '0' && c <= '9') && !(c >= 'a' && c <= 'f') && !(c >= 'A' && c <= 'F')) {
        return false;
      }
    }
    return true;
  }
}
