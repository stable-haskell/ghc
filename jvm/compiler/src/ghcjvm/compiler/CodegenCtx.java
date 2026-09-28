// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import java.lang.classfile.CodeBuilder;
import java.util.List;
import java.util.function.Consumer;

/**
 * Frozen private-helper surface for {@link Handler} lowerings (SPEC-GEN S2a,
 * SG2-2; SG3-6 decision: family classes live in {@code ghcjvm.compiler}).
 *
 * <p>SG3-6 record: the review offered two readings — (a) keep family classes
 * in {@code ghcjvm.compiler}, or (b) a {@code ghcjvm.compiler.primops}
 * subpackage with {@code Cont}/{@code Method} opaque behind this context.
 * S2a takes (a): {@code Cont} (sealed), {@code Tail}, {@code Method} (a
 * non-static inner class), {@code Val} and {@code Local} are package-private,
 * so only the same package expresses today's
 * {@code Handler.lower(OpE, Cont, Method, CodegenCtx)} shape — including the
 * MVar handler's {@code k instanceof Tail} split — with zero visibility
 * widening and zero {@code Codegen} edits. Reading (b) would trade that for
 * opaque tokens plus a proxy layer inside {@code Codegen}, against the S2b
 * move-only spirit. Cost accepted: the 12 S2b family classes share the
 * compiler root package, and S4's {@code --java-dir} points at the compiler
 * source dir (see the A1-4 retarget).
 *
 * <p>The members below are exactly the {@code Codegen}-private helpers
 * today's six handlers use (traced per member; line numbers at base
 * {@code 540ee06b}). Everything else stays {@code Codegen}-private. S2b
 * implements this interface on {@code Codegen} by delegating to the existing
 * private methods. Handler bodies move verbatim and keep using the following
 * directly (no context member needed): same-package types ({@code Cont},
 * {@code Tail}, {@code Method}, {@code Val}, {@code Local}, {@code Jstg.*}),
 * the package-visible {@code CD_*}/{@code MT_*} constants,
 * {@code Primops.spec} (MVar shapes), public
 * {@code ClassLimits.requireMethodCode}, {@code ghcjvm.rts.Abi}, and
 * {@code java.lang.constant.ConstantDescs.CD_boolean} (the value of
 * {@code Codegen}'s private {@code ghcjvm_boolean()} shorthand).
 */
public interface CodegenCtx {
  /**
   * Today's {@code Codegen.argVal} (Codegen.java:2687). Used by every handler
   * except {@code retry#}.
   */
  Codegen.Val argVal(Arg arg, Codegen.Method m) throws Codegen.Failure;

  /**
   * Today's {@code Codegen.pushReturnFrameIfNeeded} (Codegen.java:1846):
   * a no-op for a tail continuation, else pushes the {@code RETURN_POINT}
   * frame carrying live free variables (MV17-1/RC-2/INV-STACK-003). Used by
   * every handler except {@code retry#}.
   */
  void pushReturnFrameIfNeeded(Codegen.Cont k, Codegen.Method m) throws Codegen.Failure;

  /**
   * Today's {@code Codegen.enterNullary} (Codegen.java:1887). Used by every
   * handler except {@code retry#}.
   */
  void enterNullary(int targetSlot, Codegen.Method m);

  /**
   * Today's {@code Codegen.infoLoad} (Codegen.java:2639). Used by the
   * {@code catch#} handler (trampoline + pop-catch return point).
   */
  Consumer<CodeBuilder> infoLoad(int label);

  /**
   * Today's {@code Codegen.catchHandlerTrampoline} (Codegen.java:1984). Used
   * by the {@code catch#} handler.
   */
  int catchHandlerTrampoline();

  /**
   * Today's {@code Codegen.catchPopFrame} (Codegen.java:1952). Used by the
   * {@code catch#} handler.
   */
  int catchPopFrame();

  /**
   * Today's {@code Codegen.deliver} (Codegen.java:2011). Used by the MVar
   * blocking handler's tail path.
   */
  void deliver(List<Codegen.Val> vals, Codegen.Cont k, Codegen.Method m) throws Codegen.Failure;

  /**
   * The current method owner's pretty name for budget errors:
   * {@code owner == null ? fallback : owner.pretty()} (today inlined at each
   * handler's {@code ClassLimits.requireMethodCode} call site; all six
   * handlers). Handlers keep calling public
   * {@code ClassLimits.requireMethodCode} directly.
   */
  String ownerPretty(String fallback);
}
