// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/**
 * Modular phase-hook seam for the source-build driver.
 *
 * <p>Every track that used to collide on the shared chokepoint driver files
 * registers a {@code DriverPhaseHooks} value instead of editing the driver:
 * package-cache short-circuit and flag injection ({@code beforeFrontend}),
 * document rewriting, hash-notified cache lookup and observation
 * ({@code transformJstgJson}, {@code onMstgSccHash}), and final emission
 * gates ({@code beforePublishJar}). All hooks are pure observation points
 * with a fail-closed refusal channel: returning a {@link HookRefusal} or
 * throwing an unchecked exception fails the build to {@link
 * SourceDriver.Status#REFUSED} with an attributed stage and reason, and no
 * partial artifact is ever published.
 *
 * <p>Implementations must be immutable and thread-safe: the driver may
 * invoke hooks from worker threads, and {@link #chain} composites share
 * their components across threads. A hook must never publish, delete, or
 * rename the requested output itself; only the driver publishes.
 *
 * <p>See Note [Frontend PhaseHooks Seam] in PhaseHooks.
 *
 * <p>Note [DriverPhaseHooks Composition Order]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Hooks fire in a fixed canonical order per build, and {@link #chain}
 * preserves that order field by field: the first hooks run, then the
 * second hooks run, and the first {@link HookRefusal} short-circuits
 * the whole field fail-closed. The canonical stage order is:
 *
 * <ol>
 *   <li>{@code beforeFrontend}: before resource discovery and staging,
 *       so a refusal fails fast without touching the toolchain or the
 *       filesystem. Runs first exactly once per build.</li>
 *   <li>{@code transformJstgJson}: once per fresh exported document, in
 *       sorted document order, after the frontend step. A hook may
 *       rewrite the document in place; the driver hashes and compiles
 *       whatever bytes are present afterwards.</li>
 *   <li>{@code onMstgSccHash}: once per fresh exported document, in the
 *       same order, keyed by the SHA-256 of the (possibly rewritten)
 *       document bytes, so cache lookup observes exactly what the
 *       compiler is about to compile.</li>
 *   <li>{@code beforePublishJar}: once immediately before every atomic
 *       publish, so emission gates and third-party verifiers observe
 *       the exact candidate bytes. A refusal or a throw publishes
 *       nothing: the requested output path is never created.</li>
 * </ol>
 */
public interface DriverPhaseHooks {
  /**
   * A deterministic, fail-closed hook refusal. The stage names the
   * hook method that refused; the reason is a human-readable
   * attribution carried into driver diagnostics and the result
   * message.
   */
  record HookRefusal(String stage, String reason) {
    /** Rejects null or blank stages and reasons: attribution is load-bearing. */
    public HookRefusal {
      Objects.requireNonNull(stage, "stage");
      Objects.requireNonNull(reason, "reason");
      if (stage.isEmpty()) {
        throw new IllegalArgumentException("stage must not be empty");
      }
      if (reason.isEmpty()) {
        throw new IllegalArgumentException("reason must not be empty");
      }
    }
  }

  /** Hook context for the pre-frontend gate: the exact driver request. */
  record FrontendStageContext(SourceDriver.Request request) {
    /** Rejects a null request. */
    public FrontendStageContext {
      Objects.requireNonNull(request, "request");
    }
  }

  /**
   * Hook context for the document stage: the owned staging directory
   * holding the fresh exports and the sorted fresh document list.
   */
  record JstgStageContext(Path jstgDir, List<Path> documents) {
    /** Copies the document list: later mutation by the caller is not observed. */
    public JstgStageContext {
      Objects.requireNonNull(jstgDir, "jstgDir");
      Objects.requireNonNull(documents, "documents");
      documents = List.copyOf(documents);
    }
  }

  /** Hook context for the publish gate: the staged candidate and the request. */
  record PublishStageContext(Path candidateJar, SourceDriver.Request request) {
    /** Rejects nulls: the gate always names an exact candidate. */
    public PublishStageContext {
      Objects.requireNonNull(candidateJar, "candidateJar");
      Objects.requireNonNull(request, "request");
    }
  }

  /**
   * Pre-frontend gate. Runs before resource discovery and staging.
   * Returning a refusal fails the build to {@code REFUSED} without
   * touching the toolchain; this is the short-circuit point for
   * interface-cache hits. The default passes.
   */
  default Optional<HookRefusal> beforeFrontend(FrontendStageContext context) {
    Objects.requireNonNull(context, "context");
    return Optional.empty();
  }

  /**
   * Extra frontend flags contributed by hooks, appended after the
   * request's own flags in order. The default contributes nothing, so
   * the frontend argv stays byte-identical. A throwing contributor is
   * treated as contributing nothing; enforcement lives in the stage
   * gates, which fail closed.
   */
  default List<String> extraFrontendArgs() {
    return List.of();
  }

  /**
   * Per-document rewrite gate. Runs once per fresh exported document
   * in sorted order; the hook may rewrite the document in place. A
   * refusal fails the build to {@code REFUSED}. The default passes
   * documents through untouched.
   */
  default Optional<HookRefusal> transformJstgJson(
      Path jstgPath, JstgStageContext context) {
    Objects.requireNonNull(jstgPath, "jstgPath");
    Objects.requireNonNull(context, "context");
    return Optional.empty();
  }

  /**
   * Per-document hash notification. Runs once per fresh exported
   * document in the same order, keyed by the SHA-256 of the document
   * bytes after {@code transformJstgJson}. The cache-lookup point: a
   * refusal fails the build to {@code REFUSED}. The default passes.
   */
  default Optional<HookRefusal> onMstgSccHash(String sccHash, Path jstgPath) {
    Objects.requireNonNull(sccHash, "sccHash");
    Objects.requireNonNull(jstgPath, "jstgPath");
    return Optional.empty();
  }

  /**
   * Publish gate. Runs immediately before every atomic publish with
   * the exact staged candidate bytes. A refusal or an unchecked throw
   * fails the build to {@code REFUSED} and publishes nothing: the
   * requested output path is never created. The default passes.
   */
  default Optional<HookRefusal> beforePublishJar(
      Path candidateJar, PublishStageContext context) {
    Objects.requireNonNull(candidateJar, "candidateJar");
    Objects.requireNonNull(context, "context");
    return Optional.empty();
  }

  /** The identity hooks: every gate passes, no flags are injected. */
  DriverPhaseHooks NOOP = new DriverPhaseHooks() {};

  /**
   * Composes two hook sets: the first hooks run, then the second
   * hooks run, field by field, with the first refusal winning.
   * Injected flag lists concatenate in the same order. The composite
   * is immutable; thread-safety follows from the components.
   */
  static DriverPhaseHooks chain(DriverPhaseHooks first, DriverPhaseHooks second) {
    Objects.requireNonNull(first, "first");
    Objects.requireNonNull(second, "second");
    return new DriverPhaseHooks() {
      @Override
      public Optional<HookRefusal> beforeFrontend(FrontendStageContext context) {
        return first.beforeFrontend(context).or(() -> second.beforeFrontend(context));
      }

      @Override
      public List<String> extraFrontendArgs() {
        List<String> head = first.extraFrontendArgs();
        List<String> tail = second.extraFrontendArgs();
        if (head == null || head.isEmpty()) {
          return tail == null ? List.of() : List.copyOf(tail);
        }
        if (tail == null || tail.isEmpty()) {
          return List.copyOf(head);
        }
        ArrayList<String> combined = new ArrayList<>(head.size() + tail.size());
        combined.addAll(head);
        combined.addAll(tail);
        return List.copyOf(combined);
      }

      @Override
      public Optional<HookRefusal> transformJstgJson(
          Path jstgPath, JstgStageContext context) {
        return first.transformJstgJson(jstgPath, context)
            .or(() -> second.transformJstgJson(jstgPath, context));
      }

      @Override
      public Optional<HookRefusal> onMstgSccHash(String sccHash, Path jstgPath) {
        return first.onMstgSccHash(sccHash, jstgPath)
            .or(() -> second.onMstgSccHash(sccHash, jstgPath));
      }

      @Override
      public Optional<HookRefusal> beforePublishJar(
          Path candidateJar, PublishStageContext context) {
        return first.beforePublishJar(candidateJar, context)
            .or(() -> second.beforePublishJar(candidateJar, context));
      }
    };
  }

  /** Ambient hook binding for call sites that cannot thread hooks explicitly. */
  ThreadLocal<DriverPhaseHooks> BOUND = new ThreadLocal<>();

  /**
   * The ambient hooks, or {@link #NOOP} when nothing is bound, so the
   * default path stays byte-identical to the explicit {@code NOOP}.
   */
  static DriverPhaseHooks boundOrNoop() {
    DriverPhaseHooks hooks = BOUND.get();
    return hooks == null ? NOOP : hooks;
  }

  /** A {@link #bind} lease: closing restores the previous binding. */
  final class Binding implements AutoCloseable {
    private final DriverPhaseHooks previous;
    private boolean closed;

    private Binding(DriverPhaseHooks previous) {
      this.previous = previous;
    }

    /** Restores the previous binding (or clears it); idempotent. */
    @Override
    public void close() {
      if (closed) {
        return;
      }
      closed = true;
      if (previous == null) {
        BOUND.remove();
      } else {
        BOUND.set(previous);
      }
    }
  }

  /**
   * Binds hooks ambiently until the returned lease closes. The
   * previous binding is restored on close, so nesting is safe.
   */
  static Binding bind(DriverPhaseHooks hooks) {
    DriverPhaseHooks previous = BOUND.get();
    BOUND.set(Objects.requireNonNull(hooks, "hooks"));
    return new Binding(previous);
  }
}
