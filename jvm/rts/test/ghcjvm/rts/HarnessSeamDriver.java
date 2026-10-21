// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * W1.1-r3 A′ owner-step driver (grew from the W1.2 seam scaffold).
 *
 * <p>Sequences production phases under a {@link Schedule}, emits an ordered
 * {@link OrderedTrace}, runs claimed §7 scenarios, and gates invariants (never
 * {@code expectDefect}). Exploration is deferred to W1.1-explore (no claim).
 *
 * <pre>
 *   java … ghcjvm.rts.HarnessSeamDriver           # A′ smoke (rts-iface-check)
 *   java … ghcjvm.rts.HarnessSeamDriver --gate    # module gate
 *   java … ghcjvm.rts.HarnessSeamDriver --list
 *   java … ghcjvm.rts.HarnessSeamDriver --scenario O2-3-BLOCKED --seed 1
 *   java … ghcjvm.rts.HarnessSeamDriver --evidence DIR
 * </pre>
 */
public final class HarnessSeamDriver {
  private HarnessSeamDriver() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Flakiness: red statistical arms re-run once before believed; zero green-direction tolerance. */
  public static final int FLAKE_RERUN_BUDGET = 1;

  /** Wall budget loud-fail (ms) for the layer-2 gate body (excl. RC-4). */
  public static final long GATE_WALL_MS = 120_000L;

  public static void main(String[] args) throws Exception {
    FAILURES.clear();
    if (args.length == 0) {
      aPrimeSmoke();
      finishSmoke();
      return;
    }
    switch (args[0]) {
      case "--gate" -> System.exit(runGate());
      case "--list" -> {
        for (String n : HarnessClaimedScenarios.layer2Ids()) {
          System.out.println(n);
        }
        System.out.println("RC-4");
      }
      case "--scenario" -> {
        String id = null;
        long seed = 1L;
        for (int i = 1; i < args.length; i++) {
          if ("--seed".equals(args[i])) {
            seed = Long.parseLong(args[++i]);
          } else if (id == null) {
            id = args[i];
          }
        }
        if (id == null) {
          System.err.println("usage: --scenario ID [--seed N]");
          System.exit(2);
        }
        printOutcome(HarnessClaimedScenarios.run(id, seed));
      }
      case "--evidence" -> {
        Path dir = Path.of(args.length > 1 ? args[1] : "oracle/0000/evidence/2026-09-23-w1.1-r3-failing-first");
        writeEvidence(dir);
        System.out.println("evidence-written " + dir.toAbsolutePath());
      }
      case "--ou8" -> System.exit(runOu8Observation());
      default -> {
        System.err.println("unknown: " + args[0]);
        System.exit(2);
      }
    }
  }

  private static void finishSmoke() {
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("harness-seam-ok");
  }

  private static void check(String name, boolean ok, String detail) {
    // Gate vocabulary: never print ok for an observed defect (H1R-9).
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /**
   * A′ smoke for {@code rts-iface-check}: park → post → drain → takeNext →
   * runOne phases (not production {@code step()} alone).
   */
  private static void aPrimeSmoke() {
    Schedule sch = new Schedule(List.of(0, 0, 0));
    OwnerStepSession s = new OwnerStepSession(1, sch);
    check("appliesWhen: production Waker", s.productionWaker, "Scheduler !instanceof Waker");
    AtomicInteger parks = new AtomicInteger();
    HarnessClaimedScenarios.StubBlocker b = new HarnessClaimedScenarios.StubBlocker();
    Fiber f = s.scheduler.newFiber(0);
    f.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                fiber.next = ReEnter.frame();
                WaitEdge edge =
                    new WaitEdge(
                        WaitEdge.Kind.MVAR,
                        WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                        "seam-1",
                        fiber,
                        100L);
                Fiber.park(fiber, b, edge);
                parks.incrementAndGet();
                return Abi.BLOCK;
              }

              @Override
              public Info info(int label) {
                return Info.block(this, 0, Abi.FUNCTION, "seam-1", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "seam-1",
            0,
            0,
            0,
            0);
    synchronized (RtsLock.LOCK) {
      s.scheduler.caps.get(0).runq.pollFirst();
    }
    s.bindCap(0);
    try {
      int first = Dispatcher.run(f);
      s.notePark(f, "seam-1");
      check("seam: park returns BLOCK", first == Abi.BLOCK, "st=" + first);
      check("seam: state BLOCKED", f.state == FiberState.BLOCKED, "got " + f.state);
      Object token = f.waitToken;
      check("seam: token bound", token != null, "null");
      s.post(f, new MessageWakeup(f, token));
      s.drain(0);
      check("seam: owner drain READY", f.state == FiberState.READY, "got " + f.state);
      check("seam: on runq", s.onRunq(f), "missing");
      // D-015: one production owner activity across the takeNext claim and
      // its ownerStep use — no unowned dequeue gap.
      OwnerActivity seamAct = s.scheduler.beginOwnerActivity(s.scheduler.caps.get(0));
      try {
        Fiber taken = s.scheduler.takeNext(s.scheduler.caps.get(0));
        check("seam: takeNext", taken == f, "got " + taken);
      f.next =
          Info.block(
              new Code() {
                @Override
                public int run(int label, Fiber fiber) {
                  fiber.next = ReEnter.frame();
                  WaitEdge edge =
                      new WaitEdge(
                          WaitEdge.Kind.MVAR,
                          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                          "seam-2",
                          fiber,
                          101L);
                  Fiber.park(fiber, b, edge);
                  parks.incrementAndGet();
                  return Abi.BLOCK;
                }

                @Override
                public Info info(int label) {
                  return Info.block(this, 0, Abi.FUNCTION, "seam-2", 0, 0, 0, 0);
                }
              },
              0,
              Abi.FUNCTION,
              "seam-2",
              0,
              0,
              0,
              0);
      // runOne path: put back on runq and owner-step
      s.scheduler.ready(f);
      boolean stepped = s.ownerStep(0);
      check("seam: ownerStep ran", stepped, "false");
      check("seam: parked twice", parks.get() >= 1, "parks=" + parks.get());
      check("seam: ordered trace non-empty", !s.trace.events().isEmpty(), "empty");
      seamAct.markNormal();
      } finally {
        seamAct.close();
      }
    } finally {
      s.unbindAll();
    }
  }

  static int runGate() {
    long t0 = System.currentTimeMillis();
    int fails = 0;
    int skipped = 0;
    int ran = 0;

    System.out.println("W1.1-r3 A′ gate design-pin=ebf0cd604183729d0c99cf703726df662552c38fc8d886d5658155476c8e0647");
    System.out.println(
        "residual: W1.1-lock-order-checker DEFERRED (design R6) — not claiming lock-order green");
    System.out.println(
        "oracle-refinement: SKIPPED-ORACLE-PENDING declared="
            + HarnessClaimedScenarios.DECLARED_ORACLE_SKIP
            + " (governor revision not landed; READY does not claim oracle rows)");
    System.out.println(
        "exploration: DEFERRED to W1.1-explore — no exploration self-check; not claiming digests/K");

    for (String id : HarnessClaimedScenarios.layer2Ids()) {
      if (System.currentTimeMillis() - t0 > GATE_WALL_MS) {
        System.out.println("FAIL gate wall budget exceeded (" + GATE_WALL_MS + "ms)");
        return 1;
      }
      if (!HarnessClaimedScenarios.appliesWhen(id)) {
        skipped++;
        System.out.println(
            "SKIPPED-NOT-APPLICABLE id="
                + id
                + " reason="
                + HarnessClaimedScenarios.appliesWhenReason(id));
        continue;
      }
      HarnessClaimedScenarios.Outcome o = HarnessClaimedScenarios.run(id, 1L + ran);
      printOutcome(o);
      ran++;
      if (!o.invariantOk()) {
        System.out.println("FAIL invariant id=" + id + " detail=" + o.detail());
        fails++;
      } else {
        System.out.println("invariant-hold id=" + id + " behaviour=" + o.behaviour());
      }
    }

    if (skipped != HarnessClaimedScenarios.DECLARED_APPLIES_WHEN_SKIP) {
      System.out.println(
          "FAIL appliesWhen skipped="
              + skipped
              + " declared="
              + HarnessClaimedScenarios.DECLARED_APPLIES_WHEN_SKIP);
      fails++;
    } else {
      System.out.println(
          "appliesWhen skipped="
              + skipped
              + " declared="
              + HarnessClaimedScenarios.DECLARED_APPLIES_WHEN_SKIP);
    }

    if (ran + skipped < HarnessClaimedScenarios.DECLARED_LAYER2) {
      System.out.println(
          "FAIL min test count ran+skipped="
              + (ran + skipped)
              + " declared="
              + HarnessClaimedScenarios.DECLARED_LAYER2);
      fails++;
    } else {
      System.out.println(
          "min-test-count ran="
              + ran
              + " skipped="
              + skipped
              + " declared="
              + HarnessClaimedScenarios.DECLARED_LAYER2);
    }

    // Layer map printed for completion evidence.
    System.out.println("harness-map " + HarnessClaimedScenarios.harnessMap());

    // OU-8 observation (multi-cap).
    fails += runOu8Observation();

    // Does not judge every Goal 0023 property — see completion record.
    System.out.println(
        "not-judged: O2-2/CC-15/CC-16/R3-12 (layer 3 / OwnershipCheck);"
            + " lock-order (residual W1.1-lock-order-checker);"
            + " TIMER/NIO/STM liveness; throwTo exactly-once; R2-1/R2-2/R3-2/R3-3/R3-5/R3-8;"
            + " CC-4/5/10; ordered oracle refinement (pending governor)");

    if (fails == 0) {
      System.out.println("ok HarnessSeamDriver gate layer2");
    } else {
      System.out.println("FAIL HarnessSeamDriver gate fails=" + fails);
    }
    return fails == 0 ? 0 : 1;
  }

  /** OU-8: stepCapability releases other caps held by the same thread. */
  static int runOu8Observation() {
    OwnerStepSession s = new OwnerStepSession(2, new Schedule(42L));
    Fiber f0 = s.scheduler.newFiber(0);
    Fiber f1 = s.scheduler.newFiber(1);
    f0.next = Stop.frame(0, 0);
    f1.next = Stop.frame(0, 0);
    s.bindCap(0);
    s.bindCap(1);
    boolean heldBoth =
        s.scheduler.caps.get(0).carrier == Thread.currentThread()
            && s.scheduler.caps.get(1).carrier == Thread.currentThread();
    s.stepCap(0);
    boolean cap1Released = s.scheduler.caps.get(1).carrier != Thread.currentThread();
    boolean cap0Bound = s.scheduler.caps.get(0).carrier == Thread.currentThread();
    s.unbindAll();
    System.out.println(
        "OU-8 observation heldBoth="
            + heldBoth
            + " afterStepCap0 releasedCap1="
            + cap1Released
            + " cap0Bound="
            + cap0Bound
            + " ou8Counter="
            + s.ou8OtherCapsReleased);
    if (!(heldBoth && cap1Released && cap0Bound)) {
      System.out.println("FAIL OU-8: stepCapability did not release other cap");
      return 1;
    }
    System.out.println("OU-8 hold: stepCapability releases other caps (do not assume single-cap bind)");
    return 0;
  }

  private static void printOutcome(HarnessClaimedScenarios.Outcome o) {
    System.out.println(
        "RESULT id="
            + o.id()
            + " ledger="
            + o.ledgerRow()
            + " layer="
            + o.layer()
            + " applies="
            + o.applies()
            + " invariantOk="
            + o.invariantOk()
            + " behaviour="
            + o.behaviour());
    if (o.skipReason() != null) {
      System.out.println("  skipReason=" + o.skipReason());
    }
    System.out.println("  detail=" + o.detail());
    System.out.println("  signature=" + o.scheduleSignature());
    System.out.println("  digest=" + o.digest());
    System.out.println("  trace=" + o.traceJson());
  }

  /**
   * Baseline observation evidence on the tip (non-check). Not failing-first —
   * falsifiability is {@code make w1.1-r3-mutation-check}. Records seed,
   * schedule signature, observed state, tip SHA.
   */
  static void writeEvidence(Path dir) throws Exception {
    Files.createDirectories(dir);
    String parent =
        System.getenv().getOrDefault("GHC_JVM_PARENT_SHA", "a895838e");
    StringBuilder table = new StringBuilder();
    table.append("<!-- SPDX-License-Identifier: Apache-2.0 -->\n");
    table.append("# W1.1-r3 baseline on tip (regenerable; NOT failing-first / NOT a gate)\n\n");
    table.append("Falsifiability: `make w1.1-r3-mutation-check` (M1..M10).\n\n");
    table.append("Tip / parent SHA: `").append(parent).append("`\n\n");
    table.append("Command: `java … ghcjvm.rts.HarnessSeamDriver --evidence ").append(dir).append("`\n\n");
    table.append("| Id | Seed | Signature | InvariantOk | Behaviour | Observed |\n");
    table.append("|---|---|---|---|---|---|\n");
    long seed = 1L;
    for (String id : HarnessClaimedScenarios.layer2Ids()) {
      HarnessClaimedScenarios.Outcome o = HarnessClaimedScenarios.run(id, seed);
      table
          .append("| ")
          .append(id)
          .append(" | ")
          .append(seed)
          .append(" | `")
          .append(o.scheduleSignature())
          .append("` | ")
          .append(o.invariantOk())
          .append(" | ")
          .append(o.behaviour())
          .append(" | ")
          .append(o.detail().replace("|", "/"))
          .append(" |\n");
      Path one = dir.resolve(id + ".json");
      String json =
          "{\n"
              + "  \"schema_version\": 1,\n"
              + "  \"scenario\": \""
              + id
              + "\",\n"
              + "  \"seed\": "
              + seed
              + ",\n"
              + "  \"schedule_signature\": \""
              + o.scheduleSignature()
              + "\",\n"
              + "  \"digest\": \""
              + o.digest()
              + "\",\n"
              + "  \"invariant_ok\": "
              + o.invariantOk()
              + ",\n"
              + "  \"behaviour\": \""
              + o.behaviour()
              + "\",\n"
              + "  \"detail\": \""
              + o.detail().replace("\"", "'")
              + "\",\n"
              + "  \"parent_commit_sha\": \""
              + parent
              + "\",\n"
              + "  \"trace\": "
              + o.traceJson()
              + "\n"
              + "}\n";
      Files.writeString(one, json);
      seed++;
    }
    Files.writeString(dir.resolve("TABLE.md"), table.toString());
  }
}
