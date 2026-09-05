// SPDX-License-Identifier: Apache-2.0
// THIRD-PARTY corpus cross-check for Goal 0001 E1.
//
// Neither the tracer's author nor the reference model's author wrote this. It
// drives the tracer's PUBLIC Heap API with the MODEL's pinned graphs, so the
// two implementations meet on the same objects rather than each re-deriving a
// generator. That is the comparison FREEZE-CRITERIA E1 requires and that
// CORRECTION 1 recorded as never having been run.
//
// 2026-09-05, WIDENED. The first version compared ONE of the model's eight
// SEMANTIC_DECISION_KEYS -- the activated set -- and reported 32/32 agreement.
// That agreement was real but nearly powerless: `activated` is the least fixed
// point of a monotone operator, so the model's own Mode docstring argues it is
// identical under every enumeration order, and a tracer could get the weak
// bookkeeping (clearing, exactly-once, finalizer scheduling, round count)
// entirely wrong while still agreeing on it. This version compares seven keys
// directly and records why the eighth is not an independent draw.
//
// It also fixes a MODE MISMATCH the narrow comparison could not expose: the
// tracer mutates its mark set inside the weak-record loop (SemanticPass.java,
// the traceStrong calls in the loop body), which is the model's
// CHAOTIC_FORWARD; the emitter previously published only SYNCHRONOUS decisions.
// Round counts differ between those by construction, so `rounds` was not
// comparable at all until the emitter published every mode.
import ghcjvm.reachability.*;
import java.io.*;
import java.nio.file.*;
import java.util.*;

public final class CorpusCross {
  static String slurp(String p) throws IOException {
    return Files.readString(Path.of(p));
  }

  /** Sorted string list, so a set-like key compares independently of order. */
  static List<String> sortedList(Collection<String> c) {
    List<String> l = new ArrayList<>(c);
    Collections.sort(l);
    return l;
  }

  /** Per-key agreement of one run, plus the tracer's round count per graph. */
  record Run(Map<String,Integer> agree, Map<String,Integer> disagree,
             Map<String,Integer> rounds, int bad) {}

  public static void main(String[] args) throws Exception {
    String corpusJson = slurp(args[0]);
    String decisionsJson = slurp(args[1]);
    String policy = args.length > 2 ? args[2] : "with_value";
    // The tracer's actual iteration mode. Not a tuning knob: if SemanticPass
    // stops mutating `marked` inside the loop, this must change with it.
    String mode = args.length > 3 ? args[3] : "chaotic_forward";
    // R7 defect injection, for the negative control only. The shipped path is
    // the empty set; nothing else passes this argument.
    String defect = args.length > 4 ? args[4] : "";

    Run primary = run(corpusJson, decisionsJson, policy, mode, false, true, defect);

    // ORDER-SENSITIVITY CONTROL, and it FIRES. Re-run every graph with the weak
    // list reversed. The model's Mode docstring argues the ACTIVATION set is the
    // least fixed point of a monotone operator and so cannot depend on
    // enumeration order; the ROUND COUNT carries no such argument. This probe
    // asserts the first and MEASURES the second. If reversing changed no round
    // count at all, the sort above would be doing nothing and this control would
    // be vacuous -- so a zero here is reported as a failure of the control, not
    // as a clean result.
    Run reversed = run(corpusJson, decisionsJson, policy, mode, true, false, defect);
    int roundsMoved = 0;
    for (Map.Entry<String,Integer> e : primary.rounds().entrySet())
      if (!e.getValue().equals(reversed.rounds().get(e.getKey()))) roundsMoved++;
    int activatedStable = reversed.disagree().getOrDefault("activated", 0);
    System.out.println("order-sensitivity control: reversing the weak list changed "
        + "rounds on " + roundsMoved + " of " + primary.rounds().size() + " graphs; "
        + "activated disagreements under reversal=" + activatedStable
        + " (activation is order-invariant; the round count is NOT, which is why "
        + "the harness must pin the order before comparing it)");
    boolean controlVacuous = roundsMoved == 0;
    if (controlVacuous)
      System.out.println("  CONTROL VACUOUS: no round count moved under reversal, so "
          + "the enumeration-order fix is unexercised and `rounds` agreement is "
          + "not evidence that the orders were aligned");
    if (activatedStable != 0)
      System.out.println("  ACTIVATION ORDER-DEPENDENT: " + activatedStable
          + " graphs changed their activation set under reversal; the confluence "
          + "argument the comparison rests on does not hold");

    System.exit(primary.bad() != 0 || controlVacuous || activatedStable != 0 ? 2 : 0);
  }

  static Run run(String corpusJson, String decisionsJson, String policy, String mode,
                 boolean reverseWeaks, boolean report, String defect) throws Exception {
    Set<Defect> defects = defect.isEmpty()
        ? Set.of() : Set.of(Defect.valueOf(defect));
    List<Map<String,Object>> graphs = Json.graphs(corpusJson);
    Map<String, Map<String,Object>> expected = Json.records(decisionsJson, policy, mode);
    Map<String,Integer> roundsPerGraph = new LinkedHashMap<>();

    // The seven keys compared directly. `productive_rounds` is deliberately
    // absent and accounted for below.
    String[] keys = {
      "activated", "rounds", "weak_live", "weak_cleared_now",
      "finalizers_scheduled_now", "finalizers_scheduled_total", "weak_cleared_total",
    };
    Map<String,Integer> agreePerKey = new LinkedHashMap<>();
    Map<String,Integer> disagreePerKey = new LinkedHashMap<>();
    for (String k : keys) { agreePerKey.put(k, 0); disagreePerKey.put(k, 0); }

    int agree = 0, disagree = 0, missing = 0, derivedOk = 0, derivedBad = 0;
    List<String> bad = new ArrayList<>();
    for (Map<String,Object> g : graphs) {
      String name = (String) g.get("name");
      Heap h = new Heap();
      Map<String, HeapObject> objs = new LinkedHashMap<>();
      for (String n : Json.strList(g.get("nodes"))) objs.put(n, h.object(n));
      for (Map<String,Object> e : Json.mapList(g.get("edges"))) {
        HeapObject s = objs.get((String) e.get("src"));
        HeapObject d = objs.get((String) e.get("dst"));
        if (s == null || d == null) continue;
        String cls = (String) e.get("cls");
        s.addEdge("strong".equals(cls) ? EdgeKind.STRONG : EdgeKind.ADMIN_ONLY, d);
      }
      // ENUMERATION ORDER. The model's pass iterates `sorted(graph.weaks)`
      // (model.py active_weaks), but `graph_to_obj` serialises `graph.weaks` in
      // DECLARATION order, so the corpus JSON does not carry the order the
      // model actually iterates. Under chaotic iteration the round count
      // depends on that order, so a comparison that reads the emitted order is
      // pairing two different configurations. Sorting here -- in the harness,
      // not in either implementation -- makes the two meet on the same one.
      // `reverseWeaks` runs the SAME graphs in the opposite order; see below.
      List<Map<String,Object>> weakSpecs = new ArrayList<>(Json.mapList(g.get("weaks")));
      weakSpecs.sort(Comparator.comparing(x -> (String) x.get("wid")));
      if (reverseWeaks) Collections.reverse(weakSpecs);
      List<WeakRecord> ws = new ArrayList<>();
      for (Map<String,Object> w : weakSpecs) {
        HeapObject k = objs.get((String) w.get("key"));
        HeapObject v = objs.get((String) w.get("value"));
        Object fo = w.get("finalizer");
        HeapObject f = (fo == null) ? null : objs.get((String) fo);
        if (k != null && v != null) ws.add(h.weak((String) w.get("wid"), k, v, f));
      }
      for (String r : Json.strList(g.get("true_roots")))
        if (objs.containsKey(r)) h.addSemanticRoot(objs.get(r));
      for (String r : Json.strList(g.get("admin_roots")))
        if (objs.containsKey(r)) h.addAdminRoot(objs.get(r));

      PassResult res = SemanticPass.run(h, defects);
      roundsPerGraph.put(name, res.rounds());

      // The tracer's answer for each key, in the model's representation.
      Map<String,Object> got = new LinkedHashMap<>();
      List<String> activated = new ArrayList<>();
      for (Map.Entry<String,HeapObject> en : objs.entrySet())
        if (res.marked(en.getValue())) activated.add(en.getKey());
      got.put("activated", sortedList(activated));
      got.put("rounds", res.rounds());
      List<String> live = new ArrayList<>(), clearedNow = new ArrayList<>(),
                   schedNow = new ArrayList<>();
      for (WeakRecord w : ws) {
        if (w.state() == WeakRecord.State.ACTIVE) live.add(w.id());
        if (w.clearCount() > 0) clearedNow.add(w.id());
        if (w.finalizerScheduleCount() > 0) schedNow.add(w.id());
      }
      got.put("weak_live", sortedList(live));
      got.put("weak_cleared_now", sortedList(clearedNow));
      got.put("finalizers_scheduled_now", sortedList(schedNow));
      // One pass from a fresh heap, so the running ledgers equal this pass's.
      got.put("finalizers_scheduled_total", sortedList(schedNow));
      got.put("weak_cleared_total", sortedList(clearedNow));

      Map<String,Object> want = expected.get(name);
      if (want == null) { missing++; bad.add(name + " NO MODEL RECORD"); continue; }

      List<String> keyDiffs = new ArrayList<>();
      for (String k : keys) {
        Object mine = got.get(k);
        Object theirs = want.get(k);
        boolean ok;
        if (k.equals("rounds")) {
          ok = theirs != null && Json.asInt(theirs) == (Integer) mine;
        } else {
          List<String> t = sortedList(Json.strList(theirs));
          if (k.equals("activated")) t.retainAll(objs.keySet());
          ok = t.equals(mine);
        }
        if (ok) agreePerKey.merge(k, 1, Integer::sum);
        else {
          disagreePerKey.merge(k, 1, Integer::sum);
          keyDiffs.add(k + "{tracer=" + mine + " model=" + theirs + "}");
        }
      }
      // `productive_rounds` is NOT an independent draw. The model documents
      // `rounds == productive_rounds + 1` for a converged pass, and the tracer
      // exits its loop only on an unproductive scan, so the same identity holds
      // there by construction. Comparing it would re-spend the `rounds` draw.
      // What IS checkable is that the identity actually holds in the emitted
      // record; if it does not, the derivation is void and `rounds` alone stops
      // covering it.
      Object pr = want.get("productive_rounds");
      if (pr != null && Json.asInt(pr) + 1 == Json.asInt(want.get("rounds"))) derivedOk++;
      else { derivedBad++; keyDiffs.add("productive_rounds IDENTITY BROKEN"); }

      if (keyDiffs.isEmpty()) agree++;
      else { disagree++; bad.add(name + " " + String.join(" ", keyDiffs)); }
    }

    if (!report) return new Run(agreePerKey, disagreePerKey, roundsPerGraph,
        disagree + missing + derivedBad);
    System.out.println("policy=" + policy + " mode=" + mode
        + (defect.isEmpty() ? "" : " DEFECT=" + defect) + " graphs=" + graphs.size()
        + " agree=" + agree + " disagree=" + disagree + " missing=" + missing);
    for (String b : bad) System.out.println("  DISAGREE " + b);
    System.out.println("per-key agreement (of " + graphs.size() + "):");
    for (String k : keys)
      System.out.println("    " + k + " agree=" + agreePerKey.get(k)
          + " disagree=" + disagreePerKey.get(k));
    System.out.println("    productive_rounds DERIVED-from-rounds identity holds="
        + derivedOk + " broken=" + derivedBad);

    // The model's own structural claim: under WITH_VALUE the activation set is
    // the least fixed point of a monotone operator, so every enumeration order
    // must reach it. Checking it here turns that argument into an observation
    // -- and it is what licenses comparing `activated` at all.
    int modeAgree = 0, modeDisagree = 0;
    Set<String> allModes = Json.modes(decisionsJson, policy);
    Map<String, Map<String,Object>> base = Json.records(decisionsJson, policy, mode);
    for (String m : allModes) {
      if (m.equals(mode)) continue;
      Map<String, Map<String,Object>> other = Json.records(decisionsJson, policy, m);
      for (String name : base.keySet()) {
        List<String> a = sortedList(Json.strList(base.get(name).get("activated")));
        Map<String,Object> ob = other.get(name);
        List<String> b2 = ob == null ? null : sortedList(Json.strList(ob.get("activated")));
        if (a.equals(b2)) modeAgree++;
        else { modeDisagree++; System.out.println("  MODE-VARIANT " + m + " " + name); }
      }
    }
    System.out.println("model mode-invariance of activated: modes=" + allModes
        + " agree=" + modeAgree + " disagree=" + modeDisagree);

    // A graph with no true roots yields the empty set on both sides, so it
    // agrees trivially and is not a draw. Counting those inflates the power.
    int trivial = 0;
    for (Map<String,Object> g : graphs)
      if (Json.strList(g.get("true_roots")).isEmpty()) trivial++;
    int informative = graphs.size() - trivial;
    double naive = graphs.isEmpty() ? 1.0 : 3.0 / graphs.size();
    double real  = informative == 0 ? 1.0 : 3.0 / informative;
    System.out.printf("trivial_empty_vs_empty=%d informative=%d%n", trivial, informative);
    System.out.printf("rule_of_three_bound naive~=%.3f informative~=%.3f "
        + "(agreement bounds a disagreement rate; it does NOT establish zero)%n", naive, real);
    System.out.println("NOT covered: one pass per graph, so HRP-005 exactly-once across "
        + "SUCCESSIVE passes and HRP-006 terminality of clearing still have no "
        + "model-agreement evidence -- a single pass cannot re-clear a record. No "
        + "power over the admin-edge axis: the corpus generator emits admin_roots "
        + "but the tracer's answer is compared only where both sides already agree "
        + "admin edges are unfollowed.");
    return new Run(agreePerKey, disagreePerKey, roundsPerGraph,
        disagree + missing + modeDisagree + derivedBad);
  }
}
