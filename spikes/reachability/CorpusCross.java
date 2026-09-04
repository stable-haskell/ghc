// SPDX-License-Identifier: Apache-2.0
// THIRD-PARTY corpus cross-check for Goal 0001 E1.
//
// Neither the tracer's author nor the reference model's author wrote this. It
// drives the tracer's PUBLIC Heap API with the MODEL's pinned graphs, so the
// two implementations meet on the same objects rather than each re-deriving a
// generator. That is the comparison FREEZE-CRITERIA E1 requires and that
// CORRECTION 1 recorded as never having been run.
import ghcjvm.reachability.*;
import java.io.*;
import java.nio.file.*;
import java.util.*;

public final class CorpusCross {
  // Minimal JSON reader: the corpus is machine-generated and flat.
  static String slurp(String p) throws IOException {
    return Files.readString(Path.of(p));
  }

  public static void main(String[] args) throws Exception {
    String corpusJson = slurp(args[0]);
    String decisionsJson = slurp(args[1]);
    String policy = args.length > 2 ? args[2] : "with_value";

    List<Map<String,Object>> graphs = Json.graphs(corpusJson);
    Map<String, Set<String>> expected = Json.decisions(decisionsJson, policy);

    int agree = 0, disagree = 0;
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
      for (Map<String,Object> w : Json.mapList(g.get("weaks"))) {
        HeapObject k = objs.get((String) w.get("key"));
        HeapObject v = objs.get((String) w.get("value"));
        Object fo = w.get("finalizer");
        HeapObject f = (fo == null) ? null : objs.get((String) fo);
        if (k != null && v != null) h.weak((String) w.get("wid"), k, v, f);
      }
      for (String r : Json.strList(g.get("true_roots")))
        if (objs.containsKey(r)) h.addSemanticRoot(objs.get(r));
      for (String r : Json.strList(g.get("admin_roots")))
        if (objs.containsKey(r)) h.addAdminRoot(objs.get(r));

      PassResult res = SemanticPass.run(h);
      Set<String> got = new TreeSet<>();
      for (Map.Entry<String,HeapObject> en : objs.entrySet())
        if (res.marked(en.getValue())) got.add(en.getKey());

      Set<String> want = expected.getOrDefault(name, Collections.emptySet());
      // The model reports activation over graph nodes; weak-record ids are
      // bookkeeping in the tracer, so compare only over declared node names.
      Set<String> wantNodes = new TreeSet<>(want);
      wantNodes.retainAll(objs.keySet());
      if (got.equals(wantNodes)) { agree++; }
      else {
        disagree++;
        Set<String> onlyTracer = new TreeSet<>(got); onlyTracer.removeAll(wantNodes);
        Set<String> onlyModel  = new TreeSet<>(wantNodes); onlyModel.removeAll(got);
        bad.add(name + " tracerOnly=" + onlyTracer + " modelOnly=" + onlyModel);
      }
    }
    System.out.println("policy=" + policy + " graphs=" + graphs.size()
        + " agree=" + agree + " disagree=" + disagree);
    for (String b : bad) System.out.println("  DISAGREE " + b);
    // 2026-09-05. Report the INFORMATIVE bound, not just the naive one. A graph
    // with no true roots yields the empty set on both sides, so it agrees
    // trivially and is not a draw. Counting those inflates the apparent power.
    int trivial = 0;
    for (Map<String,Object> g : graphs)
      if (Json.strList(g.get("true_roots")).isEmpty()) trivial++;
    int informative = graphs.size() - trivial;
    double naive = graphs.isEmpty() ? 1.0 : 3.0 / graphs.size();
    double real  = informative == 0 ? 1.0 : 3.0 / informative;
    System.out.printf("trivial_empty_vs_empty=%d informative=%d%n", trivial, informative);
    System.out.printf("rule_of_three_bound naive~=%.3f informative~=%.3f "
        + "(agreement bounds a disagreement rate; it does NOT establish zero)%n", naive, real);
    System.out.println("NOT covered: one pass per graph (so HRP-005 exactly-once and "
        + "HRP-006 terminality have no model-agreement evidence), one enumeration mode, "
        + "one of eight SEMANTIC_DECISION_KEYS, and no power over the admin-edge axis.");
    System.exit(disagree == 0 ? 0 : 2);
  }
}
