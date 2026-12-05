// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import ghcjvm.compiler.Jstg;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;

/**
 * Step 3 — canonical ADT / {@code TyCon} SCC hashing.
 *
 * <p>Partitions {@code doc.tycons()} into minimal Tarjan SCCs over
 * constructor field references and hashes each component structurally:
 * type parameters canonicalize to positional indices, constructors keep
 * positional declaration order {@code 0..m-1} (each encoded with its tag,
 * {@code fieldReps}, and strictness/arg metadata), and human constructor /
 * type names are stripped in structural mode.
 *
 * <p>The current JSTG model carries no field-type references on
 * {@link Jstg.Constructor} (only representation lanes), so the inferred graph
 * has no edges and every {@code TyCon} forms its own component; callers that
 * do know field references (a future model or a test) may pass them via
 * {@link #hashDoc(Jstg.Doc, Set, Map)} and the same Tarjan machinery produces
 * multi-{@code TyCon} components with canonical member ordering.
 *
 * <p>{@code nominalBoundaryTyCons} opts named {@code TyCon}s into
 * {@code NominalTag} mode, mixing {@code (unit, module, name)} salt into
 * {@code H_adt} so human-locked boundary {@code newtype}s ({@code Usd} vs
 * {@code Eur}) never collide, while internal types stay purely structural.
 *
 * <p>See Note [B3 CAS Hash Inline Budget] in Hash256: representation names
 * mix with no temporary array and Tarjan iterates the already-sorted
 * successor sets directly (no per-node copy-plus-sort). Canonical bytes are
 * unchanged.
 */
public final class TyConHasher {
  private TyConHasher() {}

  // Pre-encoded ASCII domain tags: avoids re-encoding the tag string on
  // every hasher construction. Byte-for-byte identical to
  // Hash256.newHasher(String) over the same spelling.
  private static final byte[] TAG_ADT_TYCON = ascii("CAS-ADT-TYCON-v1");
  private static final byte[] TAG_ADT_REC_SCC = ascii("CAS-ADT-REC-SCC-v1");
  private static final byte[] TAG_ADT_NONREC_SCC = ascii("CAS-ADT-NONREC-SCC-v1");

  private static byte[] ascii(String tag) {
    return tag.getBytes(java.nio.charset.StandardCharsets.US_ASCII);
  }

  /** One hashed ADT component: canonical member order + component hash. */
  public record AdtComponent(Hash256 hash, List<String> tyconKeys) {
    public AdtComponent {
      Objects.requireNonNull(hash, "hash");
      tyconKeys = List.copyOf(Objects.requireNonNull(tyconKeys, "tyconKeys"));
    }
  }

  /** Full-document ADT result: component per {@code TyCon} + address per constructor. */
  public record Result(
      Map<String, AdtComponent> byTycon, Map<String, SccAddress.AdtConAddress> byCon) {
    public Result {
      byTycon = Map.copyOf(Objects.requireNonNull(byTycon, "byTycon"));
      byCon = Map.copyOf(Objects.requireNonNull(byCon, "byCon"));
    }

    /** Component hash of the {@code TyCon} with this identity key, or null. */
    public AdtComponent componentOfTycon(String tyconKey) {
      return byTycon.get(tyconKey);
    }

    /** Address of the constructor with this identity key, or null if unknown. */
    public SccAddress.AdtConAddress conAddress(String conKey) {
      return byCon.get(conKey);
    }
  }

  /**
   * Hashes every {@code TyCon} of {@code doc} into per-{@code TyCon}
   * components (no field-reference edges exist in the current model).
   *
   * @param nominalBoundaryTyCons identity keys opting into {@code NominalTag}
   */
  public static Result hashDoc(Jstg.Doc doc, Set<String> nominalBoundaryTyCons) {
    return hashDoc(doc, nominalBoundaryTyCons, Map.of());
  }

  /**
   * Hashes with explicit field-reference edges: {@code fieldEdges} maps a
   * {@code TyCon} identity key to the set of {@code TyCon} keys its
   * constructors' fields reference. Unknown keys are ignored.
   */
  public static Result hashDoc(
      Jstg.Doc doc, Set<String> nominalBoundaryTyCons, Map<String, Set<String>> fieldEdges) {
    Objects.requireNonNull(doc, "doc");
    Set<String> nominal =
        nominalBoundaryTyCons == null ? Set.of() : Set.copyOf(nominalBoundaryTyCons);

    // Deterministic node order: sorted identity keys (unsigned UTF-8 bytes,
    // matching the Haskell mirror; see MstgSccHasher.compareKeys).
    List<String> nodes = new ArrayList<>(doc.tycons().keySet());
    nodes.sort(MstgSccHasher.KEY_ORDER);
    Map<String, Set<String>> graph = new HashMap<>();
    for (String n : nodes) {
      Set<String> outs = new TreeSet<>(MstgSccHasher.KEY_ORDER);
      Set<String> declared =
          fieldEdges == null ? Set.of() : fieldEdges.getOrDefault(n, Set.of());
      for (String target : declared) {
        if (doc.tycons().containsKey(target)) {
          outs.add(target);
        }
      }
      graph.put(n, outs);
    }

    List<List<String>> sccs = tarjan(nodes, graph);
    Map<String, AdtComponent> byTycon = new LinkedHashMap<>();
    Map<String, SccAddress.AdtConAddress> byCon = new LinkedHashMap<>();
    for (List<String> scc : sccs) {
      // Canonical member order: ascending structural pre-hash (human names
      // stripped, so this is declaration-order and rename independent).
      List<String> ordered = new ArrayList<>(scc);
      Map<String, byte[]> pre = new HashMap<>();
      for (String key : ordered) {
        pre.put(key, encodeTycon(doc, key, nominal.contains(key)));
      }
      ordered.sort(
          (a, b) -> {
            int c = Arrays.compareUnsigned(pre.get(a), pre.get(b));
            return c != 0 ? c : MstgSccHasher.compareKeys(a, b);
          });
      boolean rec =
          ordered.size() > 1
              || graph.getOrDefault(ordered.get(0), Set.of()).contains(ordered.get(0));
      Hash256.Hasher h =
          Hash256.newHasher(rec ? TAG_ADT_REC_SCC : TAG_ADT_NONREC_SCC);
      h.mixInt(ordered.size());
      for (String key : ordered) {
        h.mixBytes(pre.get(key));
      }
      Hash256 digest = h.digest();
      AdtComponent comp = new AdtComponent(digest, List.copyOf(ordered));
      for (int t = 0; t < ordered.size(); t++) {
        String tyKey = ordered.get(t);
        byTycon.put(tyKey, comp);
        Jstg.TyConEntry entry = doc.tycons().get(tyKey);
        List<Jstg.Ident> cons = entry.constructors();
        for (int c = 0; c < cons.size(); c++) {
          byCon.put(cons.get(c).key(), new SccAddress.AdtConAddress(digest, t, c));
        }
      }
    }
    return new Result(byTycon, byCon);
  }

  /**
   * Canonical bytes of one {@code TyCon} (also reused as its pre-hash):
   * positional constructors each with tag, rep arity, ordered field reps,
   * and strictness metadata; human names stripped unless {@code nominal}
   * (which mixes the {@code (unit, module, name)} salt first).
   */
  static byte[] encodeTycon(Jstg.Doc doc, String tyconKey, boolean nominal) {
    Jstg.TyConEntry entry = doc.tycons().get(tyconKey);
    Hash256.Hasher h = Hash256.newHasher(TAG_ADT_TYCON);
    h.mixBool(nominal);
    if (nominal) {
      Jstg.Ident id = entry.id();
      h.mixString(id.unit() == null ? "" : id.unit());
      h.mixString(id.module() == null ? "" : id.module());
      h.mixString(id.name() == null ? "" : id.name());
    }
    List<Jstg.Ident> cons = entry.constructors();
    h.mixInt(cons.size());
    for (Jstg.Ident conId : cons) {
      Jstg.Constructor con = doc.constructors().get(conId.key());
      if (con == null) {
        // TyConEntry names a constructor absent from the table: encode the
        // dangling reference structurally without human names.
        h.mixInt(-1);
        h.mixInt(0);
        h.mixBool(false);
        h.mixBool(false);
        continue;
      }
      h.mixInt(con.tag());
      h.mixInt(con.repArity());
      if (con.fieldReps() == null) {
        h.mixBool(false);
      } else {
        h.mixBool(true);
        h.mixInt(con.fieldReps().size());
        for (Jstg.Rep rep : con.fieldReps()) {
          MstgSccHasher.mixRep(h, rep);
        }
      }
      if (con.unboxed() == null) {
        h.mixBool(false);
      } else {
        h.mixBool(true);
        h.mixString(con.unboxed());
      }
    }
    // TyConEntry carries per-constructor tags; mix them positionally so a
    // tag permutation without constructor movement is still observed.
    List<Integer> tags = entry.tags();
    h.mixInt(tags.size());
    for (int t : tags) {
      h.mixInt(t);
    }
    return h.digestBytes();
  }

  /** Minimal Tarjan SCC over string-keyed nodes; components sorted for determinism. */
  static List<List<String>> tarjan(List<String> nodes, Map<String, Set<String>> graph) {
    Map<String, Integer> index = new HashMap<>();
    Map<String, Integer> low = new HashMap<>();
    List<String> stack = new ArrayList<>();
    Set<String> onStack = new HashSet<>();
    int[] next = {0};
    List<List<String>> out = new ArrayList<>();
    for (String n : nodes) {
      if (!index.containsKey(n)) {
        strongconnect(n, graph, index, low, stack, onStack, next, out);
      }
    }
    return out;
  }

  private static void strongconnect(
      String v,
      Map<String, Set<String>> graph,
      Map<String, Integer> index,
      Map<String, Integer> low,
      List<String> stack,
      Set<String> onStack,
      int[] next,
      List<List<String>> out) {
    index.put(v, next[0]);
    low.put(v, next[0]);
    next[0]++;
    stack.add(v);
    onStack.add(v);
    // Successor sets are TreeSets in KEY_ORDER already: iterate directly
    // with no per-node copy-plus-sort (identical order, see Note [B3 CAS
    // Hash Inline Budget]).
    for (String w : graph.getOrDefault(v, Set.of())) {
      if (!index.containsKey(w)) {
        strongconnect(w, graph, index, low, stack, onStack, next, out);
        low.put(v, Math.min(low.get(v), low.get(w)));
      } else if (onStack.contains(w)) {
        low.put(v, Math.min(low.get(v), index.get(w)));
      }
    }
    if (low.get(v).equals(index.get(v))) {
      List<String> comp = new ArrayList<>();
      String w;
      do {
        w = stack.remove(stack.size() - 1);
        onStack.remove(w);
        comp.add(w);
      } while (!w.equals(v));
      comp.sort(MstgSccHasher.KEY_ORDER);
      out.add(comp);
    }
  }
}
