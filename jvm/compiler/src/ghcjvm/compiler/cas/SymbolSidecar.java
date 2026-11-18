// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import ghcjvm.rts.Json;
import ghcjvm.rts.Json.Refused;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

/**
 * Lexical span extraction and {@code costCenterId} metadata table.
 *
 * <p>Source ticks are stripped before hashing (moving a function down a file
 * never changes {@code H_mstg}) and their spans are recorded here instead, so
 * human {@code (Module, OccName, SrcSpan)} lookup stays exact.
 *
 * <p>Tick payload convention: the JSTG model carries a tick as a bare kind
 * string, so a source span rides in the string as
 * {@code source <file>:<startLine>:<startCol>:<endLine>:<endCol>[:<label>]}
 * (1-based lines/columns; the file must not contain {@code ':'}). A bare
 * {@code "source"} tick carries no location and records nothing. Malformed
 * payloads are ignored (the tick is still stripped from the hash).
 */
public final class SymbolSidecar {
  /** One lexical source span (1-based lines/columns; {@code label} may be empty). */
  public record SourceSpan(
      String file, int startLine, int startCol, int endLine, int endCol, String label) {
    public SourceSpan {
      Objects.requireNonNull(file, "file");
      Objects.requireNonNull(label, "label");
    }
  }

  /** Metadata for one top-level binder: its address, cost center, and spans. */
  public record SymbolEntry(
      String unit,
      String module,
      String occName,
      SccAddress address,
      long lexicalCostCenterId,
      List<SourceSpan> spans) {
    public SymbolEntry {
      Objects.requireNonNull(unit, "unit");
      Objects.requireNonNull(module, "module");
      Objects.requireNonNull(occName, "occName");
      Objects.requireNonNull(address, "address");
      spans = List.copyOf(Objects.requireNonNull(spans, "spans"));
    }
  }

  private final TreeMap<String, List<SourceSpan>> pendingSpans = new TreeMap<>();
  private final TreeMap<String, SymbolEntry> entries = new TreeMap<>();

  /** Records a span observed while canonicalizing the binder with this identity key. */
  public synchronized void recordSpan(String binderKey, SourceSpan span) {
    Objects.requireNonNull(binderKey, "binderKey");
    Objects.requireNonNull(span, "span");
    pendingSpans.computeIfAbsent(binderKey, k -> new ArrayList<>()).add(span);
  }

  /**
   * Publishes the final entry for a binder once its {@link SccAddress} is
   * known; the lexical id is derived deterministically from the address.
   */
  public synchronized void publish(
      String binderKey, String unit, String module, String occName, SccAddress address) {
    Objects.requireNonNull(binderKey, "binderKey");
    Objects.requireNonNull(address, "address");
    List<SourceSpan> spans =
        List.copyOf(pendingSpans.getOrDefault(binderKey, List.of()));
    entries.put(
        binderKey,
        new SymbolEntry(unit, module, occName, address, address.lexicalCostCenterId(), spans));
  }

  /** Entry for this binder identity key, or null. */
  public synchronized SymbolEntry byKey(String binderKey) {
    return entries.get(binderKey);
  }

  /** First entry with this lexical cost-center id, or null. */
  public synchronized SymbolEntry byCostCenterId(long id) {
    for (SymbolEntry e : entries.values()) {
      if (e.lexicalCostCenterId() == id) {
        return e;
      }
    }
    return null;
  }

  /** All entries sorted by binder key. */
  public synchronized List<SymbolEntry> entries() {
    return List.copyOf(entries.values());
  }

  /** Binder keys in sorted order. */
  public synchronized List<String> keys() {
    return List.copyOf(entries.keySet());
  }

  /** Number of published entries. */
  public synchronized int size() {
    return entries.size();
  }

  /**
   * Parses a source-tick payload into a span, or null when {@code tick} is
   * not a source tick or carries no parseable location.
   */
  public static SourceSpan parseSourceTick(String tick) {
    if (tick == null || !tick.startsWith("source")) {
      return null;
    }
    String rest = tick.substring("source".length()).trim();
    if (rest.isEmpty()) {
      return null;
    }
    String[] parts = rest.split(":", -1);
    if (parts.length < 5) {
      return null;
    }
    String label = "";
    String file;
    int sl;
    int sc;
    int el;
    int ec;
    try {
      if (parts.length == 5) {
        file = parts[0];
        sl = Integer.parseInt(parts[1]);
        sc = Integer.parseInt(parts[2]);
        el = Integer.parseInt(parts[3]);
        ec = Integer.parseInt(parts[4]);
      } else {
        file = parts[0];
        sl = Integer.parseInt(parts[1]);
        sc = Integer.parseInt(parts[2]);
        el = Integer.parseInt(parts[3]);
        ec = Integer.parseInt(parts[4]);
        StringBuilder sb = new StringBuilder(parts[5]);
        for (int i = 6; i < parts.length; i++) {
          sb.append(':').append(parts[i]);
        }
        label = sb.toString();
      }
    } catch (NumberFormatException e) {
      return null;
    }
    if (file.isEmpty() || sl < 0 || sc < 0 || el < 0 || ec < 0) {
      return null;
    }
    return new SourceSpan(file, sl, sc, el, ec, label);
  }

  /** Deterministic JSON serialization (entries sorted by binder key). */
  public synchronized String toJson() {
    Map<String, Object> root = new LinkedHashMap<>();
    root.put("v", 1);
    List<Object> list = new ArrayList<>();
    for (Map.Entry<String, SymbolEntry> en : entries.entrySet()) {
      SymbolEntry e = en.getValue();
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("key", en.getKey());
      m.put("unit", e.unit());
      m.put("module", e.module());
      m.put("name", e.occName());
      m.put("scc", e.address().sccHash().toHex());
      m.put("proj", e.address().projectionIndex());
      // 64-bit ids exceed canonical-JSON integers: stored as a decimal string.
      m.put("cc", Long.toString(e.lexicalCostCenterId()));
      List<Object> spans = new ArrayList<>();
      for (SourceSpan s : e.spans()) {
        Map<String, Object> sm = new LinkedHashMap<>();
        sm.put("file", s.file());
        sm.put("sl", s.startLine());
        sm.put("sc", s.startCol());
        sm.put("el", s.endLine());
        sm.put("ec", s.endCol());
        sm.put("label", s.label());
        spans.add(sm);
      }
      m.put("spans", spans);
      list.add(m);
    }
    root.put("entries", list);
    return Json.render(root);
  }

  /** Parses {@link #toJson()} output back into entries. */
  public static SymbolSidecar fromJson(String json) throws Refused {
    Objects.requireNonNull(json, "json");
    Object top =
        Json.parse(json.getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Map<String, Object> root = Json.obj(top, "sidecar");
    SymbolSidecar out = new SymbolSidecar();
    for (Object o : Json.arr(Json.get(root, "entries", "sidecar"), "entries")) {
      Map<String, Object> m = Json.obj(o, "entry");
      String key = Json.str(Json.get(m, "key", "entry"), "key");
      Hash256 hash = Hash256.ofHex(Json.str(Json.get(m, "scc", "entry"), "scc"));
      int proj = Json.num(Json.get(m, "proj", "entry"), "proj");
      long cc;
      try {
        cc = Long.parseLong(Json.str(Json.get(m, "cc", "entry"), "cc"));
      } catch (NumberFormatException e) {
        throw new Refused("sidecar cost-center id is not a long");
      }
      List<SourceSpan> spans = new ArrayList<>();
      for (Object so : Json.arr(Json.get(m, "spans", "entry"), "spans")) {
        Map<String, Object> sm = Json.obj(so, "span");
        spans.add(
            new SourceSpan(
                Json.str(Json.get(sm, "file", "span"), "file"),
                Json.num(Json.get(sm, "sl", "span"), "sl"),
                Json.num(Json.get(sm, "sc", "span"), "sc"),
                Json.num(Json.get(sm, "el", "span"), "el"),
                Json.num(Json.get(sm, "ec", "span"), "ec"),
                Json.str(Json.get(sm, "label", "span"), "label")));
      }
      SccAddress addr = new SccAddress(hash, proj);
      if (addr.lexicalCostCenterId() != cc) {
        throw new Refused("sidecar cost-center id does not match (scc, proj)");
      }
      out.entries.put(
          key,
          new SymbolEntry(
              Json.str(Json.get(m, "unit", "entry"), "unit"),
              Json.str(Json.get(m, "module", "entry"), "module"),
              Json.str(Json.get(m, "name", "entry"), "name"),
              addr,
              cc,
              spans));
    }
    return out;
  }

  /** Entries keyed by binder key (sorted copy). */
  public synchronized Map<String, SymbolEntry> asMap() {
    return Collections.unmodifiableMap(new TreeMap<>(entries));
  }
}
