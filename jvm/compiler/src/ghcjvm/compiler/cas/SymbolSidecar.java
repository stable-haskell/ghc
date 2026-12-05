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
 * <p>Tick payload convention: the JSTG wire format carries a tick as a bare
 * kind string, so a source span rides in the string as either
 * {@code source <file>:<sl>:<sc>:<el>:<ec>[:<label>]} or
 * {@code source <file>:<sl>:<sc>-<el>:<ec>[:<label>]}
 * (1-based lines/columns; the file must not contain {@code ':'}). A bare
 * {@code "source"} tick carries no location and records no span, but its raw
 * tag is still recorded. Malformed payloads are ignored (the tick is still
 * stripped from the hash).
 *
 * <p>Every observed raw tick tag (including bare {@code "source"}) is
 * recorded per binder alongside spans, so every top-level symbol keeps a
 * deterministic sidecar entry even when GHC emitted no locations.
 *
 * <p>See Note [B3 CAS Hash Inline Budget] in Hash256: source-tick parsing
 * scans indices with no split array or label builder, and sidecar merges
 * use plain loops. Parsed spans and merge winners are unchanged.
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

  /**
   * Metadata for one top-level binder: its address, binder-scoped cost
   * center, source spans, and raw tick tags.
   *
   * <p>{@code tickTags} holds every raw tick tag observed while
   * canonicalizing the binder (sorted, one entry per occurrence), so bare
   * {@code "source"} ticks without locations still leave a deterministic
   * trace.
   */
  public record SymbolEntry(
      String unit,
      String module,
      String occName,
      SccAddress address,
      long lexicalCostCenterId,
      List<SourceSpan> spans,
      List<String> tickTags) {
    public SymbolEntry {
      Objects.requireNonNull(unit, "unit");
      Objects.requireNonNull(module, "module");
      Objects.requireNonNull(occName, "occName");
      Objects.requireNonNull(address, "address");
      spans = List.copyOf(Objects.requireNonNull(spans, "spans"));
      tickTags = List.copyOf(Objects.requireNonNull(tickTags, "tickTags"));
    }
  }

  private final TreeMap<String, List<SourceSpan>> pendingSpans = new TreeMap<>();
  private final TreeMap<String, List<String>> pendingTicks = new TreeMap<>();
  private final TreeMap<String, SymbolEntry> entries = new TreeMap<>();

  /** Records a span observed while canonicalizing the binder with this identity key. */
  public synchronized void recordSpan(String binderKey, SourceSpan span) {
    Objects.requireNonNull(binderKey, "binderKey");
    Objects.requireNonNull(span, "span");
    pendingSpans.computeIfAbsent(binderKey, k -> new ArrayList<>()).add(span);
  }

  /**
   * Records a raw tick tag observed while canonicalizing the binder with
   * this identity key (called for every tick, including bare
   * {@code "source"} ticks that carry no span).
   */
  public synchronized void recordTick(String binderKey, String tick) {
    Objects.requireNonNull(binderKey, "binderKey");
    Objects.requireNonNull(tick, "tick");
    if (!tick.isEmpty()) {
      pendingTicks.computeIfAbsent(binderKey, k -> new ArrayList<>()).add(tick);
    }
  }

  /**
   * Publishes the final entry for a binder once its {@link SccAddress} is
   * known; the lexical id is the binder-scoped {@link
   * Hash256#hash64(String, String, String, Hash256)} over {@code (unit,
   * module, binderKey, H_mstg)}, so two &alpha;-identical top-level
   * definitions in one module hash to distinct ids.
   */
  public synchronized void publish(
      String binderKey, String unit, String module, String occName, SccAddress address) {
    Objects.requireNonNull(binderKey, "binderKey");
    Objects.requireNonNull(address, "address");
    List<SourceSpan> spans =
        List.copyOf(pendingSpans.getOrDefault(binderKey, List.of()));
    List<String> ticks =
        new ArrayList<>(pendingTicks.getOrDefault(binderKey, List.of()));
    Collections.sort(ticks);
    entries.put(
        binderKey,
        new SymbolEntry(
            unit,
            module,
            occName,
            address,
            Hash256.hash64(unit, module, binderKey, address.sccHash()),
            spans,
            ticks));
  }

  /**
   * Merges every entry of {@code other} into this sidecar (incoming entries
   * win on key conflicts). A general in-memory union helper; the store's
   * {@code putModuleSidecar} replaces (never merges) on disk.
   */
  public void mergeFrom(SymbolSidecar other) {
    Objects.requireNonNull(other, "other");
    // Plain loop: no Stream pipeline and no intermediate List copy (see
    // Note [B3 CAS Hash Inline Budget]); merge order and winners unchanged.
    List<String> keys;
    List<SymbolEntry> incoming;
    synchronized (other) {
      keys = new ArrayList<>(other.entries.keySet());
      incoming = new ArrayList<>(keys.size());
      for (String k : keys) {
        incoming.add(other.entries.get(k));
      }
    }
    synchronized (this) {
      for (int i = 0; i < keys.size(); i++) {
        entries.put(keys.get(i), incoming.get(i));
      }
    }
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
   *
   * <p>Accepts both {@code source <file>:<sl>:<sc>:<el>:<ec>[:<label>]} and
   * {@code source <file>:<sl>:<sc>-<el>:<ec>[:<label>]}; the label may itself
   * contain {@code ':'} characters.
   *
   * <p>Index scan: no {@code split} array, no per-segment substrings for the
   * numbers, no label rejoin builder — only the returned file/label strings
   * allocate (See Note [B3 CAS Hash Inline Budget]). Accept/reject and every
   * value are identical to the old split form.
   */
  public static SourceSpan parseSourceTick(String tick) {
    if (tick == null || !tick.startsWith("source")) {
      return null;
    }
    String rest = tick.substring("source".length()).trim();
    if (rest.isEmpty()) {
      return null;
    }
    int c0 = rest.indexOf(':');
    if (c0 < 0) {
      return null;
    }
    int c1 = rest.indexOf(':', c0 + 1);
    if (c1 < 0) {
      return null;
    }
    int c2 = rest.indexOf(':', c1 + 1);
    if (c2 < 0) {
      return null;
    }
    String file = rest.substring(0, c0);
    int dash = rest.indexOf('-', c1 + 1);
    boolean dashForm = dash >= 0 && dash < c2;
    String label = "";
    int sl;
    int sc;
    int el;
    int ec;
    try {
      if (dashForm) {
        // Dash form: <file>:<sl>:<sc>-<el>:<ec>[:<label>]: exactly one
        // '-' with non-empty sides (mirrors split("-", -1).length == 2).
        int dash2 = rest.indexOf('-', dash + 1);
        if (dash == c1 + 1 || dash + 1 == c2 || (dash2 >= 0 && dash2 < c2)) {
          return null;
        }
        sl = parseTickInt(rest, c0 + 1, c1);
        sc = parseTickInt(rest, c1 + 1, dash);
        el = parseTickInt(rest, dash + 1, c2);
        int c3 = rest.indexOf(':', c2 + 1);
        int ecEnd = c3 < 0 ? rest.length() : c3;
        ec = parseTickInt(rest, c2 + 1, ecEnd);
        if (c3 >= 0) {
          label = rest.substring(c3 + 1);
        }
      } else {
        // Colon form: <file>:<sl>:<sc>:<el>:<ec>[:<label>].
        int c3 = rest.indexOf(':', c2 + 1);
        if (c3 < 0) {
          return null;
        }
        sl = parseTickInt(rest, c0 + 1, c1);
        sc = parseTickInt(rest, c1 + 1, c2);
        el = parseTickInt(rest, c2 + 1, c3);
        int c4 = rest.indexOf(':', c3 + 1);
        int ecEnd = c4 < 0 ? rest.length() : c4;
        ec = parseTickInt(rest, c3 + 1, ecEnd);
        if (c4 >= 0) {
          label = rest.substring(c4 + 1);
        }
      }
    } catch (NumberFormatException e) {
      return null;
    }
    if (file.isEmpty() || sl < 0 || sc < 0 || el < 0 || ec < 0) {
      return null;
    }
    return new SourceSpan(file, sl, sc, el, ec, label);
  }

  /**
   * {@link Integer#parseInt(String)} over the char range {@code [from, to)},
   * with identical accept/reject (optional sign, ASCII digits, 32-bit
   * range) and no substring allocation.
   */
  private static int parseTickInt(String s, int from, int to) {
    if (from >= to) {
      throw new NumberFormatException("empty");
    }
    int i = from;
    boolean negative = false;
    char first = s.charAt(i);
    if (first == '-' || first == '+') {
      negative = first == '-';
      i++;
      if (i >= to) {
        throw new NumberFormatException("sign only");
      }
    }
    long acc = 0;
    for (; i < to; i++) {
      // Character.digit, exactly like Integer.parseInt: fullwidth and
      // Arabic-Indic decimal digits carry values too, and exotic inputs
      // must parse identically, not fail closed differently.
      int digit = Character.digit(s.charAt(i), 10);
      if (digit < 0) {
        throw new NumberFormatException("bad digit");
      }
      acc = acc * 10 + digit;
      if (!negative && acc > Integer.MAX_VALUE) {
        throw new NumberFormatException("overflow");
      }
      if (negative && acc > 2147483648L) {
        throw new NumberFormatException("overflow");
      }
    }
    return negative ? (int) -acc : (int) acc;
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
      m.put("ticks", new ArrayList<>(e.tickTags()));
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
      String unit = Json.str(Json.get(m, "unit", "entry"), "unit");
      String modName = Json.str(Json.get(m, "module", "entry"), "module");
      String occ = Json.str(Json.get(m, "name", "entry"), "name");
      SccAddress addr = new SccAddress(hash, proj);
      if (Hash256.hash64(unit, modName, key, hash) != cc) {
        throw new Refused("sidecar cost-center id does not match (unit, module, key, scc)");
      }
      List<String> ticks = new ArrayList<>();
      Object ticksRaw = m.get("ticks");
      if (ticksRaw != null) {
        for (Object to : Json.arr(ticksRaw, "ticks")) {
          if (!(to instanceof String s)) {
            throw new Refused("sidecar tick tag is not a string");
          }
          ticks.add(s);
        }
        Collections.sort(ticks);
      }
      out.entries.put(key, new SymbolEntry(unit, modName, occ, addr, cc, spans, ticks));
    }
    return out;
  }

  /** Entries keyed by binder key (sorted copy). */
  public synchronized Map<String, SymbolEntry> asMap() {
    return Collections.unmodifiableMap(new TreeMap<>(entries));
  }
}
