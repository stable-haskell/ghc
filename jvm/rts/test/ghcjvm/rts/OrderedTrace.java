// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Same-package ordered recorder for layer-2 traces (design-r2 §5.2).
 * Events are comparable to the protected Python model after governor ordered
 * refinement lands. Not an exploration digest claim (W1.1-explore deferred).
 */
public final class OrderedTrace {
  public record Event(String label, Integer fiber, Map<String, Object> fields) {}

  private final List<Event> events = new ArrayList<>();

  public void emit(String label, Integer fiber, Map<String, Object> fields) {
    Map<String, Object> copy = new LinkedHashMap<>();
    if (fields != null) {
      copy.putAll(fields);
    }
    events.add(new Event(label, fiber, Collections.unmodifiableMap(copy)));
  }

  public void emit(String label, int fiber) {
    emit(label, Integer.valueOf(fiber), null);
  }

  public void emit(String label) {
    emit(label, null, null);
  }

  public List<Event> events() {
    return Collections.unmodifiableList(events);
  }

  public void clear() {
    events.clear();
  }

  /** Count events with the given label. */
  public int count(String label) {
    int n = 0;
    for (Event e : events) {
      if (label.equals(e.label())) {
        n++;
      }
    }
    return n;
  }

  public String toJson() {
    StringBuilder sb = new StringBuilder();
    sb.append('[');
    for (int i = 0; i < events.size(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      Event e = events.get(i);
      sb.append("{\"label\":\"").append(esc(e.label())).append('"');
      if (e.fiber() != null) {
        sb.append(",\"fiber\":").append(e.fiber());
      }
      if (!e.fields().isEmpty()) {
        sb.append(",\"fields\":{");
        boolean first = true;
        for (Map.Entry<String, Object> en : e.fields().entrySet()) {
          if (!first) {
            sb.append(',');
          }
          first = false;
          sb.append('"').append(esc(en.getKey())).append("\":");
          Object v = en.getValue();
          if (v instanceof Number || v instanceof Boolean) {
            sb.append(v);
          } else {
            sb.append('"').append(esc(String.valueOf(v))).append('"');
          }
        }
        sb.append('}');
      }
      sb.append('}');
    }
    sb.append(']');
    return sb.toString();
  }

  /** SHA-256 of normalized ordered labels (+ fiber); evidence only, not gated. */
  public String digest() {
    StringBuilder norm = new StringBuilder();
    for (Event e : events) {
      norm.append(e.label()).append('|');
      if (e.fiber() != null) {
        norm.append(e.fiber());
      }
      norm.append('\n');
    }
    try {
      MessageDigest md = MessageDigest.getInstance("SHA-256");
      byte[] dig = md.digest(norm.toString().getBytes(StandardCharsets.UTF_8));
      return HexFormat.of().formatHex(dig);
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException(e);
    }
  }

  private static String esc(String s) {
    return s.replace("\\", "\\\\").replace("\"", "\\\"");
  }

  static Map<String, Object> fields(Object... kv) {
    LinkedHashMap<String, Object> m = new LinkedHashMap<>();
    for (int i = 0; i < kv.length; i += 2) {
      m.put(String.valueOf(kv[i]), kv[i + 1]);
    }
    return m;
  }
}
