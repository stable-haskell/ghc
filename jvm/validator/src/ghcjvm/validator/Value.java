// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * The JSON value model of a canonical JSTG document.
 *
 * <p>Values map exactly as in {@code jstg2/canonical.py}: object to
 * {@link Obj}, array to {@link Arr}, string to {@link Str}, number to
 * {@link Num} (a non-negative {@code int} below 2<sup>31</sup>), and
 * {@code true}/{@code false} to {@link Bool}. There is no null: canonical
 * input never carries one.
 *
 * <p>This model is independent of the compiler reader
 * ({@code ghcjvm.compiler}) and of {@code ghcjvm.rts.Json}: it shares no
 * code with either.
 */
public sealed interface Value permits Value.Obj, Value.Arr, Value.Str, Value.Num, Value.Bool {

  /** A JSON object. Field order is the document order. */
  record Obj(LinkedHashMap<String, Value> fields) implements Value {
    public Obj {
      fields = new LinkedHashMap<>(fields);
    }
  }

  /** A JSON array. */
  record Arr(List<Value> items) implements Value {
    public Arr {
      items = List.copyOf(items);
    }
  }

  /** A JSON string. */
  record Str(String text) implements Value {}

  /** A JSON number: always {@code 0 <= n < 2^31}. */
  record Num(int number) implements Value {}

  /** A JSON boolean. */
  record Bool(boolean flag) implements Value {}

  /** The field value, or {@code null} when absent or the node is no object. */
  static Value field(Value node, String key) {
    if (node instanceof Obj o) {
      return o.fields().get(key);
    }
    return null;
  }

  /** The field text, or {@code null} when absent or no string. */
  static String text(Value node, String key) {
    Value v = field(node, key);
    return v instanceof Str s ? s.text() : null;
  }

  /** Whether the node is an object carrying {@code key}. */
  static boolean has(Value node, String key) {
    return node instanceof Obj o && o.fields().containsKey(key);
  }

  /** The array items, or an empty list when absent or no array. */
  static List<Value> items(Value node, String key) {
    Value v = field(node, key);
    if (v instanceof Arr a) {
      return a.items();
    }
    return List.of();
  }

  /** All bindings-style entries of a document section. */
  static List<Value> arrayOf(Value node) {
    if (node instanceof Arr a) {
      return a.items();
    }
    return List.of();
  }

  /** Deep equality used by {@code uniqueItems}. Records already compare structurally. */
  static boolean deepEquals(Value a, Value b) {
    return a.equals(b);
  }

  /** A mutable object builder used only while parsing. */
  static LinkedHashMap<String, Value> newFields() {
    return new LinkedHashMap<>();
  }

  /** A mutable array builder used only while parsing. */
  static ArrayList<Value> newItems() {
    return new ArrayList<>();
  }

  /** Read-only view of the entries for error messages. */
  static List<Map.Entry<String, Value>> entries(Value node) {
    if (node instanceof Obj o) {
      return List.copyOf(o.fields().entrySet());
    }
    return List.of();
  }
}
