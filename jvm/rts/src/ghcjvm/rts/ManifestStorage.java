// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.AbstractMap;
import java.util.AbstractSet;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.NoSuchElementException;
import java.util.Set;

/**
 * Note [Resident manifests]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~
 * The linker keeps the manifest graph and its exact wire bytes alive together.
 * On the production boot closure even a small IO program exhausted 256 MiB
 * during linking, with more than a million linked hash entries still live.
 * Freeze already validated small records in wire order. Retain ordinary hash
 * lookup for arbitrarily wide input. The string table is bounded and dies
 * with one parser, so linking another archive cannot retain the previous one.
 */
final class ManifestStorage {
  private final Map<String, String> strings = new HashMap<>();

  /**
   * Note [Manifest row scratch]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The parser checks canonical key order and rejects duplicates before
   * storing a member. For the first sixteen fields a hash table would
   * provide no extra validation. Nested objects can interrupt a partially
   * built row while parsing a value, so each active depth owns one buffer.
   * Siblings reuse it only after freezeRow copies the occupied prefix or
   * the parser has promoted the row to a private map. References in the
   * scratch already belong to the retained graph and die with the parser.
   */
  private static final int ROW_FIELDS = 16;
  private final Object[][] rows = new Object[Json.MAX_MANIFEST_DEPTH][];

  Object[] rowAt(int depth) {
    int index = depth - 1;
    if (rows[index] == null) {
      rows[index] = new Object[2 * ROW_FIELDS];
    }
    return rows[index];
  }

  Map<String, Object> freezeRow(Object[] row, int used) {
    return Collections.unmodifiableMap(new Row(Arrays.copyOf(row, used)));
  }

  String share(String value) {
    Objects.requireNonNull(value, "ManifestStorage.share: value must not be null");
    if (value.length() > 128) {
      return value;
    }
    if (strings.size() >= 8192) {
      return strings.getOrDefault(value, value);
    }
    String prior = strings.putIfAbsent(value, value);
    return prior == null ? value : prior;
  }

  Map<String, Object> freeze(Map<String, Object> fields) {
    Objects.requireNonNull(fields, "ManifestStorage.freeze: fields must not be null");
    if (fields.isEmpty()) {
      return Map.of();
    }
    // W304: copy on the wide path too — wrapping the caller's map would
    // let later caller mutations leak into the supposedly frozen row.
    return Collections.unmodifiableMap(
        fields.size() <= ROW_FIELDS ? new Row(fields) : new LinkedHashMap<>(fields));
  }

  private static final class Row extends AbstractMap<String, Object> {
    private final Object[] pairs;

    Row(Object[] detached) {
      pairs = detached;
    }

    Row(Map<String, Object> fields) {
      pairs = new Object[2 * fields.size()];
      int i = 0;
      for (var field : fields.entrySet()) {
        pairs[i++] = field.getKey();
        pairs[i++] = field.getValue();
      }
    }

    @Override
    public Object get(Object key) {
      for (int i = 0; i < pairs.length; i += 2) {
        if (pairs[i].equals(key)) {
          return pairs[i + 1];
        }
      }
      return null;
    }

    @Override
    public boolean containsKey(Object key) {
      // Presence, not get()!=null: a present null value (off-canonical
      // input) must still answer true per the Map contract (W304).
      for (int i = 0; i < pairs.length; i += 2) {
        if (pairs[i].equals(key)) {
          return true;
        }
      }
      return false;
    }

    @Override
    public int size() {
      return pairs.length / 2;
    }

    @Override
    public Set<Entry<String, Object>> entrySet() {
      return new AbstractSet<>() {
        @Override
        public int size() {
          return Row.this.size();
        }

        @Override
        public Iterator<Entry<String, Object>> iterator() {
          return new Iterator<>() {
            private int i;

            @Override
            public boolean hasNext() {
              return i < pairs.length;
            }

            @Override
            public Entry<String, Object> next() {
              if (!hasNext()) {
                throw new NoSuchElementException();
              }
              // SimpleEntry (not Map.entry): tolerates a null value so
              // iteration/equals/toString never NPE off-canonical (W304).
              var entry = new AbstractMap.SimpleEntry<>((String) pairs[i], pairs[i + 1]);
              i += 2;
              return entry;
            }
          };
        }
      };
    }
  }
}
