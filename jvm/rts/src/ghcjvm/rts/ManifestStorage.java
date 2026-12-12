// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.AbstractMap;
import java.util.AbstractSet;
import java.util.Collections;
import java.util.HashMap;
import java.util.Iterator;
import java.util.Map;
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

  String share(String value) {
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
    if (fields.isEmpty()) {
      return Map.of();
    }
    return Collections.unmodifiableMap(fields.size() <= 16 ? new Row(fields) : fields);
  }

  private static final class Row extends AbstractMap<String, Object> {
    private final Object[] pairs;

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
      // Canonical JSTG JSON has no null value.
      return get(key) != null;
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
              var entry = Map.entry((String) pairs[i], pairs[i + 1]);
              i += 2;
              return entry;
            }
          };
        }
      };
    }
  }
}
