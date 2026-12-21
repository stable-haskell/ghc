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
  /**
   * Note [Manifest plain slices]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A plain string is a slice of the decoded document. {@link #shareSlice}
   * hashes and matches that slice in place, so a repeated value costs no
   * substring copy; the one hash serves lookup and insertion. Escaped
   * strings enter the same mechanism through {@link #share} (both delegate
   * to {@code intern}). The front open-addressing table is probed for at
   * most {@code SLICE_PROBE_BUDGET} slots: hash-colliding short strings
   * therefore cannot force a scan of the whole table on every miss. Only
   * after that budget is exhausted does lookup consult a lazily created
   * {@link HashMap} overflow, with its usual collision behaviour; a miss
   * there is inserted into the overflow. There are no deletions or
   * replacements, so every front entry stays reachable within the budget
   * and every overflow entry's budget window, full at insertion, stays
   * full — an empty slot within the budget proves a front miss, and a
   * full window is exactly when the overflow must be consulted. The first
   * 8192 distinct strings of at most 128 chars are canonical across front
   * and overflow together, and hits canonicalize even at the cap; a miss
   * at the cap, and every too-long string, is returned unshared and
   * uninserted. The front table is sized from the known input length (see
   * {@code ManifestStorage(int)}), so a tiny manifest does not pay for the
   * maximum table.
   */
  private static final int SLICE_MAX = 128;
  private static final int SLICE_CAP = 8192;
  private static final int SLICE_PROBE_BUDGET = 6;
  private static final int SLICE_MIN_SLOTS = 64;
  private static final int SLICE_MAX_SLOTS = 2 * SLICE_CAP;
  private final String[] slices;
  private Map<String, String> overflow;
  private int sliceCount;

  ManifestStorage() {
    this(SLICE_MAX_SLOTS * 2);
  }

  /**
   * Size the front table at roughly one slot per two input bytes, rounded
   * up to a power of two and clamped to [{@code SLICE_MIN_SLOTS},
   * {@code SLICE_MAX_SLOTS}]; entries beyond the probe budget spill to the
   * overflow map, so a small front table stays correct at any input size.
   */
  ManifestStorage(int inputLength) {
    int slots = SLICE_MIN_SLOTS;
    while (slots < SLICE_MAX_SLOTS && slots * 2 <= inputLength) {
      slots <<= 1;
    }
    slices = new String[slots];
  }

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
    if (value.length() > SLICE_MAX) {
      return value;
    }
    return intern(value.hashCode(), value, null, 0, value.length());
  }

  /** Canonical instance for the plain slice {@code s[start:end]}, or a fresh copy on a miss. */
  String shareSlice(String s, int start, int end) {
    int len = end - start;
    if (len > SLICE_MAX) {
      return s.substring(start, end);
    }
    int hash = 0;
    for (int i = start; i < end; i++) {
      hash = 31 * hash + s.charAt(i);
    }
    return intern(hash, null, s, start, len);
  }

  /**
   * The one sharing mechanism (See Note [Manifest plain slices]). Exactly
   * one of {@code value} (a materialized string) and {@code slice} (a plain
   * slice of the document at {@code start}, length {@code len}) is non-null;
   * a slice is materialized only on a front miss or an overflow consultation.
   */
  private String intern(int hash, String value, String slice, int start, int len) {
    int mask = slices.length - 1;
    int idx = (hash ^ (hash >>> 16)) & mask;
    for (int probe = 0; probe < SLICE_PROBE_BUDGET; probe++) {
      String prior = slices[idx];
      if (prior == null) {
        if (sliceCount >= SLICE_CAP) {
          return value != null ? value : slice.substring(start, start + len);
        }
        String fresh = value != null ? value : slice.substring(start, start + len);
        slices[idx] = fresh;
        sliceCount++;
        return fresh;
      }
      if (value != null ? prior.equals(value)
          : prior.length() == len && prior.regionMatches(0, slice, start, len)) {
        return prior;
      }
      idx = (idx + 1) & mask;
    }
    String fresh = value != null ? value : slice.substring(start, start + len);
    if (overflow != null) {
      String prior = overflow.get(fresh);
      if (prior != null) {
        return prior;
      }
      if (sliceCount >= SLICE_CAP) {
        return fresh;
      }
    } else if (sliceCount >= SLICE_CAP) {
      return fresh;
    }
    if (overflow == null) {
      overflow = new HashMap<>();
    }
    overflow.put(fresh, fresh);
    sliceCount++;
    return fresh;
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
