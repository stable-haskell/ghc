// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.AbstractMap;
import java.util.AbstractSet;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.NoSuchElementException;
import java.util.Set;
import java.util.function.BiFunction;
import java.util.function.Function;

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
   * to {@code intern}). The byte lane {@link #shareAsciiSlice} joins the
   * same table with a caller-supplied hash and matches front entries
   * against the raw bytes in place, so neither a hash recomputation nor a
   * substring copy is paid on a front hit. The front open-addressing
   * table is probed for at most {@code SLICE_PROBE_BUDGET} slots:
   * hash-colliding short strings therefore cannot force a scan of the
   * whole table on every miss. Only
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
    // See Note [Manifest frozen row]: Row itself is the immutable map,
    // so freezing allocates only the detached copy and the Row.
    return new Row(Arrays.copyOf(row, used));
  }

  String share(String value) {
    Objects.requireNonNull(value, "ManifestStorage.share: value must not be null");
    if (value.length() > SLICE_MAX) {
      return value;
    }
    return intern(value.hashCode(), value, null, null, 0, value.length());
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
    return intern(hash, null, s, null, start, len);
  }

  /**
   * Canonical instance for the prevalidated plain ASCII slice
   * {@code bytes[start:end]} of length {@code end - start}.
   *
   * <p>Preconditions: {@code bytes} is non-null, {@code 0 <= start <= end
   * <= bytes.length}, every byte in the range is plain ASCII, and
   * {@code hash} is the {@code String.hashCode} of the slice, computed by
   * the caller during its token scan. The slice is neither revalidated nor
   * rehashed here; a front hit matches the stored string against the bytes
   * in place and allocates nothing.
   *
   * @throws NullPointerException if {@code bytes} is null
   * @throws IndexOutOfBoundsException if the range is outside {@code bytes}
   */
  String shareAsciiSlice(byte[] bytes, int start, int end, int hash) {
    Objects.requireNonNull(bytes, "ManifestStorage.shareAsciiSlice: bytes must not be null");
    if (start < 0 || end < start || end > bytes.length) {
      throw new IndexOutOfBoundsException(
          "ManifestStorage.shareAsciiSlice: range [" + start + ", " + end
              + ") outside " + bytes.length + " bytes");
    }
    int len = end - start;
    if (len > SLICE_MAX) {
      return new String(bytes, start, len, StandardCharsets.ISO_8859_1);
    }
    return intern(hash, null, null, bytes, start, len);
  }

  /**
   * The one sharing mechanism (See Note [Manifest plain slices]). Exactly
   * one of {@code value} (a materialized string), {@code slice} (a plain
   * slice of the document at {@code start}, length {@code len}), and
   * {@code ascii} (the raw bytes of that slice) is non-null; a slice is
   * materialized only on a front miss or an overflow consultation.
   */
  private String intern(
      int hash, String value, String slice, byte[] ascii, int start, int len) {
    int mask = slices.length - 1;
    int idx = (hash ^ (hash >>> 16)) & mask;
    for (int probe = 0; probe < SLICE_PROBE_BUDGET; probe++) {
      String prior = slices[idx];
      if (prior == null) {
        if (sliceCount >= SLICE_CAP) {
          return freshString(value, slice, ascii, start, len);
        }
        String fresh = freshString(value, slice, ascii, start, len);
        slices[idx] = fresh;
        sliceCount++;
        return fresh;
      }
      if (matches(prior, value, slice, ascii, start, len)) {
        return prior;
      }
      idx = (idx + 1) & mask;
    }
    String fresh = freshString(value, slice, ascii, start, len);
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

  private static String freshString(
      String value, String slice, byte[] ascii, int start, int len) {
    if (value != null) {
      return value;
    }
    if (slice != null) {
      return slice.substring(start, start + len);
    }
    return new String(ascii, start, len, StandardCharsets.ISO_8859_1);
  }

  private static boolean matches(
      String prior, String value, String slice, byte[] ascii, int start, int len) {
    if (value != null) {
      return prior.equals(value);
    }
    if (slice != null) {
      return prior.length() == len && prior.regionMatches(0, slice, start, len);
    }
    if (prior.length() != len) {
      return false;
    }
    for (int i = 0; i < len; i++) {
      if (prior.charAt(i) != (ascii[start + i] & 0xff)) {
        return false;
      }
    }
    return true;
  }

  Map<String, Object> freeze(Map<String, Object> fields) {
    Objects.requireNonNull(fields, "ManifestStorage.freeze: fields must not be null");
    if (fields.isEmpty()) {
      return Map.of();
    }
    // Copy on the wide path too: wrapping the caller's map would let
    // later caller mutations leak into the supposedly frozen row.
    return fields.size() <= ROW_FIELDS ? new Row(fields)
        : Collections.unmodifiableMap(new LinkedHashMap<>(fields));
  }

  /**
   * Note [Manifest frozen row]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A {@code Row} is itself the immutable map it freezes into: every
   * mutator (including the Map default methods, unconditionally, as the
   * an unmodifiable-map wrapper does) throws
   * {@link UnsupportedOperationException}, entries are
   * {@link AbstractMap.SimpleImmutableEntry}s, and the key/value/entry
   * views are unmodifiable. That preserves the unmodifiable-map
   * behaviour -- present-null values included -- without allocating a
   * wrapper map per frozen row on the manifest hot path.
   */
  private static UnsupportedOperationException frozenRow() {
    return new UnsupportedOperationException("manifest row is immutable");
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
      // input) must still answer true per the Map contract.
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

    // See Note [Manifest frozen row]: every mutator throws, including
    // for absent keys and empty arguments, matching the unmodifiable-map
    // contract rather than AbstractMap/Map defaults.
    @Override
    public Object put(String key, Object value) {
      throw frozenRow();
    }

    @Override
    public void putAll(Map<? extends String, ? extends Object> m) {
      throw frozenRow();
    }

    @Override
    public Object remove(Object key) {
      throw frozenRow();
    }

    @Override
    public boolean remove(Object key, Object value) {
      throw frozenRow();
    }

    @Override
    public void clear() {
      throw frozenRow();
    }

    @Override
    public Object putIfAbsent(String key, Object value) {
      throw frozenRow();
    }

    @Override
    public boolean replace(String key, Object oldValue, Object newValue) {
      throw frozenRow();
    }

    @Override
    public Object replace(String key, Object value) {
      throw frozenRow();
    }

    @Override
    public void replaceAll(
        BiFunction<? super String, ? super Object, ? extends Object> function) {
      throw frozenRow();
    }

    @Override
    public Object computeIfAbsent(
        String key, Function<? super String, ? extends Object> mappingFunction) {
      throw frozenRow();
    }

    @Override
    public Object computeIfPresent(
        String key,
        BiFunction<? super String, ? super Object, ? extends Object> remappingFunction) {
      throw frozenRow();
    }

    @Override
    public Object compute(
        String key,
        BiFunction<? super String, ? super Object, ? extends Object> remappingFunction) {
      throw frozenRow();
    }

    @Override
    public Object merge(
        String key,
        Object value,
        BiFunction<? super Object, ? super Object, ? extends Object> remappingFunction) {
      throw frozenRow();
    }

    @Override
    public Set<String> keySet() {
      return Collections.unmodifiableSet(super.keySet());
    }

    @Override
    public Collection<Object> values() {
      return Collections.unmodifiableCollection(super.values());
    }

    @Override
    public Set<Entry<String, Object>> entrySet() {
      // See Note [Manifest frozen row]: unmodifiableSet around the bare
      // view supplies every mutator refusal (add/remove/clear family,
      // removeIf even when nothing matches, and iterator.remove), so
      // the view itself needs no mutator overrides.
      return Collections.unmodifiableSet(
          new AbstractSet<>() {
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
                  // SimpleImmutableEntry: setValue throws, and a null
                  // value is tolerated so iteration/equals/toString
                  // never NPE off-canonical.
                  var entry =
                      new AbstractMap.SimpleImmutableEntry<>(
                          (String) pairs[i], pairs[i + 1]);
                  i += 2;
                  return entry;
                }
              };
            }
          });
    }
  }
}
