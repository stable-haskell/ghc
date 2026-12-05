// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;

/**
 * The program-entry metadata model for executable-JAR assembly (Goal 0028
 * packaging queue 1).
 *
 * <p>The entry resource is {@value #ENTRY_PATH} with canonical JSON bytes:
 *
 * <pre>
 * {"declaring_module":"Main","entry":{"entity":"binding","module":":Main","name":"main","ns":"v","unit":"main"},"io":true,"schema":1}
 * </pre>
 *
 * <p>The {@code entry} Ident is the full exact root Ident and the
 * authoritative GHC main identity: entity {@code binding}, unit
 * {@code main}, module {@code :Main}, namespace {@code v}, name
 * {@code main}, and no {@code ord} key. It is never a numbered binding and
 * never user-supplied. {@code declaring_module} is the declaring/owning
 * document module, which differs from {@code Main} under
 * {@code -main-is Other.start}. There is no alias member: the root is
 * itself kind=function, so no target binding exists or is accepted. The
 * top-level allowlist is exactly {@code declaring_module}, {@code entry},
 * {@code io}, {@code schema}; the entry allowlist is exactly
 * {@code entity}, {@code module}, {@code name}, {@code ns}, {@code unit}.
 * Anything else (including {@code ord} or {@code target}) is refused
 * loudly.
 *
 * <p>Reading requires canonical JSON ({@link Json}): sorted keys, no
 * whitespace, no trailing bytes. Writing always produces canonical bytes,
 * so a written resource round-trips byte-exactly.
 */
public record EntryRecord(String unit, String module, String name, String declaringModule, boolean io) {
  /** Resource path of the entry record inside the jar (or a stage dir). */
  public static final String ENTRY_PATH = "META-INF/ghcjvm/entry.json";

  /** The only accepted entry-resource schema version. */
  public static final int SCHEMA = 1;

  /** The pinned entity of the root Ident. */
  public static final String ENTITY = "binding";

  /** The pinned namespace of the root Ident. */
  public static final String NS = "v";

  /** The pinned unit of the authoritative GHC main identity. */
  public static final String MAIN_UNIT = "main";

  /** The pinned module of the authoritative GHC main identity. */
  public static final String MAIN_MODULE = ":Main";

  /** The pinned name of the authoritative GHC main identity. */
  public static final String MAIN_NAME = "main";

  /*
   * Note [B3 bridge admission allocation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The top-level and entry key allowlists are static sets shared by every
   * parse, and the key scans iterate the live key set directly instead of
   * copying it through a stream plus a list. All refusal text is built in
   * the cold helpers below so the hot accept path stays small (C2
   * FreqInlineSize 325 B budget); valid records render byte-identically.
   */
  private static final java.util.Set<String> TOP_KEYS =
      java.util.Set.of("declaring_module", "entry", "io", "schema");
  private static final java.util.Set<String> ENTRY_KEYS =
      java.util.Set.of("entity", "module", "name", "ns", "unit");

  /** Cold refusal builder: keeps message concat off the hot accept path. */
  private static IllegalStateException refuseUnknownTop(String key) {
    return new IllegalStateException("entry.json: unknown top-level key \"" + key
        + "\" (allowed: declaring_module, entry, io, schema)");
  }

  /** Cold refusal builder: keeps message concat off the hot accept path. */
  private static IllegalStateException refuseUnknownEntry(String key) {
    return new IllegalStateException("entry.json: unknown entry key \"" + key
        + "\" (allowed: entity, module, name, ns, unit)");
  }

  /** Cold refusal builder: keeps message concat off the hot accept path. */
  private static IllegalStateException refuseOrd() {
    return new IllegalStateException("entry.json: entry must not carry \"ord\""
        + " (the main identity is the unnumbered root Ident, never a numbered binding)");
  }

  /** Fail-closed construction: only the authoritative main identity is representable. */
  public EntryRecord {
    requireNonEmpty(unit, "entry \"unit\"");
    requireNonEmpty(module, "entry \"module\"");
    requireNonEmpty(name, "entry \"name\"");
    requireNonEmpty(declaringModule, "\"declaring_module\"");
    if (!MAIN_UNIT.equals(unit)) {
      throw new IllegalArgumentException(
          "entry.json: entry \"unit\" must be \"" + MAIN_UNIT + "\" (got \"" + unit + "\")");
    }
    if (!MAIN_MODULE.equals(module)) {
      throw new IllegalArgumentException(
          "entry.json: entry \"module\" must be \"" + MAIN_MODULE + "\" (got \"" + module + "\")");
    }
    if (!MAIN_NAME.equals(name)) {
      throw new IllegalArgumentException(
          "entry.json: entry \"name\" must be \"" + MAIN_NAME + "\" (got \"" + name + "\")");
    }
  }

  private static void requireNonEmpty(String value, String what) {
    if (value == null || value.isEmpty()) {
      throw new IllegalArgumentException("entry.json: " + what + " must be a non-empty string");
    }
  }

  /** The entry record for a program whose main lives in {@code declaringModule}. */
  public static EntryRecord forMain(String declaringModule, boolean io) {
    return new EntryRecord(MAIN_UNIT, MAIN_MODULE, MAIN_NAME, declaringModule, io);
  }

  /** Canonical JSON rendering with sorted keys (see {@link Json}). */
  public String toJson() {
    Map<String, Object> entry = new LinkedHashMap<>();
    entry.put("entity", ENTITY);
    entry.put("module", module);
    entry.put("name", name);
    entry.put("ns", NS);
    entry.put("unit", unit);
    Map<String, Object> top = new LinkedHashMap<>();
    top.put("declaring_module", declaringModule);
    top.put("entry", entry);
    top.put("io", io);
    top.put("schema", SCHEMA);
    return Json.render(top);
  }

  /** Canonical JSON bytes (UTF-8, no trailing newline). */
  public byte[] toJsonBytes() {
    return toJson().getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Write this record as {@value #ENTRY_PATH} under {@code dir}, creating
   * parent directories. The record is already validated by construction.
   */
  public static void write(Path dir, EntryRecord record) throws IOException {
    if (dir == null) {
      throw new IllegalArgumentException("entry.json: target directory is missing");
    }
    if (record == null) {
      throw new IllegalArgumentException("entry.json: entry record is missing");
    }
    Path out = dir.resolve(ENTRY_PATH);
    Path parent = out.getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    Files.write(out, record.toJsonBytes());
  }

  /**
   * Read and validate the entry record from a jar file or a stage directory.
   *
   * @param jarOrDir a directory holding {@value #ENTRY_PATH}, or a jar
   *     containing it
   * @return the validated record
   * @throws IOException if the input, the jar, or the resource is missing or
   *     unreadable
   * @throws IllegalStateException if the resource bytes violate any entry rule
   *     (non-canonical JSON, unknown key, missing key, wrong type, empty
   *     string, or a value other than the pinned main identity)
   */
  public static EntryRecord read(Path jarOrDir) throws IOException {
    if (jarOrDir == null) {
      throw new IOException("entry.json: missing input path");
    }
    if (!Files.exists(jarOrDir)) {
      throw new IOException("entry.json: missing input: " + jarOrDir);
    }
    byte[] bytes;
    if (Files.isDirectory(jarOrDir)) {
      Path file = jarOrDir.resolve(ENTRY_PATH);
      if (!Files.isRegularFile(file)) {
        throw new IOException("entry.json: missing: " + file);
      }
      bytes = Files.readAllBytes(file);
    } else {
      try (ZipFile jar = new ZipFile(jarOrDir.toFile())) {
        ZipEntry found = jar.getEntry(ENTRY_PATH);
        if (found == null) {
          throw new IOException("entry.json: missing from jar: " + jarOrDir);
        }
        bytes = jar.getInputStream(found).readAllBytes();
      }
    }
    return parse(bytes);
  }

  /** Validate resource bytes against every entry rule. */
  static EntryRecord parse(byte[] bytes) {
    Object parsed;
    try {
      parsed = Json.parse(bytes);
    } catch (Json.Refused e) {
      throw new IllegalStateException("entry.json: not canonical JSON: " + e.getMessage());
    }
    if (!(parsed instanceof Map<?, ?> top)) {
      throw new IllegalStateException("entry.json: expected a JSON object at the top level");
    }
    for (Object rawKey : top.keySet()) {
      if (!(rawKey instanceof String key) || !TOP_KEYS.contains(key)) {
        throw refuseUnknownTop(String.valueOf(rawKey));
      }
    }
    int schema = number(top, "schema");
    if (schema != SCHEMA) {
      throw new IllegalStateException(
          "entry.json: \"schema\" must be " + SCHEMA + " (got " + schema + ")");
    }
    boolean io = bool(top, "io");
    String declaringModule = text(top, "\"declaring_module\"");
    Object entryValue = required(top, "entry");
    if (!(entryValue instanceof Map<?, ?> entry)) {
      throw new IllegalStateException("entry.json: \"entry\" must be an object");
    }
    for (Object rawKey : entry.keySet()) {
      if (!(rawKey instanceof String key) || !ENTRY_KEYS.contains(key)) {
        if ("ord".equals(rawKey)) {
          throw refuseOrd();
        }
        throw refuseUnknownEntry(String.valueOf(rawKey));
      }
    }
    String entity = entryText(entry, "entity");
    if (!ENTITY.equals(entity)) {
      throw new IllegalStateException(
          "entry.json: entry \"entity\" must be \"" + ENTITY + "\" (got \"" + entity + "\")");
    }
    String ns = entryText(entry, "ns");
    if (!NS.equals(ns)) {
      throw new IllegalStateException(
          "entry.json: entry \"ns\" must be \"" + NS + "\" (got \"" + ns + "\")");
    }
    String unit = entryText(entry, "unit");
    String entryModule = entryText(entry, "module");
    String name = entryText(entry, "name");
    try {
      return new EntryRecord(unit, entryModule, name, declaringModule, io);
    } catch (IllegalArgumentException e) {
      throw new IllegalStateException(e.getMessage());
    }
  }

  private static Object required(Map<?, ?> map, String key) {
    if (!map.containsKey(key)) {
      throw new IllegalStateException("entry.json: missing required key \"" + key + "\"");
    }
    return map.get(key);
  }

  private static Object entryRequired(Map<?, ?> entry, String key) {
    if (!entry.containsKey(key)) {
      throw new IllegalStateException("entry.json: entry is missing required key \"" + key + "\"");
    }
    return entry.get(key);
  }

  private static int number(Map<?, ?> map, String key) {
    Object value = required(map, key);
    if (value instanceof Integer n) {
      return n;
    }
    throw new IllegalStateException("entry.json: \"" + key + "\" must be a number");
  }

  private static boolean bool(Map<?, ?> map, String key) {
    Object value = required(map, key);
    if (value instanceof Boolean b) {
      return b;
    }
    throw new IllegalStateException("entry.json: \"" + key + "\" must be a boolean");
  }

  private static String text(Map<?, ?> map, String what) {
    String key = what.substring(1, what.length() - 1);
    Object value = required(map, key);
    if (value instanceof String s) {
      if (s.isEmpty()) {
        throw new IllegalStateException("entry.json: " + what + " must be a non-empty string");
      }
      return s;
    }
    throw new IllegalStateException("entry.json: " + what + " must be a string");
  }

  private static String entryText(Map<?, ?> entry, String key) {
    Object value = entryRequired(entry, key);
    if (value instanceof String s) {
      if (s.isEmpty()) {
        throw new IllegalStateException(
            "entry.json: entry \"" + key + "\" must be a non-empty string");
      }
      return s;
    }
    throw new IllegalStateException("entry.json: entry \"" + key + "\" must be a string");
  }
}
