// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.DataInputStream;
import java.io.DataOutputStream;
import java.io.EOFException;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 35C build-time pre-linked boot wiring (cold-e2e plateau breaker).
 *
 * <p>A wired image ({@code META-INF/ghcjvm/wired-image.bin}) is emitted after
 * a successful link from the linker's own verified state (Tarjan SCC order,
 * per-module SHA-256 digests of the exact class and link-manifest bytes, and
 * pre-resolved integer import-wiring indices). On later cold starts the
 * linker reads it back and:
 *
 * <ul>
 *   <li>refuses a structurally corrupt image (bad magic, version, count, or
 *   trailing bytes) with {@link Linker.Refused} — never a silent fallback;
 *   </li>
 *   <li>verifies every reached module's class and manifest bytes against the
 *   recorded digests BEFORE {@link Loader#check} / {@link Loader#defineClass}
 *   runs, so tampered bytes refuse even when they would still verify;</li>
 *   <li>resolves import targets through the pre-resolved integer indices and
 *   cross-checks them against the manifest bindings (any divergence refuses);
 *   </li>
 *   <li>allows {@link Linker} to reuse pre-verified boot classes already
 *   defined by the application loader (shared Leyden {@code -XX:AOTCache}
 *   launches) instead of {@code defineClass}-ing ~200 boot modules from
 *   {@code byte[]} on every fork, while still running {@link Loader#check}
 *   on the exact parent bytes and keeping per-link {@link Code} instance
 *   isolation.</li>
 * </ul>
 *
 * <p>Absent image: legacy link path, byte-identical behavior. Present but
 * corrupt, version-skewed, or digest-mismatching: loud refusal, never a
 * silent downgrade that could mask tampering.
 */
public final class WiredImage {
  private WiredImage() {}

  /** Jar entry carrying the pre-linked boot wiring. */
  static final String ENTRY = "META-INF/ghcjvm/wired-image.bin";

  /**
   * Wave 35D build-time pre-link emitter (packaging): {@code java -cp
   * &lt;rts.jar&gt; ghcjvm.rts.WiredImage &lt;program.jar&gt;
   * &lt;out.bin&gt;}. Reads the recorded {@code
   * META-INF/ghcjvm/entry.json} root from the program jar, links it with
   * the FFI-superset polarity (so the emitted table covers every module
   * a native-profile runtime can reach), and writes the deterministic
   * wired image for the packager to store at {@link #ENTRY}. Nothing is
   * run; diagnostics go to stderr. Exits 0 on success, 2 on usage, 3 on
   * link refusal, 5 on load failure (the {@link Abi} launcher contract).
   */
  public static void main(String[] argv) {
    System.exit(emitMain(argv));
  }

  /** Package-visible emitter entry (test seam: returns the status). */
  static int emitMain(String[] argv) {
    if (argv == null || argv.length != 2 || argv[0] == null || argv[0].isEmpty()
        || argv[1] == null || argv[1].isEmpty()) {
      System.err.println("ghc-jvm: usage: WiredImage <program.jar> <out.bin>");
      return Abi.EXIT_USAGE;
    }
    return emit(argv[0], argv[1]);
  }

  /**
   * Emit the wired image for {@code jarPath}'s recorded root into {@code
   * outPath}. The FFI-superset polarity ({@code ghcjvm.allowUserFfi})
   * is forced on so the table covers the native-profile runtime's
   * foreign-export and exception-CAF roots; pure-profile runtimes reach
   * a subset and never miss.
   */
  static int emit(String jarPath, String outPath) {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try (Main.LazyJar lazy = Main.LazyJar.scan(jarPath)) {
      byte[] raw;
      try {
        raw = lazy.fetch(JarMain.ENTRY_RESOURCE);
      } catch (IOException e) {
        System.err.println("ghc-jvm: link refused: jar has no " + JarMain.ENTRY_RESOURCE);
        return Abi.EXIT_LINK;
      }
      // Reader tolerance mirrors JarMain: trailing ASCII whitespace is
      // stripped before the strict content validation below.
      int end = raw.length;
      while (end > 0
          && (raw[end - 1] == ' ' || raw[end - 1] == '\t'
              || raw[end - 1] == '\n' || raw[end - 1] == '\r')) {
        end--;
      }
      Map<String, Object> record;
      try {
        record = Json.obj(Json.parse(Arrays.copyOf(raw, end)), "entry.json");
      } catch (Json.Refused e) {
        System.err.println("ghc-jvm: link refused: entry.json: " + e.getMessage());
        return Abi.EXIT_LINK;
      }
      String refusal = JarMain.checkEntryRecord(record);
      if (refusal != null) {
        System.err.println("ghc-jvm: link refused: entry.json: " + refusal);
        return Abi.EXIT_LINK;
      }
      String declaringModule = (String) record.get("declaring_module");
      @SuppressWarnings("unchecked")
      Map<String, Object> rootId = (Map<String, Object>) record.get("entry");
      Linker linker;
      try {
        linker = new Linker(lazy);
      } catch (Linker.Refused e) {
        System.err.println("ghc-jvm: link refused: " + e.getMessage());
        return Abi.EXIT_LINK;
      } catch (Json.Refused e) {
        System.err.println("ghc-jvm: load failed: " + e.getMessage());
        return Abi.EXIT_LOAD;
      }
      try {
        linker.linkRoot(rootId, declaringModule, 1, List.of(), List.of("lifted"));
      } catch (Linker.Refused e) {
        System.err.println("ghc-jvm: link refused: " + e.getMessage());
        return Abi.EXIT_LINK;
      } catch (Loader.Rejected | Json.Refused e) {
        System.err.println("ghc-jvm: load failed: " + e.getMessage());
        return Abi.EXIT_LOAD;
      } catch (LinkageError e) {
        System.err.println("ghc-jvm: load failed: " + e);
        return Abi.EXIT_LOAD;
      } catch (StackOverflowError e) {
        System.err.println("ghc-jvm: load failed: host StackOverflowError while linking");
        return Abi.EXIT_LOAD;
      } catch (RuntimeException e) {
        System.err.println("ghc-jvm: load failed: " + e);
        return Abi.EXIT_LOAD;
      }
      byte[] image;
      try {
        image = linker.emitWiredImage();
      } catch (Linker.Refused e) {
        System.err.println("ghc-jvm: link refused: " + e.getMessage());
        return Abi.EXIT_LINK;
      }
      try {
        Files.write(Path.of(outPath), image);
      } catch (IOException | RuntimeException e) {
        System.err.println("ghc-jvm: load failed: cannot write " + outPath + ": " + e.getMessage());
        return Abi.EXIT_LOAD;
      }
      return Abi.EXIT_OK;
    } catch (IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return Abi.EXIT_LOAD;
    }
  }

  /** Wire magic: {@code GHCJWIMG}. */
  private static final long MAGIC = 0x4748434A57494D47L;

  /** Only image version this runtime reads. */
  private static final int VERSION = 1;

  /** One pre-linked module row. */
  public static final class Row {
    /** Manifest module name (also the module-table key). */
    public final String module;
    /** Internal class name ({@code hs/unit/Mod}). */
    public final String className;
    /** SHA-256 of the exact class bytes the link verified. */
    public final byte[] classSha;
    /** SHA-256 of the exact {@code .link.json} bytes the link parsed. */
    public final byte[] linkJsonSha;
    /**
     * Per-import-slot target module-table indices ({@code -1} for a null
     * intra-SCC-blind slot), in manifest import order.
     */
    public final int[] importTargets;
    /** Per-import-slot labels, in manifest import order. */
    public final int[] importLabels;
    /** Companion suffixes ({@code "$Con_w4r4"}) with their SHA-256 digests. */
    public final List<String> companionSuffixes;
    /** Companion digests parallel to {@link #companionSuffixes}. */
    public final List<byte[]> companionShas;

    Row(String module, String className, byte[] classSha, byte[] linkJsonSha,
        int[] importTargets, int[] importLabels,
        List<String> companionSuffixes, List<byte[]> companionShas) {
      this.module = module;
      this.className = className;
      this.classSha = classSha;
      this.linkJsonSha = linkJsonSha;
      this.importTargets = importTargets;
      this.importLabels = importLabels;
      this.companionSuffixes = List.copyOf(companionSuffixes);
      this.companionShas = List.copyOf(companionShas);
    }
  }

  /** Parsed image: module table (sorted, deterministic) plus rows. */
  public static final class Image {
    private final List<String> modules;
    private final Map<String, Row> rows;

    Image(List<String> modules, Map<String, Row> rows) {
      this.modules = List.copyOf(modules);
      this.rows = Map.copyOf(rows);
    }

    /** Sorted module table. */
    public List<String> modules() {
      return modules;
    }

    /** Row for {@code module}, or null when the module is not wired. */
    public Row row(String module) {
      return rows.get(module);
    }

    /** Module-table index of {@code module}, or -1 when absent. */
    public int indexOf(String module) {
      return modules.indexOf(module);
    }

    /** Module-table entry at {@code index} (bounds-checked, never null). */
    public String moduleAt(int index) throws Linker.Refused {
      if (index < 0 || index >= modules.size()) {
        throw new Linker.Refused("wired-image: module index out of range: " + index);
      }
      return modules.get(index);
    }
  }

  /**
   * Render an image. {@code rows} must be in sorted module order with
   * import targets already resolved to module-table indices. Deterministic:
   * the same link state renders byte-identical output.
   */
  static byte[] render(List<Row> rows) throws IOException {
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    try (DataOutputStream out = new DataOutputStream(buf)) {
      out.writeLong(MAGIC);
      out.writeShort(VERSION);
      out.writeInt(rows.size());
      for (Row r : rows) {
        out.writeUTF(r.module);
        out.writeUTF(r.className);
        if (r.classSha.length != 32 || r.linkJsonSha.length != 32) {
          throw new IOException("wired-image: digest must be 32 bytes");
        }
        out.write(r.classSha);
        out.write(r.linkJsonSha);
        if (r.importTargets.length != r.importLabels.length) {
          throw new IOException("wired-image: import targets/labels length mismatch");
        }
        out.writeInt(r.importTargets.length);
        for (int i = 0; i < r.importTargets.length; i++) {
          out.writeInt(r.importTargets[i]);
          out.writeInt(r.importLabels[i]);
        }
        out.writeInt(r.companionSuffixes.size());
        for (int i = 0; i < r.companionSuffixes.size(); i++) {
          out.writeUTF(r.companionSuffixes.get(i));
          byte[] sha = r.companionShas.get(i);
          if (sha.length != 32) {
            throw new IOException("wired-image: companion digest must be 32 bytes");
          }
          out.write(sha);
        }
      }
      out.flush();
    }
    return buf.toByteArray();
  }

  /**
   * Parse and structurally validate an image. Any corruption (bad magic,
   * version, count, truncation, trailing bytes, duplicate module, bad index)
   * is a {@link Linker.Refused}, never a silent legacy fallback.
   */
  static Image parse(byte[] bytes) throws Linker.Refused {
    if (bytes == null) {
      throw new Linker.Refused("wired-image: missing bytes");
    }
    try (DataInputStream in = new DataInputStream(new ByteArrayInputStream(bytes))) {
      long magic = in.readLong();
      if (magic != MAGIC) {
        throw new Linker.Refused("wired-image: bad magic");
      }
      int version = in.readUnsignedShort();
      if (version != VERSION) {
        throw new Linker.Refused("wired-image: unsupported version " + version);
      }
      int count = in.readInt();
      if (count < 0 || count > 100_000) {
        throw new Linker.Refused("wired-image: bad module count " + count);
      }
      List<String> modules = new ArrayList<>(count);
      Map<String, Row> rows = new LinkedHashMap<>();
      for (int i = 0; i < count; i++) {
        String module = in.readUTF();
        String className = in.readUTF();
        if (module.isEmpty() || className.isEmpty()) {
          throw new Linker.Refused("wired-image: empty module or class name");
        }
        if (rows.containsKey(module)) {
          throw new Linker.Refused("wired-image: duplicate module " + module);
        }
        byte[] classSha = new byte[32];
        in.readFully(classSha);
        byte[] linkJsonSha = new byte[32];
        in.readFully(linkJsonSha);
        int imports = in.readInt();
        if (imports < 0 || imports > 100_000) {
          throw new Linker.Refused("wired-image: bad import count for " + module);
        }
        int[] targets = new int[imports];
        int[] labels = new int[imports];
        for (int j = 0; j < imports; j++) {
          targets[j] = in.readInt();
          labels[j] = in.readInt();
          if (targets[j] < -1 || targets[j] >= count) {
            throw new Linker.Refused("wired-image: import index out of range for " + module);
          }
        }
        int companions = in.readInt();
        if (companions < 0 || companions > 10_000) {
          throw new Linker.Refused("wired-image: bad companion count for " + module);
        }
        List<String> suffixes = new ArrayList<>(companions);
        List<byte[]> shas = new ArrayList<>(companions);
        for (int j = 0; j < companions; j++) {
          String suffix = in.readUTF();
          if (!suffix.startsWith("$")) {
            throw new Linker.Refused("wired-image: bad companion suffix for " + module);
          }
          byte[] sha = new byte[32];
          in.readFully(sha);
          suffixes.add(suffix);
          shas.add(sha);
        }
        modules.add(module);
        rows.put(module, new Row(module, className, classSha, linkJsonSha,
            targets, labels, suffixes, shas));
      }
      if (in.read() != -1) {
        throw new Linker.Refused("wired-image: trailing bytes");
      }
      for (Row r : rows.values()) {
        for (int t : r.importTargets) {
          if (t >= modules.size()) {
            throw new Linker.Refused("wired-image: import index out of range for " + r.module);
          }
        }
      }
      modules.sort(null);
      return new Image(modules, rows);
    } catch (EOFException e) {
      throw new Linker.Refused("wired-image: truncated: " + e.getMessage());
    } catch (IOException e) {
      throw new Linker.Refused("wired-image: unreadable: " + e.getMessage());
    }
  }

  /** SHA-256 hex of {@code bytes} (same encoding as the native-asset pins). */
  static String sha256Hex(byte[] bytes) {
    return NativeAssets.sha256Hex(bytes);
  }

  /** Raw SHA-256 of {@code bytes}. */
  static byte[] sha256(byte[] bytes) {
    try {
      return java.security.MessageDigest.getInstance("SHA-256").digest(bytes);
    } catch (java.security.NoSuchAlgorithmException e) {
      throw new IllegalStateException("SHA-256 unavailable", e);
    }
  }

  /** Shared Leyden JAR entry carrying sorted {@code hs/**.class} SHA-256 digests. */
  static final String BOOT_DIGESTS_ENTRY = "META-INF/ghcjvm/boot-digests.bin";

  /** Magic + v1 header for {@link #BOOT_DIGESTS_ENTRY}: {@code "GJBD\0\0\0\1"}. */
  private static final long BOOT_DIGESTS_MAGIC = 0x474A4244_00000001L;

  private static volatile Map<String, byte[]> cachedSharedBootDigests;

  /**
   * Read {@link #BOOT_DIGESTS_ENTRY} from {@code anchor}'s own code-source JAR
   * (never through arbitrary parent-classpath shadowing). Returns an empty map
   * when {@code anchor} lives in a directory or its JAR has no boot-digests
   * table; throws {@link IOException} on a corrupt table.
   */
  static Map<String, byte[]> readBootDigestsFromSameCodeSource(Class<?> anchor) throws IOException {
    java.security.CodeSource cs = anchor.getProtectionDomain().getCodeSource();
    if (cs == null || cs.getLocation() == null) {
      return Map.of();
    }
    Path root;
    try {
      root = Path.of(cs.getLocation().toURI());
    } catch (java.net.URISyntaxException | RuntimeException e) {
      return Map.of();
    }
    if (!Files.isRegularFile(root)) {
      return Map.of();
    }
    byte[] raw;
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(root.toFile())) {
      java.util.jar.JarEntry entry = jf.getJarEntry(BOOT_DIGESTS_ENTRY);
      if (entry == null) {
        return Map.of();
      }
      try (java.io.InputStream in = jf.getInputStream(entry)) {
        raw = in.readAllBytes();
      }
    }
    try (DataInputStream in = new DataInputStream(new ByteArrayInputStream(raw))) {
      long magic = in.readLong();
      if (magic != BOOT_DIGESTS_MAGIC) {
        throw new IOException("boot-digests: bad magic");
      }
      int count = in.readInt();
      if (count < 0 || count > 100_000) {
        throw new IOException("boot-digests: bad count " + count);
      }
      Map<String, byte[]> out = new java.util.HashMap<>(count * 2);
      for (int i = 0; i < count; i++) {
        int nameLen = in.readUnsignedShort();
        byte[] nameBytes = new byte[nameLen];
        in.readFully(nameBytes);
        String internal = new String(nameBytes, java.nio.charset.StandardCharsets.UTF_8);
        byte[] sha = new byte[32];
        in.readFully(sha);
        if (out.put(internal, sha) != null) {
          throw new IOException("boot-digests: duplicate entry " + internal);
        }
      }
      if (in.read() != -1) {
        throw new IOException("boot-digests: trailing bytes");
      }
      return java.util.Collections.unmodifiableMap(out);
    }
  }

  /**
   * Cached shared-boot digest table for Leyden {@code -cp <shared.jar>:<program.jar>}
   * launches ({@code -Dghcjvm.app.jar} set). Empty on standalone {@code -jar}
   * or development-directory runs.
   */
  static Map<String, byte[]> sharedBootDigests() {
    String appJar = System.getProperty("ghcjvm.app.jar");
    if (appJar == null || appJar.isEmpty()) {
      return Map.of();
    }
    Map<String, byte[]> hit = cachedSharedBootDigests;
    if (hit != null) {
      return hit;
    }
    Map<String, byte[]> parsed;
    try {
      parsed = readBootDigestsFromSameCodeSource(JarMain.class);
    } catch (IOException | RuntimeException e) {
      parsed = Map.of();
    }
    cachedSharedBootDigests = parsed;
    return parsed;
  }

  /** True when {@code candidate} and {@code anchor} share the exact non-null code-source URL. */
  static boolean sameCodeSource(Class<?> candidate, Class<?> anchor) {
    if (candidate == null || anchor == null) {
      return false;
    }
    java.security.CodeSource a = candidate.getProtectionDomain().getCodeSource();
    java.security.CodeSource b = anchor.getProtectionDomain().getCodeSource();
    if (a == null || b == null || a.getLocation() == null || b.getLocation() == null) {
      return false;
    }
    return a.getLocation().equals(b.getLocation());
  }
}
