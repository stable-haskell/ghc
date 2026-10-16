// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * Build-time production validation before metadata pruning (opt-in hook).
 *
 * <p>Mirrors the packaged-launcher validation prefix EXACTLY — the same
 * entry.json read + strict {@link JarMain#checkEntryRecord} (never a
 * reimplementation), the same {@link Main#readJar} map, the same {@code
 * new Linker(files)}, the same {@code linkRoot(rootId, declaringModule,
 * 1, [], ["lifted"])} (union flush root, original ABI/class/static
 * refusals) — and no more: no native binding, no execution, no
 * pruning logic (the transform belongs to the pruning helper; this
 * entry only attests the original).
 *
 * <p>Usage: {@code PrePruneValidate --jar FILE}. Exits 0 printing
 * {@code VALIDATED <abspath> SHA256 <hex>} (the sha binds the exact
 * validated bytes for the pruning step); {@link Abi#EXIT_LINK} on
 * link/entry refusal, {@link Abi#EXIT_LOAD} on load failure, 2 on
 * usage errors. Loud reason on stderr in every failure.
 */
public final class PrePruneValidate {
  private PrePruneValidate() {}

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    Path jar = null;
    try {
      for (int i = 0; i < argv.length; i++) {
        switch (argv[i]) {
          case "--jar" -> jar = Path.of(argv[++i]);
          default -> {
            return usage("unknown option " + argv[i]);
          }
        }
      }
    } catch (ArrayIndexOutOfBoundsException e) {
      return usage("missing option value");
    }
    if (jar == null) {
      return usage("--jar is required");
    }
    // (1) Recorded entry, exactly as JarMain reads it (same resource,
    // same trailing-whitespace tolerance, same strict record check).
    Map<String, Object> rootId;
    String declaringModule;
    try (JarFile jf = new JarFile(jar.toFile())) {
      JarEntry entry = jf.getJarEntry(JarMain.ENTRY_RESOURCE);
      if (entry == null) {
        System.err.println("ghc-jvm: link refused: jar has no " + JarMain.ENTRY_RESOURCE);
        return Abi.EXIT_LINK;
      }
      byte[] raw = jf.getInputStream(entry).readAllBytes();
      int end = raw.length;
      while (end > 0
          && (raw[end - 1] == ' ' || raw[end - 1] == '\t'
              || raw[end - 1] == '\n' || raw[end - 1] == '\r')) {
        end--;
      }
      Map<String, Object> record =
          Json.obj(Json.parse(Arrays.copyOf(raw, end)), "entry.json");
      String entryRefusal = JarMain.checkEntryRecord(record);
      if (entryRefusal != null) {
        System.err.println("ghc-jvm: link refused: entry.json: " + entryRefusal);
        return Abi.EXIT_LINK;
      }
      declaringModule = (String) record.get("declaring_module");
      rootId = Json.obj(record.get("entry"), "entry");
    } catch (IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    } catch (Json.Refused e) {
      System.err.println("ghc-jvm: link refused: entry.json: " + e.getMessage());
      return Abi.EXIT_LINK;
    }
    // (2) Full Linker validation of the ORIGINAL archive, exactly as
    // Main.runPackaged performs it (same map, same constructor, same
    // linkRoot identity/arity/reps, union flush root included).
    try {
      Map<String, byte[]> files = Main.readJar(jar.toAbsolutePath().toString());
      Linker linker = new Linker(files);
      linker.linkRoot(rootId, declaringModule, 1, List.of(), List.of("lifted"));
    } catch (Linker.Refused e) {
      System.err.println("ghc-jvm: link refused: " + e.getMessage());
      return Abi.EXIT_LINK;
    } catch (Loader.Rejected | Json.Refused | IOException e) {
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
    // (3) Attest the exact validated bytes for the pruning step.
    try {
      byte[] bytes = Files.readAllBytes(jar);
      String sha = HexFormat.of().formatHex(
          MessageDigest.getInstance("SHA-256").digest(bytes));
      System.out.println(
          "VALIDATED " + jar.toAbsolutePath() + " SHA256 " + sha);
      return Abi.EXIT_OK;
    } catch (IOException | java.security.NoSuchAlgorithmException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
  }

  private static int usage(String message) {
    System.err.println("ghcjvm-prune-validate: " + message);
    System.err.println("usage: PrePruneValidate --jar FILE");
    return 2;
  }
}
