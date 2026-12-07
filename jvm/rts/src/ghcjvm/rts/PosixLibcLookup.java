// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;

/**
 * Shared frozen libc candidate source for the POSIX FFM RTS lanes (Goal 0024/0028).
 *
 * <p>Linux/NixOS resolution fix (job-1601 on {@code x86_64-linux-9} NixOS):
 * the frozen absolute glibc paths ({@code /lib64/libc.so.6} and the
 * multiarch rows) do not exist on NixOS, where glibc lives only under
 * {@code /nix/store/&lt;hash&gt;-glibc-.../lib/libc.so.6}. Every POSIX lane
 * ({@link PosixFdOps}, {@link PosixSignalOps}, {@link SignalIngressDrain},
 * {@link FdWaitOps}, {@link StrerrorOps}, {@link PosixTermOps}, {@link
 * IconvOps}, {@link Reexec}) and the Posix test scaffolds resolve libc
 * through this helper, which returns the frozen {@link #LIBRARY_CANDIDATES}
 * followed — only on Linux, only from {@code /proc/self/maps} — by the
 * immutable {@code /nix/store/.../lib/libc.so.6} absolute paths already
 * mapped into this process. Callers pass each absolute path explicitly to
 * {@code SymbolLookup.libraryLookup(candidate, Arena.global())}: no {@code
 * defaultLookup}, no loader search, no bare-name lookup, ever.
 *
 * <p>Fail-closed parser discipline: a maps line contributes a candidate only
 * when its path is absolute, starts with {@code /nix/store/}, carries a
 * lowercase-alphanumeric store hash followed by a {@code -glibc-} name, and
 * ends exactly with {@code /lib/libc.so.6}. Relative paths, non-nix-store
 * paths, whitespace/tag-suffixed entries (such as {@code " (deleted)"}),
 * {@code ..} traversal, and spoofed {@code libc.so.6} names from any other
 * directory are dropped, never repaired. Unreadable or absent {@code
 * /proc/self/maps} (including every non-Linux profile) contributes zero
 * extra candidates rather than throwing.
 */
public final class PosixLibcLookup {
  private PosixLibcLookup() {}

  /**
   * Frozen libc candidates, absolute paths only, tried in order. First
   * entry is Darwin libSystem (dyld-cache-resident); the rest are glibc
   * locations (Linux). The first library providing every frozen symbol
   * wins; none means selection fails closed.
   */
  static final String[] LIBRARY_CANDIDATES = {
    "/usr/lib/libSystem.B.dylib",
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
  };

  /** Symbol a nix-store libc row contributes to strerror pairs (XSI profile). */
  private static final String NIX_STRERROR_SYMBOL = "__xpg_strerror_r";

  /**
   * Frozen candidates plus, on Linux only, the nix-store libc paths mapped
   * in this process. Immutable, duplicate-free, frozen order first.
   */
  public static List<String> candidates() {
    return extended(LIBRARY_CANDIDATES);
  }

  /**
   * A caller-owned base list plus, on Linux only, the nix-store libc paths
   * mapped in this process. Immutable, duplicate-free, base order first.
   * Lets lanes with wider frozen lists (iconv providers, termios
   * providers) share the nix fallback without sharing the frozen list.
   */
  static List<String> extended(String[] base) {
    LinkedHashSet<String> out = new LinkedHashSet<>();
    for (String path : base) {
      if (path != null) {
        out.add(path);
      }
    }
    if (isLinux()) {
      out.addAll(nixLibcPaths());
    }
    return List.copyOf(out);
  }

  /**
   * A caller-owned {@code (library, symbols...)} pair table plus, on Linux
   * only, one {@code (nixLibc, __xpg_strerror_r)} row per mapped nix-store
   * libc not already present. Immutable rows in table order.
   */
  static List<String[]> extendedPairs(String[][] base) {
    List<String[]> rows = new ArrayList<>();
    LinkedHashSet<String> seen = new LinkedHashSet<>();
    for (String[] row : base) {
      rows.add(row.clone());
      if (row.length > 0 && row[0] != null) {
        seen.add(row[0]);
      }
    }
    if (isLinux()) {
      for (String nix : nixLibcPaths()) {
        if (seen.add(nix)) {
          rows.add(new String[] {nix, NIX_STRERROR_SYMBOL});
        }
      }
    }
    return List.copyOf(rows);
  }

  /** True exactly on a Linux runtime ({@code os.name} pin, no default). */
  private static boolean isLinux() {
    return System.getProperty("os.name", "").equals("Linux");
  }

  /**
   * The nix-store libc paths mapped into this process, in first-seen
   * order. Empty on any read failure, on non-Linux, or when nothing
   * qualifying is mapped. Never throws for I/O or shape reasons.
   */
  static List<String> nixLibcPaths() {
    String text;
    try {
      text = Files.readString(Path.of("/proc/self/maps"));
    } catch (Exception e) {
      return List.of();
    }
    return nixLibcFromMaps(text);
  }

  /**
   * Pure maps-text parser behind {@link #nixLibcPaths} (same fail-closed
   * rules; no filesystem contact, so checks and triads drive it directly).
   * Package-visible: trusted in-package callers and checks only.
   */
  static List<String> nixLibcFromMaps(String mapsText) {
    if (mapsText == null || mapsText.isEmpty()) {
      return List.of();
    }
    LinkedHashSet<String> out = new LinkedHashSet<>();
    for (String line : mapsText.split("\n")) {
      int slash = line.indexOf('/');
      if (slash < 0) {
        continue;
      }
      String path = line.substring(slash).trim();
      if (acceptNixLibc(path)) {
        out.add(path);
      }
    }
    return List.copyOf(out);
  }

  /**
   * Fail-closed shape gate for one maps path: absolute, under {@code
   * /nix/store/}, lowercase-alphanumeric store hash, {@code -glibc-} name,
   * exact {@code /lib/libc.so.6} tail, no whitespace, no {@code ..}.
   */
  static boolean acceptNixLibc(String path) {
    if (path == null || path.isEmpty()) {
      return false;
    }
    if (!path.startsWith("/nix/store/")) {
      return false;
    }
    if (!path.endsWith("/lib/libc.so.6")) {
      return false;
    }
    for (int i = 0; i < path.length(); i++) {
      char c = path.charAt(i);
      if (c == ' ' || c == '\t' || c == '\r' || c == '\n') {
        return false;
      }
    }
    if (path.contains("..")) {
      return false;
    }
    String rest = path.substring("/nix/store/".length());
    int dash = rest.indexOf('-');
    if (dash <= 0) {
      return false;
    }
    String hash = rest.substring(0, dash);
    if (hash.length() < 8 || hash.length() > 64) {
      return false;
    }
    for (int i = 0; i < hash.length(); i++) {
      char c = hash.charAt(i);
      boolean ok = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9');
      if (!ok) {
        return false;
      }
    }
    String name = rest.substring(dash + 1);
    if (!name.startsWith("glibc-")) {
      return false;
    }
    return true;
  }
}
