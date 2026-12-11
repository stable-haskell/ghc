// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;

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
 * <p>OS-aware selection (w294-p01): candidate lists are chosen by an
 * explicit {@code os.name} probe, never by trying a macOS path on Linux
 * and hoping. Darwin spells its one provider {@code libSystem}; Linux
 * spells libc/libm {@code libc.so.6}/{@code libm.so.6} at the frozen
 * multiarch locations in {@link #LINUX_LIBC_CANDIDATES} /
 * {@link #LINUX_LIBM_CANDIDATES} (plus the nix-store fallback on Linux).
 * See Note [W294 OS-Aware Libc Libm Lookup] below.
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

  /*
   * Note [W294 OS-Aware Libc Libm Lookup]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The macOS-only `/usr/lib/libSystem.B.dylib` literal used to be
   * hardcoded in NativeMath (its sole provider path) and copied into
   * the frozen candidate tables of StrerrorOps, PosixFdOps,
   * SignalIngressDrain, PosixSignalOps and Reexec. On Linux the dylib
   * path cannot load, so NativeMath selection failed closed and
   * NativeBootstrap.selectNative died rc=5 (linux-9 unblock). The fix
   * is one OS-aware seam here: libcCandidatesFor/libmCandidatesFor pick
   * the frozen list for the probed os.name (Darwin: the dylib alone;
   * Linux: the multiarch libc.so.6 / libm.so.6 locations, libm first
   * for math, libc appended because glibc >= 2.34 also carries the
   * math symbols there; unknown: empty, so binders fail closed with
   * their REFUSED exit instead of loading a foreign-OS path). Every
   * consumer routes through these helpers; the dylib literal lives
   * only in DARWIN_LIBSYSTEM below.
   */

  /** The one Darwin provider (dyld-cache-resident; String lookup verbatim). */
  static final String DARWIN_LIBSYSTEM = "/usr/lib/libSystem.B.dylib";

  /** Frozen Darwin libc/libm rows: libSystem alone provides both. */
  static final String[] DARWIN_CANDIDATES = {DARWIN_LIBSYSTEM};

  /** Frozen Linux libc rows, absolute paths only, tried in order. */
  static final String[] LINUX_LIBC_CANDIDATES = {
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
    "/usr/lib/libc.so.6",
    "/lib/libc.so.6",
  };

  /** Frozen Linux libm rows, absolute paths only, tried in order. */
  static final String[] LINUX_LIBM_CANDIDATES = {
    "/lib/x86_64-linux-gnu/libm.so.6",
    "/usr/lib/x86_64-linux-gnu/libm.so.6",
    "/lib/aarch64-linux-gnu/libm.so.6",
    "/usr/lib/aarch64-linux-gnu/libm.so.6",
    "/lib64/libm.so.6",
    "/usr/lib/libm.so.6",
    "/lib/libm.so.6",
  };

  /**
   * Frozen libc candidates for this JVM's OS (no nix-store fallback;
   * {@link #candidates()} adds it on Linux). Kept for the lanes whose
   * frozen-record fields delegate here. Empty on an unknown OS.
   */
  static final String[] LIBRARY_CANDIDATES =
      frozenLibcCandidatesFor(System.getProperty("os.name", ""));

  /** Case-insensitive Darwin probe; null/unknown is not Darwin. Total. */
  static boolean isDarwinOs(String os) {
    if (os == null) {
      return false;
    }
    String lower = os.toLowerCase(Locale.ROOT);
    return lower.contains("mac") || lower.contains("darwin");
  }

  /** Case-insensitive Linux probe; null/unknown is not Linux. Total. */
  static boolean isLinuxOs(String os) {
    return os != null && os.toLowerCase(Locale.ROOT).contains("linux");
  }

  /** Frozen (no nix fallback) libc rows for an explicit os.name probe. */
  static String[] frozenLibcCandidatesFor(String osName) {
    if (isDarwinOs(osName)) {
      return DARWIN_CANDIDATES.clone();
    }
    if (isLinuxOs(osName)) {
      return LINUX_LIBC_CANDIDATES.clone();
    }
    return new String[0];
  }

  /** Frozen libc rows for this JVM's OS (no nix-store fallback). */
  static String[] frozenLibcCandidates() {
    return frozenLibcCandidatesFor(System.getProperty("os.name", ""));
  }

  /**
   * OS-aware libc candidates for an explicit os.name probe: Darwin is
   * exactly {@code [libSystem]}; Linux is the frozen multiarch list
   * plus the mapped nix-store fallbacks; anything else is empty
   * (fail-closed at the binder, no foreign-OS path is ever tried).
   */
  static List<String> libcCandidatesFor(String osName) {
    if (isDarwinOs(osName)) {
      return List.of(DARWIN_LIBSYSTEM);
    }
    if (isLinuxOs(osName)) {
      LinkedHashSet<String> out = new LinkedHashSet<>(List.of(LINUX_LIBC_CANDIDATES));
      out.addAll(nixLibcPaths());
      return List.copyOf(out);
    }
    return List.of();
  }

  /** OS-aware libc candidates for this JVM. See {@link #libcCandidatesFor}. */
  static List<String> libcCandidates() {
    return libcCandidatesFor(System.getProperty("os.name", ""));
  }

  /**
   * OS-aware libm candidates for an explicit os.name probe: Darwin is
   * exactly {@code [libSystem]}; Linux is the frozen multiarch
   * {@code libm.so.6} list followed by the {@code libc.so.6} list
   * (glibc carries the math symbols there too); unknown is empty.
   * The first library providing every required symbol wins.
   */
  static List<String> libmCandidatesFor(String osName) {
    if (isDarwinOs(osName)) {
      return List.of(DARWIN_LIBSYSTEM);
    }
    if (isLinuxOs(osName)) {
      LinkedHashSet<String> out = new LinkedHashSet<>(List.of(LINUX_LIBM_CANDIDATES));
      out.addAll(List.of(LINUX_LIBC_CANDIDATES));
      return List.copyOf(out);
    }
    return List.of();
  }

  /** OS-aware libm candidates for this JVM. See {@link #libmCandidatesFor}. */
  static List<String> libmCandidates() {
    return libmCandidatesFor(System.getProperty("os.name", ""));
  }

  /**
   * OS-aware {@code (library, symbols...)} rows for StrerrorOps: the
   * Darwin row offers both strerror_r spellings; each Linux row offers
   * only {@code __xpg_strerror_r} (glibc's XSI redirect — never the GNU
   * {@code char*} variant). Empty on an unknown OS.
   */
  static String[][] strerrorSymbolPairsFor(String osName) {
    if (isDarwinOs(osName)) {
      return new String[][] {{DARWIN_LIBSYSTEM, "__xpg_strerror_r", "strerror_r"}};
    }
    if (isLinuxOs(osName)) {
      String[][] rows = new String[LINUX_LIBC_CANDIDATES.length][];
      for (int i = 0; i < LINUX_LIBC_CANDIDATES.length; i++) {
        rows[i] = new String[] {LINUX_LIBC_CANDIDATES[i], "__xpg_strerror_r"};
      }
      return rows;
    }
    return new String[0][];
  }

  /** OS-aware strerror rows for this JVM. See {@link #strerrorSymbolPairsFor}. */
  static String[][] strerrorSymbolPairs() {
    return strerrorSymbolPairsFor(System.getProperty("os.name", ""));
  }

  /** Symbol a nix-store libc row contributes to strerror pairs (XSI profile). */
  private static final String NIX_STRERROR_SYMBOL = "__xpg_strerror_r";

  /**
   * OS-aware libc candidates for this JVM: the frozen rows for the host
   * OS (Darwin libSystem alone, or the Linux multiarch {@code libc.so.6}
   * list) plus, on Linux only, the nix-store libc paths mapped in this
   * process. Immutable, duplicate-free. See Note [W294 OS-Aware Libc
   * Libm Lookup].
   */
  public static List<String> candidates() {
    return libcCandidates();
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

  /** True exactly on a Linux runtime (case-insensitive {@code os.name} pin). */
  private static boolean isLinux() {
    return isLinuxOs(System.getProperty("os.name", ""));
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
