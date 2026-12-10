// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Lexical stage-input policy for driver stages, mirroring the reference
 * {@code CompilerPolicy.hs} verdicts (path lists, pinned env, argv-free
 * shapes) with one macOS correction (job-1726): {@code /tmp} and
 * {@code /var} are firmlinks to {@code /private/tmp} and
 * {@code /private/var}, so containment and duplicate checks compare the
 * canonical spelling, never the caller's. A {@code TMPDIR} under
 * {@code /private/tmp/...} is inside a writable root spelled
 * {@code /tmp/...} and vice versa. Duplicate {@code PATH} entries are
 * normalised away (first spelling wins) instead of refusing a Graal
 * {@code -O2} run whose bootstrap prepended the same bin twice under
 * both spellings; empty, relative, and root entries still refuse.
 * Fail closed: nulls, empty lists, oversize shapes, control/quote/
 * backslash characters, and non-normalised paths all refuse.
 */
public final class CompilerPolicy {
  public static final int MAX_PATH_COUNT = 512;
  public static final int MAX_PATH_CHARS = 4096;
  public static final int MAX_PATH_LIST_CHARS = 65536;
  public static final int MAX_ENV_COUNT = 32;
  public static final int MAX_ENV_VALUE_CHARS = 4096;
  private static final int MAX_ENV_TOTAL_CHARS = 16384;
  private static final Set<String> ENV_NAMES = Set.of("PATH", "LANG", "LC_ALL", "HOME", "TMPDIR");
  private static final String ENV_EXEC = "/usr/bin/env";
  private static final String SANDBOX_EXEC = "/usr/bin/sandbox-exec";

  public record StageInputs(List<String> readablePaths, List<String> writableRoots,
                            List<String> allowedExecs, Map<String, String> pinnedEnv) {}

  private CompilerPolicy() {}

  /** Canonical macOS spelling: firmlink first component only. */
  public static String canonical(String path) {
    if (path == null) {
      return null;
    }
    if (path.equals("/tmp") || path.startsWith("/tmp/")) {
      return "/private/tmp" + path.substring(4);
    }
    if (path.equals("/var") || path.startsWith("/var/")) {
      return "/private/var" + path.substring(4);
    }
    return path;
  }

  /** Lexically normalised absolute path needing no SBPL escaping. */
  public static boolean validProfilePath(String path) {
    if (path == null || path.isEmpty() || path.length() > MAX_PATH_CHARS) {
      return false;
    }
    if (!path.startsWith("/") || path.equals("/")) {
      return false;
    }
    if (path.endsWith("/") || path.contains("//") || path.contains("/./")
        || path.contains("/../") || path.endsWith("/.") || path.endsWith("/..")) {
      return false;
    }
    for (int i = 0; i < path.length(); i++) {
      char c = path.charAt(i);
      if (c < 0x20 || c == 0x7f || c == '"' || c == '\\' || c > 0x7e) {
        return false;
      }
    }
    return true;
  }

  /** True when {@code path} equals or lies beneath {@code root}, canonically. */
  public static boolean withinRoot(String path, String root) {
    if (path == null || root == null) {
      return false;
    }
    String p = canonical(path);
    String r = canonical(root);
    return p.equals(r) || p.startsWith(r + "/");
  }

  /** Non-empty, bounded, profile-valid, canonically duplicate-free list. */
  public static boolean validPathList(List<String> paths) {
    if (paths == null || paths.isEmpty() || paths.size() > MAX_PATH_COUNT) {
      return false;
    }
    int total = 0;
    Set<String> seen = new HashSet<>();
    for (String p : paths) {
      if (!validProfilePath(p)) {
        return false;
      }
      total += p.length();
      if (total > MAX_PATH_LIST_CHARS || !seen.add(canonical(p))) {
        return false;
      }
    }
    return true;
  }

  /**
   * PATH entries with canonical duplicates dropped (first spelling
   * wins); empty when any entry is empty, relative, root, or invalid.
   */
  public static List<String> normalizedPathEntries(String pathValue) {
    if (pathValue == null || pathValue.isEmpty() || pathValue.length() > MAX_ENV_VALUE_CHARS) {
      return List.of();
    }
    List<String> out = new ArrayList<>();
    Set<String> seen = new HashSet<>();
    for (String e : pathValue.split(":", -1)) {
      if (!validProfilePath(e)) {
        return List.of();
      }
      if (seen.add(canonical(e))) {
        out.add(e);
      }
    }
    return out.isEmpty() ? List.of() : List.copyOf(out);
  }

  private static boolean validPathEnv(Map<String, String> env) {
    String v = env.get("PATH");
    return v != null && !normalizedPathEntries(v).isEmpty();
  }

  private static boolean anyWithin(String p, List<String> roots) {
    if (roots == null) {
      return false;
    }
    for (String r : roots) {
      if (withinRoot(p, r)) {
        return true;
      }
    }
    return false;
  }

  private static boolean validPinnedEnv(StageInputs in) {
    Map<String, String> env = in.pinnedEnv();
    if (env == null || env.isEmpty() || env.size() > MAX_ENV_COUNT) {
      return false;
    }
    int total = 0;
    boolean hasLang = false;
    for (Map.Entry<String, String> e : env.entrySet()) {
      String n = e.getKey();
      String v = e.getValue();
      if (n == null || v == null || !ENV_NAMES.contains(n)) {
        return false;
      }
      if (v.isEmpty() || v.length() > MAX_ENV_VALUE_CHARS) {
        return false;
      }
      for (int i = 0; i < v.length(); i++) {
        char c = v.charAt(i);
        if (c < 0x20 || c == 0x7f) {
          return false;
        }
      }
      total += n.length() + v.length() + 1;
      hasLang |= n.equals("LANG") || n.equals("LC_ALL");
    }
    if (!hasLang || total > MAX_ENV_TOTAL_CHARS || !validPathEnv(env)) {
      return false;
    }
    String home = env.get("HOME");
    if (home != null && (!validProfilePath(home)
        || !(anyWithin(home, in.readablePaths()) || anyWithin(home, in.writableRoots())))) {
      return false;
    }
    String tmp = env.get("TMPDIR");
    return tmp != null && validProfilePath(tmp) && anyWithin(tmp, in.writableRoots());
  }

  /** Full stage verdict; malformed shapes refuse closed, never throw. */
  public static boolean validStageInputs(StageInputs in) {
    if (in == null) {
      return false;
    }
    return validPathList(in.readablePaths()) && validPathList(in.writableRoots())
        && validPathList(in.allowedExecs()) && in.allowedExecs().contains(ENV_EXEC)
        && in.allowedExecs().contains(SANDBOX_EXEC) && validPinnedEnv(in);
  }

  /** Order-preserving copy helper for callers normalising a pinned env. */
  public static Map<String, String> normalizedEnv(Map<String, String> env) {
    if (env == null) {
      return Map.of();
    }
    Map<String, String> out = new LinkedHashMap<>(env);
    List<String> p = normalizedPathEntries(env.get("PATH"));
    if (!p.isEmpty()) {
      out.put("PATH", String.join(":", p));
    }
    return out;
  }
}
