// SPDX-License-Identifier: Apache-2.0
// ghcjvm_launcher.c: thin native stub for compiler-emitted executables.
// The stub `<base>` beside `<base>.jar` resolves a `java` binary,
// forwards the owned TMPDIR plus baked `-optjvm` flags and runtime
// `GHC_JVM_EXTRA_JAVA_OPTS`, applies `Reexec`'s per-dimension defaults
// only when unoverridden, and `execv`s (same PID, true signal death):
//   java -Xrs -Dghcjvm.reexec.xrs=true [-Djava.io.tmpdir=...] [user opts]
//     [-Xmx1g] [-XX:ActiveProcessorCount=4] [-XX:-DontCompileHugeMethods]
//     [-XX:+UseCompactObjectHeaders] [-XX:AOTCache=<cache>]
//     [-Xlog:aot:stderr] -jar <jar> [args...]
// Shared-cache Leyden mode (Wave 19-5): with `GHC_JVM_AOT_CACHE` naming an
// existing `.aot` file (plus `GHC_JVM_SHARED_JAR` naming the shared
// RTS+boot JAR) on a non-GraalVM java, the stub instead execs:
//   java ... [-XX:AOTCache=<cache>] -cp <shared>:<jar>
//     -Dghcjvm.app.jar=<jar> ghcjvm.rts.JarMain [args...]
// so HotSpot maps the content-hashed RTS+boot AOT cache while `JarMain`
// links user modules from the program JAR. `GHC_JVM_NO_AOT=1` (or
// `-Dghcjvm.aot=false` among baked/env opts) disables both AOT shapes
// with zero warnings. `Reexec` then sees marker plus real `-Xrs` and
// continues in process: one JVM. Bare `java -jar` keeps the double-JVM
// fallback. Cache diagnostics ride `-Xlog:aot:stderr` so a fallback
// refusal never pollutes the program's stdout. Refusals exit 5
// (`Abi.EXIT_LOAD`). No `system()`, no shell.
// Build: cc -O2 -std=c11 -Wall -Wextra -Werror
//   -DGHCJVM_JAR_REL_NAME='"prog.jar"' [-DGHCJVM_DEFAULT_JAVA='"/j/bin/java"']
//   [-DGHCJVM_BAKED_ARGS='"-Xmx512m", ...'] ghcjvm_launcher.c -o prog
#define _POSIX_C_SOURCE 200809L
#include <ctype.h>
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <signal.h>
#include <sys/select.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif
#ifdef PATH_MAX
#define LAUNCHER_PATH_MAX PATH_MAX
#else
#define LAUNCHER_PATH_MAX 4096
#endif
#define LAUNCHER_EXIT_LOAD 5
enum { MAX_USER_TOKENS = 1024 };
#ifndef GHCJVM_JAR_REL_NAME
#define GHCJVM_JAR_REL_NAME ""
#endif
#ifndef GHCJVM_DEFAULT_JAVA
#define GHCJVM_DEFAULT_JAVA ""
#endif
// Baked `-optjvm` flags with exact per-flag boundaries: the driver passes
// `-DGHCJVM_BAKED_ARGS='"flag1", "flag2",'` (each flag one C string
// literal, C-escaped, with a trailing comma; empty when no flags were
// given). The array below is always NULL-terminated and is never re-split
// on whitespace, so an embedded space survives inside a single JVM flag.
#ifndef GHCJVM_BAKED_ARGS
#define GHCJVM_BAKED_ARGS /* empty */
#endif
static const char *const GHCJVM_BAKED_ARGV[] = { GHCJVM_BAKED_ARGS NULL };
static void die(const char *msg) {
  fprintf(stderr, "ghcjvm-launcher: %s\n", msg != NULL ? msg : "fatal error");
  exit(LAUNCHER_EXIT_LOAD);
}
static int starts_with(const char *s, const char *prefix) {
  return strncmp(s, prefix, strlen(prefix)) == 0;
}
static int is_blank(const char *s) {
  for (; *s != '\0'; s++) {
    if (!isspace((unsigned char)*s)) {
      return 0;
    }
  }
  return 1;
}
static int is_exec_file(const char *path) {
  struct stat st;
  if (path == NULL || *path == '\0' || stat(path, &st) != 0) {
    return 0;
  }
  return S_ISREG(st.st_mode) && access(path, X_OK) == 0;
}
// 0 on success, -1 when `src` does not fit.
static int copy_bounded(char *dst, size_t cap, const char *src) {
  size_t len = strlen(src);
  if (cap == 0 || len >= cap) {
    return -1;
  }
  memcpy(dst, src, len + 1);
  return 0;
}
// PATH search (empty components mean ".", as with execvp).
static int search_path(const char *name, char *buf, size_t cap) {
  const char *env = getenv("PATH");
  const char *p = env != NULL ? env : "";
  for (;;) {
    const char *colon = strchr(p, ':');
    size_t len = colon != NULL ? (size_t)(colon - p) : strlen(p);
    char cand[LAUNCHER_PATH_MAX];
    int n;
    if (len == 0) {
      n = snprintf(cand, sizeof cand, "./%s", name);
    } else if (len < sizeof cand) {
      char dir[LAUNCHER_PATH_MAX];
      memcpy(dir, p, len);
      dir[len] = '\0';
      n = snprintf(cand, sizeof cand, "%s/%s", dir, name);
    } else {
      n = -1; // Skip overlong components, never truncate.
    }
    if (n >= 0 && (size_t)n < sizeof cand && is_exec_file(cand)) {
      return copy_bounded(buf, cap, cand) == 0;
    }
    if (colon == NULL) {
      return 0;
    }
    p = colon + 1;
  }
}
static void absolutize_cwd(char *buf, size_t cap) {
  char cwd[LAUNCHER_PATH_MAX];
  char joined[LAUNCHER_PATH_MAX];
  int n;
  if (buf[0] == '/') {
    return;
  }
  if (getcwd(cwd, sizeof cwd) == NULL) {
    die("cannot read working directory");
  }
  n = snprintf(joined, sizeof joined, "%s/%s", cwd, buf);
  if (n < 0 || (size_t)n >= sizeof joined || copy_bounded(buf, cap, joined) != 0) {
    die("own executable path too long");
  }
}
// Best-effort own path: macOS dyld, /proc/self/exe on Linux, argv[0].
static void exe_path_into(char *buf, size_t cap, const char *argv0) {
#ifdef __APPLE__
  {
    uint32_t size = (uint32_t)cap;
    if (_NSGetExecutablePath(buf, &size) == 0) {
      absolutize_cwd(buf, cap);
      return;
    }
  }
#endif
#ifdef __linux__
  {
    ssize_t n = readlink("/proc/self/exe", buf, cap - 1);
    if (n > 0 && (size_t)n < cap - 1) {
      buf[n] = '\0';
      return;
    }
  }
#endif
  if (argv0 != NULL && *argv0 != '\0') {
    if (strchr(argv0, '/') != NULL) {
      if (copy_bounded(buf, cap, argv0) != 0) {
        die("own executable path too long");
      }
      absolutize_cwd(buf, cap);
      return;
    }
    if (search_path(argv0, buf, cap)) {
      absolutize_cwd(buf, cap);
      return;
    }
  }
  die("cannot resolve own executable path");
}
static void jar_path_into(char *buf, size_t cap, const char *argv0) {
  char exe[LAUNCHER_PATH_MAX];
  char *slash;
  int n;
  if (GHCJVM_JAR_REL_NAME[0] == '\0' || strchr(GHCJVM_JAR_REL_NAME, '/') != NULL) {
    die("bad baked jar name (empty or not a basename)");
  }
  exe_path_into(exe, sizeof exe, argv0);
  slash = strrchr(exe, '/');
  if (slash == NULL) {
    n = snprintf(buf, cap, "%s", GHCJVM_JAR_REL_NAME);
  } else if (slash == exe) {
    n = snprintf(buf, cap, "/%s", GHCJVM_JAR_REL_NAME);
  } else {
    *slash = '\0';
    n = snprintf(buf, cap, "%s/%s", exe, GHCJVM_JAR_REL_NAME);
  }
  if (n < 0 || (size_t)n >= cap) {
    die("companion jar path too long");
  }
}
// GHC_JVM_JAVA, $JAVA_HOME/bin/java, compile-time default, PATH.
static int find_java_into(char *buf, size_t cap) {
  const char *override = getenv("GHC_JVM_JAVA");
  const char *home = getenv("JAVA_HOME");
  char cand[LAUNCHER_PATH_MAX];
  int n;
  if (override != NULL && is_exec_file(override)) {
    return copy_bounded(buf, cap, override) == 0;
  }
  if (home != NULL && *home != '\0') {
    n = snprintf(cand, sizeof cand, "%s/bin/java", home);
    if (n >= 0 && (size_t)n < sizeof cand && is_exec_file(cand)) {
      return copy_bounded(buf, cap, cand) == 0;
    }
  }
  if (GHCJVM_DEFAULT_JAVA[0] != '\0' && is_exec_file(GHCJVM_DEFAULT_JAVA)) {
    return copy_bounded(buf, cap, GHCJVM_DEFAULT_JAVA) == 0;
  }
  return search_path("java", buf, cap);
}
static size_t count_tokens(const char *s) {
  size_t n = 0;
  int in_token = 0;
  for (; *s != '\0'; s++) {
    if (isspace((unsigned char)*s)) {
      in_token = 0;
    } else if (!in_token) {
      in_token = 1;
      n++;
    }
  }
  return n;
}
// In-place whitespace split; (size_t)-1 when `out` overflows.
static size_t split_tokens(char *s, char **out, size_t outcap) {
  size_t n = 0;
  int in_token = 0;
  for (; *s != '\0'; s++) {
    if (isspace((unsigned char)*s)) {
      *s = '\0';
      in_token = 0;
    } else if (!in_token) {
      in_token = 1;
      if (n >= outcap) {
        return (size_t)-1;
      }
      out[n++] = s;
    }
  }
  return n;
}
static char *dup_or_die(const char *s) {
  size_t len = strlen(s);
  char *copy = (char *)malloc(len + 1);
  if (copy == NULL) {
    die("out of memory");
  }
  memcpy(copy, s, len + 1);
  return copy;
}
// Baked `-optjvm` element count (the array is NULL-terminated).
static size_t baked_argc(void) {
  size_t n = 0;
  while (GHCJVM_BAKED_ARGV[n] != NULL) {
    n++;
  }
  return n;
}
// Overflow-checked addition for the `child_argv` capacity.
static size_t checked_add(size_t a, size_t b) {
  if (a > SIZE_MAX - b) {
    die("argument list too long");
  }
  return a + b;
}
// Bounds-checked push: every store verifies `*k < cap` first.
static void push_arg(char **vec, size_t cap, size_t *k, char *arg) {
  if (*k >= cap) {
    die("argument list too long");
  }
  vec[(*k)++] = arg;
}
// `-Xmx<digits>[unit]` (Reexec SIZE_FLAG heap shape; -Xms never counts).
static int is_xmx_cap(const char *t) {
  const char *p = t + 4;
  if (!starts_with(t, "-Xmx") || !isdigit((unsigned char)*p)) {
    return 0;
  }
  while (isdigit((unsigned char)*p)) {
    p++;
  }
  if (*p == '\0') {
    return 1;
  }
  return (*p == 'k' || *p == 'K' || *p == 'm' || *p == 'M' || *p == 'g' ||
          *p == 'G' || *p == 't' || *p == 'T') &&
      p[1] == '\0';
}
// Wave 19-5 shared Leyden `-XX:AOTCache` (Reexec AOT contract): `1`,
// `true` or `yes` (ASCII case-insensitive, blank-padded tolerated).
static int is_no_aot_env(const char *v) {
  const char *p;
  char lower[16];
  size_t n = 0;
  size_t i;
  if (v == NULL) {
    return 0;
  }
  while (*v == ' ' || *v == '\t') {
    v++;
  }
  p = v + strlen(v);
  while (p > v && (p[-1] == ' ' || p[-1] == '\t')) {
    p--;
  }
  if ((size_t)(p - v) >= sizeof lower) {
    return 0;
  }
  for (i = 0; v + i < (const char *)p; i++) {
    char c = v[i];
    lower[n++] = (c >= 'A' && c <= 'Z') ? (char)(c + 32) : c;
  }
  lower[n] = '\0';
  return strcmp(lower, "1") == 0 || strcmp(lower, "true") == 0 ||
      strcmp(lower, "yes") == 0;
}

// Wave 19-5: strict single-token `.aot` cache path (mirrors
// Reexec.allowlistedAotPathFlag): 1..4096 chars, `.aot` suffix, no `..`,
// no whitespace/control, no shell metacharacters (including `=`).
static int is_valid_aot_path(const char *p) {
  size_t len;
  size_t i;
  static const char bad[] = ";|&$`'\"\\(){}[]<>*?!~#^=";
  if (p == NULL || *p == '\0') {
    return 0;
  }
  len = strlen(p);
  if (len > 4096 || len <= 4 || strcmp(p + len - 4, ".aot") != 0) {
    return 0;
  }
  if (strstr(p, "..") != NULL) {
    return 0;
  }
  for (i = 0; i < len; i++) {
    unsigned char c = (unsigned char)p[i];
    if (c <= 0x20 || c == 0x7f) {
      return 0;
    }
    if (strchr(bad, (char)c) != NULL) {
      return 0;
    }
  }
  return 1;
}

static int is_regular_file(const char *path) {
  struct stat st;
  if (path == NULL || *path == '\0' || stat(path, &st) != 0) {
    return 0;
  }
  return S_ISREG(st.st_mode);
}

// Wave 19 integration: GraalVM guard for the env-derived `-XX:AOTCache`.
// An unrecognized -XX flag fails JVM startup, so when `GHC_JVM_AOT_CACHE`
// would otherwise engage, probe `<java> -version` (stderr) for "graal"
// (ASCII case-insensitive, mirroring leyden_aot_cache.is_graal_java).
// An explicit user `-XX:AOTCache=` owns its dimension and is never
// second-guessed (callers gate on explicit_aot). Fail-open: any probe
// failure (no pipe/fork, no exec, timeout, unreadable output) reports
// GraalVM — the plain `-jar` launch below always works, AOT is only a
// cold-start optimization, and the fallback is silent by contract.
static int java_is_graal(const char *java) {
  int fds[2];
  pid_t pid;
  // `java -version` writes a few short lines; 4 KiB holds any real header
  // with room to spare (GraalVM names itself on the first lines).
  static char probe[4096];
  size_t have = 0;
  size_t j;
  int st = 0;
  int eof = 0;
  pid_t w;
  if (java == NULL || *java == '\0') {
    return 1;
  }
  if (pipe(fds) != 0) {
    return 1;
  }
  pid = fork();
  if (pid < 0) {
    close(fds[0]);
    close(fds[1]);
    return 1;
  }
  if (pid == 0) {
    // Child: stderr into the pipe, then replace the image. Only
    // async-signal-safe calls here; _exit (never exit) on failure.
    char *vargs[3];
    if (dup2(fds[1], STDERR_FILENO) < 0) {
      _exit(127);
    }
    close(fds[0]);
    if (fds[1] != STDERR_FILENO) {
      close(fds[1]);
    }
    vargs[0] = (char *)java;
    vargs[1] = (char *)"-version";
    vargs[2] = NULL;
    execv(java, vargs);
    _exit(127);
  }
  close(fds[1]);
  for (;;) {
    fd_set rfds;
    struct timeval tv;
    int ready;
    ssize_t n;
    FD_ZERO(&rfds);
    FD_SET(fds[0], &rfds);
    tv.tv_sec = 30;
    tv.tv_usec = 0;
    ready = select(fds[0] + 1, &rfds, NULL, NULL, &tv);
    if (ready < 0) {
      if (errno == EINTR) {
        continue;
      }
      break;
    }
    if (ready == 0) {
      break; // Timeout: unknown runtime, fail open below.
    }
    n = read(fds[0], probe + have, sizeof probe - have - 1);
    if (n == 0) {
      eof = 1;
      break; // Clean EOF: the header is complete, scan it below.
    }
    if (n < 0) {
      if (errno == EINTR) {
        continue;
      }
      break; // Unreadable: unknown runtime, fail open below.
    }
    have += (size_t)n;
    if (have >= sizeof probe - 1) {
      break; // More header than any runtime emits; scan the prefix.
    }
  }
  close(fds[0]);
  // Reap the probe; on timeout the child may still run — SIGKILL it so no
  // stray java lingers, then reap.
  w = waitpid(pid, &st, WNOHANG);
  if (w == 0) {
    kill(pid, SIGKILL);
    while (waitpid(pid, &st, 0) < 0 && errno == EINTR) {
    }
  } else {
    while (w < 0 && errno == EINTR) {
      w = waitpid(pid, &st, 0);
    }
  }
  // Single scan of the stored bytes (never split-sensitive: the whole
  // prefix is contiguous here). Only a complete header (clean EOF) with
  // no "graal" engages AOT; anything else fails open to the plain launch.
  if (!eof) {
    return 1;
  }
  probe[have] = '\0';
  for (j = 0; j + 5 <= have; j++) {
    char c = probe[j];
    if ((c == 'g' || c == 'G') && (probe[j + 1] == 'r' || probe[j + 1] == 'R') &&
        (probe[j + 2] == 'a' || probe[j + 2] == 'A') &&
        (probe[j + 3] == 'a' || probe[j + 3] == 'A') &&
        (probe[j + 4] == 'l' || probe[j + 4] == 'L')) {
      return 1;
    }
  }
  return 0; // Positively identified as non-GraalVM: AOT may engage.
}

// `-XX:MaxRAMPercentage=<0..100]` (Reexec allowlisted range).
static int is_ram_pct_cap(const char *t) {
  const char *p;
  double v;
  if (!starts_with(t, "-XX:MaxRAMPercentage=")) {
    return 0;
  }
  p = t + strlen("-XX:MaxRAMPercentage=");
  if (!isdigit((unsigned char)*p)) {
    return 0;
  }
  while (isdigit((unsigned char)*p)) {
    p++;
  }
  if (*p == '.') {
    if (!isdigit((unsigned char)*++p)) {
      return 0;
    }
    while (isdigit((unsigned char)*p)) {
      p++;
    }
  }
  if (*p != '\0') {
    return 0;
  }
  v = strtod(t + strlen("-XX:MaxRAMPercentage="), NULL);
  return v > 0.0 && v <= 100.0;
}
// `-XX:ActiveProcessorCount=<1..>`.
static int is_cpu_cap(const char *t) {
  const char *p;
  if (!starts_with(t, "-XX:ActiveProcessorCount=")) {
    return 0;
  }
  p = t + strlen("-XX:ActiveProcessorCount=");
  if (*p < '1' || *p > '9') {
    return 0;
  }
  for (p++; *p != '\0'; p++) {
    if (!isdigit((unsigned char)*p)) {
      return 0;
    }
  }
  return 1;
}
int main(int argc, char *argv[]) {
  char jar[LAUNCHER_PATH_MAX];
  char java[LAUNCHER_PATH_MAX];
  char *user_toks[MAX_USER_TOKENS];
  char **child_argv;
  const char *env_opts = getenv("GHC_JVM_EXTRA_JAVA_OPTS");
  const char *tmpdir = getenv("TMPDIR");
  const char *aot_cache_env = getenv("GHC_JVM_AOT_CACHE");
  const char *shared_jar_env = getenv("GHC_JVM_SHARED_JAR");
  char *env_copy;
  size_t baked_count;
  size_t env_count;
  size_t n_extra;
  size_t cap;
  size_t prog_count;
  size_t k = 0;
  size_t i;
  int want_tmpdir = 0;
  int want_heap = 1;
  int want_cpu = 1;
  int want_huge = 1;
  int want_compact = 1;
  int aot_disabled = 0;
  int explicit_aot = 0;
  int explicit_xlog = 0;
  int want_aot = 0;
  int want_shared = 0;
  int n;
  struct stat jar_st;
  static char aot_flag[LAUNCHER_PATH_MAX + 32];
  static char cp_value[2 * LAUNCHER_PATH_MAX + 2];
  static char app_jar_flag[LAUNCHER_PATH_MAX + 32];
  static const char jar_main_class[] = "ghcjvm.rts.JarMain";
  static const char aot_log_flag[] = "-Xlog:aot:stderr";
  if (argc < 1 || argv == NULL || argv[0] == NULL) {
    die("no argv[0]");
  }
  if (env_opts == NULL) {
    env_opts = "";
  }
  baked_count = baked_argc();
  env_count = count_tokens(env_opts);
  if (env_count > MAX_USER_TOKENS) {
    die("too many JVM options (GHC_JVM_EXTRA_JAVA_OPTS)");
  }
  env_copy = dup_or_die(env_opts);
  if (split_tokens(env_copy, user_toks, MAX_USER_TOKENS) == (size_t)-1) {
    die("too many JVM options (GHC_JVM_EXTRA_JAVA_OPTS)");
  }
  if (baked_count > SIZE_MAX - env_count) {
    die("too many JVM options (baked plus GHC_JVM_EXTRA_JAVA_OPTS)");
  }
  n_extra = baked_count + env_count;
  jar_path_into(jar, sizeof jar, argv[0]);
  if (stat(jar, &jar_st) != 0 || !S_ISREG(jar_st.st_mode)) {
    fprintf(stderr, "ghcjvm-launcher: companion jar not found: %s\n", jar);
    exit(LAUNCHER_EXIT_LOAD);
  }
  if (!find_java_into(java, sizeof java)) {
    fprintf(stderr,
            "ghcjvm-launcher: no executable java found "
            "(GHC_JVM_JAVA, $JAVA_HOME/bin/java, default, PATH)\n");
    exit(LAUNCHER_EXIT_LOAD);
  }
  for (i = 0; i < n_extra; i++) {
    const char *t =
        i < baked_count ? GHCJVM_BAKED_ARGV[i] : user_toks[i - baked_count];
    if (is_xmx_cap(t) || is_ram_pct_cap(t)) {
      want_heap = 0;
    }
    if (is_cpu_cap(t)) {
      want_cpu = 0;
    }
    if (strstr(t, "DontCompileHugeMethods") != NULL) {
      want_huge = 0;
    }
    if (strstr(t, "UseCompactObjectHeaders") != NULL) {
      want_compact = 0;
    }
    if (starts_with(t, "-Djava.io.tmpdir=")) {
      want_tmpdir = -1;
    }
    if (strcmp(t, "-Dghcjvm.aot=false") == 0) {
      aot_disabled = 1;
    }
    if (starts_with(t, "-XX:AOTCache=")) {
      explicit_aot = 1;
    }
    if (starts_with(t, "-Xlog")) {
      explicit_xlog = 1;
    }
  }
  if (is_no_aot_env(getenv("GHC_JVM_NO_AOT"))) {
    aot_disabled = 1;
  }
  // Wave 19-5 shared Leyden mode: an explicit baked/env -XX:AOTCache=
  // wins over GHC_JVM_AOT_CACHE (never duplicated) and is never
  // second-guessed; otherwise the env cache applies only when it is a
  // valid existing .aot file AND the resolved java is not GraalVM
  // (HotSpot AOTCache does not apply there — an unrecognized -XX flag
  // would fail startup, so GraalVM falls back silently). The
  // -cp shared:program shape additionally needs GHC_JVM_SHARED_JAR to
  // name an existing regular file. Every miss falls back silently
  // (zero warnings) to the plain -jar launch below. The probe runs only
  // on the AOT candidate path, so plain launches pay nothing.
  if (!aot_disabled && !explicit_aot && is_valid_aot_path(aot_cache_env) &&
      is_regular_file(aot_cache_env) && !java_is_graal(java)) {
    want_aot = 1;
    n = snprintf(aot_flag, sizeof aot_flag, "-XX:AOTCache=%s", aot_cache_env);
    if (n < 0 || (size_t)n >= sizeof aot_flag) {
      want_aot = 0;
    }
  }
  if (want_aot && shared_jar_env != NULL && shared_jar_env[0] != '\0' &&
      !is_blank(shared_jar_env) && is_regular_file(shared_jar_env)) {
    n = snprintf(cp_value, sizeof cp_value, "%s:%s", shared_jar_env, jar);
    if (n >= 0 && (size_t)n < sizeof cp_value) {
      n = snprintf(app_jar_flag, sizeof app_jar_flag, "-Dghcjvm.app.jar=%s", jar);
      if (n >= 0 && (size_t)n < sizeof app_jar_flag) {
        want_shared = 1;
      }
    }
  }
  // Owned TMPDIR forwarding (mirrors Reexec.orOwnedTmpDir): an absolute
  // non-blank TMPDIR wins unless -Djava.io.tmpdir= was set explicitly.
  if (want_tmpdir == 0 && tmpdir != NULL && tmpdir[0] == '/' &&
      !is_blank(tmpdir)) {
    want_tmpdir = 1;
  }
  // Fixed slots: java, -Xrs, marker, tmpdir?, heap?, cpu?, huge?,
  // compact?, aot?, then -jar+jar (2) or -cp+cpval+appjar+main (4) — 17
  // headroom covers every combination — plus baked/env extras, program
  // args, and the terminating NULL. Overflow-checked, heap-allocated, so
  // an arbitrary program argc can never smash a fixed stack array.
  prog_count = (argc > 1) ? (size_t)(argc - 1) : 0;
  cap = checked_add(17, n_extra);
  cap = checked_add(cap, prog_count);
  cap = checked_add(cap, 1);
  child_argv = (char **)calloc(cap, sizeof *child_argv);
  if (child_argv == NULL) {
    die("out of memory");
  }
  push_arg(child_argv, cap, &k, java);
  push_arg(child_argv, cap, &k, "-Xrs");
  push_arg(child_argv, cap, &k, "-Dghcjvm.reexec.xrs=true");
  if (want_tmpdir == 1) {
    static char tmpdir_flag[LAUNCHER_PATH_MAX + 32];
    n = snprintf(tmpdir_flag, sizeof tmpdir_flag, "-Djava.io.tmpdir=%s",
                 tmpdir);
    if (n < 0 || (size_t)n >= sizeof tmpdir_flag) {
      die("TMPDIR too long");
    }
    push_arg(child_argv, cap, &k, tmpdir_flag);
  }
  for (i = 0; i < baked_count; i++) {
    push_arg(child_argv, cap, &k, (char *)GHCJVM_BAKED_ARGV[i]);
  }
  for (i = 0; i < env_count; i++) {
    push_arg(child_argv, cap, &k, user_toks[i]);
  }
  if (want_heap) {
    push_arg(child_argv, cap, &k, "-Xmx1g");
  }
  if (want_cpu) {
    push_arg(child_argv, cap, &k, "-XX:ActiveProcessorCount=4");
  }
  if (want_huge) {
    push_arg(child_argv, cap, &k, "-XX:-DontCompileHugeMethods");
  }
  if (want_compact) {
    push_arg(child_argv, cap, &k, "-XX:+UseCompactObjectHeaders");
  }
  if (want_aot) {
    push_arg(child_argv, cap, &k, aot_flag);
    // Cache diagnostics to stderr: a graceful-fallback refusal must never
    // pollute the program's byte-exact stdout. An explicit -Xlog owns the
    // logging configuration instead (never duplicated).
    if (!explicit_xlog) {
      push_arg(child_argv, cap, &k, (char *)aot_log_flag);
    }
  }
  if (want_shared) {
    push_arg(child_argv, cap, &k, "-cp");
    push_arg(child_argv, cap, &k, cp_value);
    push_arg(child_argv, cap, &k, app_jar_flag);
    push_arg(child_argv, cap, &k, (char *)jar_main_class);
  } else {
    push_arg(child_argv, cap, &k, "-jar");
    push_arg(child_argv, cap, &k, jar);
  }
  for (i = 1; i < (size_t)argc; i++) {
    push_arg(child_argv, cap, &k, argv[i]);
  }
  push_arg(child_argv, cap, &k, NULL);
  execv(java, child_argv);
  fprintf(stderr, "ghcjvm-launcher: execv failed for %s: %s\n", java,
          strerror(errno));
  exit(LAUNCHER_EXIT_LOAD);
  return LAUNCHER_EXIT_LOAD;
}
