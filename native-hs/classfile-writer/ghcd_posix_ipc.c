// SPDX-License-Identifier: Apache-2.0
// Curated C11 POSIX IPC & process detachment helpers for the native
// Haskell compiler daemon (Goal 0034 Stage B, INV-COMP-006).

#if defined(__APPLE__)
#define _DARWIN_C_SOURCE 1
#else
#define _GNU_SOURCE 1
#define _POSIX_C_SOURCE 200809L
#define _DEFAULT_SOURCE 1
#endif

#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <poll.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/un.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#define GHCD_MAX_PATH_LEN 1024

int ghcd_getpid(void) {
  return (int)getpid();
}

int ghcd_geteuid(void) {
  return (int)geteuid();
}

static void ghcd_set_cloexec(int fd) {
  if (fd < 0) {
    return;
  }
  int flags = fcntl(fd, F_GETFD);
  if (flags >= 0) {
    (void)fcntl(fd, F_SETFD, flags | FD_CLOEXEC);
  }
}

static void ghcd_disable_sigpipe(int fd) {
  if (fd < 0) {
    return;
  }
#if defined(SO_NOSIGPIPE)
  int one = 1;
  (void)setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &one, (socklen_t)sizeof(one));
#endif
}

static int ghcd_parent_dir(const char *path, char *out_buf, size_t out_cap) {
  if (path == NULL || out_buf == NULL || out_cap < 2) {
    return -1;
  }
  const char *last_slash = strrchr(path, '/');
  if (last_slash == NULL) {
    int n = snprintf(out_buf, out_cap, ".");
    return (n > 0 && (size_t)n < out_cap) ? 0 : -1;
  }
  if (last_slash == path) {
    int n = snprintf(out_buf, out_cap, "/");
    return (n > 0 && (size_t)n < out_cap) ? 0 : -1;
  }
  size_t prefix_len = (size_t)(last_slash - path);
  if (prefix_len >= out_cap) {
    return -1;
  }
  int n = snprintf(out_buf, out_cap, "%.*s", (int)prefix_len, path);
  return (n > 0 && (size_t)n < out_cap) ? 0 : -1;
}

static int ghcd_is_daemon_component(const char *name, size_t len) {
  static const char kPrefix[] = "ghc-daemon-";
  const size_t kLen = sizeof(kPrefix) - 1U;
  if (name == NULL || len < kLen) {
    return 0;
  }
  return memcmp(name, kPrefix, kLen) == 0;
}

// Strict verification for the private daemon hierarchy: the path must be a
// real directory (symlinks rejected via lstat), owned by the effective uid,
// with exactly 0700 permissions. Anything else refuses with EACCES.
static int ghcd_strict_verify_dir(const char *prefix) {
  struct stat st;
  if (lstat(prefix, &st) != 0) {
    return -1;
  }
  if (!S_ISDIR(st.st_mode)) {
    errno = EACCES;
    return -1;
  }
  if (st.st_uid != geteuid()) {
    errno = EACCES;
    return -1;
  }
  if ((st.st_mode & 0777) != 0700) {
    errno = EACCES;
    return -1;
  }
  return 0;
}

// Lenient verification for ancestors above ghc-daemon-*: system roots like
// /tmp (a symlink to private/tmp on macOS) or /var/folders/... only need to
// exist as directories. Symlinks are followed via stat(); uid/mode are not
// enforced here because the OS owns those roots.
static int ghcd_lenient_verify_dir(const char *prefix) {
  struct stat st;
  if (stat(prefix, &st) != 0) {
    return -1;
  }
  if (!S_ISDIR(st.st_mode)) {
    errno = ENOTDIR;
    return -1;
  }
  return 0;
}

static int ghcd_ensure_prefix_strict(const char *prefix) {
  struct stat st;
  if (lstat(prefix, &st) == 0) {
    return ghcd_strict_verify_dir(prefix);
  }
  if (errno != ENOENT) {
    return -1;
  }
  if (mkdir(prefix, 0700) != 0) {
    if (errno == EEXIST) {
      return ghcd_strict_verify_dir(prefix);
    }
    return -1;
  }
  if (chmod(prefix, 0700) != 0) {
    return -1;
  }
  return ghcd_strict_verify_dir(prefix);
}

static int ghcd_ensure_prefix_lenient(const char *prefix) {
  struct stat st;
  if (stat(prefix, &st) == 0) {
    if (!S_ISDIR(st.st_mode)) {
      errno = ENOTDIR;
      return -1;
    }
    return 0;
  }
  if (errno != ENOENT) {
    return -1;
  }
  if (mkdir(prefix, 0700) != 0) {
    if (errno == EEXIST) {
      if (stat(prefix, &st) != 0) {
        return -1;
      }
      if (!S_ISDIR(st.st_mode)) {
        errno = ENOTDIR;
        return -1;
      }
      return 0;
    }
    return -1;
  }
  if (chmod(prefix, 0700) != 0) {
    return -1;
  }
  if (stat(prefix, &st) != 0) {
    return -1;
  }
  if (!S_ISDIR(st.st_mode)) {
    errno = ENOTDIR;
    return -1;
  }
  return 0;
}

int ghcd_ensure_secure_dir(const char *dir_path) {
  if (dir_path == NULL || dir_path[0] == '\0') {
    return -1;
  }
  size_t total = strlen(dir_path);
  if (total >= GHCD_MAX_PATH_LEN) {
    return -1;
  }
  char buf[GHCD_MAX_PATH_LEN];
  int n = snprintf(buf, sizeof(buf), "%s", dir_path);
  if (n <= 0 || (size_t)n >= sizeof(buf)) {
    return -1;
  }
  size_t len = (size_t)n;
  while (len > 1 && buf[len - 1] == '/') {
    buf[len - 1] = '\0';
    len--;
  }
  int seen_daemon = 0;
  for (size_t i = 1; i < len; i++) {
    if (buf[i] == '/') {
      size_t cs = i;
      while (cs > 0 && buf[cs - 1] != '/') {
        cs--;
      }
      size_t clen = i - cs;
      if (clen > 0 && ghcd_is_daemon_component(buf + cs, clen)) {
        seen_daemon = 1;
      }
      buf[i] = '\0';
      int rc = seen_daemon ? ghcd_ensure_prefix_strict(buf)
                           : ghcd_ensure_prefix_lenient(buf);
      buf[i] = '/';
      if (rc != 0) {
        return -1;
      }
      while (i + 1 < len && buf[i + 1] == '/') {
        i++;
      }
    }
  }
  // The final immediate parent directory of the socket/lock file is always
  // checked strictly: real directory, euid-owned, exactly 0700.
  return ghcd_ensure_prefix_strict(buf);
}

static int ghcd_open_lock_file(const char *lock_path) {
  if (lock_path == NULL || lock_path[0] == '\0') {
    return -1;
  }
  char parent[GHCD_MAX_PATH_LEN];
  if (ghcd_parent_dir(lock_path, parent, sizeof(parent)) != 0) {
    return -1;
  }
  if (ghcd_ensure_secure_dir(parent) != 0) {
    return -1;
  }
  int open_flags = O_CREAT | O_RDWR;
#if defined(O_NOFOLLOW)
  open_flags |= O_NOFOLLOW;
#endif
  int fd = -1;
  for (;;) {
    fd = open(lock_path, open_flags, 0600);
    if (fd < 0 && errno == EINTR) {
      continue;
    }
    break;
  }
  if (fd < 0) {
    return -1;
  }
  ghcd_set_cloexec(fd);
  struct stat st;
  if (fstat(fd, &st) != 0 || !S_ISREG(st.st_mode) || st.st_uid != geteuid()) {
    (void)close(fd);
    return -1;
  }
  return fd;
}

int ghcd_flock_acquire(const char *lock_path) {
  int fd = ghcd_open_lock_file(lock_path);
  if (fd < 0) {
    return -1;
  }
  for (;;) {
    if (flock(fd, LOCK_EX) == 0) {
      return fd;
    }
    if (errno == EINTR) {
      continue;
    }
    (void)close(fd);
    return -1;
  }
}

int ghcd_flock_try_acquire(const char *lock_path) {
  int fd = ghcd_open_lock_file(lock_path);
  if (fd < 0) {
    return -1;
  }
  for (;;) {
    if (flock(fd, LOCK_EX | LOCK_NB) == 0) {
      return fd;
    }
    if (errno == EINTR) {
      continue;
    }
    (void)close(fd);
    return -1;
  }
}

void ghcd_flock_release(int fd) {
  if (fd >= 0) {
    (void)flock(fd, LOCK_UN);
    (void)close(fd);
  }
}

static int ghcd_verify_peer_uid(int sock_fd) {
  if (sock_fd < 0) {
    return -1;
  }
#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__)
  uid_t peer_uid = (uid_t)-1;
  gid_t peer_gid = (gid_t)-1;
  if (getpeereid(sock_fd, &peer_uid, &peer_gid) != 0) {
    return -1;
  }
  return (peer_uid == geteuid()) ? 0 : -1;
#elif defined(SO_PEERCRED)
  struct ucred cred;
  socklen_t len = (socklen_t)sizeof(cred);
  if (getsockopt(sock_fd, SOL_SOCKET, SO_PEERCRED, &cred, &len) != 0) {
    return -1;
  }
  return (cred.uid == geteuid()) ? 0 : -1;
#else
  return 0;
#endif
}

int ghcd_unlink_socket(const char *sock_path) {
  if (sock_path == NULL || sock_path[0] == '\0') {
    return -1;
  }
  struct stat st;
  if (lstat(sock_path, &st) != 0) {
    return (errno == ENOENT) ? 0 : -1;
  }
  if (!S_ISSOCK(st.st_mode) || st.st_uid != geteuid()) {
    return -1;
  }
  return unlink(sock_path);
}

int ghcd_unix_listen(const char *sock_path, int backlog) {
  if (sock_path == NULL || sock_path[0] == '\0') {
    return -1;
  }
  char parent[GHCD_MAX_PATH_LEN];
  if (ghcd_parent_dir(sock_path, parent, sizeof(parent)) != 0) {
    return -1;
  }
  if (ghcd_ensure_secure_dir(parent) != 0) {
    return -1;
  }
  struct sockaddr_un addr;
  memset(&addr, 0, sizeof(addr));
  addr.sun_family = AF_UNIX;
  int n = snprintf(addr.sun_path, sizeof(addr.sun_path), "%s", sock_path);
  if (n <= 0 || (size_t)n >= sizeof(addr.sun_path)) {
    return -1;
  }
  if (ghcd_unlink_socket(sock_path) != 0) {
    return -1;
  }
  int fd = socket(AF_UNIX, SOCK_STREAM, 0);
  if (fd < 0) {
    return -1;
  }
  ghcd_set_cloexec(fd);
  ghcd_disable_sigpipe(fd);
  mode_t old_mask = umask(0077);
  int bind_rc = bind(fd, (const struct sockaddr *)&addr, (socklen_t)sizeof(addr));
  (void)umask(old_mask);
  if (bind_rc != 0) {
    (void)close(fd);
    return -1;
  }
  if (chmod(sock_path, 0600) != 0) {
    (void)unlink(sock_path);
    (void)close(fd);
    return -1;
  }
  int eff_backlog = (backlog > 0) ? backlog : 64;
  if (listen(fd, eff_backlog) != 0) {
    (void)unlink(sock_path);
    (void)close(fd);
    return -1;
  }
  return fd;
}

int ghcd_unix_accept(int listen_fd, int timeout_ms) {
  if (listen_fd < 0) {
    return -1;
  }
  int remaining = timeout_ms;
  struct timespec start_ts;
  if (timeout_ms > 0) {
    if (clock_gettime(CLOCK_MONOTONIC, &start_ts) != 0) {
      return -1;
    }
  }
  for (;;) {
    struct pollfd pfd;
    pfd.fd = listen_fd;
    pfd.events = POLLIN;
    pfd.revents = 0;
    int prc = poll(&pfd, 1, remaining);
    if (prc == 0) {
      return -2;
    }
    if (prc < 0) {
      if (errno == EINTR) {
        if (timeout_ms > 0) {
          struct timespec now_ts;
          if (clock_gettime(CLOCK_MONOTONIC, &now_ts) != 0) {
            return -1;
          }
          long elapsed_ms = (now_ts.tv_sec - start_ts.tv_sec) * 1000L
                          + (now_ts.tv_nsec - start_ts.tv_nsec) / 1000000L;
          if (elapsed_ms >= (long)timeout_ms) {
            return -2;
          }
          remaining = timeout_ms - (int)elapsed_ms;
        }
        continue;
      }
      return -1;
    }
    break;
  }
  int client_fd = -1;
  for (;;) {
    client_fd = accept(listen_fd, NULL, NULL);
    if (client_fd < 0 && errno == EINTR) {
      continue;
    }
    break;
  }
  if (client_fd < 0) {
    return -1;
  }
  ghcd_set_cloexec(client_fd);
  ghcd_disable_sigpipe(client_fd);
  if (ghcd_verify_peer_uid(client_fd) != 0) {
    (void)close(client_fd);
    return -1;
  }
  return client_fd;
}

int ghcd_unix_connect(const char *sock_path) {
  if (sock_path == NULL || sock_path[0] == '\0') {
    return -1;
  }
  struct stat st;
  if (lstat(sock_path, &st) != 0) {
    return -1;
  }
  if (S_ISLNK(st.st_mode) || !S_ISSOCK(st.st_mode)) {
    return -1;
  }
  if (st.st_uid != geteuid() || (st.st_mode & 0077) != 0) {
    return -1;
  }
  struct sockaddr_un addr;
  memset(&addr, 0, sizeof(addr));
  addr.sun_family = AF_UNIX;
  int n = snprintf(addr.sun_path, sizeof(addr.sun_path), "%s", sock_path);
  if (n <= 0 || (size_t)n >= sizeof(addr.sun_path)) {
    return -1;
  }
  int fd = socket(AF_UNIX, SOCK_STREAM, 0);
  if (fd < 0) {
    return -1;
  }
  ghcd_set_cloexec(fd);
  ghcd_disable_sigpipe(fd);
  for (;;) {
    if (connect(fd, (const struct sockaddr *)&addr, (socklen_t)sizeof(addr)) == 0) {
      break;
    }
    if (errno == EINTR) {
      continue;
    }
    (void)close(fd);
    return -1;
  }
  if (ghcd_verify_peer_uid(fd) != 0) {
    (void)close(fd);
    return -1;
  }
  return fd;
}

int ghcd_write_exact(int fd, const uint8_t *buf, uint32_t len) {
  if (fd < 0) {
    return -1;
  }
  if (len == 0) {
    return 0;
  }
  if (buf == NULL) {
    return -1;
  }
  uint32_t offset = 0;
  while (offset < len) {
    size_t chunk = (size_t)(len - offset);
#if defined(MSG_NOSIGNAL)
    ssize_t written = send(fd, buf + offset, chunk, MSG_NOSIGNAL);
#else
    ssize_t written = write(fd, buf + offset, chunk);
#endif
    if (written < 0) {
      if (errno == EINTR) {
        continue;
      }
      return -1;
    }
    if (written == 0) {
      return -1;
    }
    offset += (uint32_t)written;
  }
  return 0;
}

int ghcd_read_exact(int fd, uint8_t *buf, uint32_t len) {
  if (fd < 0) {
    return -1;
  }
  if (len == 0) {
    return 0;
  }
  if (buf == NULL) {
    return -1;
  }
  uint32_t offset = 0;
  while (offset < len) {
    size_t chunk = (size_t)(len - offset);
    ssize_t got = read(fd, buf + offset, chunk);
    if (got < 0) {
      if (errno == EINTR) {
        continue;
      }
      return -1;
    }
    if (got == 0) {
      return -1;
    }
    offset += (uint32_t)got;
  }
  return 0;
}

int ghcd_write_frame(int fd, uint8_t tag, const uint8_t *buf, uint32_t len) {
  if (fd < 0) {
    return -1;
  }
  if (len > 0 && buf == NULL) {
    return -1;
  }
  uint8_t hdr[5];
  hdr[0] = tag;
  hdr[1] = (uint8_t)((len >> 24) & 0xffU);
  hdr[2] = (uint8_t)((len >> 16) & 0xffU);
  hdr[3] = (uint8_t)((len >> 8) & 0xffU);
  hdr[4] = (uint8_t)(len & 0xffU);
  if (ghcd_write_exact(fd, hdr, 5U) != 0) {
    return -1;
  }
  return ghcd_write_exact(fd, buf, len);
}

int ghcd_read_frame_header(int fd, uint8_t *tag_out, uint32_t *len_out) {
  if (fd < 0 || tag_out == NULL || len_out == NULL) {
    return -1;
  }
  uint8_t hdr[5];
  if (ghcd_read_exact(fd, hdr, 5U) != 0) {
    return -1;
  }
  *tag_out = hdr[0];
  *len_out = ((uint32_t)hdr[1] << 24)
           | ((uint32_t)hdr[2] << 16)
           | ((uint32_t)hdr[3] << 8)
           | (uint32_t)hdr[4];
  return 0;
}

void ghcd_close_fd(int fd) {
  if (fd >= 0) {
    (void)close(fd);
  }
}

int ghcd_spawn_daemon_detached(
    const char *exe_path,
    const char *sock_path,
    const char *repo_root,
    int cores,
    int idle_ms) {
  if (exe_path == NULL || exe_path[0] == '\0' || sock_path == NULL || sock_path[0] == '\0' || repo_root == NULL) {
    return -1;
  }
  char cores_buf[32];
  char idle_buf[32];
  int nc = snprintf(cores_buf, sizeof(cores_buf), "%d", cores > 0 ? cores : 1);
  int ni = snprintf(idle_buf, sizeof(idle_buf), "%d", idle_ms > 0 ? idle_ms : 60000);
  if (nc <= 0 || (size_t)nc >= sizeof(cores_buf) || ni <= 0 || (size_t)ni >= sizeof(idle_buf)) {
    return -1;
  }
  pid_t pid = fork();
  if (pid < 0) {
    return -1;
  }
  if (pid == 0) {
    (void)setsid();
    pid_t grandchild = fork();
    if (grandchild < 0) {
      _exit(127);
    }
    if (grandchild > 0) {
      _exit(0);
    }
    int null_fd = open("/dev/null", O_RDWR);
    if (null_fd >= 0) {
      (void)dup2(null_fd, STDIN_FILENO);
      (void)dup2(null_fd, STDOUT_FILENO);
      (void)dup2(null_fd, STDERR_FILENO);
      if (null_fd > STDERR_FILENO) {
        (void)close(null_fd);
      }
    }
    if (repo_root[0] != '\0') {
      char *const argv_with_root[] = {
        (char *)exe_path,
        "--daemon-serve",
        "--socket",
        (char *)sock_path,
        "--repo-root",
        (char *)repo_root,
        "--daemon-cores",
        cores_buf,
        "--idle-timeout-ms",
        idle_buf,
        NULL
      };
      (void)execv(exe_path, argv_with_root);
    } else {
      char *const argv_no_root[] = {
        (char *)exe_path,
        "--daemon-serve",
        "--socket",
        (char *)sock_path,
        "--daemon-cores",
        cores_buf,
        "--idle-timeout-ms",
        idle_buf,
        NULL
      };
      (void)execv(exe_path, argv_no_root);
    }
    _exit(127);
  }
  int status = 0;
  for (;;) {
    pid_t w = waitpid(pid, &status, 0);
    if (w < 0 && errno == EINTR) {
      continue;
    }
    if (w < 0) {
      return -1;
    }
    break;
  }
  if (WIFEXITED(status) && WEXITSTATUS(status) == 0) {
    return 0;
  }
  return -1;
}

int ghcd_chmod_exec(const char *path) {
  if (path == NULL || path[0] == '\0') {
    return -1;
  }
  return chmod(path, 0755);
}

int ghcd_tcp_request(
    int port,
    int timeout_ms,
    const uint8_t *req_buf,
    uint32_t req_len,
    uint8_t *resp_buf,
    uint32_t resp_cap) {
  if (port <= 0 || port > 65535 || req_buf == NULL || resp_buf == NULL || resp_cap < 2U) {
    return -1;
  }
  int fd = socket(AF_INET, SOCK_STREAM, 0);
  if (fd < 0) {
    return -1;
  }
  ghcd_set_cloexec(fd);
  ghcd_disable_sigpipe(fd);
  struct sockaddr_in addr;
  memset(&addr, 0, sizeof(addr));
  addr.sin_family = AF_INET;
  addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  addr.sin_port = htons((uint16_t)port);
  for (;;) {
    if (connect(fd, (const struct sockaddr *)&addr, (socklen_t)sizeof(addr)) == 0) {
      break;
    }
    if (errno == EINTR) {
      continue;
    }
    (void)close(fd);
    return -1;
  }
  if (ghcd_write_exact(fd, req_buf, req_len) != 0) {
    (void)close(fd);
    return -1;
  }
  uint32_t offset = 0;
  int eff_timeout = (timeout_ms > 0) ? timeout_ms : 180000;
  // One monotonic deadline for the whole response: every poll waits
  // only the remaining milliseconds, so a slow peer cannot stretch
  // the request past the cap one byte at a time.
  struct timespec deadline;
  if (clock_gettime(CLOCK_MONOTONIC, &deadline) != 0) {
    (void)close(fd);
    return -1;
  }
  deadline.tv_sec += eff_timeout / 1000;
  deadline.tv_nsec += (long)(eff_timeout % 1000) * 1000000L;
  if (deadline.tv_nsec >= 1000000000L) {
    deadline.tv_sec += 1;
    deadline.tv_nsec -= 1000000000L;
  }
  while (offset + 1U < resp_cap) {
    struct timespec now;
    if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) {
      (void)close(fd);
      return -1;
    }
    long rem_ms = (deadline.tv_sec - now.tv_sec) * 1000L
        + (deadline.tv_nsec - now.tv_nsec) / 1000000L;
    if (rem_ms <= 0) {
      (void)close(fd);
      return -2;
    }
    struct pollfd pfd;
    pfd.fd = fd;
    pfd.events = POLLIN;
    pfd.revents = 0;
    int prc = poll(&pfd, 1, (int)rem_ms);
    if (prc == 0) {
      (void)close(fd);
      return -2;
    }
    if (prc < 0) {
      if (errno == EINTR) {
        continue;
      }
      (void)close(fd);
      return -1;
    }
    ssize_t got = read(fd, resp_buf + offset, (size_t)(resp_cap - 1U - offset));
    if (got < 0) {
      if (errno == EINTR) {
        continue;
      }
      (void)close(fd);
      return -1;
    }
    if (got == 0) {
      break;
    }
    bool found_nl = false;
    for (ssize_t i = 0; i < got; i++) {
      if (resp_buf[offset + (uint32_t)i] == '\n') {
        offset += (uint32_t)i;
        found_nl = true;
        break;
      }
    }
    if (found_nl) {
      break;
    }
    offset += (uint32_t)got;
  }
  resp_buf[offset] = '\0';
  (void)close(fd);
  return (int)offset;
}
