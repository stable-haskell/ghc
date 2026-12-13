/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Grandchild-containment test for ../supervisor.c (Goal 0028).
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-grandchild \
 *     jvm/compiler/native/test/grandchild_containment.c
 *
 * Run (NOT run by the author: source-only slice):
 *   SUPERVISOR_BIN=/path/to/supervisor /tmp/sup-grandchild
 *
 * Contract: the tool `/bin/sh -c 'sleep 60 & echo $! >PIDFILE; exit 7'`
 * exits 7 immediately, leaving a `sleep` grandchild in the proven
 * session group. The supervisor's terminal path must kill ONLY the
 * proven child PGID (== direct child pid via setsid, never getpgid)
 * before reaping, so the grandchild dies too and the supervisor still
 * reports the tool's own exit 7. The test polls kill(gcpid, 0) to ESRCH
 * under a 10s bound. Owned temp dir only (mkdtemp under $TMPDIR), no
 * network, alarm(30) watchdog.
 */
#include "../supervisor.h"

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#include "proc_census.h"

/* Read a whole small file; *out malloc'd, *len set. 0 on success. */
static int read_all(const char *path, char **out, size_t *len)
{
    FILE *f = fopen(path, "rb");
    long size;
    char *buf;
    size_t n;

    if (f == NULL) {
        return -1;
    }
    if (fseek(f, 0, SEEK_END) != 0) {
        (void)fclose(f);
        return -1;
    }
    size = ftell(f);
    if (size < 0 || size > 65536) {
        (void)fclose(f);
        return -1;
    }
    if (fseek(f, 0, SEEK_SET) != 0) {
        (void)fclose(f);
        return -1;
    }
    buf = malloc((size_t)size + 1);
    if (buf == NULL) {
        (void)fclose(f);
        return -1;
    }
    n = fread(buf, 1, (size_t)size, f);
    (void)fclose(f);
    buf[n] = '\0';
    *out = buf;
    *len = n;
    return 0;
}

static long long now_ms(void)
{
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) {
        return -1;
    }
    return (long long)ts.tv_sec * 1000LL + (long long)ts.tv_nsec / 1000000LL;
}

/* Checked join: nonzero when the result would not fit (never silently
 * truncated: a truncated mkdtemp template or pid path would test the
 * wrong directory). Fixed wide buffers hold any realistic TMPDIR
 * (macOS TMPDIR is ~30 chars; 1024 leaves ample headroom). */
static int join_checked(char *out, size_t cap, const char *a,
    const char *b)
{
    int n = snprintf(out, cap, "%s%s", a, b);

    if (n < 0 || (size_t)n >= cap) {
        return -1;
    }
    return 0;
}

int main(int argc, char *argv[])
{
    const char *sup = getenv("SUPERVISOR_BIN");
    char dir[1024] = "/tmp/sup-gc-XXXXXX";
    char pidfile[1088];
    char errpath[1088];
    char cmd[2304];
    char *errout = NULL;
    size_t errlen = 0;
    static const char want_err[] =
        "supervisor: tool-terminal si_code si_status 1 7\n";
    int ctl[2];
    pid_t p;
    int status;
    FILE *f;
    long long gc = -1;
    long long end;

    if (argc > 1 && argv[1] != NULL && argv[1][0] != '\0') {
        sup = argv[1];
    }
    if (sup == NULL) {
        fprintf(stderr, "grandchild: set SUPERVISOR_BIN or pass argv[1]\n");
        return 2;
    }
    {
        const char *t = getenv("TMPDIR");
        if (t != NULL && t[0] != '\0') {
            if (join_checked(dir, sizeof(dir), t, "/sup-gc-XXXXXX")
                != 0) {
                fprintf(stderr, "grandchild: TMPDIR too long;"
                    " using /tmp\n");
                memcpy(dir, "/tmp/sup-gc-XXXXXX",
                    sizeof("/tmp/sup-gc-XXXXXX"));
            }
        }
    }
    if (mkdtemp(dir) == NULL) {
        perror("mkdtemp");
        return 2;
    }
    alarm(30);
    if (join_checked(pidfile, sizeof(pidfile), dir, "/gcpid") != 0
        || join_checked(errpath, sizeof(errpath), dir, "/stderr.txt")
            != 0) {
        fprintf(stderr, "grandchild: path too long\n");
        return 2;
    }
    /* Unique marker sleep duration keeps this test's processes its own. */
    {
        char inner[2304];
        if (join_checked(inner, sizeof(inner), "sleep 47 & echo $! >",
                pidfile) != 0
            || join_checked(cmd, sizeof(cmd), inner, "; exit 7") != 0) {
            fprintf(stderr, "grandchild: command too long\n");
            return 2;
        }
    }
    if (pipe(ctl) != 0) {
        perror("pipe");
        return 2;
    }
    if (dup2(ctl[0], STDIN_FILENO) < 0) {
        perror("dup2");
        return 2;
    }
    (void)close(ctl[0]);
    p = fork();
    if (p < 0) {
        perror("fork");
        return 2;
    }
    if (p == 0) {
        int fd = open(errpath, O_WRONLY | O_CREAT | O_TRUNC, 0600);
        if (fd < 0) {
            perror("open errpath");
            _exit(127);
        }
        if (dup2(fd, STDERR_FILENO) < 0) {
            perror("dup2 err");
            _exit(127);
        }
        (void)close(fd);
        execl(sup, sup, "--timeout-ms", "20000", "--cpu-seconds", "0",
            "--", "/bin/sh", "-c", cmd, (char *)NULL);
        perror("execl supervisor");
        _exit(127);
    }
    while (waitpid(p, &status, 0) < 0) {
        if (errno != EINTR) {
            perror("waitpid");
            return 2;
        }
    }
    (void)close(ctl[1]);
    if (!WIFEXITED(status) || WEXITSTATUS(status) != 7) {
        fprintf(stderr, "grandchild: FAIL supervisor status=%d (want 7)\n",
            WIFEXITED(status) ? WEXITSTATUS(status) : -1);
        return 1;
    }
    f = fopen(pidfile, "r");
    if (f == NULL) {
        fprintf(stderr, "grandchild: FAIL no pidfile\n");
        return 1;
    }
    if (fscanf(f, "%lld", &gc) != 1 || gc <= 0) {
        fprintf(stderr, "grandchild: FAIL bad pidfile\n");
        (void)fclose(f);
        return 1;
    }
    (void)fclose(f);
    /* The grandchild must already be dead (group kill before reap). */
    end = now_ms() + 10000;
    for (;;) {
        if (kill((pid_t)gc, 0) != 0 && errno == ESRCH) {
            break;
        }
        if (now_ms() >= end) {
            fprintf(stderr, "grandchild: FAIL grandchild %lld survives\n",
                gc);
            return 1;
        }
        {
            struct timespec nap;
            memset(&nap, 0, sizeof(nap));
            nap.tv_nsec = 20L * 1000L * 1000L;
            (void)nanosleep(&nap, NULL);
        }
    }
    /*
     * Census: no `sleep 47` marker process may survive anywhere. The
     * kill() check above proves the known grandchild pid is dead; this
     * scan catches containment misses (e.g. a group kill that never
     * covered the grandchild). A census that cannot be taken is
     * reported (return 2), never passed by absence of evidence.
     */
    {
        int present = census_marker_present("sleep 47");
        if (present < 0) {
            fprintf(stderr, "grandchild: census unavailable\n");
            return 2;
        }
        if (present > 0) {
            fprintf(stderr, "grandchild: FAIL marker sleep survives\n");
            return 1;
        }
    }
    /*
     * Full-stderr discriminator: the raw terminal status (CLD_EXITED
     * tool exit 7) must be preserved exactly, with nothing else.
     */
    if (read_all(errpath, &errout, &errlen) != 0) {
        fprintf(stderr, "grandchild: FAIL cannot read stderr\n");
        return 2;
    }
    if (errlen != sizeof(want_err) - 1
        || memcmp(errout, want_err, errlen) != 0) {
        fprintf(stderr, "grandchild: FAIL stderr not exact"
            " (got %lu bytes: %s)\n", (unsigned long)errlen, errout);
        free(errout);
        return 1;
    }
    free(errout);
    printf("grandchild: PASS tool-exit=7 grandchild-reaped\n");
    return 0;
}
