/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Startup-timeout test for ../supervisor.c (Goal 0028, adopted seam).
 *
 * Build (integrator wiring owns the real rules; this is the documented
 * self-check only):
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-startup-timeout \
 *     jvm/compiler/native/test/startup_timeout.c
 *
 * Run:
 *   SUPERVISOR_BIN=/path/to/supervisor /tmp/sup-startup-timeout
 *   or pass the binary as argv[1].
 *
 * Contract: `supervisor --timeout-ms 500 --cpu-seconds 0 --
 * /bin/sh -c 'exec sleep 47'` must exit SUPERVISOR_EXIT_TIMEOUT (124)
 * in well under the watchdog bound, proving the startup-cancel path
 * (kill direct child first, then WNOWAIT/drain/gated-kill/reap) fires
 * instead of hanging. Timing alone is not the discriminator (a stub
 * that merely sleeps 500ms then exits 124 would pass it): the
 * discriminator is the residue census below, proving the timed-out
 * tool process is actually dead. No network, owned fds only, bounded
 * by alarm(30).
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

static long long now_ms(void)
{
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) {
        return -1;
    }
    return (long long)ts.tv_sec * 1000LL + (long long)ts.tv_nsec / 1000000LL;
}

static int join_checked(char *out, size_t cap, const char *a,
    const char *b)
{
    int n = snprintf(out, cap, "%s%s", a, b);

    if (n < 0 || (size_t)n >= cap) {
        return -1;
    }
    return 0;
}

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

int main(int argc, char *argv[])
{
    const char *sup = getenv("SUPERVISOR_BIN");
    char dir[1024] = "/tmp/sup-st-XXXXXX";
    char pidfile[1088];
    char errpath[1088];
    char cmd[2304];
    char *errout = NULL;
    size_t errlen = 0;
    static const char want_err[] =
        "supervisor: timeout-ms-exceeded 500 0\n"
        "supervisor: timeout; tool contained\n";
    int devnull;
    pid_t p;
    int status;
    long long t0;
    long long dt;
    FILE *f;
    long long toolpid = -1;
    long long end;

    if (argc > 1 && argv[1] != NULL && argv[1][0] != '\0') {
        sup = argv[1];
    }
    if (sup == NULL) {
        fprintf(stderr, "startup_timeout: set SUPERVISOR_BIN or pass argv[1]\n");
        return 2;
    }
    {
        const char *t = getenv("TMPDIR");
        if (t != NULL && t[0] != '\0') {
            if (join_checked(dir, sizeof(dir), t, "/sup-st-XXXXXX")
                != 0) {
                fprintf(stderr, "startup_timeout: TMPDIR too long;"
                    " using /tmp\n");
                memcpy(dir, "/tmp/sup-st-XXXXXX",
                    sizeof("/tmp/sup-st-XXXXXX"));
            }
        }
    }
    if (mkdtemp(dir) == NULL) {
        perror("mkdtemp");
        return 2;
    }
    alarm(30);
    if (join_checked(pidfile, sizeof(pidfile), dir, "/toolpid") != 0
        || join_checked(errpath, sizeof(errpath), dir, "/stderr.txt")
            != 0) {
        fprintf(stderr, "startup_timeout: path too long\n");
        return 2;
    }
    {
        char inner[2304];
        if (join_checked(inner, sizeof(inner), "echo $$ >", pidfile)
            != 0
            || join_checked(cmd, sizeof(cmd), inner,
                "; exec sleep 47") != 0) {
            fprintf(stderr, "startup_timeout: command too long\n");
            return 2;
        }
    }
    /*
     * Control stdin must be an open pipe the PARENT holds (never
     * /dev/null: stdin EOF cancels by protocol, so </dev/null would
     * cancel immediately and mask the timeout under test). Our stdin
     * here is that held-open control channel; the supervisor inherits
     * an equivalent held pipe from its own launcher.
     */
    devnull = -1;
    {
        int ctl[2];
        if (pipe(ctl) != 0) {
            perror("pipe");
            return 2;
        }
        if (dup2(ctl[0], STDIN_FILENO) < 0) {
            perror("dup2");
            return 2;
        }
        (void)close(ctl[0]);
        /* ctl[1] stays open for the whole test: no EOF, no cancel. */
        devnull = ctl[1];
    }
    t0 = now_ms();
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
        execl(sup, sup, "--timeout-ms", "500", "--cpu-seconds", "0",
            "--", "/bin/sh", "-c", cmd, (char *)NULL);
        perror("execl supervisor");
        _exit(127);
    }
    /* Parent keeps the control pipe open; close our copy only at end. */
    while (waitpid(p, &status, 0) < 0) {
        if (errno != EINTR) {
            perror("waitpid");
            return 2;
        }
    }
    dt = now_ms() - t0;
    (void)close(devnull);
    if (!WIFEXITED(status) || WEXITSTATUS(status) != SUPERVISOR_EXIT_TIMEOUT) {
        fprintf(stderr, "startup_timeout: FAIL status=%d (want exit %d)\n",
            WIFEXITED(status) ? WEXITSTATUS(status) : -1,
            SUPERVISOR_EXIT_TIMEOUT);
        return 1;
    }
    if (dt < 400 || dt > 25000) {
        fprintf(stderr, "startup_timeout: FAIL elapsed=%lldms\n", dt);
        return 1;
    }
    /*
     * Primary discriminator (no ps needed): the tool wrote its own
     * pid before exec'ing the marker sleep, so kill(pid, 0) proves
     * the timed-out tool is actually dead. A stub that merely slept
     * 500ms and exited 124 would leave the marker alive and fail
     * here.
     */
    f = fopen(pidfile, "r");
    if (f == NULL) {
        fprintf(stderr, "startup_timeout: FAIL no tool pidfile\n");
        return 1;
    }
    if (fscanf(f, "%lld", &toolpid) != 1 || toolpid <= 0) {
        fprintf(stderr, "startup_timeout: FAIL bad tool pidfile\n");
        (void)fclose(f);
        return 1;
    }
    (void)fclose(f);
    end = now_ms() + 10000;
    for (;;) {
        if (kill((pid_t)toolpid, 0) != 0 && errno == ESRCH) {
            break;
        }
        if (now_ms() >= end) {
            fprintf(stderr, "startup_timeout: FAIL timed-out tool %lld"
                " survives\n", toolpid);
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
     * Secondary census: no `sleep 47` marker may survive anywhere
     * (catches containment misses beyond the known tool pid). A
     * census that cannot be taken (no ps, or ps itself failing:
     * pclose rc checked) is reported, never passed by absence of
     * evidence.
     */
    /*
     * Secondary census: no `sleep 47` marker may survive anywhere
     * (in-process sysctl census on Darwin, ps elsewhere; an
     * untakeable census is reported, never passed by absence).
     */
    {
        int present = census_marker_present("sleep 47");
        if (present < 0) {
            fprintf(stderr, "startup_timeout: census unavailable\n");
            return 2;
        }
        if (present > 0) {
            fprintf(stderr, "startup_timeout: FAIL timed-out tool"
                " survives\n");
            return 1;
        }
    }
    /*
     * Full-stderr discriminator: supervisor stderr must be EXACTLY
     * the two timeout lines in order. A stub faking exit 124 without
     * the honest containment diagnostics fails here.
     */
    if (read_all(errpath, &errout, &errlen) != 0) {
        fprintf(stderr, "startup_timeout: FAIL cannot read stderr\n");
        return 2;
    }
    if (errlen != sizeof(want_err) - 1
        || memcmp(errout, want_err, errlen) != 0) {
        fprintf(stderr, "startup_timeout: FAIL stderr not exact"
            " (got %lu bytes: %s)\n", (unsigned long)errlen, errout);
        free(errout);
        return 1;
    }
    free(errout);
    printf("startup_timeout: PASS exit=124 elapsed=%lldms tool-dead\n",
        dt);
    return 0;
}
