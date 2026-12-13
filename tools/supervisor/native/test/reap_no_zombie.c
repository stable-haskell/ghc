/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Reap/no-zombie test for ../supervisor.c (Goal 0028).
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-reap \
 *     jvm/compiler/native/test/reap_no_zombie.c
 *
 * Run:
 *   SUPERVISOR_BIN=/path/to/supervisor /tmp/sup-reap
 *
 * Contract: the supervisor is the sole reaper (SIGCHLD SIG_DFL, no
 * SA_NOCLDWAIT) and every terminal path ends in a bounded waitpid
 * reap, so:
 * (a) 50 rapid `/bin/true` runs each exit 0 with byte-exact
 *     raw-status diagnostics on captured stderr (a reap failure
 *     would surface as exit 126 or hang into the alarm(60)
 *     watchdog; a stub faking exit 0 without the honest
 *     "tool-terminal si_code si_status 1 0" line fails);
 * (b) a post-run census finds no `supervisor` process and no zombie
 *     (`Z` state) carrying this test's unique marker left behind.
 * The census is a best-effort external check (a census that cannot
 * be taken is reported, not answered "absent"): the normative proof
 * is the bounded waitpid reap on every path in supervisor.c. No
 * network, owned fds only, bounded.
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
#include <unistd.h>

#include "proc_census.h"

#define ROUNDS 50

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

static int run_once(const char *sup, int ctl, const char *errpath)
{
    pid_t p = fork();
    int status;
    char *errout = NULL;
    size_t errlen = 0;
    static const char want[] =
        "supervisor: tool-terminal si_code si_status 1 0\n";

    const char *tool = "/bin/true";

    (void)ctl;
    /* `true` lives in /bin on Linux but /usr/bin on macOS: resolve
     * the tool path portably (the supervisor requires an absolute
     * path, so PATH lookup is not an option). */
    if (access(tool, X_OK) != 0) {
        tool = "/usr/bin/true";
    }
    if (p < 0) {
        return -1;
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
        execl(sup, sup, "--timeout-ms", "10000", "--cpu-seconds", "0",
            "--", tool, (char *)NULL);
        perror("execl supervisor");
        _exit(127);
    }
    while (waitpid(p, &status, 0) < 0) {
        if (errno != EINTR) {
            return -1;
        }
    }
    if (!WIFEXITED(status) || WEXITSTATUS(status) != 0) {
        return 1;
    }
    /*
     * Full-stderr discriminator, every round: the raw terminal
     * status (CLD_EXITED=1, status 0) must be preserved exactly. A
     * reap failure surfaces as 126 -- or as a hang into the
     * alarm(60) watchdog -- and a stub faking exit 0 without the
     * honest diagnostic fails here.
     */
    if (read_all(errpath, &errout, &errlen) != 0) {
        return -1;
    }
    if (errlen != sizeof(want) - 1 || memcmp(errout, want, errlen)
        != 0) {
        fprintf(stderr, "reap: FAIL round stderr not exact"
            " (got %lu bytes: %s)\n", (unsigned long)errlen, errout);
        free(errout);
        return 1;
    }
    free(errout);
    return 0;
}

int main(int argc, char *argv[])
{
    const char *sup = getenv("SUPERVISOR_BIN");
    char dir[1024] = "/tmp/sup-reap-XXXXXX";
    char errpath[1088];
    int ctl[2];
    int i;

    if (argc > 1 && argv[1] != NULL && argv[1][0] != '\0') {
        sup = argv[1];
    }
    if (sup == NULL) {
        fprintf(stderr, "reap: set SUPERVISOR_BIN or pass argv[1]\n");
        return 2;
    }
    {
        const char *t = getenv("TMPDIR");
        if (t != NULL && t[0] != '\0') {
            int n = snprintf(dir, sizeof(dir), "%s/sup-reap-XXXXXX",
                t);
            if (n < 0 || (size_t)n >= sizeof(dir)) {
                fprintf(stderr, "reap: TMPDIR too long; using /tmp\n");
                memcpy(dir, "/tmp/sup-reap-XXXXXX",
                    sizeof("/tmp/sup-reap-XXXXXX"));
            }
        }
    }
    if (mkdtemp(dir) == NULL) {
        perror("mkdtemp");
        return 2;
    }
    {
        int n = snprintf(errpath, sizeof(errpath), "%s/stderr.txt",
            dir);
        if (n < 0 || (size_t)n >= sizeof(errpath)) {
            fprintf(stderr, "reap: err path too long\n");
            return 2;
        }
    }
    alarm(60);
    if (pipe(ctl) != 0) {
        perror("pipe");
        return 2;
    }
    if (dup2(ctl[0], STDIN_FILENO) < 0) {
        perror("dup2");
        return 2;
    }
    (void)close(ctl[0]);
    /* ctl[1] held open: control stdin never EOFs during the rounds. */
    for (i = 0; i < ROUNDS; i++) {
        int r = run_once(sup, ctl[1], errpath);
        if (r != 0) {
            fprintf(stderr, "reap: FAIL round %d rc=%d\n", i, r);
            (void)close(ctl[1]);
            return 1;
        }
    }
    (void)close(ctl[1]);
    /*
     * External census: no supervisor process and no zombie with our
     * distinctive argv may remain (in-process sysctl census on
     * Darwin, ps elsewhere). A census that cannot be taken is
     * reported, never answered "absent".
     */
    {
        int zombies = 0;
        int supers = 0;
        if (census_supervisor_residue(&supers, &zombies) != 0) {
            fprintf(stderr, "reap: census unavailable\n");
            return 2;
        }
        if (supers != 0 || zombies != 0) {
            fprintf(stderr, "reap: FAIL residue supervisors=%d"
                " zombies=%d\n", supers, zombies);
            return 1;
        }
    }
    printf("reap: PASS %d rounds exit=0, no residue\n", ROUNDS);
    return 0;
}
