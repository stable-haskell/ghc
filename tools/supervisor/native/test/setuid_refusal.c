/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Setuid/setgid tool refusal test for ../supervisor.c.
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-setuid-refusal \
 *     jvm/compiler/native/test/setuid_refusal.c
 *
 * Run:
 *   SUPERVISOR_BIN=/path/to/supervisor /tmp/sup-setuid-refusal
 *   or pass the binary as argv[1].
 *
 * Contract (same-euid containment): the killpg(EPERM)-means-contained
 * acceptance is valid only when every group member shares our euid. A
 * tool binary carrying the setuid/setgid bit could escape that
 * contract, so the supervisor refuses it before fork with exit
 * SUPERVISOR_EXIT_ERROR (126) and exactly
 * "supervisor: setuid/setgid tool refused". A proven bit is required:
 * an unstatable path still falls through to the exact exec-failure
 * path (covered by exec_failure.c, untouched here). The control leg
 * runs the same bytes WITHOUT the bit and must exit 0, proving the
 * gate keys off the bit and nothing else. Where the environment
 * cannot stage setuid bits the gate leg SKIPS loudly (never passes);
 * it must then run in a leased window. Pre-fix code has no gate,
 * so the setuid leg exits 0 there (that pass IS the failure).
 * No network, owned temp dir/fds/pids only, alarm(30) watchdog.
 */
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

/* Copy a file byte-wise; 0 on success. */
static int copy_file(const char *src, const char *dst)
{
    int in;
    int out;
    ssize_t n;
    char buf[8192];

    in = open(src, O_RDONLY);
    if (in < 0) {
        return -1;
    }
    out = open(dst, O_WRONLY | O_CREAT | O_TRUNC, 0755);
    if (out < 0) {
        close(in);
        return -1;
    }
    for (;;) {
        n = read(in, buf, sizeof(buf));
        if (n < 0) {
            if (errno == EINTR) {
                continue;
            }
            close(in);
            close(out);
            return -1;
        }
        if (n == 0) {
            break;
        }
        if (write(out, buf, (size_t)n) != n) {
            close(in);
            close(out);
            return -1;
        }
    }
    close(in);
    if (close(out) != 0) {
        return -1;
    }
    return 0;
}

/* Run argv, capture stderr to a file, return exit status (or -1). */
static int run_capture(const char *sup, char *const argv[], const char *errpath)
{
    pid_t p;
    int status;
    int efd;

    efd = open(errpath, O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (efd < 0) {
        return -1;
    }
    p = fork();
    if (p < 0) {
        close(efd);
        return -1;
    }
    if (p == 0) {
        if (dup2(efd, STDERR_FILENO) < 0) {
            _exit(127);
        }
        close(efd);
        execv(sup, argv);
        _exit(127);
    }
    close(efd);
    while (waitpid(p, &status, 0) < 0) {
        if (errno != EINTR) {
            return -1;
        }
    }
    if (!WIFEXITED(status)) {
        return -1;
    }
    return WEXITSTATUS(status);
}

static int read_small(const char *path, char *buf, size_t cap)
{
    FILE *f = fopen(path, "rb");
    size_t n;
    if (f == NULL) {
        return -1;
    }
    n = fread(buf, 1, cap - 1, f);
    (void)fclose(f);
    buf[n] = '\0';
    return (int)n;
}

int main(int argc, char *argv[])
{
    const char *sup = getenv("SUPERVISOR_BIN");
    char dir[] = "/tmp/sup-setuid-XXXXXX";
    char tool[4096];
    char errpath[4096];
    char errbuf[512];
    int rc;

    alarm(30);
    /*
     * Control stdin must be an open pipe the parent holds (never
     * inherited EOF: stdin EOF cancels by protocol, so an EOF stdin
     * would race the control leg to 125 instead of its expected 0).
     * ctl[1] stays open for the whole test: no EOF, no cancel.
     */
    {
        int ctl[2];
        if (pipe(ctl) != 0) {
            perror("pipe");
            return 1;
        }
        if (dup2(ctl[0], STDIN_FILENO) < 0) {
            perror("dup2");
            return 1;
        }
        (void)close(ctl[0]);
    }
    if (argc > 1 && argv[1] != NULL && argv[1][0] != '\0') {
        sup = argv[1];
    }
    if (sup == NULL || mkdtemp(dir) == NULL) {
        printf("FAIL setuid-refusal: setup (need SUPERVISOR_BIN)\n");
        return 1;
    }
    if (snprintf(tool, sizeof(tool), "%s/tool", dir) >= (int)sizeof(tool)
        || snprintf(errpath, sizeof(errpath), "%s/stderr.txt", dir)
            >= (int)sizeof(errpath)) {
        printf("FAIL setuid-refusal: path too long\n");
        return 1;
    }
    {
        /* Pinned-true candidates in preference order; the gate keys off
         * the staged bit, so any exit-0 binary qualifies for both legs. */
        static const char *candidates[] = {
            "/usr/bin/true", "/bin/true", "/bin/echo", NULL
        };
        int staged = 0;
        size_t i;
        for (i = 0; candidates[i] != NULL; i++) {
            if (copy_file(candidates[i], tool) == 0) {
                staged = 1;
                break;
            }
        }
        if (!staged) {
            printf("FAIL setuid-refusal: cannot stage tool copy\n");
            return 1;
        }
    }
    /* Control first: same bytes, no bit -> must exit 0. */
    if (chmod(tool, 0755) != 0) {
        printf("FAIL setuid-refusal: chmod control failed\n");
        return 1;
    }
    {
        char *const args[] = {
            (char *)sup,
            (char *)"--timeout-ms", (char *)"5000",
            (char *)"--cpu-seconds", (char *)"0",
            (char *)"--", tool, NULL
        };
        rc = run_capture(sup, args, errpath);
    }
    if (rc != 0) {
        printf("FAIL setuid-refusal: control leg exit=%d, want 0\n", rc);
        return 1;
    }
    /*
     * Gate leg: set the setuid bit on the identical bytes. Some
     * environments (nested sandboxes) cannot stage setuid bits at
     * all; that is a LOUD SKIP here, never a pass -- the gate leg
     * must run where bits stage (leased window, CI) to verify.
     */
    if (chmod(tool, 04755) != 0) {
        printf("SKIP setuid-refusal: cannot chmod setuid here; gate leg owed\n");
        return 0;
    }
    {
        struct stat st;
        if (stat(tool, &st) != 0 || (st.st_mode & S_ISUID) == 0) {
            printf("SKIP setuid-refusal: bit did not stage here; gate leg owed\n");
            return 0;
        }
    }
    {
        char *const args[] = {
            (char *)sup,
            (char *)"--timeout-ms", (char *)"5000",
            (char *)"--cpu-seconds", (char *)"0",
            (char *)"--", tool, NULL
        };
        rc = run_capture(sup, args, errpath);
    }
    if (rc != 126) {
        printf("FAIL setuid-refusal: setuid leg exit=%d, want 126\n", rc);
        return 1;
    }
    if (read_small(errpath, errbuf, sizeof(errbuf)) < 0
        || strcmp(errbuf, "supervisor: setuid/setgid tool refused\n") != 0) {
        printf("FAIL setuid-refusal: wrong diagnostic: %s\n", errbuf);
        return 1;
    }
    printf("PASS setuid-refusal: bit refused 126 exact, control exits 0\n");
    return 0;
}
