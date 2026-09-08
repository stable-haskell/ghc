# Rejected driver draft — retained as evidence

Static review found six defects, listed in REPORT/PROPOSAL. It was
presented as enforcing its spec and did not.

## The driver — the actual command, unexecuted

    #!/bin/sh
    # run_bounded.sh SEQ COMMIT REPO OUT   — enforces the stated behaviour.
    set -e
    SEQ=$1; COMMIT=$2; REPO=$3; OUT=$4
    mkdir -p "$OUT"
    EXPORT=$(mktemp -d "$OUT/export.XXXXXX")
    git -C "$REPO" archive "$COMMIT" | tar -x -C "$EXPORT"
    for p in patches/ghc/corpus/observed/bundle.txt patches/ghc/jstg \
             patches/ghc/adapter; do
      test -e "$EXPORT/$p" || { echo "MISSING $p" >"$OUT/preflight.fail"; exit 2; }
    done
    # The patch comes from the EXPORT, which is the pinned immutable tree --
    # not from the mutable checkout, which may move between now and the run.
    cd "$EXPORT"
    case "$SEQ" in
      A) git apply oracle/0004/evidence/2026-09-08-r06-unmeasured/r06-swaptup.patch ;;
      B) git apply oracle/0004/evidence/2026-09-08-medium-r-withheld-fix/medium-r.patch ;;
    esac
    sh "$REPO/scripts/seq_$SEQ.sh" "$EXPORT" "$OUT" &
    DRIVER=$!
    echo "$DRIVER" > "$OUT/driver.pid"
    # watchdog: own session, excludes itself, one aggregate deadline
    python3 - "$DRIVER" 2400 30 "$OUT" <<'WD' &
    import os,sys,time,signal
    os.setsid()
    pid,dl,grace,out=int(sys.argv[1]),int(sys.argv[2]),int(sys.argv[3]),sys.argv[4]
    t0=time.time()
    while time.time()-t0 < dl:
        try: os.kill(pid,0)
        except OSError:
            open(out+"/watchdog.status","w").write("finished-before-deadline\n"); sys.exit(0)
        time.sleep(5)
    open(out+"/watchdog.status","w").write(f"DEADLINE {dl}s EXCEEDED\n")
    try: os.killpg(os.getpgid(pid),signal.SIGTERM)
    except OSError: pass
    time.sleep(grace)
    try: os.killpg(os.getpgid(pid),signal.SIGKILL)
    except OSError: pass
    open(out+"/watchdog.status","a").write("cancelled-by-timer\n")
    WD
    wait "$DRIVER"; echo "$?" > "$OUT/driver.exit"

Each `seq_*.sh` runs its invocations in order under
`nix develop -c`, writing `<name>.log` and `<name>.exit` per invocation.

