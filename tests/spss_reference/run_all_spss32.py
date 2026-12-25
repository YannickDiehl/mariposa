"""Regenerate mariposa's SPSS reference outputs with IBM SPSS Statistics 32.

Runs every syntax file in tests/spss_reference/syntax/ (or the ones named on
the command line) headless through the Python interpreter that ships with
SPSS Statistics, and lets the OMS commands inside each file write the text
outputs to tests/spss_reference/outputs/.

Usage (from any directory; see tests/spss_reference/README.md):

    "/Applications/IBM SPSS Statistics/Resources/Python3/bin/python3" -I \
        tests/spss_reference/run_all_spss32.py [name ...]

    name    optional syntax file names (with or without .sps); default: all

Each syntax file runs in its own SPSS session (a child process of this
script). The syntax files use the maintainer's absolute repository path; the
script replaces it with the path of the repository it lives in, so the run
reads the data of, and writes the outputs into, this checkout. A session that
crashes (the SPSS JVM occasionally aborts with "JVMDUMP039I ... abort" on a
busy machine), hangs or leaves an output file unwritten is retried.
"""

import os
import re
import subprocess
import sys
import tempfile
import time

CANONICAL_ROOT = "/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa"
HERE = os.path.dirname(os.path.abspath(__file__))
REPO_ROOT = os.path.dirname(os.path.dirname(HERE))
SYNTAX_DIR = os.path.join(HERE, "syntax")
OK_MARKER = "MARIPOSA-SPSS-RUN-OK"
TIMEOUT_SECONDS = 900
ATTEMPTS = 3


# ---------------------------------------------------------------------------
# Child mode: one SPSS session for one syntax file
# ---------------------------------------------------------------------------

def child(syntax_path, version_only=False):
    import spss  # only available in the interpreter bundled with SPSS

    spss.Submit("SET OLANG=ENGLISH DECIMAL=DOT.")
    if version_only:
        spss.Submit("SHOW VERSION.")
    else:
        try:
            spss.Submit("INSERT FILE='%s' SYNTAX=BATCH ERROR=CONTINUE." % syntax_path)
        except Exception as e:  # spss.SpssError: the INSERT itself failed
            print("SPSS error while running %s: %s" % (syntax_path, e))
        try:
            spss.Submit("OMSEND.")  # close any OMS request left open
        except Exception:
            pass
    spss.StopSPSS()
    print(OK_MARKER, flush=True)


# ---------------------------------------------------------------------------
# Parent mode
# ---------------------------------------------------------------------------

def localise(text):
    """Point the maintainer's absolute paths at this checkout."""
    return text.replace(CANONICAL_ROOT, REPO_ROOT)


def canonicalise(path):
    """Write the maintainer's path back into an output (SPSS prints the data
    file path when GET FILE switches datasets), so that a run from another
    checkout gives the same files. Paths wrapped across lines by narrow
    tables (only in Notes tables, which most syntax files exclude) stay."""
    if REPO_ROOT == CANONICAL_ROOT:
        return
    with open(path, encoding="utf-8-sig") as f:
        text = f.read()
    if REPO_ROOT in text:
        with open(path, "w", encoding="utf-8-sig") as f:
            f.write(text.replace(REPO_ROOT, CANONICAL_ROOT))


def output_files(text):
    return re.findall(r"OUTFILE\s*=\s*'([^']+)'", text, flags=re.I)


def run_child(args, log_path):
    with open(log_path, "w", encoding="utf-8") as log:
        proc = subprocess.Popen(
            [sys.executable, "-I", os.path.abspath(__file__)] + args,
            stdout=log, stderr=subprocess.STDOUT,
            cwd=tempfile.gettempdir(), start_new_session=True)
        try:
            proc.wait(timeout=TIMEOUT_SECONDS)
        except subprocess.TimeoutExpired:
            os.killpg(proc.pid, 9)  # this session only: python + its SPSS backend
            proc.wait()
            return False, "timeout"
    out = open(log_path, encoding="utf-8", errors="replace").read()
    if OK_MARKER not in out:
        return False, "session aborted (exit code %s)" % proc.returncode
    return True, out


def spss_version(log_dir):
    ok, out = run_child(["--version"], os.path.join(log_dir, "version.log"))
    if not ok:
        return "unknown (%s)" % out
    m = re.search(r"statistics\w*\s*\|?\s*([0-9][0-9.]+)", out, flags=re.I)
    return m.group(1) if m else "unknown (see %s)" % os.path.join(log_dir, "version.log")


def main(names):
    files = sorted(f for f in os.listdir(SYNTAX_DIR) if f.endswith(".sps"))
    if names:
        wanted = [n if n.endswith(".sps") else n + ".sps" for n in names]
        missing = [w for w in wanted if w not in files]
        if missing:
            sys.exit("Unknown syntax file(s): " + ", ".join(missing))
        files = wanted

    log_dir = tempfile.mkdtemp(prefix="mariposa_spss32_")
    print("Repository:   ", REPO_ROOT)
    print("SPSS version: ", spss_version(log_dir), flush=True)
    print("Logs:         ", log_dir, flush=True)

    failures = []
    for name in files:
        text = open(os.path.join(SYNTAX_DIR, name), encoding="utf-8-sig").read()
        local = localise(text)
        outs = output_files(local)
        tmp = os.path.join(log_dir, name)
        with open(tmp, "w", encoding="utf-8") as f:
            f.write(local)
        log_path = os.path.join(log_dir, name[:-4] + ".log")

        for attempt in range(1, ATTEMPTS + 1):
            start = time.time()
            ok, info = run_child(["--child", tmp], log_path)
            stale = [o for o in outs
                     if not os.path.exists(o) or os.path.getmtime(o) < start]
            if ok and not stale:
                for o in outs:
                    canonicalise(o)
                errors = len(re.findall(r"^>?Error #", info, flags=re.M))
                note = "" if not errors else "  (%d SPSS error message(s), see %s)" % (errors, log_path)
                print("OK    %-34s %5.0fs  %s%s" % (name, time.time() - start,
                      ", ".join(os.path.basename(o) for o in outs), note), flush=True)
                break
            reason = info if not ok else "not written: " + ", ".join(stale)
            print("RETRY %-34s attempt %d failed: %s" % (name, attempt, reason), flush=True)
        else:
            failures.append(name)

    if failures:
        print("FAILED:", ", ".join(failures))
        sys.exit(1)
    print("All %d syntax files ran." % len(files))


if __name__ == "__main__":
    if len(sys.argv) >= 2 and sys.argv[1] == "--child":
        child(sys.argv[2])
    elif len(sys.argv) >= 2 and sys.argv[1] == "--version":
        child(None, version_only=True)
    else:
        main(sys.argv[1:])
