"""Regenerate mariposa's SPSS reference outputs with IBM SPSS Statistics 32.

Runs every syntax file in tests/spss_reference/syntax/ (or the ones named on
the command line) headless through the Python interpreter that ships with
SPSS Statistics, and lets the OMS commands inside each file write the text
outputs to tests/spss_reference/outputs/.

Usage (from any directory; see tests/spss_reference/README.md):

    "/Applications/IBM SPSS Statistics/Resources/Python3/bin/python3" -I \
        tests/spss_reference/run_all_spss32.py [name ...]

    name    optional syntax file names (with or without .sps); default: all
    --oxml  also write every table of each file in full precision as
            oxml/<name>.xml.gz (OMS FORMAT=OXML, all tables except Notes)

Each syntax file runs in its own SPSS session (a child process of this
script). The syntax files use the maintainer's absolute repository path; the
script replaces it with the path of the repository it lives in, so the run
reads the data of, and writes the outputs into, this checkout. A session that
crashes (the SPSS JVM occasionally aborts with "JVMDUMP039I ... abort" on a
busy machine and then hangs; the runner ends such a session as soon as the
abort shows in its log), hangs or leaves an output file unwritten is retried.
"""

import gzip
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time

CANONICAL_ROOT = "/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa"
HERE = os.path.dirname(os.path.abspath(__file__))
REPO_ROOT = os.path.dirname(os.path.dirname(HERE))
SYNTAX_DIR = os.path.join(HERE, "syntax")
OXML_DIR = os.path.join(HERE, "oxml")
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


def add_oxml(text, oxml_path):
    """Capture every table of the run as OXML next to the file's own OMS.

    The syntax files end their text OMS with a bare OMSEND, which would also
    end the OXML request. Their untagged OMS commands therefore get the tag
    'mariposa_text' and the bare OMSEND ends only that tag."""
    lines = text.split("\n")
    out, block = [], None
    for line in lines:
        if block is None and re.match(r"^OMS\b(?!END)", line, flags=re.I):
            block = [line]
        elif block is not None:
            block.append(line)
        else:
            out.append(line)
            continue
        if block is not None and line.rstrip().endswith("."):
            cmd = "\n".join(block)
            if not re.search(r"/TAG\s*=", cmd, flags=re.I):
                cmd = cmd.rstrip()[:-1] + "\n  /TAG='mariposa_text'."
            out.append(cmd)
            block = None
    text = "\n".join(out)
    text = re.sub(r"^OMSEND\s*\.", "OMSEND TAG=['mariposa_text'].", text,
                  flags=re.I | re.M)
    head = ("OMS /SELECT TABLES /EXCEPTIF SUBTYPES=['Notes']\n"
            "  /DESTINATION FORMAT=OXML OUTFILE='%s'\n"
            "  /TAG='mariposa_oxml'.\n" % oxml_path)
    return head + text + "\nOMSEND TAG=['mariposa_oxml'].\n"


def output_files(text):
    return re.findall(r"OUTFILE\s*=\s*'([^']+)'", text, flags=re.I)


def run_child(args, log_path):
    with open(log_path, "w", encoding="utf-8") as log:
        proc = subprocess.Popen(
            [sys.executable, "-I", os.path.abspath(__file__)] + args,
            stdout=log, stderr=subprocess.STDOUT,
            cwd=tempfile.gettempdir(), start_new_session=True)
        # A JVM abort ("JVMDUMP039I ... abort") leaves the session hanging
        # without CPU use: watch the log and end the session at once instead
        # of waiting for the timeout.
        start = time.time()
        while proc.poll() is None:
            time.sleep(5)
            aborted = False
            try:
                with open(log_path, encoding="utf-8", errors="replace") as f:
                    aborted = "JVMDUMP039I" in f.read()
            except OSError:
                pass
            if aborted or time.time() - start > TIMEOUT_SECONDS:
                os.killpg(proc.pid, 9)  # this session only: python + its SPSS backend
                proc.wait()
                return False, "JVM abort" if aborted else "timeout"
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


def main(names, oxml=False):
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
        oxml_path = None
        if oxml:
            os.makedirs(OXML_DIR, exist_ok=True)
            oxml_path = os.path.join(log_dir, name[:-4] + ".xml")
            local = add_oxml(local, oxml_path)
            outs = outs + [oxml_path]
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
                if oxml_path:
                    gz = os.path.join(OXML_DIR, name[:-4] + ".xml.gz")
                    with open(oxml_path, "rb") as src, \
                            gzip.GzipFile(gz, "wb", mtime=0) as dst:
                        shutil.copyfileobj(src, dst)
                    outs = [o for o in outs if o != oxml_path]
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
        args = sys.argv[1:]
        main([a for a in args if a != "--oxml"], oxml="--oxml" in args)
