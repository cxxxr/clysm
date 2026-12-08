"""Measure the full alien checkers on Linux. Run with --help for arguments."""
import argparse
import csv
from contextlib import contextmanager
import ctypes
import fcntl
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import selectors
import shlex
import statistics
import subprocess
import sys
import time

COUNTS = {"init": (58547, 59979), "std": (101146, 103885), "mathlib": (721845, 739167)}


@contextmanager
def measurement_window(output):
    """Serialize timing series that write beneath the same results directory."""
    output.parent.mkdir(parents=True, exist_ok=True)
    fd = os.open(output.parent, os.O_RDONLY | os.O_DIRECTORY)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX)
        yield
    finally:
        os.close(fd)


def digest(path):
    with path.open("rb") as source:
        return hashlib.file_digest(source, "sha256").hexdigest()


def timed_check(program, path, usage, log, env, checker_args=()):
    # Linux reports the first open of this exact input file. The benchmark
    # has exclusive use of the input during each measurement. The summary
    # arrives after the checker has produced every verdict.
    libc = ctypes.CDLL(None, use_errno=True)
    fd = libc.inotify_init1(os.O_NONBLOCK | os.O_CLOEXEC)
    if fd < 0:
        raise OSError(ctypes.get_errno(), "inotify_init1")
    start = end = None
    try:
        if libc.inotify_add_watch(fd, os.fsencode(path), 0x20) < 0:  # IN_OPEN
            raise OSError(ctypes.get_errno(), "inotify_add_watch", str(path))
        with selectors.DefaultSelector() as poll, log.open("wb") as out:
            poll.register(fd, selectors.EVENT_READ)
            cmd = ["/usr/bin/time", "-f", "%e %M", "-o", usage, program, path, *checker_args]
            with subprocess.Popen(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, env=env) as proc:
                poll.register(proc.stdout, selectors.EVENT_READ)
                pending = b""
                reading = True
                while reading:
                    for key, _ in poll.select():
                        now = time.monotonic_ns()
                        if key.fd == fd:
                            os.read(fd, 65536)
                            if start is None:
                                start = now
                        else:
                            chunk = os.read(key.fd, 65536)
                            if not chunk:
                                reading = False
                                continue
                            out.write(chunk)
                            lines = (pending + chunk).split(b"\n")
                            pending = lines.pop()
                            if any(line.startswith(b"checked ") for line in lines):
                                end = now
                if proc.wait():
                    raise RuntimeError(f"checker failed, see {log}")
        if start is None or end is None or end <= start:
            raise RuntimeError(f"incomplete timing interval, see {log}")
        return (end - start) / 1e9
    finally:
        os.close(fd)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    for name in ("clysm", "sbcl", "exports", "output"):
        p.add_argument("--" + name, required=True, type=Path)
    p.add_argument("--snapshot-port", action="store_true", help="record the additional snapshot.patch used at build time")
    p.add_argument("--cpu", type=int, required=True)
    p.add_argument("--runs", type=int, default=3)
    p.add_argument("--inputs", nargs="+", choices=COUNTS, default=list(COUNTS))
    args = p.parse_args()
    if args.runs < 3:
        p.error("at least three paired runs are required")
    with measurement_window(args.output):
        measure(args)


def measure(args):
    os.sched_setaffinity(0, {args.cpu})
    env = {**os.environ, "GC_THREADS": "0"}
    programs = {"sbcl": args.sbcl.resolve(), "clysm": args.clysm.resolve()}
    inputs = {name: args.exports.resolve() / (name + ".ndjson") for name in args.inputs}
    args.output.mkdir(parents=True, exist_ok=False)
    repo = Path(__file__).resolve().parents[2]
    revision = subprocess.check_output(["git", "-C", repo, "rev-parse", "HEAD"], text=True).strip()
    patch = subprocess.check_output(["git", "-C", repo, "diff", "HEAD", "--", "src", "runtime", "native"])
    (args.output / "clysm.diff").write_bytes(patch)
    metadata = {
        "command": shlex.join(sys.argv), "machine": platform.uname()._asdict(),
        "cpu": args.cpu, "clysm_base": revision, "alien_base": "13cd627417c91985ff593a705c3945602a09f19d",
        "port_patches": {name: digest(Path(__file__).with_name(name))
                         for name in (["13cd627.patch", "snapshot.patch"] if args.snapshot_port else ["13cd627.patch"])},
        "binaries": {k: [str(v), digest(v)] for k, v in programs.items()},
        "inputs": {k: [str(v), digest(v)] for k, v in inputs.items()},
        "environment": {k: v for k, v in env.items() if k.startswith("CLYSM_") or k in ("GC_THREADS", "SBCL_HOME")},
    }
    (args.output / "run.json").write_text(json.dumps(metadata, indent=2) + "\n")
    records = []
    with (args.output / "runs.tsv").open("w", buffering=1) as out:
        writer = csv.writer(out, delimiter="\t", lineterminator="\n")
        writer.writerow(["input", "round", "checker", "process_wall_s", "peak_rss_kib", "import_s", "check_s", "input_open_to_summary_s"])
        for name, path in inputs.items():
            for index in range(args.runs):
                order = ("clysm", "sbcl") if index % 2 else ("sbcl", "clysm")
                for checker in order:
                    prefix = args.output / f"{name}-{index + 1}-{checker}"
                    usage = prefix.with_suffix(".time")
                    log = prefix.with_suffix(".log")
                    interval = timed_check(programs[checker], path, usage, log, env)
                    result = re.search(r"^checked (\d+) declarations \((\d+) constants\), 0 failed; "
                                       r"import ([\d.]+)s, check ([\d.]+)s$", log.read_text(), re.M)
                    if not result or (int(result[1]), int(result[2])) != COUNTS[name]:
                        raise RuntimeError(f"incomplete check in {log}")
                    wall, rss = usage.read_text().split()
                    writer.writerow([name, index + 1, checker, wall, rss, result[3], result[4], f"{interval:.6f}"])
                    records.append((name, checker, float(wall), int(rss), interval))
    with (args.output / "medians.tsv").open("w") as out:
        writer = csv.writer(out, delimiter="\t", lineterminator="\n")
        writer.writerow(["input", "checker", "median_process_wall_s", "median_peak_rss_kib", "median_input_open_to_summary_s"])
        for name in inputs:
            for checker in programs:
                rows = [r for r in records if r[:2] == (name, checker)]
                writer.writerow([name, checker, statistics.median(r[2] for r in rows),
                                 statistics.median(r[3] for r in rows),
                                 statistics.median(r[4] for r in rows)])


if __name__ == "__main__":
    main()
