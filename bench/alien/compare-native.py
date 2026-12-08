"""Compare native compiler variants on full alien checks on one Linux core."""
import argparse
import csv
import os
from pathlib import Path
import re
from statistics import median

from measure import COUNTS, measurement_window, timed_check


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--inputs", choices=COUNTS, nargs="+", default=["init", "std"])
    parser.add_argument("--import-one", action="store_true",
                        help="import the complete file and check its first declaration")
    parser.add_argument("--exports", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--cpu", type=int, required=True)
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("programs", type=Path, nargs="+", help="control first, followed by candidates")
    args = parser.parse_args()
    names = [path.name for path in args.programs]
    if len(set(names)) != len(names) or len(names) < 2 or args.runs < 3:
        parser.error("use distinct binary names, at least two programs and at least three rounds")
    with measurement_window(args.output):
        compare(args, names)


def compare(args, names):
    programs = [path.resolve(strict=True) for path in args.programs]
    os.sched_setaffinity(0, {args.cpu})
    env = {**os.environ, "GC_THREADS": "0"}
    args.output.mkdir(parents=True, exist_ok=False)
    with (args.output / "runs.tsv").open("w", buffering=1) as table:
        writer = csv.writer(table, delimiter="\t", lineterminator="\n")
        writer.writerow(["round", "build", "input", "input_open_to_summary_s", "process_wall_s",
                         "peak_rss_kib", "import_s", "check_s"])
        for name in args.inputs:
            declarations, constants = (1, 3) if args.import_one else COUNTS[name]
            verdict = re.compile(rf"^checked {declarations} declarations \({constants} constants\), "
                                 r"0 failed; import ([\d.]+)s, check ([\d.]+)s$", re.M)
            path = args.exports.resolve() / (name + ".ndjson")
            for i in range(args.runs):
                # Reverse the order for each pair of rounds, then rotate the
                # control and first candidate for the next pair.
                order = list(programs)
                if i // 2 % 2 and len(order) > 2:
                    order[0], order[1] = order[1], order[0]
                if i % 2:
                    order.reverse()
                for program in order:
                    stem = f"{name}-{i + 1}-{program.name}"
                    log = args.output / (stem + ".log")
                    usage = args.output / (stem + ".time")
                    checker_args = ("--limit", "1") if args.import_one else ()
                    elapsed = timed_check(program, path, usage, log, env, checker_args)
                    result = verdict.search(log.read_text())
                    if not result:
                        raise RuntimeError(f"incomplete check in {log}")
                    writer.writerow([i + 1, program.name, name, f"{elapsed:.6f}",
                                     *usage.read_text().split(), *result.groups()])

    with (args.output / "runs.tsv").open() as raw:
        rows = list(csv.DictReader(raw, delimiter="\t"))
    fields = ["input_open_to_summary_s", "peak_rss_kib", "import_s", "check_s"]
    with (args.output / "medians.tsv").open("w") as out:
        writer = csv.writer(out, delimiter="\t", lineterminator="\n")
        writer.writerow(["input", "build", *("median_" + field for field in fields)])
        for name in args.inputs:
            for build in names:
                group = [r for r in rows if r["input"] == name and r["build"] == build]
                writer.writerow([name, build, *(median(float(r[f]) for r in group) for f in fields)])


if __name__ == "__main__":
    main()
