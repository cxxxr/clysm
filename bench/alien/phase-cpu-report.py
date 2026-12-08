"""Attribute CPU sample bins to the symbols in a measured native executable."""
import argparse
from bisect import bisect_right
from collections import Counter
from pathlib import Path
import subprocess

import numpy as np


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary", type=Path)
    parser.add_argument("names", type=Path, help="names.txt from the matching stable Wasm translation")
    parser.add_argument("samples", type=Path)
    args = parser.parse_args()
    names = {}
    for line in args.names.read_text().splitlines():
        symbols, sep, name = line.partition(" /* ")
        if sep:
            for symbol in symbols.split():
                names[symbol] = name.removesuffix(" */")
    symbols = []
    for line in subprocess.check_output(["nm", "-n", args.binary], text=True).splitlines():
        fields = line.split()
        if len(fields) == 3 and fields[1] in ("T", "t", "W", "w"):
            symbols.append((int(fields[0], 16), names.get(fields[2], fields[2])))
    symbols.sort()
    addresses = [addr for addr, _ in symbols]
    phases = np.memmap(args.samples, dtype=np.uint32, mode="r").reshape(3, -1)
    for phase, counts in zip(("import", "snapshot", "check"), phases):
        totals = Counter()
        for slot in np.flatnonzero(counts):
            at = bisect_right(addresses, int(slot) * 16) - 1
            name = symbols[at][1] if at >= 0 and slot != len(counts)-1 else "outside main executable"
            totals[name] += int(counts[slot])
        total = sum(totals.values())
        if not total:
            raise ValueError(f"no samples for {phase}")
        print(phase, total)
        for name, count in totals.most_common(28):
            print(f"{count:8} {100*count/total:5.1f}% {name}")


if __name__ == "__main__":
    main()
