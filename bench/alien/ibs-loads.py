"""Summarize user-mode IBS load samples from perf script on x86-64."""
import collections
import csv
import re
import sys

rows = collections.defaultdict(lambda: [0, 0])
for line in sys.stdin:
    if "|OP LOAD|" not in line:
        continue
    sample = re.search(r"\s(\d+)\s+([0-9a-f]+)\s+(.*?)\s*$", line)
    if not sample:
        raise ValueError(line)
    weight, ip, symbol = sample.groups()
    if int(ip, 16) >= 1 << 63:
        continue
    level = line.split("|LVL ", 1)[1].split("|", 1)[0]
    entry = rows[symbol, level]
    entry[0] += 1
    entry[1] += int(weight)

writer = csv.writer(sys.stdout, delimiter="\t", lineterminator="\n")
writer.writerow(["symbol_offset", "memory_level", "samples", "sum_latency_cycles"])
for (symbol, level), (count, cycles) in sorted(rows.items(), key=lambda row: -row[1][1]):
    writer.writerow([symbol, level, count, cycles])
