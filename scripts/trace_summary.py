#!/usr/bin/env python3
"""Summarise the lines of scripts/posix_trace.c: per file and per time it was opened by the ranks, what they did to it.

Usage: python3 scripts/trace_summary.py TRACE_DIRECTORY [--skip N] [--all]

Each opening of a file by the ranks (every rank's open and close of it, from the first open to the last close) is a cycle.
For each cycle: the ranks, the time from the first open to the last close, the slowest and the median close of a
descriptor (on NFS it writes back what the node holds), the writes (count, MB, the slowest rank's time in them, those
below 64 kB), and the truncates, syncs and locks. --skip drops the first N cycles of each file (warm-ups); only the files
whose name ends with .h5 are shown, unless --all (MPI-IO's own files: lock tests, shared pointers).
"""

from __future__ import annotations

import argparse
import statistics
from collections import defaultdict
from pathlib import Path

FIELDS = (
    "rank host file opened closed close_s writes bytes write_s write_max small reads read_s truncates truncate_s"
    " syncs sync_s locks lock_s"
).split()


def records(directory: Path) -> list[dict]:
    """Read every line of the trace files."""
    out = []
    for path in sorted(directory.glob("trace-*.txt")):
        for line in path.read_text().splitlines():
            values = line.split()
            if len(values) != len(FIELDS):
                continue
            r = dict(zip(FIELDS, values, strict=True))
            for k in FIELDS[3:]:
                r[k] = float(r[k])
            out.append(r)
    return out


def cycles(rows: list[dict]) -> list[list[dict]]:
    """Split the records of one file into the times the ranks opened it together."""
    groups: list[list[dict]] = []
    end = -1.0
    for r in sorted(rows, key=lambda r: r["opened"]):
        if not groups or r["opened"] > end:
            groups.append([])
        groups[-1].append(r)
        end = max(end, r["closed"])
    return groups


def main() -> None:
    """Print the table."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("directory", type=Path)
    parser.add_argument("--skip", type=int, default=0)
    parser.add_argument("--all", action="store_true", help="every file traced, MPI-IO's own too")
    args = parser.parse_args()
    by_file: dict[str, list[dict]] = defaultdict(list)
    for r in records(args.directory):
        if args.all or r["file"].endswith(".h5"):
            by_file[r["file"]].append(r)
    print(
        f"{'file':28} {'cycle':>5} {'ranks':>5} {'hosts':>5} {'span s':>8} {'close max':>9} {'close med':>9} "
        f"{'writes':>7} {'MB':>8} {'write s':>8} {'small':>6} {'trunc':>5} {'trunc s':>8} {'sync':>4} {'locks':>6} "
        f"{'lock s':>7} {'reads':>6}"
    )
    for name, rows in sorted(by_file.items()):
        for n, group in enumerate(cycles(rows)):
            if n < args.skip:
                continue
            closes = [r["close_s"] for r in group]
            span = max(r["closed"] for r in group) - min(r["opened"] for r in group)
            print(
                f"{name[:28]:28} {n:5d} {len(group):5d} {len({r['host'] for r in group}):5d} {span:8.3f} "
                f"{max(closes):9.4f} {statistics.median(closes):9.4f} {int(sum(r['writes'] for r in group)):7d} "
                f"{sum(r['bytes'] for r in group) / 1e6:8.1f} {max(r['write_s'] for r in group):8.4f} "
                f"{int(sum(r['small'] for r in group)):6d} {int(sum(r['truncates'] for r in group)):5d} "
                f"{max(r['truncate_s'] for r in group):8.4f} {int(sum(r['syncs'] for r in group)):4d} "
                f"{int(sum(r['locks'] for r in group)):6d} {max(r['lock_s'] for r in group):7.4f} "
                f"{int(sum(r['reads'] for r in group)):6d}"
            )


if __name__ == "__main__":
    main()
