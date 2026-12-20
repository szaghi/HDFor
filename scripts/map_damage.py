#!/usr/bin/env python3
"""Map where a file written by the ranks of several nodes differs from the same file written right, and by whom.

Usage: python3 scripts/map_damage.py [--ranks-per-node N] [--rank RE] [--page BYTES] [--show N] REFERENCE DAMAGED
       python3 scripts/map_damage.py --pages [--ranks-per-node N] [--rank RE] [--page BYTES] [--show N] FILE

REFERENCE is the same file written right (the same program, the same ranks, on one node: HDFor writes the same bytes
wherever its ranks run); DAMAGED the one to look at. Both are compared page by page (--page, 4096 unless told). Each page
that differs is laid against the map of REFERENCE (scripts/walk.py --map): the blocks of metadata, written by rank 0, and the
data of each dataset, written by the rank that --rank finds in its name (a regular expression with one group, `proc(\\d+)`
unless told; a name without it counts as rank 0). Rank r runs on node r // --ranks-per-node (64 unless told). With
--meta-rank -1 the writer of the metadata is not known (parallel HDF5 spreads its metadata writes over the ranks): a page
of one node's data and metadata is then counted apart.

It prints, for the first --show pages that differ (20 unless told), the bytes that differ and what lies in the page, with
its writer and node; then the counts: pages that differ, those that hold the bytes of two nodes or more, those of one node
alone, and the structures that differ, by kind. A page of one node alone that differs is not explained by two nodes
sharing pages. Exit status 1 if the files differ.

With --pages there is one file, and nothing is compared: from its map alone, it prints the pages that hold the bytes of
ranks of two nodes or more (--ranks-per-node 1: of two ranks or more), the pages that an NFS client without a lock can
write back with a stale copy of another node's bytes (szaghi/HDFor#6), and exits with status 1 if there is one. The check
needs no race: a file written on one node shows them too.
"""

from __future__ import annotations

import argparse
import re
import sys
from collections import Counter
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from walk import Walker, WalkError, file_map  # noqa: E402

BLOCK = 1 << 24  # bytes compared at once


def writer_of(kind: str, name: str, pattern: re.Pattern[str], meta_rank: int = 0) -> int:
    """Return the rank that writes a structure: `meta_rank` the metadata (-1: not known), the owner the data (rank 0 if the
    name tells none)."""
    if kind == "meta":
        return meta_rank
    found = pattern.search(name)
    return int(found.group(1)) if found else 0


def pages_that_differ(reference: Path, damaged: Path, page: int) -> list[tuple[int, int, int, int]]:
    """Return the pages that differ: (number, first byte that differs, last, bytes that differ), bytes from 0."""
    out = []
    with open(reference, "rb") as a, open(damaged, "rb") as b:
        at = 0
        while True:
            x, y = a.read(BLOCK), b.read(BLOCK)
            if not x and not y:
                break
            if x != y:
                n = max(len(x), len(y))
                for start in range(0, n, page):
                    p, q = x[start : start + page], y[start : start + page]
                    if p == q:
                        continue
                    m = max(len(p), len(q))
                    p, q = p.ljust(m, b"\0"), q.ljust(m, b"\0")
                    bad = [i for i in range(m) if p[i] != q[i]]
                    out.append(((at + start) // page, at + start + bad[0], at + start + bad[-1], len(bad)))
            at += BLOCK
    return out


def shared_pages(layout: list[tuple[int, int, str, str, int]], page: int, per_node: int, show: int) -> int:
    """Print the pages that hold the bytes of two nodes or more (writer not known: counted apart); return their count."""
    writers: dict[int, set[int]] = {}
    inside: dict[int, list[tuple[int, int, str, str, int]]] = {}
    for s in layout:
        a, b = s[0], s[1]
        if b <= a:
            continue
        for p in {a // page, (b - 1) // page}:  # a page inside a structure holds it alone
            writers.setdefault(p, set()).add(s[4] // per_node if s[4] >= 0 else -1)
            inside.setdefault(p, []).append(s)
    shared = sorted(p for p, w in writers.items() if len(w - {-1}) > 1)
    for p in shared[:show]:
        print(f"page {p} at {p * page}:")
        for a, b, kind, name, rank in sorted(inside[p]):
            who = f"rank {rank} node {rank // per_node}" if rank >= 0 else "writer not known"
            print(f"    {kind} {name} [{a}, {b}) {who}")
    print(f"{len(shared):9d}  pages of two nodes or more, of {len(writers)} pages where a structure starts or ends")
    return len(shared)


def main() -> int:
    """Run the command line."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("reference", type=Path)
    parser.add_argument("damaged", type=Path, nargs="?")
    parser.add_argument("--pages", action="store_true", help="the pages of two nodes in one file, from its map alone")
    parser.add_argument("--ranks-per-node", type=int, default=64)
    parser.add_argument("--rank", default=r"proc(\d+)")
    parser.add_argument("--page", type=int, default=4096)
    parser.add_argument("--show", type=int, default=20)
    parser.add_argument("--meta-rank", type=int, default=0, help="the rank that writes the metadata, -1 if not known")
    args = parser.parse_args()
    pattern = re.compile(args.rank)
    walker = Walker(args.reference)
    try:
        walker.walk()
    except (WalkError, IndexError, RecursionError) as error:
        print(f"map_damage: the reference cannot be walked: {error}")
        return 2
    layout = [
        (a, a + n, kind, name, writer_of(kind, name, pattern, args.meta_rank)) for a, n, kind, name in file_map(walker)
    ]
    if args.pages:
        print(
            f"{args.reference}: {args.reference.stat().st_size} bytes, {len(layout)} structures, pages of {args.page}"
        )
        return 1 if shared_pages(layout, args.page, args.ranks_per_node, args.show) else 0
    if args.damaged is None:
        parser.error("DAMAGED is needed without --pages")
    sizes = (args.reference.stat().st_size, args.damaged.stat().st_size)
    print(
        f"reference {args.reference}: {sizes[0]} bytes, {len(layout)} structures; damaged {args.damaged}: {sizes[1]} bytes"
    )
    differ = pages_that_differ(args.reference, args.damaged, args.page)
    counts: Counter[str] = Counter()
    hit: Counter[str] = Counter()
    k = 0  # the first structure that may reach the pages ahead (the layout is by address)
    for shown, (number, first, last, bad) in enumerate(differ):
        start, end = number * args.page, (number + 1) * args.page
        while k < len(layout) and layout[k][1] <= start:
            k += 1
        inside = []
        for s in layout[k:]:
            if s[0] >= end:
                break
            if s[1] > start:
                inside.append(s)
        nodes = {s[4] // args.ranks_per_node for s in inside if s[4] >= 0}
        unknown = any(s[4] < 0 for s in inside)  # metadata of a writer not known
        counts["pages that differ"] += 1
        if len(nodes) > 1:
            counts["pages of two nodes or more"] += 1
        elif unknown:
            counts[f"pages of {'one node and ' if nodes else ''}metadata of a writer not known"] += 1
        else:
            counts[f"pages of {'one node alone' if nodes else 'no structure'}"] += 1
        touched = False
        for a, b, kind, name, rank in inside:
            if a <= last and b > first:
                hit[f"{kind} {re.sub(r'[0-9]+', '#', name) if kind == 'data' else name}"] += 1
                touched = True
        if not touched:
            hit["no structure (free space)"] += 1
        if shown < args.show:
            print(f"page {number} at {start}: {bad} bytes differ, {first}..{last}")
            for a, b, kind, name, rank in inside:
                mark = " <- differs" if a <= last and b > first else ""
                who = f"rank {rank} node {rank // args.ranks_per_node}" if rank >= 0 else "writer not known"
                print(f"    {kind} {name} [{a}, {b}) {who}{mark}")
    for key, n in counts.most_common():
        print(f"{n:9d}  {key}")
    for key, n in hit.most_common():
        print(f"{n:9d}  differ in {key}")
    return 1 if differ or sizes[0] != sizes[1] else 0


if __name__ == "__main__":
    sys.exit(main())
