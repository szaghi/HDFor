#!/usr/bin/env python3
"""Resolve, with h5py or pyfive, the soft links that hdfor_test_links writes; with h5py, list its groups by creation.

Usage: check_links.py DIRECTORY      (run by the python of a judge: build/judges/<judge>/bin/python)
"""

from __future__ import annotations

import sys
from pathlib import Path

import numpy as np

try:
    import h5py as reader
except ImportError:
    import pyfive as reader


MADE = ["zeta", "alph", "mu", "beta", "omeg", "delt"]  # hdfor_test_links: names made in this order
LIBRARY = ["zeta", "alpha", "mu", "beta", "omega", "delta"]  # scripts/make_files.py
DENSE = [f"n{(37 * i) % 40:02d}" for i in range(40)]
ORDERS = {  # file: {group: its links in the order of creation}
    "hdfor_written_ordered.h5": {
        "/": ["compact", "dense"],
        "compact": [*MADE, "soft", "added"],
        "dense": [*DENSE, "sub", "added"],
        "dense/sub": ["inner"],
    },
    "hdfor_changed_ordered.h5": {
        "/": ["compact", "dense", "plain"],
        "compact": [*LIBRARY, "soft", "added"],
        "dense": [*DENSE, "added"],
    },
}


def by_creation(group) -> list[str]:  # noqa: ANN001
    """The names of a group, through its index by order of creation (h5py)."""
    names: list[str] = []
    group.id.links.iterate(lambda name: names.append(name.decode()), idx_type=reader.h5.INDEX_CRT_ORDER)
    return names


def main() -> int:
    """Read the datasets through the links of the file of the directory given."""
    failures = []
    f = reader.File(str(Path(sys.argv[1]) / "hdfor_written_links.h5"), "r")
    for path in ("links/absolute", "links/relative", "links/group/x", "deep/made/link", "links/later"):
        try:
            node = f
            for name in path.split("/"):  # one name at a time: pyfive does not go through a soft link inside a path
                node = node[name]
            if not np.array_equal(node[()], [1.0, 2.0, 3.0]):
                failures.append(f"{path}: other values")
        except (KeyError, ValueError, OSError) as exc:
            failures.append(f"{path}: {exc}")
    if reader.__name__ == "h5py":
        for name, groups in ORDERS.items():
            with reader.File(str(Path(sys.argv[1]) / name), "r") as g:
                for path, expected in groups.items():
                    if (found := by_creation(g[path])) != expected:
                        failures.append(f"{name}:{path} by creation: {found[:6]}... not {expected[:6]}...")
    for failure in failures:
        print(f"FAILED: {failure}")
    print(f"check_links ({reader.__name__}): {'ok' if not failures else 'FAILED'}")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
