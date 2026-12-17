#!/usr/bin/env python3
"""Check a file changed by hdfor_tool_change_killed and killed: it reads as after the last step printed, or one later.

Usage: check_killed_change.py CHANGED ORIGINAL LAST

The objects of the original are unchanged; /steps holds s00001 ... sNNNNN and the series 1 ... N, the root attribute
last_step is N, with N equal to LAST or LAST + 1 (no /steps and no attribute when N is 0).
"""

from __future__ import annotations

import sys

import h5py
import numpy as np


def main() -> int:
    """Check the file given."""
    changed, original, last = sys.argv[1], sys.argv[2], int(sys.argv[3])
    with h5py.File(changed, "r") as f, h5py.File(original, "r") as o:
        paths: list[str] = []
        o.visit(paths.append)
        for path in paths:
            if path not in f:
                print(f"FAILED: {path} is gone")
                return 1
            if isinstance(o[path], h5py.Dataset) and o[path].dtype.kind in "iuf":
                if not np.array_equal(o[path][()], f[path][()]):
                    print(f"FAILED: {path} changed")
                    return 1
        n = int(f.attrs.get("last_step", 0))
        steps = sorted(k for k in f["steps"] if len(k) == 6 and k[1:].isdigit()) if "steps" in f else []
        series = f["steps/series"][()] if "steps/series" in f else np.zeros(0)
        if n not in (last, last + 1):
            print(f"FAILED: last_step {n}, the last step printed {last}")
            return 1
        if steps != [f"s{i:05d}" for i in range(1, n + 1)] or not np.array_equal(series, np.arange(1, n + 1)):
            print(f"FAILED: {len(steps)} steps, series {series[-3:]}, last_step {n}")
            return 1
    print(f"ok: {n} steps")
    return 0


if __name__ == "__main__":
    sys.exit(main())
