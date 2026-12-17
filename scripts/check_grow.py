#!/usr/bin/env python3
"""Check, with h5py, the files that hdfor_test_grow writes: the series written one step at a time equal to the array
written at once, the copy taken at step 500 equal to its first 500 steps.

Usage: check_grow.py DIRECTORY
"""

from __future__ import annotations

import sys
from pathlib import Path

import h5py
import numpy as np


def main() -> int:
    """Check the files in the directory given."""
    folder = Path(sys.argv[1])
    failures = []
    with h5py.File(folder / "hdfor_written_grow.h5", "r") as f:
        whole = f["series/at_once"][...]
        for name in ("plain", "packed"):
            d = f[f"series/{name}"]
            if d.maxshape != (None, 64, 64) or not np.array_equal(d[...], whole):
                failures.append(f"series/{name}: {d.shape}, {d.maxshape}")
        steps = f["series/steps"]
        if steps.maxshape != (None,) or not np.array_equal(steps[...], np.arange(1, 1001)):
            failures.append("series/steps")
    with h5py.File(folder / "hdfor_written_grow_at_500.h5", "r") as f:
        for name in ("plain", "packed"):
            if not np.array_equal(f[f"series/{name}"][...], whole[:500]):
                failures.append(f"at step 500: series/{name}")
        if not np.array_equal(f["series/steps"][...], np.arange(1, 501)):
            failures.append("at step 500: series/steps")
    for failure in failures:
        print(f"FAILED: {failure}")
    print(f"check_grow: {'ok' if not failures else 'FAILED'}")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
