#!/usr/bin/env python3
"""Read a file while HDFor writes it, as HDF5's SWMR reader (szaghi/HDFor#4 6.2): open it with `swmr=True`, then poll the
series that hdfor_tool_swmr_write grows: `refresh`, read whole, each row checked (step * 1000 + j). A poll that fails, or a
row not as written, is bad.

Usage: check_swmr_h5py.py FILE POLLS [PAUSE]      (PAUSE milliseconds between the polls, 2 by default; by a python with h5py)
"""

from __future__ import annotations

import sys
import time

import h5py
import numpy as np


def main() -> int:
    """Poll the file named."""
    path, polls = sys.argv[1], int(sys.argv[2])
    pause = float(sys.argv[3]) / 1000 if len(sys.argv) > 3 else 0.002
    while True:  # as soon as it is there, with its series
        try:
            f = h5py.File(path, "r", libver="latest", swmr=True)
            if "series" in f:
                break
            f.close()
        except OSError:
            pass
        time.sleep(0.01)
    d = f["series"]
    bad, seen, sizes = 0, 0, set()
    for poll in range(polls):
        try:
            d.refresh()
            rows = d[()]
            for k in range(rows.shape[0]):
                if not np.array_equal(rows[k], (k + 1) * 1000 + np.arange(1, 11)):
                    bad += 1
                    print(f"poll {poll}: row {k} not as written")
                    break
            seen = max(seen, rows.shape[0])
            sizes.add(rows.shape[0])
        except Exception as error:  # noqa: BLE001 - any failure of a poll is what this counts
            bad += 1
            print(f"poll {poll}: {error}")
        time.sleep(pause)
    f.close()
    print(f"h5py swmr reader (HDF5 {h5py.version.hdf5_version}): {polls} polls, {bad} bad, rows seen up to {seen}, "
          f"distinct sizes {len(sizes)}")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
