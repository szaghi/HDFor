#!/usr/bin/env python3
"""Check, with h5py, the files that hdfor_test_slabs writes by boxes.

Usage: check_slabs.py DIRECTORY

Every element of a dataset of hdfor_written_slabs.h5 is a known function of its place (from 0, in the order of Fortran), the
same as in src/tests/hdfor_test_slabs.F90: the whole of each dataset, and 40 slices of it with steps, read by h5py, must equal
that function. In hdfor_written_slabs_large.h5, 20 columns of /field are checked the same way. h5py shows the dimensions of
Fortran reversed, the slowest first.
"""

from __future__ import annotations

import random
import sys
from pathlib import Path

import h5py
import numpy as np

VALUES = {
    "I1P": lambda p: (np.mod(p, 101) - 50).astype(np.int8),
    "I2P": lambda p: (np.mod(p * 7, 30011) - 15000).astype(np.int16),
    "I4P": lambda p: (p * 3 - 7).astype(np.int32),
    "I8P": lambda p: (p * 1000003).astype(np.int64),
    "R4P": lambda p: p.astype(np.float32) * np.float32(0.5),
    "R8P": lambda p: p.astype(np.float64) * 0.25 - 3.0,
}


def expected(kind: str, shape: tuple[int, ...]) -> np.ndarray:
    """The values of a dataset of a kind and of a shape (as h5py shows it): its places in the order of Fortran."""
    places = np.arange(int(np.prod(shape)), dtype=np.int64).reshape(shape)  # C order of the reversed shape is Fortran's
    return VALUES[kind](places)


def main() -> int:
    """Check the files in the directory given."""
    folder = Path(sys.argv[1])
    failures = 0
    checked = 0
    rng = random.Random(7)
    with h5py.File(folder / "hdfor_written_slabs.h5", "r") as f:
        for kind in VALUES:
            for name, dataset in f[kind].items():
                want = expected(kind, dataset.shape)
                got = dataset[...]
                checked += 1
                if got.dtype != want.dtype or not np.array_equal(got, want):
                    print(f"FAILED: /{kind}/{name}, whole")
                    failures += 1
                for _ in range(40):
                    box = []
                    for n in dataset.shape:
                        step = rng.randint(1, 3)
                        first = rng.randrange(n)
                        last = rng.randint(first, n - 1)
                        box.append(slice(first, last + 1, step))
                    checked += 1
                    if not np.array_equal(dataset[tuple(box)], want[tuple(box)]):
                        print(f"FAILED: /{kind}/{name}{box}")
                        failures += 1
    large = folder / "hdfor_written_slabs_large.h5"
    if large.exists():
        with h5py.File(large, "r") as f:
            field = f["field"]
            columns, rows = field.shape
            for column in rng.sample(range(columns), 20):
                want = np.sin((np.arange(rows, dtype=np.int64) + rows * column).astype(np.float64) * 1.0e-3)
                checked += 1
                if not np.array_equal(field[column, :], want):
                    print(f"FAILED: /field, column {column}")
                    failures += 1
    print(f"check_slabs: {'ok' if failures == 0 else 'FAILED'}, {checked - failures} of {checked} checks")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
