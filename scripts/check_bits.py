#!/usr/bin/env python3
"""Check the n-bit and scale-offset datasets that HDFor writes (szaghi/HDFor#4 6.4): each, read by h5py, equals what h5py
reads of the same values written by the HDF5 library with the same filter, and the values HDFor wrote (integers exactly,
reals within half a unit of their last digit).

The library's twin of a scale-offset dataset of reals gets a fill value that no value rounds to: with the default fill value
(0) defined, the library writes every value that rounds to it as the fill value; HDFor declares no fill value, and keeps them.

Usage: check_bits.py FILE      (hdfor_written_bits.h5 of hdfor_test_filters, kept with HDFOR_TEST_OUTPUT; by a python with
                                h5py: build/judges/h5py-3.16/bin/python)
"""

from __future__ import annotations

import os
import sys
import tempfile

import h5py
import numpy as np

# dataset: (its values under /expected, n-bit bits, scale-offset factor, deflate level, decimal digits of reals)
DATASETS = {
    "nbit_i1_5": ("k1", 5, None, None, None),
    "nbit_i2_12": ("k2", 12, None, None, None),
    "nbit_u4_31": ("u4", 31, None, None, None),
    "nbit_i8_40_deflate": ("k8", 40, None, 4, None),
    "scaleoffset_i4": ("k4", None, 0, None, None),
    "scaleoffset_i8_bits": ("k8", None, 30, None, None),
    "scaleoffset_r8_3": ("x", None, 3, None, 3),
    "scaleoffset_r4_2_deflate": ("y", None, 2, 6, 2),
    "scaleoffset_r8_declared": ("z", None, 4, None, 4),
}


def twin(data: np.ndarray, nbit: int | None, scaleoffset: int | None, deflate: int | None) -> np.ndarray:
    """Return what h5py reads of values written by the library with a filter."""
    with tempfile.TemporaryDirectory() as tmp:
        path = os.path.join(tmp, "twin.h5")
        with h5py.File(path, "w") as g:
            if nbit:
                tid = h5py.h5t.py_create(data.dtype).copy()
                tid.set_precision(nbit)
                dcpl = h5py.h5p.create(h5py.h5p.DATASET_CREATE)
                dcpl.set_chunk(data.shape)
                dcpl.set_filter(h5py.h5z.FILTER_NBIT, h5py.h5z.FLAG_OPTIONAL)
                if deflate:
                    dcpl.set_deflate(deflate)
                ds = h5py.h5d.create(g.id, b"d", tid, h5py.h5s.create_simple(data.shape), dcpl=dcpl)
                ds.write(h5py.h5s.ALL, h5py.h5s.ALL, np.ascontiguousarray(data))
            else:
                fill = 1e30 if data.dtype.kind == "f" else None
                g.create_dataset("d", data=data, scaleoffset=scaleoffset, compression="gzip" if deflate else None,
                                 compression_opts=deflate, fillvalue=fill)
        with h5py.File(path, "r") as g:
            return g["d"][()]


def main() -> int:
    """Check the file named."""
    wrong = []
    with h5py.File(sys.argv[1], "r") as f:
        for name, (exp, nbit, so, deflate, digits) in DATASETS.items():
            mine = f[name][()]
            values = f["expected/" + exp][()]
            if not np.array_equal(mine, twin(values, nbit, so, deflate)):
                wrong.append(f"{name}: not as the library's own")
            if digits is None and not np.array_equal(mine, values):
                wrong.append(f"{name}: not the integers written")
            if digits is not None and np.max(np.abs(mine.astype("f8") - values.astype("f8"))) > 0.5 * 10.0**-digits * 1.001:
                wrong.append(f"{name}: further than half a unit of digit {digits}")
    for w in wrong:
        print(w)
    print(f"check_bits: {len(DATASETS)} datasets, {len(wrong)} problems (h5py {h5py.version.version}, "
          f"HDF5 {h5py.version.hdf5_version})")
    return 1 if wrong else 0


if __name__ == "__main__":
    sys.exit(main())
