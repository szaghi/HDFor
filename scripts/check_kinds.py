#!/usr/bin/env python3
"""Read, with h5py, the integers that hdfor_test_convert writes unsigned: uint8 to uint64, values as their bits say.

Usage: check_kinds.py DIRECTORY      (run by the python of a judge: build/judges/h5py-<version>/bin/python)
"""

from __future__ import annotations

import sys
from pathlib import Path

import h5py
import numpy as np

EXPECTED = {  # dataset: (dtype, values)
    "u8": ("uint8", [0, 127, 128, 255]),
    "u16": ("uint16", [0, 32767, 32768, 65535]),
    "u32": ("uint32", [0, 2147483647, 2147483648, 4294967295]),
    "u64": ("uint64", [0, 9223372036854775807, 9223372036854775808, 18446744073709551615]),
    "u8_scalar": ("uint8", 255),
    "u16_packed": ("uint16", [65536 - k for k in range(1, 1001)]),
    "u32_declared": ("uint32", [4294967295, 0, 1]),
    "signed": ("int32", [-1]),
}


def main() -> int:
    """Compare each dataset, and the attribute, with the values its bits stand for unsigned."""
    failures = []
    with h5py.File(Path(sys.argv[1]) / "hdfor_written_unsigned.h5", "r") as f:
        for name, (dtype, values) in EXPECTED.items():
            data = f[name][()]
            if data.dtype != np.dtype(dtype) or not np.array_equal(data, np.array(values, dtype=dtype)):
                failures.append(f"{name}: {data.dtype} {np.ravel(data)[:4]}, not {dtype} {np.ravel(values)[:4]}")
        attribute = f["u8"].attrs["u32"]
        if attribute.dtype != np.uint32 or not np.array_equal(attribute, [4294967295, 4294967294]):
            failures.append(f"attribute u32: {attribute.dtype} {attribute}")
    for failure in failures:
        print(f"FAILED: {failure}")
    print(f"check_kinds (h5py {h5py.__version__}): {'ok' if not failures else 'FAILED'}, {len(EXPECTED) + 1} objects")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
