#!/usr/bin/env python3
"""Check, with the HDF5 library (h5py), the dimension scales of files: each scale of each dimension of each dataset is attached as
the library sees it (`H5DSis_attached`, which reads the REFERENCE_LIST of the scale), and the REFERENCE_LIST of each scale lists
as many datasets as are attached to it. Used on the files HDFor writes or changes (szaghi/HDFor#4 4.2).

Usage: check_attached.py FILE [FILE ...]      (by a python with h5py: build/judges/h5py-3.16/bin/python)
"""

from __future__ import annotations

import sys

import h5py


def check(path: str) -> list[str]:
    """Return what is wrong in a file."""
    wrong: list[str] = []
    attached: dict[str, int] = {}
    with h5py.File(path, "r") as f:
        datasets: list[h5py.Dataset] = []
        f.visititems(lambda _name, obj: datasets.append(obj) if isinstance(obj, h5py.Dataset) else None)
        for d in datasets:
            if "DIMENSION_LIST" not in d.attrs:
                continue
            for k in range(d.ndim):
                for s in d.dims[k].values():
                    if s.name is None:
                        wrong.append(f"{path}: {d.name} dimension {k}: a scale no path leads to")
                        continue
                    attached[s.name] = attached.get(s.name, 0) + 1
                    try:
                        is_attached = h5py.h5ds.is_attached(d.id, s.id, k)
                    except RuntimeError as error:
                        wrong.append(f"{path}: H5DSis_attached({d.name}, {s.name}, {k}) fails: {error}")
                        continue
                    if not is_attached:
                        wrong.append(f"{path}: H5DSis_attached({d.name}, {s.name}, {k}) is false")
        for scale, n in attached.items():
            listed = f[scale].attrs.get("REFERENCE_LIST")
            if listed is None or len(listed) != n:
                wrong.append(f"{path}: {scale}: REFERENCE_LIST of {0 if listed is None else len(listed)}, not {n}")
    return wrong


def main() -> int:
    """Check the files named."""
    wrong = [w for path in sys.argv[1:] for w in check(path)]
    for w in wrong:
        print(w)
    print(f"check_attached: {len(sys.argv) - 1} files, {len(wrong)} problems")
    return 1 if wrong else 0


if __name__ == "__main__":
    sys.exit(main())
