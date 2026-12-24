#!/usr/bin/env python3
"""Check, with the HDF5 library (h5py), the dimension scales of files: each scale of each dimension of each dataset is attached as
the library sees it (`H5DSis_attached`, which reads the REFERENCE_LIST of the scale), and the REFERENCE_LIST of each scale lists
as many datasets as are attached to it. Used on the files HDFor writes or changes (szaghi/HDFor#4 4.2). And the attributes of
every object counted by the library (`H5Oget_info`, as h5py's `len(attrs)`) as many as it finds one by one: an object header
of version 2 without its attribute info message counts none.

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
        objects: list[object] = [f]
        f.visititems(lambda _name, obj: datasets.append(obj) if isinstance(obj, h5py.Dataset) else None)
        f.visititems(lambda _name, obj: objects.append(obj))
        for obj in objects:
            counted, found = h5py.h5o.get_info(obj.id).num_attrs, len(list(obj.attrs))
            if counted != found:
                wrong.append(f"{path}: {obj.name}: {counted} attributes counted, {found} found")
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
