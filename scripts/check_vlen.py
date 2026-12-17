#!/usr/bin/env python3
"""Read, with h5py, the text that hdfor_test_vlen_text writes: of variable length as Python str, fixed in UTF-8 decoded.

Usage: check_vlen.py DIRECTORY      (run by the python of a judge: build/judges/h5py-<version>/bin/python)
"""

from __future__ import annotations

import sys
from pathlib import Path

import h5py

CAFE = "café"


def text(obj) -> object:  # noqa: ANN001
    """The value of a dataset or an attribute, its texts as str."""
    value = obj[()] if hasattr(obj, "id") and isinstance(obj, h5py.Dataset) else obj
    if isinstance(value, bytes):
        return value.decode()
    if hasattr(value, "tolist"):
        return [v.decode() if isinstance(v, bytes) else v for v in value.tolist()]
    return value


def main() -> int:
    """Compare what h5py reads with what was written."""
    failures = []
    with h5py.File(Path(sys.argv[1]) / "hdfor_written_vlen.h5", "r") as f:
        checks = {
            "scalar": (f["scalar"], "one text"),
            "words": (f["words"], ["alpha", "", "gamma", CAFE]),
            "long": (f["long"], "y" * 9000),
            "fixed": (f["fixed"], CAFE),
        }
        for name, (dataset, expected) in checks.items():
            if text(dataset) != expected:
                failures.append(f"{name}: {str(text(dataset))[:60]}")
        many = f["many"].asstr()[()]
        if len(many) != 70000 or many[0] != "text 1" or many[-1] != "text 70000":
            failures.append(f"many: {len(many)} texts, {many[0]} ... {many[-1]}")
        for name in ("scalar", "words", "many"):  # h5py's own reading of variable length: str, its encoding
            info = h5py.check_string_dtype(f[name].dtype)
            want = "utf-8" if name == "words" else "ascii"
            if info is None or info.length is not None or info.encoding != want:
                failures.append(f"{name}: dtype {f[name].dtype} {info}")
        info = h5py.check_string_dtype(f["fixed"].dtype)
        if info is None or info.length != 5 or info.encoding != "utf-8":
            failures.append(f"fixed: dtype {info}")
        if f.attrs["title"] != "a file of HDFor" or not isinstance(f.attrs["title"], str):
            failures.append(f"attribute title: {f.attrs['title']!r}")
        if list(f["words"].attrs["list"]) != ["alpha", "", "gamma"]:
            failures.append(f"attribute list: {f['words'].attrs['list']!r}")
        if f.attrs["fixed"] not in ("fixed, UTF-8", b"fixed, UTF-8"):
            failures.append(f"attribute fixed: {f.attrs['fixed']!r}")
    with h5py.File(Path(sys.argv[1]) / "hdfor_changed_vlen.h5", "r") as f:
        if text(f["added"]) != ["first", "second"] or f["words"].attrs["added"] != "added by HDFor":
            failures.append("the file changed: what HDFor added")
        if f.attrs["title"] != "a file of variable-length text" or len(f["many"]) != 3000:
            failures.append("the file changed: what h5py wrote")
    for failure in failures:
        print(f"FAILED: {failure}")
    print(f"check_vlen (h5py {h5py.__version__}): {'ok' if not failures else 'FAILED'}")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
