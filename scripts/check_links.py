#!/usr/bin/env python3
"""Resolve, with h5py or pyfive, the soft links that hdfor_test_links writes.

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
    for failure in failures:
        print(f"FAILED: {failure}")
    print(f"check_links ({reader.__name__}): {'ok' if not failures else 'FAILED'}")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
