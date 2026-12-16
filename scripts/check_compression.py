#!/usr/bin/env python3
"""Compare what HDFor compresses with what h5py makes of the same field: bytes, and speeds.

Usage: fobis build --mode tools-gnu && build/judges/h5py-3.16/bin/python scripts/check_compression.py [LIMIT]

The field is a smooth one of 16 MB (src/tools/hdfor_tool_compress.F90). h5py writes it with the same chunks, shuffle,
deflate of the same level and Fletcher-32. Exit status 1 if HDFor takes more than LIMIT per cent (default 2) above
h5py's bytes.
"""

from __future__ import annotations

import subprocess
import sys
import time
from pathlib import Path

import h5py
import numpy as np

ROOT = Path(__file__).resolve().parent.parent


def main() -> int:
    """Run the comparison."""
    limit = float(sys.argv[1]) if len(sys.argv) > 1 else 2.0
    ours, theirs = ROOT / "build" / "compressed.h5", ROOT / "build" / "compressed_h5py.h5"
    run = [str(ROOT / "exe-tools" / "hdfor_tool_compress"), str(ours)]
    speeds = {
        n: (float(w), float(r)) for n, w, r in (s.split() for s in subprocess.check_output(run, text=True).splitlines())
    }
    failed = False
    with h5py.File(ours) as f, h5py.File(theirs, "w") as g:
        data = f["none"][()]
        megabytes = data.nbytes * 1e-6
        print(f"none: written {speeds['none'][0]:.0f} MB/s, read {speeds['none'][1]:.0f} MB/s")
        for name in ("level1", "level6", "level9"):
            d = f[name]
            assert np.array_equal(d[()], data)
            start = time.perf_counter()
            e = g.create_dataset(
                name,
                data=data,
                chunks=d.chunks,
                shuffle=True,
                compression="gzip",
                compression_opts=int(name[-1]),
                fletcher32=True,
            )
            written = megabytes / (time.perf_counter() - start)
            start = time.perf_counter()
            e[()]
            read = megabytes / (time.perf_counter() - start)
            a, b = d.id.get_storage_size(), e.id.get_storage_size()
            more = 100 * (a / b - 1)
            failed |= more > limit
            print(
                f"{name}: {a / data.nbytes:.3f} of the data, {more:+.1f} % on h5py; "
                f"written {speeds[name][0]:.0f} MB/s (h5py {written:.0f}), read {speeds[name][1]:.0f} (h5py {read:.0f})"
            )
    ours.unlink()
    theirs.unlink()
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
