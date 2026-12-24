#!/usr/bin/env python3
"""Check HDFor's walk of files against h5py (szaghi/HDFor#4, 6.3): `visit` lists the objects of `visititems` (H5Ovisit), in
its order, and `info` tells of each the address, the hard links, the attributes, the bytes stored and the offset of the data
that h5py tells (H5Oget_info, H5Dget_storage_size, H5Dget_offset).

Usage: check_visit.py --tool exe-tools/hdfor_tool_visit FILE [FILE ...]      (by a python with h5py)
"""

from __future__ import annotations

import argparse
import subprocess
import sys

import h5py

LAYOUTS = {h5py.h5d.COMPACT: "compact", h5py.h5d.CONTIGUOUS: "contiguous", h5py.h5d.CHUNKED: "chunked"}


def expected(path: str) -> tuple[list[str], dict[str, tuple]]:
    """Return the objects of a file as h5py visits them, and what h5py tells of each."""
    names: list[str] = []
    about: dict[str, tuple] = {}
    with h5py.File(path, "r") as f:

        def note(name: str, obj: object) -> None:
            full = "/" + name
            names.append(full)
            info = h5py.h5o.get_info(obj.id)
            storage, offset = None, None
            if isinstance(obj, h5py.Dataset):
                dcpl = obj.id.get_create_plist()
                layout = dcpl.get_layout()
                if layout in (h5py.h5d.COMPACT, h5py.h5d.CONTIGUOUS, h5py.h5d.CHUNKED) and dcpl.get_external_count() == 0:
                    storage = obj.id.get_storage_size()
                    offset = obj.id.get_offset()
            about[full] = (info.addr, info.rc, info.num_attrs, storage, -1 if offset is None else offset)

        f.visititems(note)
    return names, about


def check(tool: str, path: str) -> list[str]:
    """Return what HDFor tells otherwise than h5py of a file."""
    try:
        names, about = expected(path)
    except Exception as error:  # noqa: BLE001 - a file h5py cannot open is not compared
        return [] if "--strict" not in sys.argv else [f"{path}: h5py: {error}"]
    out = subprocess.run([tool, path], capture_output=True, text=True, check=False).stdout.splitlines()
    if not out or out[0].startswith("refused"):
        return [f"{path}: HDFor refuses it: {out[0] if out else 'no output'}"]
    rows = [line.split("\t") for line in out[1:]]
    got = [r[0] for r in rows]
    wrong = []
    if got != names:
        first = next((i for i, (a, b) in enumerate(zip(got, names)) if a != b), min(len(got), len(names)))
        wrong.append(f"{path}: visit lists {len(got)} objects, h5py {len(names)}; first difference at {first}: "
                     f"{got[first] if first < len(got) else '-'} / {names[first] if first < len(names) else '-'}")
    for r in rows:
        if len(r) < 8 or r[0] not in about:
            continue
        address, links, attrs, storage, offset = about[r[0]]
        mine = (int(r[2]), int(r[3]), int(r[4]))
        if mine != (address, links, attrs):
            wrong.append(f"{path}: {r[0]}: address, links, attributes {mine}, h5py {(address, links, attrs)}")
        if storage is not None and (int(r[6]), int(r[7])) != (storage, offset):
            wrong.append(f"{path}: {r[0]}: storage, offset {(int(r[6]), int(r[7]))}, h5py {(storage, offset)}")
    return wrong


def main() -> int:
    """Check the files named."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--tool", required=True)
    parser.add_argument("files", nargs="+")
    args = parser.parse_args()
    wrong = [w for path in args.files for w in check(args.tool, path)]
    for w in wrong[:50]:
        print(w)
    print(f"check_visit: {len(args.files)} files, {len(wrong)} problems")
    return 1 if wrong else 0


if __name__ == "__main__":
    sys.exit(main())
