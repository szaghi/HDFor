#!/usr/bin/env python3
"""Check, with h5py or pyfive, the files that hdfor_test_links writes: soft links, groups by creation (h5py), copies.

Each copy is compared with its source: data and attributes with every reader; with h5py also the kind, the shape, what it can
grow to, its chunks, its filters and its fill value. In the copies of the files of the library the objects there before are
compared with those of the reference file.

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


MADE = ["zeta", "alph", "mu", "beta", "omeg", "delt"]  # hdfor_test_links: names made in this order
LIBRARY = ["zeta", "alpha", "mu", "beta", "omega", "delta"]  # scripts/make_files.py
DENSE = [f"n{(37 * i) % 40:02d}" for i in range(40)]
ORDERS = {  # file: {group: its links in the order of creation}
    "hdfor_written_ordered.h5": {
        "/": ["compact", "dense"],
        "compact": [*MADE, "soft", "added"],
        "dense": [*DENSE, "sub", "added"],
        "dense/sub": ["inner"],
    },
    "hdfor_written_ordered.h5.plain.h5": {  # one group made to keep the order, in a file that does not
        "assembly": MADE,
        "assembly/zeta": ["flat"],
    },
    "hdfor_changed_ordered.h5": {
        "/": ["compact", "dense", "plain"],
        "compact": [*LIBRARY, "soft", "added"],
        "dense": [*DENSE, "added"],
    },
}


def by_creation(group) -> list[str]:  # noqa: ANN001
    """The names of a group, through its index by order of creation (h5py)."""
    names: list[str] = []
    group.id.links.iterate(lambda name: names.append(name.decode()), idx_type=reader.h5.INDEX_CRT_ORDER)
    return names


LIBRARY_FILES = ["superblock0", "superblock3", "chunks_superblock0", "chunks_superblock3", "chunks_limits"]
REFERENCE = Path(__file__).resolve().parent.parent / "src" / "tests" / "files"
WRITTEN_COPIES = {  # hdfor_written_copies.h5: copy -> source
    **{f"copies/{name}": f"src/{name}" for name in ("plain", "packed", "series", "words", "one")},
    "copies/of/a/copy": "src/plain",
    "changed/plain": "src/plain",
    "changed/packed": "src/packed",
}


def node(f, path: str):  # noqa: ANN001, ANN201
    """An object, reached one name at a time (pyfive does not go through a soft link inside a path)."""
    for name in path.strip("/").split("/"):
        f = f[name]
    return f


ERRORS = (OSError, ValueError, TypeError, KeyError, RuntimeError, NotImplementedError)
SKIPPED = "skipped"  # a source the reader cannot read


def compare(f, copy: str, source: str) -> str:  # noqa: ANN001
    """What differs between a copy and its source, blank if nothing, SKIPPED if the reader cannot read the source."""
    try:
        b = node(f, source)
    except ERRORS:
        return SKIPPED
    try:
        a = node(f, copy)
    except ERRORS as exc:
        return f"not opened: {exc}"
    return same(a, b)


def equal(x, y) -> bool:  # noqa: ANN001
    """Two arrays are equal, NaN equal to NaN where there can be one."""
    try:
        return bool(np.array_equal(x, y, equal_nan=True))
    except TypeError:  # elements without NaN: text, records
        return bool(np.array_equal(x, y))


def same(a, b) -> str:  # noqa: ANN001
    """What differs between two datasets, blank if nothing."""
    try:
        y = b[()]
    except ERRORS:  # a source this reader cannot read (pyfive: layout 4, chunks never written): nothing to compare with
        return SKIPPED
    try:
        x = a[()]
    except ERRORS as exc:
        return f"not read: {exc}"
    if getattr(x, "dtype", None) != getattr(y, "dtype", None) or np.shape(x) != np.shape(y):
        return "other kind or shape"
    if not equal(x, y):
        return "other values"
    if sorted(a.attrs) != sorted(b.attrs):
        return f"other attributes: {sorted(a.attrs)} {sorted(b.attrs)}"
    for name in a.attrs:
        if not equal(np.asarray(a.attrs[name]), np.asarray(b.attrs[name])):
            return f"attribute {name}: other values"
    if reader.__name__ == "h5py":
        for prop in ("maxshape", "chunks", "compression", "compression_opts", "shuffle", "fletcher32", "fillvalue"):
            if getattr(a, prop) != getattr(b, prop):
                return f"other {prop}: {getattr(a, prop)} {getattr(b, prop)}"
    return ""


def datasets(f) -> list[str]:  # noqa: ANN001
    """The paths of the datasets of a file (h5py), soft links and the copies left out."""
    found: list[str] = []

    def visit(name: str, obj) -> None:  # noqa: ANN001
        if isinstance(obj, reader.Dataset) and not name.startswith("copies"):
            found.append(name)

    f.visititems(visit)
    return found


def check_copies(directory: Path, failures: list[str]) -> tuple[int, int]:
    """Compare every copy with its source, and the objects of the files of the library with the reference; return the copies
    compared and those whose source the reader cannot read."""
    checked = skipped = 0
    with reader.File(str(directory / "hdfor_written_copies.h5"), "r") as f:
        for copy, source in WRITTEN_COPIES.items():
            difference = compare(f, copy, source)
            skipped += difference == SKIPPED
            checked += difference != SKIPPED
            if difference and difference != SKIPPED:
                failures.append(f"hdfor_written_copies.h5:{copy}: {difference}")
    for label in LIBRARY_FILES:
        with reader.File(str(directory / f"hdfor_copied_{label}.h5"), "r") as f:
            for copy in f["copies"]:
                source = copy.replace("__", "/")
                difference = compare(f, f"copies/{copy}", source)
                skipped += difference == SKIPPED
                checked += difference != SKIPPED
                if difference and difference != SKIPPED:
                    failures.append(f"hdfor_copied_{label}.h5:{copy}: {difference}")
            if reader.__name__ == "h5py":
                with reader.File(str(REFERENCE / f"{label}.h5"), "r") as original:
                    for path in datasets(original):
                        if path.startswith(("outside", "refused")):
                            continue
                        if (difference := same(f[path], original[path])) and difference != SKIPPED:
                            failures.append(f"hdfor_copied_{label}.h5:{path} changed: {difference}")
    return checked, skipped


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
    if reader.__name__ == "h5py":
        for name, groups in ORDERS.items():
            with reader.File(str(Path(sys.argv[1]) / name), "r") as g:
                for path, expected in groups.items():
                    if (found := by_creation(g[path])) != expected:
                        failures.append(f"{name}:{path} by creation: {found[:6]}... not {expected[:6]}...")
    copies, skipped = check_copies(Path(sys.argv[1]), failures)
    for failure in failures:
        print(f"FAILED: {failure}")
    print(f"check_links ({reader.__name__}): {copies} copies compared with their sources, {skipped} not (sources it cannot read)")
    print(f"check_links ({reader.__name__}): {'ok' if not failures else 'FAILED'}")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
