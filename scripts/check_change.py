#!/usr/bin/env python3
"""Check, with h5py, the files that hdfor_test_change changes: every object of the original unchanged, the additions there.

Usage: check_change.py DIRECTORY

For each pair hdfor_original_<label>.h5 / hdfor_changed_<label>.h5 in the directory, every link of the original (hard and soft,
at any depth) is in the changed file and leads to the same thing: a dataset with the same type, shape and values (those h5py
cannot read are compared by type and shape), a group, a soft link to the same path; every attribute has the same value. Then the
additions of the test (attributes too, one replaced): /added/deep/x (1.5, 3, ..., 15) with its attribute unit = "m", /added/after_flush = 42, and the dataset
added in a group there before, [1, 2, 3].
"""

from __future__ import annotations

import sys
from pathlib import Path

import h5py
import numpy as np


ADDED = {  # the dataset added in a group there before, as src/tests/hdfor_test_change.F90 adds it
    "superblock0": "links/added",
    "superblock2": "groups/n1000/added",
    "superblock3": "links/added",
    "chunks_superblock0": "plain/added",
    "chunks_limits": "added_here",
    "tree": "tree/a/added",
    "dense": "many/added",
    "compressed": "added_here",
    "grows": "added_here",
    "text": "added_here",
}


CHANGED = {  # the group and the object that get an attribute
    "superblock0": ("links", "kinds/le/R8P_1"),
    "superblock2": ("groups/n1000", "many_attributes"),
    "superblock3": ("links", "many_attributes"),
    "chunks_superblock0": ("plain", "plain/R8P_2"),
    "chunks_limits": ("/", "array"),
    "tree": ("tree/a", "tree/a/x"),
    "dense": ("many", "many/d001"),
    "compressed": ("/", "packed"),
    "grows": ("/", "series"),
    "text": ("/", "words"),
}


def same(a: object, b: object) -> bool:
    """Return true if two values read by h5py are equal."""
    try:
        return bool(np.array_equal(np.asarray(a), np.asarray(b), equal_nan=True))
    except TypeError:
        return bool(np.array_equal(np.asarray(a), np.asarray(b)))


def compare(original: h5py.File, changed: h5py.File) -> list[str]:
    """Return what differs between the objects of the original and those of the changed file."""
    failures: list[str] = []
    paths: list[str] = []
    original.visit_links(paths.append)
    for path in paths:
        link = original.get(path, getlink=True)
        other = changed.get(path, getlink=True)
        if other is None or type(link) is not type(other):
            failures.append(f"{path}: link {type(link).__name__} became {type(other).__name__}")
            continue
        if isinstance(link, h5py.SoftLink):
            if link.path != other.path:
                failures.append(f"{path}: soft link to {link.path} became {other.path}")
            continue
        a, b = original[path], changed[path]
        if isinstance(a, h5py.Dataset) and path == "series" and a.shape == (10, 3):  # grown by the test: 5 steps more
            if b.shape != (15, 3) or not same(b[:10], a[()]) or not same(b[10:], np.outer(np.arange(11, 16), [1, 2, 3])):
                failures.append(f"{path}: grown {b.shape}")
        elif isinstance(a, h5py.Dataset):
            if a.dtype != b.dtype or a.shape != b.shape:
                failures.append(f"{path}: {a.dtype} {a.shape} became {b.dtype} {b.shape}")
                continue
            try:
                va = a[()]
            except (OSError, TypeError, ValueError):
                va = None
            if va is not None and not same(va, b[()]):
                failures.append(f"{path}: other values")
        elif not isinstance(b, h5py.Group):
            failures.append(f"{path}: a group became {type(b).__name__}")
        for name, value in a.attrs.items():
            if (path, name) == ("words", "note"):  # replaced by the test
                continue
            if name not in b.attrs or not same(value, b.attrs[name]):
                failures.append(f"{path}: attribute {name}")
    return failures


def main() -> int:
    """Check every pair of the directory given."""
    folder = Path(sys.argv[1])
    failures: list[str] = []
    pairs = sorted(folder.glob("hdfor_original_*.h5"))
    for original_path in pairs:
        label = original_path.name[len("hdfor_original_") : -3]
        changed_path = folder / f"hdfor_changed_{label}.h5"
        with h5py.File(original_path, "r") as original, h5py.File(changed_path, "r") as changed:
            failures += [f"{label}: {failure}" for failure in compare(original, changed)]
            x = changed["added/deep/x"]
            if not same(x[()], 1.5 * np.arange(1, 11)) or x.attrs["unit"] != b"m":
                failures.append(f"{label}: /added/deep/x")
            if changed["added/after_flush"][()] != 42:
                failures.append(f"{label}: /added/after_flush")
            group, target = CHANGED[label]
            if changed[group].attrs.get("added_note") != b"a group changed":
                failures.append(f"{label}: the attribute added to {group}")
            if not same(changed[target].attrs.get("added_numbers"), [7, 8]):
                failures.append(f"{label}: the attribute added to {target}")
            if label == "text" and changed["words"].attrs["note"] != b"changed":
                failures.append(f"{label}: the attribute replaced")
            added = ADDED[label]
            if added not in changed or not same(changed[added][()], [1, 2, 3]):
                failures.append(f"{label}: {added}, the dataset added in a group there before")
    for failure in failures:
        print(f"FAILED: {failure}")
    print(f"check_change: {'ok' if not failures else 'FAILED'}, {len(pairs)} files")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
