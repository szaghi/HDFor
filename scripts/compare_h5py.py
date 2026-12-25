#!/usr/bin/env python3
"""Compare every dataset of many HDF5 files, read by HDFor and by h5py, bit by bit.

Usage: build/judges/h5py-3.16/bin/python scripts/compare_h5py.py [--tool PROGRAM] [--jobs N] [--scratch DIR] PATH...

PATH is a file or a directory, searched for *.h5 (and the *.nc, *.vtkhdf and *.jld2 of the corpus, which are HDF5 files). PROGRAM is hdfor_tool_dump, built by `fobis build --mode tools-gnu`
(or tools-nvf, tools-intel) into exe-tools/. A dataset that HDFor refuses is counted apart, with the reason; the equal
ones and the refused ones must add up to h5py's. A dataset of a kind the tool does not write out (text, compound,
complex...) is read by HDFor and counted as read, not compared. Datasets are matched by object, not by path: links that
make a loop give one dataset several paths, and HDFor and h5py break loops at different places. A file that HDFor refuses
whole is counted with those h5py does not open if h5py does not open or list it either, and with the refused datasets if
HDFor names a feature outside its contract. Exit status 1 if a dataset differs or is missing, or if HDFor finds damage in a
file where h5py reads datasets.
"""

from __future__ import annotations

import argparse
import os
import subprocess
import sys
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from functools import partial
from pathlib import Path

import h5py
import numpy as np

try:  # the filters of the plugins (zstd, Blosc...), for h5py to read what HDFor is compared with
    import hdf5plugin  # noqa: F401
except ImportError:
    pass

ROOT = Path(__file__).resolve().parent.parent
SECONDS = 600
LARGEST = 4 << 30  # bytes of a dataset: above it h5py would fill the memory with the zeros of a sparse file
SUFFIXES = (".h5", ".nc", ".vtkhdf", ".jld2")  # files searched for in a directory
KINDS = {"R8P": "<f8", "R4P": "<f4", "I8P": "<i8", "I4P": "<i4", "I2P": "<i2", "I1P": "|i1"}


def datasets(group: h5py.Group, path: str = "", above: frozenset[int] = frozenset()) -> dict[str, h5py.Dataset]:
    """Return the datasets of a group and of those below it, by path, links that lead nowhere left out, and a group that
    holds itself (a link to a group above, by hard or soft link) not entered again."""
    out: dict[str, h5py.Dataset] = {}
    above = above | {hash(group.id)}
    for name in group:
        if isinstance(group.get(name, getlink=True), h5py.ExternalLink):
            continue  # the object of another file: compared with that file
        try:
            obj = group[name]
        except (KeyError, RuntimeError):
            continue
        if isinstance(obj, h5py.Group):
            if hash(obj.id) not in above:
                out.update(datasets(obj, f"{path}/{name}", above))
        elif isinstance(obj, h5py.Dataset):
            out[f"{path}/{name}"] = obj
    return out


def _dataset(f: h5py.File, name: str) -> h5py.Dataset | None:
    """Return the dataset h5py finds at a path, or None: not through an external link, whose object is compared with its
    own file (as datasets() leaves it out)."""
    try:
        if isinstance(f.get(name, getlink=True), h5py.ExternalLink):
            return None
        found = f.get(name)
    except (KeyError, RuntimeError, OSError, ValueError):
        return None
    return found if isinstance(found, h5py.Dataset) else None


UNOPENED = "(a file h5py does not open or list)"  # the key of such files among the reasons, taken out before printing


def compare(path: Path, tool: Path, scratch: Path) -> tuple[int, Counter[str], list[str]]:
    """Return the datasets found equal, the reasons of the refusals, and the problems of one file."""
    raw = scratch / f"hdfor_dump.{os.getpid()}"
    command = [str(tool), str(path), str(raw)]
    try:
        run = subprocess.run(command, capture_output=True, encoding="latin-1", timeout=SECONDS, check=False)
    except subprocess.TimeoutExpired:
        return 0, Counter(), [f"{path}: above {SECONDS} s"]
    if run.returncode != 0:  # HDFor refuses the file whole: a problem only if h5py finds datasets in it
        raw.unlink(missing_ok=True)
        message = run.stdout.strip().splitlines()[-1][-200:] if run.stdout.strip() else run.stderr.strip()[-200:]
        try:
            with h5py.File(path, "r") as f:
                theirs = datasets(f)
        except (OSError, RuntimeError, KeyError, TypeError, ValueError):
            return 0, Counter({UNOPENED: 1}), []
        if not theirs:
            return 0, Counter({f"a file without datasets for h5py: {message}": 1}), []
        if not message.startswith("damaged"):  # a feature outside the contract, refused by name: its datasets are refused
            return 0, Counter({f"the file: {message}": len(theirs)}), []
        return 0, Counter(), [f"{path}: refused whole as damaged ({len(theirs)} datasets for h5py): {message}"]
    equal, refused, problems = 0, Counter(), []
    try:
        f = h5py.File(path, "r")
    except OSError:  # h5py refuses the file whole (truncated, damaged on purpose): nothing to compare it with
        raw.unlink(missing_ok=True)
        return 0, Counter({UNOPENED: 1}), []
    with f, open(raw, "rb") as data:
        try:
            theirs = datasets(f)
        except (OSError, RuntimeError, KeyError, TypeError, ValueError):  # h5py cannot list it (an unknown link type...)
            raw.unlink(missing_ok=True)
            return 0, Counter({UNOPENED: 1}), []
        ours: set[int] = set()  # the objects HDFor told, by identity: loops of links give one object several paths
        for line in run.stdout.splitlines():
            kind, dims, name = line.split("\t")
            if name not in theirs:  # a path h5py's walk did not take (a loop broken elsewhere): h5py follows it too
                found = _dataset(f, name)
                if found is not None:
                    theirs[name] = found
            if kind == "refused":
                if name in theirs:
                    reason = dims if not dims.startswith("kind ") else f"read, not compared ({dims})"
                    refused[reason] += 1
                    ours.add(hash(theirs[name].id))
                continue
            if name in theirs:
                ours.add(hash(theirs[name].id))
            shape = None if dims == "null" else tuple(int(d) for d in dims.split())
            n = 0 if shape is None else int(np.prod(shape, dtype=int)) * np.dtype(KINDS[kind]).itemsize
            a = data.read(n)
            d = theirs.get(name)
            if n > LARGEST:
                problems.append(f"{path}: {name} is too large to compare")
                break
            if d is not None:
                try:
                    d.dtype
                except TypeError:  # h5py has no NumPy type for it (a time datatype...)
                    refused["read, not compared (h5py does not read it)"] += 1
                    continue
            if d is None:
                problems.append(f"{path}: {name} is not in h5py's list")
            elif _shape(d) != shape or _kind(d.dtype) != np.dtype(KINDS[kind]):
                problems.append(f"{path}: {name} is {kind} {shape}, for h5py {d.dtype} {d.shape}")
            else:
                try:
                    theirs_bytes = None if shape is None else _bytes(_values(d), KINDS[kind])
                except (OSError, RuntimeError, TypeError, ValueError):  # h5py does not read it (raw data elsewhere...)
                    refused["read, not compared (h5py does not read it)"] += 1
                    continue
                if theirs_bytes is not None and theirs_bytes != a:
                    problems.append(f"{path}: {name} differs")
                else:
                    equal += 1
        problems += [f"{path}: {name} is missing" for name, d in theirs.items() if hash(d.id) not in ours]
    raw.unlink()
    return equal, refused, problems


def _values(d: h5py.Dataset) -> np.ndarray:
    """Return the values of a dataset as h5py reads them; opaque data as they are in the file, through the file's own
    datatype (h5py has no conversion for an opaque type of another tag)."""
    dtype = _element(d.dtype)[0]
    if d.dtype.kind == "V" and d.dtype.names is None and d.dtype.subdtype is None and dtype == np.dtype("i1"):
        values = np.empty(d.shape, dtype=d.dtype)
        d.id.read(h5py.h5s.ALL, h5py.h5s.ALL, values, mtype=d.id.get_type())
        return values
    return np.asarray(d[()])


def _bytes(values: np.ndarray, kind: str) -> bytes:
    """Return the bytes of h5py's values in HDFor's kind: opaque data as they are."""
    if values.dtype.kind == "V" and values.dtype.names is None:
        return values.tobytes()
    return values.astype(kind).tobytes()


def _element(dtype: np.dtype) -> tuple[np.dtype, tuple[int, ...]]:
    """Return the number an element of h5py's dtype is made of, and the dimensions it makes: those of an array element,
    arrays of arrays the outer first; the bytes of opaque data."""
    dims: tuple[int, ...] = ()
    while dtype.subdtype is not None:
        dtype, more = dtype.subdtype
        dims += more
    if dtype.kind == "V" and dtype.names is None:
        return np.dtype("i1"), (*dims, dtype.itemsize)
    return dtype, dims


def _shape(d: h5py.Dataset) -> tuple[int, ...] | None:
    """Return the shape HDFor gives a dataset: that of h5py, then the dimensions the numbers of an element make (HDFor
    reads them as more dimensions, the fastest ones); None for a dataset without a shape."""
    return None if d.shape is None else d.shape + _element(d.dtype)[1]


def _kind(dtype: np.dtype) -> np.dtype:
    """Return the kind HDFor gives a dataset of h5py's dtype: the numbers of an element, little-endian; a boolean, h5py's
    enumeration of 1-byte integers, as those integers; opaque data as bytes."""
    dtype = _element(dtype)[0]
    return np.dtype("i1") if dtype.kind == "b" else dtype.newbyteorder("<")


def main() -> int:
    """Run the command line."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("paths", nargs="+", type=Path)
    parser.add_argument("--tool", type=Path, default=ROOT / "exe-tools" / "hdfor_tool_dump")
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--scratch", type=Path, default=ROOT / "build")
    parser.add_argument("--all", action="store_true", help="print every problem, not the first 20")
    args = parser.parse_args()
    files = [f for p in args.paths for f in (sorted(g for x in SUFFIXES for g in p.rglob(f"*{x}")) if p.is_dir() else [p])]
    work = partial(compare, tool=args.tool.resolve(), scratch=args.scratch)
    equal, refused, problems = 0, Counter(), []
    with ProcessPoolExecutor(args.jobs) as pool:
        for e, r, p in pool.map(work, files):
            equal += e
            refused += r
            problems += p
    for p in problems[: None if args.all else 20]:
        print(f"FAIL {p}")
    unopened = refused.pop(UNOPENED, 0)
    read = {k: v for k, v in refused.items() if k.startswith("read, not compared")}
    refused = Counter({k: v for k, v in refused.items() if k not in read})
    for reason, n in sorted(read.items(), key=lambda kv: -kv[1]):
        print(f"{n:9d}  {reason}")
    for reason, n in refused.most_common():
        print(f"{n:9d}  refused: {reason}")
    print(f"compare: {len(files)} files ({unopened} that h5py does not open or list), {equal} datasets equal, {sum(read.values())} read not compared, "
          f"{sum(refused.values())} refused", end=", ")
    print(f"{len(problems)} problems")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
