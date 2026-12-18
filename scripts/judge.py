#!/usr/bin/env python3
"""Read HDF5 files with several independent readers and compare what they find.

Usage: python3 scripts/judge.py [--expect-refused any|JUDGE] [--twin FILE] [--h5diff PATH] FILE...

The judges are h5py 3.11 (HDF5 1.14.2), h5py 3.16 (HDF5 2.0.0) and pyfive, which shares no code with the HDF5 library.
Each lives in its own virtual environment under build/judges, made at the first run (it needs the network then).
Every judge lists each file, reads every dataset and attribute, and reports names, shapes, kinds and the digest of the
values; the reports must be equal. What a judge cannot represent (variable-length data, compounds) is compared by name
only. A judge that raises, crashes or does not finish refuses the file.

None of them is trusted alone: those built on the HDF5 library read past the end of a malformed field, and accept or
refuse the same wrong file from one run to the next (docs/guide/testing.md).

With --expect-refused any every file must be refused by at least one judge (--expect-refused pyfive: by that one). Exit
status 1 when a file fails.
"""

from __future__ import annotations

import argparse
import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
VENVS = ROOT / "build" / "judges"
JUDGES = {
    "h5py-3.11": ["h5py==3.11.0", "numpy<2.3"],
    "h5py-3.16": ["h5py==3.16.0", "numpy"],
    "pyfive": ["pyfive==1.3.1", "numpy"],
}
TIMEOUT = 600

WORKER = r"""
import hashlib, json, sys, warnings
import numpy as np
try:
    import h5py as M
except ImportError:
    import pyfive as M

def value(data):
    a = np.asarray(data)
    if a.dtype.kind == "b":  # an enumeration of 1-byte integers, which pyfive gives as such
        a = a.astype("i1")
    if a.dtype.kind in "iuf":
        kind = f"{a.dtype.kind}{a.dtype.itemsize}"
        a = a.astype(a.dtype.newbyteorder("<"))
    elif a.dtype.kind == "S":
        # the two libraries trim the padding of fixed-length text differently: compare the text
        kind = "text"
        a = np.char.rstrip(np.char.rstrip(a, b"\0"), b" ")
        return [kind, list(a.shape), hashlib.sha256(repr(a.tolist()).encode()).hexdigest()[:16]]
    else:
        return ["other"]
    return [kind, list(a.shape), hashlib.sha256(a.tobytes()).hexdigest()[:16]]

def attributes(obj):
    out = {}
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        attrs = obj.attrs
        keys = sorted(attrs.keys())
    # pyfive does not represent some attributes (compounds): it warns and gives None; named, not compared, as h5py's
    unread = {str(w.message).split()[1] for w in caught if "type not implemented" in str(w.message)}
    for k in keys:
        v = attrs[k]
        if k in unread and v is None:
            out[k] = ["other"]
        elif isinstance(v, str):
            out[k] = ["text", [], hashlib.sha256(repr(v.rstrip(" \0").encode()).encode()).hexdigest()[:16]]
        elif type(v).__name__ == "Empty" or v is None:
            out[k] = ["null"]
        else:
            out[k] = value(v)
    return out

def is_text(obj):
    return getattr(obj.dtype, "kind", "O") == "O"

def walk(group, path, out):
    for name in sorted(group.keys()):
        full = f"{path}/{name}"
        if "virtual" in name:  # pyfive does not read them: named, not compared
            out[full] = ["other"]
            continue
        try:
            obj = group[name]
        except (KeyError, RuntimeError, RecursionError, TypeError, NotImplementedError) as error:
            text = str(error)
            missing = any(m in text for m in ("link traversal", "doesn't exist", "component not found"))
            if missing or isinstance(error, RecursionError):
                out[full] = ["dangling"]
            elif M.__name__ == "pyfive" and "'NoneType' has no len()" in text:
                out[full] = ["dataset", ["null"], {}]  # pyfive stops on a null dataspace
            elif isinstance(error, NotImplementedError):
                out[full] = ["dataset", ["other"], {}]  # wrong unless the other judges cannot represent it either
            else:
                raise
            continue
        if obj is None:
            out[full] = ["dangling"]
            continue
        if hasattr(obj, "keys"):
            out[full] = ["group", attributes(obj)]
            if full.count("/") < 12:
                walk(obj, full, out)
        elif hasattr(obj, "dtype") and hasattr(obj, "shape"):  # a datatype that is an object has no shape
            if obj.shape is None:
                v = ["null"]
            elif is_text(obj) or getattr(obj.dtype, "names", None):
                v = ["other"]
            else:
                v = value(obj[()])
            out[full] = ["dataset", v, attributes(obj)]
        else:
            out[full] = ["other"]

out = {}
f = M.File(sys.argv[1], "r")
out["/"] = ["group", attributes(f)]
walk(f, "", out)
json.dump(out, sys.stdout, sort_keys=True)
"""


def python_of(judge: str) -> Path:
    """Return the interpreter of a judge, making its environment when it does not exist."""
    home = VENVS / judge
    python = home / "bin" / "python"
    if not (home / "ready").exists():
        subprocess.run([sys.executable, "-m", "venv", str(home)], check=True)
        subprocess.run([str(python), "-m", "pip", "install", "-q", *JUDGES[judge]], check=True)
        (home / "ready").touch()
    return python


def ask(judge: str, path: Path) -> tuple[dict | None, str]:
    """Return what a judge reads in a file, or None and the reason of its refusal."""
    try:
        run = subprocess.run(
            [str(python_of(judge)), "-c", WORKER, str(path)],
            capture_output=True,
            text=True,
            timeout=TIMEOUT,
            check=False,
        )
    except subprocess.TimeoutExpired:
        return None, f"no answer in {TIMEOUT} s"
    if run.returncode != 0:
        last = run.stderr.strip().splitlines()[-1:] or [""]
        return None, f"exit status {run.returncode} {last[0][:140]}"
    return json.loads(run.stdout), ""


def differences(a: dict, b: dict) -> list[str]:
    """Return the paths whose reports differ, at most five."""
    paths = [p for p in sorted(set(a) | set(b)) if a.get(p) != b.get(p)]
    return [f"{p}: {a.get(p)} / {b.get(p)}" for p in paths[:5]]


def judge(path: Path, expect_refused: str | None, without: str | None) -> bool:
    """Ask every judge about one file, print the outcome and return whether it is the expected one."""
    reports = {j: ask(j, path) for j in JUDGES if j != without}
    refused = {j: why for j, (found, why) in reports.items() if found is None}
    if expect_refused is not None:
        good = bool(refused) if expect_refused == "any" else expect_refused in refused
        print(f"{'ok  ' if good else 'FAIL'} {path}: refused by {', '.join(refused) or 'nobody'}")
        return good
    problems = [f"{j} refuses it: {why}" for j, why in refused.items()]
    accepted = [(j, found) for j, (found, _) in reports.items() if found is not None]
    for j, found in accepted[1:]:
        problems += [f"{accepted[0][0]} / {j}: {d}" for d in differences(accepted[0][1], found)]
    count = len(accepted[0][1]) if accepted else 0
    print(f"{'FAIL' if problems else 'ok  '} {path}: {count} objects, {len(accepted)} of {len(reports)} judges")
    for p in problems:
        print(f"     {p}")
    return not problems


def main() -> int:
    """Run the command line."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("files", nargs="+", type=Path)
    parser.add_argument(
        "--expect-refused",
        metavar="JUDGE",
        choices=["any", *JUDGES],
        help="every file must be refused, by any judge or by this one",
    )
    parser.add_argument("--without", metavar="JUDGE", choices=[*JUDGES], help="leave out a judge that lacks a feature")
    parser.add_argument("--twin", type=Path, help="compare the one file given with this one, by h5diff")
    parser.add_argument("--h5diff", default="h5diff", help="the h5diff program")
    args = parser.parse_args()
    good = [judge(f, args.expect_refused, args.without) for f in args.files]
    if args.twin:
        command = [args.h5diff, str(args.files[0]), str(args.twin)]
        run = subprocess.run(command, capture_output=True, text=True, check=False)
        good.append(run.returncode == 0)
        print(f"{'ok  ' if good[-1] else 'FAIL'} h5diff {args.files[0]} {args.twin}: exit status {run.returncode}")
    print(f"judge: {sum(good)} of {len(good)} ok")
    return 0 if all(good) else 1


if __name__ == "__main__":
    sys.exit(main())
