#!/usr/bin/env python3
"""Check the map of the official HDF5 API against the sources it maps.

Usage: check_api_map.py --hdf5 HDF5_SOURCES --vtkfortran VTKFORTRAN [--map MAP] [--strict | --list]

The routines come from the sources, never from a list kept by hand:

- the Fortran interface (fortran/src/*ff.F90) and its high-level part (hl/fortran/src/*ff.F90): the public names of
  their modules. A name is public when the module's default is public and no PRIVATE statement names it, or when a
  PUBLIC statement names it; and it is a routine when it is named as the library names its routines, with a final
  _f, or a PUBLIC statement names it (h5kind_to_type, h5offsetof, h5gmtime). So a generic interface is one routine,
  and a specific procedure it gathers is one more only when the library documents it (h5dextend_f gathers
  h5dset_extent_f); helpers left public by default (h5gget_info_f03, h5ltmake_dataset_f_int1, h5awrite_char_scalar_fix)
  are not routines.
  Interface bodies (the C functions a procedure calls) are not routines, nor what only the documentation build sees
  (#ifdef H5_DOXYGEN); the routines of every configuration (parallel, long double) are.
- the C library as VTKFortran binds it: the names in bind(c, name='...') of src/lib/vtk_fortran_hdf5.F90 that are
  HDF5's (H5...) or VTKFortran's own C wrappers of it (vtkfortran_h5_...); strlen, from the C library, is not.

The map is docs/reference/api-map.md: a row per routine, | Routine | HDFor | Status | Note |, the routine's name in
backticks. Status is `today` (a call of HDFor does it now), `step N.M` (a step of szaghi/HDFor#4 brings it) or `none`
(HDFor has no equivalent; the note says why). The check passes when every routine has exactly one row, no row names a
routine the sources do not have, every status is one of the three (a step of phases 1 to 6, a reason with every none),
and no routine VTKFortran binds waits for a step after phase 2 (VTKFortran moves to HDFor in 2.8).
With --strict (the gate of G6), a row still waiting for a step fails too.
With --list, the routines are printed, one per line with their part, and nothing is checked.
"""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

NAME = r"[a-z][a-z0-9_]*"
CONTINUED = re.compile(r"&\s*\n\s*&?")
COMMENT = re.compile(r"!.*$", re.M)
PREPROCESSOR = re.compile(r"^\s*#.*$", re.M)
MODULE = re.compile(rf"^\s*module\s+({NAME})\s*$", re.I)
END_MODULE = re.compile(r"^\s*end\s*module\b", re.I)
CONTAINS = re.compile(r"^\s*contains\s*$", re.I)
INTERFACE = re.compile(rf"^\s*(abstract\s+)?interface(\s+({NAME}))?\s*$", re.I)
END_INTERFACE = re.compile(r"^\s*end\s*interface\b", re.I)
PROCEDURE = re.compile(
    rf"^\s*(?:(?:recursive|pure|elemental|impure|module)\s+)*(?:(?:integer|real|logical|character|type\s*\(\s*\w+\s*\))"
    rf"(?:\s*\([^)]*\))?\s+)?(subroutine|function)\s+({NAME})\b",
    re.I,
)
END_PROCEDURE = re.compile(r"^\s*end\s*(subroutine|function)\b", re.I)
ACCESS = re.compile(r"^\s*(private|public)\s*(?:::)?\s*(.*)$", re.I)
BIND_NAME = re.compile(r"bind\s*\(\s*c\s*,\s*name\s*=\s*['\"]([A-Za-z0-9_]+)['\"]", re.I)
ROW = re.compile(r"^\|\s*`([A-Za-z0-9_]+)`\s*\|")
STATUS = re.compile(r"^(today|none|step ([1-6])\.[1-9])$")


def preprocess(source: str) -> str:
    """The source as the library is built: what only its documentation sees (H5_DOXYGEN) dropped, every other branch
    of a conditional kept, so that the routines of every configuration (parallel, long double...) are counted."""
    kept: list[str] = []
    stack: list[str] = []  # per open conditional: 'doc' (H5_DOXYGEN branch, dropped), 'code', or 'any'
    for line in source.split("\n"):
        directive = re.match(r"^\s*#\s*(ifdef|ifndef|if|elif|else|endif)\b(.*)$", line)
        if directive:
            word, rest = directive.group(1), directive.group(2)
            if word in ("ifdef", "ifndef", "if"):
                if "H5_DOXYGEN" in rest:
                    stack.append("doc" if word == "ifdef" or "!" not in rest and word == "if" else "code")
                else:
                    stack.append("any")
            elif word in ("else", "elif") and stack:
                stack[-1] = {"doc": "code", "code": "doc"}.get(stack[-1], stack[-1])
            elif word == "endif" and stack:
                stack.pop()
            continue
        if "doc" not in stack:
            kept.append(line)
    return "\n".join(kept)


def lines(source: str) -> list[str]:
    """The statements of a free-form source: comments and preprocessor lines dropped, continuations joined."""
    text = PREPROCESSOR.sub("", COMMENT.sub("", preprocess(source)))
    return [line for line in CONTINUED.sub(" ", text).split("\n") if line.strip()]


def public_names(path: Path) -> list[str]:
    """The public routines of the modules of one file: accessible, and named as routines."""
    names: list[str] = []
    module = None
    default_private = False
    private: set[str] = set()
    public: set[str] = set()
    generics: list[str] = []
    procedures: list[str] = []
    interface_depth = 0
    procedure_depth = 0
    in_contains = False
    generic = None

    def close() -> None:
        for name in generics + procedures:
            hidden = name in private or (default_private and name not in public)
            named = name.endswith("_f") or name in public
            if named and not hidden and name not in names:
                names.append(name)

    for line in lines(path.read_text(encoding="utf-8", errors="replace")):
        low = line.strip().lower()
        if module is None:
            match = MODULE.match(low)
            if match and not low.startswith("module procedure"):
                module = match.group(1)
                default_private, private, public = False, set(), set()
                generics, procedures = [], []
                interface_depth = procedure_depth = 0
                in_contains = False
            continue
        if END_MODULE.match(low):
            close()
            module = None
            continue
        if CONTAINS.match(low):
            in_contains = True
            continue
        match = INTERFACE.match(low)
        if match:
            interface_depth += 1
            generic = match.group(3) if interface_depth == 1 and procedure_depth == 0 else None
            if generic and generic not in generics:
                generics.append(generic)
            continue
        if END_INTERFACE.match(low):
            interface_depth -= 1
            generic = None
            continue
        if interface_depth:
            continue
        if END_PROCEDURE.match(low):
            procedure_depth -= 1
            continue
        match = PROCEDURE.match(low)
        if match:
            if in_contains and procedure_depth == 0:
                procedures.append(match.group(2))
            procedure_depth += 1
            continue
        if not in_contains and procedure_depth == 0:
            match = ACCESS.match(low)
            if match:
                listed = [n.strip() for n in match.group(2).split(",") if n.strip()]
                if not listed:
                    default_private = match.group(1) == "private"
                elif match.group(1) == "private":
                    private.update(listed)
                else:
                    public.update(listed)
    return names


def fortran_routines(hdf5: Path) -> dict[str, str]:
    """The public routines of the Fortran interface, each with its part: 'fortran' or 'high-level'."""
    routines: dict[str, str] = {}
    for part, folder in (
        ("fortran", hdf5 / "fortran" / "src"),
        ("high-level", hdf5 / "hl" / "fortran" / "src"),
    ):
        for path in sorted(folder.glob("*ff.F90")):
            for name in public_names(path):
                routines.setdefault(name, part)
    return routines


def vtkfortran_routines(vtkfortran: Path) -> dict[str, str]:
    """The routines of the C library that VTKFortran binds."""
    source = (vtkfortran / "src" / "lib" / "vtk_fortran_hdf5.F90").read_text(encoding="utf-8")
    names = sorted({name for name in BIND_NAME.findall(source) if name.lower().startswith(("h5", "vtkfortran_h5"))})
    return dict.fromkeys(names, "c (VTKFortran)")


def rows(path: Path) -> dict[str, list[list[str]]]:
    """The rows of the map: the routine named in the first cell, with every cell of its rows."""
    found: dict[str, list[list[str]]] = {}
    for line in path.read_text(encoding="utf-8").splitlines():
        match = ROW.match(line)
        if match:
            cells = [cell.strip() for cell in line.strip().strip("|").split("|")]
            found.setdefault(match.group(1), []).append(cells)
    return found


def main() -> int:
    """Print the routines, or check the map against them."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--hdf5", type=Path, required=True, help="the sources of the HDF5 library")
    parser.add_argument("--vtkfortran", type=Path, required=True, help="the sources of VTKFortran")
    parser.add_argument(
        "--map",
        type=Path,
        default=Path(__file__).resolve().parents[1] / "docs/reference/api-map.md",
    )
    parser.add_argument("--list", action="store_true", help="print the routines and check nothing")
    parser.add_argument("--strict", action="store_true", help="fail on a row that waits for a step (G6)")
    args = parser.parse_args()
    routines = fortran_routines(args.hdf5) | vtkfortran_routines(args.vtkfortran)
    if args.list:
        for name, part in routines.items():
            print(f"{part}\t{name}")
        return 0
    found = rows(args.map)
    failures = []
    for name, part in routines.items():
        if name not in found:
            failures.append(f"{name} ({part}): no row")
            continue
        if len(found[name]) > 1:
            failures.append(f"{name}: {len(found[name])} rows")
        cells = found[name][0]
        status = STATUS.match(cells[2]) if len(cells) == 4 else None
        if not status:
            failures.append(f"{name}: not | Routine | HDFor | Status | Note | with a known status")
        elif status.group(1) == "none" and not cells[3]:
            failures.append(f"{name}: none, and no reason")
        elif status.group(2) and part.startswith("c ") and int(status.group(2)) > 2:
            failures.append(f"{name}: VTKFortran binds it, and it waits for {cells[2]}, after phase 2")
        elif status.group(2) and args.strict:
            failures.append(f"{name}: still waits for {cells[2]}")
    failures += [f"{name}: no such routine in the sources" for name in found if name not in routines]
    counts = {part: sum(1 for p in routines.values() if p == part) for part in dict.fromkeys(routines.values())}
    summary = ", ".join(f"{n} {part}" for part, n in counts.items())
    if failures:
        print("\n".join(failures), file=sys.stderr)
        print(f"api map: {len(failures)} failure(s); routines: {summary}", file=sys.stderr)
        return 1
    print(f"api map: ok, {len(routines)} routines ({summary}), each with one row")
    return 0


if __name__ == "__main__":
    sys.exit(main())
