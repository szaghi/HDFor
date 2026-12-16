#!/usr/bin/env python3
"""Copy into src/lib/zip the seven modules of zip-fortran that deflate and inflate need.

Usage: python3 scripts/update_zip.py DIRECTORY

DIRECTORY is a checkout of https://github.com/jacobwilliams/zip-fortran at a tag.

Two changes are made: the modules are renamed, zip_* to hdfor_zip_*, so that a program can use zip-fortran itself
beside HDFor; and the expression that nvfortran 26.9 does not compile is written as an IF. When a tag of zip-fortran
compiles with nvfortran, the copy can leave its place to the dependency.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
MODULES = ("kinds", "errors", "bytes", "stream", "huffman", "inflate", "deflate")
OLD = "                        l = l + shiftr(merge(trailz(x), leadz(x), little_endian), 3)\n"
NEW = """                        if (little_endian) then
                            l = l + int(trailz(x)) / 8
                        else
                            l = l + int(leadz(x)) / 8
                        end if
"""


def main() -> int:
    """Copy the modules."""
    if len(sys.argv) != 2:
        print(__doc__)
        return 2
    source = Path(sys.argv[1])
    command = ["git", "-C", str(source), "describe", "--tags", "--always"]
    tag = subprocess.run(command, capture_output=True, text=True, check=True).stdout.strip()
    names = "|".join(MODULES)
    for module in MODULES:
        text = (source / "src" / f"zip_{module}.f90").read_text()
        if module == "deflate":
            if text.count(OLD) != 1:
                print("zip_deflate.f90: the expression to change is not there: is the copy still needed?")
                return 1
            text = text.replace(OLD, NEW)
        text = re.sub(rf"\bzip_({names})\b(?=[^%(]*$)", r"hdfor_zip_\1", text, flags=re.MULTILINE)
        head = f"! zip_{module}.f90 of zip-fortran {tag}, Copyright (c) 2026 Jacob Williams, BSD-3-Clause\n"
        head += "! (LICENSES/zip-fortran-BSD-3-Clause.txt), copied by scripts/update_zip.py: do not edit.\n"
        (ROOT / "src" / "lib" / "zip" / f"hdfor_zip_{module}.f90").write_text(head + text)
    shutil.copy(source / "LICENSE", ROOT / "LICENSES" / "zip-fortran-BSD-3-Clause.txt")
    print(f"copied {len(MODULES)} modules of zip-fortran {tag}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
