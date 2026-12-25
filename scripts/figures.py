#!/usr/bin/env python3
"""Draw the figures of the documentation as SVG images, light and dark, from what the repository holds.

Usage: python3 scripts/figures.py [--check]

  docs/public/figures/<name>.svg and <name>-dark.svg    generated here, never edited by hand

- architecture: the layers of the library, from the calls of a program to the bytes of a file (src/lib/, src/mpi/);
- coverage: the routines of the official HDF5 API with a call of HDFor, and those without, by module
  (docs/reference/api-map.md, the table of each module);
- speed: the time of HDFor against that of the HDF5 library in the same program (docs/guide/performance.md, its tables:
  every number drawn is found there, or the script stops);
- anatomy: the bytes of the first file of the tutorial, by address, as scripts/walk.py --map lists them
  (build/docs-examples/run/plate.h5, written by scripts/docs_examples.sh).

The colours are the documentation's (docs/brand/BRAND.md): HDFor in its accent, the HDF5 library in orange, context in grey;
the pair passes the colour-vision checks on both grounds. The fonts are the family's, IBM Plex Sans and Mono. Running it
twice gives the same bytes; --check exits 1 if an image on disk differs from the one it would draw.
"""

from __future__ import annotations

import argparse
import re
import subprocess
import sys
from html import escape
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
OUT = ROOT / "docs" / "public" / "figures"
SANS = "'IBM Plex Sans',ui-sans-serif,system-ui,sans-serif"
MONO = "'IBM Plex Mono',ui-monospace,SFMono-Regular,Menlo,monospace"
THEMES = {
    "light": {
        "panel": "#f4f5f6",
        "border": "#c3c5c8",
        "ink": "#151515",
        "muted": "#525355",
        "grid": "#d5d7da",
        "hdfor": "#0d7a55",
        "hdf5": "#f47230",
        "none": "#a9acb0",
        "box": "#ffffff",
        "tint": "#e3f0ea",
    },
    "dark": {
        "panel": "#141820",
        "border": "#2a313b",
        "ink": "#e8ecf0",
        "muted": "#a9b1bb",
        "grid": "#2a313b",
        "hdfor": "#00b07c",
        "hdf5": "#e76624",
        "none": "#5d646d",
        "box": "#0e1116",
        "tint": "#10291f",
    },
}


class Svg:
    """An SVG image built element by element."""

    def __init__(self, width: int, height: int, title: str, theme: dict[str, str]) -> None:
        self.width, self.height, self.theme = width, height, theme
        self.parts = [
            f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" viewBox="0 0 {width} {height}" '
            f'role="img" aria-label="{escape(title)}">',
            f"<title>{escape(title)}</title>",
            f'<rect x="0.5" y="0.5" width="{width - 1}" height="{height - 1}" rx="10" fill="{theme["panel"]}" '
            f'stroke="{theme["border"]}"/>',
        ]

    def text(self, x: float, y: float, s: str, size: int = 13, fill: str = "ink", anchor: str = "start",
             weight: int = 400, mono: bool = False) -> None:
        """Write a line of text; `fill` is a role of the theme or a colour."""
        colour = self.theme.get(fill, fill)
        family = MONO if mono else SANS
        self.parts.append(
            f'<text x="{x:.1f}" y="{y:.1f}" font-family="{family}" font-size="{size}" font-weight="{weight}" '
            f'fill="{colour}" text-anchor="{anchor}">{escape(s)}</text>'
        )

    def rect(self, x: float, y: float, w: float, h: float, fill: str, rx: float = 0, stroke: str | None = None) -> None:
        """Draw a rectangle; `fill` and `stroke` are roles of the theme or colours."""
        colour = self.theme.get(fill, fill)
        line = f' stroke="{self.theme.get(stroke, stroke)}"' if stroke else ""
        self.parts.append(f'<rect x="{x:.1f}" y="{y:.1f}" width="{max(w, 0):.1f}" height="{h:.1f}" rx="{rx}" '
                          f'fill="{colour}"{line}/>')

    def line(self, x1: float, y1: float, x2: float, y2: float, stroke: str = "grid", width: float = 1,
             dash: str | None = None) -> None:
        """Draw a line."""
        pattern = f' stroke-dasharray="{dash}"' if dash else ""
        self.parts.append(f'<line x1="{x1:.1f}" y1="{y1:.1f}" x2="{x2:.1f}" y2="{y2:.1f}" '
                          f'stroke="{self.theme.get(stroke, stroke)}" stroke-width="{width}"{pattern}/>')

    def arrow(self, x: float, y1: float, y2: float) -> None:
        """Draw a vertical arrow down, from y1 to y2."""
        self.line(x, y1, x, y2 - 6, "muted", 1.5)
        self.parts.append(f'<path d="M{x - 5:.1f} {y2 - 7:.1f}L{x:.1f} {y2:.1f}L{x + 5:.1f} {y2 - 7:.1f}z" '
                          f'fill="{self.theme["muted"]}"/>')

    def done(self) -> str:
        """Return the image."""
        return "\n".join([*self.parts, "</svg>"]) + "\n"


# ── architecture ─────────────────────────────────────────────────────────────────────────────────────────────────────
def architecture(theme: dict[str, str]) -> str:
    """The layers of the library, from the calls of a program to the bytes of a file."""
    w, h = 760, 470
    svg = Svg(w, h, "HDFor: from the calls of a program to the bytes of an HDF5 file", theme)
    svg.text(24, 34, "From the calls of a program to the bytes of an HDF5 file", 16, weight=600)
    left, right = 24, w - 24

    def layer(y: float, height: float, title: str, body: str, x0: float = left, x1: float = right,
              accent: bool = False) -> None:
        svg.rect(x0, y, x1 - x0, height, "tint" if accent else "box", 8, "hdfor" if accent else "border")
        svg.text(x0 + 14, y + 22, title, 14, weight=600)
        svg.text(x0 + 14, y + 42, body, 12, "muted")

    layer(52, 54, "Your program", "use hdfor; one type(hdf5_file) for each file; errors are values, nothing is printed")
    svg.arrow(w / 2, 106, 122)
    layer(122, 54, "hdf5_file: calls by path", "write  read  declare  append  dataset  visit  info  delete  move  copy  flush  close",
          accent=True)
    svg.arrow(w / 2 - 170, 176, 192)
    svg.arrow(w / 2 + 170, 176, 192)
    mid = w / 2
    layer(192, 72, "Reader", "superblock, object headers, B-trees,", left, mid - 8)
    svg.text(left + 14, 256, "heaps, datatypes, chunk indexes", 12, "muted")
    layer(192, 72, "Writer", "the objects in memory; data written as", mid + 8, right)
    svg.text(mid + 22, 256, "they come, metadata laid out at flush and close", 12, "muted")
    svg.arrow(w / 2, 264, 280)
    layer(280, 54, "Filters, in Fortran", "deflate, shuffle, Fletcher-32, n-bit, scale-offset: read and written; szip, LZF, zstd: read")
    svg.arrow(w / 2, 334, 350)
    cells = [("stream_store", "a file on disk"), ("memory_store", "bytes in memory"), ("image", "a file being written"),
             ("mpi_store", "MPI-IO, all the ranks")]
    width = (right - left - 3 * 12) / 4
    for i, (name, what) in enumerate(cells):
        x = left + i * (width + 12)
        svg.rect(x, 350, width, 50, "box", 8, "border")
        svg.text(x + 12, 371, name, 13, weight=600, mono=True)
        svg.text(x + 12, 390, what, 12, "muted")
    svg.text(w / 2, 426, "an HDF5 file: read by the HDF5 library, h5py, netCDF, ParaView and every HDF5 tool", 13,
             anchor="middle", weight=600)
    svg.text(w / 2, 450, "Fortran 2018 only: PENF for the kinds, zip-fortran for deflate; no C, no HDF5 library", 12, "muted",
             anchor="middle")
    return svg.done()


# ── coverage ─────────────────────────────────────────────────────────────────────────────────────────────────────────
def coverage_data() -> list[tuple[str, int, int]]:
    """Return, for each module of the API map, its name, the routines with a call today and those with none."""
    rows: list[tuple[str, int, int]] = []
    name, today, none = "", 0, 0
    for line in (ROOT / "docs" / "reference" / "api-map.md").read_text().splitlines():
        heading = re.match(r"#{2,3} (.+)", line)
        if heading:
            if name and today + none:
                rows.append((name, today, none))
            name, today, none = heading.group(1), 0, 0
            if name.startswith("The C routines VTKFortran binds"):
                name = "C: the routines VTKFortran binds"
            continue
        cells = [cell.strip() for cell in line.strip().strip("|").split("|")]
        if line.startswith("| `") and len(cells) >= 3:
            today += cells[2] == "today"
            none += cells[2] == "none"
    if name and today + none:
        rows.append((name, today, none))
    return rows


def coverage(theme: dict[str, str]) -> str:
    """The routines of the official API with a call of HDFor, and those without, by module."""
    data = sorted(coverage_data(), key=lambda r: -(r[1] + r[2]))
    total_today = sum(r[1] for r in data)
    total = sum(r[1] + r[2] for r in data)
    row, top, label_w = 22, 92, 300
    w = 760
    h = top + row * len(data) + 54
    svg = Svg(w, h, f"The official HDF5 API in HDFor: {total_today} of {total} routines with a call today", theme)
    svg.text(24, 34, "The official HDF5 API, routine by routine", 16, weight=600)
    svg.text(24, 56, f"{total_today} of {total} routines have a call of HDFor; the others, a reason in the map "
             "(no identifiers, no property lists, ...)", 12, "muted")
    svg.rect(24, 68, 12, 12, "hdfor", 2)
    svg.text(42, 79, "a call today", 12, "muted")
    svg.rect(140, 68, 12, 12, "none", 2)
    svg.text(158, 79, "none, and why", 12, "muted")
    longest = max(r[1] + r[2] for r in data)
    scale = (w - label_w - 24 - 64) / longest
    for i, (name, today, none) in enumerate(data):
        y = top + i * row
        short = name.split(":")[0].strip("` ")
        rest = name.split(":", 1)[1].strip() if ":" in name else ""
        svg.text(24, y + 14, short, 12, weight=600, mono=True)
        svg.text(24 + 8 * len(short) + 8, y + 14, rest[:34], 12, "muted")
        x = label_w
        svg.rect(x, y + 3, today * scale, row - 8, "hdfor", 2)
        svg.rect(x + today * scale + (2 if today else 0), y + 3, none * scale, row - 8, "none", 2)
        svg.text(x + (today + none) * scale + 8, y + 14, f"{today} / {today + none}", 11, "muted", mono=True)
    svg.text(24, h - 20, "Source: docs/reference/api-map.md, which scripts/check_api_map.py checks against the sources of "
             "HDF5 2.0 and VTKFortran", 11, "muted")
    return svg.done()


# ── speed ────────────────────────────────────────────────────────────────────────────────────────────────────────────
# (label, time of HDFor, time of the library, the text of docs/guide/performance.md each pair is read from); the library's
# time is computed from a difference where the page gives one: time / (1 + difference)
SPEED = [
    ("write 70 MB, on disk", 0.024, 0.024 / (1 - 0.08), "0.024 s, -8 %"),
    ("write 562 MB, on disk", 0.194, 0.194 / (1 - 0.05), "0.194 s, -5 %"),
    ("write 2.2 GB, on disk", 1.167, 1.167 / (1 - 0.07), "1.167 s, -7 %"),
    ("read 562 MB, 1,280 datasets", 0.081, 0.085, "| gfortran 16.2 | disk | 0.081 s | 0.085 s | -6 % |"),
    ("write 100,000 small datasets", 0.32, 0.82, "| gfortran 16.2 | write | 0.32 s | 0.82 s |"),
    ("read 100,000 small datasets", 0.31, 0.86, "| gfortran 16.2 | read | 0.31 s | 0.86 s |"),
    ("7 ranks, one file, 615 MB", 0.155, 0.155 / (1 - 0.195), "0.155 s, -19.5 %"),
    ("7 ranks, a time series, 671 MB", 0.433, 0.433 / (1 - 0.355), "0.433 s, -35.5 %"),
]


def speed(theme: dict[str, str]) -> str:
    """The time of HDFor against that of the HDF5 library, in the same program."""
    page = (ROOT / "docs" / "guide" / "performance.md").read_text()
    for label, _, _, source in SPEED:
        if source not in page:
            raise SystemExit(f"figures: '{source}' ({label}) is not in docs/guide/performance.md: update SPEED")
    row, top, label_w = 30, 96, 230
    w = 760
    h = top + row * len(SPEED) + 58
    svg = Svg(w, h, "The time of HDFor, the HDF5 library's being 1", theme)
    svg.text(24, 34, "The time of HDFor, the HDF5 library's being 1", 16, weight=600)
    svg.text(24, 56, "The same datasets written and read by both in one program; shorter is faster", 12, "muted")
    svg.text(w - 24, 79, "ratio", 12, "muted", "end")
    svg.rect(24, 68, 12, 12, "hdfor", 2)
    svg.text(42, 79, "HDFor", 12, "muted")
    svg.line(102, 74, 122, 74, "hdf5", 2.5)
    svg.text(128, 79, "HDF5 library 2.3.0", 12, "muted")
    span = w - label_w - 24 - 80
    scale = span / 1.2
    x0 = label_w
    for k in range(0, 7):
        x = x0 + 0.2 * k * scale
        svg.line(x, top - 6, x, top + row * len(SPEED), "grid")
        svg.text(x, top + row * len(SPEED) + 16, f"{0.2 * k:.1f}", 11, "muted", "middle", mono=True)
    for i, (label, mine, theirs, _) in enumerate(SPEED):
        y = top + i * row
        ratio = mine / theirs
        svg.text(24, y + 18, label, 12)
        svg.rect(x0, y + 7, ratio * scale, row - 14, "hdfor", 3)
        svg.text(w - 24, y + 19, f"{ratio:.2f}", 12, "ink", "end", mono=True)
    svg.line(x0 + scale, top - 10, x0 + scale, top + row * len(SPEED) + 2, "hdf5", 2.5)
    svg.text(24, h - 20, "gfortran 16.2, one workstation, medians of 21 runs: one process 2026-12-25, 7 ranks 2026-12-16 and 18;"
             " details and nvfortran: Performance", 11, "muted")
    return svg.done()


# ── anatomy ──────────────────────────────────────────────────────────────────────────────────────────────────────────
def anatomy(theme: dict[str, str]) -> str:
    """The bytes of the first file of the tutorial, by address."""
    path = ROOT / "build" / "docs-examples" / "run" / "plate.h5"
    if not path.exists():
        raise SystemExit("figures: build/docs-examples/run/plate.h5 is missing: run scripts/docs_examples.sh first")
    listing = subprocess.run([sys.executable, str(ROOT / "scripts" / "walk.py"), "--map", str(path)], check=True,
                             capture_output=True, text=True).stdout.split("\n")
    blocks = [(int(a), int(n), kind, name) for a, n, kind, name in (line.split() for line in listing if line.strip())]
    size = path.stat().st_size
    w, h = 760, 300
    svg = Svg(w, h, "The bytes of plate.h5, the first file of the tutorial, by address", theme)
    svg.text(24, 34, "Inside plate.h5, the first file of the tutorial", 16, weight=600)
    svg.text(24, 56, f"{size:,} bytes by address, as scripts/walk.py --map lists them; the order of the writes is numbered",
             12, "muted")
    x0, x1, y, bar = 24, w - 24, 130, 34
    scale = (x1 - x0) / size
    meta = [b for b in blocks if b[2] == "meta" and not b[3].startswith("superblock")]
    data = [b for b in blocks if b[2] == "data"]
    superblock = next(b for b in blocks if b[3].startswith("superblock"))
    for a, n, _, name in data:
        svg.rect(x0 + a * scale, y, n * scale - 1.5, bar, "hdfor", 2)
        if n * scale > 40:
            svg.text(x0 + (a + n / 2) * scale, y + 22, name, 12, "panel", "middle", 600, mono=True)
    for a, n, _, _ in meta:
        svg.rect(x0 + a * scale, y, max(n * scale - 1, 2), bar, "muted", 1)
    a, n = superblock[0], superblock[1]
    svg.rect(x0 + a * scale, y, max(n * scale, 3), bar, "ink", 1)
    first_data = min(b[0] for b in data)
    end_data = max(b[0] + b[1] for b in data)
    first_meta = min(b[0] for b in meta)
    end_meta = max(b[0] + b[1] for b in meta)

    def note(xa: float, xb: float, above: bool, number: str, text: str, detail: str, right: bool = False) -> None:
        ya = y - 10 if above else y + bar + 10
        svg.line(xa, ya, xb, ya, "muted", 1)
        svg.line(xa, ya - (-4 if above else 4), xa, ya, "muted", 1)
        svg.line(xb, ya - (-4 if above else 4), xb, ya, "muted", 1)
        ty = ya - 26 if above else ya + 22
        tx, anchor = (xb, "end") if right else (xa, "start")
        svg.text(tx, ty, f"{number} {text}", 13, anchor=anchor, weight=600)
        svg.text(tx, ty + 17, detail, 12, "muted", anchor)

    note(x0 + first_data * scale, x0 + end_data * scale, True, "1", "The data, as they come",
         f"x, y and the temperature, {end_data - first_data:,} bytes, written by each write")
    note(x0 + first_meta * scale, x0 + end_meta * scale, False, "2", "The metadata, at close",
         f"{len(meta)} object headers, {end_meta - first_meta:,} bytes", right=True)
    note(x0, x0 + n * scale + 2, False, "3", "Last: the superblock",
         f"bytes 0 to {n - 1}: a file is whole, or not a file")
    svg.text(24, h - 20, "A flush writes 2 and 3 for what is there so far; a run killed reads up to its last flush", 11,
             "muted")
    return svg.done()


FIGURES = {"architecture": architecture, "coverage": coverage, "speed": speed, "anatomy": anatomy}


def main() -> int:
    """Draw every figure, or check the images on disk."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--check", action="store_true", help="exit 1 if an image differs from what would be drawn")
    args = parser.parse_args()
    OUT.mkdir(parents=True, exist_ok=True)
    stale = []
    for name, draw in FIGURES.items():
        for theme, suffix in (("light", ""), ("dark", "-dark")):
            image = OUT / f"{name}{suffix}.svg"
            svg = draw(THEMES[theme])
            if args.check:
                if not image.exists() or image.read_text() != svg:
                    stale.append(image.name)
            else:
                image.write_text(svg)
    if args.check:
        print(f"figures: {2 * len(FIGURES) - len(stale)} of {2 * len(FIGURES)} as drawn" + (f"; stale: {stale}" if stale else ""))
        return 1 if stale else 0
    print(f"figures: {2 * len(FIGURES)} images in docs/public/figures")
    return 0


if __name__ == "__main__":
    sys.exit(main())
