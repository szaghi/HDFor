#!/usr/bin/env python3
"""Generate the HDFor identity, Ireko no sumi in Neon Chitose: python3 docs/brand/ireko.py [DOCS_DIR]

Writes, under DOCS_DIR (default: the docs/ folder this script lives in):
  public/logo.svg, public/logo-dark.svg      hero logo: the mark on its brushed AMR ground, with the H seal
  public/mark.svg, public/mark-dark.svg      nav logo: the boxes alone, no ground, no seal, heavier strokes
  public/favicon.svg                         the nav cut, following the visitor's light/dark setting
  public/favicon-16.png, favicon-32.png,     PNG fallbacks on a light tile, plus the iOS home-screen icon
  public/apple-touch-icon.png, favicon.ico   (PNGs need rsvg-convert, the .ico needs ImageMagick)
  public/icons/<name>.svg, <name>-dark.svg   the ten feature icons

The mark, Ireko no sumi 入れ子の隅 (boxes nested into the corner): four lacquer boxes, each half the side of the one
that holds it and sitting in its upper-right corner, each wall thinner than the one around it: the root group, a
group, a subgroup, and the dataset as the last cell, solid in colour. The boxes refine exactly as the family's
AMR ground does under them. The carved H seal sits lower right in the same colour.

Day is the similitudo.eu grey (#eaebed, ink #151515) with the mesh cooled to #6a6d70; night is the family's silver
ink on slate. Every stroke is seeded: the output is identical on every run. Needs numpy and Pillow.
"""
import math
import os
import shutil
import subprocess
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from brush import Style, stroke, dot, arc_pts, path_d, amr_ground, seal  # noqa: E402

# --------------------------------------------------------------------------- palette
DAY = dict(ground="#eaebed", raised="#f4f5f6", line="#c3c5c8", ink="#151515", mesh="#6a6d70", acc="#0d7a55")
NIGHT = dict(ground="#0e1116", raised="#141820", line="#222831", ink="#e8ecf0", mesh="#8b949e", acc="#00f0a0")
OPACITY = (0.62, 0.384, 0.186)          # AMR levels 0, 1, 2
ICONS = ["standard-fortran", "groups-datasets", "attributes", "chunks", "deflate", "shuffle", "fletcher32",
         "byte-order", "named-errors", "compilers"]
LABELS = ["Standard Fortran only", "Groups and datasets", "Attributes", "Chunked datasets", "Deflate", "Shuffle",
          "Fletcher-32 checksum", "Both byte orders", "Named errors, no crash", "Four compilers, two build systems"]

# --------------------------------------------------------------------------- the hands
HAND = {
    "A": Style(start="tome", end="taper", wob=0.05, edge=0.05, swell=0.08),   # measured, for the ensō
    "C": Style(start="tome", end="tome", wob=0.03, edge=0.03, swell=0.04),    # the lacquerer: full, even
    "D": Style(start="taper", end="taper", wob=0.09, edge=0.08, swell=0.18),  # a light flick, for threads and cracks
}


def S(pts, w, seed, hand, **kw):
    return stroke(pts, w, seed, HAND[hand], **kw)


def box(x0, y0, x1, y1, w, seed):
    """four brushed walls, the corners overlapping as a lacquerer's lid and body do"""
    o = []
    o += S([(x0, y0), (x1, y0)], w, seed, "C")
    o += S([(x1, y0 - 0.3), (x1, y1)], w, seed + 1, "C")
    o += S([(x1 + 0.3, y1), (x0, y1)], w, seed + 2, "C")
    o += S([(x0, y1 + 0.3), (x0, y0 - 0.3)], w, seed + 3, "C")
    return o


def cell(x0, y0, x1, y1, j=0.25):
    """the solid last cell, its edges a little uneven"""
    return [[(x0 + j, y0), ((x0 + x1) / 2, y0 - j * .4), (x1, y0 + j * .3), (x1 - j * .3, (y0 + y1) / 2), (x1 + j * .2, y1),
             ((x0 + x1) / 2, y1 + j * .4), (x0, y1 - j * .3), (x0 + j * .3, (y0 + y1) / 2)]]


def mark():
    """(ink, colour) polygons of Ireko no sumi on the 64 x 64 sheet"""
    ink, acc = [], []
    x0, y0, x1, y1 = 7.5, 7.5, 50.5, 50.5
    walls = [3.8, 2.9, 2.2, 1.6]
    ink += box(x0, y0, x1, y1, walls[0], 1)
    for k in range(1, 4):
        s = (x1 - x0) / 2
        x0, y1 = x0 + s, y1 - s
        if k < 3:
            ink += box(x0, y0, x1, y1, walls[k], 10 * k)
    acc += cell(x0 + 0.7, y0 + 0.7, x1 - 0.7, y1 - 0.7)
    return ink, acc


# --------------------------------------------------------------------------- icons (24 x 24)
def unit(x, y, s, seed):
    """the icons' storage unit: a lidded box"""
    h = s / 2
    w = max(1.0, s * 0.14)
    k = h * 0.9
    o = []
    o += S([(x - k, y - k), (x + k, y - k)], w, seed, "C")
    o += S([(x + k, y - k), (x + k, y + k)], w, seed + 1, "C")
    o += S([(x + k, y + k), (x - k, y + k)], w, seed + 2, "C")
    o += S([(x - k, y + k), (x - k, y - k)], w, seed + 3, "C")
    return o


def icon(name):
    idx = ICONS.index(name)
    old = {"groups-datasets": 0, "attributes": 1, "chunks": 2, "deflate": 3, "shuffle": 4, "fletcher32": 5,
           "byte-order": 6, "named-errors": 7, "standard-fortran": 8, "compilers": 9}[name]
    sd = 100 * old + ord("C")
    ink, acc = [], []
    if name == "groups-datasets":
        ink += unit(12, 5.6, 7, sd)
        ink += S([(12, 9.4), (12, 11.6)], 1.1, sd + 10, "C")
        ink += S([(5.6, 11.8), (18.4, 11.8)], 1.1, sd + 11, "C", start="taper", end="taper")
        ink += S([(6, 11.8), (6, 13.6)], 1.1, sd + 12, "C")
        ink += S([(18, 11.8), (18, 13.6)], 1.1, sd + 13, "C")
        ink += unit(6, 18, 7, sd + 20)
        acc += unit(18, 18, 7, sd + 30)
    elif name == "attributes":
        ink += unit(10, 13.5, 13, sd)
        ink += S([(15.5, 8.2), (18.2, 5.4)], 0.7, sd + 10, "D")
        acc += dot(19.4, 4.4, 2.2, sd + 11)
    elif name == "chunks":
        for k, (x, y) in enumerate([(6.5, 6.5), (17.5, 6.5), (6.5, 17.5), (17.5, 17.5)]):
            (acc if k == 3 else ink).extend(unit(x, y, 8.6, sd + 10 * k))
    elif name == "deflate":
        ink += unit(8, 12, 13, sd)
        ink += S([(14.6, 9.0), (16.6, 12), (14.6, 15.0)], 1.0, sd + 10, "C", start="taper", end="taper")
        acc += unit(20, 12, 5.4, sd + 20)
    elif name == "shuffle":
        xs = [4, 9.3, 14.7, 20]
        for k, x in enumerate(xs):
            ink.extend(unit(x, 4.0, 4.6, sd + 50 + 5 * k))
        for k, j in enumerate([0, 2, 1, 3]):
            (acc if k == 1 else ink).extend(S([(xs[k], 7.4), ((xs[k] + xs[j]) / 2, 12), (xs[j], 16.6)], 0.8, sd + 20 + k, "D",
                                              start="taper", end="taper"))
        for k, x in enumerate(xs):
            (acc if k == 2 else ink).extend(unit(x, 20.0, 4.6, sd + 80 + 5 * k))
    elif name == "fletcher32":
        ink += unit(10, 11, 13, sd)
        acc += S([(15.8, 18.9), (21.4, 18.9)], 5.4, sd + 10, "C", start="blunt", end="blunt")
    elif name == "byte-order":
        xs = [4.2, 9.4, 14.6, 19.8]
        for k, (x, sz) in enumerate(zip(xs, [7, 5.6, 4.2, 2.8])):
            ink.extend(unit(x, 6.2, sz, sd + 5 * k))
        for k, (x, sz) in enumerate(zip(xs, [2.8, 4.2, 5.6, 7])):
            acc.extend(unit(x, 17.8, sz, sd + 40 + 5 * k))
    elif name == "named-errors":
        ink += unit(11, 12.5, 14, sd)
        acc += S([(13.5, 2.5), (10.5, 7.5), (14.0, 11.5), (10.8, 16.5), (13.2, 21.5)], 1.2, sd + 10, "D", start="tome", end="taper")
    elif name == "standard-fortran":
        ink += unit(12, 12.4, 9.0, sd)
        acc += S(arc_pts(12, 12, 9.6, 9.4, -math.pi * 0.42, math.pi * 1.42, 40), 1.6, sd + 10, "A", start="tome", end="taper")
    elif name == "compilers":   # four boxes on one shelf, two build lines under them
        for k, x in enumerate((4.2, 9.4, 14.6, 19.8)):
            ink.extend(unit(x, 7.0, 4.6, sd + 5 * k))
        ink += S([(2.0, 12.2), (22.0, 12.2)], 1.4, sd + 30, "C", start="taper", end="taper")
        ink += S([(3.0, 16.8), (21.0, 16.8)], 2.0, sd + 31, "C")
        acc += S([(3.0, 20.8), (21.0, 20.8)], 2.0, sd + 32, "C")
    return ink, acc


# --------------------------------------------------------------------------- documents
def bbox(polys):
    xs = [x for p in polys for x, _ in p]
    ys = [y for p in polys for _, y in p]
    return min(xs), min(ys), max(xs), max(ys)


INK, ACC = mark()
GROUND = amr_ground(INK + ACC, seed=sum(map(ord, "C1a")))
SEAL = seal(glyph="H")
_x0, _y0, _x1, _y1 = bbox(INK + ACC)
_s = max(_x1 - _x0, _y1 - _y0) + 3
SMALL_VB = f"{(_x0 + _x1) / 2 - _s / 2:.2f} {(_y0 + _y1) / 2 - _s / 2:.2f} {_s:.2f} {_s:.2f}"
THICK = _s / 64 * 1.1      # the nav cut and the favicons are drawn with a same-colour outline: heavier strokes


def svg(vb, body, label):
    return f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="{vb}" role="img" aria-label="{label}">{body}</svg>\n'


def logo(pal):
    body = "".join(f'<path fill="{pal["mesh"]}" opacity="{o}" d="{path_d(L)}"/>' for o, L in zip(OPACITY, GROUND))
    body += f'<path fill="{pal["ink"]}" d="{path_d(INK)}"/><path fill="{pal["acc"]}" d="{path_d(ACC)}"/>'
    body += f'<path fill="{pal["acc"]}" fill-rule="evenodd" d="{path_d(SEAL)}"/>'
    return svg("0 0 64 64", body, "HDFor")


def small(pal=None, cls=False):
    a = 'class="i"' if cls else f'fill="{pal["ink"]}" stroke="{pal["ink"]}"'
    b = 'class="a"' if cls else f'fill="{pal["acc"]}" stroke="{pal["acc"]}"'
    w = f'stroke-width="{THICK:.2f}" stroke-linejoin="round"'
    return f'<path {a} {w} d="{path_d(INK)}"/><path {b} {w} d="{path_d(ACC)}"/>'


def favicon():
    style = (f'<style>.i{{fill:{DAY["ink"]};stroke:{DAY["ink"]}}}.a{{fill:{DAY["acc"]};stroke:{DAY["acc"]}}}'
             f'@media (prefers-color-scheme: dark){{.i{{fill:{NIGHT["ink"]};stroke:{NIGHT["ink"]}}}'
             f'.a{{fill:{NIGHT["acc"]};stroke:{NIGHT["acc"]}}}}}</style>')
    return svg(SMALL_VB, style + small(cls=True), "HDFor")


def tile(pal, radius_pct):
    x, y, s, _ = (float(v) for v in SMALL_VB.split())
    pad = s * 0.08
    vb = f"{x - pad:.2f} {y - pad:.2f} {s + 2 * pad:.2f} {s + 2 * pad:.2f}"
    r = (s + 2 * pad) * radius_pct / 100
    rect = f'<rect x="{x - pad:.2f}" y="{y - pad:.2f}" width="{s + 2 * pad:.2f}" height="{s + 2 * pad:.2f}" rx="{r:.2f}" fill="{pal["raised"]}"/>'
    return svg(vb, rect + small(pal), "HDFor")


def icon_svg(name, pal):
    ink, acc = icon(name)
    label = LABELS[ICONS.index(name)]
    return svg("0 0 24 24", f'<path fill="{pal["ink"]}" d="{path_d(ink)}"/><path fill="{pal["acc"]}" d="{path_d(acc)}"/>', label)


def main():
    docs = sys.argv[1] if len(sys.argv) > 1 else os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    pub = os.path.join(docs, "public")
    os.makedirs(os.path.join(pub, "icons"), exist_ok=True)

    def w(rel, s):
        with open(os.path.join(pub, rel), "w", encoding="utf-8") as f:
            f.write(s)
    w("logo.svg", logo(DAY))
    w("logo-dark.svg", logo(NIGHT))
    w("mark.svg", svg(SMALL_VB, small(DAY), "HDFor"))
    w("mark-dark.svg", svg(SMALL_VB, small(NIGHT), "HDFor"))
    w("favicon.svg", favicon())
    for name in ICONS:
        w(f"icons/{name}.svg", icon_svg(name, DAY))
        w(f"icons/{name}-dark.svg", icon_svg(name, NIGHT))
    rsvg = shutil.which("rsvg-convert")
    if rsvg:
        tmp = os.path.join(pub, "_tile.svg")
        for name, size, radius in (("favicon-16.png", 16, 12), ("favicon-32.png", 32, 12), ("apple-touch-icon.png", 180, 0)):
            with open(tmp, "w") as f:
                f.write(tile(DAY, radius))
            subprocess.run([rsvg, "-w", str(size), "-h", str(size), tmp, "-o", os.path.join(pub, name)], check=True)
        os.remove(tmp)
        magick = shutil.which("magick") or shutil.which("convert")
        if magick:
            subprocess.run([magick, os.path.join(pub, "favicon-16.png"), os.path.join(pub, "favicon-32.png"),
                            os.path.join(pub, "favicon.ico")], check=True)
    else:
        print("rsvg-convert not found: SVGs written, PNG favicons skipped")
    print("HDFor identity written to", pub)


if __name__ == "__main__":
    main()
