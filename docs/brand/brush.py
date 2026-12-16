"""Sumi brush engine of HDFor's identity (Ireko no sumi), in the manner of the Sumi family.

Strokes are filled polygons: a Catmull-Rom centre-line, a width profile (tome, taper, blunt, hane),
low-frequency edge noise and optional kasure (dry brush). amr_ground() draws the family's three-level
brushed quadtree, refined exactly where the ink falls; seal() is the carved H seal, lower right.
Every stroke is seeded: the same inputs give the same output. Needs numpy and Pillow.
"""
import math, random
import numpy as np
from PIL import Image, ImageDraw


def catmull(pts, step=0.35):
    pts = [np.array(p, float) for p in pts]
    if len(pts) == 2:
        a, b = pts
        n = max(2, int(np.linalg.norm(b - a) / step))
        return [a + (b - a) * t for t in np.linspace(0, 1, n)]
    P = [pts[0] * 2 - pts[1]] + pts + [pts[-1] * 2 - pts[-2]]
    out = []
    for i in range(1, len(P) - 2):
        p0, p1, p2, p3 = P[i - 1], P[i], P[i + 1], P[i + 2]
        n = max(2, int(np.linalg.norm(p2 - p1) / step))
        for t in np.linspace(0, 1, n, endpoint=False):
            t2, t3 = t * t, t * t * t
            out.append(0.5 * ((2 * p1) + (-p0 + p2) * t + (2 * p0 - 5 * p1 + 4 * p2 - p3) * t2
                              + (-p0 + 3 * p1 - 3 * p2 + p3) * t3))
    out.append(pts[-1])
    return out


def smooth_noise(n, rng, scale=8, amp=1.0):
    k = max(2, n // scale + 2)
    ctrl = rng.uniform(-1, 1, k)
    xs = np.linspace(0, k - 1, n)
    return amp * np.interp(xs, np.arange(k), ctrl)


class Style:
    def __init__(self, start="tome", end="taper", wob=0.07, edge=0.06, swell=0.12,
                 kasure=0.0, rope=0.0, square=False):
        self.start, self.end, self.wob, self.edge, self.swell = start, end, wob, edge, swell
        self.kasure, self.rope, self.square = kasure, rope, square


DEFAULT = Style()


def profile(t, st, start=None, end=None):
    start = start or st.start
    end = end or st.end
    w = np.ones_like(t)
    # entry
    if start == "tome":      # pressed blob at entry
        w *= 0.78 + 0.32 * np.exp(-((t - 0.035) / 0.05) ** 2) + 0.22 * np.clip(t / 0.03, 0, 1)
        w = np.minimum(w, 0.55 + t / 0.02)
    elif start == "taper":
        w *= np.clip(t / 0.18, 0.08, 1) ** 0.7
    elif start == "blunt":
        w *= np.clip(0.75 + t / 0.03, 0, 1)
    # exit
    u = 1 - t
    if end == "taper":
        w *= np.clip(u / 0.28, 0.04, 1) ** 0.85
    elif end == "tome":
        w *= 1 + 0.2 * np.exp(-((u - 0.04) / 0.05) ** 2)
        w = np.minimum(w, 0.55 + u / 0.02)
    elif end == "blunt":
        w *= np.clip(0.75 + u / 0.03, 0, 1)
    elif end == "hane":
        w *= np.clip(u / 0.12, 0.04, 1) ** 1.3
    return w


def stroke(pts, w, seed=0, st=DEFAULT, start=None, end=None, closed=False, step=None):
    """Return list of polygons (lists of xy) for one brush stroke."""
    rng = np.random.default_rng(seed)
    c = np.array(catmull(pts, step=step or max(0.3, w * 0.16)))
    n = len(c)
    if n < 3:
        return []
    d = np.gradient(c, axis=0)
    d /= np.linalg.norm(d, axis=1)[:, None] + 1e-9
    nrm = np.stack([-d[:, 1], d[:, 0]], 1)
    t = np.linspace(0, 1, n)
    # centreline wobble
    c = c + nrm * smooth_noise(n, rng, 14, st.wob * w)[:, None]
    if st.rope:
        c = c + nrm * (st.rope * w * np.sin(t * n * 0.55))[:, None]
    if closed:
        prof = np.ones(n) * (1 + 0.1 * np.sin(t * math.pi))
    else:
        prof = profile(t, st, start, end)
    prof = prof * (1 + st.swell * np.sin(t * math.pi * 1.3 + rng.uniform(0, 3)))
    if st.kasure > 0:
        return _kasure(c, nrm, t, w * prof, rng, st)
    hl = w / 2 * prof * (1 + smooth_noise(n, rng, 5, st.edge))
    hr = w / 2 * prof * (1 + smooth_noise(n, rng, 5, st.edge))
    L = c + nrm * hl[:, None]
    R = c - nrm * hr[:, None]
    poly = list(L) + list(R[::-1])
    return [poly]


def _kasure(c, nrm, t, W, rng, st):
    """dry brush: bristle bands, each broken off near the end, gaps open."""
    k = 4
    polys = []
    edges = np.linspace(-0.5, 0.5, k + 1)
    for i in range(k):
        a, b = edges[i], edges[i + 1]
        cut = 1.0 - st.kasure * rng.uniform(0.0, 1.0) * (0.4 + 0.6 * abs((a + b)))
        gap = 0.06 * st.kasure
        m = t <= cut
        if m.sum() < 3:
            continue
        lo = (a + gap * (t > 0.55) * rng.uniform(0.3, 1)) * W
        hi = (b - gap * (t > 0.55) * rng.uniform(0.3, 1)) * W
        jitter = smooth_noise(len(t), rng, 4, 0.05) * W
        L = c + nrm * (hi + jitter)[:, None]
        R = c + nrm * (lo + jitter)[:, None]
        # taper each bristle at its cut
        tt = t[m]
        fade = np.clip((cut - tt) / 0.06, 0, 1)
        mid = (L[m] + R[m]) / 2
        L2 = mid + (L[m] - mid) * fade[:, None]
        R2 = mid + (R[m] - mid) * fade[:, None]
        polys.append(list(L2) + list(R2[::-1]))
    return polys


def dot(x, y, r, seed=0):
    rng = np.random.default_rng(seed)
    th = np.linspace(0, 2 * math.pi, 28, endpoint=False)
    rr = r * (1 + smooth_noise(28, rng, 4, 0.1))
    return [[(x + rr[i] * math.cos(a), y + rr[i] * 0.9 * math.sin(a)) for i, a in enumerate(th)]]


def arc_pts(cx, cy, rx, ry, a0, a1, n=24):
    return [(cx + rx * math.cos(a), cy + ry * math.sin(a)) for a in np.linspace(a0, a1, n)]


def rect_poly(x0, y0, x1, y1):
    return [[(x0, y0), (x1, y0), (x1, y1), (x0, y1)]]


def path_d(polys, nd=1):
    f = "%." + str(nd) + "f"
    out = []
    for p in polys:
        if len(p) < 3:
            continue
        a = sum(p[i][0] * p[(i + 1) % len(p)][1] - p[(i + 1) % len(p)][0] * p[i][1] for i in range(len(p)))
        if a < 0 and not getattr(p, "hole", False):
            p = p[::-1]
        s = "M" + " ".join((f % x).rstrip("0").rstrip(".") + " " + (f % y).rstrip("0").rstrip(".") for x, y in p[:1])
        s += "L" + " ".join(f % x + " " + f % y for x, y in p[1:]) + "Z"
        out.append(s)
    return " ".join(out)


# ---------- AMR ground ----------

def ink_mask(polys, size=64, res=4):
    im = Image.new("L", (size * res, size * res), 0)
    dr = ImageDraw.Draw(im)
    for p in polys:
        if len(p) >= 3:
            dr.polygon([(x * res, y * res) for x, y in p], fill=255)
    return np.array(im) > 0, res


def amr_ground(polys, seed=7, size=64, coarse=16, pad=0.6):
    """Balanced 3-level quadtree: level 0 lines every `coarse`, then cells refined
    exactly where ink falls. Returns three polygon lists (coarse, mid, fine)."""
    mask, res = ink_mask(polys, size)
    nC = size // coarse

    def has_ink(x0, y0, s):
        a0 = int(max(0, (x0 - pad) * res)); a1 = int(min(size * res, (x0 + s + pad) * res))
        b0 = int(max(0, (y0 - pad) * res)); b1 = int(min(size * res, (y0 + s + pad) * res))
        return mask[b0:b1, a0:a1].any()

    lvl1 = {(i, j) for i in range(nC) for j in range(nC) if has_ink(i * coarse, j * coarse, coarse)}
    h = coarse // 2
    lvl2 = set()
    for (i, j) in lvl1:
        for a in range(2):
            for b in range(2):
                x0, y0 = i * coarse + a * h, j * coarse + b * h
                if has_ink(x0, y0, h):
                    lvl2.add((2 * i + a, 2 * j + b))
    # 2:1 balance — any level-2 cell's coarse neighbours must be level 1
    for (p, q) in list(lvl2):
        for di in (-1, 0, 1):
            for dj in (-1, 0, 1):
                ni, nj = (p + di) // 2, (q + dj) // 2
                if 0 <= ni < nC and 0 <= nj < nC:
                    lvl1.add((ni, nj))
    rng = random.Random(seed)
    L0, L1, L2 = [], [], []
    gst = Style(start="taper", end="taper", wob=0.25, edge=0.15, swell=0.15)
    k = [0]

    def line(a, b, w, out):
        k[0] += 1
        out += stroke([a, ((a[0] + b[0]) / 2 + rng.uniform(-.12, .12), (a[1] + b[1]) / 2 + rng.uniform(-.12, .12)), b],
                      w, seed + k[0], gst, step=0.9)

    m = 1.2
    for g in range(1, nC):
        v = g * coarse
        line((v + rng.uniform(-.2, .2), m), (v + rng.uniform(-.2, .2), size - m), 0.42, L0)
        line((m, v + rng.uniform(-.2, .2)), (size - m, v + rng.uniform(-.2, .2)), 0.42, L0)
    for (i, j) in sorted(lvl1):
        x0, y0 = i * coarse, j * coarse
        line((x0 + h, y0 + .6), (x0 + h, y0 + coarse - .6), 0.32, L1)
        line((x0 + .6, y0 + h), (x0 + coarse - .6, y0 + h), 0.32, L1)
    q = h // 2
    for (p, r) in sorted(lvl2):
        x0, y0 = p * h, r * h
        line((x0 + q, y0 + .5), (x0 + q, y0 + h - .5), 0.24, L2)
        line((x0 + .5, y0 + q), (x0 + h - .5, y0 + q), 0.24, L2)
    return L0, L1, L2


# ---------- seal ----------

def seal(x=52.6, y=52.8, s=9.0, glyph="H", seed=3):
    rng = np.random.default_rng(seed)
    pts = []
    corners = [(x, y), (x + s, y), (x + s, y + s), (x, y + s)]
    for i in range(4):
        a, b = np.array(corners[i]), np.array(corners[(i + 1) % 4])
        for t in np.linspace(0, 1, 9, endpoint=False):
            p = a + (b - a) * t
            p = p + rng.uniform(-0.12, 0.12, 2)
            pts.append(tuple(p))
    outer = pts
    # carved H: two posts and a bar, with a refined quadrant notch (family)
    u = s / 9.0
    holes = []

    def hole(x0, y0, x1, y1):
        hp = [(x + x0 * u, y + y0 * u), (x + x1 * u, y + y0 * u), (x + x1 * u, y + y1 * u), (x + x0 * u, y + y1 * u)]
        hp = [(px + rng.uniform(-.06, .06), py + rng.uniform(-.06, .06)) for px, py in hp]
        holes.append(hp[::-1])
    if glyph == "H":
        hole(2.0, 2.0, 3.5, 7.0)
        hole(5.5, 2.0, 7.0, 7.0)
        hole(3.5, 3.9, 5.5, 5.1)
    return [outer] + holes
