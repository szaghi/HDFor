#!/usr/bin/env python3
"""Check, with h5py and with netCDF4-python, the dimension scales that hdfor_test_write_scales writes (szaghi/HDFor#4 4.2).

h5py: each dimension of each dataset has the scale HDFor gave it (`dims`), each scale is one (`is_scale`) with its name; the
library's `H5DSis_attached` finds each pair, and the REFERENCE_LIST of each scale lists as many datasets as are attached to it.
netCDF4-python (the netCDF-C library): the file opens as netCDF-4, with the dimensions time (3), lat (4), lon (5) and, in the
group forecast, step (2); each variable has its dimensions, in C order; the values are those written.

Usage: check_scales.py FILE      (by a python with h5py, or with netCDF4: build/judges/h5py-3.16/bin/python,
                                  build/corpus_venvs/netcdf4/bin/python; each checks what its module can)
"""

from __future__ import annotations

import sys

import numpy as np

WANTED = {  # variable: its dimensions, in C order (the slowest first)
    "/temperature": ["time", "lat", "lon"],
    "/mask": ["lat", "lon"],
    "/forecast/wind": ["step", "lat"],
    "/profile": ["nz"],
    "/humidity": ["lat"],
}


def with_h5py(path: str) -> list[str]:
    """Return what h5py finds wrong."""
    import h5py

    wrong = []
    with h5py.File(path, "r") as f:
        for name, dims in WANTED.items():
            d = f[name]
            for k, dim in enumerate(dims):
                found = [s.name.rsplit("/", 1)[-1] for s in d.dims[k].values()]
                if found != [dim]:
                    wrong.append(f"h5py: {name} dimension {k}: scales {found}, not [{dim}]")
        for name, label in (("/time", "time"), ("/lat", "lat"), ("/lon", "longitude"), ("/forecast/step", "step")):
            if not h5py.h5ds.is_scale(f[name].id):
                wrong.append(f"h5py: {name} is not a scale")
            elif h5py.h5ds.get_scale_name(f[name].id).decode() != label:
                wrong.append(f"h5py: {name} named {h5py.h5ds.get_scale_name(f[name].id)!r}, not {label}")
        if len(f["/station"].dims[0]) != 0:
            wrong.append("h5py: /station has a scale")
        attached: dict[str, int] = {}
        for name, dims in WANTED.items():
            d = f[name]
            for k in range(len(dims)):
                for s in d.dims[k].values():
                    attached[s.name] = attached.get(s.name, 0) + 1
                    if not h5py.h5ds.is_attached(d.id, s.id, k):
                        wrong.append(f"h5py: H5DSis_attached({name}, {s.name}, {k}) is false")
        for scale, n in attached.items():
            listed = f[scale].attrs.get("REFERENCE_LIST")
            if listed is None or len(listed) != n:
                wrong.append(f"h5py: {scale}: REFERENCE_LIST of {0 if listed is None else len(listed)}, not {n}")
    return wrong


def with_netcdf(path: str) -> list[str]:
    """Return what netCDF4-python finds wrong."""
    import netCDF4

    wrong = []
    with netCDF4.Dataset(path, "r") as d:
        sizes = {name: len(dim) for name, dim in d.dimensions.items()}
        for name, size in (("time", 3), ("lat", 4), ("lon", 5)):
            if sizes.get(name) != size:
                wrong.append(f"netCDF: dimension {name}: {sizes.get(name)}, not {size}")
        if len(d.groups["forecast"].dimensions.get("step", [])) != 2:
            wrong.append("netCDF: the dimension forecast/step is not of 2")
        for name, dims in WANTED.items():
            group, var = (d, name[1:]) if name.count("/") == 1 else (d.groups["forecast"], name.rsplit("/", 1)[1])
            if list(group.variables[var].dimensions) != dims:
                wrong.append(f"netCDF: {name} has dimensions {list(group.variables[var].dimensions)}, not {dims}")
        t = d.variables["temperature"][:]
        expected = (273.15 + 0.1 * np.arange(1, 61, dtype="f4").astype("f4")).astype("f4").reshape(3, 4, 5)
        if not np.allclose(t, expected, rtol=0, atol=1e-4):
            wrong.append("netCDF: temperature has other values")
        if len(d.dimensions.get("nz", [])) != 3 or "nz" in d.variables:
            wrong.append("netCDF: nz is not a dimension of 3 without a variable")
        if d.variables["time"].units != "days since 2000-01-01":
            wrong.append("netCDF: the units of time")
    return wrong


def main() -> int:
    """Check the file with whatever module is there."""
    path = sys.argv[1]
    wrong, done = [], []
    for module, check in (("h5py", with_h5py), ("netCDF4", with_netcdf)):
        try:
            __import__(module)
        except ImportError:
            continue
        wrong += check(path)
        done.append(module)
    for w in wrong:
        print(f"FAIL {w}")
    print(f"check_scales: {path}, by {' and '.join(done) or 'nothing'}: {'ok' if not wrong else f'{len(wrong)} wrong'}")
    return 1 if wrong or not done else 0


if __name__ == "__main__":
    sys.exit(main())
